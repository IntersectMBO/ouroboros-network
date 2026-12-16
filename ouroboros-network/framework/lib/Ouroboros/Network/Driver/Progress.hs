{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE GADTs                 #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE PolyKinds             #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE TypeOperators         #-}

-- | Functional observations of each reply, observed from
-- 'driverWithLimitsAndObservations': hooks around its reads and waits for
-- input, and its message's receipt. Consumers supply one immutable receive
-- scope per reply.
-- Rationale (repository-root path): @docs/progress-driver.md@.
module Ouroboros.Network.Driver.Progress
  ( MessageReceipt (..)
  , ReceiveScope (..)
  , ProgressFailure (..)
  , progressDriverWithLimits
  , maxChunkBound
  ) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.DeepSeq (NFData)
import Control.Monad (forM_, unless)
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Tracer (Tracer, mkTracer)
import Data.Foldable (traverse_)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq

import Network.Mux.Timeout (TimeoutFn)
import Network.TypedProtocol.Codec
import Network.TypedProtocol.Driver (Driver)

import Ouroboros.Network.Channel
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.SizeInBytes (SizeInBytes (..))
import Ouroboros.Network.Util.ShowProxy

-- | A chunk of input supplied to this response, or the rest of the chunk the
-- previous reply ended in. Its time is observed after the original channel
-- read, before local processing.
data ChunkObservation = ChunkObservation
  { chunkBytes :: !SizeInBytes
    -- ^ Nonzero number of bytes in this chunk.
  , chunkTime  :: !Time
    -- ^ Original monotonic read-return observation.
  } deriving (Eq, Show)

-- | Terminal wire boundary of the original message, independent of when its
-- decoder, tracer or consumer subsequently finishes processing it.
data MessageReceipt = MessageReceipt
  { receiptBytes      :: !SizeInBytes
    -- ^ Consumed message bytes, excluding trailing input.
  , receiptObservedAt :: !Time
    -- ^ Read observation of the final consumed byte.
  } deriving (Eq, Show)

-- | Immutable callbacks captured before decoding one response. Each runs at
-- one of the driver's observations of the receive, after 'RecvStarting', which
-- acquires the scope: see 'DriverObservation'. Callbacks run synchronously and
-- unmasked, must be bounded, and must not wait for storage.
-- Rationale: @docs/progress-driver.md#receive-lifetime@.
data ReceiveScope m = ReceiveScope
  { receiveAwaiting :: m ()
    -- ^ Waiting for data from the network: the decoder used up its input, and
    -- the driver is about to read the channel, which may block. Drop any
    -- protection of local decoding, and settle local validation gates, here.
  , receivedChunk   :: m ()
    -- ^ Received a nonempty chunk from the network, which fits the
    -- input-chunk bound. Runs before the driver takes the chunk's read time
    -- and before the decoder sees it, so protection taken here is in place by
    -- the read time a receipt reports. Never invoked for an empty chunk, nor
    -- while the channel read is blocked.
  , receiveComplete :: MessageReceipt -> Bool -> m ()
    -- ^ Accept the terminal boundary and report nonempty trailing input for
    -- the next reply before returning to typed settlement.
  , receiveFailed   :: SomeException -> m ()
    -- ^ The receive failed, or was cancelled: clean up, once.
  }

-- | Invalid decoder boundaries or an exceeded input-chunk bound.
--
-- A reply longer than the protocol's size limit fails with
-- 'ExceededSizeLimit', as with 'driverWithLimits'. Decoder failures and the
-- time limit keep their usual exception types.
--
-- Offsets are 'Word's. Sizes are 'SizeInBytes'; a size that exceeds its bound
-- reports at most 'maxBound'.
data ProgressFailure
  = ProgressBeyondInput !Word !Word
  | ProgressInputLimit !SizeInBytes !SizeInBytes
    -- ^ A physical read longer than the input-chunk bound, and the bound.
  | InvalidProgressTrailing
  | InvalidProgressChunkBound
    -- ^ An input-chunk bound which is zero or at least 'maxChunkBound'.
  deriving (Eq, Show)

instance Exception ProgressFailure

-- | The observer's state: the input supplied to the decoder of the receive in
-- progress, with the read observations of its bytes, and the receive's scope.
-- Between receives, the input is what the last decoded reply left over, which
-- the next receive's decoder gets first: it can span several reads, and exceed
-- one chunk, when the previous decoder read past its message's end.
data ObserverState m = ObserverState
  { receivedBytes  :: !Word
    -- ^ Total bytes the decoder received: the previous reply's trailing
    -- input, then each read. A read starts only while this is at most the
    -- receive's size limit, which the driver caps at 'maxBound' less the
    -- chunk bound, so it stays at most the larger of the trailing input and
    -- that limit plus one chunk, and cannot overflow 'Word'. The trailing
    -- input obeys the same bound for the previous reply.
  , receivedChunks :: !(Seq ChunkObservation)
    -- ^ The read observation of each chunk of those bytes, in order. The
    -- first can be the rest of a chunk the previous reply ended in.
  , currentReceive :: !(Maybe (ReceiveScope m))
    -- ^ Set from the scope's acquisition to the end of its receive.
  }

-- | A driver which runs the scope of each reply around its reads and waits for
-- input, and reports the reply's receipt to it. It receives, sends and traces
-- as 'driverWithLimits' does, and observes when each send returns. Its state
-- is the ordinary trailing input, which it returns to the mux runner
-- unchanged.
--
-- Build one driver for each run of a mini-protocol: between replies, it keeps
-- the read observations of the input one reply leaves over for the next.
--
-- Physical reads must fit the positive input-chunk bound. The ordinary
-- protocol size limits must count encoded bytes. Scope acquisition runs with
-- the driver's failure handler already installed. Before it returns, the
-- scope provider must undo any partial acquisition on failure. Once the
-- driver registers the scope, it owns the cleanup, through 'receiveFailed'. A
-- provider that only reads an existing scope has no additional partial
-- acquisition to undo.
--
-- Nothing is masked. An asynchronous exception can interrupt the acquisition
-- or a callback, come between the acquisition and the registration, so that
-- no callback reaches the scope, or make 'receiveFailed' follow an
-- interrupted 'receiveComplete'. In a node it closes the whole connection, so
-- release what scopes hold with the connection, as after any other failure of
-- the mini-protocol.
-- Rationale: @docs/progress-driver.md#receive-lifetime@.
progressDriverWithLimits
  :: forall ps (pr :: PeerRole) failure bytes m.
     ( MonadCatch m
     , MonadEvaluate m
     , MonadMonotonicTime m
     , MonadSTM m
     , ShowProxy ps
     , forall (st :: ps) tok. tok ~ StateToken st => Show tok
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> TimeoutFn m
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -- ^ Size limits whose 'dataSize' counts encoded bytes, including in
  -- trailing input. It must be additive under concatenation. A message is
  -- also limited to 'maxBound' of 'SizeInBytes', and on a 32-bit platform to
  -- 'maxBound' less the input-chunk bound, over 3 GiB.
  -> ProtocolTimeLimits ps
  -> SizeInBytes
  -- ^ Maximum bytes in one physical input chunk, matching the ingress budget.
  -- It must be positive and less than 'maxChunkBound'.
  -> (forall (st :: ps). StateToken st -> m (ReceiveScope m))
  -- ^ Acquire the scope for the message this receiver is about to decode.
  -- It runs at the start of each receive, before the decoder gets any input,
  -- including the input the previous reply left over, so a consumer which
  -- protects local decoding takes that protection here: the scope has no
  -- start callback.
  -- A pipelined client installs its next FIFO request's scope before
  -- @ReceiverAwait@. Capture it once: callbacks must retain that request's
  -- original identity/descriptors while updating shared acquisition state.
  -- This adapter does not choose the request or look up a replacement scope.
  -- Rationale: @docs/progress-driver.md#receive-context-and-fifo-replies@.
  -> (AnyMessage ps -> Time -> m ())
  -- ^ Send-completion observation after ordinary channel send returns. In a
  -- pipelined peer, the reply's receive callbacks may run before it.
  -> Channel m bytes
  -> m (Driver ps pr (Maybe bytes) m)
progressDriverWithLimits tracer timeoutFn codec sizes times chunkLimit
                         getScope sendReturned channel = do
    unless (0 < chunkLimit && chunkLimit < maxChunkBound) $
      throwIO InvalidProgressChunkBound
    observerVar <- newTVarIO (ObserverState 0 Seq.empty Nothing)
    return $ driverWithLimitsAndObservations
               tracer
               (observer observerVar)
               timeoutFn
               codec
               cappedSizes
               times
               channel
  where
    byteLength :: bytes -> Word
    byteLength = dataSize sizes

    -- The protocol's size limits, capped at 'messageCap'. The driver enforces
    -- them before each read and when the decoder is done, so the input a
    -- receive is supplied stays at most its limit plus one chunk.
    cappedSizes :: ProtocolSizeLimits ps bytes
    cappedSizes = sizes {
        sizeLimitForState = min messageCap
                          . sizeLimitForState sizes
      }
      where
        -- The largest message 'receivedBytes' and the receipts can count: one
        -- which fits 'SizeInBytes' and leaves room in 'Word' for one more
        -- chunk. The second bound only bites on a 32-bit platform.
        messageCap :: Word
        messageCap = fromSizeInBytes maxBound
                     `min`
                     (maxBound - fromSizeInBytes chunkLimit)

    -- Run each driver observation's part of the receive in progress, or
    -- observe a send.
    observer :: StrictTVar m (ObserverState m)
             -> Tracer m (DriverObservation ps bytes)
    observer observerVar = mkTracer $ \observation -> case observation of
      RecvStarting tok ->
        recvStarting observerVar tok
      RecvAwaiting ->
        withReceive observerVar receiveAwaiting
      RecvChunk chunk ->
        withReceive observerVar (recvChunk observerVar chunk)
      RecvComplete trailing ->
        withReceive observerVar (recvComplete observerVar trailing)
      RecvFailed err ->
        recvFailed observerVar err
      SendReturned msg ->
        getMonotonicTime >>= sendReturned msg

    -- Acquire and register the scope of the receive that starts. The state
    -- already holds the input the previous reply left over, with its original
    -- read observations. The transaction which registers the scope neither
    -- blocks nor throws, so only an asynchronous exception can come between
    -- the acquisition and the registration.
    recvStarting :: forall (st :: ps).
                    StrictTVar m (ObserverState m)
                 -> StateToken st
                 -> m ()
    recvStarting observerVar tok = do
        scope <- getScope tok
        atomically $
          modifyTVar observerVar $ \state ->
            state { currentReceive = Just scope }

    -- A chunk the channel returned: unless it is empty, check that it fits
    -- one physical read, report it to the scope, then take its time and add
    -- it to the received input, all before the decoder sees it. An empty chunk
    -- carries no input, so nothing is reported. The driver stops a reply that
    -- outgrows its size limit before it reads again, so a read adds to at
    -- most that limit.
    recvChunk :: StrictTVar m (ObserverState m)
              -> bytes
              -> ReceiveScope m
              -> m ()
    recvChunk observerVar chunk scope
      | chunkLength == 0
        -- avoid pushing empty `ChunkObservation`
      = return ()

      | otherwise = do
        let chunkBytes = toSizeInBytes chunkLength
        unless (chunkLength <= fromSizeInBytes chunkLimit) $
          throwIO (ProgressInputLimit chunkBytes chunkLimit)
        receivedChunk scope
        chunkTime <- getMonotonicTime
        let observation = ChunkObservation {chunkBytes, chunkTime }
        atomically $ modifyTVar observerVar $ \state ->
          state { receivedBytes  = receivedBytes state + chunkLength
                , receivedChunks = receivedChunks state |> observation
                }
      where
        chunkLength :: Word
        chunkLength = byteLength chunk

    -- The driver accepted the decoded reply, which left the trailing input
    -- over: report its receipt, at the reply's end, then end its receive and
    -- keep the trailing input, with its read observations, for the next one.
    -- The receive stays registered until its completion callback returns, so
    -- that 'recvFailed' reports the failure to it if the callback throws.
    recvComplete :: StrictTVar m (ObserverState m)
                 -> Maybe bytes
                 -> ReceiveScope m
                 -> m ()
    recvComplete observerVar trailing scope = do
      state <- readTVarIO observerVar
      -- we count all received bytes in receivedBytes, including the
      -- trailingBytes.
      unless (trailingBytes <= receivedBytes state) $
        throwIO InvalidProgressTrailing
      let consumed = receivedBytes state - trailingBytes
      (at, trailingChunks) <-
        either throwIO return (dropConsumedChunks consumed state)
      -- Exact: the driver failed a reply longer than its capped size limit,
      -- which fits 'SizeInBytes'.
      receiveComplete scope
                      MessageReceipt {
                        receiptBytes      = toSizeInBytes consumed,
                        receiptObservedAt = at
                      }
                      (trailingBytes > 0)
      atomically $ writeTVar observerVar
        ObserverState {
          receivedBytes  = trailingBytes,
          receivedChunks = trailingChunks,
          currentReceive = Nothing
        }
      where
        trailingBytes :: Word
        trailingBytes = maybe 0 byteLength trailing

    -- End the receive in progress, drop the input it left, and run its failure
    -- callback, once. Without a receive in progress, no scope was registered:
    -- its acquisition failed, and its provider undid it, or an asynchronous
    -- exception came first. The failure surfaces unchanged.
    recvFailed :: StrictTVar m (ObserverState m) -> SomeException -> m ()
    recvFailed observerVar err = do
      receive <- atomically $ do
        state <- readTVar observerVar
        writeTVar observerVar (ObserverState 0 Seq.empty Nothing)
        return (currentReceive state)
      forM_ receive $ \scope ->
        receiveFailed scope err

-- | Run an observation's part in the receive in progress. The driver
-- reports these only between 'RecvStarting' and the end of the receive,
-- while the receive's scope is registered.
withReceive :: MonadSTM m
            => StrictTVar m (ObserverState m)
            -> (ReceiveScope m -> m ())
            -> m ()
withReceive observerVar k = do
  state <- readTVarIO observerVar
  traverse_ k (currentReceive state)

-- | The input-chunk bound must be less than 1 GiB. Real chunks are far
-- smaller.
maxChunkBound :: SizeInBytes
maxChunkBound = 2 ^ (30 :: Int)

-- | Widen a size. Lossless: 'Word' has at least 32 bits.
fromSizeInBytes :: SizeInBytes -> Word
fromSizeInBytes = fromIntegral . getSizeInBytes

-- | A size, exact if it fits, or capped at 'maxBound' for a failure report.
toSizeInBytes :: Word -> SizeInBytes
toSizeInBytes n = SizeInBytes (fromIntegral (min n (fromSizeInBytes maxBound)))

-- | Split the input after its first @consumed@ bytes: the read observation of
-- the last of them, and the observations of the bytes after them.
dropConsumedChunks :: Word
                   -- ^ consumed bytes
                   -> ObserverState m
                   -> Either ProgressFailure
                             (Time, Seq ChunkObservation)
dropConsumedChunks consumed ObserverState { receivedBytes, receivedChunks }
  | consumed == 0 || consumed > receivedBytes
  = Left (ProgressBeyondInput consumed receivedBytes)

  | otherwise
  = walk consumed receivedChunks
  where
    walk :: Word
         -> Seq ChunkObservation
         -> Either ProgressFailure (Time, Seq ChunkObservation)
    walk _ Seq.Empty = Left InvalidProgressTrailing
    walk n (chunk@ChunkObservation { chunkBytes, chunkTime } Seq.:<| rest) =
      let chunkLength = fromSizeInBytes chunkBytes in
      case n `compare` chunkLength of
        LT -> Right ( chunkTime
                    , chunk { chunkBytes = fromIntegral (chunkLength - n) }
                      Seq.<| rest
                    )
        EQ -> Right (chunkTime, rest)
        GT -> walk (n - chunkLength) rest
