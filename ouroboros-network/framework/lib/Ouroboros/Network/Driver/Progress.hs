{-# LANGUAGE BangPatterns          #-}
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

-- | Opt-in element progress and functional observations, observed from
-- 'driverWithLimitsAndObservations'. Protocol codecs supply complete-element
-- boundaries; consumers supply one immutable receive scope per reply.
-- Rationale (repository-root path): @docs/progress-driver.md@.
module Ouroboros.Network.Driver.Progress
  ( ByteSpan (..)
  , ProgressLimits (..)
  , InputObservation (..)
  , ProgressEvent (..)
  , MessageReceipt (..)
  , ReceiveScope (..)
  , ElementReporter (UnsafeElementReporter)
  , reportElement
  , noElementReporter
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
import Data.Sequence (Seq, ViewL (..), (|>))
import Data.Sequence qualified as Seq
import Data.Word (Word32)

import Network.Mux.Timeout (TimeoutFn)
import Network.TypedProtocol.Codec
import Network.TypedProtocol.Driver (Driver)

import Ouroboros.Network.Channel
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.SizeInBytes (SizeInBytes (..))
import Ouroboros.Network.Util.ShowProxy

-- | Receive-context bounds checked before element callbacks. A message is
-- bounded by the protocol's size limit. Zero elements disables element
-- progress.
-- Rationale: @docs/progress-driver.md#bounds-and-input-ownership@.
data ProgressLimits = ProgressLimits
  { progressElementBytes :: !SizeInBytes
    -- ^ Maximum encoded bytes per element.
  , progressElements     :: !Word32
    -- ^ Maximum number of element callbacks.
  } deriving (Eq, Show)

-- | An input span supplied to this response, including retained trailing
-- input. Its time is observed after the original channel read, before local
-- processing.
data InputObservation = InputObservation
  { inputBytes      :: !SizeInBytes
    -- ^ Nonzero number of bytes in this span.
  , inputObservedAt :: !Time
    -- ^ Original monotonic read-return observation.
  } deriving (Eq, Show)

-- | One complete element whose limits and input boundary have been checked.
data ProgressEvent = ProgressEvent
  { progressIndex      :: !Word32
    -- ^ Zero-based position in this response.
  , progressObservedAt :: !Time
    -- ^ Read observation of its final byte.
  , progressByteSpan   :: !ByteSpan
    -- ^ Candidate and original encoded-byte span relative to the message
    -- start.
  } deriving (Eq, Show)

-- | Terminal wire boundary of the original message, independent of when its
-- decoder, tracer or consumer subsequently finishes processing it.
data MessageReceipt = MessageReceipt
  { receiptBytes      :: !SizeInBytes
    -- ^ Consumed message bytes, excluding trailing input.
  , receiptObservedAt :: !Time
    -- ^ Read observation of the final consumed byte.
  } deriving (Eq, Show)

-- | Immutable callbacks and bounds captured before decoding one response.
-- Callbacks run synchronously under masking, must be bounded, and must not
-- wait for storage. Accepted elements remain consumer-owned after any later
-- failure.
-- Rationale: @docs/progress-driver.md#receive-lifetime@.
data ReceiveScope m = ReceiveScope
  { receiveLimits        :: !ProgressLimits
    -- ^ Request-specific encoded-byte and element bounds.
  , receiveStarted       :: m ()
    -- ^ Begin this pinned response before reporting retained or newly read
    -- input.
  , receiveInputStarting :: m ()
    -- ^ Protect publication after nonempty input is available, before taking
    -- its timestamp. Never invoked while the channel read is blocked.
  , receiveInput         :: InputObservation -> m ()
    -- ^ Publish a nonempty input span before decoding it; never re-stamp
    -- trailing input.
  , receiveAwaitInput    :: m ()
    -- ^ Decoding exhausted available input. Settle local validation gates
    -- before waiting.
  , receiveProgress      :: ProgressEvent -> m ()
    -- ^ Validate and hand off one complete candidate without waiting for
    -- durability.
  , receiveComplete      :: MessageReceipt -> Bool -> m ()
    -- ^ Accept the terminal boundary and report nonempty retained input for
    -- the next reply before returning to typed settlement. No element
    -- ingestion.
  , receiveAbort         :: SomeException -> m ()
    -- ^ Clean up once on unsuccessful receive, preserving previously accepted
    -- elements.
  }

-- | Where a codec's decoder reports each complete element, as the 'ByteSpan'
-- of its encoding, as soon as it is parsed. Offsets must reflect actual
-- parsing, increase monotonically and refer only to already supplied input.
-- The encoder never reports.
--
-- 'progressDriverWithLimits' makes the reporter for its codec. Run a progress
-- codec elsewhere with 'noElementReporter'.
-- Rationale: @docs/progress-driver.md#adapter-and-codec@.
newtype ElementReporter m =
    -- | Only for tests, which drive a decoder directly or tamper with the
    -- spans it reports. A codec must report to the reporter it is given, not
    -- build its own.
    UnsafeElementReporter (ByteSpan -> m ())

-- | Report a complete element.
reportElement :: ElementReporter m -> ByteSpan -> m ()
reportElement (UnsafeElementReporter report) = report

-- | A reporter which drops every element: it runs a progress codec outside
-- 'progressDriverWithLimits'.
noElementReporter :: Applicative m => ElementReporter m
noElementReporter = UnsafeElementReporter (const (pure ()))

data ByteSpan = ByteSpan {
    spanStart :: {-# UNPACK #-} !Word,
    spanEnd   :: {-# UNPACK #-} !Word
  }
  deriving (Show, Eq)

-- | Invalid codec boundaries or exceeded opt-in resource bounds.
--
-- A reply longer than the protocol's size limit fails with
-- 'ExceededSizeLimit', as with 'driverWithLimits'. Decoder failures and the
-- time limit keep their usual exception types.
--
-- Offsets are 'Word's, like a 'ByteSpan''s. Sizes are 'SizeInBytes'; a size
-- that exceeds its bound reports at most 'maxBound'.
data ProgressFailure
  = InvalidProgressRange !Word !Word
  | ProgressBeyondInput !Word !Word
  | ProgressElementLimit !SizeInBytes !SizeInBytes
  | ProgressCountLimit !Word32
  | ProgressInputLimit !SizeInBytes !SizeInBytes
    -- ^ A physical read longer than the input-chunk bound, and the bound.
  | InvalidProgressTrailing
  | ProgressScopeClosed
  | InvalidProgressChunkBound
    -- ^ An input-chunk bound which is zero or at least 'maxChunkBound'.
  deriving (Eq, Show)

instance Exception ProgressFailure

-- | The observer's state: the observations of the input the last decoded
-- reply left over, and the receive in progress.
data ObserverState m = ObserverState
  { retainedBytes  :: !Word
    -- ^ The input the last decoded reply left over, which the next receive's
    -- decoder gets first.
  , retainedSpans  :: !(Seq InputObservation)
    -- ^ Observations covering those bytes, which the next receive takes over.
  , currentReceive :: !(Maybe (CurrentReceive m))
    -- ^ Set from the scope's acquisition to the end of its receive.
  }

-- | One receive: its scope, the bound on its message and its input ledger.
data CurrentReceive m = CurrentReceive
  { currentScope    :: !(ReceiveScope m)
  , currentBound    :: !Word
    -- ^ The protocol's size limit for the receive's state, capped as the
    -- driver's is: the driver enforces it.
  , currentOversize :: SomeException
    -- ^ The failure of a message longer than 'currentBound'.
  , currentInput    :: !(StrictTVar m InputState)
  }

-- | Span prefixes are discarded as checked progress advances. At most one span
-- per nonempty input byte is retained, plus the most recent endpoint time.
data InputState = InputState
  { suppliedBytes :: !Word
    -- ^ Total bytes supplied to this decoder: the input retained from the
    -- previous reply, then each read. A read starts only while this is at
    -- most 'currentBound', so it stays at most the larger of the retained
    -- input and 'currentBound' plus one chunk. The retained input obeys the
    -- same bound for the previous reply. 'currentBound' is at most 'maxBound'
    -- less the chunk bound, so the count cannot overflow 'Word'.
  , cursorOffset  :: !Word
    -- ^ Processed prefix whose span metadata was discarded.
  , cursorTime    :: !(Maybe Time)
    -- ^ Observation at that prefix's last byte.
  , inputSpans    :: !(Seq InputObservation)
    -- ^ Observations for the remaining suffix.
  , elementCount  :: !Word32
    -- ^ Checked callbacks; incremented only below the count cap.
  , inputPhase    :: !InputPhase
    -- ^ Whether the receive is still open.
  }

-- | A decoding scope, or permanent closure once its reply is decoded or its
-- receive fails. Nothing publishes into a closed scope.
data InputPhase = Receiving | Closed

-- | A driver which reports checked element progress and observations to the
-- scope of each reply. It receives, sends and traces as 'driverWithLimits'
-- does, and observes when each send returns. Its state is the ordinary
-- trailing input, which it returns to the mux runner unchanged.
--
-- Build one driver for each run of a mini-protocol: between replies, it keeps
-- the read observations of the input one reply leaves over for the next.
--
-- Physical reads must fit the positive input-chunk bound. The ordinary
-- protocol size limits must count encoded bytes. Scope acquisition runs
-- masked, with the driver's failure handler already installed. Before it
-- returns, the scope provider must undo any partial acquisition on failure.
-- Once it returns, the driver owns abort cleanup. A provider that only reads
-- an existing scope has no additional partial acquisition to undo.
-- The codec is built once, with an element reporter which reports to the
-- scope of the reply in progress. Its decoder must report only while it
-- decodes its message, and must actually decode elements incrementally.
-- Rationale: @docs/progress-driver.md#adapter-and-codec@ and
-- @docs/progress-driver.md#receive-lifetime@.
progressDriverWithLimits
  :: forall ps (pr :: PeerRole) failure bytes m.
     ( MonadEvaluate m
     , MonadMask m
     , MonadMonotonicTime m
     , MonadSTM m
     , MonadThrow (STM m)
     , ShowProxy ps
     , forall (st :: ps) tok. tok ~ StateToken st => Show tok
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> TimeoutFn m
  -> (ElementReporter m -> Codec ps failure m bytes)
  -- ^ The codec, given the reporter its decoder reports each complete
  -- element to.
  -> ProtocolSizeLimits ps bytes
  -- ^ Size limits whose 'dataSize' counts encoded bytes, including in
  -- retained input. It must be additive under concatenation. A message is
  -- also limited to 'maxBound' of 'SizeInBytes', and on a 32-bit platform to
  -- 'maxBound' less the input-chunk bound, over 3 GiB.
  -> ProtocolTimeLimits ps
  -> SizeInBytes
  -- ^ Maximum bytes in one physical input chunk, matching the ingress budget.
  -- It must be positive and less than 'maxChunkBound'.
  -> (forall (st :: ps). StateToken st -> m (ReceiveScope m))
  -- ^ Acquire the scope for the message this receiver is about to decode.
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
               (codec . UnsafeElementReporter)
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
        -- The largest message the ledger and its receipts can count: one which
        -- fits 'SizeInBytes' and leaves room in 'Word' for one more chunk. The
        -- second bound only bites on a 32-bit platform.
        messageCap :: Word
        messageCap = fromSizeInBytes maxBound
                     `min`
                     (maxBound - fromSizeInBytes chunkLimit)

    -- Run each driver observation's part of the receive in progress, or
    -- observe a send.
    observer :: StrictTVar m (ObserverState m)
             -> Tracer m (DriverObservation ps ByteSpan bytes)
    observer observerVar = mkTracer $ \observation -> case observation of
      RecvStarting tok ->
        recvStarting observerVar tok
      RecvAwaiting ->
        withReceive observerVar (receiveAwaitInput . currentScope)
      RecvChunk chunk ->
        withReceive observerVar (recvChunk chunk)
      RecvCodecEvent byteSpan ->
        withReceive observerVar (recvElement byteSpan)
      RecvDecoded trailing ->
        withReceive observerVar (recvDecoded observerVar trailing)
      RecvFailed err ->
        recvFailed observerVar err
      SendReturned msg ->
        getMonotonicTime >>= sendReturned msg

    -- Acquire and register the scope of the receive that starts, then report
    -- the retained input with its original read observations. The ledger is
    -- built in the transaction which registers the scope; it neither blocks
    -- nor throws, so an acquired scope is always registered and 'recvFailed'
    -- can abort it.
    recvStarting :: forall (st :: ps).
                    ActiveState st
                 => StrictTVar m (ObserverState m)
                 -> StateToken st
                 -> m ()
    recvStarting observerVar tok = do
        let !currentBound = sizeLimitForState cappedSizes tok
        scope <- getScope tok
        retainedSpans <- atomically $ do
          -- 'decoded' measured the retained input and trimmed its observations
          -- to it; they can span several reads, and exceed one chunk, when the
          -- previous decoder read past its message's end.
          ObserverState { retainedBytes, retainedSpans } <- readTVar observerVar
          currentInput <- newTVar InputState { suppliedBytes = retainedBytes
                                             , cursorOffset  = 0
                                             , cursorTime    = Nothing
                                             , inputSpans    = retainedSpans
                                             , elementCount  = 0
                                             , inputPhase    = Receiving
                                             }
          writeTVar observerVar
            ObserverState { retainedBytes  = 0
                          , retainedSpans  = Seq.empty
                          , currentReceive =
                              Just CurrentReceive {
                                currentScope    = scope,
                                currentBound,
                                currentOversize =
                                  toException (ExceededSizeLimit tok),
                                currentInput
                              }
                          }
          return retainedSpans
        receiveStarted scope
        mapM_ (receiveInput scope) retainedSpans

    -- A chunk the channel returned: unless it is empty, check that it fits
    -- one physical read, protect its publication, take its time and publish
    -- it, all before the decoder sees it. An empty chunk carries no input, so
    -- nothing is published. The driver stops a reply that outgrows its size
    -- limit before it reads again, so a read adds to at most that limit.
    recvChunk :: bytes -> CurrentReceive m -> m ()
    recvChunk chunk CurrentReceive { currentScope, currentInput }
      | len == 0  = return ()
      | otherwise = do
        unless (len <= fromSizeInBytes chunkLimit) $
          throwIO (ProgressInputLimit (toSizeInBytes len) chunkLimit)
        receiveInputStarting currentScope
        observedAt <- getMonotonicTime
        let observation = InputObservation (fromIntegral len) observedAt
        atomically $ modifyTVar currentInput $ \state ->
          state { suppliedBytes = suppliedBytes state + len
                , inputSpans    = inputSpans state |> observation
                }
        receiveInput currentScope observation
      where
        len :: Word
        len = byteLength chunk

    -- An element the decoder parsed: check it against the limits and the
    -- supplied input before handing it to the scope.
    recvElement :: ByteSpan -> CurrentReceive m -> m ()
    recvElement byteSpan@ByteSpan { spanStart = start, spanEnd = end }
                CurrentReceive { currentScope,
                                 currentBound,
                                 currentOversize,
                                 currentInput } = do
        (index, observedAt) <- atomically $ do
          state <- readTVar currentInput
          receiving state
          unless (cursorOffset state <= start && start < end) $
            throwSTM (InvalidProgressRange start end)
          unless (end <= currentBound) $
            throwSTM currentOversize
          unless (end - start <= elementBound) $
            throwSTM (ProgressElementLimit (toSizeInBytes (end - start))
                                           (progressElementBytes limits))
          unless (elementCount state < progressElements limits) $
            throwSTM (ProgressCountLimit (progressElements limits))
          (at, next) <- either throwSTM pure (advance end state)
          writeTVar currentInput next { elementCount = elementCount state + 1 }
          pure (elementCount state, at)
        receiveProgress currentScope (ProgressEvent index observedAt byteSpan)
      where
        limits = receiveLimits currentScope
        elementBound = fromSizeInBytes (progressElementBytes limits)

    -- The driver accepted the decoded reply, which left the trailing input
    -- over: close its ledger at the reply's end and report its receipt, then
    -- end its receive and retain the observations of the trailing input.
    recvDecoded :: StrictTVar m (ObserverState m)
                -> Maybe bytes
                -> CurrentReceive m
                -> m ()
    recvDecoded observerVar trailing
                CurrentReceive { currentScope, currentInput } = do
      (receipt, retainedSpans) <- atomically $ do
        state <- readTVar currentInput
        receiving state
        unless (retainedBytes <= suppliedBytes state) $
          throwSTM InvalidProgressTrailing
        let consumed = suppliedBytes state - retainedBytes
        (at, next) <- either throwSTM return (advance consumed state)
        writeTVar currentInput closedState
        -- Exact: the driver failed a reply longer than 'currentBound', which
        -- fits 'SizeInBytes'.
        return (MessageReceipt (toSizeInBytes consumed) at, inputSpans next)
      receiveComplete currentScope receipt (retainedBytes > 0)
      atomically $ writeTVar observerVar
        ObserverState { retainedBytes, retainedSpans, currentReceive = Nothing }
      where
        retainedBytes :: Word
        retainedBytes = maybe 0 byteLength trailing

    -- Fail unless the receive's ledger is open.
    receiving :: InputState -> STM m ()
    receiving state = case inputPhase state of
      Receiving -> return ()
      Closed    -> throwSTM ProgressScopeClosed

    -- Close the receive in progress and run its abort callback, once.
    -- Without a receive in progress, the scope's acquisition failed: its
    -- provider undid it, and its failure surfaces unchanged.
    recvFailed :: StrictTVar m (ObserverState m) -> SomeException -> m ()
    recvFailed observerVar err = do
      receive <- atomically $ do
        state <- readTVar observerVar
        writeTVar observerVar (ObserverState 0 Seq.empty Nothing)
        forM_ (currentReceive state) $ \CurrentReceive { currentInput } ->
          writeTVar currentInput closedState
        return (currentReceive state)
      forM_ receive $ \CurrentReceive { currentScope } ->
        receiveAbort currentScope err

-- | Run an observation's part in the receive in progress. The driver
-- reports these only between 'RecvStarting' and the end of the receive.
withReceive :: (MonadSTM m, MonadThrow m)
            => StrictTVar m (ObserverState m)
            -> (CurrentReceive m -> m a)
            -> m a
withReceive observerVar k = do
  state <- readTVarIO observerVar
  maybe (throwIO ProgressScopeClosed) k (currentReceive state)

-- | The input-chunk bound must be less than 1 GiB. Real chunks are far
-- smaller.
maxChunkBound :: SizeInBytes
maxChunkBound = 2 ^ (30 :: Int)

-- | Widen a size. Lossless: 'Word' has at least 32 bits.
fromSizeInBytes :: SizeInBytes -> Word
fromSizeInBytes = fromIntegral . getSizeInBytes

-- | A size for a failure report, capped at 'maxBound'.
toSizeInBytes :: Word -> SizeInBytes
toSizeInBytes n = SizeInBytes (fromIntegral (min n (fromSizeInBytes maxBound)))

closedState :: InputState
closedState = InputState 0 0 Nothing Seq.empty 0 Closed

-- Resolve the final byte and discard its processed metadata prefix. Retaining
-- the endpoint permits a terminal coincident with the final element boundary.
advance :: Word -> InputState -> Either ProgressFailure (Time, InputState)
advance end state
  | end == cursorOffset state, Just at <- cursorTime state = Right (at, state)
  | end <= cursorOffset state || end > suppliedBytes state =
      Left (ProgressBeyondInput end (suppliedBytes state))
  | otherwise = do
      (at, rest) <- walk (end - cursorOffset state) (inputSpans state)
      pure ( at
           , state { cursorOffset = end
                   , cursorTime   = Just at
                   , inputSpans   = rest
                   }
           )
  where
    walk :: Word
         -> Seq InputObservation
         -> Either ProgressFailure (Time, Seq InputObservation)
    walk n spans = case Seq.viewl spans of
      EmptyL -> Left InvalidProgressTrailing
      InputObservation size at :< rest ->
        let len = fromSizeInBytes size in
        case n `compare` len of
          LT -> Right ( at
                      , InputObservation (fromIntegral (len - n)) at Seq.<| rest
                      )
          EQ -> Right (at, rest)
          GT -> walk (n - len) rest
