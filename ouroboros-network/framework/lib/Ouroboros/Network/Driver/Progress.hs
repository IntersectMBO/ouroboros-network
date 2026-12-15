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
  , ProgressEmitter
  , ProgressCodec (..)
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
import Network.TypedProtocol.Core
import Network.TypedProtocol.Driver (Driver)

import Ouroboros.Network.Channel
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.SizeInBytes (SizeInBytes (..))
import Ouroboros.Network.Util.ShowProxy

-- | Receive-context bounds checked before element callbacks. Message bounds
-- also apply to replies without element progress. Zero elements disables it.
-- Rationale: @docs/progress-driver.md#bounds-and-input-ownership@.
data ProgressLimits = ProgressLimits
  { progressMessageBytes :: !SizeInBytes
    -- ^ Maximum consumed message bytes.
  , progressElementBytes :: !SizeInBytes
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

-- | Codec-supplied complete-element event. Offsets must reflect actual
-- parsing, increase monotonically and refer only to already supplied input.
type ProgressEmitter m = ByteSpan -> m ()

-- | One codec for both directions. Sending only encodes. Decoding receives the
-- scope-bound emitter of the message it decodes, next to its state token, so
-- every decoder continuation reports into that message's scope.
-- Rationale: @docs/progress-driver.md#adapter-and-codec@.
data ProgressCodec ps failure m bytes = ProgressCodec
  { progressEncode :: forall (st :: ps) (st' :: ps).
                      StateTokenI st
                   => ActiveState st
                   => Message ps st st'
                   -> bytes
    -- ^ An ordinary encoder; it never reports progress.
  , progressDecode :: forall (st :: ps).
                      ActiveState st
                   => ProgressEmitter m
                   -> StateToken st
                   -> m (DecodeStep bytes failure m (SomeMessage st))
    -- ^ Decode one message incrementally, reporting each complete element to
    -- the given emitter as soon as it is parsed.
  }

data ByteSpan = ByteSpan {
    spanStart :: {-# UNPACK #-} !Word,
    spanEnd   :: {-# UNPACK #-} !Word
  }
  deriving (Show, Eq)

-- | Invalid codec boundaries or exceeded opt-in resource bounds.
--
-- A reply longer than the protocol's size limit fails with
-- 'ExceededSizeLimit', as with 'driverWithLimits', unless the scope's message
-- bound is tighter; then it fails with 'ProgressMessageLimit'. Which of the
-- two depends only on the bounds, not on how the reply was split into reads.
-- Decoder failures and the time limit keep their usual exception types.
--
-- Offsets are 'Word's, like a 'ByteSpan''s. Sizes are 'SizeInBytes'; a size
-- that exceeds its bound reports at most 'maxBound'.
data ProgressFailure
  = InvalidProgressRange !Word !Word
  | ProgressBeyondInput !Word !Word
  | ProgressMessageLimit !SizeInBytes !SizeInBytes
    -- ^ The bytes known to belong to the message when it was stopped, which
    -- depend on how it was split into reads, and the scope's message bound,
    -- capped on a 32-bit platform at 'maxBound' less the input-chunk bound.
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
-- Each receive has its own ledger, so an emitter retained past its reply
-- cannot reach a later one.
data CurrentReceive m = CurrentReceive
  { currentScope    :: !(ReceiveScope m)
  , currentBound    :: !Word
    -- ^ The tighter of the scope's message bound and the protocol's size
    -- limit.
  , currentOversize :: Word -> SomeException
    -- ^ The failure of a message longer than 'currentBound', given the bytes
    -- known to belong to it.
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
    -- ^ Receive ownership and terminal handoff phase.
  }

-- | A decoding scope, a decoded reply awaiting terminal acceptance, or
-- permanent closure. Escaped emitters cannot publish into decoded or closed
-- scopes.
data InputPhase = Receiving | Decoded !MessageReceipt | Closed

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
-- The codec's decoder receives one scope-bound emitter per response; it must
-- actually decode elements incrementally.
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
  -> ProgressCodec ps failure m bytes
  -> (bytes -> Bool)
  -- ^ Test whether a chunk contains zero encoded bytes, e.g.
  -- @Data.ByteString.Lazy.null@ for lazy bytestrings. It must agree with the
  -- size limits' 'dataSize': 'True' exactly when 'dataSize' is @0@. The
  -- driver drops a chunk it accepts before the decoder sees it, and publishes
  -- a chunk it rejects as input, so unlike for
  -- 'driverWithLimitsAndObservations', @const False@ is wrong here: an empty
  -- chunk would be published as a zero-byte input.
  -> ProtocolSizeLimits ps bytes
  -- ^ Size limits whose 'dataSize' counts encoded bytes, including in
  -- retained input. It must be additive under concatenation.
  -> ProtocolTimeLimits ps
  -> SizeInBytes
  -- ^ Maximum bytes in one physical input chunk, matching the ingress budget.
  -- It must be positive and less than 'maxChunkBound'. On a 32-bit platform
  -- a message may then be up to 'maxBound' less this bound, over 3 GiB;
  -- see 'ProgressMessageLimit'.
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
progressDriverWithLimits tracer timeoutFn codec nullChunk sizes times chunkLimit
                         getScope sendReturned channel = do
    unless (0 < chunkLimit && chunkLimit < maxChunkBound) $
      throwIO InvalidProgressChunkBound
    observerVar <- newTVarIO (ObserverState 0 Seq.empty Nothing)
    return $ driverWithLimitsAndObservations
               tracer
               (observer observerVar)
               timeoutFn
               (codecFromProgressCodec byteLength observerVar codec)
               nullChunk
               sizes
               times
               channel
  where
    byteLength :: bytes -> Word
    byteLength = dataSize sizes

    -- The largest message bound which leaves room in 'Word' for one more
    -- chunk. It caps the scope's bound only on a 32-bit platform.
    messageCap :: Word
    messageCap = maxBound - fromSizeInBytes chunkLimit

    -- Run each driver observation's part of the receive in progress, or
    -- observe a send.
    observer :: StrictTVar m (ObserverState m)
             -> Tracer m (DriverObservation ps bytes)
    observer observerVar = mkTracer $ \observation -> case observation of
      RecvStarting tok ->
        recvStarting observerVar tok
      RecvAwaiting ->
        withReceive observerVar (receiveAwaitInput . currentScope)
      RecvChunk chunk ->
        withReceive observerVar (recvChunk chunk)
      RecvDecoded ->
        withReceive observerVar (recvDecoded observerVar)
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
        let !protocolBound = sizeLimitForState sizes tok
        scope <- getScope tok
        retainedSpans <- atomically $ do
          -- 'decoded' measured the retained input and trimmed its observations
          -- to it; they can span several reads, and exceed one chunk, when the
          -- previous decoder read past its message's end.
          ObserverState { retainedBytes, retainedSpans } <- readTVar observerVar
          inputVar <- newTVar InputState { suppliedBytes = retainedBytes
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
                              Just $! bounded protocolBound scope inputVar
                          }
          return retainedSpans
        receiveStarted scope
        mapM_ (receiveInput scope) retainedSpans
      where
        -- The tighter bound applies, with its own failure: the scope's
        -- 'ProgressMessageLimit' or the protocol's 'ExceededSizeLimit'.
        bounded :: Word
                -> ReceiveScope m
                -> StrictTVar m InputState
                -> CurrentReceive m
        bounded protocolBound currentScope currentInput
            | currentBound < protocolBound =
                CurrentReceive {
                  currentScope,
                  currentBound,
                  currentOversize =
                    (\n -> toException
                             (ProgressMessageLimit (toSizeInBytes n)
                                                   (toSizeInBytes currentBound))),
                  currentInput
                }
            | otherwise =
                CurrentReceive {
                  currentScope,
                  currentBound    = protocolBound,
                  currentOversize = (const (toException (ExceededSizeLimit tok))),
                  currentInput
                }
          where
            currentBound :: Word
            currentBound =
              min (fromSizeInBytes (progressMessageBytes (receiveLimits currentScope)))
                  messageCap

    -- A nonempty chunk the channel returned: check that it fits one physical
    -- read, protect its publication, take its time and publish it, all before
    -- the decoder sees it. 'watch' stops a reply that outgrows its bound
    -- before the driver reads again, so a read adds to at most that bound.
    recvChunk :: bytes -> CurrentReceive m -> m ()
    recvChunk chunk CurrentReceive { currentScope, currentInput } = do
      let len = byteLength chunk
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

    -- The driver accepted the decoded reply: report its receipt, then close
    -- its receive and retain the observations of the input it left over.
    recvDecoded :: StrictTVar m (ObserverState m)
                -> CurrentReceive m
                -> m ()
    recvDecoded observerVar CurrentReceive { currentScope, currentInput } = do
      decodedState <- readTVarIO currentInput
      (receipt, leftover) <- case inputPhase decodedState of
        Decoded receipt -> return (receipt, retained decodedState)
        _               -> throwIO ProgressScopeClosed
      receiveComplete currentScope receipt (leftover > 0)
      atomically $ do
        state <- readTVar currentInput
        writeTVar currentInput closedState
        writeTVar observerVar
          (ObserverState (retained state) (inputSpans state) Nothing)
      where
        -- 'decoded' advanced the ledger to the reply's end, so the input
        -- supplied beyond it is what the decoder left over.
        retained :: InputState -> Word
        retained state = suppliedBytes state - cursorOffset state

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

-- | The codec the driver decodes with: each decoder reports to the emitter
-- of the receive in progress, and 'watch' follows it to its reply's end.
codecFromProgressCodec
  :: forall ps failure m bytes.
     ( MonadMask m
     , MonadSTM m
     , MonadThrow (STM m)
     )
  => (bytes -> Word)
  -- ^ The number of encoded bytes in a chunk.
  -> StrictTVar m (ObserverState m)
  -> ProgressCodec ps failure m bytes
  -> Codec ps failure m bytes
codecFromProgressCodec byteLength observerVar codec = Codec
    { encode = progressEncode codec
    , decode = \tok -> withReceive observerVar $ \receive ->
        progressDecode codec (emit receive) tok >>= watch receive
    }
  where
    -- The emitter bound to a receive: check an element against the limits
    -- and the supplied input before handing it to the scope.
    emit :: CurrentReceive m -> ProgressEmitter m
    emit CurrentReceive { currentScope,
                          currentBound,
                          currentOversize,
                          currentInput }
         byteSpan@ByteSpan { spanStart = start, spanEnd = end } = mask_ $ do
        (index, observedAt) <- atomically $ do
          state <- readTVar currentInput
          receiving state
          unless (cursorOffset state <= start && start < end) $
            throwSTM (InvalidProgressRange start end)
          unless (end <= currentBound) $
            throwSTM (currentOversize end)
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

    -- Follow a reply's decoder. When it has taken all the input supplied so
    -- far and needs more, the reply is longer than that input: stop it if
    -- that already exceeds its bound, before the driver checks the protocol
    -- limit or reads again. When it is done, record where the reply ends.
    watch :: CurrentReceive m
          -> DecodeStep bytes failure m a
          -> m (DecodeStep bytes failure m a)
    watch receive step = case step of
      DecodePartial k -> pure $ DecodePartial $ \bytes -> do
        step' <- k bytes
        case step' of
          DecodePartial {} -> outgrown receive
          _                -> pure ()
        watch receive step'
      DecodeDone _ rest -> decoded receive rest
                        >> pure step
      DecodeFail _      -> pure step

    outgrown :: CurrentReceive m -> m ()
    outgrown CurrentReceive { currentBound, currentOversize, currentInput } = do
      supplied <- suppliedBytes <$> readTVarIO currentInput
      unless (supplied <= currentBound) $
        throwIO (currentOversize supplied)

    -- Check where the reply ends, before the driver checks the protocol
    -- limit, and record its receipt. The trailing input's observations stay
    -- in the ledger.
    decoded :: CurrentReceive m -> Maybe bytes -> m ()
    decoded CurrentReceive { currentBound, currentOversize, currentInput }
            rest = atomically $ do
      state <- readTVar currentInput
      receiving state
      let remaining = maybe 0 byteLength rest
      unless (remaining <= suppliedBytes state) $
        throwSTM InvalidProgressTrailing
      let consumed = suppliedBytes state - remaining
      unless (consumed <= currentBound) $
        throwSTM (currentOversize consumed)
      (at, next) <- either throwSTM return (advance consumed state)
      -- 'currentBound' is at most the scope's 'SizeInBytes' bound.
      let receipt = MessageReceipt (fromIntegral consumed) at
      writeTVar currentInput next { inputPhase = Decoded receipt }

    receiving :: InputState -> STM m ()
    receiving state = case inputPhase state of
      Receiving -> return ()
      _         -> throwSTM ProgressScopeClosed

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
