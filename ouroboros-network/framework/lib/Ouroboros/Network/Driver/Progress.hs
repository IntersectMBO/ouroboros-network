{-# LANGUAGE BangPatterns          #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE GADTs                 #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE PolyKinds             #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TypeApplications      #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE TypeOperators         #-}

-- | Opt-in element progress and functional observations around the existing
-- 'driverWithLimits'. Protocol codecs supply complete-element boundaries;
-- consumers supply one immutable receive scope per reply.
-- Rationale (repository-root path): @docs/progress-driver.md@.
module Ouroboros.Network.Driver.Progress
  ( WithByteSpan (..)
  , ProgressLimits (..)
  , InputObservation (..)
  , ProgressEvent (..)
  , MessageReceipt (..)
  , ReceiveScope (..)
  , ProgressEmitter
  , ProgressCodec (..)
  , ProgressFailure (..)
  , ProgressState
  , progressTrailingBytes
  , progressDriverWithLimits
  ) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.DeepSeq (NFData)
import Control.Monad (when)
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Tracer (Tracer, traceWith)
import Data.Int (Int64)
import Data.Sequence (Seq, ViewL (..), (|>))
import Data.Sequence qualified as Seq
import Data.Word (Word32, Word64)

import Network.Mux.Timeout (TimeoutFn)
import Network.TypedProtocol.Codec
import Network.TypedProtocol.Core
import Network.TypedProtocol.Driver (Driver (..))

import Ouroboros.Network.Channel
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.Protocol.Codec.Utils (WithByteSpan (..))
import Ouroboros.Network.Util.ShowProxy

-- | Receive-context bounds checked before element callbacks. Message bounds
-- also apply to replies without element progress. Zero elements disables it.
-- Rationale: @docs/progress-driver.md#bounds-and-input-ownership@.
data ProgressLimits = ProgressLimits
  { progressMessageBytes :: !Word32 -- ^ Maximum consumed message bytes.
  , progressElementBytes :: !Word32 -- ^ Maximum encoded bytes per element.
  , progressElements     :: !Word32 -- ^ Maximum number of element callbacks.
  } deriving (Eq, Show)

-- | An input span supplied to this response, including retained trailing input.
-- Its time is observed after the original channel read, before local processing.
data InputObservation = InputObservation
  { inputBytes      :: !Word32 -- ^ Nonzero number of bytes in this span.
  , inputObservedAt :: !Time    -- ^ Original monotonic read-return observation.
  } deriving (Eq, Show)

-- | One complete element whose limits and input boundary have been checked.
data ProgressEvent element = ProgressEvent
  { progressIndex      :: !Word32 -- ^ Zero-based position in this response.
  , progressObservedAt :: !Time    -- ^ Read observation of its final byte.
  , progressElement    :: !(WithByteSpan element)
    -- ^ Candidate and original encoded-byte span relative to the message start.
  } deriving (Eq, Show)

-- | Terminal wire boundary of the original message, independent of when its
-- decoder, tracer or consumer subsequently finishes processing it.
data MessageReceipt = MessageReceipt
  { receiptBytes      :: !Word32 -- ^ Consumed message bytes, excluding trailing input.
  , receiptObservedAt :: !Time    -- ^ Read observation of the final consumed byte.
  } deriving (Eq, Show)

-- | Immutable callbacks and bounds captured before decoding one response.
-- Callbacks run synchronously under masking, must be bounded, and must not wait
-- for storage. Accepted elements remain consumer-owned after any later failure.
-- Rationale: @docs/progress-driver.md#receive-lifetime@.
data ReceiveScope m element = ReceiveScope
  { receiveLimits        :: !ProgressLimits
    -- ^ Request-specific encoded-byte and element bounds.
  , receiveStarted       :: m ()
    -- ^ Begin this pinned response before reporting retained or newly read input.
  , receiveInputStarting :: m ()
    -- ^ Protect publication after nonempty input is available, before taking
    -- its timestamp. Never invoked while the channel read is blocked.
  , receiveInput         :: InputObservation -> m ()
    -- ^ Publish a nonempty input span before decoding it; never re-stamp trailing input.
  , receiveAwaitInput    :: m ()
    -- ^ Decoding exhausted available input. Settle local validation gates before waiting.
  , receiveProgress      :: ProgressEvent element -> m ()
    -- ^ Validate and hand off one complete candidate without waiting for durability.
  , receiveComplete      :: MessageReceipt -> Bool -> m ()
    -- ^ Accept the terminal boundary and report nonempty retained input for the
    -- next reply before returning to typed settlement. No element ingestion.
  , receiveAbort         :: SomeException -> m ()
    -- ^ Clean up once on unsuccessful receive, preserving previously accepted elements.
  }

-- | Codec-supplied complete-element event. Offsets must reflect actual parsing,
-- increase monotonically and refer only to already supplied input.
type ProgressEmitter m element = WithByteSpan element -> m ()

-- | One codec for both directions. Sending only encodes. Decoding receives the
-- scope-bound emitter of the message it decodes, next to its state token, so
-- every decoder continuation reports into that message's scope.
-- Rationale: @docs/progress-driver.md#adapter-and-codec@.
data ProgressCodec ps failure m bytes element = ProgressCodec
  { progressEncode :: forall (st :: ps) (st' :: ps).
                      StateTokenI st
                   => ActiveState st
                   => Message ps st st'
                   -> bytes
    -- ^ An ordinary encoder; it never reports progress.
  , progressDecode :: forall (st :: ps).
                      ActiveState st
                   => ProgressEmitter m element
                   -> StateToken st
                   -> m (DecodeStep bytes failure m (SomeMessage st))
    -- ^ Decode one message incrementally, reporting each complete element to
    -- the given emitter as soon as it is parsed.
  }

-- | Invalid codec boundaries or exceeded opt-in resource bounds.
--
-- A reply longer than the protocol's size limit fails with
-- 'ExceededSizeLimit', as with 'driverWithLimits', unless the scope's message
-- bound is tighter; then it fails with 'ProgressMessageLimit'. Which of the
-- two depends only on the bounds, not on how the reply was split into reads.
-- Decoder failures and the time limit keep their usual exception types.
data ProgressFailure
  = InvalidProgressRange !Int64 !Int64
  | ProgressBeyondInput !Word64 !Word64
  | ProgressMessageLimit !Word64 !Word64
    -- ^ The bytes known to belong to the message when it was stopped, which
    -- depend on how it was split into reads, and the scope's message bound.
  | ProgressElementLimit !Word64 !Word64
  | ProgressCountLimit !Word32
  | ProgressInputLimit !Word64 !Word64
    -- ^ A physical read longer than the input-chunk bound, and the bound.
  | InvalidProgressTrailing
  | ProgressScopeClosed
  deriving (Eq, Show)

instance Exception ProgressFailure

-- | Opaque trailing bytes and the original observations covering them. Pass it
-- unchanged between receives on this driver. Use 'progressTrailingBytes' when
-- returning unused bytes to the ordinary mux runner.
data ProgressState bytes = ProgressState !(Maybe bytes) !(Seq InputObservation)

-- | Unconsumed bytes for the ordinary channel/mux continuation boundary.
progressTrailingBytes :: ProgressState bytes -> Maybe bytes
progressTrailingBytes (ProgressState trailing _) = trailing

-- | Span prefixes are discarded as checked progress advances. At most one span
-- per nonempty input byte is retained, plus the most recent endpoint time.
data InputState bytes = InputState
  { suppliedBytes :: !Word64 -- ^ Widened total bytes supplied to this decoder.
  , cursorOffset  :: !Word64 -- ^ Processed prefix whose span metadata was discarded.
  , cursorTime    :: !(Maybe Time) -- ^ Observation at that prefix's last byte.
  , inputSpans    :: !(Seq InputObservation) -- ^ Observations for the remaining suffix.
  , elementCount  :: !Word32 -- ^ Checked callbacks; incremented only below the count cap.
  , inputPhase    :: !(InputPhase bytes) -- ^ Receive ownership and terminal handoff phase.
  }

-- | A decoding scope, a decoded reply awaiting terminal acceptance, or permanent
-- closure. Escaped emitters cannot publish into decoded or closed scopes.
data InputPhase bytes = Receiving | Decoded !MessageReceipt !(ProgressState bytes) | Closed

-- | Receive through 'driverWithLimits' with checked progress and
-- observations; send and trace as it does, observing send completion.
-- Physical reads must fit the positive input-chunk bound. The ordinary protocol
-- size limits must count encoded bytes. Scope acquisition runs masked to protect
-- the handoff into the driver's abort handler. Before it returns, the scope
-- provider must undo any partial acquisition on failure. Once it returns, the
-- driver owns abort cleanup. A provider that only reads an existing scope has
-- no additional partial acquisition to undo.
-- The codec's decoder receives one scope-bound emitter per response; it must
-- actually decode elements incrementally.
-- Rationale: @docs/progress-driver.md#adapter-and-codec@ and
-- @docs/progress-driver.md#receive-lifetime@.
progressDriverWithLimits
  :: forall ps (pr :: PeerRole) failure element bytes m.
     ( MonadMask m, MonadSTM m, MonadThrow (STM m), MonadMonotonicTime m, MonadEvaluate m
     , ShowProxy ps
     , forall (st :: ps) tok. tok ~ StateToken st => Show tok
     , NFData failure, Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> TimeoutFn m
  -> ProgressCodec ps failure m bytes element
  -> ProtocolSizeLimits ps bytes
  -- ^ Size limits whose 'dataSize' counts encoded bytes, including in
  -- retained input. It must be additive under concatenation.
  -> ProtocolTimeLimits ps
  -> Word32
  -- ^ Maximum bytes in one physical input chunk, matching the ingress budget.
  -> (forall (st :: ps). StateToken st -> m (ReceiveScope m element))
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
  -> Driver ps pr (ProgressState bytes) m
progressDriverWithLimits tracer timeoutFn codec sizes times chunkLimit getScope sent
                         channel@Channel { send = channelSend } = Driver
    { initialDState = ProgressState Nothing Seq.empty
    , sendMessage = send
    , recvMessage = receive
    }
  where
    -- Encode, send and trace as 'driverWithLimits' does, observing
    -- completion after the ordinary channel send returns.
    send :: forall (st :: ps) (st' :: ps).
            (StateTokenI st, ActiveState st)
         => WeHaveAgencyProof pr st
         -> Message ps st st' -> m ()
    send !_ msg = do
      mask $ \restore -> do
        restore (channelSend (progressEncode codec msg))
        observedAt <- getMonotonicTime
        sent (AnyMessage msg) observedAt
      traceWith tracer (TraceSendMsg (AnyMessage msg))

    byteLength :: bytes -> Word64
    byteLength = fromIntegral . dataSize sizes

    receive :: forall (st :: ps). (StateTokenI st, ActiveState st)
            => TheyHaveAgencyProof pr st
            -> ProgressState bytes
            -> m (SomeMessage st, ProgressState bytes)
    receive agency (ProgressState trailing spans) = mask $ \restore -> do
        let supplied = maybe 0 byteLength trailing
        -- Allocate private bookkeeping before taking scope ownership. Once
        -- getScope returns, only pure setup precedes the installed handler.
        stateVar <- newTVarIO (InputState supplied 0 Nothing spans 0 Receiving)
        scope <- getScope (stateToken @st)
        let configured = receiveLimits scope
            scopeBound = word32to64 (progressMessageBytes configured)
            protocolBound = fromIntegral (sizeLimitForState sizes (stateToken @st))
            -- Take the minimum while widened; the configured Word32 bound
            -- proves the subsequent narrowing safe even for a native Word max.
            messageLimit = min scopeBound protocolBound
            limits = configured { progressMessageBytes = fromIntegral messageLimit }
            -- The tighter bound's failure: the scope's 'ProgressMessageLimit',
            -- or the protocol's 'ExceededSizeLimit', which also wins a tie.
            oversize :: Word64 -> SomeException
            oversize n
              | scopeBound < protocolBound = toException (ProgressMessageLimit n scopeBound)
              | otherwise                  = toException (ExceededSizeLimit (stateToken @st))
            driver :: Driver ps pr (Maybe bytes) m
            driver = driverWithLimits
                       tracer
                       timeoutFn
                       (scopedCodec stateVar scope limits oversize)
                       sizes
                       times
                       (input stateVar scope)
        flip catch (abort stateVar scope) $ do
          when (chunkLimit == 0 || supplied > word32to64 chunkLimit
                || sum (fmap (word32to64 . inputBytes) spans) /= supplied) (throwIO InvalidProgressTrailing)
          receiveStarted scope
          mapM_ (receiveInput scope) spans
          (message, _) <- restore (recvMessage driver agency trailing)
          (receipt, next) <- atomically $ do
            state <- readTVar stateVar
            case inputPhase state of
              Decoded receipt next -> pure (receipt, next)
              _                    -> throwSTM ProgressScopeClosed
          receiveComplete scope receipt (maybe False ((> 0) . byteLength) (progressTrailingBytes next))
          atomically $ writeTVar stateVar closedState
          pure (message, next)
      where
        -- Close the scope and invoke its abort callback, unless it is already
        -- closed, then rethrow.
        abort :: StrictTVar m (InputState bytes)
              -> ReceiveScope m element
              -> SomeException
              -> m b
        abort stateVar scope err = do
          owned <- atomically $ do
            state <- readTVar stateVar
            case inputPhase state of
              Closed -> pure False
              _      -> writeTVar stateVar closedState >> pure True
          when owned (receiveAbort scope err)
          throwIO err

        -- The codec for this receive: its decoder reports elements through
        -- 'emit', and 'finishStep' records where the message ends.
        scopedCodec :: StrictTVar m (InputState bytes)
                    -> ReceiveScope m element
                    -> ProgressLimits
                    -> (Word64 -> SomeException)
                    -> Codec ps failure m bytes
        scopedCodec stateVar scope limits oversize = Codec
          { encode = progressEncode codec
          , decode = \tok -> progressDecode codec (emit stateVar scope limits oversize) tok
                         >>= finishStep stateVar limits oversize
          }

        -- The emitter bound to this receive: check an element against the
        -- limits and the supplied input before handing it to the scope.
        emit :: StrictTVar m (InputState bytes)
             -> ReceiveScope m element
             -> ProgressLimits
             -> (Word64 -> SomeException)
             -> ProgressEmitter m element
        emit stateVar scope limits oversize element@(WithByteSpan (_, rawStart, rawEnd)) = mask_ $ do
          (index, observedAt) <- atomically $ do
            state <- readTVar stateVar
            case inputPhase state of
              Receiving -> pure ()
              _         -> throwSTM ProgressScopeClosed
            when (rawStart < 0 || rawEnd <= rawStart) $
              throwSTM (InvalidProgressRange rawStart rawEnd)
            let start = fromIntegral rawStart
                end = fromIntegral rawEnd
            when (start < cursorOffset state) $
              throwSTM (InvalidProgressRange rawStart rawEnd)
            when (end > word32to64 (progressMessageBytes limits)) $
              throwSTM (oversize end)
            when (end - start > word32to64 (progressElementBytes limits)) $
              throwSTM (ProgressElementLimit (end - start) (word32to64 (progressElementBytes limits)))
            when (elementCount state >= progressElements limits) $
              throwSTM (ProgressCountLimit (progressElements limits))
            (at, next) <- either throwSTM pure (advance end state)
            writeTVar stateVar next { elementCount = elementCount state + 1 }
            pure (elementCount state, at)
          receiveProgress scope (ProgressEvent index observedAt element)

        -- The channel 'driverWithLimits' reads in this receive: each
        -- nonempty read is checked, timestamped and published before it is
        -- decoded.
        input :: StrictTVar m (InputState bytes)
              -> ReceiveScope m element
              -> Channel m bytes
        input stateVar scope = channel { recv = mask $ \restoreRead -> do
          receiveAwaitInput scope
          let readNonempty = do
                bytes <- restoreRead (recv channel)
                case byteLength <$> bytes of
                  -- An empty read carries no input: read again. This loop
                  -- relies on 'recv channel' blocking until it has input, as
                  -- mux's recv does: a 'recv' that kept returning empty input
                  -- would make it spin.
                  Just 0 -> readNonempty
                  Just len -> do
                    when (len > word32to64 chunkLimit) (throwIO (ProgressInputLimit len (word32to64 chunkLimit)))
                    receiveInputStarting scope
                    observedAt <- getMonotonicTime
                    atomically $ do
                      state <- readTVar stateVar
                      case inputPhase state of
                        Receiving -> pure ()
                        _         -> throwSTM ProgressScopeClosed
                      -- 'finishStep' stops a message that outgrows its bound
                      -- before the next read, so the supplied bytes stay
                      -- below that Word32 bound plus one Word32 chunk.
                      writeTVar stateVar state
                        { suppliedBytes = suppliedBytes state + len
                        , inputSpans = inputSpans state |> InputObservation (fromIntegral len) observedAt }
                    receiveInput scope (InputObservation (fromIntegral len) observedAt)
                    pure bytes
                  Nothing -> pure Nothing
          readNonempty }

        -- Stop a message that outgrows its bound, and record where it ends
        -- once the decoder finishes, both before the driver's own checks;
        -- 'driverWithLimits' keeps its input, timeout, tracing and final
        -- protocol-size-check loops.
        finishStep :: StrictTVar m (InputState bytes)
                   -> ProgressLimits
                   -> (Word64 -> SomeException)
                   -> DecodeStep bytes failure m a
                   -> m (DecodeStep bytes failure m a)
        finishStep stateVar limits oversize step = case step of
          DecodePartial more -> pure $ DecodePartial $ \bytes -> do
            next <- more bytes
            case next of
              DecodePartial {} -> outgrown stateVar limits oversize
              _                -> pure ()
            finishStep stateVar limits oversize next
          DecodeFail failure -> pure (DecodeFail failure)
          DecodeDone _ rest -> do
            atomically $ do
              state <- readTVar stateVar
              case inputPhase state of
                Receiving -> pure ()
                _         -> throwSTM ProgressScopeClosed
              let remaining = maybe 0 byteLength rest
              when (remaining > suppliedBytes state) (throwSTM InvalidProgressTrailing)
              let consumed = suppliedBytes state - remaining
              when (consumed > word32to64 (progressMessageBytes limits)) $
                throwSTM (oversize consumed)
              (at, next) <- either throwSTM pure (advance consumed state)
              let receipt = MessageReceipt (fromIntegral consumed) at
                  trailingState = ProgressState rest (inputSpans next)
              writeTVar stateVar next { inputPhase = Decoded receipt trailingState }
            pure step

        -- The decoder has taken all the input supplied so far and needs more,
        -- so the message is longer than that input: stop it if that already
        -- exceeds its bound, before the driver checks the protocol limit or
        -- reads again.
        outgrown :: StrictTVar m (InputState bytes)
                 -> ProgressLimits
                 -> (Word64 -> SomeException)
                 -> m ()
        outgrown stateVar limits oversize = do
          supplied <- suppliedBytes <$> readTVarIO stateVar
          when (supplied > word32to64 (progressMessageBytes limits)) $
            throwIO (oversize supplied)

word32to64 :: Word32 -> Word64
word32to64 = fromIntegral

closedState :: InputState bytes
closedState = InputState 0 0 Nothing Seq.empty 0 Closed

-- Resolve the final byte and discard its processed metadata prefix. Retaining
-- the endpoint permits a terminal coincident with the final element boundary.
advance :: Word64 -> InputState bytes -> Either ProgressFailure (Time, InputState bytes)
advance end state
  | end == cursorOffset state, Just at <- cursorTime state = Right (at, state)
  | end <= cursorOffset state || end > suppliedBytes state =
      Left (ProgressBeyondInput end (suppliedBytes state))
  | otherwise = do
      (at, rest) <- walk (end - cursorOffset state) (inputSpans state)
      pure (at, state { cursorOffset = end, cursorTime = Just at, inputSpans = rest })
  where
    walk :: Word64
         -> Seq InputObservation
         -> Either ProgressFailure (Time, Seq InputObservation)
    walk n spans = case Seq.viewl spans of
      EmptyL -> Left InvalidProgressTrailing
      InputObservation len32 at :< rest ->
        let len = word32to64 len32 in
        if n < len
          then Right (at, InputObservation (fromIntegral (len - n)) at Seq.<| rest)
          else if n == len then Right (at, rest) else walk (n - len) rest
