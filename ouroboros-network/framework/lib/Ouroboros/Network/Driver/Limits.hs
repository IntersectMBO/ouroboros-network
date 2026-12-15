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
{-# LANGUAGE UndecidableInstances  #-}

-- | Drivers for running 'Peer's.
--
module Ouroboros.Network.Driver.Limits
  ( -- * Limits
    ProtocolSizeLimits (..)
  , ProtocolTimeLimits (..)
  , ProtocolTimeLimitsWithRnd (..)
  , ProtocolLimitFailure (..)
    -- * Normal peers
  , runPeerWithLimits
  , runPipelinedPeerWithLimits
  , runPeerWithLimitsRnd
  , runPipelinedPeerWithLimitsRnd
  , runAnnotatedPeerWithLimits
  , runPipelinedAnnotatedPeerWithLimits
    -- TODO:
    -- runAnnotatedPeerWithLimitsRnd
    -- runPipelinedAnnotatedPeerWithLimitsRnd
  , TraceSendRecv (..)
    -- * Driver utilities
  , driverWithLimits
  , driverWithLimitsAndObservations
  , DriverObservation (..)
  , driverWithLimitsRnd
  , annotatedDriverWithLimits
    -- TODO:
    -- annotedDriverWithLimitsRnd
  , runConnectedPeersWithLimits
  , runConnectedPipelinedPeersWithLimits
  , runConnectedPeersWithLimitsRnd
  , runConnectedPipelinedPeersWithLimitsRnd
  ) where

import Data.Bifunctor (first)
import Data.Functor.Identity
import Data.Maybe (fromMaybe)
import GHC.Stack
import System.Random

import Control.DeepSeq (NFData, force)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadSTM
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTimer.SI
import Control.Tracer (Tracer (..), contramap, traceWith)

import Network.Mux.Timeout
import Network.TypedProtocol.Codec
import Network.TypedProtocol.Core
import Network.TypedProtocol.Driver
import Network.TypedProtocol.Peer

import Ouroboros.Network.Channel
import Ouroboros.Network.Driver.Simple
import Ouroboros.Network.Protocol.Limits
import Ouroboros.Network.Util.ShowProxy


mkDriverWithLimits
  :: forall ps (pr :: PeerRole) failure bytes m f annotator.
     ( MonadThrow m
     , ShowProxy ps
     , forall (st' :: ps) tok. tok ~ StateToken st' => Show tok
     , Show failure
     )
  => (forall a.
           Word
        -> (bytes -> Word)
        -> Channel m bytes
        -> Maybe bytes
        -> DecodeStep bytes failure m (f a)
        -> m (Either (Maybe failure) (a, Maybe bytes))
     )
  -- ^ run incremental decoder against a channel
  --

  -> (forall (st :: ps). annotator st -> f (SomeMessage st))
  -- ^ transform annotator to a container holding the decoded
  -- message

  -> Tracer m (TraceSendRecv ps)
  -> TimeoutFn m
  -> CodecF ps failure m annotator bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> Driver ps pr (Maybe bytes) m
mkDriverWithLimits runDecodeStep nat tracer
                   timeoutFn
                   Codec{encode, decode}
                   ProtocolSizeLimits{sizeLimitForState, dataSize}
                   ProtocolTimeLimits{timeLimitForState}
                   channel@Channel{send} =
    Driver { sendMessage, recvMessage, initialDState = Nothing }
  where
    sendMessage :: forall (st :: ps) (st' :: ps).
                   StateTokenI st
                => ActiveState st
                => WeHaveAgencyProof pr st
                -> Message ps st st'
                -> m ()
    sendMessage !_ msg = do
      send (encode msg)
      traceWith tracer (TraceSendMsg (AnyMessage msg))


    recvMessage :: forall (st :: ps).
                   StateTokenI st
                => ActiveState st
                => TheyHaveAgencyProof pr st
                -> Maybe bytes
                -> m (SomeMessage st, Maybe bytes)
    recvMessage !_ trailing = do
      let tok = stateToken
      decoder <- decode tok
      let sizeLimit = sizeLimitForState @st stateToken
          timeLimit = fromMaybe (-1) (timeLimitForState @st stateToken)
      result  <- timeoutFn timeLimit $
                   runDecodeStep sizeLimit dataSize
                                 channel trailing (nat <$> decoder)

      case result of
        Just (Right x@(SomeMessage msg, _trailing')) -> do
          traceWith tracer (TraceRecvMsg (AnyMessage msg))
          return x
        Just (Left (Just failure)) -> throwIO (DecoderFailure tok failure)
        Just (Left Nothing)        -> throwIO (ExceededSizeLimit tok)
        Nothing                    -> throwIO (ExceededTimeLimit tok)


driverWithLimits
  :: forall ps (pr :: PeerRole) failure bytes m.
     ( MonadEvaluate m
     , MonadThrow m
     , ShowProxy ps
     , forall (st' :: ps) tok. tok ~ StateToken st' => Show tok
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> TimeoutFn m
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> Driver ps pr (Maybe bytes) m
driverWithLimits = mkDriverWithLimits runDecoderWithLimit Identity


annotatedDriverWithLimits
  :: forall ps (pr :: PeerRole) failure bytes m.
     ( MonadEvaluate m
     , MonadThrow m
     , Monoid bytes
     , ShowProxy ps
     , forall (st' :: ps) tok. tok ~ StateToken st' => Show tok
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> TimeoutFn m
  -> AnnotatedCodec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> Driver ps pr (Maybe bytes) m
annotatedDriverWithLimits = mkDriverWithLimits runAnnotatedDecoderWithLimit runAnnotator


-- | What 'driverWithLimitsAndObservations' reports to its observation
-- tracer, at fixed points of each receive and send, and the events its
-- codec's decoder reports.
--
-- Each receive starts with 'RecvStarting' and ends with 'RecvDecoded' or
-- 'RecvFailed'; 'RecvFailed' also follows a 'RecvDecoded' whose observer
-- throws.  In between, each wait for input is a 'RecvAwaiting', followed by
-- a 'RecvChunk' for the non-empty chunk the channel returns, and the decoder
-- reports its events as 'RecvCodecEvent's.
--
-- 'SendReturned' is observed in the sending thread.  In a pipelined peer it
-- is not ordered with the receive observations, not even with those of the
-- reply to the same message: the reply can be received before 'send'
-- returns.
--
data DriverObservation ps ev bytes where
    -- | 'recvMessage' starts receiving a message in this state.  The decoder
    -- first gets the input the previous message left over.
    RecvStarting   :: forall ps (st :: ps) ev bytes.
                      ActiveState st
                   => StateToken st
                   -> DriverObservation ps ev bytes

    -- | The decoder needs more input: the driver is about to wait for the
    -- channel.
    RecvAwaiting   :: DriverObservation ps ev bytes

    -- | The channel returned this non-empty chunk, which the decoder has not
    -- seen yet.
    RecvChunk      :: bytes -> DriverObservation ps ev bytes

    -- | The decoder reported this event.
    RecvCodecEvent :: ev -> DriverObservation ps ev bytes

    -- | The message was decoded, passed the size limit and was traced.  The
    -- decoder left this input over, which the next receive's decoder gets
    -- first.
    RecvDecoded    :: Maybe bytes -> DriverObservation ps ev bytes

    -- | The receive failed with this exception, which the driver rethrows.
    RecvFailed     :: SomeException -> DriverObservation ps ev bytes

    -- | The channel's 'send' returned for this message.
    SendReturned   :: AnyMessage ps -> DriverObservation ps ev bytes


-- | 'driverWithLimits' which also reports each receive and send, and the
-- events its codec's decoder reports, to an observation tracer: see
-- 'DriverObservation'.
--
-- The codec is built once, with the callback which reports an event as
-- 'RecvCodecEvent'.  The callback serves every receive, so a codec must call
-- it only from the decoder of the message it decodes: an event reported
-- outside that decoder is attributed to whichever receive is in progress, if
-- any.
--
-- The driver runs the observation tracer synchronously, in its own thread,
-- with asynchronous exceptions masked; a codec event is observed masked too.
-- Only the channel, the codec and the 'TraceSendRecv' tracer run unmasked.
-- The failure handler is in place before 'RecvStarting', and a chunk that was
-- read is always observed.  So each receive that starts ends in 'RecvDecoded'
-- or 'RecvFailed', even when an asynchronous exception interrupts it.  An
-- observer that throws fails the receive or the send; if it throws on
-- 'RecvFailed', its exception replaces the original one.  An observation
-- tracer that defers or drops observations loses these guarantees.
--
-- An empty read carries no input, so the driver reads again without telling
-- the observer.  The channel's 'recv' must block until it has input, as
-- mux's does, rather than keep returning empty input.
--
driverWithLimitsAndObservations
  :: forall ps (pr :: PeerRole) ev failure bytes m.
     ( MonadEvaluate m
     , MonadMask m
     , ShowProxy ps
     , forall (st' :: ps) tok. tok ~ StateToken st' => Show tok
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> Tracer m (DriverObservation ps ev bytes)
  -> TimeoutFn m
  -> ((ev -> m ()) -> Codec ps failure m bytes)
  -- ^ The codec, given the callback its decoder reports events to.
  -> (bytes -> Bool)
  -- ^ Test whether a channel chunk is empty. This runs under masking. The
  -- driver drops a chunk it accepts and reads again, so it must never accept
  -- a nonempty chunk. A chunk it rejects reaches the observer as 'RecvChunk'
  -- and then the decoder. Use @const False@ for an identity codec where every
  -- chunk is a message.
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> Driver ps pr (Maybe bytes) m
driverWithLimitsAndObservations tracer observer timeoutFn
                                mkCodec
                                nullChunk
                                sizes times
                                channel@Channel{send, recv} =
    Driver { sendMessage   = sendMessageObserved
           , recvMessage   = recvMessageObserved
           , initialDState = Nothing
           }
  where
    -- The codec, whose decoder events are observed.
    codec :: Codec ps failure m bytes
    codec = mkCodec (mask_ . traceWith observer . RecvCodecEvent)

    -- Receive with 'driverWithLimits', over a channel whose reads are
    -- observed.
    driver :: Driver ps pr (Maybe bytes) m
    driver = driverWithLimits tracer timeoutFn codec sizes times
                              channel { recv = recvObservedChunk }
      where
        -- Observe the wait, then read until the channel returns input.  An
        -- empty read carries no input: read again.  This loop relies on 'recv'
        -- blocking until it has input, as mux's 'recv' does: a 'recv' that kept
        -- returning empty input would make it spin.
        recvObservedChunk :: m (Maybe bytes)
        recvObservedChunk = mask $ \restore -> do
          traceWith observer RecvAwaiting
          let readNonempty = do
                chunk <- restore recv
                case chunk of
                  Just bytes
                    | nullChunk bytes ->
                      readNonempty

                    | otherwise -> do
                      traceWith observer (RecvChunk bytes)
                      return chunk
                  Nothing -> return Nothing
          readNonempty

    sendMessageObserved
      :: forall (st :: ps) (st' :: ps).
         StateTokenI st
      => ActiveState st
      => WeHaveAgencyProof pr st
      -> Message ps st st'
      -> m ()
    sendMessageObserved !_ msg = do
      mask $ \restore -> do
        restore (send (encode codec msg))
        traceWith observer (SendReturned (AnyMessage msg))
      traceWith tracer (TraceSendMsg (AnyMessage msg))

    recvMessageObserved
      :: forall (st :: ps).
         StateTokenI st
      => ActiveState st
      => TheyHaveAgencyProof pr st
      -> Maybe bytes
      -> m (SomeMessage st, Maybe bytes)
    recvMessageObserved proof trailing =
        mask $ \restore -> flip catch failed $ do
          traceWith observer (RecvStarting (stateToken @st))
          result@(_, trailing') <- restore (recvMessage driver proof trailing)
          traceWith observer (RecvDecoded trailing')
          return result
      where
        failed :: SomeException -> m (SomeMessage st, Maybe bytes)
        failed e = do
          traceWith observer (RecvFailed e)
          throwIO e


mkDriverWithLimitsRnd
  :: forall ps (pr :: PeerRole) failure bytes m f annotator.
     ( MonadThrow m
     , ShowProxy ps
     , forall (st' :: ps) tok. tok ~ StateToken st' => Show tok
     , Show failure
     , HasCallStack
     )
  => (forall a.
           HasCallStack
        => Word
        -> (bytes -> Word)
        -> Channel m bytes
        -> Maybe bytes
        -> DecodeStep bytes failure m (f a)
        -> m (Either (Maybe failure) (a, Maybe bytes))
     )
  -- ^ run incremental decoder against a channel
  --

  -> (forall (st :: ps). annotator st -> f (SomeMessage st))
  -- ^ transform annotator to a container holding the decoded
  -- message

  -> Tracer m (TraceSendRecv ps)
  -> TimeoutFn m
  -> StdGen
  -> CodecF ps failure m annotator bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimitsWithRnd ps
  -> Channel m bytes
  -> Driver ps pr (Maybe bytes, StdGen) m
mkDriverWithLimitsRnd runDecodeStep nat tracer timeoutFn rnd0
                      Codec{encode, decode}
                      ProtocolSizeLimits{sizeLimitForState, dataSize}
                      ProtocolTimeLimitsWithRnd{timeLimitForStateWithRnd}
                      channel@Channel{send} =
    Driver { sendMessage, recvMessage, initialDState = (Nothing, rnd0) }
  where
    sendMessage :: forall (st :: ps) (st' :: ps).
                   StateTokenI st
                => ActiveState st
                => WeHaveAgencyProof pr st
                -> Message ps st st'
                -> m ()
    sendMessage !_ msg = do
      send (encode msg)
      traceWith tracer (TraceSendMsg (AnyMessage msg))


    recvMessage :: forall (st :: ps).
                   StateTokenI st
                => ActiveState st
                => TheyHaveAgencyProof pr st
                -> (Maybe bytes, StdGen)
                -> m (SomeMessage st, (Maybe bytes, StdGen))
    recvMessage !_ (trailing, !rnd) = do
      let tok = stateToken
      decoder <- decode tok
      let sizeLimit = sizeLimitForState @st stateToken
          (timeLimit, rnd') = first (fromMaybe (-1))
                            $ timeLimitForStateWithRnd @st stateToken rnd
      result  <- timeoutFn timeLimit $
                   runDecodeStep sizeLimit dataSize
                                 channel trailing (nat <$> decoder)

      case result of
        Just (Right (x@(SomeMessage msg), trailing')) -> do
          traceWith tracer (TraceRecvMsg (AnyMessage msg))
          return (x, (trailing', rnd'))
        Just (Left (Just failure)) -> throwIO (DecoderFailure tok failure)
        Just (Left Nothing)        -> throwIO (ExceededSizeLimit tok)
        Nothing                    -> throwIO (ExceededTimeLimit tok)


-- | Like 'driverWithLimits' but gives access to `StdGen` to generate
-- `ProtocolTimeouts` for the next state.
--
driverWithLimitsRnd :: forall ps (pr :: PeerRole) failure bytes m.
                       ( MonadEvaluate m
                       , MonadThrow m
                       , ShowProxy ps
                       , forall (st' :: ps) tok. tok ~ StateToken st' => Show tok
                       , Show failure
                       , NFData failure
                       , HasCallStack
                       )
                    => Tracer m (TraceSendRecv ps)
                    -> TimeoutFn m
                    -> StdGen
                    -> Codec ps failure m bytes
                    -> ProtocolSizeLimits ps bytes
                    -> ProtocolTimeLimitsWithRnd ps
                    -> Channel m bytes
                    -> Driver ps pr (Maybe bytes, StdGen) m
driverWithLimitsRnd = mkDriverWithLimitsRnd runDecoderWithLimit Identity


runDecoderWithLimit
    :: forall m bytes failure a.
       ( Monad m
       , MonadEvaluate m
       , NFData failure
       )
    => Word
    -- ^ message size limit
    -> (bytes -> Word)
    -- ^ byte size
    -> Channel m bytes
    -> Maybe bytes
    -> DecodeStep bytes failure m (Identity a)
    -> m (Either (Maybe failure) (a, Maybe bytes))
runDecoderWithLimit limit size Channel{recv} trailing0 step =
    go 0 trailing0 step
  where
    -- Our strategy here is as follows...
    --
    -- We of course want to enforce the maximum data limit, but we also want to
    -- detect and report when we exceed the limit rather than having it be
    -- misclassified as a generic decode error. For example if we simply limited
    -- the decoder input to the maximum size then the failure would be reported
    -- as an unexpected end of input, rather than that the size limit was
    -- exceeded.
    --
    -- So our strategy is to allow the last chunk of input to exceed the limit.
    -- This leaves just one special case: if the decoder finishes with that
    -- final chunk, we must check if it consumed too much of the final chunk.
    --
    go :: Word        -- ^ size of consumed input so far
       -> Maybe bytes -- ^ any trailing data
       -> DecodeStep bytes failure m (Identity a)
       -> m (Either (Maybe failure) (a, Maybe bytes))

    go !sz trailing (DecodePartial k)
      | sz > limit = return (Left Nothing)
      | otherwise  = case trailing of
                       Nothing -> do mbs <- recv
                                     let !sz' = sz + maybe 0 size mbs
                                     go sz' Nothing =<< k mbs
                       Just bs -> do let sz' = sz + size bs
                                     go sz' Nothing =<< k (Just bs)

    go !sz !_ (DecodeDone (Identity x) trailing)
      | let sz' = sz - maybe 0 size trailing
      , sz' > limit = return (Left Nothing)
      | otherwise   = return (Right (x, trailing))

    go !_ !_ (DecodeFail failure) =
      Left . Just <$> evaluate (force failure)


runAnnotatedDecoderWithLimit
    :: forall m bytes failure a.
       ( Monad m
       , MonadEvaluate m
       , Monoid bytes
       , NFData failure
       )
    => Word
    -- ^ message size limit
    -> (bytes -> Word)
    -- ^ byte size
    -> Channel m bytes
    -> Maybe bytes
    -> DecodeStep bytes failure m (bytes -> a)
    -> m (Either (Maybe failure) (a, Maybe bytes))
runAnnotatedDecoderWithLimit limit size Channel{recv} =
    go mempty 0
  where
    -- Our strategy here is as follows...
    --
    -- We of course want to enforce the maximum data limit, but we also want to
    -- detect and report when we exceed the limit rather than having it be
    -- misclassified as a generic decode error. For example if we simply limited
    -- the decoder input to the maximum size then the failure would be reported
    -- as an unexpected end of input, rather than that the size limit was
    -- exceeded.
    --
    -- So our strategy is to allow the last chunk of input to exceed the limit.
    -- This leaves just one special case: if the decoder finishes with that
    -- final chunk, we must check if it consumed too much of the final chunk.
    --
    go :: [bytes]     -- ^ accumulation of chunks received from the network
       -> Word        -- ^ size of consumed input so far
       -> Maybe bytes -- ^ any trailing data
       -> DecodeStep bytes failure m (bytes -> a)
       -> m (Either (Maybe failure) (a, Maybe bytes))


    go !_ !sz !_ DecodePartial {} | sz > limit =
      return (Left Nothing)

    go !bytes !sz (Just trailing) (DecodePartial k) = do
      let sz' = sz + size trailing
      step <- k (Just trailing)
      go (trailing : bytes) sz' Nothing step

    go !bytes !sz Nothing (DecodePartial k) = do
      mbs <- recv
      let !sz' = sz + maybe 0 size mbs
      step <- k mbs
      go (case mbs of
            Nothing -> bytes
            Just bs -> bs : bytes)
         sz' Nothing step

    go !bytes !sz !_ (DecodeDone f trailing)
      | let sz' = sz - maybe 0 size trailing
      , sz' > limit = return (Left Nothing)
      | otherwise   = return (Right (f (mconcat $ reverse bytes), trailing))

    go !_ !_ !_ (DecodeFail failure) =
      Left . Just <$> evaluate (force failure)


-- | Run a peer with limits.
--
runPeerWithLimits
  :: forall ps (st :: ps) pr failure bytes m a .
     ( MonadAsync m
     , MonadEvaluate m
     , MonadFork m
     , MonadMask m
     , MonadThrow (STM m)
     , MonadTimer m
     , ShowProxy ps
     , forall (st' :: ps) stok. stok ~ StateToken st' => Show stok
     , NFData a
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> Peer ps pr NonPipelined st m a
  -> m (a, Maybe bytes)
runPeerWithLimits tracer codec slimits tlimits channel peer =
    withTimeoutSerial $ \timeoutFn ->
      let driver = driverWithLimits tracer timeoutFn codec slimits tlimits channel
      in runPeerWithDriver driver peer


-- | Run an peer with annotated codec & limits.
--
runAnnotatedPeerWithLimits
  :: forall ps (st :: ps) pr failure bytes m a .
     ( MonadAsync m
     , MonadEvaluate m
     , MonadFork m
     , MonadMask m
     , MonadThrow (STM m)
     , MonadTimer m
     , Monoid bytes
     , ShowProxy ps
     , forall (st' :: ps) stok. stok ~ StateToken st' => Show stok
     , NFData a
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> AnnotatedCodec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> Peer ps pr NonPipelined st m a
  -> m (a, Maybe bytes)
runAnnotatedPeerWithLimits tracer codec slimits tlimits channel peer =
    withTimeoutSerial $ \timeoutFn ->
      let driver = annotatedDriverWithLimits tracer timeoutFn codec slimits tlimits channel
      in runPeerWithDriver driver peer


-- | Run a peer with limits.  'ProtocolTimeLimits' have access to
-- a pseudorandom generator.
--
runPeerWithLimitsRnd
  :: forall ps (st :: ps) pr failure bytes m a .
     ( MonadAsync m
     , MonadEvaluate m
     , MonadFork m
     , MonadMask m
     , MonadThrow (STM m)
     , MonadTimer m
     , ShowProxy ps
     , forall (st' :: ps) stok. stok ~ StateToken st' => Show stok
     , NFData a
     , NFData failure
     , Show failure
     , HasCallStack
     )
  => Tracer m (TraceSendRecv ps)
  -> StdGen
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimitsWithRnd ps
  -> Channel m bytes
  -> Peer ps pr NonPipelined st m a
  -> m (a, Maybe bytes)
runPeerWithLimitsRnd tracer rnd codec slimits tlimits channel peer =
    withTimeoutSerial $ \timeoutFn ->
      let driver = driverWithLimitsRnd tracer timeoutFn rnd codec slimits tlimits channel
      in     (\(a, (trailing, _)) -> (a, trailing))
         <$> runPeerWithDriver driver peer


-- | Run a pipelined peer with the given channel via the given codec.
--
-- This runs the peer to completion (if the protocol allows for termination).
--
-- Unlike normal peers, running pipelined peers rely on concurrency, hence the
-- 'MonadAsync' constraint.
--
runPipelinedPeerWithLimits
  :: forall ps (st :: ps) pr failure bytes m a.
     ( MonadAsync m
     , MonadEvaluate m
     , MonadFork m
     , MonadMask m
     , MonadTimer m
     , MonadThrow (STM m)
     , ShowProxy ps
     , forall (st' :: ps) stok. stok ~ StateToken st' => Show stok
     , NFData a
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> PeerPipelined ps pr st m a
  -> m (a, Maybe bytes)
runPipelinedPeerWithLimits tracer codec slimits tlimits channel peer =
    withTimeoutSerial $ \timeoutFn ->
      let driver = driverWithLimits tracer timeoutFn codec slimits tlimits channel
      in runPipelinedPeerWithDriver driver peer


runPipelinedAnnotatedPeerWithLimits
  :: forall ps (st :: ps) pr failure bytes m a.
     ( MonadAsync m
     , MonadEvaluate m
     , MonadFork m
     , MonadMask m
     , MonadTimer m
     , MonadThrow (STM m)
     , Monoid bytes
     , ShowProxy ps
     , forall (st' :: ps) stok. stok ~ StateToken st' => Show stok
     , NFData a
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> AnnotatedCodec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Channel m bytes
  -> PeerPipelined ps pr st m a
  -> m (a, Maybe bytes)
runPipelinedAnnotatedPeerWithLimits tracer codec slimits tlimits channel peer =
    withTimeoutSerial $ \timeoutFn ->
      let driver = annotatedDriverWithLimits tracer timeoutFn codec slimits tlimits channel
      in runPipelinedPeerWithDriver driver peer


-- | Like 'runPipelinedPeerWithLimits' but time limits have access to
-- a pseudorandom generator.
--
runPipelinedPeerWithLimitsRnd
  :: forall ps (st :: ps) pr failure bytes m a.
     ( MonadAsync m
     , MonadEvaluate m
     , MonadFork m
     , MonadMask m
     , MonadTimer m
     , MonadThrow (STM m)
     , ShowProxy ps
     , forall (st' :: ps) stok. stok ~ StateToken st' => Show stok
     , NFData a
     , NFData failure
     , Show failure
     )
  => Tracer m (TraceSendRecv ps)
  -> StdGen
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimitsWithRnd ps
  -> Channel m bytes
  -> PeerPipelined ps pr st m a
  -> m (a, Maybe bytes)
runPipelinedPeerWithLimitsRnd tracer rnd codec slimits tlimits channel peer =
    withTimeoutSerial $ \timeoutFn ->
      let driver = driverWithLimitsRnd tracer timeoutFn rnd codec slimits tlimits channel
      in     (\(a, (trailing, _)) -> (a, trailing))
         <$> runPipelinedPeerWithDriver driver peer


-- | Run two 'Peer's via a pair of connected 'Channel's and a common 'Codec'.
-- The client side is using 'driverWithLimits'.
--
-- This is useful for tests and quick experiments.
--
-- The first argument is expected to create two channels that are connected,
-- for example 'createConnectedChannels'.
--
runConnectedPeersWithLimits
  :: forall ps pr st failure bytes m a b.
     ( MonadAsync       m
     , MonadEvaluate    m
     , MonadFork        m
     , MonadMask        m
     , MonadTimer       m
     , MonadThrow  (STM m)
     , NFData a
     , NFData b
     , Exception failure
     , NFData failure
     , ShowProxy ps
     , forall (st' :: ps) sing. sing ~ StateToken st' => Show sing
     )
  => m (Channel m bytes, Channel m bytes)
  -> Tracer m (Role, TraceSendRecv ps)
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> Peer ps             pr  NonPipelined st m a
  -> Peer ps (FlipAgency pr) NonPipelined st m b
  -> m (a, b)
runConnectedPeersWithLimits createChannels tracer codec slimits tlimits client server =
    createChannels >>= \(clientChannel, serverChannel) ->

    (do labelThisThread "client"
        fst <$> runPeerWithLimits
                        tracerClient codec slimits tlimits
                                     clientChannel client)
      `concurrently`
    (do labelThisThread "server"
        fst <$> runPeer tracerServer codec serverChannel server)
  where
    tracerClient = contramap ((,) Client) tracer
    tracerServer = contramap ((,) Server) tracer


runConnectedPeersWithLimitsRnd
  :: forall ps pr st failure bytes m a b.
     ( MonadAsync       m
     , MonadEvaluate    m
     , MonadFork        m
     , MonadMask        m
     , MonadTimer       m
     , MonadThrow  (STM m)
     , NFData a
     , NFData b
     , Exception failure
     , NFData failure
     , ShowProxy ps
     , forall (st' :: ps) sing. sing ~ StateToken st' => Show sing
     , HasCallStack
     )
  => m (Channel m bytes, Channel m bytes)
  -> Tracer m (Role, TraceSendRecv ps)
  -> StdGen
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimitsWithRnd ps
  -> Peer ps             pr  NonPipelined st m a
  -> Peer ps (FlipAgency pr) NonPipelined st m b
  -> m (a, b)
runConnectedPeersWithLimitsRnd createChannels tracer rnd codec slimits tlimits client server =
    createChannels >>= \(clientChannel, serverChannel) ->

    (do labelThisThread "client"
        fst <$> runPeerWithLimitsRnd
                        tracerClient rnd codec slimits tlimits
                                     clientChannel client)
      `concurrently`
    (do labelThisThread "server"
        fst <$> runPeer tracerServer codec serverChannel server)
  where
    tracerClient = contramap ((,) Client) tracer
    tracerServer = contramap ((,) Server) tracer


-- | Run two 'Peer's via a pair of connected 'Channel's and a common 'Codec'.
-- The client side is using 'driverWithLimits'.
--
-- This is useful for tests and quick experiments.
--
-- The first argument is expected to create two channels that are connected,
-- for example 'createConnectedChannels'.
--
runConnectedPipelinedPeersWithLimits
  :: forall ps pr st failure bytes m a b.
     ( MonadAsync      m
     , MonadEvaluate   m
     , MonadFork       m
     , MonadMask       m
     , MonadTimer      m
     , MonadThrow (STM m)
     , Exception failure
     , NFData a
     , NFData b
     , NFData failure
     , ShowProxy ps
     , forall (st' :: ps) sing. sing ~ StateToken st' => Show sing
     )
  => m (Channel m bytes, Channel m bytes)
  -> Tracer m (Role, TraceSendRecv ps)
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimits ps
  -> PeerPipelined ps    pr               st m a
  -> Peer ps (FlipAgency pr) NonPipelined st m b
  -> m (a, b)
runConnectedPipelinedPeersWithLimits createChannels tracer codec slimits tlimits client server =
    createChannels >>= \(clientChannel, serverChannel) ->

    (fst <$> runPipelinedPeerWithLimits
                     tracerClient codec slimits tlimits
                                        clientChannel client)
      `concurrently`
    (fst <$> runPeer tracerServer codec serverChannel server)
  where
    tracerClient = contramap ((,) Client) tracer
    tracerServer = contramap ((,) Server) tracer


runConnectedPipelinedPeersWithLimitsRnd
  :: forall ps pr st failure bytes m a b.
     ( MonadAsync      m
     , MonadEvaluate   m
     , MonadFork       m
     , MonadMask       m
     , MonadTimer      m
     , MonadThrow (STM m)
     , Exception failure
     , NFData a
     , NFData b
     , NFData failure
     , ShowProxy ps
     , forall (st' :: ps) sing. sing ~ StateToken st' => Show sing
     )
  => m (Channel m bytes, Channel m bytes)
  -> Tracer m (Role, TraceSendRecv ps)
  -> StdGen
  -> Codec ps failure m bytes
  -> ProtocolSizeLimits ps bytes
  -> ProtocolTimeLimitsWithRnd ps
  -> PeerPipelined ps    pr               st m a
  -> Peer ps (FlipAgency pr) NonPipelined st m b
  -> m (a, b)
runConnectedPipelinedPeersWithLimitsRnd createChannels tracer rnd codec slimits tlimits client server =
    createChannels >>= \(clientChannel, serverChannel) ->

    (fst <$> runPipelinedPeerWithLimitsRnd
                     tracerClient rnd codec slimits tlimits
                                        clientChannel client)
      `concurrently`
    (fst <$> runPeer tracerServer codec serverChannel server)
  where
    tracerClient = contramap ((,) Client) tracer
    tracerServer = contramap ((,) Server) tracer
