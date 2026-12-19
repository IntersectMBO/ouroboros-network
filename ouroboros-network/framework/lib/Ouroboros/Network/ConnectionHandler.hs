{-# LANGUAGE BangPatterns              #-}
{-# LANGUAGE BlockArguments            #-}
{-# LANGUAGE DataKinds                 #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts          #-}
{-# LANGUAGE GADTs                     #-}
{-# LANGUAGE LambdaCase                #-}
{-# LANGUAGE NamedFieldPuns            #-}
{-# LANGUAGE RankNTypes                #-}
{-# LANGUAGE ScopedTypeVariables       #-}
{-# LANGUAGE TypeFamilyDependencies    #-}
{-# LANGUAGE TypeOperators             #-}

-- | Implementation of 'ConnectionHandler'
--
-- While connection manager responsibility is to keep track of resources:
-- sockets and threads running connection and their state changes (including
-- changes imposed by 'ConnectionHandler', e.g. weather a uni- or duplex- data
-- flow was negotiated), the responsibility of 'ConnectionHandler' is to:
--
-- * run handshake protocol on the underlying bearer
-- * start mux
--
-- 'ConnectionHandler' is run on each inbound or outbound connection and returns
-- 'Handle'.  Upon successful handshake negotiation it returns all the
-- necessary information to run mini-protocols.  Note that it is not responsible
-- for running them: that's what a server does or p2p-governor by means of
-- 'PeerStateActions'.
--
module Ouroboros.Network.ConnectionHandler
  ( Handle (..)
  , HandleWithExpandedCtx
  , HandleWithMinimalCtx
  , HandlerError (..)
  , classifyHandlerError
  , MkMuxConnectionHandler (..)
  , MuxConnectionHandler
  , makeConnectionHandler
  , EgressPolicyRule
  , MuxConnectionManager
  , ConnectionManagerWithExpandedCtx
    -- * tracing
  , ConnectionHandlerTrace (..)
  ) where

import Control.Applicative (Alternative)
import Control.Concurrent.Class.MonadSTM.Strict
import Control.DeepSeq (NFData)
import Control.Exception (SomeAsyncException)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadThrow hiding (handle)
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Tracer (Tracer, traceWith)

import Data.ByteString.Lazy (ByteString)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe.Strict
import Data.Text (Text)
import Data.Typeable (Typeable)

import Network.Mux (Mux)
import Network.Mux qualified as Mx
import Network.Mux.Trace
import Network.Mux.Types (MiniProtocolDir (..), MiniProtocolStatus (..))

import Ouroboros.Network.ConnectionId (ConnectionId (..))
import Ouroboros.Network.ConnectionManager.Types
import Ouroboros.Network.Context (ExpandedInitiatorContext,
           MinimalInitiatorContext, ResponderContext)
import Ouroboros.Network.ControlMessage (ControlMessage (..))
import Ouroboros.Network.InboundGovernor.State
import Ouroboros.Network.Mux
import Ouroboros.Network.MuxMode
import Ouroboros.Network.Protocol.Handshake
import Ouroboros.Network.Protocol.Handshake.Version qualified as Handshake
import Ouroboros.Network.RethrowPolicy
import Ouroboros.Network.Util (PrettyShow (..))


-- | We place an upper limit of `30s` on the time we wait on receiving an SDU.
-- There is no upper bound on the time we wait when waiting for a new SDU.
-- This makes it possible for mini-protocols to use timeouts that are larger
-- than 30s or wait forever.  `30s` for receiving an SDU corresponds to
-- a minimum speed limit of 17kbps.
--
-- ( 8      -- mux header length
-- + 0xffff -- maximum SDU payload
-- )
-- * 8
-- = 524_344 -- maximum bits in an SDU
--
--  524_344 / 30 / 1024 = 17kbps
--
sduTimeout :: DiffTime
sduTimeout = 30


-- | For handshake, we put a limit of `10s` for sending or receiving a single
-- `MuxSDU`.
--
sduHandshakeTimeout :: DiffTime
sduHandshakeTimeout = 10


-- | States of the connection handler thread.
--
-- * 'MuxRunning' - successful Handshake, mux started
-- * 'HandleHandshakeClientError'
--                - the connection handler thread was running client side
--                of the handshake negotiation, which failed with
--                a 'HandshakeException'
-- * 'HandleHandshakeServerError'
--                - the connection handler thread was running server side of the
--                handshake protocol, which fail with 'HandshakeException'
-- * 'HandlerError'
--                - the multiplexer thrown 'MuxError'.
--
data Handle (muxMode :: Mx.Mode) initiatorCtx responderCtx versionData bytes m a b =
    Handle {
        hMux            :: !(Mux muxMode m),
        hMuxBundle      :: !(OuroborosBundle muxMode initiatorCtx responderCtx bytes m a b),
        hControlMessage :: !(TemperatureBundle (StrictTVar m ControlMessage)),
        hVersionData    :: !versionData
      }

data MkMuxConnectionHandler (muxMode :: Mx.Mode) socket initiatorCtx responderCtx
                            peerAddr versionNumber versionData bytes m a b where
  MuxInitiatorConnectionHandler :: MkMuxConnectionHandler
                                     Mx.InitiatorMode socket initiatorCtx responderCtx
                                     peerAddr versionNumber versionData bytes m a b
  MuxResponderConnectionHandler :: (   StrictTVar m (StrictMaybe ResponderCounters)
                                    -> Tracer m (WithBearer (ConnectionId peerAddr) Trace))
                                -> MkMuxConnectionHandler
                                     Mx.ResponderMode socket initiatorCtx responderCtx
                                     peerAddr versionNumber versionData bytes m a b
  MuxInitiatorResponderConnectionHandler
    :: (versionData -> DataFlow)
    -> (   StrictTVar m (StrictMaybe ResponderCounters)
        -> Tracer m (WithBearer (ConnectionId peerAddr) Trace))
    -> MkMuxConnectionHandler Mx.InitiatorResponderMode socket initiatorCtx responderCtx peerAddr
                              versionNumber versionData bytes m a b

-- | 'Handle' used by `node-to-node` P2P connections.
--
type HandleWithExpandedCtx muxMode peerAddr extraFlags versionData bytes m a b =
     Handle    muxMode (ExpandedInitiatorContext peerAddr extraFlags m)
                       (ResponderContext peerAddr)
                       versionData bytes m a b

-- | 'Handle' used by:
--
-- * `node-to-node` non P2P mode;
-- * `node-to-client` connections.
--
type HandleWithMinimalCtx muxMode peerAddr versionData bytes m a b =
     Handle       muxMode (MinimalInitiatorContext peerAddr)
                          (ResponderContext peerAddr)
                          versionData bytes m a b

-- | A connection handler error.
--
-- It is returned either when creating the `Handle` or raised by the connection
-- handler.
--
data HandlerError versionNumber =
    -- | A handshake exception when creating `Handle`.
    HandleHandshakeClientError !(HandshakeException versionNumber)

    -- | A handshake exception when creating `Handle`.
  | HandleHandshakeServerError !(HandshakeException versionNumber)

    -- | A connection handler exception (e.g. might be a mini-protocol error, io
    -- exception, etc).
  | HandlerError !SomeException
  deriving Show

instance ( Typeable versionNumber
         , Show versionNumber
         )
      => Exception (HandlerError versionNumber) where
    displayException (HandleHandshakeClientError err) = "handshake client error: " ++ show err
    displayException (HandleHandshakeServerError err) = "handshake server error: " ++ show err
    displayException (HandlerError err)                = "connection handler error: " ++ show err


classifyHandlerError :: HandlerError versionNumber
                     -> HandlerErrorType
classifyHandlerError (HandleHandshakeClientError (HandshakeProtocolLimit _)) =
    HandshakeProtocolViolation
-- TODO: 'HandshakeProtocolError' is not a protocol error! It is just
-- a negotiation failure.  It should be renamed.
classifyHandlerError (HandleHandshakeClientError (HandshakeProtocolError _)) =
    HandshakeFailure
classifyHandlerError (HandleHandshakeServerError (HandshakeProtocolLimit _)) =
    HandshakeProtocolViolation
classifyHandlerError (HandleHandshakeServerError (HandshakeProtocolError _)) =
    HandshakeFailure
-- any other exception, e.g. MuxError \/ IOError, codec errors, etc.
classifyHandlerError (HandlerError _) =
    HandshakeProtocolViolation


-- | Type of 'ConnectionHandler' implemented in this module.
--
type MuxConnectionHandler muxMode socket initiatorCtx responderCtx peerAddr versionNumber versionData bytes m a b =
    ConnectionHandler muxMode
                      (ConnectionHandlerTrace versionNumber versionData)
                      socket
                      peerAddr
                      (Handle muxMode initiatorCtx responderCtx versionData bytes m a b)
                      (HandlerError versionNumber)
                      versionNumber
                      versionData
                      m

-- | Type alias for 'ConnectionManager' using 'Handle'.
--
type MuxConnectionManager muxMode socket initiatorCtx responderCtx peerAddr versionData versionNumber bytes m a b =
    ConnectionManager muxMode socket peerAddr
                      (Handle muxMode initiatorCtx responderCtx versionData bytes m a b)
                      (HandlerError versionNumber)
                      m

-- | Type alias for 'ConnectionManager' which is using expanded context.
--
type ConnectionManagerWithExpandedCtx muxMode socket peerAddr extraFlags versionData versionNumber bytes m a b =
    ConnectionManager muxMode socket peerAddr
                      (HandleWithExpandedCtx muxMode peerAddr extraFlags versionData bytes m a b)
                      (HandlerError versionNumber)
                      m

-- | The egress tier of a peer's connection, asked as its bearer queues: from
-- the peer's address, the connection's data flow, whether the peer runs a
-- hot mini-protocol against us at that moment, and the moment itself. With
-- it, the sink its scheduled bytes are reported to and an action the
-- connection handler runs once, when the connection ends.
--
type EgressPolicyRule m peerAddr =
       peerAddr -> DataFlow -> STM m Bool
    -> m (Time -> STM m Mx.Rank, Mx.ChargeSink m, m ())

-- | To be used as `makeConnectionHandler` field of 'ConnectionManagerArguments'.
--
-- Note: We need to pass `MiniProtocolBundle` what forces us to have two
-- different `ConnectionManager`s: one for `node-to-client` and another for
-- `node-to-node` connections.  But this is ok, as these resources are
-- independent.
-- When a server is running, the inbound governor creates a tracer which is passed here,
-- and the connection handler appends it to the muxer tracer for
-- inbound and (negotiated) outbound duplex connections. This tracer
-- efficiently informs the IG loop of miniprotocol activity.
--
makeConnectionHandler
    :: forall initiatorCtx responderCtx peerAddr muxMode socket versionNumber versionData m a b.
       ( Alternative (STM m)
       , MonadAsync    m
       , MonadDelay    m
       , MonadEvaluate m
       , MonadFork     m
       , MonadLabelledSTM m
       , MonadThrow (STM m)
       , MonadTimer    m
       , MonadMask     m
       , NFData   versionData
       , NFData   versionNumber
       , Ord      versionNumber
       , PrettyShow peerAddr
       , Typeable peerAddr
       )
    => Mx.TracersWithBearer (ConnectionId peerAddr) m
    -> ForkPolicy peerAddr
    -> Maybe (Mx.Counters m)
    -- ^ Node-wide counters every mux this handler creates is counted in.
    -> Maybe (Mx.EgressPolicy m, EgressPolicyRule m peerAddr)
    -- ^ scheduled egress: the policy shared by every connection this
    -- handler creates, and per connection the rule asked as its bearer
    -- queues, the sink its scheduled bytes are reported to and what the
    -- handler runs once when the connection ends
    -> HandshakeArguments (ConnectionId peerAddr) versionNumber versionData m
    -> Versions versionNumber versionData
                (OuroborosBundle muxMode initiatorCtx responderCtx ByteString m a b)
    -> (ThreadId m, RethrowPolicy)
    -- ^ 'ThreadId' and rethrow policy.  Rethrow policy might throw an async
    -- exception to that thread, when trying to terminate the process.
    -> MkMuxConnectionHandler muxMode socket initiatorCtx responderCtx peerAddr versionNumber versionData ByteString m a b
    -> MuxConnectionHandler muxMode socket initiatorCtx responderCtx peerAddr
                            versionNumber versionData ByteString m a b
makeConnectionHandler muxTracers forkPolicy muxCounters egress
                      handshakeArguments
                      versionedApplication
                      (mainThreadId, rethrowPolicy) =
  \case
    MuxInitiatorConnectionHandler ->
      ConnectionHandler . WithInitiatorMode
      $ outboundConnectionHandler (const Unidirectional) NotInResponderMode
    MuxResponderConnectionHandler inboundGovernorMuxTracer ->
      -- a responder-only node fetches from no one, so no peer is its partner
      ConnectionHandler . WithResponderMode . inboundConnectionHandler (const Unidirectional) $ inboundGovernorMuxTracer
    MuxInitiatorResponderConnectionHandler connectionDataFlow inboundGovernorMuxTracer ->
      ConnectionHandler $ WithInitiatorResponderMode
        (outboundConnectionHandler connectionDataFlow $ InResponderMode (inboundGovernorMuxTracer, connectionDataFlow))
        (inboundConnectionHandler connectionDataFlow inboundGovernorMuxTracer)
  where
    -- a mux on the node's scheduled egress, ranked by its peer, or a plain
    -- one, counted in the node-wide counters when there are any; with it,
    -- what the handler runs when the connection ends, whether or not the mux
    -- ever ran
    newMux :: forall (mode :: Mx.Mode).
              Mx.Tracers m -> peerAddr -> DataFlow
           -> OuroborosBundle mode initiatorCtx responderCtx ByteString m a b
           -> [Mx.MiniProtocolInfo mode] -> m (Mx.Mux mode m, m ())
    newMux tracers@TracersI { tracer_ } remoteAddress dataFlow app ptcls =
      case egress of
           Nothing -> (\mux -> (mux, return ())) <$> Mx.new tracers muxCounters ptcls
           Just (policy, egressRuleOf) -> do
             mux <- Mx.newWithEgress policy tracers muxCounters ptcls
             -- the rule is kept, not its answer, and asked at every grant
             -- and, while the bearer waits, at every refresh; whether the
             -- peer runs a hot mini-protocol against us at that moment, the
             -- inbound governor's notion of a hot peer, is read off this
             -- mux, the one place that knows all of them. Any of them, not
             -- all: the block-fetch responder starts on demand and stays
             -- unstarted until the peer first fetches from us, however hot
             -- it is.
             let hotNums = map miniProtocolNum (withoutProtocolTemperature (withHot app))
                 hotResponders =
                   [ status
                   | ((num, ResponderDir), status)
                       <- Map.toList (Mx.miniProtocolStateMap mux)
                   , num `elem` hotNums ]
                 remoteHot = any (== StatusRunning) <$> sequence hotResponders
             (rule, sink, release) <- egressRuleOf remoteAddress dataFlow remoteHot
             -- nothing of the connection is left behind if the rest fails
             (`onException` release) $ do
               now  <- getMonotonicTime
               rank <- atomically $ do
                 Mx.setEgressRankSource mux rule
                 Mx.setEgressChargeSink mux sink
                 rule now
               traceWith tracer_ (Mx.TraceEgressRank rank)
               return (mux, release)

    -- install classify exception handler
    classifyExceptions :: forall x.
                          Tracer m (ConnectionHandlerTrace versionNumber versionData)
                       -> peerAddr
                       -> ErrorContext
                       -> m x -> m x
    classifyExceptions tracer remoteAddress ctx io =
      -- handle non-async exceptions
      catchJust
        (\e -> case fromException e :: Maybe SomeAsyncException of
                Just _  -> Nothing
                Nothing -> Just e)
        io
        $ \err -> do
          let cmd = runRethrowPolicy rethrowPolicy ctx err
          traceWith tracer (TrConnectionHandlerError ctx err cmd)
          case cmd of
            ShutdownNode -> do
              throwTo mainThreadId (ExceptionInHandler remoteAddress err)
              throwIO err
            ShutdownPeer ->
              throwIO (ExceptionInHandler remoteAddress err)

    outboundConnectionHandler
      :: (versionData -> DataFlow)
      -> InResponderMode muxMode (   StrictTVar m (StrictMaybe ResponderCounters)
                                  -> Tracer m (WithBearer (ConnectionId peerAddr) Trace)
                                 , versionData -> DataFlow)
      -> ConnectionHandlerFn (ConnectionHandlerTrace versionNumber versionData)
                             socket
                             peerAddr
                             (Handle muxMode initiatorCtx responderCtx versionData ByteString m a b)
                             (HandlerError versionNumber)
                             versionNumber
                             versionData
                             m
    outboundConnectionHandler dataFlow
                              inResponderMode
                              versionDataFn
                              socket
                              PromiseWriter { writePromise }
                              tracer
                              connectionId@ConnectionId { remoteAddress }
                              mkMuxBearer
                              withBuffer
        = MaskedAction { runWithUnmask }
      where
        runWithUnmask :: (forall x. m x -> m x) -> m ()
        runWithUnmask unmask =
          classifyExceptions tracer remoteAddress OutboundError $ do
            labelThisThread ("outbd-" ++ prettyShow connectionId)
            handshakeBearer <- mkMuxBearer sduHandshakeTimeout socket Nothing
            hsResult <-
              unmask (runHandshakeClient handshakeBearer
                                         connectionId
                                         handshakeArguments
                                         (Handshake.updateVersionData versionDataFn versionedApplication))
              -- 'runHandshakeClient' only deals with protocol limit errors or
              -- handshake negotiation failures, but not with 'IOException's or
              -- 'MuxError's.
              `catch` \(err :: SomeException) -> do
                atomically $ writePromise (Left (HandlerError err))
                throwIO err
            case hsResult of
              Left !err -> do
                atomically $ writePromise (Left (HandleHandshakeClientError err))
                traceWith tracer (TrHandshakeClientError err)

              Right (HandshakeNegotiationResult app versionNumber agreedOptions) -> do
               -- a failure before the handle is given must still answer the
               -- one waiting for it
               (mux, handle, release) <- failing $ do
                traceWith tracer (TrHandshakeSuccess versionNumber agreedOptions)
                controlMessageBundle
                  <- (\a b c -> TemperatureBundle (WithHot a) (WithWarm b) (WithEstablished c))
                      <$> newTVarIO Continue
                      <*> newTVarIO Continue
                      <*> newTVarIO Continue
                muxTracers' <- case inResponderMode of
                  InResponderMode (inboundGovernorMuxTracer, connectionDataFlow)
                    | Duplex <- connectionDataFlow agreedOptions -> do
                        countersVar <- newTVarIO . SJust $ ResponderCounters 0 0
                        pure $ Mx.tracersWithBearer connectionId muxTracers {
                            Mx.tracer = Mx.tracer muxTracers <> inboundGovernorMuxTracer countersVar
                          }
                  _notResponder ->
                        -- If this is InitiatorOnly, or a server where unidirectional flow was negotiated
                        -- the IG will never be informed of this remote for obvious reasons.
                        pure $ Mx.tracersWithBearer connectionId muxTracers

                let mpInfos   = mkMiniProtocolInfos (runForkPolicy forkPolicy remoteAddress)
                                                    Outbound
                                                    (dataFlow agreedOptions)
                                                    app
                (mux, release) <- newMux muxTracers' remoteAddress (dataFlow agreedOptions) app
                                         mpInfos
                let !handle = Handle {
                        hMux            = mux,
                        hMuxBundle      = app,
                        hControlMessage = controlMessageBundle,
                        hVersionData    = agreedOptions
                      }
                return (mux, handle, release)
               -- the handler is masked from 'newMux' to here, so the
               -- release is run whatever ends the connection
               (`finally` release) $ do
                  atomically $ writePromise (Right $ HandshakeConnectionResult handle (versionNumber, agreedOptions))
                  withBuffer \buffer -> do
                    bearer <- mkMuxBearer sduTimeout socket buffer
                    unmask $ Mx.run mux bearer

              Right (HandshakeQueryResult vMap) -> do
                atomically $ writePromise (Right HandshakeConnectionQuery)
                traceWith tracer $ TrHandshakeQuery vMap
          where
            failing :: m x -> m x
            failing io = io `catch` \(err :: SomeException) -> do
              atomically $ writePromise (Left (HandlerError err))
              throwIO err


    inboundConnectionHandler
      :: (versionData -> DataFlow)
      ->  (   StrictTVar m (StrictMaybe ResponderCounters)
           -> Tracer m (WithBearer (ConnectionId peerAddr) Trace))
      -> ConnectionHandlerFn (ConnectionHandlerTrace versionNumber versionData)
                             socket
                             peerAddr
                             (Handle muxMode initiatorCtx responderCtx versionData ByteString m a b)
                             (HandlerError versionNumber)
                             versionNumber
                             versionData
                             m
    inboundConnectionHandler dataFlow
                             inboundGovernorMuxTracer
                             updateVersionDataFn
                             socket
                             PromiseWriter { writePromise }
                             tracer
                             connectionId@ConnectionId { remoteAddress }
                             mkMuxBearer
                             withBuffer
        = MaskedAction { runWithUnmask }
      where
        runWithUnmask :: (forall x. m x -> m x) -> m ()
        runWithUnmask unmask =
          classifyExceptions tracer remoteAddress InboundError $ do
            labelThisThread ("inbd-" ++ prettyShow connectionId)
            handshakeBearer <- mkMuxBearer sduHandshakeTimeout socket Nothing
            hsResult <-
              unmask (runHandshakeServer handshakeBearer
                                         connectionId
                                         handshakeArguments
                                         (Handshake.updateVersionData updateVersionDataFn versionedApplication))
              -- 'runHandshakeServer' only deals with protocol limit errors or
              -- handshake negotiation failures, but not with 'IOException's or
              -- 'MuxError's.
              `catch` \(err :: SomeException) -> do
                atomically $ writePromise (Left (HandlerError err))
                throwIO err

            case hsResult of
              Left !err -> do
                atomically $ writePromise (Left (HandleHandshakeServerError err))
                traceWith tracer (TrHandshakeServerError err)
              Right (HandshakeNegotiationResult app versionNumber agreedOptions) -> do
               -- a failure before the handle is given must still answer the
               -- one waiting for it
               (mux, handle, release) <- failing $ do
                traceWith tracer (TrHandshakeSuccess versionNumber agreedOptions)
                controlMessageBundle
                  <- (\a b c -> TemperatureBundle (WithHot a) (WithWarm b) (WithEstablished c))
                      <$> newTVarIO Continue
                      <*> newTVarIO Continue
                      <*> newTVarIO Continue

                countersVar <- newTVarIO . SJust $ ResponderCounters 0 0
                let mpInfos   = mkMiniProtocolInfos (runForkPolicy forkPolicy remoteAddress)
                                                    Inbound
                                                    (dataFlow agreedOptions)
                                                    app

                (mux, release)
                  <- newMux (Mx.tracersWithBearer connectionId muxTracers {
                                Mx.tracer = Mx.tracer muxTracers <> inboundGovernorMuxTracer countersVar
                              })
                            remoteAddress (dataFlow agreedOptions) app
                            mpInfos

                let !handle = Handle {
                        hMux            = mux,
                        hMuxBundle      = app,
                        hControlMessage = controlMessageBundle,
                        hVersionData    = agreedOptions
                      }
                return (mux, handle, release)
               -- the handler is masked from 'newMux' to here, so the release
               -- is run whatever ends the connection
               (`finally` release) $ do
                 atomically $ writePromise (Right $ HandshakeConnectionResult handle (versionNumber, agreedOptions))
                 withBuffer \buffer -> do
                   bearer <- mkMuxBearer sduTimeout socket buffer
                   unmask $ Mx.run mux bearer
              Right (HandshakeQueryResult vMap) -> do
                atomically $ writePromise (Right HandshakeConnectionQuery)
                traceWith tracer $ TrHandshakeQuery vMap
                -- Wait 20s for client to receive response, who should close the connection.
                threadDelay handshake_QUERY_SHUTDOWN_DELAY
          where
            failing :: m x -> m x
            failing io = io `catch` \(err :: SomeException) -> do
              atomically $ writePromise (Left (HandlerError err))
              throwIO err



--
-- Tracing
--


-- | 'ConnectionHandlerTrace' is embedded into
-- 'Ouroboros.Network.ConnectionManager.Core.Trace' with
-- 'Ouroboros.Network.ConnectionManager.Types.TrConnectionHandler' constructor.
-- It already includes 'ConnectionId' so we don't need to take care of it here.
--
-- TODO: when 'Handshake' will get its own tracer, independent of 'Mux', it
-- should be embedded into 'ConnectionHandlerTrace'.
--
data ConnectionHandlerTrace versionNumber versionData =
      TrHandshakeSuccess versionNumber versionData
    | TrHandshakeQuery (Map versionNumber (Either Text versionData))
    | TrHandshakeClientError
        (HandshakeException versionNumber)
    | TrHandshakeServerError
        (HandshakeException versionNumber)
    | TrConnectionHandlerError ErrorContext SomeException ErrorCommand
  deriving Show
