{-# LANGUAGE CPP                 #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DerivingVia         #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeOperators       #-}

-- it is useful to have 'HasInitiator' constraint on 'connectToNode' & friends.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- For Hashable SockAddr
{-# OPTIONS_GHC -Wno-orphans #-}


-- |
-- Module exports interface for running a node over a socket over TCP \/ IP.
--
module Ouroboros.Network.Socket
  ( -- * High level socket interface
    ConnectionTable
  , ConnectionTableRef (..)
  , ValencyCounter
  , SomeResponderApplication (..)
  , ConnectionId (..)
  , ConnectToArgs (..)
  , connectToNode
  , connectToNodeWithMux
  , connectToNodeSocket
  , connectToNode'
  , connectToNodeWithMux'
  , MiniProtocolCompletion
    -- * Socket configuration
  , configureSocket
  , configureSystemdSocket
  , SystemdSocketTracer (..)
    -- * Traces
  , NetworkConnectTracers (..)
  , nullNetworkConnectTracers
  , debuggingNetworkConnectTracers
    -- * Re-export of HandshakeCallbacks
  , HandshakeCallbacks (..)
    -- * Re-export connection table functions
  , newConnectionTable
  , refConnection
  , addConnection
  , removeConnection
  , newValencyCounter
  , addValencyCounter
  , remValencyCounter
  , waitValencyCounter
  , readValencyCounter
    -- * Auxiliary functions
  , sockAddrFamily
  , registerMiniProtocols
  , waitForFirstMiniProtocol
  ) where

import Codec.CBOR.Read qualified as CBOR
import Codec.CBOR.Term qualified as CBOR
import Control.Applicative (Alternative)
import Control.Concurrent.Class.MonadSTM.Strict
import Control.DeepSeq (NFData)
#if !defined(wasm32_HOST_ARCH)
import Control.Monad (unless, when)
#endif
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (traverse_)
import Data.Hashable
import Data.Map.Strict qualified as Map
import Data.Monoid.Synchronisation (FirstToFinish (..))
import Data.Typeable (Typeable)
import Data.Word (Word16)
#if !defined(wasm32_HOST_ARCH)
import Network.Socket (SockAddr, Socket, StructLinger (..))
#else
import Network.Socket (SockAddr, Socket)
#endif
import Network.Socket qualified as Socket

import Control.Tracer

import Network.Mux qualified as Mx
import Network.Mux.Bearer qualified as Mx
import Network.Mux.DeltaQ.TraceTransformer
import Network.Mux.Types qualified as Mx (protocolDirEnum)
import Network.TypedProtocol.Codec hiding (decode, encode)

import Ouroboros.Network.ConnectionManager.Types (DataFlow (..),
           Provenance (..))
import Ouroboros.Network.Context
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.Handshake (HandshakeCallbacks (..))
import Ouroboros.Network.IOManager (IOManager)
import Ouroboros.Network.Mux
import Ouroboros.Network.Protocol.Handshake
import Ouroboros.Network.Server.ConnectionTable
import Ouroboros.Network.Snocket (Snocket)
import Ouroboros.Network.Snocket qualified as Snocket


-- | Tracer used by 'connectToNode' (and derivatives, like
-- 'Ouroboros.Network.NodeToNode.connectTo' or
-- 'Ouroboros.Network.NodeToClient.connectTo).
--
data NetworkConnectTracers m addr vNumber = NetworkConnectTracers {
      nctMuxTracers        :: Mx.TracersWithBearer (ConnectionId addr) m,
      -- ^ low level mux-network tracer, which logs mux sdu (send and received)
      -- and other low level multiplexing events.
      nctHandshakeTracer   :: Tracer m (Mx.WithBearer
                                         (ConnectionId addr)
                                         (TraceSendRecv (Handshake vNumber CBOR.Term)))
      -- ^ handshake protocol tracer; it is important for analysing version
      -- negotiation mismatches.
    }

nullNetworkConnectTracers :: Monad m
                          => NetworkConnectTracers m addr vNumber
nullNetworkConnectTracers = NetworkConnectTracers {
      nctMuxTracers      = Mx.nullTracers,
      nctHandshakeTracer = nullTracer
    }


debuggingNetworkConnectTracers :: (Show addr, Show vNumber)
                               => NetworkConnectTracers IO addr vNumber
debuggingNetworkConnectTracers = NetworkConnectTracers {
      nctMuxTracers      = Mx.Tracers (show >$< stdoutTracer)
                                      (show >$< stdoutTracer)
                                      (show >$< stdoutTracer),
      nctHandshakeTracer = show >$< stdoutTracer
    }

sockAddrFamily
    :: Socket.SockAddr
    -> Socket.Family
sockAddrFamily Socket.SockAddrInet {}  = Socket.AF_INET
sockAddrFamily Socket.SockAddrInet6 {} = Socket.AF_INET6
sockAddrFamily Socket.SockAddrUnix {}  = Socket.AF_UNIX


-- | Configure a socket.  Either 'Socket.AF_INET' or 'Socket.AF_INET6' socket
-- is expected.
--
configureSocket :: Socket -> Maybe SockAddr -> IO ()
#if !defined(wasm32_HOST_ARCH)
configureSocket sock addr = do
    let fml = sockAddrFamily <$> addr
    Socket.setSocketOption sock Socket.ReuseAddr 1
#if !defined(mingw32_HOST_OS)
    -- not supported on Windows 10
    Socket.setSocketOption sock Socket.ReusePort 1
#endif
    Socket.setSocketOption sock Socket.NoDelay 1
    -- it is safe to set 'SO_LINGER' option (which implicates that every
    -- close will reset the connection), since our protocols are robust.
    -- In particular if invalid data will arrive (which includes the rare
    -- case of a late packet from a previous connection), we will abandon
    -- (and close) the connection.
    Socket.setSockOpt sock Socket.Linger
                          (StructLinger { sl_onoff  = 1,
                                          sl_linger = 0 })
    when (fml == Just Socket.AF_INET6)
      -- An AF_INET6 socket can be used to talk to both IPv4 and IPv6 end points, and
      -- it is enabled by default on some systems. Disabled here since we run a separate
      -- IPv4 server instance if configured to use IPv4.
      $ Socket.setSocketOption sock Socket.IPv6Only 1
#else
configureSocket _ _ =
    error "configureSocket not supported in wasm"
#endif

-- | Configure sockets passed through systemd socket activation.
-- Currently 'ReuseAddr' and 'Linger' options are not configurable with
-- 'systemd.socket', these options are set by this function.  For other socket
-- options we only trace if they are not set.
--
configureSystemdSocket :: Tracer IO SystemdSocketTracer -> Socket -> SockAddr -> IO ()
#if !defined(wasm32_HOST_ARCH)
configureSystemdSocket tracer sock addr = do
   let fml = sockAddrFamily addr
   case fml of
     Socket.AF_INET ->
          Socket.setSocketOption sock Socket.ReuseAddr 1
     Socket.AF_INET6 ->
          Socket.setSocketOption sock Socket.ReuseAddr 1
     _ -> return ()
#if !defined(mingw32_HOST_OS)
   -- not supported on Windows 10
   reusePortOpt <- Socket.getSocketOption sock Socket.ReusePort
   unless (reusePortOpt /= 0) $
     traceWith tracer (SocketOptionNotSet Socket.ReusePort)
#endif
   noDelayOpt <- Socket.getSocketOption sock Socket.NoDelay
   unless (noDelayOpt /= 0) $
     traceWith tracer (SocketOptionNotSet Socket.NoDelay)

   Socket.setSockOpt sock Socket.Linger
                         (StructLinger { sl_onoff  = 1,
                                         sl_linger = 0 })
   when (fml == Socket.AF_INET6) $ do
     ipv6OnlyOpt <- Socket.getSocketOption sock Socket.IPv6Only
     unless (ipv6OnlyOpt /= 0) $
       traceWith tracer (SocketOptionNotSet Socket.IPv6Only)
#else
configureSystemdSocket _ _ _ =
    error "configureSystemdSocket not supported in wasm"
#endif

data SystemdSocketTracer = SocketOptionNotSet Socket.SocketOption
  deriving Show


instance Hashable Socket.SockAddr where
  hashWithSalt s (Socket.SockAddrInet   p   a   ) = hashWithSalt s (fromIntegral p :: Word16, a)
  hashWithSalt s (Socket.SockAddrInet6  p _ a _ ) = hashWithSalt s (fromIntegral p :: Word16, a)
  hashWithSalt s (Socket.SockAddrUnix   p       ) = hashWithSalt s p

-- | We place an upper limit of `30s` on the time we wait on receiving an SDU.
-- There is no upper bound on the time we wait when waiting for a new SDU.
-- This makes it possible for miniprotocols to use timeouts that are larger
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

-- | Common arguments of various variants of `connectToNode`.
--
data ConnectToArgs m fd addr vNumber vData = ConnectToArgs {
    ctaHandshakeCodec      :: Codec (Handshake vNumber CBOR.Term) CBOR.DeserialiseFailure m BL.ByteString,
    ctaHandshakeTimeLimits :: ProtocolTimeLimits (Handshake vNumber CBOR.Term),
    ctaVersionDataCodec    :: VersionDataCodec vNumber vData,
    ctaConnectTracers      :: NetworkConnectTracers m addr vNumber,
    ctaHandshakeCallbacks  :: HandshakeCallbacks vData
  }


-- | Connect to a remote node.  It is using bracket to enclose the underlying
-- socket acquisition.  This implies that when the continuation exits the
-- underlying bearer will get closed.
--
-- The connection will start with handshake protocol sending @Versions@ to the
-- remote peer.  It must fit into @'maxTransmissionUnit'@ (~5k bytes).
--
-- Exceptions thrown by 'MuxApplication' are rethrown by 'connectToNode'.
connectToNode
  :: forall muxMode vNumber vData fd addr m a b.
     ( Alternative   (STM m)
     , MonadAsync         m
     , MonadDelay         m
     , MonadEvaluate      m
     , MonadFork          m
     , MonadLabelledSTM   m
     , MonadMask          m
     , Mx.MonadReadBuffer m
     , MonadSTM           m
     , MonadTimer         m
     , MonadThrow         m
     , MonadThrow    (STM m)
     , NFData vData
     , NFData vNumber
     , Ord vNumber
     , Typeable vNumber
     , Show vNumber
     , Mx.HasInitiator muxMode ~ True
     , NFData a
     , NFData b
     )
  => Snocket m fd addr
  -> Mx.MakeBearer m fd
  -> ConnectToArgs m fd addr vNumber vData
  -> (fd -> m ()) -- ^ configure socket
  -> Versions vNumber vData (OuroborosApplicationWithMinimalCtx muxMode addr BL.ByteString m a b)
  -> (vData -> DataFlow)
  -- ^ Unidirectional or Duplex based on handshake, ref. implementation 'ntnDataFlow'
  -> Maybe addr
  -- ^ local address; the created socket will bind to it
  -> addr
  -- ^ remote address
  -> m (Either SomeException (Either a b))
connectToNode sn mkBearer args configureSock versions negotiatedDataFlow localAddr remoteAddr =
  connectToNodeWithMux sn mkBearer args configureSock versions negotiatedDataFlow
                       localAddr remoteAddr
                       $ \_ _ _ _ -> waitForFirstMiniProtocol


-- | A repeatable completion action keyed by mini-protocol number and direction.
-- It returns 'Right' with the handler's result or 'Left' with an exception.
-- The action continues to refer to the same run after a restart.
type MiniProtocolCompletion mode m a =
    ( (MiniProtocolNum, Mx.MiniProtocolDirection mode)
    , STM m (Either SomeException a)
    )

-- | Connect to a node, register the negotiated mini-protocol handlers and
-- start the mux thread. The callback can restart a mini-protocol after a
-- clean exit while the other mini-protocols keep running.
connectToNodeWithMux
  :: forall muxMode vNumber vData fd addr m a b x.
     ( Alternative   (STM m)
     , MonadAsync         m
     , MonadDelay         m
     , MonadEvaluate      m
     , MonadFork          m
     , MonadLabelledSTM   m
     , MonadMask          m
     , Mx.MonadReadBuffer m
     , MonadSTM           m
     , MonadTimer         m
     , MonadThrow         m
     , MonadThrow    (STM m)
     , NFData vData
     , NFData vNumber
     , Ord vNumber
     , Typeable vNumber
     , Show vNumber
     , Mx.HasInitiator muxMode ~ True
     )
  => Snocket m fd addr
  -> Mx.MakeBearer m fd
  -> ConnectToArgs m fd addr vNumber vData
  -> (fd -> m ()) -- ^ configure socket
  -> Versions vNumber vData (OuroborosApplicationWithMinimalCtx muxMode addr BL.ByteString m a b)
  -> (vData -> DataFlow)
  -- ^ Unidirectional or Duplex based on handshake, ref. implementation 'ntnDataFlow'
  -> Maybe addr
  -- ^ local address
  -> addr
  -- ^ remote address
  -> (    ConnectionId addr
       -- ^ local and remote addresses
       -> vNumber
       -- ^ negotiated protocol version
       -> vData
       -- ^ negotiated version data
       -> OuroborosApplicationWithMinimalCtx muxMode addr BL.ByteString m a b
       -- ^ negotiated application callbacks
       -> Mx.Mux muxMode m
       -- ^ running mux handle
       -> Async m ()
       -- ^ mux thread
       -> [MiniProtocolCompletion muxMode m (Either a b)]
       -- ^ completion actions for the initially registered mini-protocols
       -> m x)
  -- ^ Called as @k connectionId versionNumber agreedData app mux muxThread completions@.
  --
  -- To restart a mini-protocol on this connection, wait for its completion
  -- action with 'atomically'. After a 'Right' result, select the handler for
  -- that number and direction from @app@. Apply 'runMiniProtocolCb' to the
  -- handler and @MinimalInitiatorContext connectionId@ or @ResponderContext
  -- connectionId@ according to its direction. Pass the resulting channel
  -- action to 'Mx.runMiniProtocol' with the same mux, number and direction.
  -- It returns a fresh completion action for the new run. An uncaught
  -- mini-protocol exception terminates the mux.
  --
  -- The callback's result is returned to the caller. When the callback returns
  -- or throws, any still-running mux thread is cancelled.
  -> m x
connectToNodeWithMux sn mkBearer args configureSock versions negotiatedDataFlow
                     localAddr remoteAddr k =
  bracket
    (Snocket.openToConnect sn remoteAddr)
    (Snocket.close sn)
    (\sd -> do
      configureSock sd
      traverse_ (Snocket.bind sn sd) localAddr
      Snocket.connect sn sd remoteAddr
      connectToNodeWithMux' sn mkBearer args versions negotiatedDataFlow sd k
    )


-- | Connect to a remote node using an existing socket. It is up to to caller to
-- ensure that the socket is closed in case of an exception.
--
-- The connection will start with handshake protocol sending @Versions@ to the
-- remote peer.  It must fit into @'maxTransmissionUnit'@ (~5k bytes).
--
-- Exceptions thrown by @'MuxApplication'@ are rethrown by @'connectTo'@.
connectToNode'
  :: forall muxMode vNumber vData fd addr m a b.
     ( Alternative   (STM m)
     , MonadAsync         m
     , MonadDelay         m
     , MonadFork          m
     , MonadEvaluate      m
     , MonadLabelledSTM   m
     , MonadMask          m
     , Mx.MonadReadBuffer m
     , MonadSTM           m
     , MonadTimer         m
     , MonadThrow         m
     , MonadThrow   (STM m)
     , NFData vData
     , NFData vNumber
     , Ord vNumber
     , Typeable vNumber
     , Show vNumber
     , Mx.HasInitiator muxMode ~ True
     , NFData a
     , NFData b
     )
  => Snocket m fd addr
  -> Mx.MakeBearer m fd
  -> ConnectToArgs m fd addr vNumber vData
  -- ^ a configured socket to use to connect to a remote service provider
  -> Versions vNumber vData (OuroborosApplicationWithMinimalCtx muxMode addr BL.ByteString m a b)
  -- ^ application to run over the connection
  -> (vData -> DataFlow)
  -- ^ Unidirectional or Duplex based on handshake, ref. implementation 'ntnDataFlow'
  -> fd
  -> m (Either SomeException (Either a b))
connectToNode' sn mkBearer args versions negotiatedDataFlow as =
  connectToNodeWithMux' sn mkBearer args versions negotiatedDataFlow as
                        $ \_ _ _ _ -> waitForFirstMiniProtocol


-- | 'connectToNodeWithMux' on an already connected socket.
connectToNodeWithMux'
  :: forall muxMode vNumber vData fd addr m a b x.
     ( Alternative   (STM m)
     , MonadAsync         m
     , MonadDelay         m
     , MonadFork          m
     , MonadEvaluate      m
     , MonadLabelledSTM   m
     , MonadMask          m
     , Mx.MonadReadBuffer m
     , MonadSTM           m
     , MonadTimer         m
     , MonadThrow         m
     , MonadThrow    (STM m)
     , NFData vData
     , NFData vNumber
     , Ord vNumber
     , Typeable vNumber
     , Show vNumber
     , Mx.HasInitiator muxMode ~ True
     )
  => Snocket m fd addr
  -> Mx.MakeBearer m fd
  -> ConnectToArgs m fd addr vNumber vData
  -> Versions vNumber vData (OuroborosApplicationWithMinimalCtx muxMode addr BL.ByteString m a b)
  -> (vData -> DataFlow)
  -- ^ Unidirectional or Duplex based on handshake, ref. implementation 'ntnDataFlow'
  -> fd
  -- ^ a configured socket to use to connect to a remote service provider
  -> (    ConnectionId addr
       -- ^ local and remote addresses
       -> vNumber
       -- ^ negotiated protocol version
       -> vData
       -- ^ negotiated version data
       -> OuroborosApplicationWithMinimalCtx muxMode addr BL.ByteString m a b
       -- ^ negotiated application callbacks
       -> Mx.Mux muxMode m
       -- ^ running mux handle
       -> Async m ()
       -- ^ mux thread
       -> [MiniProtocolCompletion muxMode m (Either a b)]
       -- ^ completion actions for the initially registered mini-protocols
       -> m x)
  -- ^ Called as @k connectionId versionNumber agreedData app mux muxThread completions@.
  -- See 'connectToNodeWithMux' for the arguments, mux thread lifetime and
  -- how to restart a mini-protocol on this connection.
  -> m x
connectToNodeWithMux'
  sn makeBearer
  ConnectToArgs {
      ctaHandshakeCodec      = handshakeCodec,
      ctaHandshakeTimeLimits = handshakeTimeLimits,
      ctaVersionDataCodec    = versionDataCodec,
      ctaConnectTracers      =
        NetworkConnectTracers {
          nctMuxTracers,
          nctHandshakeTracer
        },
      ctaHandshakeCallbacks  = handshakeCallbacks
  }
  versions negotiatedDataFlow sd k = do
    connectionId <- (\localAddress remoteAddress -> ConnectionId { localAddress, remoteAddress })
                <$> Snocket.getLocalAddr sn sd <*> Snocket.getRemoteAddr sn sd
    muxTracers <- initDeltaQTracers $ Mx.tracersWithBearer connectionId nctMuxTracers

    handshakeBearer <- Mx.getBearer makeBearer sduHandshakeTimeout sd Nothing
    app_e <-
      runHandshakeClient
        handshakeBearer
        connectionId
        -- TODO: push 'HandshakeArguments' up the call stack.
        HandshakeArguments {
          haHandshakeTracer   = nctHandshakeTracer,
          haBearerTracer      = Mx.bearerTracer nctMuxTracers,
          haHandshakeCodec    = handshakeCodec,
          haVersionDataCodec  = versionDataCodec,
          haAcceptVersion     = acceptCb handshakeCallbacks,
          haQueryVersion      = queryCb handshakeCallbacks,
          haTimeLimits        = handshakeTimeLimits
        }
        versions
    case app_e of
       Left (HandshakeProtocolLimit err) -> do
         throwIO err

       Left (HandshakeProtocolError err) -> do
         throwIO err

       Right (HandshakeNegotiationResult app versionNumber agreedOptions) ->
         Mx.withReadBufferIO $ \buffer -> do
           bearer <- Mx.getBearer makeBearer sduTimeout sd buffer
           let mpInfos = toMiniProtocolInfos (runForkPolicy noBindForkPolicy remoteAddress)
                                             Outbound
                                             (negotiatedDataFlow agreedOptions)
                                             app
           mux <- Mx.new muxTracers Nothing mpInfos
           completions <- atomically $ registerMiniProtocols connectionId app mux
           withAsync (Mx.run mux bearer) $ \muxThread ->
             k connectionId versionNumber agreedOptions app mux muxThread completions

       Right (HandshakeQueryResult _vMap) -> do
         throwIO (QueryNotSupported @vNumber)


-- | Register the negotiated application's handlers in the directions configured on the mux.
-- Each handler follows the start mode in its 'Mx.MiniProtocolInfo'.
registerMiniProtocols
  :: (Alternative (STM m), MonadSTM m, MonadThrow (STM m))
  => ConnectionId addr
  -> OuroborosApplicationWithMinimalCtx mode addr BL.ByteString m a b
  -> Mx.Mux mode m
  -> STM m [MiniProtocolCompletion mode m (Either a b)]
registerMiniProtocols connectionId app mux =
    sequence
      [ do completion <- Mx.runMiniProtocolSTM mux miniProtocolNum miniProtocolDir action
           return ((miniProtocolNum, miniProtocolDir), completion)
      | MiniProtocol{miniProtocolNum, miniProtocolRun} <- getOuroborosApplication app
      , (miniProtocolDir, action) <-
          case miniProtocolRun of
            InitiatorProtocolOnly initiator ->
              [(Mx.InitiatorDirectionOnly, fmap (first Left) . runMiniProtocolCb initiator initCtx)]
            ResponderProtocolOnly responder ->
              [(Mx.ResponderDirectionOnly, fmap (first Right) . runMiniProtocolCb responder respCtx)]
            InitiatorAndResponderProtocol initiator responder ->
              [(Mx.InitiatorDirection, fmap (first Left) . runMiniProtocolCb initiator initCtx)
              ,(Mx.ResponderDirection, fmap (first Right) . runMiniProtocolCb responder respCtx)]
      -- A unidirectional connection configures only one side of a duplex protocol.
      , Map.member (miniProtocolNum, Mx.protocolDirEnum miniProtocolDir) configured
      ]
  where
    initCtx = MinimalInitiatorContext connectionId
    respCtx = ResponderContext connectionId
    configured = Mx.miniProtocolStateMap mux

-- | Wait for the first mini-protocol result, then stop the mux and wait
-- for its thread to finish.
waitForFirstMiniProtocol
  :: (Alternative (STM m), MonadAsync m, MonadMask m)
  => Mx.Mux mode m
  -> Async m ()
  -> [MiniProtocolCompletion mode m a]
  -> m (Either SomeException a)
waitForFirstMiniProtocol mux muxThread completions =
    atomically (runFirstToFinish (foldMap (FirstToFinish . snd) completions))
      `finally` do
        Mx.stop mux
        wait muxThread


-- Wraps a Socket inside a Snocket and calls connectToNode'
connectToNodeSocket
  :: forall muxMode vNumber vData a b.
     ( NFData vData
     , NFData vNumber
     , Ord vNumber
     , Typeable vNumber
     , Show vNumber
     , Mx.HasInitiator muxMode ~ True
     , NFData a
     , NFData b
     )
  => IOManager
  -> ConnectToArgs IO Socket.Socket Socket.SockAddr vNumber vData
  -> Versions vNumber vData (OuroborosApplicationWithMinimalCtx muxMode Socket.SockAddr BL.ByteString IO a b)
  -- ^ application to run over the connection
  -> (vData -> DataFlow)
  -- ^ Unidirectional or Duplex based on handshake, ref. implementation 'ntnDataFlow'
  -> Socket.Socket
  -> IO (Either SomeException (Either a b))
connectToNodeSocket iocp args versions negotiatedDataFlow sd =
    connectToNode'
      (Snocket.socketSnocket iocp)
      Mx.makeSocketBearer
      args
      versions
      negotiatedDataFlow
      sd

-- | Wrapper for OuroborosResponderApplication and
-- OuroborosInitiatorAndResponderApplication.
--
data SomeResponderApplication addr bytes m b where
     SomeResponderApplication
       :: forall muxMode addr bytes m a b.
          ( Mx.HasResponder muxMode ~ True
          , NFData a
          )
       => (OuroborosApplicationWithMinimalCtx muxMode addr bytes m a b)
       -> SomeResponderApplication addr bytes m b
