{-# LANGUAGE BlockArguments      #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators       #-}

-- | This module is expected to be imported qualified.
--
module Ouroboros.Network.Diffusion
  ( run
  , runM
  , mkInterfaces
  , socketAddressType
  , mkEgressPolicy
  , module Ouroboros.Network.Diffusion.Types
  ) where


import Control.Applicative (Alternative)
import Control.Concurrent.Class.MonadMVar (MonadMVar)
import Control.Concurrent.Class.MonadSTM.Strict
import Control.DeepSeq (NFData)
import Control.Exception (IOException)
import Control.Monad (when)
import Control.Monad.Class.MonadAsync (Async, MonadAsync)
import Control.Monad.Class.MonadAsync qualified as Async
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.Fix (MonadFix)
import Control.Tracer (Tracer, contramap, nullTracer, traceWith)
#if !defined(mingw32_HOST_OS) && !defined(wasm32_HOST_ARCH)
import Data.Bits ((.|.))
import System.Posix.Files qualified as Unix
#endif
import Data.ByteString.Lazy (ByteString)
import Data.IP qualified as IP
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, isJust, maybeToList)
import Data.Typeable (Proxy (..), Typeable)
import Data.Void (Void)
import System.Exit (ExitCode)
import System.Random (StdGen, genWord64, newStdGen, splitGen)

import Network.DNS (Resolver)
import Network.Mux qualified as Mx
import Network.Mux.Bearer (makeSocketBearerWith, withReadBufferIO)
import Network.Mux.Types
import Network.Socket (Socket)
import Network.Socket qualified as Socket

import Ouroboros.Network.ConnectionHandler
import Ouroboros.Network.ConnectionManager.Core qualified as CM
import Ouroboros.Network.ConnectionManager.State qualified as CM
import Ouroboros.Network.ConnectionManager.Types
import Ouroboros.Network.Context (ExpandedInitiatorContext)
import Ouroboros.Network.Diffusion.Configuration
import Ouroboros.Network.Diffusion.EgressStanding
import Ouroboros.Network.Diffusion.Policies qualified as Diffusion.Policies
import Ouroboros.Network.Diffusion.PoolAllowances
import Ouroboros.Network.Diffusion.PoolRelays
import Ouroboros.Network.Diffusion.Types
import Ouroboros.Network.Diffusion.Utils
import Ouroboros.Network.ExitPolicy
import Ouroboros.Network.Hashable (Hashable)
import Ouroboros.Network.InboundGovernor qualified as IG
import Ouroboros.Network.InboundGovernor.InformationChannel (InformationChannel,
           newInformationChannel)
import Ouroboros.Network.IOManager
import Ouroboros.Network.Mux hiding (MiniProtocol (..))
import Ouroboros.Network.MuxMode
import Ouroboros.Network.PeerSelection as PeerSelection
import Ouroboros.Network.PeerSelection.Churn as PeerSelection
import Ouroboros.Network.PeerSelection.PeerSelectionActions as PeerSelection
import Ouroboros.Network.PeerSelection.RootPeersDNS qualified as RootPeersDNS
import Ouroboros.Network.PeerSelection.State.LocalRootPeers qualified as LocalRootPeers
import Ouroboros.Network.PeerSharing (PeerSharingRegistry (..))
import Ouroboros.Network.Protocol.Handshake
import Ouroboros.Network.RethrowPolicy
import Ouroboros.Network.Server qualified as Server
import Ouroboros.Network.Snocket (LocalAddress (..), LocalSocket (..),
           RemoteAddress, localSocketFileDescriptor, makeLocalBearer)
import Ouroboros.Network.Snocket qualified as Snocket
import Ouroboros.Network.Socket (configureSocket, configureSystemdSocket)
import Ouroboros.Network.Util (PrettyShow (..))


socketAddressType :: Socket.SockAddr -> Maybe AddressType
socketAddressType Socket.SockAddrInet {}  = Just IPv4Address
socketAddressType Socket.SockAddrInet6 {} = Just IPv6Address
socketAddressType Socket.SockAddrUnix {}  = Nothing

-- | The buckets behind scheduled egress, shared by every node-to-node
-- connection, with the configured lane rule; the rotation's seed comes from
-- the generator. Shares that do not fit the budget are refused.
mkEgressPolicy :: (MonadSTM m, MonadMonotonicTime m, MonadThrow m)
               => StdGen -> EgressScheduling -> m (Mx.EgressPolicy m)
mkEgressPolicy rng es@EgressScheduling { esBudget, esCapacity, esSlicePercent, esFloorPercent,
                                         esRotationPeriod, esLaneOf } = do
  when (not (egressSharesFit es)) $
    throwIO (EgressSharesOverBudget esSlicePercent esFloorPercent)
  let rotation = egressRotation (fst (genWord64 rng)) esRotationPeriod
  budget <- Mx.newBucket esBudget esCapacity (Just rotation)
  when (esFloorPercent > 0) $
    Mx.attachFloor budget (fromIntegral esFloorPercent / 100)
  slice  <- if esSlicePercent > 0
               then Just <$> Mx.newBucket (esBudget * fromIntegral esSlicePercent / 100)
                                          esCapacity Nothing
               else return Nothing
  return Mx.EgressPolicy { Mx.egressBudget = budget, Mx.egressSlice = slice,
                           Mx.egressLaneOf = esLaneOf }

runM
    :: forall m ntnFd ntnAddr ntnVersion ntnVersionData
                ntcFd ntcAddr ntcVersion ntcVersionData
                resolver exception a
                extraState extraDebugState extraPeers
                extraAPI extraFlags extraChurnArgs.

       ( Alternative (STM m)
       , MonadAsync       m
       , MonadDelay       m
       , MonadEvaluate    m
       , MonadFix         m
       , MonadFork        m
       , MonadLabelledSTM m
       , MonadTraceSTM    m
       , MonadMask        m
       , MonadCatch  (STM m)
       , MonadTime        m
       , MonadTimer       m
       , MonadMVar        m
       , Typeable   ntnAddr
       , Hashable   ntnAddr
       , PrettyShow ntnAddr
       , NFData     ntnVersion
       , Typeable   ntnVersion
       , Ord        ntnVersion
       , Show       ntnVersion
       , NFData     ntnVersionData
       , Show       ntnVersionData
       , Typeable   ntcAddr
       , Ord        ntcAddr
       , PrettyShow ntcAddr
       , NFData     ntcVersion
       , Ord        ntcVersion
       , NFData     ntcVersionData
       , Monoid extraPeers
       , Eq extraFlags
       , Exception exception
       , NFData a
       , SupportsPeerSelectionState extraPeers ntnAddr
       )
       -- | interfaces
    => Interfaces ntnFd ntnAddr ntcFd ntcAddr
                  resolver m
    -> -- | tracers
       Tracers ntnAddr ntnVersion ntnVersionData
               ntcAddr ntcVersion ntcVersionData
               extraState extraDebugState extraFlags
               extraPeers m
       -- | arguments
    -> Arguments extraState extraDebugState extraFlags
                 extraPeers extraAPI extraChurnArgs
                 exception resolver m
                 ntnFd ntnAddr ntnVersion ntnVersionData
                       ntcAddr ntcVersion ntcVersionData
    -> -- | configuration
       Configuration extraFlags m ntnFd ntnAddr ntcFd ntcAddr

    -> -- | protocol handlers
       Applications ntnAddr ntnVersion ntnVersionData
                    ntcAddr ntcVersion ntcVersionData
                    extraFlags m a
    -> m Void
runM Interfaces
       { diNtnSnocket
       , diNtnBearer
       , diWithBuffer
       , diNtnConfigureSocket
       , diNtnConfigureSystemdSocket
       , diNtnAddressType
       , diNtnToPeerAddr
       , diNtcSnocket
       , diNtcBearer
       , diNtcGetFileDescriptor
       , diNtcConfigureSocketFile
       , diRng
       , diDnsActions
       , diConnStateIdSupply
       }
     Tracers
       { dtMuxTracer
       , dtChannelTracer
       , dtBearerTracer
       , dtLocalMuxTracer
       , dtLocalChannelTracer
       , dtLocalBearerTracer
       , dtDiffusionTracer = tracer
       , dtTracePeerSelectionTracer
       , dtDebugPeerSelectionTracer
       , dtTracePeerSelectionCounters
       , dtPeerSelectionActionsTracer
       , dtTraceLocalRootPeersTracer
       , dtTracePublicRootPeersTracer
       , dtTraceLedgerPeersTracer
       , dtConnectionManagerTracer
       , dtConnectionManagerTransitionTracer
       , dtServerTracer
       , dtInboundGovernorTracer
       , dtInboundGovernorTransitionTracer
       , dtLocalConnectionManagerTracer
       , dtLocalServerTracer
       , dtLocalInboundGovernorTracer
       , dtDnsTracer
       , dtMuxCountersTracer
       , dtPoolRelaysTracer
       , dtEgressStandingTracer
       }
     Arguments
       { daNtnDataFlow
       , daNtnPeerSharing
       , daUpdateVersionData
       , daNtnHandshakeArguments
       , daNtcHandshakeArguments
       , daLedgerPeersCtx
       , daEmptyExtraState
       , daEmptyExtraCounters
       , daExtraPeersAPI
       , daInstallSigUSR1Handler
       , daPeerSelectionGovernorArgs
       , daToExtraPeers
       , daRequestPublicRootPeers
       , daPeerChurnGovernor
       , daExtraChurnArgs
       , daSRVPrefix
       , daEgressPoolKey
       , daFreshBytes
       , daFreshMaxBytes
       }
     Configuration
       { dcIPv4Address
       , dcIPv6Address
       , dcLocalAddress
       , dcAcceptedConnectionsLimit
       , dcMode = diffusionMode
       , dcPublicPeerSelectionVar
       , dcPeerSelectionTargets
       , dcReadLocalRootPeers
       , dcReadPublicRootPeers
       , dcPeerSharing
       , dcReadUseLedgerPeers
       , dcProtocolIdleTimeout
       , dcTimeWaitTimeout
       , dcDeadlineChurnInterval
       , dcBulkChurnInterval
       , dcReadLedgerPeerSnapshot
       , dcMuxForkPolicy
       , dcLocalMuxForkPolicy
       , dcMuxCountersInterval
       , dcEgressScheduling
       }
     Applications
       { daApplicationInitiatorMode
       , daApplicationInitiatorResponderMode
       , daLocalResponderApplication
       , daRethrowPolicy
       , daLocalRethrowPolicy
       , daReturnPolicy
       , daRepromoteErrorDelay
       , daPeerSelectionPolicy
       , daPeerSharingRegistry
       }
  = do
    -- Scheduled egress, when configured: the buckets behind it, shared by
    -- every node-to-node mux and read by the counters loop, and the
    -- residual tier's credit buckets, one per big-ledger pool, refilled by
    -- the bytes the chain freshly announces and sized by the most one
    -- announcement can carry, both read from consensus; a stranger's own
    -- bucket is locked for 'esStrangerLock' of wall-clock time from its
    -- connection
    egress <- traverse (\es -> (,,) es <$> mkEgressPolicy egressRng es
                                       <*> newPoolAllowances (Allowance <$> daFreshMaxBytes)
                                                             (Fresh <$> daFreshBytes)
                                                             (esStrangerLock es))
                       dcEgressScheduling

    -- The mux counters, traced every interval for as long as diffusion runs:
    -- a set for the node-to-node muxes and, with a local address, one for
    -- the node-to-client muxes; at an interval of zero, or less, none. If we
    -- have a local address, race the remote and local threads. Otherwise
    -- just launch the remote thread.
    Mx.withCounters dcMuxCountersInterval (isJust dcLocalAddress)
                    ((\(_, policy, _) -> Mx.egressBuckets policy) <$> egress) dtMuxCountersTracer $
      \muxCounters localMuxCounters -> do
        -- Thread to which 'RethrowPolicy' will throw fatal exceptions: the
        -- one that runs the remote thread, or waits on its race with the
        -- local one; with counters kept, a child of the race with their loop.
        mainThreadId <- myThreadId
        case dcLocalAddress of
          Just addr ->
            fmap (either id id) $
              mkRemoteThread mainThreadId muxCounters egress
              `Async.race`
              mkLocalThread mainThreadId addr localMuxCounters
          Nothing ->
              mkRemoteThread mainThreadId muxCounters egress

  where
    (ledgerPeersRng, rng1) = splitGen diRng
    (churnRng,       rng2) = splitGen rng1
    (fuzzRng,        rng3) = splitGen rng2
    (cmLocalStdGen,  rng4) = splitGen rng3
    (cmStdGen1,      rng5) = splitGen rng4
    (cmStdGen2,      rng6) = splitGen rng5
    (egressRng,      rng7) = splitGen rng6
    peerSelectionActionsRng = rng7

    mkInboundPeersMap :: IG.PublicState ntnAddr ntnVersionData
                      -> Map ntnAddr PeerSharing
    mkInboundPeersMap
      IG.PublicState { IG.inboundDuplexPeers }
      =
      Map.map daNtnPeerSharing inboundDuplexPeers

    -- TODO: this policy should also be used in `PeerStateActions` and
    -- `InboundGovernor` (when creating or accepting connections)
    rethrowPolicy =
      -- Only the 'IOManagerError's are fatal, all the other exceptions in the
      -- networking code will only shutdown the bearer (see 'ShutdownPeer' why
      -- this is so).
      RethrowPolicy (\_ctx err ->
        case fromException err of
          Just (_ :: IOManagerError) -> ShutdownNode
          Nothing                    -> mempty)
      <>
      -- IOError rethrow-policy
      --
      -- After a critical bug, we decided that `IOError` policy should only
      -- kill the connection which thrown it.  `IOError`s are not propagated.
      -- There's a risk that one could arm an attack if one discovers
      -- a mechanism to trigger fatal `IOError`s, e.g. through a kernel bug.
      --
      -- It is responsibility for an SPO to monitor the node if it is making
      -- progress and have enough resources to do so, e.g. if it has enough
      -- memory, file descriptors.
      --
      -- The `ouroboros-network` guarantees running on a fixed number of file
      -- descriptors given a topology file, see
      -- https://github.com/IntersectMBO/ouroboros-network/issues/4585#issuecomment-1591777447
      -- There's also a calculation for `ouroboros-consensus`, see
      -- https://github.com/IntersectMBO/ouroboros-consensus/issues/20#issuecomment-1514554680
      -- File descriptors could be drained by the tracing system in
      -- `cardano-node` (such a bug existed), or even an external process.
      --
      RethrowPolicy (\_ctx err ->
        case fromException err :: Maybe IOException of
          Just {} -> mempty
          Nothing -> mempty)
      <>
      RethrowPolicy (\ctx err -> case  (ctx, fromException err) of
                        (OutboundError, Just Mx.UnknownMiniProtocol {})
                          -> ShutdownPeer
                        _ -> mempty)


    -- | mkLocalThread - create local connection manager
    --
    mkLocalThread :: ThreadId m -> Either ntcFd ntcAddr -> Maybe (Mx.Counters m) -> m Void
    mkLocalThread mainThreadId localAddr localMuxCounters = do
     labelThisThread "diffusion-local"
     withLocalSocket tracer diNtcGetFileDescriptor
                     diNtcConfigureSocketFile
                     diNtcSnocket localAddr
      $ \localSocket -> do
        localInbInfoChannel <- newInformationChannel

        let localConnectionLimits = AcceptedConnectionsLimit maxBound maxBound 0

            mkLocalConnectionHandler :: MkNodeToClientConnectionHandler
                                          ntcFd ntcAddr ntcVersion ntcVersionData m
            mkLocalConnectionHandler responderMuxChannelTracer =
              makeConnectionHandler
                Mx.Tracers {
                  Mx.tracer        = dtLocalMuxTracer,
                  Mx.channelTracer = dtLocalChannelTracer,
                  Mx.bearerTracer  = dtLocalBearerTracer
                }
                dcLocalMuxForkPolicy
                localMuxCounters
                Nothing                       -- node-to-client egress is not scheduled
                daNtcHandshakeArguments
                ( ( \ (OuroborosApplication apps)
                   -> TemperatureBundle
                        (WithHot apps)
                        (WithWarm [])
                        (WithEstablished [])
                  ) <$> daLocalResponderApplication )
                (mainThreadId, rethrowPolicy <> daLocalRethrowPolicy)
                (MuxResponderConnectionHandler responderMuxChannelTracer)

            localWithConnectionManager
              :: InformationChannel
                   (IG.Event 'ResponderMode handle initiatorCtx ntcAddr versionData m c b) m
              -> ConnectionHandler 'ResponderMode (ConnectionHandlerTrace ntcVersion ntcVersionData)
                                   ntcFd ntcAddr handle (HandlerError versionNumber) version
                                   versionData m
              -> (   ConnectionManager 'ResponderMode ntcFd ntcAddr handle
                                       (HandlerError versionNumber) m
                  -> m x)
              -> m x
            localWithConnectionManager responderInfoChannel connectionHandler k =
              CM.with CM.Arguments {
                  CM.tracer              = dtLocalConnectionManagerTracer,
                  CM.trTracer            = nullTracer, -- TODO: issue #3320
                  CM.ipv4Address         = Nothing,
                  CM.ipv6Address         = Nothing,
                  CM.addressType         = const Nothing,
                  CM.snocket             = diNtcSnocket,
                  CM.makeBearer          = diNtcBearer,
                  CM.withBuffer          = diWithBuffer,
                  CM.configureSocket     = \_ _ -> return (),
                  CM.timeWaitTimeout     = local_TIME_WAIT_TIMEOUT,
                  CM.outboundIdleTimeout = local_PROTOCOL_IDLE_TIMEOUT,
                  CM.connectionDataFlow  = ntcDataFlow,
                  CM.prunePolicy         = Diffusion.Policies.prunePolicy,
                  CM.stdGen              = cmLocalStdGen,
                  CM.connectionsLimits   = localConnectionLimits,
                  CM.updateVersionData   = \a _ -> a,
                  CM.connStateIdSupply   = diConnStateIdSupply,
                  CM.classifyHandlerError
              }
              (InResponderMode responderInfoChannel)
              connectionHandler
              k

        traceWith tracer . RunLocalServer =<< Snocket.getLocalAddr diNtcSnocket localSocket
        Server.with
          Server.Arguments {
              Server.sockets          = localSocket :| [],
              Server.snocket          = diNtcSnocket,
              Server.tracer           = dtLocalServerTracer,
              Server.connectionLimits = localConnectionLimits,
              Server.inboundGovernorArgs =
                IG.Arguments {
                  IG.tracer                = dtLocalInboundGovernorTracer,
                  IG.transitionTracer      = nullTracer,
                  IG.debugTracer           = nullTracer,
                  IG.connectionDataFlow    = ntcDataFlow,
                  IG.idleTimeout           = Nothing,
                  IG.withConnectionManager = localWithConnectionManager localInbInfoChannel,
                  IG.mkConnectionHandler   = mkLocalConnectionHandler,
                  IG.infoChannel           = localInbInfoChannel
                }
              }
          (\inboundGovernorThread _ _ -> Async.wait inboundGovernorThread)


    -- | mkRemoteThread - create remote connection manager
    --
    mkRemoteThread :: ThreadId m -> Maybe (Mx.Counters m)
                   -> Maybe (EgressScheduling, Mx.EgressPolicy m, PoolAllowances m ntnAddr)
                   -> m Void
    mkRemoteThread mainThreadId muxCounters egress = do
      labelThisThread "diffusion-remote"
      let
        exitPolicy :: ExitPolicy a
        exitPolicy = ExitPolicy {
          epReturnDelay = daReturnPolicy,
          epErrorDelay  = daRepromoteErrorDelay
        }

      ipv4Address
        <- traverse (either (Snocket.getLocalAddr diNtnSnocket) pure)
                    dcIPv4Address
      case ipv4Address of
        Just addr | Just IPv4Address <- diNtnAddressType addr
                  -> pure ()
                  | otherwise
                  -> throwIO (UnexpectedIPv4Address addr)
        Nothing   -> pure ()

      ipv6Address
        <- traverse (either (Snocket.getLocalAddr diNtnSnocket) pure)
                    dcIPv6Address
      case ipv6Address of
        Just addr | Just IPv6Address <- diNtnAddressType addr
                  -> pure ()
                  | otherwise
                  -> throwIO (UnexpectedIPv6Address addr)
        Nothing   -> pure ()

      lookupReqs <- case (ipv4Address, ipv6Address) of
                           (Just _ , Nothing) -> return RootPeersDNS.LookupReqAOnly
                           (Nothing, Just _ ) -> return RootPeersDNS.LookupReqAAAAOnly
                           (Just _ , Just _ ) -> return RootPeersDNS.LookupReqAAndAAAA
                           (Nothing, Nothing) -> throwIO NoSocket

      localRootsVar <- newTVarIO mempty

      -- the scheduled connections, for the sweep that reports their standings
      standingRegistry <- newStandingRegistry

      -- since when a peer is hot upstream
      let hotSinceOf :: ntnAddr -> STM m (Maybe Time)
          hotSinceOf addr = Map.lookup addr . PeerSelection.hotUpstreamSince
                              <$> readTVar dcPublicPeerSelectionVar

          -- a peer's class, read at every query of the rule: a local root; a
          -- partner, a duplex peer hot both ways for 'esTenureThreshold',
          -- served as one while its own bucket has credit; or one of the
          -- rest, whom the credit buckets then class
          classOf :: DiffTime -> ntnAddr -> DataFlow -> STM m Bool -> Time -> STM m StandingClass
          classOf tenureThreshold addr dataFlow remoteHot now = do
            -- the governor's view of the groups
            groups <- readTVar localRootsVar
            standingClassWith groups (hotSinceOf addr) tenureThreshold dataFlow remoteHot now addr

          -- per connection: its rank rule and the sink its scheduled bytes
          -- go to, sharing the buckets of its pool or its own. The reading
          -- the rule ranks it by is the one the registry keeps for the
          -- sweep, until the connection ends
          egressRuleOf :: EgressScheduling -> PoolAllowances m ntnAddr -> EgressPolicyRule m ntnAddr
          egressRuleOf es allowances addr dataFlow remoteHot = do
            now <- getMonotonicTime
            let classAt = classOf (esTenureThreshold es) addr dataFlow remoteHot
                -- the address has pool buckets, as the rule finds them
                inPool  = not . null <$> bucketsFor allowances (daEgressPoolKey addr)
            (rule, sink) <- mkEgressRule allowances (esUnchargedProtocols es) (esUnchargedQuota es)
                                         (daEgressPoolKey addr)
                                         (fmap classStanding . classAt) now
            -- last, so nothing is registered if the rule fails
            release <- atomically $
              register standingRegistry addr now
                       (\t -> (,,) <$> classAt t <*> inPool <*> hotSinceOf addr)
            return (rule, sink, atomically release)

          -- the connection handler's: the policy with the rule
          egressHandler = (\(es, policy, allowances) -> (policy, egressRuleOf es allowances)) <$> egress

      -- churn will set initial targets
      peerSelectionTargetsVar <- newTVarIO PeerSelection.nullPeerSelectionTargets

      countersVar <- newTVarIO (PeerSelection.emptyPeerSelectionCounters daEmptyExtraCounters)

      -- Design notes:
      --  - We splitGen the following code into two parts:
      --    - Part (a): plumb data flow (in particular arguments and tracersr)
      --      and define common functions as a sequence of 'let's in which we
      --      define needed 'withXXX' functions (and similar) which
      --       - are used in Part (b),
      --       - handle the plumbing of tracers, and
      --       - capture commonalities between the two cases.
      --
      --    - Part (b): capturing the major control-flow of runM:
      --      in particular, two different case alternatives in which is captured
      --      the monadic flow of the program stripped down to its essence:
      ---     ```
      --       <setup...>
      --       case diffusionMode of
      --         InitiatorOnlyDiffusionMode -> ...
      --         InitiatorAndResponderDiffusionMode -> ...
      --      ```

      --
      -- Part (a): plumb data flow and define common functions
      --

      let connectionManagerArguments'
            :: forall handle b.
               PrunePolicy ntnAddr
            -> StdGen
            -> CM.Arguments
                 (ConnectionHandlerTrace ntnVersion ntnVersionData)
                 ntnFd ntnAddr handle (HandlerError ntnVersion) ntnVersion ntnVersionData m a b
          connectionManagerArguments' prunePolicy stdGen =
            CM.Arguments {
              CM.tracer              = dtConnectionManagerTracer,
              CM.trTracer            =
                fmap CM.abstractState
                `contramap` dtConnectionManagerTransitionTracer,
              CM.ipv4Address,
              CM.ipv6Address,
              CM.addressType         = diNtnAddressType,
              CM.snocket             = diNtnSnocket,
              CM.makeBearer          = diNtnBearer,
              CM.withBuffer          = diWithBuffer,
              CM.configureSocket     = diNtnConfigureSocket,
              CM.connectionDataFlow  = daNtnDataFlow,
              CM.prunePolicy         = prunePolicy,
              CM.stdGen,
              CM.connectionsLimits   = dcAcceptedConnectionsLimit,
              CM.timeWaitTimeout     = dcTimeWaitTimeout,
              CM.outboundIdleTimeout = dcProtocolIdleTimeout,
              CM.updateVersionData   = daUpdateVersionData,
              CM.connStateIdSupply   = diConnStateIdSupply,
              CM.classifyHandlerError
            }

      let makeConnectionHandler'
            :: forall muxMode initiatorCtx responderCtx b c.
               Versions ntnVersion ntnVersionData
                 (OuroborosBundle muxMode initiatorCtx responderCtx ByteString m b c)
            -> MkMuxConnectionHandler
                 muxMode ntnFd initiatorCtx responderCtx ntnAddr
                 ntnVersion ntnVersionData ByteString m b c
            -> MuxConnectionHandler muxMode ntnFd initiatorCtx responderCtx ntnAddr
                                    ntnVersion ntnVersionData ByteString m b c
          makeConnectionHandler' versions =
            makeConnectionHandler
              Mx.Tracers {
                Mx.tracer        = dtMuxTracer,
                Mx.channelTracer = dtChannelTracer,
                Mx.bearerTracer  = dtBearerTracer
              }
              dcMuxForkPolicy
              muxCounters
              egressHandler
              daNtnHandshakeArguments
              versions
              (mainThreadId, rethrowPolicy <> daRethrowPolicy)

          -- | Capture the two variations (InitiatorMode,InitiatorResponderMode) of
          --   withConnectionManager:

          withConnectionManagerInitiatorOnlyMode k =
            CM.with
              (connectionManagerArguments' simplePrunePolicy cmStdGen1)
                 -- Server is not running, it will not be able to
                 -- advise which connections to prune.  It's also not
                 -- expected that the governor targets will be larger
                 -- than limits imposed by 'cmConnectionsLimits'.
              NotInResponderMode
              (makeConnectionHandler' daApplicationInitiatorMode
                                      MuxInitiatorConnectionHandler)
              k

          withConnectionManagerInitiatorAndResponderMode
            responderInfoChannel connectionHandler k =
              CM.with
                  (connectionManagerArguments' Diffusion.Policies.prunePolicy
                                               cmStdGen2)
                  (InResponderMode responderInfoChannel)
                  connectionHandler
                  k

      --
      -- peer state actions
      --
      -- Peer state actions run a job pool in the background which
      -- tracks threads forked by 'PeerStateActions'
      --

      let -- | parameterized version of 'withPeerStateActions'
          withPeerStateActions'
            :: forall (muxMode :: Mx.Mode) responderCtx socket b c.
               NFData b
            => HasInitiator muxMode ~ True
            => MuxConnectionManager
                 muxMode socket (ExpandedInitiatorContext ntnAddr extraFlags m)
                 responderCtx ntnAddr ntnVersionData ntnVersion
                 ByteString m a b
            -> (PeerSelection.PeerStateActions
                  ntnAddr extraFlags
                  (PeerConnectionHandle muxMode responderCtx ntnAddr
                     extraFlags ntnVersionData ByteString m a b)
                  m
                -> m c)
            -> m c
          withPeerStateActions' connectionManager =
            withPeerStateActions
              PeerStateActionsArguments {
                    spsTracer = dtPeerSelectionActionsTracer,
                    spsDeactivateTimeout = Diffusion.Policies.deactivateTimeout,
                    spsCloseConnectionTimeout =
                      Diffusion.Policies.closeConnectionTimeout,
                    spsConnectionManager = connectionManager,
                    spsExitPolicy = exitPolicy,
                    spsRethrowPolicy = rethrowPolicy,
                    spsMainThreadId = mainThreadId
                  }

      dnsSemaphore <- RootPeersDNS.newLedgerAndPublicRootDNSSemaphore
      let dnsActions =
            PeerActionsDNS {
              paToPeerAddr = diNtnToPeerAddr
            , paDnsActions = diDnsActions dtDnsTracer lookupReqs diNtnToPeerAddr
            }

          -- the thread that keeps the credit buckets' address index in step
          -- with the ledger's big pools, when egress is scheduled and the
          -- node serves: with a slice, an initiator-only node queues nothing
          -- at the pool tier; without one its tx bodies rank as strangers,
          -- then with the rest, behind its local roots: an order only a
          -- saturated budget enforces, which its own few bodies and requests
          -- never fill. On lookup workers of its own, so the governor's
          -- lookups never wait on it
          withPoolRelays :: forall x. (Maybe (Async m Void) -> m x) -> m x
          withPoolRelays k =
            case (diffusionMode, egress) of
                 (InitiatorAndResponderDiffusionMode, Just (_, _, allowances)) ->
                   Async.withAsync
                     (do labelThisThread "Pool relays"
                         poolRelaysThread PoolRelaysArgs {
                             prTracer       = dtPoolRelaysTracer,
                             prConsensus    = daLedgerPeersCtx,
                             prUseLedger    = dcReadUseLedgerPeers,
                             prSnapshot     = dcReadLedgerPeerSnapshot,
                             prSRVPrefix    = daSRVPrefix,
                             prDNS          = dnsActions,
                             prAddressKey   = daEgressPoolKey,
                             prMaxRelays    = poolRelaysMaxRelays,
                             prMaxAddresses = poolRelaysMaxAddresses,
                             prMaxEntries   = poolRelaysMaxEntries,
                             -- about an hour, a prime so the polls never fall
                             -- into step with the ledger peers thread's; stake
                             -- changes once an epoch, relays whenever a pool
                             -- re-registers, and a relay that moved sits in
                             -- the stranger class until the next poll
                             prPollInterval = 4019,
                             -- a boot before DNS answers, or a poll that
                             -- failed, is tried again sooner
                             prRetryInterval = 61
                           } allowances)
                     (k . Just)
                 _ -> k Nothing

          -- the thread that reports the standings the scheduled connections
          -- hold, whatever the node's mode
          withStandingSweep :: forall x. (Maybe (Async m Void) -> m x) -> m x
          withStandingSweep k =
            case egress of
                 Just _  ->
                   Async.withAsync
                     (do labelThisThread "Egress standing"
                         standingSweep dtEgressStandingTracer standingRegistry)
                     (k . Just)
                 Nothing -> k Nothing
      --
      -- Run peer selection (p2p governor)
      --
      let
          withPeerSelectionActions'
            :: m (Map ntnAddr PeerSharing)
            -> PeerStateActions
                 ntnAddr
                 extraFlags
                 (PeerConnectionHandle
                    muxMode responderCtx ntnAddr extraFlags ntnVersionData bytes m a b)
                 m
            -> ((Async m Void, Async m Void)
                -> PeerSelectionActions
                     extraState
                     extraFlags
                     extraPeers
                     extraAPI
                     ntnAddr
                     (PeerConnectionHandle
                        muxMode responderCtx ntnAddr extraFlags ntnVersionData bytes m a b)
                     m
                -> m c)
            -> m c
          withPeerSelectionActions' readInboundPeers peerStateActions =
              withPeerSelectionActions dtTraceLocalRootPeersTracer
                                       localRootsVar
                                       dnsActions
                                       (\getLedgerPeers -> PeerSelectionActions {
                                         peerSelectionTargets       = dcPeerSelectionTargets,
                                         readPeerSelectionTargets   = readTVar peerSelectionTargetsVar,
                                         getLedgerStateCtx          = daLedgerPeersCtx,
                                         readLocalRootPeersFromFile = dcReadLocalRootPeers,
                                         readLocalRootPeers         = readTVar localRootsVar,
                                         peerSharing                = dcPeerSharing,
                                         peerConnToPeerSharing      = pchPeerSharing daNtnPeerSharing,
                                         requestPeerShare           =
                                           requestPeerSharingResult (readTVar (getPeerSharingRegistry daPeerSharingRegistry)),
                                         requestPublicRootPeers     =
                                           case daRequestPublicRootPeers of
                                             Nothing ->
                                               PeerSelection.requestPublicRootPeersImpl
                                                 dtTracePublicRootPeersTracer
                                                 dcReadPublicRootPeers
                                                 dnsActions
                                                 dnsSemaphore
                                                 daToExtraPeers
                                                 getLedgerPeers
                                             Just requestPublicRootPeers' ->
                                               requestPublicRootPeers' dnsActions dnsSemaphore daToExtraPeers getLedgerPeers,
                                         readInboundPeers =
                                           case dcPeerSharing of
                                             PeerSharingDisabled -> pure Map.empty
                                             PeerSharingEnabled  -> readInboundPeers,
                                         readLedgerPeerSnapshot = dcReadLedgerPeerSnapshot,
                                         extraPeersAPI             = daExtraPeersAPI,
                                         peerStateActions
                                       })
                                       WithLedgerPeersArgs {
                                         wlpRng                   = ledgerPeersRng,
                                         wlpConsensusInterface    = daLedgerPeersCtx,
                                         wlpTracer                = dtTraceLedgerPeersTracer,
                                         wlpGetUseLedgerPeers     = dcReadUseLedgerPeers,
                                         wlpGetLedgerPeerSnapshot = dcReadLedgerPeerSnapshot,
                                         wlpSemaphore             = dnsSemaphore,
                                         wlpSRVPrefix             = daSRVPrefix
                                       }
                                       peerSelectionActionsRng

          peerSelectionGovernor'
            :: Tracer m (DebugPeerSelection extraState extraFlags extraPeers ntnAddr)
            -> StrictTVar m (PeerSelectionState extraState extraFlags extraPeers ntnAddr
                (PeerConnectionHandle muxMode responderCtx ntnAddr extraFlags ntnVersionData ByteString m a b))
            -> PeerSelectionActions
                extraState extraFlags extraPeers
                extraAPI ntnAddr
                (PeerConnectionHandle muxMode responderCtx ntnAddr extraFlags ntnVersionData ByteString m a b)
                m
            -> m Void
          peerSelectionGovernor' peerSelectionTracer dbgVar peerSelectionActions =
            PeerSelection.peerSelectionGovernor
              dtTracePeerSelectionTracer
              peerSelectionTracer
              dtTracePeerSelectionCounters
              daPeerSelectionGovernorArgs
              fuzzRng
              daEmptyExtraState
              mempty
              peerSelectionActions
              daPeerSelectionPolicy
              PeerSelectionInterfaces {
                countersVar,
                publicStateVar     = dcPublicPeerSelectionVar,
                debugStateVar      = dbgVar,
                readUseLedgerPeers = dcReadUseLedgerPeers
              }


      --
      -- The peer churn governor:
      --
      let peerChurnGovernor' =
            daPeerChurnGovernor
              PeerChurnArgs {
                pcaPeerSelectionTracer = dtTracePeerSelectionTracer
              , pcaDeadlineInterval    = dcDeadlineChurnInterval
              , pcaBulkInterval        = dcBulkChurnInterval
              , pcaPeerRequestTimeout  = policyPeerShareOverallTimeout daPeerSelectionPolicy
              , pcaRng                 = churnRng
              , pcaPeerSelectionVar    = peerSelectionTargetsVar
              , pcaReadCounters        = readTVar countersVar
              , getLedgerPeersAPI      = daLedgerPeersCtx
              , getLocalRootHotTarget  =
                   LocalRootPeers.hotTarget
                 . LocalRootPeers.fromGroups
                 <$> readTVar localRootsVar
              , pcaPeerSelectionTargets= dcPeerSelectionTargets
              , getExtraArgs           = daExtraChurnArgs
              }

      --
      -- Two functions only used in InitiatorAndResponder mode
      --
      let
          -- create sockets
          withSockets' f =
            withSockets tracer diNtnSnocket
              (\sock addr -> diNtnConfigureSocket sock (Just addr))
              (\sock addr -> diNtnConfigureSystemdSocket sock addr)
              ( catMaybes
                [ dcIPv4Address
                , dcIPv6Address
                ]
              )
              f

          -- run node-to-node server
          withServer sockets inboundInfoChannel =
           Server.with
             Server.Arguments {
               Server.sockets      = sockets,
               Server.snocket      = diNtnSnocket,
               Server.tracer       = dtServerTracer,
               Server.connectionLimits
                                   = dcAcceptedConnectionsLimit,
               Server.inboundGovernorArgs =
                 IG.Arguments {
                   IG.tracer                = dtInboundGovernorTracer,
                   IG.transitionTracer      = dtInboundGovernorTransitionTracer,
                   IG.debugTracer           = nullTracer,
                   IG.connectionDataFlow    = daNtnDataFlow,
                   IG.idleTimeout           = Just dcProtocolIdleTimeout,
                   IG.withConnectionManager =
                     withConnectionManagerInitiatorAndResponderMode inboundInfoChannel,
                   IG.mkConnectionHandler   =
                       makeConnectionHandler' daApplicationInitiatorResponderMode
                     . MuxInitiatorResponderConnectionHandler daNtnDataFlow,
                   IG.infoChannel           = inboundInfoChannel
                 }
             }

      --
      -- Part (b): capturing the major control-flow of runM:
      --
      withPoolRelays $ \poolRelaysThread_m ->
       withStandingSweep $ \standingSweepThread_m ->
       case diffusionMode of

        -- InitiatorOnly mode, run peer selection only:
        InitiatorOnlyDiffusionMode ->
          withConnectionManagerInitiatorOnlyMode $ \connectionManager -> do
          debugStateVar <- newTVarIO $ PeerSelection.emptyPeerSelectionState fuzzRng daEmptyExtraState mempty
          daInstallSigUSR1Handler connectionManager debugStateVar
          withPeerStateActions' connectionManager $ \peerStateActions->
            withPeerSelectionActions'
              (return Map.empty)
              peerStateActions $
              \(ledgerPeersThread, localRootPeersProviderThread) peerSelectionActions->
                Async.withAsync
                  (peerSelectionGovernor'
                    dtDebugPeerSelectionTracer
                    debugStateVar
                    peerSelectionActions) $ \governorThread ->
                    Async.withAsync
                      peerChurnGovernor' $ \churnGovernorThread ->
                      -- wait for any thread to fail:
                      snd <$> Async.waitAny
                                ([ledgerPeersThread, localRootPeersProviderThread, governorThread, churnGovernorThread]
                                 ++ maybeToList poolRelaysThread_m
                                 ++ maybeToList standingSweepThread_m)

        -- InitiatorAndResponder mode, run peer selection and the server:
        InitiatorAndResponderDiffusionMode -> do
          inboundInfoChannel <- newInformationChannel
          --
          -- node-to-node sockets
          --
          withSockets' \sockets addresses -> do
            --
            -- node-to-node server
            --
            -- begin, unique to InitiatorAndResponder mode:
            traceWith tracer (RunServer addresses)
            -- end, unique to ...
            withServer sockets inboundInfoChannel
              \inboundGovernorThread readInboundState connectionManager -> do
                debugStateVar <- newTVarIO $ PeerSelection.emptyPeerSelectionState fuzzRng daEmptyExtraState mempty
                daInstallSigUSR1Handler connectionManager debugStateVar
                withPeerStateActions' connectionManager $
                  \peerStateActions ->
                    withPeerSelectionActions'
                      (mkInboundPeersMap <$> readInboundState)
                      peerStateActions $
                        \(ledgerPeersThread, localRootPeersProviderThread) peerSelectionActions ->
                          Async.withAsync
                            (do
                              labelThisThread "Peer selection governor"
                              peerSelectionGovernor' dtDebugPeerSelectionTracer debugStateVar peerSelectionActions) $
                                \governorThread -> do
                                  Async.withAsync (do
                                                      labelThisThread "Peer churn governor"
                                                      peerChurnGovernor') $
                                    \churnGovernorThread ->
                                      -- wait for any thread to fail:
                                      snd <$> Async.waitAny ([ ledgerPeersThread
                                                             , localRootPeersProviderThread
                                                             , governorThread
                                                             , churnGovernorThread
                                                             , inboundGovernorThread
                                                             ] ++ maybeToList poolRelaysThread_m
                                                               ++ maybeToList standingSweepThread_m)

-- | Main entry point for data diffusion service.  It allows to:
--
-- * connect to upstream peers;
-- * accept connection from downstream peers, if run in
--  'InitiatorAndResponderDiffusionMode'.
-- * runs a local service which allows to use node-to-client protocol to obtain
--   information from the running system.  This is used by 'cardano-cli' or
--   a wallet and a like local services.
--
run :: ( Monoid extraPeers
       , Eq     extraFlags
       , Exception exception
       , NFData     ntnVersion
       , Typeable   ntnVersion
       , Ord        ntnVersion
       , PrettyShow ntnVersion
       , NFData     ntnVersionData
       , PrettyShow ntnVersionData
       , NFData     ntcVersion
       , Ord        ntcVersion
       , NFData     ntcVersionData
       , NFData   a
       , SupportsPeerSelectionState extraPeers RemoteAddress
       )
    => Arguments
        extraState
        extraDebugState
        extraFlags
        extraPeers
        extraAPI
        extraChurnArgs
        exception
        Resolver
        IO
        Socket
        RemoteAddress
        ntnVersion
        ntnVersionData
        LocalAddress
        ntcVersion
        ntcVersionData
    -> Tracers
        RemoteAddress
        ntnVersion
        ntnVersionData
        LocalAddress
        ntcVersion
        ntcVersionData
        extraState
        extraDebugState
        extraFlags
        extraPeers
        IO
    -> Configuration
        extraFlags
        IO
        Socket
        RemoteAddress
        LocalSocket
        LocalAddress
    -> Applications
        RemoteAddress
        ntnVersion
        ntnVersionData
        LocalAddress
        ntcVersion
        ntcVersionData
        extraFlags
        IO
        a
    -> IO Void
run extraParams tracers args apps = do
    let tracer = dtDiffusionTracer tracers

    -- We run two services: for /node-to-node/ and /node-to-client/.  The
    -- naming convention is that we use /local/ prefix for /node-to-client/
    -- related terms, as this is a local only service running over a unix
    -- socket / windows named pipe.
    handleJust (\e -> case fromException e :: Maybe ExitCode of
                  Nothing -> Just e
                  Just {} -> Nothing)
               (\e -> traceWith tracer (DiffusionErrored e)
                   >> throwIO (DiffusionError e))
         $ withIOManager $ \iocp -> do

             interfaces <- mkInterfaces iocp tracer (dcEgressPollInterval args)
                                        (dcEgressScheduling args >>= esNotSentLowWat)

             runM interfaces
                  tracers
                  extraParams
                  args
                  apps

--
-- Interfaces
--

mkInterfaces :: IOManager
             -> Tracer IO (DiffusionTracer ntnAddr LocalAddress)
             -> DiffTime      -- ^ mux egress poll interval
             -> Maybe Int     -- ^ TCP_NOTSENT_LOWAT for node-to-node sockets
             -> IO (Interfaces Socket
                               RemoteAddress
                               LocalSocket
                               LocalAddress
                               Resolver
                               IO)
mkInterfaces iocp tracer egressPollInterval notSentLowWat = do
  diRng <- newStdGen
  diConnStateIdSupply <- atomically $ CM.newConnStateIdSupply Proxy

  -- Clamp the mux egress poll interval to sane values.
  let egressInterval = max 0 $ min 0.200 egressPollInterval

  return $ Interfaces {
    diNtnSnocket                = Snocket.socketSnocket iocp,
    diNtnBearer                 = makeSocketBearerWith egressInterval notSentLowWat,
    diWithBuffer                = withReadBufferIO,
    diNtnConfigureSocket        = configureSocket,
    diNtnConfigureSystemdSocket =
      configureSystemdSocket
        (SystemdSocketConfiguration `contramap` tracer),
    diNtnAddressType            = socketAddressType,
    diNtnToPeerAddr             = curry IP.toSockAddr,
    diNtcSnocket                = Snocket.localSnocket iocp,
    diNtcBearer                 = makeLocalBearer,
    diNtcGetFileDescriptor      = localSocketFileDescriptor,
    diNtcConfigureSocketFile    = checkLocalSocket tracer,
    diDnsActions                = RootPeersDNS.ioDNSActions,
    diRng,
    diConnStateIdSupply
  }

-- | Trace a warning if the socket file or its parent directory have to broad
-- permissions.
--
-- No-op on Windows (named pipes do not live in a POSIX-permissioned
-- directory) and on WASM (WASI does not implement the POSIX permission
-- model in any meaningful way).
checkLocalSocket
  :: Tracer IO (DiffusionTracer ntnAddr LocalAddress)
  -> LocalAddress
  -> IO ()
#if defined(mingw32_HOST_OS) || defined(wasm32_HOST_ARCH)
checkLocalSocket _ _ = return ()
#else
checkLocalSocket tracer addr@(LocalAddress path) = do
  sockMode <- Unix.fileMode <$> Unix.getFileStatus path
  let otherMask = Unix.otherReadMode .|. Unix.otherWriteMode
  when (Unix.intersectFileModes sockMode otherMask /= Unix.nullFileMode) $
    traceWith tracer (InsecureLocalSocketPermissions addr (fromIntegral sockMode))

  dirMode <- Unix.fileMode <$> Unix.getFileStatus (parentDirectory path)
  let writeMask = Unix.groupWriteMode .|. Unix.otherWriteMode
  when (Unix.intersectFileModes dirMode writeMask /= Unix.nullFileMode) $
    traceWith tracer (InsecureLocalSocketDirectory addr (fromIntegral dirMode))
  where
    parentDirectory :: FilePath -> FilePath
    parentDirectory p = case break (== '/') (reverse p) of
      (_, '/' : revParent) | not (null revParent) -> reverse revParent
      (_, '/' : _)                                -> "/"
      _                                           -> "."
#endif

--
-- Data flow
--

-- | All Node-To-Client protocol connections are considered 'Unidirectional'.
--
ntcDataFlow :: ntcVersionData -> DataFlow
ntcDataFlow _ = Unidirectional
