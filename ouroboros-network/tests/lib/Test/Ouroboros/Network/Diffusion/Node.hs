{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE GADTs                 #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TypeOperators         #-}
{-# LANGUAGE UndecidableInstances  #-}

module Test.Ouroboros.Network.Diffusion.Node
  ( -- * run a node
    Interfaces (..)
  , Arguments (..)
  , run
    -- * node types
  , NtNAddr
  , NtNFD
  , NtNVersion
  , NtNVersionData
  , NtCAddr
  , NtCFD
  , NtCVersion
  , NtCVersionData
  , Node.NtNAddr_ (..)
    -- * extra types used by the node
  , AcceptedConnectionsLimit (..)
  , DiffusionMode (..)
  , PeerAdvertise (..)
  , PeerSelectionTargets (..)
    -- * configuration constants
  , config_REPROMOTE_DELAY
    -- * re-exports
  , Node.BlockGeneratorArgs (..)
  , Node.randomBlockGenerationArgs
  , Node.ntnAddrToRelayAccessPoint
  ) where

import Control.Applicative (Alternative)
import Control.Concurrent.Class.MonadMVar (MonadMVar)
import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (forever)
import Control.Monad.Class.MonadAsync (MonadAsync (wait, withAsync), link)
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadSay
import Control.Monad.Class.MonadST (MonadST)
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI (DiffTime, MonadTime, Time (..))
import Control.Monad.Class.MonadTimer.SI (MonadDelay, MonadTimer, threadDelay)
import Control.Monad.Fix (MonadFix)
import Control.Tracer (Tracer (..), nullTracer)

import Codec.CBOR.Term qualified as CBOR
import Data.Foldable as Foldable (foldl')
import Data.IP (IP (..))
import Data.Map (Map)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Data.Word (Word64)
import Network.DNS (Domain, TYPE)
import System.Random (StdGen, splitGen)

import Ouroboros.Network.CodecCBORTerm
import Ouroboros.Network.ConnectionId (ConnectionId)
import Ouroboros.Network.Hashable (mkUnsafeSalt)
import Ouroboros.Network.Mux (noBindForkPolicy)
import Ouroboros.Network.Protocol.Handshake (HandshakeArguments (..))
import Ouroboros.Network.Protocol.Handshake.Codec (noTimeLimitsHandshake,
           timeLimitsHandshake)
import Ouroboros.Network.Protocol.Handshake.Unversioned
           (unversionedHandshakeCodec, unversionedProtocolDataCodec)
import Ouroboros.Network.Protocol.Handshake.Version (Accept (Accept))

import Ouroboros.Network.AnchoredFragment qualified as AF
import Ouroboros.Network.Block (MaxSlotNo (..), maxSlotNoFromWithOrigin,
           pointSlot)
import Ouroboros.Network.BlockFetch
import Ouroboros.Network.BlockFetch.ConsensusInterface
           (ChainSelStarvation (ChainSelStarvationEndedAt),
           initialWithFingerprint)
import Ouroboros.Network.ConnectionManager.State (ConnStateIdSupply)
import Ouroboros.Network.ConnectionManager.Types (DataFlow (..))
import Ouroboros.Network.Diffusion qualified as Diffusion
import Ouroboros.Network.DiffusionMode
import Ouroboros.Network.ExitPolicy (RepromoteDelay (..))
import Ouroboros.Network.Mock.Chain (Chain, toAnchoredFragment, toOldestFirst)
import Ouroboros.Network.Mock.ConcreteBlock (Block (..), BlockHeader (..),
           convertSlotToTimeForTestsAssumingNoHardFork)
import Ouroboros.Network.Mock.ProducerState (ChainProducerState (..))
import Ouroboros.Network.PeerSelection.Churn (PeerChurnArgs)
import Ouroboros.Network.PeerSelection.Governor (PeerSelectionTargets (..),
           PublicPeerSelectionState (..))
import Ouroboros.Network.PeerSelection.Governor.Types
           (PeerSelectionGovernorArgs, SupportsPeerSelectionState (..))
import Ouroboros.Network.PeerSelection.LedgerPeers (NumberOfPeers)
import Ouroboros.Network.PeerSelection.LedgerPeers.Type
           (LedgerPeersConsensusInterface, SomeLedgerPeersKind, UseLedgerPeers)
import Ouroboros.Network.PeerSelection.PeerAdvertise (PeerAdvertise (..))
import Ouroboros.Network.PeerSelection.PeerSharing (PeerSharing (..))
import Ouroboros.Network.PeerSelection.PeerStateActions (PeerConnectionHandle)
import Ouroboros.Network.PeerSelection.PublicRootPeers (PublicRootPeers)
import Ouroboros.Network.PeerSelection.RelayAccessPoint (RelayAccessPoint,
           SRVPrefix)
import Ouroboros.Network.PeerSelection.RootPeersDNS (DNSLookupType (..),
           DNSSemaphore, PeerActionsDNS)
import Ouroboros.Network.PeerSelection.State.LocalRootPeers (HotValency,
           LocalRootConfig, WarmValency)
import Ouroboros.Network.PeerSelection.Types (PublicExtraPeersAPI (..))
import Ouroboros.Network.Server.RateLimiting (AcceptedConnectionsLimit (..))
import Ouroboros.Network.Snocket (MakeBearer, Snocket, TestAddress (..),
           invalidFileDescriptor)
import Ouroboros.Network.Util (PrettyShow (..))

import Ouroboros.Network.TxSubmission.Inbound.V2.Policy (TxDecisionPolicy,
           TxSubmissionConfig)
import Ouroboros.Network.TxSubmission.Inbound.V2.Registry (txCountersThreadV2)
import Ouroboros.Network.TxSubmission.Inbound.V2.Types (TraceTxLogic)

import Simulation.Network.Snocket (AddressType (..), FD)

import Test.Ouroboros.Network.Data.Script
import Test.Ouroboros.Network.Diffusion.Node.ChainDB (addBlock,
           getBlockPointSet)
import Test.Ouroboros.Network.Diffusion.Node.Kernel (NodeKernel (..), NtCAddr,
           NtCVersion, NtCVersionData, NtNAddr, NtNVersion, NtNVersionData (..))
import Test.Ouroboros.Network.Diffusion.Node.Kernel qualified as Node
-- import Test.Ouroboros.Network.Diffusion.Node.MiniProtocols qualified as Node
import Test.Ouroboros.Network.PeerSelection.RootPeersDNS (DNSLookupDelay,
           DNSTimeout, DomainAccessPoint (..), MockDNSLookupResult,
           mockDNSActions)
import Test.Ouroboros.Network.TxSubmission.Types (Tx)



data Interfaces extraAPI m = Interfaces
    { iNtnSnocket        :: Snocket m (NtNFD m) NtNAddr
    , iNtnBearer         :: MakeBearer m (NtNFD m)
    , iAcceptVersion     :: NtNVersionData -> NtNVersionData -> Accept NtNVersionData
    , iNtnDomainResolver :: DNSLookupType -> [DomainAccessPoint] -> m (Map DomainAccessPoint (Set NtNAddr))
    , iNtcSnocket        :: Snocket m (NtCFD m) NtCAddr
    , iNtcBearer         :: MakeBearer m (NtCFD m)
    , iRng               :: StdGen
    , iDomainMap         :: StrictTVar m (Map (Domain, TYPE) MockDNSLookupResult)
    , iLedgerPeersConsensusInterface
                         :: LedgerPeersConsensusInterface extraAPI m
    , iConnStateIdSupply :: ConnStateIdSupply m
    , iSRVPrefix         :: SRVPrefix
    }

type NtNFD m = FD m NtNAddr
type NtCFD m = FD m NtCAddr

data Arguments extraChurnArgs extraFlags m = Arguments
    { aIPAddress            :: NtNAddr
    , aAcceptedLimits       :: AcceptedConnectionsLimit
    , aDiffusionMode        :: DiffusionMode
    , aKeepAliveInterval    :: DiffTime
    , aPingPongInterval     :: DiffTime
    , aShouldChainSyncExit  :: BlockHeader -> m Bool
    , aChainSyncEarlyExit   :: Bool

    , aPeerTargets          :: PeerSelectionTargets
    , aReadLocalRootPeers   :: STM m [( HotValency
                                      , WarmValency
                                      , Map RelayAccessPoint (LocalRootConfig extraFlags))]
    , aReadPublicRootPeers  :: STM m (Map RelayAccessPoint PeerAdvertise)
    , aPeerSharing          :: PeerSharing
    , aReadUseLedgerPeers   :: STM m UseLedgerPeers
    , aProtocolIdleTimeout  :: DiffTime
    , aTimeWaitTimeout      :: DiffTime
    , aDNSTimeoutScript     :: Script DNSTimeout
    , aDNSLookupDelayScript :: Script DNSLookupDelay
    , aDebugTracer          :: Tracer m String
    , aExtraChurnArgs       :: extraChurnArgs
    , aTxDecisionPolicy     :: TxDecisionPolicy
    , aTxSubmissionConfig   :: TxSubmissionConfig
    , aTxs                  :: [Tx Int]
    , aMuxCountersInterval  :: DiffTime
      -- ^ how often diffusion traces the node-to-node muxes' counters; zero,
      -- and the node keeps none
    , aEgressScheduling     :: Maybe Diffusion.EgressScheduling
      -- ^ scheduled egress for this node's node-to-node connections
    }

run :: forall extraState extraDebugState extraAPI
              extraPeers extraFlags extraChurnArgs
              exception resolver m.
       ( Alternative (STM m)
       , MonadAsync       m
       , MonadDelay       m
       , MonadEvaluate    m
       , MonadFix         m
       , MonadFork        m
       , MonadLabelledSTM m
       , MonadTraceSTM    m
       , MonadMask        m
       , MonadSay         m
       , MonadST          m
       , MonadTime        m
       , MonadTimer       m
       , MonadCatch       (STM m)
       , MonadMVar        m

       , Eq extraFlags
       , Monoid extraPeers
       , SupportsPeerSelectionState extraPeers NtNAddr
       , Exception exception

       , resolver ~ ()
       , forall a. Semigroup a => Semigroup (m a)
       )
    => Node.BlockGeneratorArgs Block StdGen
    -> Interfaces extraAPI m
    -> Arguments extraChurnArgs extraFlags m
    -> extraState
    -> ViewExtraPeers extraPeers
    -> PublicExtraPeersAPI extraPeers NtNAddr
    -> (forall muxMode responderCtx ntnVersionData bytes a b .
        PeerSelectionGovernorArgs
          extraState
          extraDebugState
          extraFlags
          extraPeers
          extraAPI
          NtNAddr
          (PeerConnectionHandle
             muxMode responderCtx NtNAddr extraFlags ntnVersionData bytes m a b)
          exception
          m)
    -> (Map NtNAddr PeerAdvertise -> extraPeers)
    -> (   PeerActionsDNS NtNAddr resolver m
        -> DNSSemaphore m
        -> (Map NtNAddr PeerAdvertise -> extraPeers)
        -> (NumberOfPeers -> SomeLedgerPeersKind -> m (Maybe (Set NtNAddr, DiffTime)))
        -> SomeLedgerPeersKind
        -> StdGen
        -> Int
        -> m (PublicRootPeers extraPeers NtNAddr, DiffTime))
    -> (PeerChurnArgs
             m
             extraChurnArgs
             extraDebugState
             extraFlags
             extraPeers
             extraAPI
             NtNAddr
        -> m Void)
    -> Diffusion.Tracers NtNAddr NtNVersion NtNVersionData
                         NtCAddr NtCVersion NtCVersionData
                         extraState extraDebugState extraFlags
                         extraPeers m
    -> Tracer m (TraceLabelPeer (ConnectionId NtNAddr)
                                (TraceFetchClientState BlockHeader))
    -> Tracer m (TraceTxLogic NtNAddr Int (Tx Int))
    -> (   NodeKernel BlockHeader Block StdGen Int m
        -> StdGen
        -> Diffusion.Applications NtNAddr NtNVersion NtNVersionData
                                  NtCAddr NtCVersion NtCVersionData
                                  extraFlags m ()
       )
    -> m Void
run blockGeneratorArgs ni na
    emptyExtraState emptyExtraCounters
    extraPeersAPI psArgs
    toExtraPeers requestPublicRootPeers peerChurnGovernor
    tracers tracerBlockFetch
    tracerTxLogic mkApps = do
    labelThisThread ("node-" ++ prettyShow (aIPAddress na))
    Node.withNodeKernelThread (aIPAddress na) blockGeneratorArgs (aTxs na)
      $ \ nodeKernel nodeKernelThread -> do
        dnsTimeoutScriptVar <- newTVarIO (aDNSTimeoutScript na)
        dnsLookupDelayScriptVar <- newTVarIO (aDNSLookupDelayScript na)
        -- what consensus would count: fresh bytes growing by the clock, at
        -- the maxima of an 88 kB block, a 37 kB list and a 1 MiB closure
        -- announced once in twenty slots, the reading the node used before
        -- consensus counted announcements
        freshVar <- newTVarIO (0 :: Word64)

        let -- diffusion interfaces
            interfaces :: Diffusion.Interfaces (NtNFD m) NtNAddr
                                               (NtCFD m) NtCAddr
                                               resolver m
            interfaces = Diffusion.Interfaces
              { Diffusion.diNtnSnocket             = iNtnSnocket ni
              , Diffusion.diNtnBearer              = iNtnBearer ni
              , Diffusion.diWithBuffer             = \f -> f Nothing
              , Diffusion.diNtnConfigureSocket     = \_ _ -> return ()
              , Diffusion.diNtnConfigureSystemdSocket
                                                   = \_ _ -> return ()
              , Diffusion.diNtnAddressType         = ntnAddressType
              , Diffusion.diNtnToPeerAddr          = \a b -> TestAddress (Node.IPAddr a b)
              , Diffusion.diNtcSnocket             = iNtcSnocket ni
              , Diffusion.diNtcBearer              = iNtcBearer ni
              , Diffusion.diNtcGetFileDescriptor   = \_ -> pure invalidFileDescriptor
              , Diffusion.diNtcConfigureSocketFile = \_ -> pure ()
              , Diffusion.diRng                    = diffStgGen
              , Diffusion.diDnsActions             = \tracer lookupType toPeerAddr ->
                  mockDNSActions
                    tracer
                    lookupType
                    toPeerAddr
                    (iDomainMap ni)
                    dnsTimeoutScriptVar
                    dnsLookupDelayScriptVar
              , Diffusion.diConnStateIdSupply     = iConnStateIdSupply ni
              }

            extraParameters = Diffusion.Arguments
              { Diffusion.daNtnDataFlow = \NtNVersionData { ntnDiffusionMode } ->
                  case ntnDiffusionMode of
                    InitiatorOnlyDiffusionMode         -> Unidirectional
                    InitiatorAndResponderDiffusionMode -> Duplex
              , Diffusion.daNtnPeerSharing = ntnPeerSharing
              , Diffusion.daUpdateVersionData =
                  \versionData diffusionMode ->
                     versionData { ntnDiffusionMode = diffusionMode }
              , Diffusion.daNtnHandshakeArguments =
                  HandshakeArguments
                    { haHandshakeTracer  = nullTracer
                    , haBearerTracer     = nullTracer
                    , haHandshakeCodec   = unversionedHandshakeCodec
                    , haVersionDataCodec = ntnUnversionedDataCodec
                    , haAcceptVersion    = iAcceptVersion ni
                    , haQueryVersion     = const False
                    , haTimeLimits       = timeLimitsHandshake
                    }
              , Diffusion.daNtcHandshakeArguments =
                  HandshakeArguments
                    { haHandshakeTracer  = nullTracer
                    , haBearerTracer     = nullTracer
                    , haHandshakeCodec   = unversionedHandshakeCodec
                    , haVersionDataCodec = unversionedProtocolDataCodec
                    , haAcceptVersion    = \_ v -> Accept v
                    , haQueryVersion     = const False
                    , haTimeLimits       = noTimeLimitsHandshake
                    }
              , Diffusion.daLedgerPeersCtx                    = iLedgerPeersConsensusInterface ni
              , Diffusion.daEmptyExtraState                   = emptyExtraState
              , Diffusion.daEmptyExtraCounters                = emptyExtraCounters
              , Diffusion.daExtraPeersAPI                     = extraPeersAPI
              , Diffusion.daInstallSigUSR1Handler             = \_ _ -> pure ()
              , Diffusion.daPeerSelectionGovernorArgs         = psArgs
              , Diffusion.daToExtraPeers                      = toExtraPeers
              , Diffusion.daRequestPublicRootPeers            = Just requestPublicRootPeers
              , Diffusion.daPeerChurnGovernor                 = peerChurnGovernor
              , Diffusion.daExtraChurnArgs                    = aExtraChurnArgs na
              , Diffusion.daSRVPrefix                         = iSRVPrefix ni
              , Diffusion.daEgressPoolKey                     = id
              , Diffusion.daFreshBytes                        = readTVar freshVar
              , Diffusion.daFreshMaxBytes                     = return testFreshMaxBytes
              }

        -- the clock runs only with scheduled egress on, whose buckets are
        -- its one reader: off, an idle timer would spend part of the
        -- properties' trace budget on nothing
        let freshClock = case aEgressScheduling na of
                              Nothing -> return ()
                              Just _  -> forever $ do
                                threadDelay 1
                                atomically (modifyTVar freshVar (+ fromIntegral testFreshBytesPerSecond))
        withAsync freshClock $ \_freshClock ->
         withAsync
           (Diffusion.runM interfaces
                           tracers
                           extraParameters
                           (mkArgs (nkPublicPeerSelectionVar nodeKernel))
                           (mkApps nodeKernel keepAliveStdGen))
           $ \ diffusionThread ->
               withAsync (blockFetch nodeKernel) $ \blockFetchLogicThread ->
                 withAsync (txCountersThreadV2
                              (aTxDecisionPolicy na)
                              (aTxSubmissionConfig na)
                              nullTracer
                              tracerTxLogic
                              (nkTxCountersVar nodeKernel)
                              (nkSharedTxStateVar nodeKernel)
                              (nkPeerTxRegistry nodeKernel))
                   $ \txCountersAid -> do
                       -- its error at start, on a policy that fails the
                       -- sanity check, reaches this thread at once
                       link txCountersAid
                       wait diffusionThread
                         <> wait blockFetchLogicThread
                         <> wait nodeKernelThread
                         <> wait txCountersAid
  where
    blockFetch :: NodeKernel BlockHeader Block s txid m
               -> m Void
    blockFetch nodeKernel = do
      blockFetchLogic
        nullTracer
        tracerBlockFetch
        (blockFetchPolicy nodeKernel)
        (nkFetchClientRegistry nodeKernel)
        (nkKeepAliveRegistry nodeKernel)
        (BlockFetchConfiguration {
          bfcMaxConcurrencyBulkSync = 1,
          bfcMaxConcurrencyDeadline = 2,
          bfcMaxRequestsInflight    = 10,
          bfcDecisionLoopIntervalGenesis = 0.04,
          bfcDecisionLoopIntervalPraos = 0.01,
          bfcGenesisBFConfig        = GenesisBlockFetchConfiguration
            { gbfcGracePeriod = 10 },  -- second
          bfcSalt                   = mkUnsafeSalt 0
        })

    blockFetchPolicy :: NodeKernel BlockHeader Block s txid m
                     -> BlockFetchConsensusInterface (ConnectionId NtNAddr)
                                                     BlockHeader Block Block m
    blockFetchPolicy nodeKernel =
        BlockFetchConsensusInterface {
          readCandidateChains    = readTVar (nkClientChains nodeKernel)
                               >>= fmap (fmap toAnchoredFragment) . traverse readTVar,
          readCurrentChain       = toAnchoredFragmentHeader . chainState
                               <$> readTVar (nkChainProducerState nodeKernel),
          readFetchMode          = return $ PraosFetchMode FetchModeBulkSync,
          readFetchedBlocks      = flip Set.member <$> getBlockPointSet (nkChainDB nodeKernel),
          readFetchedMaxSlotNo   = Foldable.foldl' max NoMaxSlotNo
                                 . map (maxSlotNoFromWithOrigin . pointSlot)
                                 . Set.elems
                               <$> getBlockPointSet (nkChainDB nodeKernel),
          mkAddFetchedBlock      =
              pure $ \_p b ->
                atomically (addBlock b (nkChainDB nodeKernel)),

          readChainComparison = pure $ initialWithFingerprint ChainComparison {
                plausibleCandidateChain,
                compareCandidateChains
              },

          blockFetchSize         = \_ -> 1000,
          blockMatchesHeader     = \_ blk -> Just blk,

          headerForgeUTCTime,

          readChainSelStarvation       = pure (ChainSelStarvationEndedAt (Time 0)),
          demoteChainSyncJumpingDynamo = \_ -> pure ()
        }
      where
        plausibleCandidateChain cur candidate =
            AF.headBlockNo candidate > AF.headBlockNo cur

        headerForgeUTCTime =
            convertSlotToTimeForTestsAssumingNoHardFork . headerSlot

        compareCandidateChains c1 c2 =
          AF.headBlockNo c1 `compare` AF.headBlockNo c2

        -- | Convert a 'Chain' to an 'AnchoredFragment' with an header.
        --
        -- The anchor of the fragment will be 'Chain.genesisPoint'.
        toAnchoredFragmentHeader :: Chain Block -> AF.AnchoredFragment BlockHeader
        toAnchoredFragmentHeader = AF.fromOldestFirst AF.AnchorGenesis
                                 . map blockHeader
                                 . toOldestFirst

    ntnAddressType :: NtNAddr -> Maybe AddressType
    ntnAddressType (TestAddress (Node.EphemeralIPv4Addr _)) = Just IPv4Address
    ntnAddressType (TestAddress (Node.EphemeralIPv6Addr _)) = Just IPv6Address
    ntnAddressType (TestAddress (Node.IPAddr (IPv4 _) _))   = Just IPv4Address
    ntnAddressType (TestAddress (Node.IPAddr (IPv6 _) _))   = Just IPv6Address
    ntnAddressType (TestAddress  Node.UnusedAddr)           = Just IPv4Address

    -- various pseudo random generators
    (diffStgGen, keepAliveStdGen) = splitGen (iRng ni)

    ntnUnversionedDataCodec :: VersionDataCodec NtNVersion NtNVersionData
    ntnUnversionedDataCodec = VersionDataCodec { encodeData, decodeData }
      where
        encodeData _ NtNVersionData { ntnDiffusionMode, ntnPeerSharing } =
          let peerSharing = case ntnPeerSharing of
                PeerSharingDisabled -> 0
                PeerSharingEnabled  -> 1
           in case ntnDiffusionMode of
             InitiatorOnlyDiffusionMode         ->
               CBOR.TList [CBOR.TBool False, CBOR.TInt peerSharing]
             InitiatorAndResponderDiffusionMode ->
               CBOR.TList [CBOR.TBool True, CBOR.TInt peerSharing]

        toPeerSharing :: Int -> Either Text PeerSharing
        toPeerSharing 0 = Right PeerSharingDisabled
        toPeerSharing 1 = Right PeerSharingEnabled
        toPeerSharing _ = Left "toPeerSharing: out of bounds"

        decodeData _ (CBOR.TList [CBOR.TBool False, CBOR.TInt a]) = NtNVersionData InitiatorOnlyDiffusionMode <$> toPeerSharing a
        decodeData _ (CBOR.TList [CBOR.TBool True, CBOR.TInt a])  = NtNVersionData InitiatorAndResponderDiffusionMode <$> toPeerSharing a
        decodeData _ _                                            = Left (Text.pack "unversionedDataCodec: unexpected term")

    mkArgs :: StrictTVar m (PublicPeerSelectionState NtNAddr)
           -> Diffusion.Configuration extraFlags m (NtNFD m) NtNAddr (NtCFD m) NtCAddr
    mkArgs dcPublicPeerSelectionVar = Diffusion.Configuration
      { Diffusion.dcIPv4Address   = Right <$> (ntnToIPv4 . aIPAddress) na
      , Diffusion.dcIPv6Address   = Right <$> (ntnToIPv6 . aIPAddress) na
      , Diffusion.dcLocalAddress  = Nothing
      , Diffusion.dcAcceptedConnectionsLimit
                                  = aAcceptedLimits na
      , Diffusion.dcMode          = aDiffusionMode na
      , Diffusion.dcPublicPeerSelectionVar
      , Diffusion.dcPeerSelectionTargets   = aPeerTargets na
      , Diffusion.dcReadLocalRootPeers     = aReadLocalRootPeers na
      , Diffusion.dcReadPublicRootPeers    = aReadPublicRootPeers na
      , Diffusion.dcPeerSharing            = aPeerSharing na
      , Diffusion.dcReadUseLedgerPeers     = aReadUseLedgerPeers na
      , Diffusion.dcProtocolIdleTimeout    = aProtocolIdleTimeout na
      , Diffusion.dcTimeWaitTimeout        = aTimeWaitTimeout na
      , Diffusion.dcDeadlineChurnInterval  = 3300
      , Diffusion.dcBulkChurnInterval      = 300
      , Diffusion.dcReadLedgerPeerSnapshot = pure Nothing -- ^ tested independently
      , Diffusion.dcMuxForkPolicy          = noBindForkPolicy
      , Diffusion.dcLocalMuxForkPolicy     = noBindForkPolicy
      , Diffusion.dcMuxCountersInterval    = aMuxCountersInterval na
      , Diffusion.dcEgressPollInterval     = 0.001
      , Diffusion.dcEgressScheduling       = aEgressScheduling na
      }

--- Utils

ntnToIPv4 :: NtNAddr -> Maybe NtNAddr
ntnToIPv4 ntnAddr@(TestAddress (Node.EphemeralIPv4Addr _)) = Just ntnAddr
ntnToIPv4 ntnAddr@(TestAddress (Node.IPAddr (IPv4 _) _))   = Just ntnAddr
ntnToIPv4 (TestAddress _)                                  = Nothing

ntnToIPv6 :: NtNAddr -> Maybe NtNAddr
ntnToIPv6 ntnAddr@(TestAddress (Node.EphemeralIPv6Addr _)) = Just ntnAddr
ntnToIPv6 ntnAddr@(TestAddress (Node.IPAddr (IPv6 _) _))   = Just ntnAddr
ntnToIPv6 (TestAddress _)                                  = Nothing

--
-- Constants
--

config_REPROMOTE_DELAY :: RepromoteDelay
config_REPROMOTE_DELAY = 10

-- | The most one announcement could carry on the prototype chain the tests
-- were written against, and what it announced per second at that: an 88 kB
-- block, a 37 kB list and a 1 MiB closure, once in twenty slots.
testFreshMaxBytes, testFreshBytesPerSecond :: Int
testFreshMaxBytes = 88000 + 37000 + 1048576
testFreshBytesPerSecond = testFreshMaxBytes `div` 20
