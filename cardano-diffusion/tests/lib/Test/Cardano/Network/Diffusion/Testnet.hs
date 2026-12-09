{-# LANGUAGE BlockArguments      #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE MultiWayIf          #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE NumericUnderscores  #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE PackageImports      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE TypeApplications    #-}

#if defined(mingw32_HOST_OS)
{-# OPTIONS_GHC -Wno-unused-top-binds #-}
#endif
#if __GLASGOW_HASKELL__ >= 908
{-# OPTIONS_GHC -Wno-x-partial #-}
#endif
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Test.Cardano.Network.Diffusion.Testnet (tests) where

import Control.Arrow ((&&&), (>>>))
import Control.Exception (AssertionFailed (..), catch, displayException,
           evaluate, fromException)
import Control.Monad (when)
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadTest (exploreRaces)
import Control.Monad.Class.MonadTime.SI
import Control.Monad.IOSim
import Control.Monad.Trans.State

import Data.Bifoldable (bifoldMap)
import Data.Bifunctor (bimap, first, second)
import Data.Char (ord)
import Data.Dynamic (fromDynamic)
import Data.Foldable (fold, foldr')
import Data.Functor (void)
import Data.IntMap.Strict qualified as IntMap
import Data.IP qualified as IP
import Data.List (intercalate, sort)
import Data.List qualified as List
import Data.List.Trace qualified as Trace
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromJust, fromMaybe, isJust, mapMaybe)
import Data.Monoid (Sum (..))
import Data.Ratio
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (secondsToDiffTime)
import Data.Typeable (Typeable)
import Data.Word (Word32, Word64)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import System.Random (mkStdGen)
import Text.Printf as Text

import Network.DNS.Types qualified as DNS
import Network.Mux qualified as Mux
import Network.Mux.Trace qualified as Mx
import Network.Mux.Types (MiniProtocolDir (..))

import Cardano.Network.ConsensusMode
import Cardano.Network.LedgerStateJudgement
import Cardano.Network.NodeToNode (DiffusionMode (..), chainSyncMiniProtocolNum)
import Cardano.Network.PeerSelection (NumberOfBigLedgerPeers (..),
           PeerTrustable (..), UseBootstrapPeers (..))
import Cardano.Network.PeerSelection qualified as Cardano
import Cardano.Network.PeerSelection.ExtraRootPeers (ExtraPeers)
import Cardano.Network.PeerSelection.ExtraRootPeers qualified as Cardano.ExtraPeers
import Cardano.Network.PeerSelection.Governor.PeerSelectionState qualified as Cardano.ExtraState
import Cardano.Network.PeerSelection.PublicRootPeers qualified as PublicRootPeers
import Cardano.Network.PeerSelection.State.LocalRootPeers qualified as LocalRootPeers

import Ouroboros.Network.Block (BlockNo (..))
import Ouroboros.Network.BlockFetch (FetchMode (..), PraosFetchMode (..),
           TraceFetchClientState (..))
import Ouroboros.Network.ConnectionHandler (ConnectionHandlerTrace (..))
import Ouroboros.Network.ConnectionId
import Ouroboros.Network.ConnectionManager.Core qualified as CM
import Ouroboros.Network.ConnectionManager.State qualified as CM
import Ouroboros.Network.ConnectionManager.Types
import Ouroboros.Network.Diffusion.EgressStanding (StandingChange (..),
           StandingClass, StandingCounts (..), TraceEgressStanding (..),
           countOf)
import Ouroboros.Network.Diffusion.Policies qualified as Diffusion
import Ouroboros.Network.ExitPolicy (RepromoteDelay (..))
import Ouroboros.Network.InboundGovernor qualified as IG
import Ouroboros.Network.Mock.ConcreteBlock (BlockHeader)
import Ouroboros.Network.PeerSelection
import Ouroboros.Network.PeerSelection.Governor qualified as Governor
import Ouroboros.Network.PeerSelection.Governor.Types
import Ouroboros.Network.PeerSelection.PublicRootPeers qualified as PublicRootPeers
import Ouroboros.Network.PeerSelection.RootPeersDNS (DNSorIOError (DNSError))
import Ouroboros.Network.PeerSelection.RootPeersDNS.LocalRootPeers
           (TraceLocalRootPeers (..))
import Ouroboros.Network.PeerSelection.State.EstablishedPeers qualified as EstablishedPeers
import Ouroboros.Network.PeerSelection.State.KnownPeers qualified as KnownPeers
import Ouroboros.Network.PeerSelection.State.LocalRootPeers qualified as LocalRootPeers
import Ouroboros.Network.Server qualified as Server
import Ouroboros.Network.TxSubmission.Inbound.V1 (defaultTxSubmissionConfigV1)
import Ouroboros.Network.TxSubmission.Inbound.V2.Policy
import Ouroboros.Network.TxSubmission.Inbound.V2.Types
import Ouroboros.Network.TxSubmission.Outbound (TxOutboundVersion (..),
           TxSubmissionProtocolError (..))

import Simulation.Network.Snocket (BearerInfo (..), noAttenuation)

import Test.Cardano.Network.Diffusion.Testnet.ChainedTxs (ChainedPeerTxs (..))
import Test.Cardano.Network.Diffusion.Testnet.ChainedTxs qualified as ChainedTxs
import Test.Cardano.Network.Diffusion.Testnet.Simulation
import Test.Ouroboros.Network.TxSubmission.Impaired (Impairment (..),
           noImpairment)

import Test.Ouroboros.Network.ConnectionManager.Timeouts
import Test.Ouroboros.Network.ConnectionManager.Utils
import Test.Ouroboros.Network.Data.AbsBearerInfo
import Test.Ouroboros.Network.Data.Script
import Test.Ouroboros.Network.Data.Signal
import Test.Ouroboros.Network.Data.Signal qualified as Signal
import Test.Ouroboros.Network.Diffusion.Node (config_REPROMOTE_DELAY)
import Test.Ouroboros.Network.Diffusion.Node.Kernel
import Test.Ouroboros.Network.InboundGovernor.Utils
import Test.Ouroboros.Network.LedgerPeers (LedgerPools (..))
import Test.Ouroboros.Network.TxSubmission.TxLogic (ArbTxDecisionPolicy (..))
import Test.Ouroboros.Network.TxSubmission.Types (ArbTxOutboundVersion (..),
           ArbTxSubmissionConfig (..), ArbTxSubmissionConfigs (..), Tx (..),
           TxId, unsafeMkTxDecisionPolicy)
import Test.Ouroboros.Network.Utils hiding (SmallDelay, debugTracer)

import Test.Cardano.Base.QuickCheck qualified as BaseQC
import Test.QuickCheck
import Test.QuickCheck.Monadic as QC
#if !MIN_VERSION_QuickCheck(2,16,0)
import "quickcheck-monoids" Test.QuickCheck.Monoids
#endif
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)


tests :: TestTree
tests =
  testGroup "Ouroboros.Network.Testnet"
  [ testGroup "generators"
    [ testProperty "diffusionScript fixupCommands idempotent"
                   prop_diffusionScript_fixupCommands
    , testProperty "diffusionScript command script valid"
                   prop_diffusionScript_commandScript_valid
    ]
  , testGroup "IOSimPOR"
    [ nightlyTest $ testProperty "no failure"
                                 prop_diffusion_nofail_iosimpor
    , nightlyTest $ testProperty "no livelock"
                                 prop_diffusion_nolivelock_iosimpor
    , nightlyTest $ testProperty "mux counters"
                                 prop_diffusion_mux_counters_iosimpor
    , nightlyTest $ testProperty "dns can recover from fails"
                                 prop_diffusion_dns_can_recover_iosimpor
    , nightlyTest $ testProperty "target established public"
                                 prop_diffusion_target_established_public_iosimpor
    , nightlyTest $ testProperty "target active public"
                                 prop_diffusion_target_active_public_iosimpor
    , nightlyTest $ testProperty "target established local"
                                 prop_diffusion_target_established_local_iosimpor
    , nightlyTest $ testProperty "never connect to peers behind a firewall"
                                 prop_diffusion_never_connect_peer_behind_firewall_iosimpor
    , nightlyTest $ testProperty "target active local"
                                 prop_diffusion_target_active_local_iosimpor
    , nightlyTest $ testProperty "target active root"
                                 prop_diffusion_target_active_root_iosimpor
    , nightlyTest $ testProperty "target active below"
                                 prop_diffusion_target_active_below_iosimpor
    , nightlyTest $ testProperty "target active local below"
                                 prop_diffusion_target_active_local_below_iosimpor
    , nightlyTest $ testProperty "async demotion"
                                 prop_diffusion_async_demotions_iosimpor
    , nightlyTest $ testProperty "target active local above"
                                 prop_diffusion_target_active_local_above_iosimpor
    , nightlyTest $ testProperty "connection manager valid transitions"
                                 prop_diffusion_cm_valid_transitions_iosimpor
    , nightlyTest $ testProperty "connection manager valid transition order"
                                 prop_diffusion_cm_valid_transition_order_iosimpor
    , nightlyTest $ testProperty "connection manager no dodgy traces"
                                 prop_diffusion_cm_no_dodgy_traces_iosimpor
    , nightlyTest $ testProperty "peer selection actions no dodgy traces"
                                 prop_diffusion_peer_selection_actions_no_dodgy_traces_iosimpor
    , nightlyTest $ testProperty "inbound governor valid transitions"
                                 prop_diffusion_ig_valid_transitions_iosimpor
    , nightlyTest $ testProperty "inbound governor valid transition order"
                                 prop_diffusion_ig_valid_transition_order_iosimpor
    , nightlyTest $ testProperty "cm & ig timeouts enforced"
                                 prop_diffusion_timeouts_enforced_iosimpor
    , nightlyTest $ testProperty "any Cold async demotion"
                                 prop_track_coolingToCold_demotions_iosimpor
    , nightlyTest $ testProperty "only bootstrap peers in fallback state"
                                 prop_only_bootstrap_peers_in_fallback_state_iosimpor
    , testGroup "Tx Submission"
      [ nightlyTest $ testProperty "no protocol errors"
                                   prop_no_txSubmission_error_iosimpor
      , nightlyTest $ testProperty "tx chain integrity"
                                   prop_txSubmission_chainIntegrity_iosimpor
      ]
    , testGroup "Churn"
      [ nightlyTest $ testProperty "no timeouts"
                                   prop_churn_notimeouts_iosimpor
      , nightlyTest $ testProperty "steps"
                                   prop_churn_steps_iosimpor
      ]
    , testGroup "unit"
      [ nightlyTest $ testProperty "unit cm"
                                   unit_cm_valid_transitions
      ]
    ]
  , testGroup "IOSim"
    [ testProperty "no failure"
                   prop_diffusion_nofail_iosim
    , testProperty "no livelock"
                   prop_diffusion_nolivelock_iosim
    , testProperty "mux counters"
                   prop_diffusion_mux_counters_iosim
    , testProperty "dns can recover from fails"
                   prop_diffusion_dns_can_recover_iosim
    , testProperty "unit #4191"
                   unit_4191
    , testProperty "target established public"
                   prop_diffusion_target_established_public_iosim
    , testProperty "target active public"
                   prop_diffusion_target_active_public_iosim
    , testProperty "target established local"
                   prop_diffusion_target_established_local_iosim
    , testProperty "never connect to peers behind a firewall"
                   prop_diffusion_never_connect_peer_behind_firewall_iosim
    , testProperty "unit reconnect"
                   prop_unit_reconnect
    , testProperty "target active local"
                   prop_diffusion_target_active_local_iosim
    , testProperty "target active root"
                   prop_diffusion_target_active_root_iosim
    , testProperty "target active below"
                   prop_diffusion_target_active_below_iosim
    , testProperty "target active local below"
                   prop_diffusion_target_active_local_below_iosim
    , testProperty "async demotion"
                   prop_diffusion_async_demotions_iosim
    , testProperty "async demotion (unit)"
                   unit_diffusion_async_demotions
    , testProperty "target active local above"
                   prop_diffusion_target_active_local_above_iosim
    , testProperty "connection manager valid transitions"
                   prop_diffusion_cm_valid_transitions_iosim
    , testProperty "connection manager valid transition order"
                   prop_diffusion_cm_valid_transition_order_iosim
    , testProperty "unit 4258"
                   prop_unit_4258
    , testProperty "connection manager no dodgy traces"
                   prop_diffusion_cm_no_dodgy_traces_iosim
    , testProperty "peer selection actions no dodgy traces"
                   prop_diffusion_peer_selection_actions_no_dodgy_traces_iosim
    , testProperty "inbound governor valid transitions"
                   prop_diffusion_ig_valid_transitions_iosim
    , testProperty "inbound governor valid transition order"
                   prop_diffusion_ig_valid_transition_order_iosim
    , testProperty "cm & ig timeouts enforced"
                   prop_diffusion_timeouts_enforced_iosim
    , testProperty "any Cold async demotion"
                   prop_track_coolingToCold_demotions_iosim
    , testProperty "unit #4177"
                   unit_4177
    , testProperty "connect failure"
                   prop_connect_failure
    , testProperty "accept failure"
                   prop_accept_failure
    , testProperty "only bootstrap peers in fallback state"
                   prop_only_bootstrap_peers_in_fallback_state_iosim
    , testProperty "bootstrap peers timeout"
                   prop_bootstrap_timeout_iosim
    , testGroup "Egress scheduling"
      [ testProperty "tx chain integrity"
                     prop_egress_txSubmission_chainIntegrity
      , testProperty "no failure"
                     prop_egress_diffusion_nofail
      , testProperty "no livelock"
                     prop_egress_diffusion_nolivelock
      , testProperty "connection manager valid transitions"
                     prop_egress_diffusion_cm_valid_transitions
      , testProperty "inbound governor valid transitions"
                     prop_egress_diffusion_ig_valid_transitions
      , testProperty "shrinking never re-runs the same simulation"
                     prop_egress_shrink
      , testProperty "local roots are served first"
                     prop_egress_local_roots_first
      , testProperty "the standings swept are of the node's connections"
                     prop_egress_standings
      , testProperty "the standings swept are of the node's connections, initiator-only nodes among them"
                     prop_egress_standings_initiator_only
      ]
    , testGroup "local root diffusion mode"
        [ testProperty "InitiatorOnly"
          (unit_local_root_diffusion_mode InitiatorOnlyDiffusionMode)
        , testProperty "InitiatorAndResponder"
          (unit_local_root_diffusion_mode InitiatorAndResponderDiffusionMode)
        ]
    , testGroup "Peer Sharing"
      [ testProperty "share a peer"
                     unit_peer_sharing
      , testProperty "don't peershare the unwilling"
                      prop_no_peershare_unwilling_iosim
      ]
    , testGroup "Tx Submission"
      [ ChainedTxs.tests
      , testProperty "score impairment input valid generator"
                     prop_ScoreImpairmentInput_validGen
      , testProperty "score impairment input valid shrinks"
                     prop_ScoreImpairmentInput_shrinkValid
      , testProperty "no protocol errors"
                     prop_no_txSubmission_error_iosim
      , testProperty "all transactions"
                     prop_txSubmission_allTransactions
      , testProperty "inflight coverage"
                     prop_check_inflight_ratio
      , testProperty "tx chain integrity"
                     prop_txSubmission_chainIntegrity_iosim
      , testProperty "score impairment"
                     prop_txSubmission_score_impairment
      ]
    , testGroup "Churn"
      [ testProperty "no timeouts" prop_churn_notimeouts_iosim
      , testProperty "steps" prop_churn_steps_iosim
      , testProperty "targets bounds on Cardano"
                     prop_churn_targets_bounds_cardano_iosim
      , testProperty "targets bounds on Ouroboros"
                     prop_churn_targets_bounds_ouroboros_iosim
      ]
    , testGroup "coverage"
      [ testProperty "server trace coverage"
                     prop_server_trace_coverage
      , testProperty "peer selection actions trace coverage"
                     prop_peer_selection_action_trace_coverage
      , testProperty "peer selection trace coverage"
                     prop_peer_selection_trace_coverage
      , testProperty "connection manager trace coverage"
                     unit_connection_manager_trace_coverage
      , testProperty "connection manager transitions coverage"
                     unit_connection_manager_transitions_coverage
      , testProperty "inbound governor trace coverage"
                     prop_inbound_governor_trace_coverage
      , testProperty "inbound governor transitions coverage"
                     prop_inbound_governor_transitions_coverage
      , testProperty "fetch client state trace coverage"
                     prop_fetch_client_state_trace_coverage
      ]
    , testGroup "hot diffusion script"
      [ testProperty "target active public"
                     prop_hot_diffusion_target_active_public
      , testProperty "target active local"
                     prop_hot_diffusion_target_active_local
      , testProperty "target active root"
                     prop_hot_diffusion_target_active_root
      ]
    ]
  ]

--
-- Test execution utils & constants
--

-- | 125_000s events
long_trace :: Int
long_trace = 125_000

-- | 250_000 events
very_long_trace :: Int
very_long_trace = 2 * long_trace

-- | 10_000s events
short_trace :: Int
short_trace = 10_000


traceFromList :: [a] -> Trace (SimResult ()) a
traceFromList = Trace.fromList (MainReturn  (Time 0) (Labelled (ThreadId []) (Just "main")) () [])


testWithIOSim :: (SimTrace DiffSimResult -> Int -> Property)
              -- ^ property to verify
              -> Int
              -- ^ number of trace events to analyse
              -> AbsBearerInfo
              -- ^ bearer configuration
              -> DiffusionScript
              -- ^ sim-net configuration
              -> Property
testWithIOSim = testWithIOSim' diffusionSimulation

testWithIOSim' :: forall a.
                  (forall s. BearerInfo -> DiffusionScript -> IOSim s a)
               -- ^ diffusion simulation
               -> (SimTrace a -> Int -> Property)
               -- ^ property to verify
               -> Int
               -- ^ number of trace events to analyse
               -> AbsBearerInfo
               -- ^ bearer configuration
               -> DiffusionScript
               -- ^ sim-net configuration
               -> Property
testWithIOSim' simulation prop traceNumber bi ds =
  let sim :: forall s . IOSim s a
      sim = simulation (toBearerInfo bi)
                                ds
      trace = runSimTrace sim
   in labelDiffusionScript ds $
      -- we don't capture the time in the say trace, we add it here
      counterexample (intercalate "\n" $ map (\(Time t, ev) -> show t <> " " <> ev) $
        selectTraceEventsSayWithTime' $ Trace.take traceNumber trace) $
      -- counterexample (Trace.ppTrace (const "") (ppSimEvent 0 0 0) $ Trace.take traceNumber trace) $
      prop trace traceNumber


testWithIOSimPOR :: (forall r. Show r => SimTrace r -> Int -> Property)
                 -- ^ property to verify
                 -> Int
                 -- ^ number of trace events to analyse
                 -> AbsBearerInfo
                 -- ^ bearer configuration
                 -> DiffusionScript
                 -- ^ sim-net configuration
                 -> Property
testWithIOSimPOR = testWithIOSimPOR' diffusionSimulation

testWithIOSimPOR' :: (forall s. BearerInfo -> DiffusionScript -> IOSim s DiffSimResult)
                  -- ^ diffusion simulation
                  -> (forall r. Show r => SimTrace r -> Int -> Property)
                  -- ^ property to verify
                  -> Int
                  -- ^ number of trace events to analyse
                  -> AbsBearerInfo
                  -- ^ bearer configuration
                  -> DiffusionScript
                  -- ^ sim-net configuration
                  -> Property
testWithIOSimPOR' simulation prop traceNumber bi ds =
  let sim :: forall s. IOSim s DiffSimResult
      sim = do
        exploreRaces
        simulation (toBearerInfo bi) ds
   in labelDiffusionScript ds
    $ exploreSimTrace id sim $ \_ trace ->
        -- we don't capture the time in the say trace, we add it here
        counterexample (intercalate "\n" $ map (\(Time t, ev) -> show t <> " " <> ev) $
          selectTraceEventsSayWithTime' $ Trace.take traceNumber trace) $
        -- counterexample (Trace.ppTrace show (ppSimEvent 0 0 0) $ Trace.take traceNumber trace) $
        prop trace traceNumber


--
-- Properties
--


-- | This test checks a IOSimPOR false positive bug with the connection
-- manager state transition traces no longer happens.
--
unit_cm_valid_transitions :: Property
unit_cm_valid_transitions =
  let bi = AbsBearerInfo
            { abiConnectionDelay         = SmallDelay
            , abiInboundAttenuation      = NoAttenuation FastSpeed
            , abiOutboundAttenuation     = NoAttenuation FastSpeed
            , abiInboundWriteFailure     = Nothing
            , abiOutboundWriteFailure    = Just 0
            , abiAcceptFailure           = Nothing
            , abiSDUSize                 = LargeSDU
            }
      config = defaultTxSubmissionConfigV2
      policy = unsafeMkTxDecisionPolicy config
      ds = DiffusionScript
            (SimArgs 1 10 policy maxBound Nothing)
            (Script ((Map.empty, ShortDelay) :| [(Map.empty, LongDelay)]))
            [ ( NodeArgs
                  (-2)
                  InitiatorAndResponderDiffusionMode
                  (Map.fromList [(RelayAccessAddress "0:71:0:1:0:1:0:1" 65_534,
                                  DoAdvertisePeer)])
                  GenesisMode
                  (Script (DontUseBootstrapPeers :| []))
                  (TestAddress (IPAddr (read "0:79::1:0:0") 3))
                  PeerSharingDisabled
                  [ (HotValency {getHotValency = 1},
                     WarmValency {getWarmValency = 1},
                     Map.fromList [(RelayAccessAddress "0:71:0:1:0:1:0:1" 65_534,
                                    LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsTrustable)])
                   ]
                  (Script (LedgerPools [] :| []))
                  (PeerSelectionTargets
                        { targetNumberOfRootPeers                 = 4
                        , targetNumberOfKnownPeers                = 4
                        , targetNumberOfEstablishedPeers          = 3
                        , targetNumberOfActivePeers               = 2
                        , targetNumberOfKnownBigLedgerPeers       = 4
                        , targetNumberOfEstablishedBigLedgerPeers = 1
                        , targetNumberOfActiveBigLedgerPeers      = 1
                        }
                  , PeerSelectionTargets
                        { targetNumberOfRootPeers                 = 0
                        , targetNumberOfKnownPeers                = 4
                        , targetNumberOfEstablishedPeers          = 0
                        , targetNumberOfActivePeers               = 0
                        , targetNumberOfKnownBigLedgerPeers       = 4
                        , targetNumberOfEstablishedBigLedgerPeers = 4
                        , targetNumberOfActiveBigLedgerPeers      = 3
                        }
                  )
                  (Script (DNSTimeout {getDNSTimeout = 0.325} :| []))
                  (Script (DNSLookupDelay {getDNSLookupDelay = 0.1} :|
                    [DNSLookupDelay {getDNSLookupDelay = 0.072}]))
                  Nothing
                  False
                  (Script (PraosFetchMode FetchModeBulkSync :| [PraosFetchMode FetchModeBulkSync]))
                  []
                  noImpairment
                  config
                  , [JoinNetwork 0.5]
                )
              , ( NodeArgs
                  0
                  InitiatorAndResponderDiffusionMode
                  Map.empty
                  GenesisMode
                  (Script (DontUseBootstrapPeers :| []))
                  (TestAddress (IPAddr (read "0:71:0:1:0:1:0:1") 65_534))
                  PeerSharingEnabled
                  [ (HotValency {getHotValency = 1},
                     WarmValency {getWarmValency = 1},
                     Map.fromList [(RelayAccessAddress "0:79::1:0:0" 3,
                                    LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsTrustable)])
                   ]
                  (Script (LedgerPools [] :| []))
                  ( PeerSelectionTargets
                        { targetNumberOfRootPeers                 = 1
                        , targetNumberOfKnownPeers                = 1
                        , targetNumberOfEstablishedPeers          = 1
                        , targetNumberOfActivePeers               = 1
                        , targetNumberOfKnownBigLedgerPeers       = 4
                        , targetNumberOfEstablishedBigLedgerPeers = 3
                        , targetNumberOfActiveBigLedgerPeers      = 3
                        }
                  , PeerSelectionTargets
                        { targetNumberOfRootPeers                 = 0
                        , targetNumberOfKnownPeers                = 1
                        , targetNumberOfEstablishedPeers          = 1
                        , targetNumberOfActivePeers               = 1
                        , targetNumberOfKnownBigLedgerPeers       = 4
                        , targetNumberOfEstablishedBigLedgerPeers = 2
                        , targetNumberOfActiveBigLedgerPeers      = 2
                        }
                  )
                  (Script (DNSTimeout {getDNSTimeout = 0.18} :| []))
                  (Script (DNSLookupDelay {getDNSLookupDelay = 0.125} :| []))
                  (Just (BlockNo 2))
                  False
                  (Script (PraosFetchMode FetchModeDeadline :| []))
                  []
                  noImpairment
                  config
                  , [JoinNetwork 1.484_848_484_848]
                )
            ]
      s = ControlAwait
            [ ScheduleMod
                (RacyThreadId [3,1,3,1,2,3,2,1], 7)
                ControlDefault
                [ (RacyThreadId [3,1,3,1,2,3,2], 32)
                , (RacyThreadId [3,1,3,1,2,3,2], 33)
                , (RacyThreadId [2,1,3,1,4], 8)
                , (RacyThreadId [2,1,3,1,4], 9)
                , (RacyThreadId [2,1,3,1,4], 10)
                , (RacyThreadId [2,1,3,1,4], 11)
                , (RacyThreadId [2,1,3,1,4], 12)
                , (RacyThreadId [2,1,3,1,4,1], 0)
                , (RacyThreadId [2,1,3,1,4,1], 1)
                , (RacyThreadId [2,1,3,1,4,1], 2)
                , (RacyThreadId [2,1,3,1,4,1], 3)
                , (RacyThreadId [2,1,3,1,4,1], 4)
                , (RacyThreadId [2,1,3,1,4,1], 5)
                , (RacyThreadId [2,1,3,1,4,1], 6)
                , (RacyThreadId [2,1,3,1,4,1], 7)
                , (RacyThreadId [2,1,3,1,4,1], 8)
                , (RacyThreadId [2,1,3,1,4,1,1], 0)
                , (RacyThreadId [2,1,3,1,4,1,1], 1)
                , (RacyThreadId [2,1,3,1,4,1,1], 2)
                , (RacyThreadId [2,1,3,1,4,1,1], 3)
                , (RacyThreadId [2,1,3,1,4,1], 9)
                , (RacyThreadId [2,1,3,1,4,1], 10)
                , (RacyThreadId [2,1,3,1,4,1], 11)
                , (RacyThreadId [2,1,3,1,4,1], 12)
                , (RacyThreadId [2,1,3,1,4,1], 13)
                , (RacyThreadId [2,1,3,1,4,1], 14)
                , (RacyThreadId [2,1,3,1,4,1], 15)
                , (RacyThreadId [2,1,3,1,4], 13)
                , (RacyThreadId [2,1,3,1,4], 14)
                , (RacyThreadId [2,1,3,1,4], 15)
                , (RacyThreadId [2,1,3,1,4], 16)
                , (RacyThreadId [3,1,3,1,2,3,2], 34)
                ]
            ]
      sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo bi) ds

  in exploreSimTrace (\a -> a { explorationReplay = Just s }) sim $ \_ ioSimTrace ->
       prop_diffusion_cm_valid_transition_order' ioSimTrace short_trace

-- | As a basic property we run the governor to explore its state space a bit
-- and check it does not throw any exceptions (assertions such as invariant
-- violations).
--
-- We do /not/ assume freedom from livelock for this property, so we run the
-- governor for a maximum number of trace events rather than for a fixed
-- simulated time.
--
prop_diffusion_nofail :: forall r.
                         SimTrace r
                      -> Int
                      -> Property
prop_diffusion_nofail ioSimTrace traceNumber =
  let trace = Trace.toList
            . fmap (\(WithTime t (WithName _ b)) -> (t, b))
            . withTimeNameTraceEvents
                   @DiffusionTestTrace
                   @NtNAddr
            . Trace.take traceNumber
            $ ioSimTrace

   -- run in `IO` so we can catch the pure 'AssertionFailed' exception
   in ioProperty $ do
     r <-
       evaluate ( List.foldl' (flip seq) True
              $ [ assertPeerSelectionState Cardano.ExtraPeers.toSet Cardano.ExtraPeers.invariant st ()
                | (_, DiffusionDebugPeerSelectionTrace (TraceGovernorState _ _ st)) <- trace ]
              )
       `catch` \(AssertionFailed _) -> return False
     if r
     then return $ property True
     else do
       putStrLn $ List.intercalate "\n" $ map show trace
       -- the ioSimTrace is infinite, but it will terminate with `AssertionFailed`
       error "impossible!"

prop_diffusion_nofail_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_nofail_iosimpor
  = testWithIOSimPOR prop_diffusion_nofail short_trace

prop_diffusion_nofail_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_nofail_iosim
  = testWithIOSim prop_diffusion_nofail long_trace

-- | How often the simulated nodes trace their mux counters: zero, so they
-- keep none, an eighth of the time, half a second, under the loop's floor of
-- one, an eighth, the default interval a quarter, otherwise a whole number of
-- seconds up to thirty. A positive interval shrinks towards the default, on
-- its own side of it and by its distance from it, so a failure that does
-- not depend on the interval shows the default; zero does not shrink.
newtype MuxCountersInterval = MuxCountersInterval DiffTime
  deriving Show

instance Arbitrary MuxCountersInterval where
  arbitrary = MuxCountersInterval <$> frequency
    [ (1, pure 0)
    , (1, pure 0.5)
    , (2, pure Mux.countersInterval)
    , (4, fromIntegral <$> choose (1, 30 :: Int))
    ]
  shrink (MuxCountersInterval 0)        = []
  shrink (MuxCountersInterval interval) =
    [ MuxCountersInterval interval'
    | let offset = truncate (interval - Mux.countersInterval) :: Int
    , distance <- shrink (abs offset)
    , let interval' = Mux.countersInterval + fromIntegral (signum offset * distance)
    , interval' >= 1
    ]

-- | One run of a node: from joining the network to being killed, erroring or
-- terminating, or to the end of the trace, with what the run traced.
data Run = Run {
    runStart      :: Time,
    runEnd        :: Time,
    runSnapshots  :: [(Time, Mux.Counts)],
    -- ^ the node-to-node counters, as traced
    runLocal      :: [Time],
    -- ^ node-to-client snapshots, of which none is expected
    runInitiators :: [(Time, ConnectionId NtNAddr)],
    -- ^ chain-sync initiators started, by connection
    runResponders :: [Time],
    -- ^ chain-sync responders started on demand
    runEnds       :: [(Time, ConnectionId NtNAddr)]
    -- ^ a mux stopping or dead, or its chain-sync initiator ending, by
    -- connection
  }

-- | The mux counters diffusion traces for every node, from the node-to-node
-- set the simulated node keeps, over each of the node's runs, from joining
-- the network to being killed or to the end of the trace:
--
-- * a snapshot every interval given, a second at least, the first at least
--   an interval after the join, as the loop starts with its delay once
--   diffusion is up, and under two, each next one exactly an interval later,
--   and none missing before the run ends; or, the interval zero, none at
--   all, the node keeping no counters;
--
-- * counts that never go down from one snapshot to the next, as muxes end
--   and their counts retire;
--
-- * no protocol error or overrun anywhere, every node speaking the same
--   protocols;
--
-- * a chain-sync initiator started sends its first message at once, so the
--   next snapshot shows chain-sync bytes sent unless the mux or the
--   initiator ended first;
--
-- * a chain-sync responder is started on demand by an SDU counted as it was
--   queued, so the next snapshot shows chain-sync bytes read.
--
-- The node has no node-to-client set, so none is ever traced.
prop_diffusion_mux_counters :: forall r. MuxCountersInterval -> SimTrace r -> Int -> Property
prop_diffusion_mux_counters (MuxCountersInterval interval) ioSimTrace traceNumber =
    tabulate "mux counters interval" [intervalLabel] $
    tabulate "snapshots in a run"
             [ showBucket 5 (length (runSnapshots nodeRun)) | nodeRun <- allRuns ] $
    classify (any ((> 1) . length . runSnapshots) allRuns) "a run with two or more snapshots" $
    classify (any ((< traceEnd) . runEnd) allRuns)         "a run ended before the trace" $
    classify (any (not . null . initiatorsJudged) allRuns) "a chain-sync initiator start judged" $
    classify (any (not . null . respondersJudged) allRuns) "a chain-sync responder start judged" $
    conjoin [ counterexample (show name) (runProperty nodeRun)
            | (name, nodeRun) <- namedRuns
            ]
  where
    -- The interval, for the table.
    intervalLabel :: String
    intervalLabel
      | interval == 0                    = "none"
      | interval < 1                     = "under a second"
      | interval == Mux.countersInterval = "the default"
      | otherwise                        = show interval

    -- The interval the loop keeps: a second at least.
    effective :: DiffTime
    effective = max 1 interval

    trace :: Trace (Maybe (SimResult r)) (WithName NtNAddr (WithTime DiffusionTestTrace))
    trace = fmap swapTimeWithName
          . withTimeNameTraceEvents @DiffusionTestTrace @NtNAddr
          . Trace.take traceNumber
          $ ioSimTrace

    events :: [WithName NtNAddr (WithTime DiffusionTestTrace)]
    events = Trace.toList trace

    -- The last instant the trace covers; a snapshot due then may be cut. The
    -- latest time, not the last event's: a churn-mode event carries no time
    -- of its own and is stamped -1.
    traceEnd :: Time
    traceEnd = maximum (Time 0 : [ t | WithName _ (WithTime t _) <- events ])

    -- Each node's events, in their order.
    perNode :: [(NtNAddr, [(Time, DiffusionTestTrace)])]
    perNode = [ (name, [ (t, ev) | WithName _ (WithTime t ev) <- evs ])
              | evs@(WithName name _ : _) <- Trace.toList (splitWithNameTrace trace)
              ]

    namedRuns :: [(NtNAddr, Run)]
    namedRuns = [ (name, nodeRun)
                | (name, evs) <- perNode
                , nodeRun <- runs evs
                ]

    allRuns :: [Run]
    allRuns = map snd namedRuns

    runs :: [(Time, DiffusionTestTrace)] -> [Run]
    runs evs = case dropWhile (not . joining . snd) evs of
      []             -> []
      (t0, _) : rest ->
        let (inRun, later) = break (ending . snd) rest

            t1 :: Time
            t1 = case later of
                   (t, _) : _ -> t
                   []         -> traceEnd

            countersEvents :: [(Time, Mux.CountersTrace)]
            countersEvents = [ (t, c) | (t, DiffusionMuxCountersTrace c) <- inRun ]

            muxEvents :: [(Time, ConnectionId NtNAddr, Mux.Trace)]
            muxEvents = [ (t, connId, ev)
                        | (t, DiffusionMuxTrace (Mux.WithBearer connId ev)) <- inRun
                        ]
        in Run { runStart      = t0,
                 runEnd        = t1,
                 runSnapshots  = [ (t, c) | (t, Mux.TraceRemoteCounters c) <- countersEvents ],
                 runLocal      = [ t | (t, Mux.TraceLocalCounters _) <- countersEvents ],
                 runInitiators = [ (t, connId)
                                 | (t, connId, Mux.TraceStartEagerly num InitiatorDir) <- muxEvents
                                 , num == chainSyncMiniProtocolNum
                                 ],
                 runResponders = [ t
                                 | (t, _, Mux.TraceStartedOnDemand num ResponderDir) <- muxEvents
                                 , num == chainSyncMiniProtocolNum
                                 ],
                 runEnds       = [ (t, connId)
                                 | (t, connId, ev) <- muxEvents
                                 , ended ev
                                 ]
               }
           : runs later
      where
        joining, ending :: DiffusionTestTrace -> Bool
        joining (DiffusionSimulationTrace TrJoiningNetwork {}) = True
        joining _                                              = False
        ending (DiffusionSimulationTrace TrKillingNode) = True
        ending (DiffusionSimulationTrace TrErrored {})  = True
        ending (DiffusionSimulationTrace TrTerminated)  = True
        ending _                                        = False

        -- The mux stopping or dead, or its chain-sync initiator ending.
        ended :: Mux.Trace -> Bool
        ended Mux.TraceStopping                           = True
        ended Mux.TraceStopped                            = True
        ended (Mux.TraceState Mux.Dead)                   = True
        ended (Mux.TraceCleanExit num InitiatorDir)       = num == chainSyncMiniProtocolNum
        ended (Mux.TraceExceptionExit num InitiatorDir _) = num == chainSyncMiniProtocolNum
        ended (Mux.TraceTerminating num InitiatorDir)     = num == chainSyncMiniProtocolNum
        ended _                                           = False

    runProperty :: Run -> Property
    runProperty nodeRun@Run { runStart = t0, runEnd = t1, runSnapshots = snapshots,
                              runLocal, runInitiators, runResponders } =
      counterexample ("run from " ++ show t0 ++ " to " ++ show t1) $ conjoin
        [ counterexample "the run ends before it starts" (t1 >= t0)
        , counterexample ("snapshots at " ++ show (map fst snapshots)) $
            if interval == 0
               then null snapshots
               else case map fst snapshots of
                 []     -> t1 `diffTime` t0 < 2 * effective
                 s : ss ->    s `diffTime` t0 >= effective
                           && s `diffTime` t0 < 2 * effective
                           && and (zipWith (\a b -> b `diffTime` a == effective) (s : ss) ss)
                           && t1 `diffTime` last (s : ss) <= effective
        , counterexample ("a count went down: " ++ show snapshots) $
            and (zipWith nonDecreasing (map snd snapshots) (drop 1 (map snd snapshots)))
        , counterexample ("a protocol error or an overrun: " ++ show snapshots) $
            and [ Mux.mfProtocolErrors f == 0 && Mux.mfOverruns f == 0
                | (_, Mux.Counts { Mux.mcFailures = f }) <- snapshots
                ]
        , counterexample ("the node-to-client set traced at " ++ show runLocal) $
            null runLocal
        , counterexample ("a chain-sync initiator started at " ++ show runInitiators
                            ++ " sent nothing by the next snapshot: " ++ show snapshots) $
            and [ sentOn initiator later > sentOn initiator earlier
                | (earlier, later) <- initiatorsJudged nodeRun
                ]
        , counterexample ("a chain-sync responder started at " ++ show runResponders
                            ++ " read nothing by the next snapshot: " ++ show snapshots) $
            and [ receivedOn responder later > receivedOn responder earlier
                | (earlier, later) <- respondersJudged nodeRun
                ]
        ]

    -- Every count of the later snapshot at least the earlier one's; keys are
    -- only ever added.
    nonDecreasing :: Mux.Counts -> Mux.Counts -> Bool
    nonDecreasing a b =
         failuresNonDecreasing (Mux.mcFailures a) (Mux.mcFailures b)
      && Map.isSubmapOfBy (<=) (Mux.mcSent a) (Mux.mcSent b)
      && Map.isSubmapOfBy (<=) (Mux.mcReceived a) (Mux.mcReceived b)

    failuresNonDecreasing :: Mux.Failures -> Mux.Failures -> Bool
    failuresNonDecreasing a b =
         and (zipWith (<=) (bearerCounts a) (bearerCounts b))
      && Map.isSubmapOfBy (<=) (Mux.mfMiniProtocols a) (Mux.mfMiniProtocols b)

    -- The bearer sides' counts, matched by position so a kind added to
    -- 'Mux.Failures' fails to compile here rather than go unchecked.
    bearerCounts :: Mux.Failures -> [Word64]
    bearerCounts (Mux.Failures writeTimeouts gateTimeouts writeErrors readTimeouts overruns
                               protocolErrors readErrors peerClosed otherErrors _miniProtocols) =
      [ writeTimeouts, gateTimeouts, writeErrors, readTimeouts, overruns, protocolErrors
      , readErrors, peerClosed, otherErrors ]

    -- The snapshots on either side of each chain-sync initiator start whose
    -- mux and initiator both outlived the later one: the last before the
    -- start, or nothing counted, and the first after it.
    initiatorsJudged :: Run -> [(Mux.Counts, Mux.Counts)]
    initiatorsJudged Run { runSnapshots, runInitiators, runEnds } =
      [ (earlier, later)
      | (ts, connId) <- runInitiators
      , Just (earlier, (tl, later)) <- [around runSnapshots ts]
      , null [ ()
             | (te, c) <- runEnds
             , c == connId
             , te >= ts
             , te <= tl
             ]
      ]

    -- The same on either side of each chain-sync responder start.
    respondersJudged :: Run -> [(Mux.Counts, Mux.Counts)]
    respondersJudged Run { runSnapshots, runResponders } =
      [ (earlier, later)
      | ts <- runResponders
      , Just (earlier, (_, later)) <- [around runSnapshots ts]
      ]

    -- The counts on either side of an instant: the last snapshot before it,
    -- or nothing counted, and the first after it with its time, if there is
    -- one.
    around :: [(Time, Mux.Counts)] -> Time -> Maybe (Mux.Counts, (Time, Mux.Counts))
    around snapshots t = case [ s | s@(t', _) <- snapshots, t' > t ] of
      []        -> Nothing
      later : _ -> Just (earlier, later)
      where
        earlier :: Mux.Counts
        earlier = case reverse [ c | (t', c) <- snapshots, t' < t ] of
          e : _ -> e
          []    -> Mux.noCounts

    initiator, responder :: (Mux.MiniProtocolNum, MiniProtocolDir)
    initiator = (chainSyncMiniProtocolNum, InitiatorDir)
    responder = (chainSyncMiniProtocolNum, ResponderDir)

    sentOn, receivedOn :: (Mux.MiniProtocolNum, MiniProtocolDir) -> Mux.Counts -> Word64
    sentOn k     = Map.findWithDefault 0 k . Mux.mcSent
    receivedOn k = Map.findWithDefault 0 k . Mux.mcReceived

prop_diffusion_mux_counters_iosimpor
  :: MuxCountersInterval -> AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_mux_counters_iosimpor interval@(MuxCountersInterval seconds)
  = testWithIOSimPOR' (diffusionSimulationWithCounters seconds)
                      (prop_diffusion_mux_counters interval) short_trace

prop_diffusion_mux_counters_iosim
  :: MuxCountersInterval -> AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_mux_counters_iosim interval@(MuxCountersInterval seconds)
  = testWithIOSim' (diffusionSimulationWithCounters seconds)
                   (prop_diffusion_mux_counters interval) long_trace

-- | This test coverage of 'CM.Trace' constructors.
--
-- TODO: to turn this test into a property test requires to generate
-- `DiffusionScript` which have at least two nodes that connect to each other.
--
unit_connection_manager_trace_coverage :: Property
unit_connection_manager_trace_coverage =
  BaseQC.withNumTests 1 $
  let sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo absNoAttenuation)
                                script

      events :: [CM.Trace
                  NtNAddr
                  (ConnectionHandlerTrace NtNVersion NtNVersionData)]
      events = mapMaybe (\case DiffusionConnectionManagerTrace st -> Just st
                               _                                  -> Nothing
                        )
             . Trace.toList
             . fmap (\(WithTime _ (WithName _ b)) -> b)
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

      eventsSeenNames = map connectionManagerTraceMap events

   in tabulate "connection manager trace" eventsSeenNames
    $ label (showBucket 250 $ length events)
        (case events of [] | not . all (List.null . snd) $ nodes
                           -> False
                        _  -> True)
  where
    addr, addr' :: NtNAddr
    addr  = TestAddress (IPAddr (read "127.0.0.2") 1_000)
    addr' = TestAddress (IPAddr (read "127.0.0.1") 1_000)
    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config

    script@(DiffusionScript _ _ nodes) =
      DiffusionScript
        (SimArgs 1 20 policy maxBound Nothing)
        (singletonTimedScript Map.empty)
        [ -- a relay node
          (NodeArgs {
             naSeed = 0,
             naDiffusionMode = InitiatorAndResponderDiffusionMode,
             naPublicRoots = Map.empty,
             naConsensusMode = PraosMode,
             naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
             naAddr = addr',
             naPeerSharing = PeerSharingDisabled,
             naLocalRootPeers = [],
             naLedgerPeers = Script (LedgerPools [] :| []),
             naPeerTargets = (PeerSelectionTargets
               { targetNumberOfRootPeers = 1,
                 targetNumberOfKnownPeers = 1,
                 targetNumberOfEstablishedPeers = 0,
                 targetNumberOfActivePeers = 0,

                 targetNumberOfKnownBigLedgerPeers = 0,
                 targetNumberOfEstablishedBigLedgerPeers = 0,
                 targetNumberOfActiveBigLedgerPeers = 0
               }, nullPeerSelectionTargets),
             naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 1} :| []),
             naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0.1} :| []),
             naChainSyncExitOnBlockNo = Nothing,
             naChainSyncEarlyExit = False,
             naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
             naTxs = [],
             naTxImpairment = noImpairment,
             naTxSubmissionConfig = config

           }
          , [JoinNetwork 0]
          )
        , -- a relay, which has the BP as a local root
          (NodeArgs {
             naSeed = 0,
             naDiffusionMode = InitiatorAndResponderDiffusionMode,
             naPublicRoots = Map.empty,
             naConsensusMode = PraosMode,
             naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
             naAddr = addr,
             naPeerSharing = PeerSharingDisabled,
             naLocalRootPeers =
               [ (1,1,Map.fromList [ (RelayAccessAddress (read "127.0.0.1") 1000,
                                      LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                   ])
               ],
             naLedgerPeers = Script (LedgerPools [] :| []),
             naPeerTargets = (PeerSelectionTargets
               { targetNumberOfRootPeers = 6,
                 targetNumberOfKnownPeers = 7,
                 targetNumberOfEstablishedPeers = 7,
                 targetNumberOfActivePeers = 6,

                 targetNumberOfKnownBigLedgerPeers = 0,
                 targetNumberOfEstablishedBigLedgerPeers = 0,
                 targetNumberOfActiveBigLedgerPeers = 0
               }, nullPeerSelectionTargets),
             naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 1} :| []),
             naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0.1} :| []),
             naChainSyncExitOnBlockNo = Nothing,
             naChainSyncEarlyExit = False,
             naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
             naTxs = [],
             naTxImpairment = noImpairment,
             naTxSubmissionConfig = config
           }
          , [JoinNetwork 0]
          )
        ]

-- | This tests coverage of ConnectionManager transitions.
--
-- TODO: to turn this test into a property test requires to generate
-- `DiffusionScript` which have at least two nodes that connect to each other.
--
unit_connection_manager_transitions_coverage :: Property
unit_connection_manager_transitions_coverage =
  BaseQC.withNumTests 1 $
  let sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo absNoAttenuation)
                                script
      trace = runSimTrace sim

      -- events from `traceTVar` installed in `newMutableConnState`
      events :: [AbstractTransitionTrace CM.ConnStateId]
      events = fmap (\((WithName _ b)) -> b)
             . selectTraceEventsDynamic' @_ @(CM.ConnectionTransitionTrace NtNAddr)
             . Trace.take long_trace
             $ trace

      -- events from the transition tracer
      events' :: [AbstractTransitionTrace CM.ConnStateId]
      events' = Trace.toList
              . selectDiffusionConnectionManagerTransitionEvents
              . fmap (wnEvent . wtEvent)
              . withTimeNameTraceEvents
                 @DiffusionTestTrace
                 @NtNAddr
              . first (const ())
              . Trace.take long_trace
              $ trace

      transitionsSeenNames = map (snd . validTransitionMap . ttTransition)
                                 events

   in tabulate "connection manager transitions" transitionsSeenNames
    $ counterexample "traceTVar"
      (label ("traceTVar transitions: " ++ showBucket 250 (length events))
        (case events of [] | not . all (List.null . snd) $ nodes
                           -> False
                        _  -> True))
      .&&.
      counterexample "trace"
      (label ("tracer transitions: " ++ showBucket 250 (length events'))
        (case events' of [] | not . all (List.null . snd) $ nodes
                            -> False
                         _  -> True))

  where
    addr, addr' :: NtNAddr
    addr  = TestAddress (IPAddr (read "127.0.0.2") 1000)
    addr' = TestAddress (IPAddr (read "127.0.0.1") 1000)
    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config

    script@(DiffusionScript _ _ nodes) =
      DiffusionScript
        (SimArgs 1 20 policy maxBound Nothing)
        (singletonTimedScript Map.empty)
        [ -- a relay node
          (NodeArgs {
             naSeed = 0,
             naDiffusionMode = InitiatorAndResponderDiffusionMode,
             naPublicRoots = Map.empty,
             naConsensusMode = PraosMode,
             naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
             naAddr = addr',
             naPeerSharing = PeerSharingDisabled,
             naLocalRootPeers = [],
             naLedgerPeers = Script (LedgerPools [] :| []),
             naPeerTargets = (PeerSelectionTargets
               { targetNumberOfRootPeers = 1,
                 targetNumberOfKnownPeers = 1,
                 targetNumberOfEstablishedPeers = 0,
                 targetNumberOfActivePeers = 0,

                 targetNumberOfKnownBigLedgerPeers = 0,
                 targetNumberOfEstablishedBigLedgerPeers = 0,
                 targetNumberOfActiveBigLedgerPeers = 0
               }, nullPeerSelectionTargets),
             naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 1} :| []),
             naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0.1} :| []),
             naChainSyncExitOnBlockNo = Nothing,
             naChainSyncEarlyExit = False,
             naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
             naTxs = [],
             naTxImpairment = noImpairment,
             naTxSubmissionConfig = config
           }
          , [JoinNetwork 0]
          )
        , -- a relay, which has the BP as a local root
          (NodeArgs {
             naSeed = 0,
             naDiffusionMode = InitiatorAndResponderDiffusionMode,
             naPublicRoots = Map.empty,
             naConsensusMode = PraosMode,
             naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
             naAddr = addr,
             naPeerSharing = PeerSharingDisabled,
             naLocalRootPeers =
               [ (1,1,Map.fromList [ (RelayAccessAddress (read "127.0.0.1") 1000,
                                      LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                   ])
               ],
             naLedgerPeers = Script (LedgerPools [] :| []),
             naPeerTargets = (PeerSelectionTargets
               { targetNumberOfRootPeers = 6,
                 targetNumberOfKnownPeers = 7,
                 targetNumberOfEstablishedPeers = 7,
                 targetNumberOfActivePeers = 6,

                 targetNumberOfKnownBigLedgerPeers = 0,
                 targetNumberOfEstablishedBigLedgerPeers = 0,
                 targetNumberOfActiveBigLedgerPeers = 0
               }, nullPeerSelectionTargets),
             naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 1} :| []),
             naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0.1} :| []),
             naChainSyncExitOnBlockNo = Nothing,
             naChainSyncEarlyExit = False,
             naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
             naTxs = [],
             naTxImpairment = noImpairment,
             naTxSubmissionConfig = config
           }
          , [JoinNetwork 0]
          )
        ]


-- | This test coverage of InboundGovernorTrace constructors.
--
prop_inbound_governor_trace_coverage :: AbsBearerInfo
                                     -> DiffusionScript
                                     -> Property
prop_inbound_governor_trace_coverage defaultBearerInfo diffScript =

  let sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo defaultBearerInfo)
                                diffScript

      events :: [IG.Trace NtNAddr]
      events = mapMaybe (\case DiffusionInboundGovernorTrace st -> Just st
                               _                                -> Nothing
                        )
             . Trace.toList
             . fmap (\(WithTime _ (WithName _ b)) -> b)
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

      eventsSeenNames = map inboundGovernorTraceMap events

   -- TODO: Add checkCoverage here
   in tabulate "inbound governor trace" eventsSeenNames
      True

-- | This test check that we don't have any tx submission protocol error
--
prop_no_txSubmission_error :: forall r.
                              SimTrace r
                           -> Int
                           -> Property
prop_no_txSubmission_error ioSimTrace traceNumber =
  let events = Trace.toList
             . fmap (\(WithTime t (WithName _ b)) -> (t, b))
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take traceNumber
             $ ioSimTrace

   in counterexample (intercalate "\n" $ map show events)
    $ all (\case
             (_, DiffusionInboundGovernorTrace (IG.TrMuxErrored _ err)) ->
               case fromException err of
                 Just ProtocolErrorRequestBlocking          -> False
                 Just ProtocolErrorRequestedNothing         -> False
                 Just ProtocolErrorAckedTooManyTxids        -> False
                 Just ProtocolErrorRequestedTooManyTxids {} -> False
                 Just ProtocolErrorRequestNonBlocking       -> False
                 Just ProtocolErrorRequestedUnavailableTx   -> False
                 _                                          -> True
             _                                              -> True
          )
          events

prop_no_txSubmission_error_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_no_txSubmission_error_iosimpor
  = testWithIOSimPOR prop_no_txSubmission_error short_trace

prop_no_txSubmission_error_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_no_txSubmission_error_iosim
  = testWithIOSim prop_no_txSubmission_error long_trace


newtype WellSizedTx = WellSizedTx { getTx :: Tx TxId }
  deriving Show

fixupWellSizedTx :: Tx TxId -> Tx TxId
fixupWellSizedTx tx@Tx { getTxSize } = tx { getTxAdvSize = getTxSize }

instance Arbitrary WellSizedTx where
  arbitrary =  WellSizedTx
            .  fixupWellSizedTx
           <$> arbitrary
  shrink = map (WellSizedTx . fixupWellSizedTx)
         . shrink
         . getTx


-- | This test checks that even in a scenario where nodes keep disconnecting,
-- but eventually stay online. We manage to get all transactions.
--
-- We exclude txs which are not advertise the right size, since they disconnect
-- the nodes, and as a result not all tx-s might transfer.
--
-- With `TxOutboundV_2` the two nodes use different tx submission
-- configurations, e.g. different `maxNumUnacknowledgedTxIds` windows.  With
-- `TxOutboundV_1` they share one configuration (see
-- `ArbTxSubmissionConfigs`).
--
prop_txSubmission_allTransactions :: ArbTxDecisionPolicy
                                  -> ArbTxSubmissionConfigs
                                  -> NonEmptyList WellSizedTx
                                  -> NonEmptyList WellSizedTx
                                  -> Property
prop_txSubmission_allTransactions (ArbTxDecisionPolicy decisionPolicy)
                                  (ArbTxSubmissionConfigs outboundVersion
                                                          submissionConfigA
                                                          submissionConfigB)
                                  (NonEmpty txsA')
                                  (NonEmpty txsB') =
  let localRootConfig = LocalRootConfig
                          DoNotAdvertisePeer
                          InitiatorAndResponderDiffusionMode
                          Outbound
                          IsNotTrustable
      diffScript =
        DiffusionScript
          (SimArgs 1 10 decisionPolicy outboundVersion Nothing)
          (singletonTimedScript Map.empty)
          [(NodeArgs
              (-3)
              InitiatorAndResponderDiffusionMode
              Map.empty
              PraosMode
              (Script (DontUseBootstrapPeers :| []))
              (TestAddress (IPAddr (read "0.0.0.0") 0))
              PeerSharingDisabled
              [(2,2,Map.fromList [(RelayAccessAddress "0.0.0.1" 0, localRootConfig)])]
              (Script (LedgerPools [] :| []))
              (let targets =
                    PeerSelectionTargets {
                      targetNumberOfRootPeers = 1,
                      targetNumberOfKnownPeers = 1,
                      targetNumberOfEstablishedPeers = 1,
                      targetNumberOfActivePeers = 1,

                      targetNumberOfKnownBigLedgerPeers = 0,
                      targetNumberOfEstablishedBigLedgerPeers = 0,
                      targetNumberOfActiveBigLedgerPeers = 0
                    }
               in (targets, targets))
              (Script (DNSTimeout {getDNSTimeout = 10} :| []))
              (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
              Nothing
              False
              (Script (PraosFetchMode FetchModeDeadline :| []))
              uniqueTxsA
              noImpairment
              submissionConfigA
          , [JoinNetwork 0])
          , (NodeArgs
               (-1)
               InitiatorAndResponderDiffusionMode
               Map.empty
               PraosMode
               (Script (DontUseBootstrapPeers :| []))
               (TestAddress (IPAddr (read "0.0.0.1") 0))
               PeerSharingDisabled
               [(1,1,Map.fromList [(RelayAccessAddress "0.0.0.0" 0, localRootConfig)])]
               (Script (LedgerPools [] :| []))
               (let targets =
                      PeerSelectionTargets {
                        targetNumberOfRootPeers = 1,
                        targetNumberOfKnownPeers = 1,
                        targetNumberOfEstablishedPeers = 1,
                        targetNumberOfActivePeers = 1,

                        targetNumberOfKnownBigLedgerPeers = 0,
                        targetNumberOfEstablishedBigLedgerPeers = 0,
                        targetNumberOfActiveBigLedgerPeers = 0
                      }
                in (targets, targets)
               )
               (Script (DNSTimeout {getDNSTimeout = 10} :| [ ]))
               (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
               Nothing
               False
               (Script (PraosFetchMode FetchModeDeadline :| []))
               uniqueTxsB
               noImpairment
               submissionConfigB
         , [JoinNetwork 0])
         ]
   in checkAllTransactions (runSimTrace
                              (diffusionSimulation noAttenuation
                                                   diffScript)
                           )
                           500_000 -- ^ Running for 500k might not be enough.
  where
    txsA = getTx <$> txsA'
    txsB = getTx <$> txsB'


    -- We need to make sure the transactions are unique, this simplifies
    -- things.
    --
    -- TODO: the generator ought to give us unique `TxId`s.
    uniqueTxsA = zipWith (\t i -> t { getTxId = List.foldl' (+) 0 (map ord "0.0.0.0") + i })
                         txsA [0 :: TxId ..]
    uniqueTxsB = zipWith (\t i -> t { getTxId = List.foldl' (+) 0 (map ord "0.0.0.1") + i })
                         txsB [100 :: TxId ..]

    -- This checks the property that after running the simulation for a while
    -- both nodes manage to get all valid transactions.
    --
    checkAllTransactions :: forall r.
                            SimTrace r
                         -> Int
                         -> Property
    checkAllTransactions ioSimTrace traceNumber =
      let trace  = Trace.take traceNumber ioSimTrace

          events = fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
                 . withTimeNameTraceEvents
                    @DiffusionTestTrace
                    @NtNAddr
                 $ trace

          -- Build the accepted (sorted) txids map for each peer
          --
          sortedAcceptedTxidsMap :: Map NtNAddr [TxId]
          sortedAcceptedTxidsMap =
              foldr (\l r ->
                List.foldl' (\rr (WithName n (WithTime _ x)) ->
                  case x of
                    -- When we add txids to the mempool, we collect them
                    -- into the map
                    DiffusionTxSubmissionInbound _ (TraceTxInboundAddedToMempool txids _) ->
                      Map.alter (maybe (Just txids) (Just . sort . (txids ++))) n rr
                    -- if a node would be killed, we could download some txs
                    -- multiple times, but this is not possible in the schedule
                    _ -> rr) r l
              ) Map.empty
            . Trace.toList
            . splitWithNameTrace
            $ events

          -- Construct the list of valid (sorted) txs from peer A and peer B.
          -- This is essentially our goal lists
          --
          (validSortedTxidsA, validSortedTxidsB) =
            let f = sort
                  . map (\Tx {getTxId} -> getTxId)
                  . filter (\Tx {getTxSize, getTxAdvSize, getTxValid} -> getTxSize == getTxAdvSize
                                                                      && getTxValid)
             in bimap f f (uniqueTxsA, uniqueTxsB)

      in counterexample (intercalate "\n" $ map show $ Trace.toList events)
          -- counterexample (Trace.ppTrace show (ppSimEvent 0 0 0) trace)
        $ counterexample ("accepted txids map: " ++ show sortedAcceptedTxidsMap)
        $ counterexample ("A: unique txs: " ++ show uniqueTxsA)
        $ counterexample ("A: valid transactions that should be accepted: " ++ show validSortedTxidsA)
        $ counterexample ("B: unique txs: " ++ show uniqueTxsB)
        $ counterexample ("B: valid transactions that should be accepted: " ++ show validSortedTxidsB)
        $ label ("number of valid tx transferred: " ++ renderRanges 10 (getSum . foldMap (Sum . List.length) $ sortedAcceptedTxidsMap))
        $ label ("unacknowledged txids windows: "
                 ++ case compare (maxNumUnacknowledgedTxIds submissionConfigA)
                                 (maxNumUnacknowledgedTxIds submissionConfigB) of
                      LT -> "A < B"
                      EQ -> "A = B"
                      GT -> "A > B")

         -- Success criteria, after running for 500k events, we check the map
         -- for the two nodes involved in the simulation and verify that indeed
         -- each peer managed to learn about the other peer' transactions.
         --
        $ case Map.lookup (TestAddress (IPAddr (read "0.0.0.0") 0)) sortedAcceptedTxidsMap
               of
           Just acceptedTxidsA ->
             counterexample "0.0.0.0" $
                  acceptedTxidsA === validSortedTxidsB
           Nothing | [] <- validSortedTxidsB -> property True
                   | otherwise -> counterexample "Didn't found any entry in the map!" False
        .&&.
          case Map.lookup (TestAddress (IPAddr (read "0.0.0.1") 0)) sortedAcceptedTxidsMap
               of
           Just acceptedTxidsB ->
             counterexample "0.0.0.1" $
                  acceptedTxidsB === validSortedTxidsA
           Nothing | [] <- validSortedTxidsA -> property True
                   | otherwise -> counterexample "Didn't found any entry in the map!" False


-- | Three-node diffusion topology used by the Tx Chain Integrity
-- property: one node (0.0.0.0) downloading txs from two downstream
-- peers (0.0.0.1 and 0.0.0.2). The node has no outbound txs of its own;
-- each downstream peer advertises the tx list it was assigned by
-- 'ChainedPeerTxs'.
txChainIntegrityDiffScript :: ArbTxDecisionPolicy
                           -> ArbTxSubmissionConfig
                           -> ArbTxOutboundVersion
                           -> ChainedPeerTxs
                           -> DiffusionScript
txChainIntegrityDiffScript (ArbTxDecisionPolicy decisionPolicy)
                           (ArbTxSubmissionConfig submissionConfig)
                           (ArbTxOutboundVersion outboundVersion)
                           (ChainedPeerTxs chainedTxsB chainedTxsC) =
  let localRootConfig = LocalRootConfig
                          DoNotAdvertisePeer
                          InitiatorAndResponderDiffusionMode
                          Outbound
                          IsNotTrustable

      noPeerTargets = PeerSelectionTargets {
          targetNumberOfRootPeers                 = 0,
          targetNumberOfKnownPeers                = 0,
          targetNumberOfEstablishedPeers          = 0,
          targetNumberOfActivePeers               = 0,
          targetNumberOfKnownBigLedgerPeers       = 0,
          targetNumberOfEstablishedBigLedgerPeers = 0,
          targetNumberOfActiveBigLedgerPeers      = 0
        }

      upstreamTargets = PeerSelectionTargets {
          targetNumberOfRootPeers                 = 1,
          targetNumberOfKnownPeers                = 1,
          targetNumberOfEstablishedPeers          = 1,
          targetNumberOfActivePeers               = 1,
          targetNumberOfKnownBigLedgerPeers       = 0,
          targetNumberOfEstablishedBigLedgerPeers = 0,
          targetNumberOfActiveBigLedgerPeers      = 0
        }

  in DiffusionScript
       (SimArgs 1 10 decisionPolicy outboundVersion Nothing)
       (singletonTimedScript Map.empty)
       [ ( NodeArgs
             (-1)
             InitiatorAndResponderDiffusionMode
             Map.empty
             PraosMode
             (Script (DontUseBootstrapPeers :| []))
             (TestAddress (IPAddr (read "0.0.0.0") 0))
             PeerSharingDisabled
             []
             (Script (LedgerPools [] :| []))
             (noPeerTargets, noPeerTargets)
             (Script (DNSTimeout {getDNSTimeout = 10} :| []))
             (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
             Nothing
             False
             (Script (PraosFetchMode FetchModeDeadline :| []))
             []
             noImpairment
             submissionConfig
         , [JoinNetwork 0] )
       , ( NodeArgs
             (-2)
             InitiatorAndResponderDiffusionMode
             Map.empty
             PraosMode
             (Script (DontUseBootstrapPeers :| []))
             (TestAddress (IPAddr (read "0.0.0.1") 0))
             PeerSharingDisabled
             [(1, 1, Map.fromList
                 [(RelayAccessAddress "0.0.0.0" 0, localRootConfig)])]
             (Script (LedgerPools [] :| []))
             (upstreamTargets, upstreamTargets)
             (Script (DNSTimeout {getDNSTimeout = 10} :| []))
             (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
             Nothing
             False
             (Script (PraosFetchMode FetchModeDeadline :| []))
             chainedTxsB
             noImpairment
             submissionConfig
         , [JoinNetwork 0] )
       , ( NodeArgs
             (-3)
             InitiatorAndResponderDiffusionMode
             Map.empty
             PraosMode
             (Script (DontUseBootstrapPeers :| []))
             (TestAddress (IPAddr (read "0.0.0.2") 0))
             PeerSharingDisabled
             [(1, 1, Map.fromList
                 [(RelayAccessAddress "0.0.0.0" 0, localRootConfig)])]
             (Script (LedgerPools [] :| []))
             (upstreamTargets, upstreamTargets)
             (Script (DNSTimeout {getDNSTimeout = 10} :| []))
             (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
             Nothing
             False
             (Script (PraosFetchMode FetchModeDeadline :| []))
             chainedTxsC
             noImpairment
             submissionConfig
         , [JoinNetwork 0] )
       ]

-- | Txs guaranteed to reach the node's mempool: at least one downstream
-- peer carries the tx together with all of its ancestors, and every
-- member of that chain is valid. Txs whose chain isn't fully represented
-- on either downstream peer are legitimately unreachable and correctly
-- excluded from this lower bound. V2 may deliver additional txs when a
-- split chain is assembled across downstream peers via favourable
-- ordering, but those are not guaranteed.
txChainIntegrityExpected :: ChainedPeerTxs -> Set TxId
txChainIntegrityExpected (ChainedPeerTxs chainedTxsB chainedTxsC) =
  Set.union
    (perPeerDeliverable chainedTxsB)
    (perPeerDeliverable chainedTxsC)
  where
    perPeerDeliverable :: [Tx TxId] -> Set TxId
    perPeerDeliverable peerTxs =
      let txMap = Map.fromList [(getTxId t, t) | t <- peerTxs]
          complete tid = case Map.lookup tid txMap of
            Nothing -> False
            Just t  -> getTxValid t
                    && maybe True complete (getTxParent t) in
      Set.fromList [ getTxId t | t <- peerTxs, complete (getTxId t) ]

checkTxChainIntegrity :: forall r.
                         ChainedPeerTxs
                      -> Set TxId
                      -> SimTrace r
                      -> Int
                      -> Property
checkTxChainIntegrity (ChainedPeerTxs chainedTxsB chainedTxsC)
                      expectedAtReceiver
                      ioSimTrace
                      traceNumber =
  let trace = Trace.take traceNumber ioSimTrace

      events = fmap (\(WithTime t (WithName name b)) ->
                      WithName name (WithTime t b))
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             $ trace

      sortedAcceptedTxidsMap :: Map NtNAddr [TxId]
      sortedAcceptedTxidsMap =
          foldr (\l r ->
            List.foldl' (\rr (WithName n (WithTime _ x)) ->
              case x of
                DiffusionTxSubmissionInbound _ (TraceTxInboundAddedToMempool txids _) ->
                  Map.alter (maybe (Just txids) (Just . sort . (txids ++))) n rr
                _ -> rr) r l
          ) Map.empty
        . Trace.toList
        . splitWithNameTrace
        $ events

      receiverAddr = TestAddress (IPAddr (read "0.0.0.0") 0)
      accepted     = Map.lookup receiverAddr sortedAcceptedTxidsMap
      actualSet    = maybe Set.empty Set.fromList accepted
      missing      = expectedAtReceiver `Set.difference` actualSet in

  counterexample ("accepted txids map: " ++ show sortedAcceptedTxidsMap)
   $ counterexample ("downstream peer B outbound: " ++ show chainedTxsB)
   $ counterexample ("downstream peer C outbound: " ++ show chainedTxsC)
   $ counterexample ("expected (reliably deliverable): "
                     ++ show (Set.toList expectedAtReceiver))
   $ counterexample ("missing from node: " ++ show (Set.toList missing))
   $ label ("expected count: "
           ++ renderRanges 5 (Set.size expectedAtReceiver))
   $ label ("accepted count: "
           ++ renderRanges 5 (Set.size actualSet))
   $ counterexample "node (0.0.0.0)"
   $ property (Set.null missing)

-- | Tx Chain Integrity property: the node's mempool accumulates every
-- transaction reachable via a complete, valid ancestor chain on at least
-- one of its downstream peers.
--
-- This exercises V2's cross-peer retry path: if an adversarial downstream
-- peer delivers a child out-of-order and the mempool rejects with
-- 'MissingParent', the tx must still reach the node via the well-behaved
-- downstream peer's re-advertisement.
prop_txSubmission_chainIntegrity
  :: ArbTxDecisionPolicy
  -> ArbTxSubmissionConfig
  -> ArbTxOutboundVersion
  -> ChainedPeerTxs
  -> Property
prop_txSubmission_chainIntegrity
  argPolicy argConfig argVersion chainedTxs
  =
  let diffScript = txChainIntegrityDiffScript argPolicy argConfig argVersion
                                              chainedTxs
      expected   = txChainIntegrityExpected chainedTxs in
  checkTxChainIntegrity
    chainedTxs
    expected
    (runSimTrace (diffusionSimulation noAttenuation diffScript))
    long_trace

prop_txSubmission_chainIntegrity_iosimpor
  :: ArbTxDecisionPolicy
  -> ArbTxSubmissionConfig
  -> ArbTxOutboundVersion
  -> ChainedPeerTxs
  -> Property
prop_txSubmission_chainIntegrity_iosimpor
  argPolicy argConfig argVersion chainedTxs
  =
  let diffScript = txChainIntegrityDiffScript argPolicy argConfig argVersion
                                              chainedTxs
      expected   = txChainIntegrityExpected chainedTxs
      sim :: forall s. IOSim s DiffSimResult
      sim = do
        exploreRaces
        diffusionSimulation noAttenuation diffScript
   in labelDiffusionScript diffScript
    $ exploreSimTrace (\a -> a { explorationScheduleBound = 10 }) sim $ \_ trace ->
        checkTxChainIntegrity chainedTxs expected trace long_trace

prop_txSubmission_chainIntegrity_iosim :: ArbTxDecisionPolicy
                                       -> ArbTxSubmissionConfig
                                       -> ArbTxOutboundVersion
                                       -> ChainedPeerTxs
                                       -> Property
prop_txSubmission_chainIntegrity_iosim = prop_txSubmission_chainIntegrity


-- | Tx submission configuration used by the score-impairment fixture.
txScoreImpairmentConfig :: TxOutboundVersion -> TxSubmissionConfig
txScoreImpairmentConfig TxOutboundV_1 = defaultTxSubmissionConfigV1
txScoreImpairmentConfig TxOutboundV_2 = defaultTxSubmissionConfigV2

-- | Policy used by the score-impairment fixture. Default policy with a
-- guaranteed inflight cap of 2 so the receiver can request bodies from
-- B and C in parallel.
txScoreImpairmentPolicy :: TxOutboundVersion -> TxDecisionPolicy
txScoreImpairmentPolicy outboundVersion =
    (unsafeMkTxDecisionPolicy (txScoreImpairmentConfig outboundVersion))
      { txInflightMultiplicity = 2 }

-- | Inputs for 'prop_txSubmission_score_impairment'. Body delays are
-- expressed as multipliers of 'interTxSpace' so the test is robust to
-- changes in the policy default. The generator enforces:
--
--   * 'siiBDelayMul' > 1, so B's lease expires before B delivers, freeing
--     the cap=2 slot for C to claim in parallel.
--   * 'siiCDelayMul' > 'siiBDelayMul', so C's body is consistently later
--     than B's.
data ScoreImpairmentInput = ScoreImpairmentInput
  { siiTxCount   :: Int
  , siiBDelayMul :: Double
  , siiCDelayMul :: Double
  , siiVersion   :: TxOutboundVersion
  } deriving Show

-- | The largest 'siiTxCount' which fits in a single txid reply.
scoreImpairmentTxIdCap :: TxOutboundVersion -> Int
scoreImpairmentTxIdCap = fromIntegral
                       . getNumTxIdsToReq
                       . maxNumTxIdsToRequest
                       . txScoreImpairmentConfig

instance Arbitrary ScoreImpairmentInput where
  -- Bound 'siiTxCount' to one txid reply: a second round would advertise
  -- the extra txids to only one peer, collapsing the multiplicity-2 race
  -- this test is meant to exercise.
  arbitrary = do
    ArbTxOutboundVersion v <- arbitrary
    n    <- choose (1, scoreImpairmentTxIdCap v)
    bMul <- choose (1.5, 4.0)
    cMul <- (bMul +) <$> choose (1.0, 6.0)
    pure (ScoreImpairmentInput n bMul cMul v)
  -- Shrink the tx count, and the delay multipliers while keeping the
  -- 'cMul > bMul > 1' invariant: shrink bMul holding the gap
  -- (cMul - bMul) constant, and shrink the gap holding bMul fixed.  When
  -- shrinking the version, clamp the tx count to the new version's cap.
  shrink sii@(ScoreImpairmentInput n bMul cMul v) =
    [ sii { siiTxCount = n' }
    | n' <- shrink n, n' >= 1
    ]
    ++
    [ sii { siiBDelayMul = bMul',
            siiCDelayMul = bMul' + (cMul - bMul)
          }
    | bMul' <- shrink bMul
    , bMul' > 1
    ]
    ++
    [ sii { siiCDelayMul = bMul + diff }
    | diff <- shrink (cMul - bMul)
    , diff > 0
    ]
    ++
    [ sii { siiVersion = v'
          , siiTxCount = min n (scoreImpairmentTxIdCap v')
          }
    | ArbTxOutboundVersion v' <- shrink (ArbTxOutboundVersion v)
    ]

-- | The invariant 'prop_txSubmission_score_impairment' relies on: a
-- positive tx count which fits in a single txid reply and @cMul > bMul > 1@
-- (C delayed strictly more than B, and B delayed beyond the inter-tx
-- pacing).
validScoreImpairmentInput :: ScoreImpairmentInput -> Bool
validScoreImpairmentInput (ScoreImpairmentInput n bMul cMul v) =
     n >= 1
  && n <= scoreImpairmentTxIdCap v
  && bMul > 1
  && cMul > bMul

-- | The 'ScoreImpairmentInput' generator only produces valid inputs.
prop_ScoreImpairmentInput_validGen :: ScoreImpairmentInput -> Property
prop_ScoreImpairmentInput_validGen input =
    counterexample (show input) (validScoreImpairmentInput input)

-- | Every shrink of a 'ScoreImpairmentInput' is valid.
prop_ScoreImpairmentInput_shrinkValid :: ScoreImpairmentInput -> Property
prop_ScoreImpairmentInput_shrinkValid input =
    conjoin
      [ counterexample (show s) (validScoreImpairmentInput s)
      | s <- shrink input
      ]

-- | Fixture for the score-impairment test. Topology: 1 receiver (-1) +
-- 2 upstream peers (-2 = B well-behaved, -3 = C delays bodies). Both
-- upstreams carry the same valid tx set so they race to deliver each tx;
-- C's body-delay impairment makes its replies consistently late, exposing
-- the receiver's late-body penalty path.
txScoreImpairmentDiffScript :: ScoreImpairmentInput -> DiffusionScript
txScoreImpairmentDiffScript ScoreImpairmentInput { siiTxCount, siiBDelayMul, siiCDelayMul, siiVersion } =
    let localRootConfig = LocalRootConfig
                            DoNotAdvertisePeer
                            InitiatorAndResponderDiffusionMode
                            Outbound
                            IsNotTrustable

        noPeerTargets = PeerSelectionTargets {
            targetNumberOfRootPeers                 = 0,
            targetNumberOfKnownPeers                = 0,
            targetNumberOfEstablishedPeers          = 0,
            targetNumberOfActivePeers               = 0,
            targetNumberOfKnownBigLedgerPeers       = 0,
            targetNumberOfEstablishedBigLedgerPeers = 0,
            targetNumberOfActiveBigLedgerPeers      = 0
          }

        upstreamTargets = PeerSelectionTargets {
            targetNumberOfRootPeers                 = 1,
            targetNumberOfKnownPeers                = 1,
            targetNumberOfEstablishedPeers          = 1,
            targetNumberOfActivePeers               = 1,
            targetNumberOfKnownBigLedgerPeers       = 0,
            targetNumberOfEstablishedBigLedgerPeers = 0,
            targetNumberOfActiveBigLedgerPeers      = 0
          }

        validTx i sz = Tx { getTxId = i
                          , getTxSize = sz
                          , getTxAdvSize = sz
                          , getTxValid = True
                          , getTxParent = Nothing
                          }
        sharedTxs = [ validTx i sz
                    | (i, sz) <- zip [0 .. siiTxCount - 1] (cycle [100, 250, 500])
                    ]

        bDelay = realToFrac siiBDelayMul * interTxSpace (txScoreImpairmentPolicy siiVersion)
        cDelay = realToFrac siiCDelayMul * interTxSpace (txScoreImpairmentPolicy siiVersion)

        bImpairment = noImpairment { impairBodyDelay = Just bDelay }
        cImpairment = noImpairment { impairBodyDelay = Just cDelay }

    in DiffusionScript
         (SimArgs 1 10 (txScoreImpairmentPolicy siiVersion) siiVersion Nothing)
         (singletonTimedScript Map.empty)
         [ ( NodeArgs
               (-1)
               InitiatorAndResponderDiffusionMode
               Map.empty
               PraosMode
               (Script (DontUseBootstrapPeers :| []))
               (TestAddress (IPAddr (read "0.0.0.0") 0))
               PeerSharingDisabled
               []
               (Script (LedgerPools [] :| []))
               (noPeerTargets, noPeerTargets)
               (Script (DNSTimeout {getDNSTimeout = 10} :| []))
               (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
               Nothing
               False
               (Script (PraosFetchMode FetchModeDeadline :| []))
               []
               noImpairment
               (txScoreImpairmentConfig siiVersion)
           , [JoinNetwork 0] )
         , ( NodeArgs
               (-2)
               InitiatorAndResponderDiffusionMode
               Map.empty
               PraosMode
               (Script (DontUseBootstrapPeers :| []))
               (TestAddress (IPAddr (read "0.0.0.1") 0))
               PeerSharingDisabled
               [(1, 1, Map.fromList
                   [(RelayAccessAddress "0.0.0.0" 0, localRootConfig)])]
               (Script (LedgerPools [] :| []))
               (upstreamTargets, upstreamTargets)
               (Script (DNSTimeout {getDNSTimeout = 10} :| []))
               (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
               Nothing
               False
               (Script (PraosFetchMode FetchModeDeadline :| []))
               sharedTxs
               bImpairment
               (txScoreImpairmentConfig siiVersion)
           , [JoinNetwork 0] )
         , ( NodeArgs
               (-3)
               InitiatorAndResponderDiffusionMode
               Map.empty
               PraosMode
               (Script (DontUseBootstrapPeers :| []))
               (TestAddress (IPAddr (read "0.0.0.2") 0))
               PeerSharingDisabled
               [(1, 1, Map.fromList
                   [(RelayAccessAddress "0.0.0.0" 0, localRootConfig)])]
               (Script (LedgerPools [] :| []))
               (upstreamTargets, upstreamTargets)
               (Script (DNSTimeout {getDNSTimeout = 10} :| []))
               (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
               Nothing
               False
               (Script (PraosFetchMode FetchModeDeadline :| []))
               sharedTxs
               cImpairment
               (txScoreImpairmentConfig siiVersion)
           , [JoinNetwork 0] )
         ]

-- | Score-targeted impairment property. Asserts that the receiver
-- accumulates a higher peak peer-score for the body-delaying upstream
-- (C) than for the well-behaved one (B). With all txs valid and B
-- typically winning the body race, B should accumulate no rejection
-- penalty while C's late deliveries should drive its score up.
prop_txSubmission_score_impairment :: ScoreImpairmentInput -> Property
prop_txSubmission_score_impairment
    input@ScoreImpairmentInput {
      siiTxCount,
      siiBDelayMul,
      siiCDelayMul,
      siiVersion
    } =
    let trace = runSimTrace
              $ diffusionSimulation noAttenuation
                  (txScoreImpairmentDiffScript input)

        receiverAddr = TestAddress (IPAddr (read "0.0.0.0") 0)
        peerB        = TestAddress (IPAddr (read "0.0.0.1") 0)
        peerC        = TestAddress (IPAddr (read "0.0.0.2") 0)

        scores :: Map NtNAddr Double
        scores =
            Map.fromListWith max
              [ (peer, ptxcScore ptxc)
              | WithTime _ (WithName receiver ev) <-
                    Trace.toList
                  . withTimeNameTraceEvents @DiffusionTestTrace @NtNAddr
                  . Trace.take 500_000
                  $ trace
              , receiver == receiverAddr
              , DiffusionTxSubmissionInbound peer (TraceTxSubmissionProcessed ptxc) <- [ev]
              ]

        scoreB = Map.findWithDefault 0 peerB scores
        scoreC = Map.findWithDefault 0 peerC scores

        allEvents :: [(NtNAddr, NtNAddr, TraceTxSubmissionInbound Int (Tx Int))]
        allEvents =
            [ (receiver, peer, tr)
            | WithTime _ (WithName receiver ev) <-
                  Trace.toList
                . withTimeNameTraceEvents @DiffusionTestTrace @NtNAddr
                . Trace.take 500_000
                $ trace
            , DiffusionTxSubmissionInbound peer tr <- [ev]
            ]

        -- Count txs each upstream successfully delivered into the receiver's
        -- mempool, by tagged peer of the corresponding inbound connection.
        -- This is the behavioural test of the score subsystem: a node should
        -- prefer peers that deliver valid txs quickly, so B (well-behaved)
        -- should outperform C (delayed) in the race to land bodies first.
        deliveredByPeer :: Map NtNAddr Int
        deliveredByPeer =
            Map.fromListWith (+)
              [ (peer, length txids)
              | (receiver, peer, TraceTxInboundAddedToMempool txids _) <- allEvents
              , receiver == receiverAddr
              ]

        deliveredB = Map.findWithDefault 0 peerB deliveredByPeer
        deliveredC = Map.findWithDefault 0 peerC deliveredByPeer

    in counterexample ("inbound events seen: " ++ show (length allEvents))
     . counterexample ("scores: " ++ show scores)
     . counterexample ("scoreB=" ++ show scoreB ++ " scoreC=" ++ show scoreC)
     . counterexample ("deliveredB=" ++ show deliveredB
                    ++ " deliveredC=" ++ show deliveredC)
     . tabulate "tx count"          [show siiTxCount]
     . tabulate "B delay (xITS)"    [show (round siiBDelayMul :: Int)]
     . tabulate "C delay (xITS)"    [show (round siiCDelayMul :: Int)]
     . tabulate "C/B delay ratio"   [show (round (siiCDelayMul / siiBDelayMul) :: Int)]
     $ conjoin
         [ counterexample "B must not accumulate any penalty"
             $ scoreB == 0
         , counterexample "C must accumulate a penalty"
             $ scoreC > 0
         , counterexample "C's score must stay within scoreMax"
             $ scoreC <= scoreMax (txScoreImpairmentPolicy siiVersion)
         , counterexample "B should deliver strictly more txs than C"
             $ deliveredB > deliveredC
         ]


-- | This test checks the ratio of the inflight txs against the allowed by the
-- TxDecisionPolicy.
--
prop_check_inflight_ratio :: AbsBearerInfo
                          -> DiffusionScript
                          -> Property
prop_check_inflight_ratio bi ds@(DiffusionScript simArgs _ _) =
  let sim :: forall s . IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo bi)
                                ds

      events :: Events DiffusionTestTrace
      events = Signal.eventsFromList
             . Trace.toList
             . fmap (\(WithTime t (WithName _ b)) -> (t, b))
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take 500_000
             $ runSimTrace
               sim

      inflightTxsMap =
          foldr'
            (\(_, m) r -> Map.unionWith max m r
            )
            Map.empty
        $ Signal.eventsToList
        $ Signal.selectEvents
           (\case
               DiffusionTxLogic (TraceSharedTxState d) -> Just (inflightAttemptCounts d)
               _                                     -> Nothing
           )
          events

      txDecisionPolicy = saTxDecisionPolicy simArgs

      inflightAttemptCounts :: SharedTxState NtNAddr Int -> Map Int Int
      inflightAttemptCounts SharedTxState { sharedTxTable, sharedKeyToTxId } =
        Map.fromList
          [ (txid, activeAttemptCount txEntry)
          | (txKey, txEntry) <- IntMap.toList sharedTxTable
          , Just txid <- [IntMap.lookup txKey sharedKeyToTxId]
          ]

      activeAttemptCount :: TxEntry peeraddr -> Int
      activeAttemptCount TxEntry { txAttempt } = txAttempt

   in tabulate "Max observeed ratio of inflight multiplicity by the max stipulated by the policy"
               (map (\m -> "has " ++ show m ++ " in flight - ratio: "
                    ++ show @(Ratio Int) (fromIntegral m / fromIntegral (txInflightMultiplicity txDecisionPolicy))
                    )
                    (Map.elems inflightTxsMap))
      True

-- | This test coverage of InboundGovernor transitions.
--
prop_inbound_governor_transitions_coverage :: AbsBearerInfo
                                           -> DiffusionScript
                                           -> Property
prop_inbound_governor_transitions_coverage defaultBearerInfo diffScript =
  let sim :: forall s . IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo defaultBearerInfo)
                                diffScript

      events :: [IG.RemoteTransitionTrace NtNAddr]
      events = mapMaybe (\case DiffusionInboundGovernorTransitionTrace st ->
                                    Just st
                               _ -> Nothing
                        )
             . Trace.toList
             . fmap (\(WithTime _ (WithName _ b)) -> b)
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

      transitionsSeenNames = map (snd . validRemoteTransitionMap . ttTransition)
                                 events

   -- TODO: Add checkCoverage here
   in tabulate "inbound governor transitions" transitionsSeenNames
      True

-- | This test coverage of TraceFetchClientState BlockHeader constructors,
-- namely accept errors.
--
prop_fetch_client_state_trace_coverage :: AbsBearerInfo
                                       -> DiffusionScript
                                       -> Property
prop_fetch_client_state_trace_coverage defaultBearerInfo diffScript =
  let sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo defaultBearerInfo)
                                diffScript

      events :: [TraceFetchClientState BlockHeader]
      events = mapMaybe (\case DiffusionFetchTrace st ->
                                    Just st
                               _ -> Nothing
                        )
             . Trace.toList
             . fmap (\(WithTime _ (WithName _ b)) -> b)
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

      transitionsSeenNames = map traceFetchClientStateMap events

   -- TODO: Add checkCoverage here
   in tabulate "fetch client state trace" transitionsSeenNames
      True
  where
    traceFetchClientStateMap :: TraceFetchClientState BlockHeader
                             -> String
    traceFetchClientStateMap AddedFetchRequest{}   = "AddedFetchRequest"
    traceFetchClientStateMap AcknowledgedFetchRequest{} =
      "AcknowledgedFetchRequest"
    traceFetchClientStateMap SendFetchRequest{}    = "SendFetchRequest"
    traceFetchClientStateMap StartedFetchBatch{}   = "StartedFetchBatch"
    traceFetchClientStateMap CompletedBlockFetch{} = "CompletedBlockFetch"
    traceFetchClientStateMap CompletedFetchBatch{} = "CompletedFetchBatch"
    traceFetchClientStateMap RejectedFetchBatch{}  = "RejectedFetchBatch"
    traceFetchClientStateMap (ClientTerminating n) = "ClientTerminating "
                                                   ++ show n

-- | Same as PeerSelection test 'prop_governor_only_bootstrap_peers_in_fallback_state'
--
prop_only_bootstrap_peers_in_fallback_state :: forall r.
                                               SimTrace r
                                            -> Int
                                            -> Property
prop_only_bootstrap_peers_in_fallback_state ioSimTrace traceNumber =
  let events :: [Events DiffusionTestTrace]
      events = Trace.toList
             . fmap ( Signal.eventsFromList
                    . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                    )
             . splitWithNameTrace
             . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take traceNumber
             $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_only_bootstrap_peers_in_fallback_state ev
        )
      <$> events

  where
    verify_only_bootstrap_peers_in_fallback_state events =
      let govUseBootstrapPeers :: Signal UseBootstrapPeers
          govUseBootstrapPeers =
            selectDiffusionPeerSelectionState
              (Cardano.ExtraState.bootstrapPeersFlag . Governor.extraState)
              events

          -- A signal which shows when bootstrap peers changed and are no
          -- longer a subset of previous bootstrap peers set.  This is a more
          -- refined version of simply observing `TraceUseBootstrapPeersChanged
          -- UseBootstrapPeers{}`
          useBootstrapPeersChangedSig :: Signal Bool
          useBootstrapPeersChangedSig =
              Signal.fromChangeEvents False
            . Signal.selectEvents
                (\case
                  ExtraTrace (Cardano.ExtraPeers.TraceUseBootstrapPeersChanged UseBootstrapPeers{})
                    -> Just True
                  _ -> Nothing
                )
            . selectDiffusionPeerSelectionEvents
            $ events


          govLedgerStateJudgement :: Signal LedgerStateJudgement
          govLedgerStateJudgement =
            selectDiffusionPeerSelectionState
              (Cardano.ExtraState.ledgerStateJudgement . Governor.extraState)
              events

          trJoinKillSig :: Signal JoinedOrKilled
          trJoinKillSig =
              Signal.fromChangeEvents Terminated -- Default to TrKillingNode
            . Signal.selectEvents
                (\case TrJoiningNetwork{} -> Just Joined
                       TrTerminated       -> Just Terminated
                       _                  -> Nothing
                )
            . selectDiffusionSimulationTrace
            $ events

          govKnownPeers :: Signal (Set NtNAddr)
          govKnownPeers =
            selectDiffusionPeerSelectionState (KnownPeers.toSet . Governor.knownPeers) events

          govTrustedPeers :: Signal (Set NtNAddr)
          govTrustedPeers =
            selectDiffusionPeerSelectionState
              (\st -> LocalRootPeers.keysSet (LocalRootPeers.clampToTrustable (Governor.localRootPeers st))
                   <> PublicRootPeers.getBootstrapPeers (Governor.publicRootPeers st)
              ) events

          -- Signal.keyedUntil receives 2 functions one that sets start of the
          -- set signal, one that ends it and another that stops all.
          --
          -- In this particular case we want a signal that is keyed beginning
          -- on a TrJoiningNetwork and ends on TrKillingNode, giving us a Signal
          -- with the periods when a node was alive.
          trIsNodeAlive :: Signal Bool
          trIsNodeAlive =
                not . Set.null
            <$> Signal.keyedUntil (fromJoinedOrTerminated (Set.singleton ())
                                                           Set.empty)
                                  (fromJoinedOrTerminated  Set.empty
                                                          (Set.singleton ()))
                                  (const False)
                                  trJoinKillSig

          keepNonTrustablePeersTooLong :: Signal (Set NtNAddr)
          keepNonTrustablePeersTooLong =
            Signal.keyedTimeout
              -- Due to the possibilities of the node being reconfigured
              -- frequently and disconnection timeouts we have to increase
              -- this value
              Diffusion.closeConnectionTimeout
              (\( knownPeers
                , useBootstrapPeers
                , useBootstrapPeersChanged
                , trustedPeers
                , ledgerStateJudgement
                , isAlive
                ) ->
                if    isAlive
                   && not useBootstrapPeersChanged
                   && Cardano.requiresBootstrapPeers useBootstrapPeers ledgerStateJudgement
                   then knownPeers `Set.difference` trustedPeers
                   else Set.empty
              )
              ((,,,,,) <$> govKnownPeers
                       <*> govUseBootstrapPeers
                       <*> useBootstrapPeersChangedSig
                       <*> govTrustedPeers
                       <*> govLedgerStateJudgement
                       <*> trIsNodeAlive
              )
       in counterexample
            (List.intercalate "\n" $
              map (show . uncurry WithTime) $ Signal.eventsToList events)
        $ signalProperty 20 show
            Set.null
            keepNonTrustablePeersTooLong

prop_only_bootstrap_peers_in_fallback_state_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_only_bootstrap_peers_in_fallback_state_iosimpor
  = testWithIOSimPOR prop_only_bootstrap_peers_in_fallback_state short_trace

prop_only_bootstrap_peers_in_fallback_state_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_only_bootstrap_peers_in_fallback_state_iosim
  = testWithIOSim prop_only_bootstrap_peers_in_fallback_state long_trace

prop_bootstrap_timeout_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_bootstrap_timeout_iosim = testWithIOSim prop long_trace
  where
    prop ioSimTrace traceNumber =
      let events :: [Events DiffusionTestTrace]
          events = Trace.toList
                 . fmap ( Signal.eventsFromList
                        . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                        )
                 . splitWithNameTrace
                 . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
                 . withTimeNameTraceEvents
                    @DiffusionTestTrace
                    @NtNAddr
                 . Trace.take traceNumber
                 $ ioSimTrace

         in conjoin
          $ (\ev ->
            let evsList = eventsToList ev
                lastTime = fst
                         . last
                         $ evsList
             in classifySimulatedTime lastTime
              $ classifyNumberOfEvents (length evsList)
              $ timeout_enforced ev
            )
          <$> events

    timeout_enforced evs =
      let govUseBootstrapPeers :: Signal UseBootstrapPeers
          govUseBootstrapPeers =
            selectDiffusionPeerSelectionState
              (Cardano.ExtraState.bootstrapPeersFlag . Governor.extraState)
              evs

          govLedgerStateJudgement :: Signal LedgerStateJudgement
          govLedgerStateJudgement =
            selectDiffusionPeerSelectionState
              (Cardano.ExtraState.ledgerStateJudgement . Governor.extraState)
              evs

          sigPeerSelection
            :: Signal
                 (Maybe (Governor.TracePeerSelection Cardano.ExtraState PeerTrustable
                                                    (ExtraPeers NtNAddr) NtNAddr))
          sigPeerSelection = Signal.fromEvents $ selectDiffusionPeerSelectionEvents evs

          sigDiffusionSimulation :: Signal (Maybe DiffusionSimulationTrace)
          sigDiffusionSimulation = Signal.fromEvents $ selectDiffusionSimulationTrace evs

          govBootstrapTimeout :: Signal (Maybe Time)
          govBootstrapTimeout =
            selectDiffusionPeerSelectionState
              (Cardano.ExtraState.bootstrapPeersTimeout . Governor.extraState)
              evs

          criticalTimeoutError :: [Governor.TracePeerSelection Cardano.ExtraState PeerTrustable
                                                               (ExtraPeers NtNAddr) NtNAddr]
          criticalTimeoutError =
               filter (\case
                         TraceOutboundGovernorCriticalFailure reason
                           | Just BootstrapPeersCriticalTimeoutError <- fromException reason
                                    -> True
                         _otherwise -> False)
            . mapMaybe snd
            . Signal.eventsToList
            . Signal.toChangeEvents
            $ sigPeerSelection

          timeoutExceeded :: Signal Bool
          timeoutExceeded =
            not . Set.null <$> keyedTimeout' (15*60+1)
              (\case
                (_, Just (TrErrored{}), _) -> Nothing
                (True, _, e)
                  | Just (TraceOutboundGovernorCriticalFailure e') <- e
                  , Just BootstrapPeersCriticalTimeoutError <- fromException e'
                     -> Nothing
                  | otherwise -> Just (Set.singleton ())
                (False, _, _)              -> Nothing
                )
              ((,,) . isJust <$> govBootstrapTimeout <*> sigDiffusionSimulation <*> sigPeerSelection)

          -- Node exiting with a critical timeout error makes this test succeed because
          -- the point here is that the node should always be able to exit one way or another
          -- but that indicates a problem elsewhere.
      in  classify (not . null $ criticalTimeoutError) "Passed with BootstrapPeersCriticalTimeoutError"
        . counterexample
            "\nSignal key: (ledger state judgement, use bootstrap peers, timeout at, exceeded?)\n"
        $ signalProperty 20 show
              (\(_, _, _, timedOut) -> not timedOut)
              ((,,,) <$> govLedgerStateJudgement
                     <*> govUseBootstrapPeers
                     <*> govBootstrapTimeout
                     <*> timeoutExceeded
              )


-- | Unit test which covers issue #4177
--
-- Reconfiguration of local root peers should not remove peers which are being
-- demoted.
unit_4177 :: Property
unit_4177 = prop_inbound_governor_transitions_coverage absNoAttenuation script
  where
    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config

    script :: DiffusionScript
    script =
      DiffusionScript (SimArgs 1 10 policy maxBound Nothing)
        (singletonTimedScript Map.empty)
        [ ( NodeArgs (-6) InitiatorAndResponderDiffusionMode
              (Map.fromList [(RelayAccessDomain "test2" 65_535, DoAdvertisePeer)])
              PraosMode
              (Script (UseBootstrapPeers [RelayAccessDomain "bootstrap" 0] :| []))
              (TestAddress (IPAddr (read "0:7:0:7::") 65_533))
              PeerSharingDisabled
              [ (1,1,Map.fromList [(RelayAccessDomain "test2" 65_535,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
              , (RelayAccessAddress "0:6:0:3:0:6:0:5" 65_530,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])
              ]
              (Script (LedgerPools [] :| []))
              (nullPeerSelectionTargets {
                    targetNumberOfKnownPeers = 2,
                    targetNumberOfEstablishedPeers = 2,
                    targetNumberOfActivePeers = 1,
                    targetNumberOfKnownBigLedgerPeers = 0,
                    targetNumberOfEstablishedBigLedgerPeers = 0,
                    targetNumberOfActiveBigLedgerPeers = 0 }
              , nullPeerSelectionTargets)
              (Script (DNSTimeout {getDNSTimeout = 0.239} :| [DNSTimeout {getDNSTimeout = 0.181},DNSTimeout {getDNSTimeout = 0.185},DNSTimeout {getDNSTimeout = 0.14},DNSTimeout {getDNSTimeout = 0.221}]))
              (Script (DNSLookupDelay {getDNSLookupDelay = 0.067} :| [DNSLookupDelay {getDNSLookupDelay = 0.097},DNSLookupDelay {getDNSLookupDelay = 0.101},DNSLookupDelay {getDNSLookupDelay = 0.096},DNSLookupDelay {getDNSLookupDelay = 0.051}]))
              Nothing
              False
              (Script (PraosFetchMode FetchModeDeadline :| []))
              []
              noImpairment
              config
          , [JoinNetwork 1.742_857_142_857
            ,Reconfigure 6.333_333_333_33 [(1,1,Map.fromList [(RelayAccessDomain "test2" 65_535,LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)]),
                                        (1,1,Map.fromList [(RelayAccessAddress "0:6:0:3:0:6:0:5" 65_530,LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                       ])]
            ,Reconfigure 23.888_888_888_88 [(1,1,Map.empty),(1,1,Map.fromList [(RelayAccessAddress "0:6:0:3:0:6:0:5" 65_530,LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]
            ,Reconfigure 4.870_967_741_935 [(1,1,Map.fromList [(RelayAccessDomain "test2" 65_535,LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]
            ]
          )
        , ( NodeArgs 1 InitiatorAndResponderDiffusionMode
             (Map.fromList [(RelayAccessAddress "0:7:0:7::" 65_533, DoAdvertisePeer)])
             PraosMode
              (Script (UseBootstrapPeers [RelayAccessDomain "bootstrap" 0] :| []))
             (TestAddress (IPAddr (read "0:6:0:3:0:6:0:5") 65_530))
             PeerSharingDisabled
             []
             (Script (LedgerPools [] :| []))
             (nullPeerSelectionTargets {
                   targetNumberOfRootPeers = 2,
                   targetNumberOfKnownPeers = 5,
                   targetNumberOfEstablishedPeers = 1,
                   targetNumberOfActivePeers = 1 }
             , nullPeerSelectionTargets)
             (Script (DNSTimeout {getDNSTimeout = 0.28}
                  :| [DNSTimeout {getDNSTimeout = 0.204},
                      DNSTimeout {getDNSTimeout = 0.213}
                     ]))
             (Script (DNSLookupDelay {getDNSLookupDelay = 0.066}
                  :| [DNSLookupDelay {getDNSLookupDelay = 0.102},
                      DNSLookupDelay {getDNSLookupDelay = 0.031}
                     ]))
             Nothing
             False
             (Script (PraosFetchMode FetchModeDeadline :| []))
             []
             noImpairment
             config
          , [JoinNetwork 0.183_783_783_783
            ,Reconfigure 4.533_333_333_333 [(1,1,Map.empty)]
            ]
          )
        ]


-- | Attempt to reproduce local root disconnect bug
--
-- Configure relay A to have relay B as localroot peer.
-- Start relay B then start relay A.
-- Verify that the relay A is connected to relay B.
-- Then just restart relay B.
-- The connection will never be re-established again.
--
prop_track_coolingToCold_demotions :: forall r.
                                      SimTrace r
                                   -> Int
                                   -> Property
prop_track_coolingToCold_demotions ioSimTracer traceNumber =
  let events :: [Events DiffusionTestTrace]
      events = Trace.toList
             . fmap ( Signal.eventsFromList
                    . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                    )
             . splitWithNameTrace
             . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take traceNumber
             $ ioSimTracer

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_coolingToColdDemotions ev
        )
      <$> events

  where
    verify_coolingToColdDemotions :: Events DiffusionTestTrace
                                  -> Property
    verify_coolingToColdDemotions events =
      let govInProgressDemoteToCold :: Signal (Set NtNAddr)
          govInProgressDemoteToCold =
            selectDiffusionPeerSelectionState
              Governor.inProgressDemoteToCold
              events

          allInProgressDemoteToCold :: [NtNAddr]
          allInProgressDemoteToCold = Set.toList
                                    . Set.unions
                                    . map snd
                                    . Signal.eventsToList
                                    . Signal.toChangeEvents
                                    $ govInProgressDemoteToCold


          cmTimeWaitDoneSig :: Signal (Maybe TimeWaitPeer)
          cmTimeWaitDoneSig =
              Signal.fromEvents
            . Signal.selectEvents
                (\case (Left (CM.TrConnectionTimeWait peer))
                         -> Just $ TimeWaitEntered (remoteAddress peer)
                       (Left (CM.TrConnectionTimeWaitDone peer))
                         -> Just $ TimeWaitDone (remoteAddress peer)
                       (Right _)  -> Just ResetAll
                       _otherwise -> Nothing)
            . Signal.selectEvents
                    (\case DiffusionConnectionManagerTrace tr        -> Just $ Left tr
                           -- reset CM signal state
                           DiffusionSimulationTrace TrKillingNode    -> Just $ Right ()
                           _                                         -> Nothing)
            $ events

          cmTimeWaitDoneKeyedSig :: Signal (Set NtNAddr)
          cmTimeWaitDoneKeyedSig =
              Signal.keyedUntil
                (\case Just (TimeWaitEntered peer) -> Set.singleton peer
                       _otherwise                  -> Set.empty)
                (\case Just (TimeWaitDone    peer) -> Set.singleton peer
                       _otherwise                  -> Set.empty)
                (\case Just ResetAll -> True
                       _otherwise    -> False)
                cmTimeWaitDoneSig

          cmTimeWaitDoneLinger :: Signal (Set NtNAddr)
          cmTimeWaitDoneLinger =
            Signal.keyedLinger'
              (\case Just (TimeWaitEntered peer) -> Just (Set.singleton peer, 30)
                     Just ResetAll               -> Nothing
                     _otherwise                  -> Just (Set.empty, 0))
              cmTimeWaitDoneSig

          notInProgressDemoteToColdForTooLong =
            map (\addr ->
                  Signal.keyedTimeout
                    1
                    (\case
                        (inProgress, waitDoneKeyed, waitDoneLinger)
                          | Set.member addr inProgress
                          , Set.member addr waitDoneKeyed ->
                              if Set.member addr waitDoneLinger
                                then Set.empty else Set.singleton addr
                          | Set.member addr inProgress
                          , Set.notMember addr waitDoneKeyed -> Set.singleton addr
                          | otherwise -> Set.empty
                    )
                    ((,,) <$> govInProgressDemoteToCold
                          <*> cmTimeWaitDoneKeyedSig
                          <*> cmTimeWaitDoneLinger)
                )
                allInProgressDemoteToCold

       in collect (length allInProgressDemoteToCold) $ conjoin
        $ map (signalProperty 20 show Set.null) notInProgressDemoteToColdForTooLong

prop_track_coolingToCold_demotions_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_track_coolingToCold_demotions_iosimpor
  = testWithIOSimPOR prop_track_coolingToCold_demotions short_trace

prop_track_coolingToCold_demotions_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_track_coolingToCold_demotions_iosim
  = testWithIOSim prop_track_coolingToCold_demotions long_trace


-- | This test coverage of ServerTrace constructors, namely accept errors.
--
prop_server_trace_coverage :: AbsBearerInfo
                           -> DiffusionScript
                           -> Property
prop_server_trace_coverage defaultBearerInfo diffScript =

  let sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo defaultBearerInfo)
                                diffScript

      events :: [Server.Trace NtNAddr]
      events = mapMaybe (\case DiffusionServerTrace st -> Just st
                               _                       -> Nothing
                        )
             . Trace.toList
             . fmap (\(WithTime _ (WithName _ b)) -> b)
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

      eventsSeenNames = map serverTraceMap events

   -- TODO: Add checkCoverage here
   in tabulate "server trace" eventsSeenNames
      True

-- | This test coverage of PeerSelectionActionsTrace constructors.
--
prop_peer_selection_action_trace_coverage :: AbsBearerInfo
                                          -> DiffusionScript
                                          -> Property
prop_peer_selection_action_trace_coverage defaultBearerInfo diffScript =
  let sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo defaultBearerInfo)
                                diffScript

      events :: [PeerSelectionActionsTrace NtNAddr NtNVersion]
      events = mapMaybe (\case DiffusionPeerSelectionActionsTrace st -> Just st
                               _                                     -> Nothing
                        )
             . Trace.toList
             . fmap (\(WithTime _ (WithName _ b)) -> b)
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

      -- we need to avoid leaking addresses, otherwise the report becomes not
      -- very useful
      peerSelectionActionsTraceMap :: PeerSelectionActionsTrace NtNAddr NtNVersion
                                   -> String
      peerSelectionActionsTraceMap (PeerStatusChanged tp)         =
        "PeerStatusChanged " ++ renderPeerStatusChangeType tp
      peerSelectionActionsTraceMap (PeerStatusChangeFailure tp _) =
          "PeerStatusChangeFailure "
        ++ renderPeerStatusChangeType tp
      peerSelectionActionsTraceMap (PeerMonitoringError _ e)      =
        "PeerMonitoringError " ++ show e
      peerSelectionActionsTraceMap (PeerMonitoringResult _ _res)  =
        "PeerMonitoringResult"
      peerSelectionActionsTraceMap (PeerHotDuration _id _dt) =
        "PeerHotDuration"

      eventsSeenNames = map peerSelectionActionsTraceMap events

      renderPeerStatusChangeType :: PeerStatusChangeType NtNAddr -> String
      renderPeerStatusChangeType = \case
        ColdToWarm{}    -> "ColdToWarm"
        WarmToHot{}     -> "WarmToHot"
        HotToWarm{}     -> "HotToWarm"
        WarmToCooling{} -> "WarmToCooling"
        HotToCooling{}  -> "HotToCooling"
        CoolingToCold{} -> "CoolingToCold"

   -- TODO: Add checkCoverage here
   in tabulate "peer selection actions trace" eventsSeenNames
      True

-- | This test coverage of TracePeerSelection constructors.
--
prop_peer_selection_trace_coverage :: AbsBearerInfo
                                   -> DiffusionScript
                                   -> Property
prop_peer_selection_trace_coverage defaultBearerInfo diffScript =
  let sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo defaultBearerInfo)
                                diffScript

      events :: [TracePeerSelection Cardano.ExtraState
                                    PeerTrustable
                                    (ExtraPeers NtNAddr)
                                    NtNAddr]
      events = mapMaybe (\case DiffusionPeerSelectionTrace st -> Just st
                               _                              -> Nothing
                        )
             . Trace.toList
             . fmap (\(WithTime _ (WithName _ b)) -> b)
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

      peerSelectionTraceMap
        :: ( Show extraDebugState
           , Show extraFlags
           )
        => TracePeerSelection extraDebugState extraFlags
                              (ExtraPeers NtNAddr) NtNAddr
        -> String
      peerSelectionTraceMap TraceLocalRootPeersChanged {}            =
        "TraceLocalRootPeersChanged"
      peerSelectionTraceMap TraceTargetsChanged {}                   =
        "TraceTargetsChanged"
      peerSelectionTraceMap TracePublicRootsRequest {}               =
        "TracePublicRootsRequest"
      peerSelectionTraceMap TracePublicRootsResults {}               =
        "TracePublicRootsResults"
      peerSelectionTraceMap (TracePublicRootsFailure se _ _)         =
        "TracePublicRootsFailure " ++ show se
      peerSelectionTraceMap TracePeerShareRequests {}                =
        "TracePeerShareRequests"
      peerSelectionTraceMap TracePeerShareResults {}                 =
        "TracePeerShareResults"
      peerSelectionTraceMap TracePeerShareResultsFiltered {}         =
        "TracePeerShareResultsFiltered"
      peerSelectionTraceMap TracePickInboundPeers {}                 =
        "TracePickInboundInboundPeers"
      peerSelectionTraceMap TraceForgetColdPeers {}                  =
        "TraceForgetColdPeers"
      peerSelectionTraceMap TracePromoteColdPeers {}                 =
        "TracePromoteColdPeers"
      peerSelectionTraceMap TracePromoteColdLocalPeers {}            =
        "TracePromoteColdLocalPeers"
      peerSelectionTraceMap TracePromoteColdFailed {}                =
        "TracePromoteColdFailed"
      peerSelectionTraceMap TracePromoteColdDone {}                  =
        "TracePromoteColdDone"
      peerSelectionTraceMap TracePromoteWarmPeers {}                 =
        "TracePromoteWarmPeers"
      peerSelectionTraceMap TracePromoteWarmLocalPeers {}            =
        "TracePromoteWarmLocalPeers"
      peerSelectionTraceMap TracePromoteWarmFailed {}                =
        "TracePromoteWarmFailed"
      peerSelectionTraceMap TracePromoteWarmDone {}                  =
        "TracePromoteWarmDone"
      peerSelectionTraceMap TracePromoteWarmAborted {}               =
        "TracePromoteWarmAborted"
      peerSelectionTraceMap TraceDemoteWarmPeers {}                  =
        "TraceDemoteWarmPeers"
      peerSelectionTraceMap TraceDemoteWarmFailed {}                 =
        "TraceDemoteWarmFailed"
      peerSelectionTraceMap TraceDemoteWarmDone {}                   =
        "TraceDemoteWarmDone"
      peerSelectionTraceMap TraceDemoteHotPeers {}                   =
        "TraceDemoteHotPeers"
      peerSelectionTraceMap TraceDemoteLocalHotPeers {}              =
        "TraceDemoteLocalHotPeers"
      peerSelectionTraceMap TraceDemoteHotFailed {}                  =
        "TraceDemoteHotFailed"
      peerSelectionTraceMap TraceDemoteHotDone {}                    =
        "TraceDemoteHotDone"
      peerSelectionTraceMap TraceDemoteAsynchronous {}               =
        "TraceDemoteAsynchronous"
      peerSelectionTraceMap TraceDemoteLocalAsynchronous {}          =
        "TraceDemoteLocalAsynchronous"
      peerSelectionTraceMap TraceForgottenPeers {}                   =
        "TraceForgottenPeers"
      peerSelectionTraceMap TraceGovernorWakeup                      =
        "TraceGovernorWakeup"
      peerSelectionTraceMap TraceChurnWait {}                        =
        "TraceChurnWait"
      peerSelectionTraceMap TraceForgetBigLedgerPeers {}             =
        "TraceForgetBigLedgerPeers"
      peerSelectionTraceMap TraceBigLedgerPeersRequest {}            =
        "TraceBigLedgerPeersRequest"
      peerSelectionTraceMap TraceBigLedgerPeersResults {}            =
        "TraceBigLedgerPeersResults"
      peerSelectionTraceMap TraceBigLedgerPeersFailure {}            =
        "TraceBigLedgerPeersFailure"
      peerSelectionTraceMap TracePromoteColdBigLedgerPeers {}        =
        "TracePromoteColdBigLedgerPeers"
      peerSelectionTraceMap TracePromoteColdBigLedgerPeerFailed {}   =
        "TracePromoteColdBigLedgerPeerFailed"
      peerSelectionTraceMap TracePromoteColdBigLedgerPeerDone {}     =
        "TracePromoteColdBigLedgerPeerDone"
      peerSelectionTraceMap TracePromoteWarmBigLedgerPeers {}        =
        "TracePromoteWarmBigLedgerPeers"
      peerSelectionTraceMap TracePromoteWarmBigLedgerPeerFailed {}   =
        "TracePromoteWarmBigLedgerPeerFailed"
      peerSelectionTraceMap TracePromoteWarmBigLedgerPeerDone {}     =
        "TracePromoteWarmBigLedgerPeerDone"
      peerSelectionTraceMap TracePromoteWarmBigLedgerPeerAborted {}  =
        "TracePromoteWarmBigLedgerPeerAborted"
      peerSelectionTraceMap TraceDemoteWarmBigLedgerPeers {}         =
        "TraceDemoteWarmBigLedgerPeers"
      peerSelectionTraceMap TraceDemoteWarmBigLedgerPeerFailed {}    =
        "TraceDemoteWarmBigLedgerPeerFailed"
      peerSelectionTraceMap TraceDemoteWarmBigLedgerPeerDone {}      =
        "TraceDemoteWarmBigLedgerPeerDone"
      peerSelectionTraceMap TraceDemoteHotBigLedgerPeers {}          =
        "TraceDemoteHotBigLedgerPeers"
      peerSelectionTraceMap TraceDemoteHotBigLedgerPeerFailed {}     =
        "TraceDemoteHotBigLedgerPeerFailed"
      peerSelectionTraceMap TraceDemoteHotBigLedgerPeerDone {}       =
        "TraceDemoteHotBigLedgerPeerDone"
      peerSelectionTraceMap TraceDemoteBigLedgerPeersAsynchronous {} =
        "TraceDemoteBigLedgerPeersAsynchronous"
      peerSelectionTraceMap (ExtraTrace (Cardano.ExtraPeers.TraceLedgerStateJudgementChanged lsj)) =
        "TraceLedgerStateJudgementChanged " ++ show lsj
      peerSelectionTraceMap TraceOnlyBootstrapPeers                  =
        "TraceOnlyBootstrapPeers"
      peerSelectionTraceMap TraceBootstrapPeersFlagChangedWhilstInSensitiveState =
        "TraceBootstrapPeersFlagChangedWhilstInSensitiveState"
      peerSelectionTraceMap (ExtraTrace Cardano.ExtraPeers.TraceUseBootstrapPeersChanged {}) =
        "TraceUseBootstrapPeersChanged"
      peerSelectionTraceMap (TraceOutboundGovernorCriticalFailure {}) =
        "TraceOutboundGovernorCriticalFailure"
      peerSelectionTraceMap TraceDebugState {}                       =
        "TraceDebugState"
      peerSelectionTraceMap a@TraceChurnAction {}                    =
        show a
      peerSelectionTraceMap a@TraceChurnTimeout {}                   =
        show a
      peerSelectionTraceMap (TraceVerifyPeerSnapshot result)         =
        "TraceVerifyPeerSnapshot " <> show result
      eventsSeenNames = map peerSelectionTraceMap events

   -- TODO: Add checkCoverage here
   in tabulate "peer selection trace" eventsSeenNames
      True

-- | A variant of
-- 'Test.Ouroboros.Network.ConnectionHandler.Network.PeerSelection.prop_governor_nolivelock'
-- but for running on Diffusion. This test doesn't check for events occuring at the same
-- time but rather for events happening between an interval (usual 1s). This is because,
-- since Diffusion is much more complex and can run more than 1 node in parallel, time
-- might progress but very slowly almost like a livelock. We want to safeguard from such
-- cases.
--
prop_diffusion_nolivelock :: forall r.
                             SimTrace r
                          -> Int
                          -> Property
prop_diffusion_nolivelock ioSimTrace traceNumber =
    let trace :: [(Time, ThreadId (IOSim s), Maybe ThreadLabel, SimEventType)]
        trace = take traceNumber
              . traceEvents
              $ ioSimTrace

        lastTime :: Time
        lastTime = getTime (last trace)

     in classifySimulatedTime lastTime
      $ check_governor_nolivelock (secondsToDiffTime 0)
                                  trace
  where
    check_governor_nolivelock :: DiffTime
                              -> [(Time, ThreadId (IOSim s), Maybe ThreadLabel, SimEventType)]
                              -> Property
    check_governor_nolivelock dt trace =
      let trace' = (\(t, tid, tl, e) -> (t, (tid, tl, e)))
                 <$> trace

          numberOfEvents = 10_000 * 5 -- 5 is the maximum number of nodes in a simulation

       in case tooManyEventsBeforeTimeAdvances numberOfEvents dt trace' of
            Nothing -> property True
            Just es ->
              counterexample
                ("over " ++ show numberOfEvents ++ " events in "
                ++ show dt ++ "\n" ++ "first " ++ show numberOfEvents
                ++ " events: " ++ (unlines . map show . take numberOfEvents $ es))
              $ property False

    tooManyEventsBeforeTimeAdvances :: Int
                                    -> DiffTime
                                    -> [(Time, e)]
                                    -> Maybe [(Time, e)]
    tooManyEventsBeforeTimeAdvances _         _  []     = Nothing
    tooManyEventsBeforeTimeAdvances threshold dt trace0 =
        go (groupByTime dt trace0)
      where
        groupByTime :: DiffTime -> [(Time, e)] -> [[(Time, e)]]
        groupByTime _ [] = []
        groupByTime dtime trace@((t, _):_) =
          let (tl, tr) = span (\(t', _) -> diffTime t' t <= dtime) trace
           in tl : groupByTime dtime tr

        go :: [[(Time, e)]] -> Maybe [(Time, e)]
        go []    = Nothing
        go (h:t)
          | countdown threshold h = go t
          | otherwise = Just h

        countdown 0 (_ : _)  = False
        countdown _ []       = True
        countdown n (_ : es) = countdown (n-1) es

prop_diffusion_nolivelock_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_nolivelock_iosimpor
  = testWithIOSimPOR prop_diffusion_nolivelock short_trace

prop_diffusion_nolivelock_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_nolivelock_iosim
  = testWithIOSim prop_diffusion_nolivelock long_trace


-- | Test that verifies that that we can recover from DNS lookup failures.
--
-- This checks that if a node is configured with a local root peer through DNS,
-- and then the peer gets disconnected, the DNS lookup fails (so you can’t
-- reconnect). After a bit DNS lookup succeeds and you manage to connect again.
--
prop_diffusion_dns_can_recover :: forall r.
                                  SimTrace r
                               -> Int
                               -> Property
prop_diffusion_dns_can_recover ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_dns_can_recover ev
        )
      <$> events

  where
    verify_dns_can_recover :: Events DiffusionTestTrace -> Property
    verify_dns_can_recover events =
        verify Map.empty Map.empty 0 (Time 0) (Signal.eventsToList events)

    verify :: Map DNS.Domain Time
           -> Map DNS.Domain DiffTime
           -> Int
           -> Time
           -> [(Time, DiffusionTestTrace)]
           -> Property
    verify toRecover ttlMap recovered time [] =
      counterexample (show toRecover ++ " none of these DNS names recovered\n"
                     ++ "Final time: " ++ show time ++ "\n"
                     ++ "TTL time: " ++ show ttlMap ++ "\n"
                     ++ "Number of recovered: " ++ show recovered )
                     (all (>= time) toRecover || recovered > 0)
    verify toRecover ttlMap recovered time ((t, ev):evs) =
      case ev of
        DiffusionLocalRootPeerTrace
          (TraceLocalRootFailure rap (DNSError err)) ->
            let dns = fromJust (relayAccessPointDomain rap)
                ttl = fromMaybe 0 $ Map.lookup dns ttlMap
                ttl' = ttlForDnsError ttl err
                ttlMap' = Map.insert dns ttl' ttlMap
             in verify (Map.insert dns (addTime ttl' t) toRecover)
                        ttlMap'
                        recovered t evs
        DiffusionLocalRootPeerTrace
          (TraceLocalRootReconfigured _ _) ->
            verify Map.empty ttlMap recovered t evs
        DiffusionDNSTrace (DNSLookupResult DNSLocalPeer domain srvDomain ipsttls) ->
          let primaryDomain = fromMaybe domain srvDomain
              ttls = map getTTLs ipsttls
              ttlMap' = Map.insert primaryDomain (ttlDiffTime $ ttlForResults ttls) ttlMap
           in case Map.lookup primaryDomain toRecover of
                Nothing -> verify toRecover ttlMap' recovered t evs
                Just _  -> verify (Map.delete primaryDomain toRecover)
                                  ttlMap'
                                  (recovered + 1)
                                  t
                                  evs
        DiffusionSimulationTrace TrReconfiguringNode ->
          verify Map.empty ttlMap recovered t evs
        _ -> verify toRecover ttlMap recovered time evs

    getTTLs (_, _, it) = it

prop_diffusion_dns_can_recover_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_dns_can_recover_iosimpor
  = testWithIOSimPOR prop_diffusion_dns_can_recover short_trace

prop_diffusion_dns_can_recover_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_dns_can_recover_iosim
  = testWithIOSim prop_diffusion_dns_can_recover long_trace

-- | Unit test which covers issue #4191
--
unit_4191 :: Property
unit_4191 = testWithIOSim prop_diffusion_dns_can_recover long_trace absInfo script
  where
    ioerr =
      IOError
        { ioe_handle      = Nothing,
          ioe_type        = ResourceVanished,
          ioe_location    = "AttenuationChannel",
          ioe_description = "attenuation",
          ioe_errno       = Nothing,
          ioe_filename    = Nothing
        }
    absInfo =
      AbsBearerInfo
        { abiConnectionDelay = SmallDelay,
          abiInboundAttenuation = NoAttenuation NormalSpeed,
          abiOutboundAttenuation = ErrorInterval NormalSpeed (Time 17.666_666_666_666) 888 ioerr,
          abiInboundWriteFailure = Nothing,
          abiOutboundWriteFailure = Just 2,
          abiAcceptFailure = Nothing, abiSDUSize = LargeSDU
        }
    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config
    script =
      DiffusionScript
        (SimArgs 1 20 policy maxBound Nothing)
        (singletonTimedScript $
           Map.fromList
             [ (("test2", DNS.A), Left [ (read "810b:4c8a:b3b5:741:8c0c:b437:64cf:1bd9", 300)
                                       , (read "254.167.216.215", 300)
                                       , (read "27.173.29.254", 300)
                                       , (read "61.238.34.238", 300)
                                       , (read "acda:b62d:6d7d:50f7:27b6:7e34:2dc6:ee3d", 300)
                                       ])
             , (("test3", DNS.A), Left [ (read "903e:61bc:8b2f:d98f:b16e:5471:c83d:4430", 300)
                                       , (read "19.40.90.161", 300)
                                       ])
             ])
        [(NodeArgs
            16
            InitiatorAndResponderDiffusionMode
            Map.empty
            PraosMode
            (Script (UseBootstrapPeers [RelayAccessDomain "bootstrap" 0] :| []))
            (TestAddress (IPAddr (read "0.0.1.236") 65_527))
            PeerSharingDisabled
            [ (2,2,Map.fromList [ (RelayAccessDomain "test2" 15,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                , (RelayAccessDomain "test3" 4,LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])
            ]
            (Script (LedgerPools [] :| []))
            (PeerSelectionTargets
                { targetNumberOfRootPeers = 6,
                  targetNumberOfKnownPeers = 7,
                  targetNumberOfEstablishedPeers = 7,
                  targetNumberOfActivePeers = 6,

                  targetNumberOfKnownBigLedgerPeers = 0,
                  targetNumberOfEstablishedBigLedgerPeers = 0,
                  targetNumberOfActiveBigLedgerPeers = 0
                }
            , nullPeerSelectionTargets)
            (Script (DNSTimeout {getDNSTimeout = 0.406} :| [ DNSTimeout {getDNSTimeout = 0.11}
                                                           , DNSTimeout {getDNSTimeout = 0.333}
                                                           , DNSTimeout {getDNSTimeout = 0.352}
                                                           , DNSTimeout {getDNSTimeout = 0.123}
                                                           , DNSTimeout {getDNSTimeout = 0.12}
                                                           , DNSTimeout {getDNSTimeout = 0.23}
                                                           , DNSTimeout {getDNSTimeout = 0.311}
                                                           , DNSTimeout {getDNSTimeout = 0.37}
                                                           , DNSTimeout {getDNSTimeout = 0.153}
                                                           , DNSTimeout {getDNSTimeout = 0.328}
                                                           , DNSTimeout {getDNSTimeout = 0.239}
                                                           , DNSTimeout {getDNSTimeout = 0.261}
                                                           , DNSTimeout {getDNSTimeout = 0.15}
                                                           , DNSTimeout {getDNSTimeout = 0.26}
                                                           , DNSTimeout {getDNSTimeout = 0.37}
                                                           , DNSTimeout {getDNSTimeout = 0.28}
                                                           ]))
            (Script (DNSLookupDelay {getDNSLookupDelay = 0.124} :| [ DNSLookupDelay {getDNSLookupDelay = 0.11}
                                                                   , DNSLookupDelay {getDNSLookupDelay = 0.129}
                                                                   , DNSLookupDelay {getDNSLookupDelay = 0.066}
                                                                   , DNSLookupDelay {getDNSLookupDelay = 0.125}
                                                                   , DNSLookupDelay {getDNSLookupDelay = 0.046}
                                                                   , DNSLookupDelay {getDNSLookupDelay = 0.135}
                                                                   , DNSLookupDelay {getDNSLookupDelay = 0.05}
                                                                   , DNSLookupDelay {getDNSLookupDelay = 0.039}
                                                                   ]))
            Nothing
            False
            (Script (PraosFetchMode FetchModeDeadline :| []))
            []
            noImpairment
            config
            , [ JoinNetwork 6.710_144_927_536
              , Kill 7.454_545_454_545
              , JoinNetwork 10.763_157_894_736
              , Reconfigure 0.415_384_615_384 [(1,1,Map.empty)
              , (1,1,Map.empty)]
              , Reconfigure 15.550_561_797_752 [(1,1,Map.empty)
              , (1,1,Map.fromList [(RelayAccessDomain "test2" 15,LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]
              , Reconfigure 82.857_142_857_14 []
              ])
        ]


-- | Verify that some connect failures are fatal.
--
prop_connect_failure :: AbsIOError -> Property
prop_connect_failure (AbsIOError ioerr) =
  testWithIOSim
    (\trace _ ->
       let -- events generated by `nodeAddr`
           events :: Events DiffusionTestTrace
           events = Signal.eventsFromList
                  . map (\(WithTime t b) -> (t, b))
                  . Trace.toList
                  . fmap (\(WithTime t (WithName _ b)) -> WithTime t b)
                  . Trace.filter (\(WithTime _ (WithName name _)) -> name == nodeAddr)
                  . withTimeNameTraceEvents
                     @DiffusionTestTrace
                     @NtNAddr
                  . Trace.take noEvents
                  $ trace
           evs = eventsToList (selectDiffusionSimulationTrace events)
       in  counterexample (Trace.ppTrace show (ppSimEvent 0 0 0) . Trace.take noEvents $ trace)
         . counterexample (show evs)
         . -- verify that the node was not killed by the `IOError`
           all (\case
                   TrErrored {} -> False
                   _            -> True)
         . map snd
         $ evs
    ) noEvents absInfo script
  where
    noEvents = 5000
    absInfo =
      AbsBearerInfo
        { abiConnectionDelay = SmallDelay,
          abiInboundAttenuation = NoAttenuation NormalSpeed,
          abiOutboundAttenuation = ErrorInterval NormalSpeed (Time 0) 1000 ioerr,
          abiInboundWriteFailure = Nothing,
          abiOutboundWriteFailure = Nothing,
          abiAcceptFailure = Nothing, abiSDUSize = LargeSDU
        }

    nodeIP   = read "10.0.0.0"
    nodePort = 1
    nodeAddr = TestAddress (IPAddr nodeIP nodePort)

    relayIP   = read "10.0.0.1"
    relayPort = 1

    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config

    script =
      DiffusionScript
        (SimArgs 1 20 policy maxBound Nothing)
        (singletonTimedScript Map.empty)
        [ (NodeArgs {
            naSeed = 0,
            naDiffusionMode = InitiatorAndResponderDiffusionMode,
            naPublicRoots = Map.empty,
            naConsensusMode = PraosMode,
            naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
            naAddr = TestAddress (IPAddr nodeIP nodePort),
            naPeerSharing = PeerSharingDisabled,
            naLocalRootPeers = [(1,1,Map.fromList [(RelayAccessAddress relayIP relayPort,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])],
            naLedgerPeers = Script (LedgerPools [] :| []),
            naPeerTargets = (PeerSelectionTargets
              { targetNumberOfRootPeers = 1,
                targetNumberOfKnownPeers = 1,
                targetNumberOfEstablishedPeers = 1,
                targetNumberOfActivePeers = 1,

                targetNumberOfKnownBigLedgerPeers = 0,
                targetNumberOfEstablishedBigLedgerPeers = 0,
                targetNumberOfActiveBigLedgerPeers = 0
              }, nullPeerSelectionTargets),
            naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 0} :| []),
            naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []),
            naChainSyncExitOnBlockNo = Nothing,
            naChainSyncEarlyExit = False,
            naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
            naTxs = [],
            naTxImpairment = noImpairment,
            naTxSubmissionConfig = config
          }
          , [JoinNetwork 10]
          ),
          (NodeArgs {
            naSeed = 0,
            naDiffusionMode = InitiatorAndResponderDiffusionMode,
            naPublicRoots = Map.empty,
            naConsensusMode = PraosMode,
            naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
            naAddr = TestAddress (IPAddr relayIP relayPort),
            naPeerSharing = PeerSharingDisabled,
            naLocalRootPeers = [],
            naLedgerPeers = Script (LedgerPools [] :| []),
            naPeerTargets = (PeerSelectionTargets
              { targetNumberOfRootPeers = 0,
                targetNumberOfKnownPeers = 0,
                targetNumberOfEstablishedPeers = 0,
                targetNumberOfActivePeers = 0,

                targetNumberOfKnownBigLedgerPeers = 0,
                targetNumberOfEstablishedBigLedgerPeers = 0,
                targetNumberOfActiveBigLedgerPeers = 0
              }, nullPeerSelectionTargets),
            naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 0} :| []),
            naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []),
            naChainSyncExitOnBlockNo = Nothing,
            naChainSyncEarlyExit = False,
            naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
            naTxs = [],
            naTxImpairment = noImpairment,
            naTxSubmissionConfig = config
          }
          , [JoinNetwork 0]
          )
        ]


-- | Verify that some connect failures are fatal.
--
prop_accept_failure :: AbsIOError -> Property
prop_accept_failure (AbsIOError ioerr) =
  label (if isFatalAccept ioerr then "fatal IOError" else "non-fatal IOError") $
  testWithIOSim
    (\trace _ ->
       let -- events generated by `nodeAddr`
           events :: Events DiffusionTestTrace
           events = Signal.eventsFromList
                  . map (\(WithTime t b) -> (t, b))
                  . Trace.toList
                  . fmap (\(WithTime t (WithName _ b)) -> WithTime t b)
                  . Trace.filter (\(WithTime _ (WithName name _)) -> name == relayAddr)
                  . withTimeNameTraceEvents
                     @DiffusionTestTrace
                     @NtNAddr
                  . Trace.take noEvents
                  $ trace
           evs = eventsToList (selectDiffusionSimulationTrace events)
       in  -- counterexample (Trace.ppTrace show (ppSimEvent 0 0 0) . Trace.take noEvents $ trace)
           counterexample (show evs)
         . (if isFatalAccept ioerr
           then -- verify that the node was killed by the right exception
                counterexample ("fatal exception " ++ displayException ioerr ++ " not propagated")
              . any (\case
                      TrErrored e | Just e' <- fromException e
                                  , e' == ioerr
                                  -> True
                      _           -> False)
           else -- verify that the node was not killed by the `ioerr` exception
                counterexample ("non-fatal exception " ++ displayException ioerr ++ " propagated")
              . all (\case
                      TrErrored {} -> False
                      _            -> True)
           )
         . map snd
         $ evs
    ) noEvents absInfo script
  where
    -- only ECONNABORTED errors are not fatal
    isFatalAccept :: IOError -> Bool
    isFatalAccept = not . Server.isECONNABORTED

    noEvents = short_trace
    absInfo =
      AbsBearerInfo
        { abiConnectionDelay = SmallDelay,
          abiInboundAttenuation = NoAttenuation NormalSpeed,
          abiOutboundAttenuation = NoAttenuation NormalSpeed,
          abiInboundWriteFailure = Nothing,
          abiOutboundWriteFailure = Nothing,
          abiAcceptFailure = Just (SmallDelay, ioerr),
          abiSDUSize = LargeSDU
        }

    nodeIP   = read "10.0.0.0"
    nodePort = 1

    relayIP   = read "10.0.0.1"
    relayPort = 1
    relayAddr = TestAddress (IPAddr relayIP relayPort)

    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config

    script =
      DiffusionScript
        (SimArgs 1 20 policy maxBound Nothing)
        (singletonTimedScript Map.empty)
        [ (NodeArgs {
            naSeed = 0,
            naDiffusionMode = InitiatorAndResponderDiffusionMode,
            naPublicRoots = Map.empty,
            naConsensusMode = PraosMode,
            naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
            naAddr = TestAddress (IPAddr nodeIP nodePort),
            naPeerSharing = PeerSharingDisabled,
            naLocalRootPeers = [(1,1,Map.fromList [(RelayAccessAddress relayIP relayPort,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])],
            naLedgerPeers = Script (LedgerPools [] :| []),
            naPeerTargets = (PeerSelectionTargets
              { targetNumberOfRootPeers = 1,
                targetNumberOfKnownPeers = 1,
                targetNumberOfEstablishedPeers = 1,
                targetNumberOfActivePeers = 1,

                targetNumberOfKnownBigLedgerPeers = 0,
                targetNumberOfEstablishedBigLedgerPeers = 0,
                targetNumberOfActiveBigLedgerPeers = 0
            }, nullPeerSelectionTargets),
            naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 0} :| []),
            naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []),
            naChainSyncExitOnBlockNo = Nothing,
            naChainSyncEarlyExit = False,
            naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
            naTxs = [],
            naTxImpairment = noImpairment,
            naTxSubmissionConfig = config
          }
          , [JoinNetwork 10]
          ),
          (NodeArgs {
            naSeed = 0,
            naDiffusionMode = InitiatorAndResponderDiffusionMode,
            naPublicRoots = Map.empty,
            naConsensusMode = PraosMode,
            naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
            naAddr = TestAddress (IPAddr relayIP relayPort),
            naPeerSharing = PeerSharingDisabled,
            naLocalRootPeers = [],
            naLedgerPeers = Script (LedgerPools [] :| []),
            naPeerTargets = (PeerSelectionTargets
              { targetNumberOfRootPeers = 0,
                targetNumberOfKnownPeers = 0,
                targetNumberOfEstablishedPeers = 0,
                targetNumberOfActivePeers = 0,

                targetNumberOfKnownBigLedgerPeers = 0,
                targetNumberOfEstablishedBigLedgerPeers = 0,
                targetNumberOfActiveBigLedgerPeers = 0
              }, nullPeerSelectionTargets),
            naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 0} :| []),
            naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []),
            naChainSyncExitOnBlockNo = Nothing,
            naChainSyncEarlyExit = False,
            naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
            naTxs = [],
            naTxImpairment = noImpairment,
            naTxSubmissionConfig = config
          }
          , [JoinNetwork 0]
          )
        ]


-- | A variant of
-- 'Test.Ouroboros.Network.PeerSelection.prop_governor_target_established_public'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
-- We do not need separate above and below variants of this property since it
-- is not possible to exceed the target.
--
prop_diffusion_target_established_public :: forall r.
                                            SimTrace r
                                         -> Int
                                         -> Property
prop_diffusion_target_established_public ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_established_public ev
        )
      <$> events
  where
    verify_target_established_public :: Events DiffusionTestTrace
                                     -> Property
    verify_target_established_public events =
      let govPublicRootPeersSig :: Signal (Set NtNAddr)
          govPublicRootPeersSig =
            selectDiffusionPeerSelectionState
              (PublicRootPeers.toSet Cardano.ExtraPeers.toSet . Governor.publicRootPeers)
              events

          govEstablishedPeersSig :: Signal (Set NtNAddr)
          govEstablishedPeersSig =
            selectDiffusionPeerSelectionState
              (EstablishedPeers.toSet . Governor.establishedPeers)
              events

          govInProgressPromoteColdSig :: Signal (Set NtNAddr)
          govInProgressPromoteColdSig =
            selectDiffusionPeerSelectionState
              Governor.inProgressPromoteCold
              events

          publicInEstablished :: Signal Bool
          publicInEstablished =
            (\publicPeers established inProgressPromoteCold ->
              Set.size
              (publicPeers `Set.intersection`
                (established `Set.union` inProgressPromoteCold))
                > 0
            ) <$> govPublicRootPeersSig
              <*> govEstablishedPeersSig
              <*> govInProgressPromoteColdSig

          meaning :: Bool -> String
          meaning False = "No PublicPeers in Established Set"
          meaning True  = "PublicPeers in Established Set"

          valuesList :: [String]
          valuesList = map (meaning . snd)
                     . Signal.eventsToList
                     . Signal.toChangeEvents
                     $ publicInEstablished

       in checkCoverage
        $ coverTable "established public peers"
                     [("PublicPeers in Established Set", 1)]
        $ tabulate "established public peers" valuesList
          True

prop_diffusion_target_established_public_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_established_public_iosimpor
  = testWithIOSimPOR prop_diffusion_target_established_public short_trace

prop_diffusion_target_established_public_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_established_public_iosim
  = testWithIOSim prop_diffusion_target_established_public long_trace

-- | A variant of
-- 'Test.Ouroboros.Network.PeerSelection.prop_governor_target_active_public'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
prop_diffusion_target_active_public :: forall r.
                                       SimTrace r
                                    -> Int
                                    -> Property
prop_diffusion_target_active_public ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_active_public ev
        )
      <$> events
  where
    verify_target_active_public :: Events DiffusionTestTrace
                                -> Property
    verify_target_active_public events =
        let govPublicRootPeersSig :: Signal (Set NtNAddr)
            govPublicRootPeersSig =
              selectDiffusionPeerSelectionState
                (PublicRootPeers.toSet Cardano.ExtraPeers.toSet . Governor.publicRootPeers)
                events

            govActivePeersSig :: Signal (Set NtNAddr)
            govActivePeersSig =
              selectDiffusionPeerSelectionState Governor.activePeers
                                                events

            publicInActive :: Signal Bool
            publicInActive =
              (\publicPeers active ->
                Set.size
                (publicPeers `Set.intersection` active)
                  > 0
              ) <$> govPublicRootPeersSig
                <*> govActivePeersSig

            meaning :: Bool -> String
            meaning False = "No PublicPeers in Active Set"
            meaning True  = "PublicPeers in Active Set"

            valuesList :: [String]
            valuesList = map (meaning . snd)
                       . Signal.eventsToList
                       . Signal.toChangeEvents
                       $ publicInActive

         in checkCoverage
          $ coverTable "active public peers"
                       [("PublicPeers in Active Set", 1)]
          $ tabulate "active public peers" valuesList
            True

prop_diffusion_target_active_public_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_public_iosimpor
  = testWithIOSimPOR prop_diffusion_target_active_public short_trace

prop_diffusion_target_active_public_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_public_iosim
  = testWithIOSim prop_diffusion_target_active_public long_trace


-- | This test checks the percentage of local root peers that, at some point,
-- become active.
--
prop_diffusion_target_active_local :: forall r.
                                      SimTrace r
                                   -> Int
                                   -> Property
prop_diffusion_target_active_local ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_active_local ev
        )
      <$> events
  where
    verify_target_active_local :: Events DiffusionTestTrace
                               -> Property
    verify_target_active_local events =
        let govLocalRootPeersSig :: Signal (Set NtNAddr)
            govLocalRootPeersSig =
              selectDiffusionPeerSelectionState
                (LocalRootPeers.keysSet . Governor.localRootPeers)
                events

            govActivePeersSig :: Signal (Set NtNAddr)
            govActivePeersSig =
              selectDiffusionPeerSelectionState Governor.activePeers
              events

            localInActive :: Signal Bool
            localInActive =
              (\localPeers active ->
                Set.size
                (localPeers `Set.intersection` active)
                  > 0
              ) <$> govLocalRootPeersSig
                <*> govActivePeersSig

            meaning :: Bool -> String
            meaning False = "No LocalPeers in Active Set"
            meaning True  = "LocalPeers in Active Set"

            valuesList :: [String]
            valuesList = map (meaning . snd)
                       . Signal.eventsToList
                       . Signal.toChangeEvents
                       $ localInActive

         in checkCoverage
          $ coverTable "active local peers"
                       [("LocalPeers in Active Set", 1)]
          $ tabulate "active local peers" valuesList
            True

prop_diffusion_target_active_local_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_local_iosimpor
  = testWithIOSimPOR prop_diffusion_target_active_local short_trace

prop_diffusion_target_active_local_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_local_iosim
  = testWithIOSim prop_diffusion_target_active_local long_trace


-- | This test checks that there's at least one root or local root peers in the
-- active set.  This is a statistical tests which is not enforced.
--
-- This test is somewhat similar to `prop_governor_target_active_public`,
-- however that test enforces network level timeouts.
--
prop_diffusion_target_active_root :: forall r.
                                     SimTrace r
                                  -> Int
                                  -> Property
prop_diffusion_target_active_root ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

    in  conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_active_root ev
        )
      <$> events
  where
    verify_target_active_root :: Events DiffusionTestTrace
                              -> Property
    verify_target_active_root events =
        let govLocalRootPeersSig :: Signal (Set NtNAddr)
            govLocalRootPeersSig =
              selectDiffusionPeerSelectionState
                (LocalRootPeers.keysSet . Governor.localRootPeers) events

            govPublicRootPeersSig :: Signal (Set NtNAddr)
            govPublicRootPeersSig =
              selectDiffusionPeerSelectionState
                (PublicRootPeers.toSet Cardano.ExtraPeers.toSet . Governor.publicRootPeers) events

            govRootPeersSig :: Signal (Set NtNAddr)
            govRootPeersSig = Set.union <$> govLocalRootPeersSig
                                        <*> govPublicRootPeersSig

            govActivePeersSig :: Signal (Set NtNAddr)
            govActivePeersSig =
              selectDiffusionPeerSelectionState Governor.activePeers events

            rootInActive :: Signal Bool
            rootInActive =
              (\rootPeers active ->
                Set.size
                (rootPeers `Set.intersection` active)
                  > 0
              ) <$> govRootPeersSig
                <*> govActivePeersSig

            meaning :: Bool -> String
            meaning False = "No Root Peers in Active Set"
            meaning True  = "Root Peers in Active Set"

            valuesList :: [String]
            valuesList = map (meaning . snd)
                       . Signal.eventsToList
                       . Signal.toChangeEvents
                       $ rootInActive

         in checkCoverage
          $ coverTable "active root peers"
                       [("Root Peers in Active Set", 1)]
          $ tabulate "active root peers" valuesList
            True

prop_diffusion_target_active_root_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_root_iosimpor
  = testWithIOSimPOR prop_diffusion_target_active_root short_trace

prop_diffusion_target_active_root_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_root_iosim
  = testWithIOSim prop_diffusion_target_active_root long_trace


-- | This test checks the percentage of public root peers that, at some point,
-- become active, when using the 'HotDiffusionScript' generator.
--
prop_hot_diffusion_target_active_public :: NonFailingAbsBearerInfo
                                        -> HotDiffusionScript
                                        -> Property
prop_hot_diffusion_target_active_public defaultBearerInfo (HotDiffusionScript sa dns hds) =
  testWithIOSim prop_diffusion_target_active_public long_trace (unNFBI defaultBearerInfo) (DiffusionScript sa dns hds)

-- | This test checks the percentage of local root peers that, at some point,
-- become active, when using the 'HotDiffusionScript' generator.
--
prop_hot_diffusion_target_active_local :: NonFailingAbsBearerInfo
                                       -> HotDiffusionScript
                                       -> Property
prop_hot_diffusion_target_active_local defaultBearerInfo (HotDiffusionScript sa dns hds) =
  testWithIOSim prop_diffusion_target_active_local long_trace (unNFBI defaultBearerInfo) (DiffusionScript sa dns hds)

-- | This test checks the percentage of root peers that, at some point,
-- become active, when using the 'HotDiffusionScript' generator.
--
prop_hot_diffusion_target_active_root :: NonFailingAbsBearerInfo
                                      -> HotDiffusionScript
                                      -> Property
prop_hot_diffusion_target_active_root defaultBearerInfo (HotDiffusionScript sa dns hds) =
  testWithIOSim prop_diffusion_target_active_root long_trace (unNFBI defaultBearerInfo) (DiffusionScript sa dns hds)

-- | A variant of
-- 'Test.Ouroboros.Network.PeerSelection.prop_governor_target_established_local'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
-- We do not need separate above and below variants of this property since it
-- is not possible to exceed the target.
--
prop_diffusion_target_established_local :: forall r.
                                           SimTrace r
                                        -> Int
                                        -> Property
prop_diffusion_target_established_local ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

    in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_established_local ev
        )
      <$> events

  where
    verify_target_established_local :: Events DiffusionTestTrace
                                    -> Property
    verify_target_established_local events  =
      let govLocalRootPeersSig :: Signal (LocalRootPeers.LocalRootPeers PeerTrustable NtNAddr)
          govLocalRootPeersSig =
            selectDiffusionPeerSelectionState Governor.localRootPeers events

          govInProgressPromoteColdSig :: Signal (Set NtNAddr)
          govInProgressPromoteColdSig =
            selectDiffusionPeerSelectionState
              Governor.inProgressPromoteCold
              events

          govEstablishedPeersSig :: Signal (Set NtNAddr)
          govEstablishedPeersSig =
            selectDiffusionPeerSelectionState
              (EstablishedPeers.toSet . Governor.establishedPeers)
              events

          govEstablishedFailuresSig :: Signal (Set NtNAddr)
          govEstablishedFailuresSig = holdUntilNextWakeup govAnythingSig $
              Signal.keyedLinger
                162 -- 5 * 2^5 + fuzz(-2,2)
                -- arm `Nothing` from the underlying signal with an empty set,
                -- we don't want to reset the lingered state too soon.
                (Just . fromMaybe Set.empty)
            . Signal.fromEvents
            . Signal.selectEvents
                (\case TracePromoteColdFailed _ _ peer _ _ _ ->
                         Just (Set.singleton peer)
                       TracePromoteColdBigLedgerPeerFailed _ _ peer _ _ _ ->
                         Just (Set.singleton peer)
                       TraceDemoteBigLedgerPeersAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           failures =
                             Map.keysSet status
                       TraceDemoteAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           failures =
                             Map.keysSet status
                       TraceDemoteLocalAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           failures =
                             Map.keysSet status
                       _ -> Nothing
                )
            . selectDiffusionPeerSelectionEvents
            $ events

          govAnythingSig :: Signal (Maybe ())
          govAnythingSig =
              Signal.fromEvents
            . void
            . selectDiffusionPeerSelectionEvents
            $ events

          govUseBootstrapPeersSig :: Signal Bool
          govUseBootstrapPeersSig =
            selectDiffusionPeerSelectionState
              (\psState ->
                 let bpf = Cardano.ExtraState.bootstrapPeersFlag $ Governor.extraState psState
                     lsj = Cardano.ExtraState.ledgerStateJudgement $ Governor.extraState psState
                  in case (bpf, lsj) of
                    (UseBootstrapPeers{}, TooOld) -> True
                    _otherwise                    -> False
              )
              events

          promotionOpportunities :: Signal (Set NtNAddr)
          promotionOpportunities =
            (\local established recentFailures inProgressPromoteCold useBootstrapPeers ->
                Set.unions
                  [opportunity
                  | let local' =
                          if useBootstrapPeers
                            then LocalRootPeers.clampToTrustable local
                            else local
                  , (_, WarmValency warmTarget, group) <- LocalRootPeers.toGroupSets local'
                  , let opportunity
                          |   Set.size (Set.intersection
                                          group established)
                            + Set.size (Set.intersection
                                          inProgressPromoteCold group)
                            >= warmTarget
                          = Set.empty
                          | otherwise = group
                  ]
                  Set.\\ Set.unions [established, recentFailures, inProgressPromoteCold]
            ) <$> govLocalRootPeersSig
              <*> govEstablishedPeersSig
              <*> govEstablishedFailuresSig
              <*> govInProgressPromoteColdSig
              <*> govUseBootstrapPeersSig

          promotionOpportunitiesIgnoredTooLong :: Signal (Set NtNAddr)
          promotionOpportunitiesIgnoredTooLong =
            Signal.keyedTimeout
              1
              id
              promotionOpportunities

       in
          -- counterexample
          --   (List.intercalate "\n"
          --     (map (show . uncurry WithTime) $ eventsToList events))
          counterexample
            ("\nSignal key: (local root peers, est. local peers, in progress promotions, " ++
             "recent failures, opportunities, ignored too long)\n"
            )
        $ signalProperty 20 show
              (\(_,_,_,_,_, tooLong) -> Set.null tooLong)
              ((,,,,,) <$> (LocalRootPeers.toGroupSets <$> govLocalRootPeersSig)
                       <*> govEstablishedPeersSig
                       <*> govInProgressPromoteColdSig
                       <*> govEstablishedFailuresSig
                       <*> promotionOpportunities
                       <*> promotionOpportunitiesIgnoredTooLong
              )


prop_diffusion_target_established_local_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_established_local_iosimpor
  = testWithIOSimPOR prop_diffusion_target_established_local short_trace

prop_diffusion_target_established_local_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_established_local_iosim
  = testWithIOSim prop_diffusion_target_established_local long_trace

-- | Avoid connecting to root peers with inbound provenance and without inbound
-- connection.
--
prop_diffusion_never_connect_peer_behind_firewall
  :: forall r.
     SimTrace r
  -> Int
  -> Property
prop_diffusion_never_connect_peer_behind_firewall ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) ->
                         WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

    in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_established_local ev
        )
      <$> events

  where
    verify_target_established_local :: Events DiffusionTestTrace
                                    -> Property
    verify_target_established_local events  =
      let govLocalRootPeersSig
            :: Signal (LocalRootPeers.LocalRootPeers PeerTrustable NtNAddr)
          govLocalRootPeersSig =
            selectDiffusionPeerSelectionState Governor.localRootPeers events

          govUnreachablePeersSig :: Signal (Set NtNAddr)
          govUnreachablePeersSig =
            (\local ->
               let
                 unreachablePeers =
                   Map.keysSet
                     $ Map.filter (\peers ->
                                     case localProvenance peers of
                                       Outbound -> False
                                       Inbound  -> True
                                  )
                     $ LocalRootPeers.toMap local
               in
                 unreachablePeers
            ) <$> govLocalRootPeersSig

          -- all connections which triggered `TrConnectionNotFound Inbound`
          govNotFoundInboundConnSig :: Signal (Set NtNAddr)
          govNotFoundInboundConnSig =
              Signal.keyedLinger
                180 -- 3 minutes
                (Just . fromMaybe Set.empty)
            . Signal.fromEvents
            . Signal.selectEvents
                (\case
                  DiffusionConnectionManagerTrace
                    -- initiated by remote
                    (CM.TrConnectionNotFound Inbound peer) ->
                      Just (Set.singleton peer)
                  _other -> Nothing
                )
            $ events

      in counterexample
           "\nSignal key: (local root peers, unreachables, inbounds" $
        signalProperty 100 show
          (\(_,unreachables,inbounds) -> unreachables `Set.disjoint` inbounds)
          ((,,) <$> govLocalRootPeersSig
                <*> govUnreachablePeersSig
                <*> govNotFoundInboundConnSig)

prop_diffusion_never_connect_peer_behind_firewall_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_never_connect_peer_behind_firewall_iosimpor
  = testWithIOSimPOR prop_diffusion_never_connect_peer_behind_firewall short_trace

prop_diffusion_never_connect_peer_behind_firewall_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_never_connect_peer_behind_firewall_iosim
  = testWithIOSim prop_diffusion_never_connect_peer_behind_firewall long_trace

-- | A variant of
-- 'Test.Ouroboros.Network.PeerSelection.prop_governor_target_active_below'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
prop_diffusion_target_active_below :: forall r.
                                      SimTrace r
                                   -> Int
                                   -> Property
prop_diffusion_target_active_below ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_active_below ev
        )
      <$> events

  where
    verify_target_active_below :: Events DiffusionTestTrace
                               -> Property
    verify_target_active_below events =
      let govLocalRootPeersSig :: Signal (LocalRootPeers.LocalRootPeers PeerTrustable NtNAddr)
          govLocalRootPeersSig =
            selectDiffusionPeerSelectionState Governor.localRootPeers events

          govActiveTargetsSig :: Signal Int
          govActiveTargetsSig =
            selectDiffusionPeerSelectionState
              (targetNumberOfActivePeers . Governor.targets)
              events

          govInProgressDemoteToColdSig :: Signal (Set NtNAddr)
          govInProgressDemoteToColdSig =
            selectDiffusionPeerSelectionState
              Governor.inProgressDemoteToCold
              events

          govEstablishedPeersSig :: Signal (Set NtNAddr)
          govEstablishedPeersSig =
            selectDiffusionPeerSelectionState
              (dropBigLedgerPeers $
                 EstablishedPeers.toSet . Governor.establishedPeers)
              events

          govActivePeersSig :: Signal (Set NtNAddr)
          govActivePeersSig =
            selectDiffusionPeerSelectionState
              (dropBigLedgerPeers Governor.activePeers)
              events

          govActiveFailuresSig :: Signal (Set NtNAddr)
          govActiveFailuresSig = holdUntilNextWakeup govAnythingSig $
              Signal.keyedLinger
                162 -- 5 * 2^5 + fuzz(-2,2)
                -- arm `Nothing` from the underlying signal with an empty set,
                -- we don't want to reset the lingered state too soon.
                (Just . fromMaybe Set.empty)
            . Signal.fromEvents
            . Signal.selectEvents
                (\case TracePromoteWarmFailed _ _ peer _ ->
                         Just (Set.singleton peer)
                       TraceDemoteAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           failures = Map.keysSet status
                       TraceDemoteLocalAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           failures = Map.keysSet status
                       TracePromoteWarmBigLedgerPeerFailed _ _ peer _ ->
                         Just (Set.singleton peer)
                       TraceDemoteBigLedgerPeersAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise -> Just failures
                         where
                           failures = Map.keysSet status
                       _ -> Nothing
                )
            . selectDiffusionPeerSelectionEvents
            $ events

          govInProgressIneligibleSig :: Signal (Set NtNAddr)
          govInProgressIneligibleSig =
            selectDiffusionPeerSelectionState
            (uncurry Set.union . (    Governor.inProgressPromoteWarm
                                  &&& Governor.inProgressDemoteWarm))
            events

          govAnythingSig :: Signal (Maybe ())
          govAnythingSig =
              Signal.fromEvents
            . void
            . selectDiffusionPeerSelectionEvents
            $ events

          -- There are no opportunities if we're at or above target.
          --
          -- We define local root peers not to be promotion opportunities for
          -- the purpose of the general target of active peers.
          -- The local root peers have a separate target with a separate property.
          -- And we cannot count local peers since we can have corner cases where
          -- the only choices are local roots in a group that is already at target
          -- but the general target is still higher. In such situations we do not
          -- want to promote any, since we'd then be above target for the local
          -- root peer group.
          --
          promotionOpportunity target local established active recentFailures
                               inProgressDemoteToCold inProgressIneligible
            | Set.size active < target
            = established Set.\\ active
                          Set.\\ LocalRootPeers.keysSet local
                          Set.\\ recentFailures
                          Set.\\ inProgressDemoteToCold
                          Set.\\ inProgressIneligible

            | otherwise
            = Set.empty

          promotionOpportunities :: Signal (Set NtNAddr)
          promotionOpportunities =
            promotionOpportunity
              <$> govActiveTargetsSig
              <*> govLocalRootPeersSig
              <*> govEstablishedPeersSig
              <*> govActivePeersSig
              <*> govActiveFailuresSig
              <*> govInProgressDemoteToColdSig
              <*> govInProgressIneligibleSig

          promotionOpportunitiesIgnoredTooLong :: Signal (Set NtNAddr)
          promotionOpportunitiesIgnoredTooLong =
            Signal.keyedTimeout
              1 -- seconds
              id
              promotionOpportunities

       in
          -- counterexample
          --   (List.intercalate "\n" $ map (show . uncurry WithTime) $ Signal.eventsToList events) $
          counterexample
            ("\nSignal key: (local, established peers, active peers, " ++
             "recent failures, opportunities, is node running, ignored too long)") $
          signalProperty 20 show
            (\(_, _, _, _, _, toolong) -> Set.null toolong)
            ((,,,,,) <$> govLocalRootPeersSig
                 <*> govEstablishedPeersSig
                 <*> govActivePeersSig
                 <*> govActiveFailuresSig
                 <*> govInProgressIneligibleSig
                 <*> promotionOpportunitiesIgnoredTooLong
            )

prop_diffusion_target_active_below_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_below_iosimpor
  = testWithIOSimPOR prop_diffusion_target_active_below short_trace

prop_diffusion_target_active_below_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_below_iosim
  = testWithIOSim prop_diffusion_target_active_below long_trace


prop_diffusion_target_active_local_below :: forall r.
                                            SimTrace r
                                         -> Int
                                         -> Property
prop_diffusion_target_active_local_below ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_active_below ev
        )
      <$> events

  where
    verify_target_active_below :: Events DiffusionTestTrace
                               -> Property
    verify_target_active_below events =
      let govLocalRootPeersSig :: Signal (LocalRootPeers.LocalRootPeers PeerTrustable NtNAddr)
          govLocalRootPeersSig =
            selectDiffusionPeerSelectionState Governor.localRootPeers events

          govEstablishedPeersSig :: Signal (Set NtNAddr)
          govEstablishedPeersSig =
            selectDiffusionPeerSelectionState
              (EstablishedPeers.toSet . Governor.establishedPeers)
              events

          govActivePeersSig :: Signal (Set NtNAddr)
          govActivePeersSig =
            selectDiffusionPeerSelectionState Governor.activePeers events

          govInProgressIneligibleSig :: Signal (Set NtNAddr)
          govInProgressIneligibleSig =
            selectDiffusionPeerSelectionState
              (\psState -> Set.unions [ Governor.inProgressPromoteWarm psState
                                      , Governor.inProgressDemoteWarm psState
                                      , Governor.inProgressDemoteToCold psState
                                      ])
              events

          govAnythingSig :: Signal (Maybe ())
          govAnythingSig =
              Signal.fromEvents
            . void
            . selectDiffusionPeerSelectionEvents
            $ events

          govActiveFailuresSig :: Signal (Set NtNAddr)
          govActiveFailuresSig = holdUntilNextWakeup govAnythingSig $
              Signal.keyedLinger
                162 -- max $ 5*2^5 + fuzz(-2,2)
                -- arm `Nothing` from the underlying signal with an empty set,
                -- we don't want to reset the lingered state too soon.
                (Just . fromMaybe Set.empty)
            . Signal.fromEvents
            . Signal.selectEvents
                (\case TracePromoteWarmFailed _ _ peer _ ->
                         Just (Set.singleton peer)
                       TracePromoteWarmBigLedgerPeerFailed _ _ peer _  ->
                         Just (Set.singleton peer)
                       TraceDemoteAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           -- unlike in the governor case we take into account
                           -- all asynchronous demotions
                           failures = Map.keysSet status
                       TraceDemoteLocalAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           -- unlike in the governor case we take into account
                           -- all asynchronous demotions
                           failures = Map.keysSet status
                       TraceDemoteBigLedgerPeersAsynchronous status
                         | Set.null failures -> Nothing
                         | otherwise         -> Just failures
                         where
                           failures =
                             Map.keysSet status
                       _ -> Nothing
                )
            . selectDiffusionPeerSelectionEvents
            $ events

          govUseBootstrapPeersSig :: Signal Bool
          govUseBootstrapPeersSig =
            selectDiffusionPeerSelectionState
              (\psState ->
                 let bpf = Cardano.ExtraState.bootstrapPeersFlag $ Governor.extraState psState
                     lsj = Cardano.ExtraState.ledgerStateJudgement $ Governor.extraState psState
                  in case (bpf, lsj) of
                    (UseBootstrapPeers{}, TooOld) -> True
                    _otherwise                    -> False
              )
              events

          promotionOpportunities :: Signal (Set NtNAddr)
          promotionOpportunities =
            (\local established active recentFailures inProgressIneligible useBootstrapPeers ->
                Set.unions
                  [opportunity
                  | let local' =
                          if useBootstrapPeers
                            then LocalRootPeers.clampToTrustable local
                            else local
                  , (HotValency hotTarget, _, group) <- LocalRootPeers.toGroupSets local'
                  , let opportunity
                          | Set.size (Set.intersection
                                       group active)
                            >= hotTarget
                          = Set.empty
                          | otherwise = group `Set.intersection` established
                  ]
                  Set.\\ Set.unions [active, recentFailures, inProgressIneligible]
            ) <$> govLocalRootPeersSig
              <*> govEstablishedPeersSig
              <*> govActivePeersSig
              <*> govActiveFailuresSig
              <*> govInProgressIneligibleSig
              <*> govUseBootstrapPeersSig

          promotionOpportunitiesIgnoredTooLong :: Signal (Set NtNAddr)
          promotionOpportunitiesIgnoredTooLong =
            Signal.keyedTimeout
              1 -- seconds
              id
              promotionOpportunities

       in
          -- counterexample
          --   (List.intercalate "\n" $
          --     map (show . uncurry WithTime) $ Signal.eventsToList events) $
          counterexample
            ("\nSignal key: (local, established peers, active peers, " ++
             "recent failures, opportunities, ignored too long)") $
          signalProperty 20 show
            (\(_,_,_,_,_,toolong) -> Set.null toolong)
            ((,,,,,) <$> (LocalRootPeers.toGroupSets <$> govLocalRootPeersSig)
                      <*> govEstablishedPeersSig
                      <*> govActivePeersSig
                      <*> govActiveFailuresSig
                      <*> promotionOpportunities
                      <*> promotionOpportunitiesIgnoredTooLong)

prop_diffusion_target_active_local_below_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_local_below_iosimpor
  = testWithIOSimPOR prop_diffusion_target_active_local_below short_trace

prop_diffusion_target_active_local_below_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_local_below_iosim
  = testWithIOSim prop_diffusion_target_active_local_below very_long_trace


--_iosim
--
async_demotion_network_script :: DiffusionScript
async_demotion_network_script =
    DiffusionScript
      simArgs
      (singletonTimedScript Map.empty)
      [ ( common { naAddr                  = addr1,
                   naLocalRootPeers        = localRoots1,
                   naPeerTargets =
                     (Governor.nullPeerSelectionTargets {
                         targetNumberOfKnownPeers = 2,
                           targetNumberOfEstablishedPeers = 2,
                           targetNumberOfActivePeers = 2
                         }
                     , peerTargets)
                 }
        , [ JoinNetwork 0
            -- reconfigure the peer to trigger the outbound governor log
          , Reconfigure 240 localRoots1'
          ]
        )
      , ( common { naAddr           = addr2,
                   naLocalRootPeers = [(1,1, Map.fromList [(ra_addr1, LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])] }
        , [JoinNetwork 0, Kill 5, JoinNetwork 20]
        )
      , ( common { naAddr           = addr3,
                   naLocalRootPeers = [(1,1, Map.fromList [(ra_addr1, LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])] }
        , [JoinNetwork 0]
        )
      ]
  where
    addr1    = TestAddress (IPAddr (read "10.0.0.1") 3000)
    ra_addr1 = RelayAccessAddress (read "10.0.0.1") 3000
    localRoots1  = [(2,2, Map.fromList [(ra_addr2, LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                       ,(ra_addr3, LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]
    localRoots1' = [(2,2, Map.fromList [(ra_addr2, LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                       ,(ra_addr3, LocalRootConfig DoAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]

    addr2    = TestAddress (IPAddr (read "10.0.0.2") 3000)
    ra_addr2 = RelayAccessAddress (read "10.0.0.2") 3000

    addr3    = TestAddress (IPAddr (read "10.0.0.3") 3000)
    ra_addr3 = RelayAccessAddress (read "10.0.0.3") 3000

    config = defaultTxSubmissionConfigV2
    simArgs = SimArgs {
        saSlot               = secondsToDiffTime 1,
        saQuota              = 5,  -- 5% chance of producing a block
        saTxDecisionPolicy   = unsafeMkTxDecisionPolicy config,
        saTxOutboundVersion  = maxBound,
        saEgress             = Nothing
      }
    peerTargets = Governor.nullPeerSelectionTargets {
      targetNumberOfKnownPeers = 1,
      targetNumberOfEstablishedPeers = 1,
      targetNumberOfActivePeers =1 }

    common = NodeArgs {
        naSeed             = 10,
        naDiffusionMode    = InitiatorAndResponderDiffusionMode,
        naPublicRoots      = Map.empty,
        naConsensusMode    = PraosMode,
        naBootstrapPeers   = Script (UseBootstrapPeers [RelayAccessDomain "bootstrap" 0] :| []),
        naAddr             = undefined,
        naLocalRootPeers   = undefined,
        naLedgerPeers      = Script (LedgerPools [] :| []),
        naPeerTargets      = (peerTargets, peerTargets),
        naDNSTimeoutScript = singletonScript (DNSTimeout 3),
        naDNSLookupDelayScript
                           = singletonScript (DNSLookupDelay 0.2),
        naChainSyncExitOnBlockNo
                           = Nothing,
        naChainSyncEarlyExit
                           = False,
        naPeerSharing      = PeerSharingDisabled,
        naFetchModeScript  = singletonScript (PraosFetchMode FetchModeDeadline),
        naTxs              = [],
        naTxImpairment     = noImpairment,
        naTxSubmissionConfig = config
      }


-- | Data type designed for interpretation with `Signal.keyedUntil`.
--
data StartStop a =
    -- | start event
    Start (Set a)
    -- | stop event
  | Stop (Set a)
    -- | stop all
  | StopAll

-- | Show that outbound governor reacts to asynchronous demotions
--
prop_diffusion_async_demotions :: forall r.
                                  SimTrace r
                               -> Int
                               -> Property
prop_diffusion_async_demotions ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . traceFromList
               . fmap (\(t, tid, tl, te) -> SimEvent t tid tl te)
               . takeUntilEndofTurn traceNumber
               . traceEvents
               $ ioSimTrace

    in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
        in counterexample (unlines $ map (show . uncurry WithTime) evsList)
          $ classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_async_demotions ev
        )
      <$> events

  where
    verify_async_demotions :: Events DiffusionTestTrace -> Property
    verify_async_demotions events =

      let demotionOpportunities :: Signal (Set NtNAddr)
          demotionOpportunities =
              Signal.keyedUntil
                (\case Start a -> a
                       _       -> Set.empty)
                (\case Stop a  -> a
                       _       -> Set.empty)
                (\case StopAll -> True
                       _       -> False)
            . Signal.fromEventsWith (Start Set.empty)
            . Signal.selectEvents
                (\case
                  DiffusionPeerSelectionActionsTrace a ->
                    case a of
                      PeerStatusChanged (HotToCooling connId) ->
                          Just $ Start demotions
                        where
                          demotions = Set.singleton (remoteAddress connId)
                      PeerStatusChanged (WarmToCooling connId) ->
                          Just $ Start demotions
                        where
                          demotions = Set.singleton (remoteAddress connId)
                      _ -> Nothing

                  DiffusionPeerSelectionTrace a ->
                    case a of
                      TraceDemoteAsynchronous status ->
                          Just $ Stop failures
                        where
                          failures = Map.keysSet (Map.filter (\case
                                                                 (PeerCold, _   ) -> True
                                                                 (PeerCooling, _) -> True
                                                                 _                -> False
                                                             ) status)
                      TraceDemoteBigLedgerPeersAsynchronous status ->
                          Just $ Stop failures
                        where
                          failures = Map.keysSet (Map.filter (\case
                                                                 (PeerCold, _   ) -> True
                                                                 (PeerCooling, _) -> True
                                                                 _                -> False
                                                             ) status)
                      TraceDemoteLocalAsynchronous status ->
                          Just $ Stop failures
                        where
                          failures = Map.keysSet (Map.filter (\case
                                                                 (PeerCold, _   ) -> True
                                                                 (PeerCooling, _) -> True
                                                                 _                -> False
                                                             ) status)
                      TraceDemoteHotFailed _ _ peeraddr _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TraceDemoteWarmFailed _ _ peeraddr _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TracePromoteColdFailed _ _ peeraddr _ _ _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TracePromoteWarmFailed _ _ peeraddr _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TraceDemoteWarmDone _ _ peeraddr ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TracePromoteColdBigLedgerPeerFailed _ _ peeraddr _ _ _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TracePromoteWarmBigLedgerPeerFailed _ _ peeraddr _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TraceDemoteHotBigLedgerPeerFailed _ _ peeraddr _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TraceDemoteWarmBigLedgerPeerFailed _ _ peeraddr _ ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      TraceDemoteWarmBigLedgerPeerDone _ _ peeraddr ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton peeraddr
                      _ -> Nothing

                  DiffusionConnectionManagerTrace a ->
                    case a of
                      CM.TrConnectionCleanup connId ->
                          Just $ Stop failures
                        where
                          failures = Set.singleton (remoteAddress connId)
                      CM.TrShutdown ->
                          Just StopAll
                      _ -> Nothing

                  _ -> Nothing
                )
            $ events

          demotionOpportunitiesTooLong :: Signal (Set NtNAddr)
          demotionOpportunitiesTooLong =
              Signal.keyedTimeout 10 id demotionOpportunities

      in signalProperty
            20 show Set.null
            demotionOpportunitiesTooLong

prop_diffusion_async_demotions_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_async_demotions_iosimpor
  = testWithIOSimPOR prop_diffusion_async_demotions short_trace

prop_diffusion_async_demotions_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_async_demotions_iosim
  = testWithIOSim prop_diffusion_async_demotions long_trace


unit_diffusion_async_demotions :: Property
unit_diffusion_async_demotions =
    testWithIOSim
      prop_diffusion_async_demotions
      long_trace
      absNoAttenuation
      async_demotion_network_script


-- | A variant of
-- 'Test.Ouroboros.Network.PeerSelection.prop_governor_target_active_local_above'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
prop_diffusion_target_active_local_above :: forall r.
                                            SimTrace r
                                         -> Int
                                         -> Property
prop_diffusion_target_active_local_above ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events = Trace.toList
               .fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = eventsToList ev
            lastTime = fst
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_target_active_above ev
        )
      <$> events

  where
    verify_target_active_above :: Events DiffusionTestTrace
                               -> Property
    verify_target_active_above events =
      let govLocalRootPeersSig :: Signal (LocalRootPeers.LocalRootPeers PeerTrustable NtNAddr)
          govLocalRootPeersSig =
            selectDiffusionPeerSelectionState Governor.localRootPeers events

          govActivePeersSig :: Signal (Set NtNAddr)
          govActivePeersSig =
            selectDiffusionPeerSelectionState Governor.activePeers events

          govActiveBigPeersSig :: Signal (Set NtNAddr)
          govActiveBigPeersSig =
            selectDiffusionPeerSelectionState (dropBigLedgerPeers Governor.activePeers) events

          govInProgressIneligibleSig :: Signal (Set NtNAddr)
          govInProgressIneligibleSig =
            selectDiffusionPeerSelectionState
            (uncurry Set.union . (    Governor.inProgressDemoteToCold
                                  &&& Governor.inProgressDemoteHot))
            events

          demotionOpportunities :: Signal (Set NtNAddr)
          demotionOpportunities =
            (\local active bigActive inProgressIneligible ->
              Set.unions
                [opportunity
                | (HotValency hotTarget, _, group) <- LocalRootPeers.toGroupSets local
                , let groupActive = group `Set.intersection` active
                      opportunity
                        | Set.size groupActive <= hotTarget = Set.empty
                        | otherwise = groupActive
                ] Set.\\ Set.union inProgressIneligible bigActive
            ) <$> govLocalRootPeersSig
              <*> govActivePeersSig
              <*> govActiveBigPeersSig
              <*> govInProgressIneligibleSig

          demotionOpportunitiesIgnoredTooLong :: Signal (Set NtNAddr)
          demotionOpportunitiesIgnoredTooLong =
            Signal.keyedTimeout
              1 -- seconds
              id
              demotionOpportunities

       in
         -- counterexample (List.intercalate "\n" $ map (show . uncurry WithTime) $ Signal.eventsToList events) $
         counterexample
            ("\nSignal key: (local peers, active peers, " ++
             "demotion opportunities, ignored too long)") $
          signalProperty 20 show
            (\(_,_,_,toolong) -> Set.null toolong)
            ((,,,) <$> (LocalRootPeers.toGroupSets <$> govLocalRootPeersSig)
                    <*> govActivePeersSig
                    <*> demotionOpportunities
                    <*> demotionOpportunitiesIgnoredTooLong)

prop_diffusion_target_active_local_above_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_local_above_iosimpor
  = testWithIOSimPOR prop_diffusion_target_active_local_above short_trace

prop_diffusion_target_active_local_above_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_target_active_local_above_iosim
  = testWithIOSim prop_diffusion_target_active_local_above long_trace


-- | A variant of ouroboros-network-framework
-- 'Test.Ouroboros.Network.Server.prop_connection_manager_valid_transitions'
-- but for running on Diffusion. This means it has to have in consideration
-- that the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
prop_diffusion_cm_valid_transitions :: forall r.
                                       SimTrace r
                                    -> Int
                                    -> Property
prop_diffusion_cm_valid_transitions ioSimTrace traceNumber =
    let events :: [Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))]
        events = Trace.toList
               . fmap (Trace.fromList ())
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b))
                       -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = (\(WithName _ (WithTime t _)) -> t)
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_cm_valid_transitions
          $ (\(WithName _ (WithTime _ b)) -> b)
          <$> ev
        )
      <$> events

  where
    verify_cm_valid_transitions :: Trace () DiffusionTestTrace -> Property
    verify_cm_valid_transitions events =
      let abstractTransitionEvents :: Trace () (AbstractTransitionTrace CM.ConnStateId)
          abstractTransitionEvents =
            selectDiffusionConnectionManagerTransitionEvents events

          connectionManagerEvents :: [CM.Trace
                                        NtNAddr
                                        (ConnectionHandlerTrace
                                          NtNVersion
                                          NtNVersionData)]
          connectionManagerEvents =
              Trace.toList
            . selectDiffusionConnectionManagerEvents
            $ events

       in mkProperty
        . bifoldMap
           ( const mempty )
           ( \ trs
            -> TestProperty {
                 tpProperty =
                     (counterexample $!
                       (  "\nconnection:\n"
                       ++ List.intercalate "\n" (map ppTransition trs))
                       )
                   . foldMap ( \ tr
                              -> Every
                               . (counterexample $!
                                   (  "\nUnexpected transition: "
                                   ++ show tr)
                               )
                               . verifyAbstractTransition
                               $ tr
                             )
                   $ trs,
                 tpNumberOfTransitions = Sum (length trs),
                 tpNumberOfConnections = Sum 1,
                 tpNumberOfPrunings    = classifyPrunings connectionManagerEvents,
                 tpNegotiatedDataFlows = [classifyNegotiatedDataFlow trs],
                 tpEffectiveDataFlows  = [classifyEffectiveDataFlow  trs],
                 tpTerminationTypes    = [classifyTermination        trs],
                 tpActivityTypes       = [classifyActivityType       trs],
                 tpTransitions         = trs
              }
           )
        . fmap (map ttTransition)
        . groupConns id abstractStateIsFinalTransition
        $ abstractTransitionEvents

prop_diffusion_cm_valid_transitions_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_cm_valid_transitions_iosimpor
  = testWithIOSimPOR prop_diffusion_cm_valid_transitions short_trace

prop_diffusion_cm_valid_transitions_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_cm_valid_transitions_iosim
  = testWithIOSim prop_diffusion_cm_valid_transitions long_trace


-- | A variant of ouroboros-network-framework
-- 'Test.Ouroboros.Network.Server.prop_connection_manager_valid_transition_order'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
-- This test is meant to run with IOSimPOR. It gets the transitions from the
-- traceTVar trace which can't be reordered, hence leading to false positives.
--
-- We can't reliably check for transitions to UnknownState but the IOSim tests
-- already give us quite a lot confidence that there isn't any bugs there.
--
-- Another thing to note is that this trace differs from the IO one in
-- the fact that all connections terminate with a trace to
-- 'UnknownConnectionSt', since we can't do that here we limit ourselves
-- to 'TerminatedSt'.
--
prop_diffusion_cm_valid_transition_order' :: forall r.
                                             SimTrace r
                                          -> Int
                                          -> Property
prop_diffusion_cm_valid_transition_order' ioSimTrace traceNumber =
    let events :: [Trace () (WithName NtNAddr (WithTime (AbstractTransitionTrace NtNAddr)))]
        events = Trace.toList
            . fmap (Trace.fromList ())
            . splitWithNameTrace
            . traceSelectTraceEvents
                (\t se ->
                  case se of
                    EventLog dyn
                      -- Traced by traceTVar
                      | Just tr@(TransitionTrace n _)
                        <- fromDynamic dyn
                        -> Just (WithName n (WithTime t tr))
                    _   -> Nothing)
            . Trace.take traceNumber
            $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = (\(WithName _ (WithTime t _)) -> t)
                     . last
                     $ evsList
         in counterexample (List.intercalate "\n" $ map show $ Trace.toList ev)
          $ classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_cm_valid_transition_order
          $ (\(WithName _ (WithTime _ b)) -> b)
          <$> ev
        )
      <$> events
  where
    verify_cm_valid_transition_order :: Trace () (AbstractTransitionTrace NtNAddr) -> Property
    verify_cm_valid_transition_order =
         property
       . bifoldMap
          (const mempty)
          (verifyAbstractTransitionOrder id False)
       . fmap (map ttTransition)
       . groupConns id abstractStateIsFinalTransitionTVarTracing

prop_diffusion_cm_valid_transition_order_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_cm_valid_transition_order_iosimpor
  = testWithIOSimPOR prop_diffusion_cm_valid_transition_order' short_trace


-- | A variant of ouroboros-network-framework
-- 'Test.Ouroboros.Network.Server.prop_connection_manager_valid_transition_order'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
prop_diffusion_cm_valid_transition_order'' :: forall r.
                                              SimTrace r
                                           -> Int
                                           -> Property
prop_diffusion_cm_valid_transition_order'' ioSimTrace traceNumber =
    let events :: [Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))]
        events = Trace.toList
               . fmap (Trace.fromList ())
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b))
                       -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = (\(WithName _ (WithTime t _)) -> t)
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          . classifyNumberOfEvents (length evsList)
          . verify_cm_valid_transition_order
          $ ev
        )
      <$> events
  where
    verify_cm_valid_transition_order :: Trace () (WithName NtNAddr (WithTime DiffusionTestTrace)) -> Property
    verify_cm_valid_transition_order events =
      let abstractTransitionEvents :: Trace () (WithName NtNAddr (WithTime (AbstractTransitionTrace CM.ConnStateId)))
          abstractTransitionEvents =
            selectDiffusionConnectionManagerTransitionEvents' events

       in  property
         . bifoldMap
            (const mempty)
            (verifyAbstractTransitionOrder (wtEvent . wnEvent) False)
         . fmap (map (fmap (fmap ttTransition)))
         . groupConns (wtEvent . wnEvent) abstractStateIsFinalTransition
         $ abstractTransitionEvents

prop_diffusion_cm_valid_transition_order_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_cm_valid_transition_order_iosim
  = testWithIOSim prop_diffusion_cm_valid_transition_order'' long_trace


-- | Unit test that checks issue 4258
-- https://github.com/intersectmbo/ouroboros-network/issues/4258
--
-- TODO: prettify the expression so it's easier to maintain it when things
-- change.
prop_unit_4258 :: Property
prop_unit_4258 =
  let ioerr = IOError
        { ioe_handle      = Nothing
        , ioe_type        = ResourceExhausted
        , ioe_location    = "AttenuationChannel"
        , ioe_description = "attenuation"
        , ioe_errno       = Nothing
        , ioe_filename    = Nothing
        }

      bearerInfo = AbsBearerInfo {
                     abiConnectionDelay = NormalDelay,
                     abiInboundAttenuation = NoAttenuation FastSpeed,
                     abiOutboundAttenuation = NoAttenuation FastSpeed,
                     abiInboundWriteFailure = Nothing,
                     abiOutboundWriteFailure = Nothing,
                     abiAcceptFailure = Just (SmallDelay,ioerr),
                     abiSDUSize = LargeSDU
                   }
      config = defaultTxSubmissionConfigV2
      policy = unsafeMkTxDecisionPolicy config
      diffScript = DiffusionScript
        (SimArgs 1 10 policy maxBound Nothing)
        (singletonTimedScript Map.empty)
        [( NodeArgs (-3) InitiatorAndResponderDiffusionMode
             Map.empty
             PraosMode
             (Script (UseBootstrapPeers [RelayAccessDomain "bootstrap" 0] :| []))
             (TestAddress (IPAddr (read "0.0.0.4") 9))
             PeerSharingDisabled
             [(1,1,Map.fromList [(RelayAccessAddress "0.0.0.8" 65_531,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]
             (Script (LedgerPools [] :| []))
             (nullPeerSelectionTargets {
                 targetNumberOfRootPeers = 2,
                 targetNumberOfKnownPeers = 5,
                 targetNumberOfEstablishedPeers = 4,
                 targetNumberOfActivePeers = 1 }
             , nullPeerSelectionTargets)
             (Script (DNSTimeout {getDNSTimeout = 0.397}
                 :| [ DNSTimeout {getDNSTimeout = 0.382},
                      DNSTimeout {getDNSTimeout = 0.321},
                      DNSTimeout {getDNSTimeout = 0.143},
                      DNSTimeout {getDNSTimeout = 0.256},
                      DNSTimeout {getDNSTimeout = 0.142},
                      DNSTimeout {getDNSTimeout = 0.341},
                      DNSTimeout {getDNSTimeout = 0.236}
                    ]))
             (Script (DNSLookupDelay {getDNSLookupDelay = 0.065} :| []))
             Nothing
             False
             (Script (PraosFetchMode FetchModeDeadline :| []))
             []
             noImpairment
             config
         , [ JoinNetwork 4.166_666_666_666,
             Kill 0.3,
             JoinNetwork 1.517_857_142_857,
             Reconfigure 0.245_238_095_238 [],
             Reconfigure 4.190_476_190_476 []
           ]
         ),
         ( NodeArgs (-5) InitiatorAndResponderDiffusionMode
             (Map.fromList [(RelayAccessAddress "0.0.0.4" 9, DoAdvertisePeer)])
             PraosMode
             (Script (UseBootstrapPeers [RelayAccessDomain "bootstrap" 0] :| []))
             (TestAddress (IPAddr (read "0.0.0.8") 65_531))
             PeerSharingDisabled
             [(1,1,Map.fromList [(RelayAccessAddress "0.0.0.4" 9,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]
             (Script (LedgerPools [] :| []))
             (nullPeerSelectionTargets {
                 targetNumberOfRootPeers = 4,
                 targetNumberOfKnownPeers = 5,
                 targetNumberOfEstablishedPeers = 3,
                 targetNumberOfActivePeers = 1,

                 targetNumberOfKnownBigLedgerPeers = 0,
                 targetNumberOfEstablishedBigLedgerPeers = 0,
                 targetNumberOfActiveBigLedgerPeers = 0
               }
             , nullPeerSelectionTargets)
             (Script (DNSTimeout {getDNSTimeout = 0.281}
                 :| [ DNSTimeout {getDNSTimeout = 0.177},
                      DNSTimeout {getDNSTimeout = 0.164},
                      DNSTimeout {getDNSTimeout = 0.373}
                    ]))
             (Script (DNSLookupDelay {getDNSLookupDelay = 0.133}
                 :| [ DNSLookupDelay {getDNSLookupDelay = 0.128},
                      DNSLookupDelay {getDNSLookupDelay = 0.049},
                      DNSLookupDelay {getDNSLookupDelay = 0.058},
                      DNSLookupDelay {getDNSLookupDelay = 0.042},
                      DNSLookupDelay {getDNSLookupDelay = 0.117},
                      DNSLookupDelay {getDNSLookupDelay = 0.064}
                     ]))
             Nothing
             False
             (Script (PraosFetchMode FetchModeDeadline :| []))
             []
             noImpairment
             config
         , [ JoinNetwork 3.384_615_384_615,
             Reconfigure 3.583_333_333_333 [(1,1,Map.fromList [(RelayAccessAddress "0.0.0.4" 9,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])],
             Kill 15.555_555_555_55,
             JoinNetwork 30.533_333_333_33,
             Kill 71.111_111_111_11
            ]
         )]
   in prop_diffusion_cm_valid_transition_order_iosim bearerInfo diffScript

-- | This unit tests checks that for every * -> TerminatedSt Connection
-- Manager transition, there's a corresponding peer selection state update
-- where the peer gets removed from the established set.
--
-- Due to how IOSim currently works, the outbound governor thread is always
-- going to be scheduled first since it is always the first to block (on STM).
-- However this bug is triggered by a race condition between the
-- 'peerMonitoringLoop' and the outbound governor, where the
-- 'peerMonitoringLoop' will update the peer status way too fast and the
-- out-governor won't be able to notice the intermediate state (STM doesn't
-- guarantee all intermediate states are seen). If this happens the
-- out-governor will fail to remove the peer from the established peers set
-- and will think it has a connection to it when it does not.
--
-- If one wishes to check if the bug is present one should (unless IOSim is
-- patched to explore more schedules or IOSim is made more efficient) add long_trace
-- 'threadDelay' to 'evalGuardedDecisions' in the outbound governor code to
-- force it to go to the back of the queue everytime.
--
prop_unit_reconnect :: Property
prop_unit_reconnect =
  let config = defaultTxSubmissionConfigV2
      policy = unsafeMkTxDecisionPolicy config
      diffScript =
        DiffusionScript
          (SimArgs 1 10 policy maxBound Nothing)
          (singletonTimedScript Map.empty)
          [(NodeArgs
              (-3)
              InitiatorAndResponderDiffusionMode
              Map.empty
              PraosMode
              (Script (DontUseBootstrapPeers :| []))
              (TestAddress (IPAddr (read "0.0.0.0") 0))
              PeerSharingDisabled
              [ (2,2,Map.fromList [ (RelayAccessAddress "0.0.0.1" 0,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                  , (RelayAccessAddress "0.0.0.2" 0,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)
                                  ])
              ]
              (Script (LedgerPools [] :| []))
              (PeerSelectionTargets {
                    targetNumberOfRootPeers = 1,
                    targetNumberOfKnownPeers = 1,
                    targetNumberOfEstablishedPeers = 1,
                    targetNumberOfActivePeers = 1,

                    targetNumberOfKnownBigLedgerPeers = 0,
                    targetNumberOfEstablishedBigLedgerPeers = 0,
                    targetNumberOfActiveBigLedgerPeers = 0 }
              , nullPeerSelectionTargets)
              (Script (DNSTimeout {getDNSTimeout = 10} :| []))
              (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
              Nothing
              False
              (Script (PraosFetchMode FetchModeDeadline :| []))
              []
              noImpairment
              config
          , [ JoinNetwork 0
            ])
          , (NodeArgs
               (-1)
               InitiatorAndResponderDiffusionMode
               Map.empty
               PraosMode
               (Script (DontUseBootstrapPeers :| []))
               (TestAddress (IPAddr (read "0.0.0.1") 0))
               PeerSharingDisabled
               [(1,1,Map.fromList [(RelayAccessAddress "0.0.0.0" 0,LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])]
               (Script (LedgerPools [] :| []))
               (PeerSelectionTargets {
                     targetNumberOfRootPeers = 1,
                     targetNumberOfKnownPeers = 1,
                     targetNumberOfEstablishedPeers = 1,
                     targetNumberOfActivePeers = 1,

                     targetNumberOfKnownBigLedgerPeers = 0,
                     targetNumberOfEstablishedBigLedgerPeers = 0,
                     targetNumberOfActiveBigLedgerPeers = 0 }
               , nullPeerSelectionTargets)
             (Script (DNSTimeout {getDNSTimeout = 10} :| [ ]))
             (Script (DNSLookupDelay {getDNSLookupDelay = 0} :| []))
             Nothing
             False
             (Script (PraosFetchMode FetchModeDeadline :| []))
             []
             noImpairment
             config
         , [ JoinNetwork 10
           ])
         ]

      sim :: forall s. IOSim s DiffSimResult
      sim = diffusionSimulation (toBearerInfo (absNoAttenuation { abiInboundAttenuation  = SpeedAttenuation SlowSpeed (Time 20) 1000
                                                                } ))
                                diffScript

      events :: [Events (WithName NtNAddr DiffusionTestTrace)]
      events = Trace.toList
             . fmap ( Signal.eventsFromList
                    . fmap (\(WithName addr (WithTime t b)) -> (t, WithName addr b))
                    )
             . splitWithNameTrace
             . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take long_trace
             $ runSimTrace sim

   in conjoin
    $ verify_consistency
   <$> events

  where
    verify_consistency :: Events (WithName NtNAddr DiffusionTestTrace) -> Property
    verify_consistency events =
      let govEstablishedPeersSig :: Signal (Set NtNAddr)
          govEstablishedPeersSig =
            selectDiffusionPeerSelectionState
              (EstablishedPeers.toSet . Governor.establishedPeers)
              (wnEvent <$> events)

          govConnectionManagerTransitionsSig :: [E (WithName NtNAddr (AbstractTransitionTrace CM.ConnStateId))]
          govConnectionManagerTransitionsSig =
              Signal.eventsToListWithId
            $ Signal.selectEvents
                (\case
                   WithName addr (DiffusionConnectionManagerTransitionTrace tr)
                     -> Just (WithName addr tr)
                   _ -> Nothing
                ) events

       in conjoin
        $ map (\(E ts (WithName addr a)) -> case a of
                TransitionTrace _ (Transition _ TerminatedSt) ->
                  eventually ts (Set.notMember addr) govEstablishedPeersSig
                _ -> True -- TODO: Do the opposite
              )
              govConnectionManagerTransitionsSig

-- | Verify that certain traces are never emitted by the simulation.
--
prop_diffusion_cm_no_dodgy_traces :: forall r.
                                     SimTrace r
                                  -> Int
                                  -> Property
prop_diffusion_cm_no_dodgy_traces ioSimTrace traceNumber =
    let events :: [Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))]
        events = Trace.toList
               . fmap (Trace.fromList ())
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b))
                       -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = (\(WithName _ (WithTime t _)) -> t)
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_cm_traces
          $ (\(WithName _ (WithTime _ b)) -> b)
          <$> ev
        )
      <$> events

  where
    verify_cm_traces :: Trace () DiffusionTestTrace -> Property
    verify_cm_traces events =
      let connectionManagerEvents :: [CM.Trace
                                        NtNAddr
                                        (ConnectionHandlerTrace
                                          NtNVersion
                                          NtNVersionData)]
          connectionManagerEvents =
              Trace.toList
            . selectDiffusionConnectionManagerEvents
            $ events

        in conjoin $ map
             (\ev -> case ev of
               CM.TrConnectionExists {}    -> counterexample (show ev) False
               CM.TrForbiddenConnection {} -> counterexample (show ev) False
               _                           -> property True
             ) connectionManagerEvents

prop_diffusion_cm_no_dodgy_traces_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_cm_no_dodgy_traces_iosimpor
  = testWithIOSimPOR prop_diffusion_cm_no_dodgy_traces short_trace

prop_diffusion_cm_no_dodgy_traces_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_cm_no_dodgy_traces_iosim
  = testWithIOSim prop_diffusion_cm_no_dodgy_traces long_trace


prop_diffusion_peer_selection_actions_no_dodgy_traces :: forall r.
                                                         SimTrace r
                                                      -> Int
                                                      -> Property
prop_diffusion_peer_selection_actions_no_dodgy_traces ioSimTrace traceNumber =
    let events :: [Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))]
        events = Trace.toList
               . fmap (Trace.fromList ())
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b))
                       -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in
        classifyNumberOfPeerStateActionEvents events
      . conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = (\(WithName _ (WithTime t _)) -> t)
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_psa_traces
          $ fmap (\(WithName _ b) -> b)
            ev
        )
      <$> events

  where
    classifyNumberOfPeerStateActionEvents
      :: [Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))]
      -> Property -> Property
    classifyNumberOfPeerStateActionEvents evs =
          label ("Number of Hot -> Warm successful demotions: "
                 ++ showBucket 10 numOfHotToWarmDemotions)
        . label ("Number of Hot -> Warm timeout errors: "
                 ++ showBucket 5 numOfTimeoutErrors)
        . label ("Number of Hot -> Warm ActivecCold errors: "
                 ++ showBucket 5 numOfActiveColdErrors)
        . label ("Number of Warm -> Hot promotions: "
                 ++ showBucket 5 numOfWarmToHotPromotions)
      where
          evs' :: [PeerSelectionActionsTrace NtNAddr NtNVersion]
          evs' = mapMaybe (\case
                              DiffusionPeerSelectionActionsTrace ev
                                -> Just ev
                              _ -> Nothing)
               . fmap (wtEvent . wnEvent)
               . concatMap Trace.toList
               $ evs

          numOfHotToWarmDemotions  = length
                                   . filter (\case
                                                (PeerStatusChanged HotToWarm{})
                                                  -> True
                                                _ -> False)
                                   $ evs'
          numOfTimeoutErrors       = length
                                   . filter (\case
                                                (PeerStatusChangeFailure HotToWarm{} TimeoutError)
                                                  -> True
                                                _ -> False)
                                   $ evs'
          numOfActiveColdErrors    = length
                                   . filter (\case
                                                (PeerStatusChangeFailure HotToWarm{} ActiveCold{})
                                                  -> True
                                                _ -> False)
                                   $ evs'

          numOfWarmToHotPromotions = length
                                   . filter (\case
                                                (PeerStatusChanged WarmToHot{})
                                                  -> True
                                                _ -> False)
                                   $ evs'

    verify_psa_traces :: Trace () (WithTime DiffusionTestTrace) -> Property
    verify_psa_traces events =
      let peerSelectionActionsEvents :: [WithTime (PeerSelectionActionsTrace NtNAddr NtNVersion)]
          peerSelectionActionsEvents =
              Trace.toList
            . selectTimedDiffusionPeerSelectionActionsEvents
            $ events

        in
         conjoin (zipWith (curry (\case
             ev@( WithTime _ (PeerStatusChangeFailure (HotToWarm _) TimeoutError)
                , WithTime _ (PeerStatusChangeFailure (HotToWarm _) ActiveCold{})
                )
               -> counterexample (show ev)
                $ counterexample (unlines $ map show peerSelectionActionsEvents)
                  False
             _ -> property True
             )) peerSelectionActionsEvents (tail peerSelectionActionsEvents))
         .&&.
         ( let f :: [WithTime (PeerSelectionActionsTrace NtNAddr NtNVersion)] -> Property
               f as = conjoin $ g <$> List.tails as

               g :: [WithTime (PeerSelectionActionsTrace NtNAddr NtNVersion)] -> Property
               g as@(WithTime demotionTime (PeerStatusChanged HotToCooling{}) : as') =
                 case List.find
                           (\case
                               WithTime _ (PeerStatusChanged ColdToWarm{}) -> True
                               _ -> False)
                           as' of

                   Nothing                         -> property True
                   Just (WithTime promotionTime _) -> counterexample (show as)
                                                      ( promotionTime `diffTime` demotionTime
                                                     >= repromoteDelay config_REPROMOTE_DELAY
                                                      )
               g as@(WithTime demotionTime (PeerStatusChanged WarmToCooling{}) : as') =
                 case List.find
                           (\case
                                 WithTime _ (PeerStatusChanged ColdToWarm{}) -> True
                                 _ -> False)
                           as' of

                   Nothing                         -> property True
                   Just (WithTime promotionTime _) -> counterexample (show as)
                                                      ( promotionTime `diffTime` demotionTime
                                                     >= repromoteDelay config_REPROMOTE_DELAY
                                                      )
               g _ = property True
           in
           conjoin
         . fmap ( conjoin
                . fmap f
                . splitWith (\x -> case x of
                                    (_, Just (WithTime _ (PeerStatusChanged ColdToWarm{})))
                                        -> False
                                    (WithTime _ (PeerMonitoringResult{})
                                      , _)
                                        -> False
                                    -- split trace if there are two consecutive `HotToWarm`, this
                                    -- means that the node was restarted.
                                    (WithTime _ (PeerStatusChanged HotToWarm{})
                                      , Just (WithTime _ (PeerStatusChanged HotToWarm{})))
                                        -> False
                                    (WithTime _ (PeerStatusChangeFailure tr _)
                                      , _) -> case tr of
                                                HotToCooling{}  -> False
                                                WarmToCooling{} -> False
                                                _               -> True
                                    _   -> True
                            )
                )
           -- split the trace into different connections
         . splitIntoStreams
             (\case
                WithTime _ (PeerStatusChanged type_)         -> getConnId type_
                WithTime _ (PeerStatusChangeFailure type_ _) -> getConnId type_
                WithTime _ (PeerMonitoringError connId _)    -> Just connId
                WithTime _ (PeerMonitoringResult connId _)   -> Just connId
                WithTime _ (PeerHotDuration connId _)        -> Just connId)
         $ peerSelectionActionsEvents
         )

    getConnId :: PeerStatusChangeType addr -> Maybe (ConnectionId addr)
    getConnId (HotToWarm connId) = Just connId
    getConnId (WarmToHot connId) = Just connId
    getConnId (WarmToCooling connId) = Just connId
    getConnId (HotToCooling connId)  = Just connId
    getConnId (ColdToWarm (Just localAddress) remoteAddress) = Just ConnectionId { localAddress, remoteAddress }
    getConnId _ = Nothing

prop_diffusion_peer_selection_actions_no_dodgy_traces_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_peer_selection_actions_no_dodgy_traces_iosimpor
  = testWithIOSimPOR prop_diffusion_peer_selection_actions_no_dodgy_traces short_trace

prop_diffusion_peer_selection_actions_no_dodgy_traces_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_peer_selection_actions_no_dodgy_traces_iosim
  = testWithIOSim prop_diffusion_peer_selection_actions_no_dodgy_traces long_trace


unit_peer_sharing :: Property
unit_peer_sharing =
    let sim :: forall s. IOSim s DiffSimResult
        sim = diffusionSimulation (toBearerInfo absNoAttenuation)
                                  script

        -- TODO: we need `CardanoTracePeerSelection addr` type alias!
        events :: Map NtNAddr [TracePeerSelection Cardano.ExtraState
                                                  PeerTrustable
                                                  (ExtraPeers NtNAddr)
                                                  NtNAddr]
        events = Map.fromList
               . map (\as -> case as of
                        [] -> -- this should be a test failure!
                              error "invariant violation: no traces for one of the nodes"
                        WithName { wnName } : _ -> ( wnName
                                                   , mapMaybe (\a -> case wtEvent (wnEvent a) of
                                                                              DiffusionPeerSelectionTrace b -> Just b
                                                                              _ -> Nothing)
                                                              as
                                                   )
                     )
               $ events'

        events' :: [[WithName NtNAddr (WithTime DiffusionTestTrace)]]
        events' = Trace.toList
                . splitWithNameTrace
                . fmap (\(WithTime t (WithName name b))
                        -> WithName name (WithTime t b))
                . withTimeNameTraceEvents
                   @DiffusionTestTrace
                   @NtNAddr
                $ trace

        -- We need roughly 1200 because:
        -- * first peer sharing request will be issued after
        --   `policyPeerSharAcitvationDelay = 300`
        -- * this request will not bring any new peers, because none of
        --   the peers are yet mature
        -- * inbound connections become mature at 900s (15 mins)
        -- * next peer share request happens after 900s, e.g. around 1200s.
        trace = Trace.takeWhile (\se -> case se of
                                          SimEvent    {seTime} -> seTime < Time 1_250
                                          SimPOREvent {seTime} -> seTime < Time 1_250
                                          _                    -> False
                                )
              $ runSimTrace sim

        verify :: NtNAddr
               -> [TracePeerSelection extraDebugState extraFlags
                                      extraPeers NtNAddr]
               -> Every
        verify addr as | addr == ip_2 =
          let receivedPeers :: Set NtNAddr
              receivedPeers =
                  fold
                . mapMaybe (\case
                              TracePeerShareResults as' -> Just $ fold [ Set.fromList addrs
                                                                       | (_, Right (PeerSharingResult addrs)) <- as'
                                                                       ]
                              _ -> Nothing)
                $          as
          in Every $
             counterexample (concat [ show ip_0
                                    , " is not a member of received peers "
                                    , show receivedPeers
                                    ]) $
             ip_0 `Set.member` receivedPeers
        verify _ _ = Every True

    in
      -- counterexample (ppTrace_ trace) $
      -- counterexample (foldr (\as out -> "===\n" ++ unlines (show <$> as) ++ out) "" events') $
      counterexample (Map.foldrWithKey (\addr evs s -> concat [ "\n\n===== "
                                                              , show addr
                                                              , " =====\n\n"
                                                              ]
                                                          ++ List.intercalate "\n" (map show evs)
                                                          ++ s) "" events) $
      Map.foldMapWithKey verify events
  where
    -- initial topology
    -- ip_0  -> ip_1 <- ip_2
    -- target topology
    -- ip_0 <-> ip_1 <- ip_2 -> ip_0
    -- e.g.
    -- * ip_1 should learn about ip_0 by noticing an inbound connection (light
    --   peer sharing), and thus it should be marked as `DoAdvertisePeer`
    -- * ip_2 should learn about ip_0 from ip_1 by peer sharing

    ip_0 = TestAddress $ IPAddr (IP.IPv4 (IP.toIPv4 [0,0,0,0])) 3000
    -- ra_0 = RelayAccessAddress (IP.IPv4 (IP.toIPv4 [0,0,0,0])) 3000

    ip_1 = TestAddress $ IPAddr (IP.IPv4 (IP.toIPv4 [0,0,0,0])) 3001
    ra_1 = RelayAccessAddress (IP.IPv4 (IP.toIPv4 [0,0,0,0])) 3001

    ip_2 = TestAddress $ IPAddr (IP.IPv4 (IP.toIPv4 [0,0,0,0])) 3002
    -- ra_2 = RelayAccessAddress (IP.IPv4 (IP.toIPv4 [0,0,0,0])) 3002

    targets x = let t = PeerSelectionTargets {
                          targetNumberOfRootPeers = x,
                          targetNumberOfKnownPeers = x,
                          targetNumberOfEstablishedPeers = x,
                          targetNumberOfActivePeers = x,
                          targetNumberOfKnownBigLedgerPeers = 0,
                          targetNumberOfEstablishedBigLedgerPeers = 0,
                          targetNumberOfActiveBigLedgerPeers = 0 }
                in (t, t)


    defaultNodeArgs naConsensusMode = NodeArgs {
        naSeed = 0,
        naDiffusionMode = InitiatorAndResponderDiffusionMode,
        naPublicRoots = mempty,
        naBootstrapPeers = singletonScript DontUseBootstrapPeers,
        naAddr = undefined,
        naPeerSharing = PeerSharingEnabled,
        naLocalRootPeers = undefined,
        naLedgerPeers = singletonScript (LedgerPools []),
        naPeerTargets = (nullPeerSelectionTargets, nullPeerSelectionTargets),
        naDNSTimeoutScript = singletonScript (DNSTimeout 300),
        naDNSLookupDelayScript = singletonScript (DNSLookupDelay 0.01),
        naChainSyncEarlyExit = False,
        naChainSyncExitOnBlockNo = Nothing,
        naFetchModeScript = singletonScript (PraosFetchMode FetchModeDeadline),
        naConsensusMode,
        naTxs = [],
        naTxImpairment = noImpairment,
        naTxSubmissionConfig = config
      }

    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config

    script = DiffusionScript
               (mainnetSimArgs 3 policy maxBound)
               (singletonScript (mempty, ShortDelay))
               [ ( (defaultNodeArgs GenesisMode) { naAddr = ip_0,
                                     naLocalRootPeers = [(1, 1, Map.fromList [(ra_1, LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])],
                                     naPeerTargets = targets 1
                                   }
                 , [JoinNetwork 0]
                 )
               , ( (defaultNodeArgs PraosMode) { naAddr = ip_1,
                                     naLocalRootPeers = [],
                                     naPeerTargets = targets 2
                                   }
                 , [JoinNetwork 0]
                 )
               , ( (defaultNodeArgs GenesisMode) { naAddr = ip_2,
                                     naLocalRootPeers = [(1, 1, Map.fromList [(ra_1, LocalRootConfig DoNotAdvertisePeer InitiatorAndResponderDiffusionMode Outbound IsNotTrustable)])],
                                     naPeerTargets = targets 2
                                   }
                 , [JoinNetwork 0]
                 )
               ]


-- | This property verifies that when nodes are running without network
-- attenuation, decreasing numbers by churn never timeouts.
--
--
-- This test revealed a scenario where the governor can become blocked due to
-- the way `EstablishedPeers` enforces connection constraints. Specifically,
-- each `EstablishedPeers` action has a guard that prevents further peer
-- selection until a new connection can be established. In a real-world
-- network with many peers, this is unlikely to be an issue. However, in our
-- controlled test environment with a limited number of peers, all of them may
-- be in a timeout state. Because the governor selects the peer with the
-- minimum `connectTime`, and exponential backoff increases this value
-- significantly after multiple failed attempts, the governor can end up
-- blocking for an extended period (e.g., ~150s). This blocking behavior
-- disrupts churn, as the governor cannot proceed with peer selection while
-- waiting. To address this, the test takes into consideration when such a
-- blocking occurs and identifies whether the governor is stuck due to a high
-- `minConnectTime`, and bypass the churn timeout in such cases. While this is
-- a workaround, it ensures the test remains meaningful without being
-- invalidated by an artificial limitation of the test environment.
--
prop_churn_notimeouts :: forall r.
                         SimTrace r
                      -> Int
                      -> Property
prop_churn_notimeouts ioSimTrace traceNumber =
   let events :: [Events DiffusionTestTrace]
       events = Trace.toList
              . fmap ( Signal.eventsFromList
                    . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                    )
              . splitWithNameTrace
              . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
              . withTimeNameTraceEvents
                 @DiffusionTestTrace
                 @NtNAddr
              . Trace.take traceNumber
              $ ioSimTrace
    in  conjoin
      $ (\evs ->
            let psSig :: Signal (TracePeerSelection Cardano.ExtraState
                                                    PeerTrustable
                                                    (ExtraPeers NtNAddr)
                                                    NtNAddr)
                psSig = fromChangeEvents TraceGovernorWakeup (selectDiffusionPeerSelectionEvents evs)

                -- We have 'True' when the governor is blocked
                -- waiting for peers to be available to connect.
                isGovernorStuck :: Signal Bool
                isGovernorStuck = fmap (not . Set.null)
                                . keyedLinger'
                                    (\d -> if d > 0
                                          then Just (Set.singleton (), d)
                                          else Just (Set.empty, d)
                                    )
                                . Signal.fromChangeEvents 0
                                . Signal.selectEvents
                                   (\case
                                       DiffusionDebugPeerSelectionTrace (TraceGovernorState _ (Just dt) _)
                                         -> Just dt
                                       _ -> Nothing)
                                $ evs

                -- We can't decrease peers that are in progress sets
                noChurnTimeoutSig :: Signal Bool
                noChurnTimeoutSig =
                  (\peerSelection ->
                    case peerSelection of
                      TraceChurnTimeout _ DecreasedActivePeers _               -> False
                      TraceChurnTimeout _ DecreasedActiveBigLedgerPeers _      -> False
                      TraceChurnTimeout _ DecreasedEstablishedPeers _          -> False
                      TraceChurnTimeout _ DecreasedEstablishedBigLedgerPeers _ -> False
                      TraceChurnTimeout _ DecreasedKnownPeers _                -> False
                      TraceChurnTimeout _ DecreasedKnownBigLedgerPeers _       -> False
                      _                                                        -> True
                  ) <$> psSig

            in signalProperty 20 show
                  (\(churnTimeout, governorStuck)
                      -> governorStuck || churnTimeout)
                  ((,) <$> noChurnTimeoutSig <*> isGovernorStuck)
        )
     <$> events

prop_churn_notimeouts_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_churn_notimeouts_iosimpor
  = testWithIOSimPOR prop_churn_notimeouts short_trace

prop_churn_notimeouts_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_churn_notimeouts_iosim
  = testWithIOSim prop_churn_notimeouts long_trace


-- | Property that verifies target changes stay within acceptable bounds
--
-- This function checks that after churn:
-- 1. Increased targets never exceed the configuration values
-- 2. a. Targets are decreased by 20% or at least 1, whichever is greater.
--    b. Established/Known targets churn at least as many as # of active/established peers which were churned, or value in a,
--       whichever is greater. The maximum number of churned peers never exceeds the
--       excess (established - active) or (known - established), whichever is applicable.
-- 3. Checks that targets change when in 'GenesisMode' and 'LedgerStateJudgement' changes.
--
prop_churn_targets_bounds :: [(NtNAddr, (PeerSelectionTargets, PeerSelectionTargets))]
                          -> SimTrace DiffSimResult
                          -> Int
                          -> Property
prop_churn_targets_bounds baseTargetsMap ioSimTrace traceNumber =
   let events :: [Events (NtNAddr, DiffusionTestTrace)]
       events = Trace.toList
              . fmap ( Signal.eventsFromList
                    . fmap (\(WithName node (WithTime t b)) -> (t, (node, b)))
                    )
              . splitWithNameTrace
              . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
              . withTimeNameTraceEvents
                 @DiffusionTestTrace
                 @NtNAddr
              . Trace.take traceNumber
              $ ioSimTrace

       baseTargetsLookup = Map.fromList baseTargetsMap

       targetsChangeProperty
         :: (PeerSelectionTargets, PeerSelectionTargets) -> PeerSelectionTargets -> Bool -> Property
       targetsChangeProperty
         -- design targets
         (PeerSelectionTargets {
           targetNumberOfKnownPeers                = known,
           targetNumberOfEstablishedPeers          = established,
           targetNumberOfActivePeers               = active,
           targetNumberOfKnownBigLedgerPeers       = knownBigLedger,
           targetNumberOfEstablishedBigLedgerPeers = establishedBigLedger,
           targetNumberOfActiveBigLedgerPeers      = activeBigLedger
           },
          alternate
         )
         -- candidate targets
         PeerSelectionTargets {
           targetNumberOfKnownPeers                = known',
           targetNumberOfEstablishedPeers          = established',
           targetNumberOfActivePeers               = active',
           targetNumberOfKnownBigLedgerPeers       = knownBigLedger',
           targetNumberOfEstablishedBigLedgerPeers = establishedBigLedger',
           targetNumberOfActiveBigLedgerPeers      = activeBigLedger'
         }
         fuzzy =
           let activeChurned = decreaseWithMin 1 active
               activeChurned' = decreaseWithMin 1 (targetNumberOfActivePeers alternate)
               establishedChurned = decreaseWithMin (active - activeChurned) established
               establishedChurned' = decreaseWithMin (targetNumberOfActivePeers alternate - activeChurned') established
               knownChurned = decreaseWithMin (established - establishedChurned) known
               knownChurned' = decreaseWithMin (targetNumberOfEstablishedPeers alternate - establishedChurned') known
               activeBigChurned = decreaseWithMin 1 activeBigLedger
               activeBigChurned' = decreaseWithMin 1 (targetNumberOfActiveBigLedgerPeers alternate)
               establishedBigChurned = decreaseWithMin (activeBigLedger - activeBigChurned) establishedBigLedger
               establishedBigChurned' = decreaseWithMin (targetNumberOfActiveBigLedgerPeers alternate - activeBigChurned') establishedBigLedger
               knownBigChurned = decreaseWithMin (establishedBigLedger - establishedBigChurned) knownBigLedger
               knownBigChurned' = decreaseWithMin (targetNumberOfEstablishedBigLedgerPeers alternate - establishedBigChurned) knownBigLedger

               decreaseWithMin :: Int -> Int -> Int
               decreaseWithMin u v =  max 0 $ v - max u (max 1 (v `div` 5))
               render :: String -> Int -> Int -> Int -> String
               render which low high actual = Text.printf "expected %d or %d %s peers, got %d" low high which actual

           in counterexample ("Genesis target swap while churning? " <> show fuzzy) $
                 counterexample (render "active" activeChurned active active') (active' == activeChurned || active' == active)
            .&&. (     counterexample (render "established" establishedChurned established established')
                         (established' == established || established' == establishedChurned)
                  .||. fuzzy .&&.
                         counterexample (render "established" establishedChurned' established established')
                           (established' == establishedChurned'))
            .&&. (     counterexample (render "known" knownChurned known known')
                         (known' == knownChurned || known' == known)
                  .||. fuzzy .&&.
                         counterexample (render "known" knownChurned' established established')
                           (established' == establishedChurned'))
            .&&. counterexample (render "active big" activeBigChurned activeBigLedger activeBigLedger')
                   (activeBigLedger' == activeBigChurned || activeBigLedger' == activeBigLedger)
            .&&. (     counterexample (render "established big" establishedBigChurned establishedBigLedger establishedBigLedger')
                         (establishedBigLedger' == establishedBigLedger || establishedBigLedger' == establishedBigChurned)
                  .||. fuzzy .&&.
                         counterexample (render "established big" establishedBigChurned' establishedBigLedger establishedBigLedger')
                           (establishedBigLedger' == establishedBigChurned'))
            .&&. (     counterexample (render "known big" knownBigChurned knownBigLedger knownBigLedger')
                         (knownBigLedger' == knownBigChurned || knownBigLedger' == knownBigLedger)
                  .||. fuzzy .&&.
                         counterexample (render "known big" knownBigChurned' establishedBigLedger establishedBigLedger')
                           (establishedBigLedger' == establishedBigChurned'))

   in conjoin
      $ (\evs ->
           let targetsChangeSig :: Signal (NtNAddr, PeerSelectionTargets)
               targetsChangeSig =
                 selectDiffusionPeerSelectionStateWithName
                   targets evs

               -- The last known consensus mode
               consensusModeSig :: Signal ConsensusMode
               consensusModeSig =
                 selectDiffusionPeerSelectionState
                   (Cardano.ExtraState.consensusMode . Governor.extraState)
                   (snd <$> evs)

               govUseBootstrapPeersSig :: Signal (LedgerStateJudgement, Bool, Bool)
               govUseBootstrapPeersSig =
                 selectDiffusionPeerSelectionState
                   (\psState ->
                      let bpf = Cardano.ExtraState.bootstrapPeersFlag $ Governor.extraState psState
                          lsj = Cardano.ExtraState.ledgerStateJudgement $ Governor.extraState psState
                          hbp = Cardano.ExtraState.hasOnlyBootstrapPeers $ Governor.extraState psState
                      in (lsj,hbp,) case (bpf, lsj) of
                        (UseBootstrapPeers{}, TooOld) -> True
                        _otherwise                    -> False
                   )
                   (snd <$> evs)

               first' f (a, b, c) = (f a, b, c)
               second' f (a, b, c) = (a, f b, c)
               third' f (a, b, c) = (a, b, f c)

               initialState = (TooOld, 0 :: Int, True)

               checkValid = QC.run $
                 signalProperty' 20 show
                   (\((node, newTargets), mode, (judgement, hasOnlyBootstrapPeers, safeMode)) ->
                        case Map.lookup node baseTargetsLookup of
                          Nothing -> property True <$ put initialState -- node restarted
                          Just (deadlineTargets, syncTargets) -> do
                             let tgts@(baselineTargets, _alts) =
                                   case (mode, judgement) of
                                     (GenesisMode, TooOld) -> (syncTargets, deadlineTargets)
                                     (GenesisMode, YoungEnough) -> (deadlineTargets, syncTargets)
                                     _otherwise            -> (deadlineTargets, deadlineTargets)
                             (prevJudgement, fuzzyCount, warmUp) <- get
                             modify' (first' (const judgement))
                             counterexample ("\nBaseline: " ++ show baselineTargets ++
                                             "\nActual: " ++ show newTargets
                                            ) <$> if prevJudgement /= judgement && mode == GenesisMode
                                                     then property True <$ modify' (second' (const 3))
                                                          -- fuzzy target checking for next 3 churn steps
                                                          -- in case target change occurred simultanously
                                                          -- with churning. Churn itself caches some values
                                                          -- which will result in a brief deviation from
                                                          -- the design changes.
                                                          -- TODO: Script ledger state judgment changing
                                                     else
                                                       if safeMode || warmUp
                                                         then do
                                                           -- exit warmup?
                                                           when (newTargets == baselineTargets) (modify' (third' (const False)))
                                                           if safeMode && not hasOnlyBootstrapPeers && newTargets /= nullPeerSelectionTargets
                                                             then pure $ property False
                                                             else pure $ property True
                                                         else do
                                                           modify' (second' (max 0 . pred)) -- reduce fuzzy count allowance
                                                           pure $ targetsChangeProperty tgts newTargets (fuzzyCount > 0)
                   )
                   ( (,,) <$> targetsChangeSig
                          <*> consensusModeSig
                          <*> govUseBootstrapPeersSig
                   )
           in QC.monadic (`evalState` initialState) checkValid
        ) <$> events


prop_churn_targets_bounds_cardano_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_churn_targets_bounds_cardano_iosim bi ds@(DiffusionScript _ _ nodes) =
  let baseTargets = [ (naAddr nodeArgs, naPeerTargets nodeArgs)
                    | (nodeArgs, _) <- nodes
                    ]
  in testWithIOSim (prop_churn_targets_bounds baseTargets) long_trace bi ds

prop_churn_targets_bounds_ouroboros_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_churn_targets_bounds_ouroboros_iosim bi ds@(DiffusionScript _ _ nodes) =
  let baseTargets = [ (naAddr nodeArgs, naPeerTargets nodeArgs)
                    | (nodeArgs, _) <- nodes
                    ]
  in testWithIOSim' diffusionSimulation' (prop_churn_targets_bounds baseTargets) long_trace bi ds

-- | Verify that churn trace consists of repeated list of actions:
--
-- * `DecreasedActivePeers`
-- * `IncreasedActivePeers`
-- * `DecreasedActiveBigLedgerPeers`
-- * `IncreasedActiveBigLedgerPeers`
-- * `DecreasedEstablishedPeers`
-- * `DecreasedEstablishedBigLedgerPeers`
-- * `DecreasedKnownPeers`
-- * `IncreasedKnownPeers`
-- * `IncreasedEstablishedPeers`
-- * `IncreasedEstablishedBigLedgerPeers`
--
prop_churn_steps :: forall r.
                    SimTrace r
                 -> Int
                 -> Property
prop_churn_steps ioSimTrace traceNumber =
    let events :: [Events DiffusionTestTrace]
        events =  Trace.toList
               . fmap ( Signal.eventsFromList
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b))
                      )
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

    in   conjoin
       $ (\evs ->
           let evsList :: [(Time, TracePeerSelection Cardano.ExtraState
                                                     PeerTrustable
                                                     (ExtraPeers NtNAddr)
                                                     NtNAddr)]
               evsList = eventsToList (selectDiffusionPeerSelectionEvents evs)
           in  counterexample (List.intercalate "\n" (show <$> evsList))
             . churnTracePredicate
             . mapMaybe (\case
                          (_, TraceChurnAction _ a _)  -> Just a
                          (_, TraceChurnTimeout _ a _) -> Just a
                          _                            -> Nothing)
             $ evsList
         )
      <$> events
  where
    -- check churn trace
    churnTracePredicate :: [ChurnAction] -> Bool
    churnTracePredicate as =
        all (uncurry (==))
      . zip as
      . cycle
      $ [ DecreasedActivePeers
        , IncreasedActivePeers
        , DecreasedActiveBigLedgerPeers
        , IncreasedActiveBigLedgerPeers
        , DecreasedEstablishedPeers
        , DecreasedEstablishedBigLedgerPeers
        , DecreasedKnownPeers
        , IncreasedKnownPeers
        , IncreasedEstablishedPeers
        , IncreasedEstablishedBigLedgerPeers
        ]

prop_churn_steps_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_churn_steps_iosimpor
  = testWithIOSimPOR prop_churn_steps short_trace

prop_churn_steps_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_churn_steps_iosim
  = testWithIOSim prop_churn_steps 5000



-- | Like `(takeWhile f as, dropWhile f as)`
--
splitWhile :: (a -> Bool) -> [a] -> ([a], [a])
splitWhile _ [] = ([], [])
splitWhile f as@(a : as') = if f a
                            then case splitWhile f as' of
                                   (hs, ts) -> (a : hs, ts)
                            else ([], as)




splitWith :: forall a.
             ((a, Maybe a) -> Bool)
             -- ^ a predicate on current and next element in the list.
          ->  [a]
          -> [[a]]
splitWith f = map unzip' . go . zip'
  where
    zip' :: [a] -> [(a, Maybe a)]
    zip' xs = xs `zip` (map Just (tail xs) ++ [Nothing])

    -- reverse of `zip'`
    unzip' :: [(a,Maybe a)] -> [a]
    unzip' = (\(xs, ys) -> take 1 xs ++ catMaybes ys) . unzip

    go :: [(a,Maybe a)] -> [[(a,Maybe a)]]
    go as =
        case splitWhile f as of
          ([], [])           -> []
          ([], (a, _) : as') -> [(a,Nothing)] : go as'
          (xs, [])           -> xs : []
          (xs, _      : as') -> xs : go as'



splitIntoStreams :: Ord k
                 => (a -> Maybe k)
                 -- ^ index function, 'Nothing` values are ignored
                 ->  [a]
                 -> [[a]]
splitIntoStreams f = Map.elems
                   . Map.fromListWith (flip (++))
                   . map (\a -> (fromJust (f a), [a]))
                   . filter (isJust . f)


{-
-- | 'splitWith' partitions elements into sub-lists.
--
prop_splitWith :: ( Arbitrary a
                  , Eq a
                  , Show a
                  )
               => ((a, Maybe a) -> Bool)
               -> [a]
               -> Property
prop_splitWith f as = foldr (++) [] (splitWith f as) === as
-}


-- | A variant of ouroboros-network-framework
-- 'Test.Ouroboros.Network.Server.prop_inbound_governor_valid_transitions'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
prop_diffusion_ig_valid_transitions :: forall r.
                                       SimTrace r
                                    -> Int
                                    -> Property
prop_diffusion_ig_valid_transitions ioSimTrace traceNumber =
    let events :: [Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))]
        events = Trace.toList
               . fmap (Trace.fromList ())
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b))
                       -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = (\(WithName _ (WithTime t _)) -> t)
                     . last
                     $ evsList
         in classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_ig_valid_transitions
          $ (\(WithName _ (WithTime _ b)) -> b)
          <$> ev
        )
      <$> events

  where
    verify_ig_valid_transitions :: Trace () DiffusionTestTrace -> Property
    verify_ig_valid_transitions events =
      let remoteTransitionTraceEvents :: Trace () (IG.RemoteTransitionTrace NtNAddr)
          remoteTransitionTraceEvents =
            selectDiffusionInboundGovernorTransitionEvents events

       in  property
         . bifoldMap
            ( \ _ -> Every True )
            ( \ TransitionTrace {ttPeerAddr = peerAddr, ttTransition = tr} ->
                  Every
                . counterexample (concat [ "Unexpected transition: "
                                         , show peerAddr
                                         , " "
                                         , show tr
                                         ])
                . verifyRemoteTransition
                $ tr
            )
         $ remoteTransitionTraceEvents

prop_diffusion_ig_valid_transitions_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_ig_valid_transitions_iosimpor
  = testWithIOSimPOR prop_diffusion_ig_valid_transitions short_trace

prop_diffusion_ig_valid_transitions_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_ig_valid_transitions_iosim
  = testWithIOSim prop_diffusion_ig_valid_transitions long_trace


-- | A variant of ouroboros-network-framework
-- 'Test.Ouroboros.Network.Server.prop_inbound_governor_valid_transition_order'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
prop_diffusion_ig_valid_transition_order :: forall r.
                                            SimTrace r
                                         -> Int
                                         -> Property
prop_diffusion_ig_valid_transition_order ioSimTrace traceNumber =
    let events :: [Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))]
        events = Trace.toList
               . fmap (Trace.fromList ())
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b))
                       -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = (\(WithName _ (WithTime t _)) -> t)
                     . last
                     $ evsList
         in counterexample (Trace.ppTrace show show ev)
          $ classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_ig_valid_transition_order
          $ (\(WithName _ (WithTime _ b)) -> b)
          <$> ev
        )
      <$> events

  where
    verify_ig_valid_transition_order :: Trace () DiffusionTestTrace -> Property
    verify_ig_valid_transition_order events =

      let remoteTransitionTraceEvents :: Trace () (IG.RemoteTransitionTrace NtNAddr)
          remoteTransitionTraceEvents =
            selectDiffusionInboundGovernorTransitionEvents events

       in property
        . bifoldMap
           (const mempty)
           (verifyRemoteTransitionOrder False)
        . fmap (map ttTransition)
        . groupConns id remoteStrIsFinalTransition
        $ remoteTransitionTraceEvents

prop_diffusion_ig_valid_transition_order_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_ig_valid_transition_order_iosimpor
  = testWithIOSimPOR prop_diffusion_ig_valid_transition_order short_trace

prop_diffusion_ig_valid_transition_order_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_ig_valid_transition_order_iosim
  = testWithIOSim prop_diffusion_ig_valid_transition_order long_trace


-- | A variant of ouroboros-network-framework
-- 'Test.Ouroboros.Network.Server.prop_timeouts_enforced'
-- but for running on Diffusion. This means it has to have in consideration the
-- the logs for all nodes running will all appear in the trace and the test
-- property should only be valid while a given node is up and running.
--
-- This test tests simultaneously the ConnectionManager and InboundGovernor's
-- timeouts.
--
-- NOTE: we will get multiple groups of labels `simulated time` and `Nº Events`,
-- one per node in the simulation.
prop_diffusion_timeouts_enforced :: forall r.
                                    SimTrace r
                                 -> Int
                                 -> Property
prop_diffusion_timeouts_enforced ioSimTrace traceNumber =
    let -- list of traces grouped by node
        events :: [Trace () (Time, DiffusionTestTrace)]
        events = Trace.toList
               . fmap ( Trace.fromList ()
                      . fmap (\(WithName _ (WithTime t b)) -> (t, b)))
               . splitWithNameTrace
               . fmap (\(WithTime t (WithName name b))
                       -> WithName name (WithTime t b))
               . withTimeNameTraceEvents
                  @DiffusionTestTrace
                  @NtNAddr
               . Trace.take traceNumber
               $ ioSimTrace

     in conjoin
      $ (\ev ->
        let evsList = Trace.toList ev
            lastTime = fst
                     . last
                     $ evsList
         in
            classifySimulatedTime lastTime
          $ classifyNumberOfEvents (length evsList)
          $ verify_timeouts
            ev
        )
      <$> events

  where
    verify_timeouts :: Trace () (Time, DiffusionTestTrace) -> Property
    verify_timeouts events =
      let transitionSignal :: Trace (SimResult ()) [(Time, AbstractTransitionTrace CM.ConnStateId)]
          transitionSignal = Trace.fromList (MainReturn (Time 0) (Labelled (ThreadId []) (Just "main")) () [])
                           . Trace.toList
                           . groupConns snd abstractStateIsFinalTransition
                           . selectDiffusionConnectionManagerTransitionEventsTime
                           $ events
          numTransitions = getSum $ bifoldMap (const mempty) (Sum . length) transitionSignal

      in label ("num-transitions: " ++ renderRanges 50 numTransitions)
        $ counterexample
            (unlines
              ["transitions:\n"
              , Trace.ppTrace (const "") (unlines . map (uncurry ppTransitionTrace)) transitionSignal
              ])
        $ if numTransitions < 1
            then discard
            else verifyAllTimeouts True transitionSignal

prop_diffusion_timeouts_enforced_iosimpor
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_timeouts_enforced_iosimpor
  = testWithIOSimPOR prop_diffusion_timeouts_enforced short_trace

prop_diffusion_timeouts_enforced_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_diffusion_timeouts_enforced_iosim
  = testWithIOSim prop_diffusion_timeouts_enforced long_trace



newtype ArbDiffusionMode = ArbDiffusionMode { getDiffusionMode :: DiffusionMode }
  deriving (Eq, Show)

-- | Verify that local root can negotiate the right diffusion mode.
--
unit_local_root_diffusion_mode :: DiffusionMode
                               -> Property
unit_local_root_diffusion_mode diffusionMode =
    -- this is a unit test
    BaseQC.withNumTests 1 $
    let sim = diffusionSimulation (toBearerInfo absNoAttenuation) script

        -- list of negotiated version data
        events :: [NtNVersionData]
        events =
            mapMaybe (\case
                       DiffusionConnectionManagerTrace (CM.TrConnectionHandler ConnectionId { remoteAddress } (TrHandshakeSuccess _ versionData))
                         | remoteAddress == addr'
                         -> Just versionData
                       _ -> Nothing
                     )
          . fmap wnEvent
          . filter (\WithName { wnName } -> wnName == addr)
          . fmap wtEvent
          . Trace.toList
          . withTimeNameTraceEvents
              @DiffusionTestTrace
              @NtNAddr
          . Trace.take long_trace
          $ runSimTrace sim
    in property $ foldMap (\versionData -> Every $ ntnDiffusionMode versionData === diffusionMode) events
  where
    addr, addr' :: NtNAddr
    addr  = TestAddress (IPAddr (read "127.0.0.2") 1000)
    addr' = TestAddress (IPAddr (read "127.0.0.1") 1000)
    config = defaultTxSubmissionConfigV2
    policy = unsafeMkTxDecisionPolicy config

    script =
      DiffusionScript
        (SimArgs 1 20 policy maxBound Nothing)
        (singletonTimedScript Map.empty)
        [ -- a relay node
          (NodeArgs {
             naSeed = 0,
             naDiffusionMode = InitiatorAndResponderDiffusionMode,
             naPublicRoots = Map.empty,
             naConsensusMode = PraosMode,
             naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
             naAddr = addr',
             naPeerSharing = PeerSharingDisabled,
             naLocalRootPeers = [],
             naLedgerPeers = Script (LedgerPools [] :| []),
             naPeerTargets = (PeerSelectionTargets
               { targetNumberOfRootPeers = 1,
                 targetNumberOfKnownPeers = 1,
                 targetNumberOfEstablishedPeers = 0,
                 targetNumberOfActivePeers = 0,

                 targetNumberOfKnownBigLedgerPeers = 0,
                 targetNumberOfEstablishedBigLedgerPeers = 0,
                 targetNumberOfActiveBigLedgerPeers = 0
               }, nullPeerSelectionTargets),
             naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 1} :| []),
             naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0.1} :| []),
             naChainSyncExitOnBlockNo = Nothing,
             naChainSyncEarlyExit = False,
             naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
             naTxs = [],
             naTxImpairment = noImpairment,
             naTxSubmissionConfig = config
           }
          , [JoinNetwork 0]
          )
        , -- a relay, which has the BP as a local root
          (NodeArgs {
             naSeed = 0,
             naDiffusionMode = InitiatorAndResponderDiffusionMode,
             naPublicRoots = Map.empty,
             naConsensusMode = PraosMode,
             naBootstrapPeers = Script (DontUseBootstrapPeers :| []),
             naAddr = addr,
             naPeerSharing = PeerSharingDisabled,
             naLocalRootPeers =
               [ (1,1,Map.fromList [ (RelayAccessAddress (read "127.0.0.1") 1000,
                                      LocalRootConfig DoNotAdvertisePeer diffusionMode Outbound IsNotTrustable)
                                   ])
               ],
             naLedgerPeers = Script (LedgerPools [] :| []),
             naPeerTargets = (PeerSelectionTargets
               { targetNumberOfRootPeers = 6,
                 targetNumberOfKnownPeers = 7,
                 targetNumberOfEstablishedPeers = 7,
                 targetNumberOfActivePeers = 6,

                 targetNumberOfKnownBigLedgerPeers = 0,
                 targetNumberOfEstablishedBigLedgerPeers = 0,
                 targetNumberOfActiveBigLedgerPeers = 0
               }, nullPeerSelectionTargets),
             naDNSTimeoutScript = Script (DNSTimeout {getDNSTimeout = 1} :| []),
             naDNSLookupDelayScript = Script (DNSLookupDelay {getDNSLookupDelay = 0.1} :| []),
             naChainSyncExitOnBlockNo = Nothing,
             naChainSyncEarlyExit = False,
             naFetchModeScript = Script (PraosFetchMode FetchModeDeadline :| []),
             naTxs = [],
             naTxImpairment = noImpairment,
             naTxSubmissionConfig = config
           }
          , [JoinNetwork 0]
          )
        ]

prop_no_peershare_unwilling:: forall r.
                              SimTrace r
                           -> Int
                           -> Property
prop_no_peershare_unwilling ioSimTrace traceNumber =
  let events = Trace.toList
             . fmap (\(WithTime t (WithName _ b)) -> (t, b))
             . withTimeNameTraceEvents
                @DiffusionTestTrace
                @NtNAddr
             . Trace.take traceNumber
             $ ioSimTrace
  in  counterexample (List.intercalate "\n" $ map show events)
    $ foldMap
        (\case
          (_, DiffusionInboundGovernorTrace (IG.TrMuxErrored _ err)) ->
            case fromException err of
              -- Technically we fail on more than the peersharing protocol.
              -- Which is fine.
              Just (Mx.UnknownMiniProtocol num) -> Every
                                                 $ counterexample (show num) False
              Just _                            -> Every True
              Nothing                           -> Every True
          _                                     -> Every True
          )
          events

prop_no_peershare_unwilling_iosim
  :: AbsBearerInfo -> DiffusionScript -> Property
prop_no_peershare_unwilling_iosim
  = testWithIOSim prop_no_peershare_unwilling long_trace


--
-- Utils
--

data TimeWaitPeer = TimeWaitEntered NtNAddr
                  | TimeWaitDone NtNAddr
                  | ResetAll


data JoinedOrKilled = Joined | Terminated
  deriving (Eq, Show)

-- Similar to 'either' but for 'JoinedOrKilled'
fromJoinedOrTerminated :: c -> c -> JoinedOrKilled -> c
fromJoinedOrTerminated j _ Joined     = j
fromJoinedOrTerminated _ k Terminated = k

-- We maintain and update the baseSignal and only publish
-- it when we receive a Just () in the arm signal. Some tests
-- appear to fail due to our signal timeouts, but of which the
-- governor is not aware while it is dormant/blocked. The test
-- is allowed to pass unless when/if the governor wakes up, it does
-- take the action we need it to take.
holdUntilNextWakeup :: Signal (Maybe ()) -> Signal (Set a) -> Signal (Set a)
holdUntilNextWakeup armSignal baseSignal =
  Signal.latch f Set.empty ((,) <$> armSignal
                                <*> baseSignal)
  where
    f (Just (), collected)  = Just collected
    f (Nothing, _collected) = Nothing

getTime :: (Time, ThreadId (IOSim s), Maybe ThreadLabel, SimEventType) -> Time
getTime (t, _, _, _) = t

classifySimulatedTime :: Time -> Property -> Property
classifySimulatedTime lastTime =
  label
    if | lastTime <= Time (10 * 60)                                         -> "simulation time [0, 10min)"
       | lastTime >  Time (10 * 60) && lastTime <= Time (20 * 60)           -> "simulation time (10min, 20min]"
       | lastTime >  Time (20 * 60) && lastTime <= Time (40 * 60)           -> "simulation time (20min, 40min]"
       | lastTime >  Time (40 * 60) && lastTime <= Time (60 * 60)           -> "simulation time (40min, 1H)"
       | lastTime >  Time (60 * 60)      && lastTime <= Time (5 * 60 * 60)  -> "simulation time (1H, 5H]"
       | lastTime >  Time (5 * 60 * 60)  && lastTime <= Time (10 * 60 * 60) -> "simulation time (5H, 10H]"
       | lastTime >  Time (10 * 60 * 60) && lastTime <= Time (24 * 60 * 60) -> "simulation time (10H, 1 Day]"
       | otherwise                                                          -> "simulation time >= 1 Day"

classifyNumberOfEvents :: Int -> Property -> Property
classifyNumberOfEvents nEvents =
  label
    if | nEvents < 1_000                       -> "Nº Events [0, 1k]"
       | nEvents >=  1_000 && nEvents < 10_000 -> "Nº Events [1k, 10k)"
       | nEvents >= 10_000 && nEvents < 50_000 -> "Nº Events [10k, 50k)"
       | otherwise                             -> "Nº Events [50k, +∞)"

withTimeNameTraceEvents :: forall b name r. (Typeable b, Typeable name)
                        => Trace r SimEvent
                        -> Trace r (WithTime (WithName name b))
withTimeNameTraceEvents = traceSelectTraceEventsDynamic
                            @r
                            @(WithTime (WithName name b))

selectDiffusionPeerSelectionEvents :: Events DiffusionTestTrace
                                   -> Events (TracePeerSelection Cardano.ExtraState
                                                                 PeerTrustable
                                                                 (ExtraPeers NtNAddr)
                                                                 NtNAddr)
selectDiffusionPeerSelectionEvents = Signal.selectEvents
                    (\case DiffusionPeerSelectionTrace e -> Just e
                           _                             -> Nothing)


selectDiffusionSimulationTrace :: Events DiffusionTestTrace
                               -> Events DiffusionSimulationTrace
selectDiffusionSimulationTrace = Signal.selectEvents
                    (\case DiffusionSimulationTrace e -> Just e
                           _                          -> Nothing)

selectDiffusionPeerSelectionStateWithName
  :: Eq a
  => (forall peerconn.
         Governor.PeerSelectionState Cardano.ExtraState PeerTrustable
                                     (Cardano.ExtraPeers NtNAddr) NtNAddr peerconn
      -> a)
  -> Events (NtNAddr, DiffusionTestTrace)
  -> Signal (NtNAddr, a)
selectDiffusionPeerSelectionStateWithName f =
    Signal.nub
  -- TODO: #3182 Rng seed should come from quickcheck.
  . Signal.scanl (\z ->
                    maybe z \(addr, trace) -> either (TestAddress UnusedAddr,) (addr,) trace)
                 offState
  . Signal.fromEvents
  . Signal.selectEvents (
      fst &&& (snd >>>
                 \case
                   DiffusionDebugPeerSelectionTrace (TraceGovernorState _ _ st) ->
                     Just . Right $! f st
                   DiffusionSimulationTrace (TrJoiningNetwork consensusMode) ->
                     Just . Left $! initial consensusMode
                   _                                                         -> Nothing)
      >>> \(addr, tr) -> (addr,) <$> tr)
  where
    offState = (TestAddress UnusedAddr, initial PraosMode)
    initial consensusMode =
      f $! Governor.emptyPeerSelectionState
                      (mkStdGen 42)
                      (Cardano.ExtraState.empty consensusMode (NumberOfBigLedgerPeers 0))
                      Cardano.ExtraPeers.empty


selectDiffusionPeerSelectionState
  :: Eq a
  => (forall peerconn.
         Governor.PeerSelectionState Cardano.ExtraState PeerTrustable
                                     (ExtraPeers NtNAddr) NtNAddr peerconn
      -> a)
  -> Events DiffusionTestTrace
  -> Signal a
selectDiffusionPeerSelectionState f =
    Signal.nub
  -- TODO: #3182 Rng seed should come from quickcheck.
  . Signal.scanl fromMaybe offState
  . Signal.fromEvents
  . Signal.selectEvents (\case
      DiffusionDebugPeerSelectionTrace (TraceGovernorState _ _ st) ->
        Just $! f st
      DiffusionSimulationTrace (TrJoiningNetwork consensusMode) ->
        Just $! initial consensusMode
      _                                                         -> Nothing)
  where
    offState = initial PraosMode
    initial consensusMode =
      f $! Governor.emptyPeerSelectionState
                      (mkStdGen 42)
                      (Cardano.ExtraState.empty consensusMode (NumberOfBigLedgerPeers 0))
                      Cardano.ExtraPeers.empty

selectDiffusionConnectionManagerEvents
  :: Trace () DiffusionTestTrace
  -> Trace () (CM.Trace NtNAddr
                 (ConnectionHandlerTrace
                    NtNVersion
                    NtNVersionData))
selectDiffusionConnectionManagerEvents =
  Trace.fromList ()
  . mapMaybe
     (\case DiffusionConnectionManagerTrace e -> Just e
            _                                 -> Nothing)
  . Trace.toList

selectTimedDiffusionPeerSelectionActionsEvents
  :: Trace () (WithTime DiffusionTestTrace)
  -> Trace () (WithTime (PeerSelectionActionsTrace NtNAddr NtNVersion))
selectTimedDiffusionPeerSelectionActionsEvents =
    Trace.fromList ()
  . mapMaybe
      (\case WithTime { wtTime
                      , wtEvent = DiffusionPeerSelectionActionsTrace e
                      } -> Just WithTime { wtTime, wtEvent = e }
             _          -> Nothing)
  . Trace.toList

selectDiffusionConnectionManagerTransitionEvents
  :: Trace () DiffusionTestTrace
  -> Trace () (AbstractTransitionTrace CM.ConnStateId)
selectDiffusionConnectionManagerTransitionEvents =
  Trace.fromList ()
  . mapMaybe
     (\case DiffusionConnectionManagerTransitionTrace e -> Just e
            _                                           -> Nothing)
  . Trace.toList

selectDiffusionConnectionManagerTransitionEvents'
  :: Trace () (WithName NtNAddr (WithTime DiffusionTestTrace))
  -> Trace () (WithName NtNAddr (WithTime (AbstractTransitionTrace CM.ConnStateId)))
selectDiffusionConnectionManagerTransitionEvents' =
    Trace.fromList ()
  . mapMaybe
     (\case
       (WithName addr (WithTime time (DiffusionConnectionManagerTransitionTrace e)))
         -> Just (WithName addr (WithTime time e))
       _ -> Nothing)
  . Trace.toList

selectDiffusionConnectionManagerTransitionEventsTime
  :: Trace () (Time, DiffusionTestTrace)
  -> Trace () (Time, AbstractTransitionTrace CM.ConnStateId)
selectDiffusionConnectionManagerTransitionEventsTime =
  Trace.fromList ()
  . mapMaybe
     (\case (t, DiffusionConnectionManagerTransitionTrace e) -> Just (t, e)
            _                                                -> Nothing)
  . Trace.toList

selectDiffusionInboundGovernorTransitionEvents
  :: Trace () DiffusionTestTrace
  -> Trace () (IG.RemoteTransitionTrace NtNAddr)
selectDiffusionInboundGovernorTransitionEvents =
  Trace.fromList ()
  . mapMaybe
     (\case DiffusionInboundGovernorTransitionTrace e -> Just e
            _                                         -> Nothing)
  . Trace.toList

toBearerInfo :: AbsBearerInfo -> BearerInfo
toBearerInfo abi =
    BearerInfo {
        biConnectionDelay      = delay (abiConnectionDelay abi),
        biInboundAttenuation   = attenuation (abiInboundAttenuation abi),
        biOutboundAttenuation  = attenuation (abiOutboundAttenuation abi),
        biInboundWriteFailure  = abiInboundWriteFailure abi,
        biOutboundWriteFailure = abiOutboundWriteFailure abi,
        biAcceptFailures       = first delay <$> abiAcceptFailure abi,
        biSDUSize              = toSduSize (abiSDUSize abi)
      }


-- | Like 'take' but includes all the traces of the timestamp at the given
-- index.
--
takeUntilEndofTurn :: Int
                   -> [(Time, ThreadId (IOSim s), Maybe ThreadLabel, SimEventType)]
                   -> [(Time, ThreadId (IOSim s), Maybe ThreadLabel, SimEventType)]
takeUntilEndofTurn n as =
    case splitAt n as of
        ([],  _) -> []
        (hs, ts) ->
            hs ++ takeWhile (\(t,_,_,_) -> t <= tmax) ts
          where
            tmax :: Time
            tmax = case last hs of (t,_,_,_) -> t


labelDiffusionScript :: DiffusionScript -> Property -> Property
labelDiffusionScript (DiffusionScript args _ nodes) =
      label ("sim args: "
              ++ renderSimArgs args)
    . label ("Nº nodes: "
              ++ show (length nodes))
    . label ("egress: " ++ maybe "off" (const "on") (saEgress args))
    . label ("Nº nodes in InitiatorOnlyDiffusionMode: "
              ++ show (length $ filter ((== InitiatorOnlyDiffusionMode) . naDiffusionMode . fst) nodes))
    -- todo: add label for GenesisMode syncTargets
    . label ("Nº active peers: "
              ++ show (sum . map (targetNumberOfActivePeers . fst . naPeerTargets . fst) $ nodes))
    . label ("Nº active big ledger peers: "
              ++ show (sum . map (targetNumberOfActiveBigLedgerPeers . fst . naPeerTargets . fst) $ nodes))
    . label ("average number of active local roots: "
              ++ show (average . map (sum . map (\(HotValency v,_,_) -> v) . naLocalRootPeers . fst) $ nodes))
  where
    average :: [Int] -> Float
    average [] = 0
    average as = realToFrac (sum as) / realToFrac (length as)

    -- TODO: it would be nice to check if the graph is connected if all dns
    -- names can be resolved.

-- | filter out big ledger peers
--
dropBigLedgerPeers
    :: (Governor.PeerSelectionState extraState extraFlags extraPeers NtNAddr peerconn -> Set NtNAddr)
    ->  Governor.PeerSelectionState extraState extraFlags extraPeers NtNAddr peerconn -> Set NtNAddr
dropBigLedgerPeers f =
  \st -> f st Set.\\ PublicRootPeers.getBigLedgerPeers (Governor.publicRootPeers st)


showBucket :: Int -> Int -> String
showBucket size a | a < size
                  = show a
                  | otherwise
                  = concat [ "["
                           , show (a `div` size * size)
                           , ", "
                           , show (a `div` size * size + size)
                           , ")"
                           ]


--
-- Egress scheduling
--
-- Every node runs with scheduled egress ('EgressArgs'): a budget and a bucket
-- small enough for the simulation's traffic to wait, TxSubmission's initiator
-- on a slice that borrows the budget's idle capacity, and a within-tier order
-- re-dealt every few minutes. The oracle is what holds without it: timing
-- changes, but no invariant may break and nothing may stop arriving. A wedged
-- queue, a lost wake-up or a starved slice shows up as data that never
-- arrives.

-- | Every tx still reaches the nodes it should, with TxSubmission's
-- initiator on the slice: once a tx has reached the receiver, the senders'
-- slice has granted batches iff the configuration gives the slice a share.
prop_egress_txSubmission_chainIntegrity :: Egress
                                        -> ArbTxDecisionPolicy
                                        -> ArbTxSubmissionConfig
                                        -> ArbTxOutboundVersion
                                        -> ChainedPeerTxs
                                        -> Property
prop_egress_txSubmission_chainIntegrity egress@(Egress egressArgs) argPolicy argConfig argVersion chainedTxs =
  let diffScript = withEgress egress (txChainIntegrityDiffScript argPolicy argConfig argVersion
                                                                 chainedTxs)
      expected   = txChainIntegrityExpected chainedTxs
      trace      = runSimTrace (diffusionSimulationWithCounters 7 noAttenuation diffScript)
      evs        = [ (t, n, ev)
                   | WithTime t (WithName n ev)
                       <- Trace.toList (withTimeNameTraceEvents @DiffusionTestTrace @NtNAddr
                                                                (Trace.take long_trace trace)) ]
      receiver   = TestAddress (IPAddr (read "0.0.0.0") 0)
      firstAdded = case [ t | (t, n, DiffusionTxSubmissionInbound _
                                       (TraceTxInboundAddedToMempool (_ : _) _)) <- evs
                            , n == receiver ] of
                     t : _ -> Just t
                     []    -> Nothing
      -- each sender's last snapshot of its slice: batches granted so far
      lastSlice  = Map.fromList [ (n, (t, Mux.scSliceBatches c))
                                | (t, n, DiffusionMuxCountersTrace (Mux.TraceEgressCounters c)) <- evs
                                , n /= receiver ]
      sliceOn    = maybe False ((> 0) . eaSlicePct) egressArgs
      judged     = case firstAdded of
                     Just t0 | Map.size lastSlice == 2
                             , all ((> t0) . fst) lastSlice
                             -> Just (sum (snd <$> Map.elems lastSlice))
                     _       -> Nothing in
  counterexample (show egress) $
  counterexample ("senders' last slice snapshots: " ++ show lastSlice) $
  classify (isJust judged && sliceOn) "slice judged, with a share" $
  classify (isJust judged && not sliceOn) "slice judged, without a share" $
  (case judged of
     Nothing                   -> property True
     Just batches | sliceOn    -> counterexample "the slice granted nothing" (batches > 0)
                  | otherwise  -> counterexample "a slice without a share" (batches === 0))
  .&&.
  checkTxChainIntegrity
    chainedTxs
    expected
    trace
    long_trace

-- | Scheduled egress ranks a node's local roots first; anyone else starts in
-- the residual tier, a pool relay with credit, since a pool's buckets are full
-- as the list is built, or a stranger at rest, since its own bucket is locked
-- as its connection begins, under any lock.
prop_egress_local_roots_first :: AbsBearerInfo -> EgressScript -> Property
prop_egress_local_roots_first bi es =
  checkCoverage (egressIOSim prop_local_roots_first long_trace bi es)

-- | A connection's mux is ranked 0 iff its peer is one of the node's resolved
-- local roots, and 2 or 4 otherwise: at setup no peer runs our hot
-- mini-protocols yet, so none is a partner, and a stranger's own bucket opens
-- only after its lock, so it is never credited at setup. The handler reads
-- the roots from the variable the resolver writes; the resolver traces them a
-- moment after writing, so a rank is judged by the roots traced last before
-- it or first after it.
prop_local_roots_first :: SimTrace DiffSimResult -> Int -> Property
prop_local_roots_first ioSimTrace traceNumber =
  let events = fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
             . withTimeNameTraceEvents @DiffusionTestTrace @NtNAddr
             . Trace.take traceNumber
             $ ioSimTrace
      ranks  = concatMap nodeRanks (Trace.toList (splitWithNameTrace events))
      judged = [ r | r@(_, _, _, roots) <- ranks, not (null roots) ]
  in cover 15 (any (\(_, _, rank, _) -> rank == Mx.Rank 0) judged) "a local root ranked first"
   . cover 10 (any (\(_, _, rank, _) -> rank == Mx.Rank 2) judged) "a big-ledger relay ranked as a pool"
   . cover 20 (any (\(_, _, rank, _) -> rank == Mx.Rank 4) judged) "a stranger at rest behind its lock"
   . classify (length judged < length ranks) "a rank before any roots were traced"
   . classify (null ranks) "no scheduled connection"
   $ conjoin
       [ counterexample (show (node, addr, rank, roots)) $
           property (or [ rank `elem` ranksOf (addr `Set.member` rs) | rs <- roots ])
       | (node, addr, rank, roots) <- judged ]
  where
    ranksOf isRoot = if isRoot then [Mx.Rank 0] else [Mx.Rank 2, Mx.Rank 4]

    -- one node's ranks, each with the root sets it may be judged by
    nodeRanks :: [WithName NtNAddr (WithTime DiffusionTestTrace)]
              -> [(NtNAddr, NtNAddr, Mx.Rank, [Set NtNAddr])]
    nodeRanks evs =
      [ (node, addr, rank, [ rs | (_, rs) <- take 1 (reverse earlier) ++ take 1 later ])
      | (i, WithName node (WithTime _ (DiffusionMuxTrace
            (Mx.WithBearer ConnectionId { remoteAddress = addr } (Mx.TraceEgressRank rank)))))
          <- indexed
      , let (earlier, later) = span ((< i) . fst) groups ]
      where
        indexed = zip [0 :: Int ..] evs
        groups  = [ (i, LocalRootPeers.keysSet (LocalRootPeers.fromGroups gs))
                  | (i, WithName _ (WithTime _ (DiffusionLocalRootPeerTrace
                                                  (TraceLocalRootGroups gs)))) <- indexed ]

-- | A node with scheduled egress reports the standings of its connections.
prop_egress_standings :: AbsBearerInfo -> EgressScript -> Property
prop_egress_standings bi es =
  checkCoverage (egressIOSim (prop_standings Set.empty) long_trace bi es)

-- | So does a node that only initiates connections: one of the script's
-- nodes, the one picked, runs in initiator-only mode.
prop_egress_standings_initiator_only :: AbsBearerInfo -> EgressScript -> NonNegative Int -> Property
prop_egress_standings_initiator_only bi es (NonNegative nth) =
    checkCoverage (testWithIOSim (prop_standings initiatorOnly) long_trace bi script)
  where
    DiffusionScript sa dm nodes = egressRun es

    picked :: [(Bool, (NodeArgs, [Command]))]
    picked = [ (i == nth `mod` length nodes, node) | (i, node) <- zip [0 ..] nodes ]

    script :: DiffusionScript
    script = DiffusionScript sa dm
      [ (if only then na { naDiffusionMode = InitiatorOnlyDiffusionMode } else na, cmds)
      | (only, (na, cmds)) <- picked ]

    initiatorOnly :: Set NtNAddr
    initiatorOnly = Set.fromList [ naAddr na | (True, (na, _)) <- picked ]

-- | A sweep of a node's connections as the trace has it: its counts, the
-- times each class was taken and the counts of the pools' connections, the
-- times taken as of the sweep before, how many connections the connection
-- manager had with a handler running at some point of the sweep's instant,
-- and the classes and pools the changes traced up to this sweep give, when
-- the trace is known to hold all of them.
data StandingSweep = StandingSweep {
    swNode     :: NtNAddr,
    swTime     :: Time,
    swCounts   :: StandingCounts,
    swTaken    :: StandingCounts,
    swPools    :: StandingCounts,
    swBefore   :: StandingCounts,
    swLive     :: Int,
    swReplayed :: Maybe (IntMap.IntMap (StandingClass, Bool))
  }

-- | Every sweep counts no more connections than the node's connection manager
-- had between the start of their handshake and their terminating at that
-- moment, so no connection is counted before its handler runs or stays
-- counted after it ends; the changes traced so far, replayed, give the
-- sweep's counts, those of the pools' connections too; a class was taken at
-- least as often as it is held; and the times taken never fall. Given the
-- nodes that run in initiator-only mode, some sweep of theirs is to have a
-- connection, and none a pool's: such a node keeps no pools.
prop_standings :: Set NtNAddr -> SimTrace DiffSimResult -> Int -> Property
prop_standings initiatorOnly ioSimTrace traceNumber =
  let events = fmap (\(WithTime t (WithName name b)) -> WithName name (WithTime t b))
             . withTimeNameTraceEvents @DiffusionTestTrace @NtNAddr
             . Trace.take traceNumber
             $ ioSimTrace
      nodes  = map nodeSweeps (Trace.toList (splitWithNameTrace events))
      sweeps = concatMap snd nodes
  in cover (need 30) (any ((> 0) . sum . perClass . swCounts) sweeps) "a sweep with a connection"
   . cover (need 10) (any ((> 0) . stLocalRoot . swCounts) sweeps) "a local root held"
   . cover (need 10) (any (\sw -> sum (perClass (swTaken sw)) > sum (perClass (swCounts sw))) sweeps)
                     "a connection ended or changed its class"
   . cover (need 10) (any (\sw -> sum (perClass (swPools sw)) > 0) sweeps) "a pool's connection held"
   . cover (need 10) (any (\sw -> sum (perClass (swPools sw)) < sum (perClass (swCounts sw))) sweeps)
                     "a connection of no pool held"
   . (if Set.null initiatorOnly
         then id
         else cover 10 (any (\sw -> swNode sw `Set.member` initiatorOnly
                                  && sum (perClass (swCounts sw)) > 0) sweeps)
                       "an initiator-only node's sweep with a connection")
   . classify (null sweeps) "no sweep"
   $ conjoin
       ( counterexample "changes traced before any counts" (property (all fst nodes))
       : [ counterexample (show (swNode, swTime, swCounts, swTaken)) $
                counterexample ("more than the " ++ show swLive ++ " connections")
                  (property (sum (perClass swCounts) <= swLive))
           .&&. counterexample "replayed"
                  (maybe (property True)
                         (\classes -> (perClass swCounts, perClass swPools)
                                        === ( [ length (filter ((== c) . fst) (IntMap.elems classes))
                                              | c <- [minBound .. maxBound] ]
                                            , [ length (filter (== (c, True)) (IntMap.elems classes))
                                              | c <- [minBound .. maxBound] ] ))
                         swReplayed)
           .&&. counterexample ("more of a pool than held: " ++ show swPools)
                  (property (and (zipWith (>=) (perClass swCounts) (perClass swPools))))
           .&&. counterexample ("an initiator-only node's pools: " ++ show swPools)
                  (property (swNode `Set.notMember` initiatorOnly || all (== 0) (perClass swPools)))
           .&&. counterexample "held more often than taken"
                  (property (and (zipWith (>=) (perClass swTaken) (perClass swCounts))))
           .&&. counterexample "the times taken fell"
                  (property (and (zipWith (>=) (perClass swTaken) (perClass swBefore))))
         | StandingSweep { swNode, swTime, swCounts, swTaken, swPools, swBefore, swLive, swReplayed }
             <- sweeps ] )
  where
    -- with an initiator-only node there are fewer connections, and the
    -- sweeps of that node are what is asked for
    need :: Double -> Double
    need p = if Set.null initiatorOnly then p else p / 2

    perClass :: StandingCounts -> [Int]
    perClass counts = [ countOf c counts | c <- [minBound .. maxBound] ]

    -- one node's sweeps, and whether its changes all follow counts
    nodeSweeps :: [WithName NtNAddr (WithTime DiffusionTestTrace)] -> (Bool, [StandingSweep])
    nodeSweeps evs = (all fst perRun, concatMap snd perRun)
      where
        perRun = map runSweeps (runsOf evs)

    -- a node's events by its runs, each from its joining the network to its
    -- being killed or terminating: a node that joins again starts afresh
    runsOf :: [WithName NtNAddr (WithTime DiffusionTestTrace)]
           -> [[WithName NtNAddr (WithTime DiffusionTestTrace)]]
    runsOf evs = case dropWhile (not . joining) evs of
      []       -> []
      _ : rest -> let (inRun, later) = break ending rest
                  in inRun : runsOf later
      where
        joining (WithName _ (WithTime _ (DiffusionSimulationTrace TrJoiningNetwork {}))) = True
        joining _                                                                       = False
        ending (WithName _ (WithTime _ (DiffusionSimulationTrace TrKillingNode))) = True
        ending (WithName _ (WithTime _ (DiffusionSimulationTrace TrTerminated)))  = True
        ending _                                                                  = False

    runSweeps :: [WithName NtNAddr (WithTime DiffusionTestTrace)] -> (Bool, [StandingSweep])
    runSweeps evs = go IntMap.empty mempty standings
      where
        -- from when to when each connection has a handler: from its
        -- handshake's start, the first state past the reserved one, to its
        -- terminating
        lives :: Map CM.ConnStateId (Time, Maybe Time)
        lives = List.foldl' step Map.empty
          [ (t, connStateId, to)
          | WithName _ (WithTime t (DiffusionConnectionManagerTransitionTrace
                                      (TransitionTrace connStateId (Transition _ to)))) <- evs ]
          where
            step m (t, connStateId, to)
              | to `elem` [UnknownConnectionSt, ReservedOutboundSt, TerminatingSt, TerminatedSt]
              = Map.adjust (\(from, end) -> (from, Just (fromMaybe t end))) connStateId m
              | otherwise
              = Map.insertWith (\_ old -> old) connStateId (t, Nothing) m

        -- the connections live at some point of the instant
        liveAt :: Time -> Int
        liveAt t = length [ () | (from, end) <- Map.elems lives, from <= t, maybe True (>= t) end ]

        standings :: [(NtNAddr, Time, TraceEgressStanding NtNAddr)]
        standings = [ (node, t, ev)
                    | WithName node (WithTime t (DiffusionEgressStandingTrace ev)) <- evs ]

        go :: IntMap.IntMap (StandingClass, Bool) -> StandingCounts
           -> [(NtNAddr, Time, TraceEgressStanding NtNAddr)] -> (Bool, [StandingSweep])
        go _ _ [] = (True, [])
        go _ _ ((_, _, EgressStandingChanges _) : _) = (False, [])
        go classes before ((node, t, EgressStandingCounts counts taken pools) : rest) =
          let sweep = StandingSweep node t counts taken pools before (liveAt t)
          in case rest of
               (_, _, EgressStandingChanges changes) : rest' ->
                 let classes' = List.foldl' replay classes changes
                 in (sweep (Just classes') :) <$> go classes' taken rest'
               -- the last of the run: it may end before the sweep's changes
               [] -> (True, [sweep Nothing])
               _  -> (sweep (Just classes) :) <$> go classes taken rest

        replay :: IntMap.IntMap (StandingClass, Bool) -> StandingChange NtNAddr
               -> IntMap.IntMap (StandingClass, Bool)
        replay m change =
          IntMap.alter (const ((\cls -> (cls, scPool change)) <$> scNew change)) (scKey change) m

-- | The governor's state stays valid.
prop_egress_diffusion_nofail :: AbsBearerInfo -> EgressScript -> Property
prop_egress_diffusion_nofail =
  egressIOSim prop_diffusion_nofail long_trace

-- | No burst of events without time advancing: a wake-up storm among bearers
-- sharing a bucket would show up here.
prop_egress_diffusion_nolivelock :: AbsBearerInfo -> EgressScript -> Property
prop_egress_diffusion_nolivelock =
  egressIOSim prop_diffusion_nolivelock long_trace

-- | Scheduling changes when connections change state, never which states
-- they pass through.
prop_egress_diffusion_cm_valid_transitions
  :: AbsBearerInfo -> EgressScript -> Property
prop_egress_diffusion_cm_valid_transitions =
  egressIOSim prop_diffusion_cm_valid_transitions long_trace

-- | Every inbound governor transition is valid, and responders still
-- terminate: a remote demotion (hot to warm, or established to idle) needs
-- a responder's job to finish, which it does only once its last batch is
-- written. A muxer that never releases a batch's hold leaves only
-- promotions and errors.
prop_egress_diffusion_ig_valid_transitions
  :: AbsBearerInfo -> EgressScript -> Property
prop_egress_diffusion_ig_valid_transitions =
  egressIOSim prop long_trace
  where
    prop tr n =
      let transitions =
            [ t | WithTime _ (WithName _ (DiffusionInboundGovernorTransitionTrace
                                            TransitionTrace { ttTransition = t }))
                    <- Trace.toList
                     . withTimeNameTraceEvents @DiffusionTestTrace @NtNAddr
                     . Trace.take n
                     $ tr ]
          demotion (Transition (Just IG.RemoteHotSt) (Just IG.RemoteWarmSt)) = True
          demotion (Transition (Just RemoteEstSt)    (Just IG.RemoteIdleSt)) = True
          demotion _                                                         = False
      in checkCoverage
       . cover 5 (any demotion transitions) "a responder terminated: a remote demotion"
       . tabulate "remote transitions" (map (snd . validRemoteTransitionMap) transitions)
       $ prop_diffusion_ig_valid_transitions tr n

egressIOSim :: (SimTrace DiffSimResult -> Int -> Property)
            -> Int
            -> AbsBearerInfo
            -> EgressScript
            -> Property
egressIOSim prop traceNumber bi es =
  testWithIOSim prop traceNumber bi (egressRun es)

-- | Shrinking an egress script never re-runs the simulation it shrinks: the
-- first candidate runs with egress off, the rest with it on, and none runs
-- the original script. Likewise for egress on its own. Only the first
-- candidates are judged: every egress one comes first, and a script's own
-- shrinks run to thousands.
prop_egress_shrink :: EgressScript -> Egress -> Property
prop_egress_shrink es egress =
    classify (length runs > 1) "more than egress to shrink" $
         counterexample "a candidate runs the original"
           (all ((/= show (egressRun es)) . show) runs)
    .&&. counterexample "egress not turned off first"
           (map (not . isJust . egressOf) (take 1 runs) === [True])
    .&&. counterexample "egress turned off again"
           (all (isJust . egressOf) (drop 1 runs))
    .&&. counterexample "an egress candidate runs the original"
           (all ((/= show (with egress)) . show . with) (shrink egress))
    .&&. counterexample "egress not turned off first, on its own"
           (map (not . isJust . egressOf . with) (take 1 (shrink egress)) === [True])
  where
    runs = map egressRun (take 16 (shrink es))
    egressOf (DiffusionScript sa _ _) = saEgress sa
    with e = withEgress e (egressRun es)
