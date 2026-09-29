module Test.Cardano.Network.Diffusion.Configuration (tests) where

import Control.Monad.IOSim (runSimOrThrow)
import Data.Maybe (isJust)
import Network.Mux qualified as Mx
import Network.Mux.Types (MiniProtocolDir (..))
import System.Random (mkStdGen)

import Cardano.Network.Diffusion.Configuration (defaultEgressScheduling)
import Cardano.Network.NodeToNode (blockFetchMiniProtocolNum,
           chainSyncMiniProtocolNum, keepAliveMiniProtocolNum,
           peerSharingMiniProtocolNum, perasCertDiffusionMiniProtocolNum,
           perasVoteDiffusionMiniProtocolNum, txSubmissionMiniProtocolNum)
import Ouroboros.Network.Diffusion qualified as Diffusion

import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests = testGroup "Diffusion.Configuration"
  [ testProperty "the default lane rule" (once prop_default_lanes)
  ]

-- | What we serve is ranked; what we ask for goes direct, tx-submission's
-- requests included, since there the responder is the side that asks; and
-- the bodies a peer pulls, the tx-submission initiator's replies, are the
-- slice's. The whole node-to-node table, so a change to it is a change
-- here. Read off the policy diffusion builds from the defaults, so the rule
-- is the one the muxes are given, with a slice bucket for the slice lane.
prop_default_lanes :: Property
prop_default_lanes =
    counterexample "no slice bucket" hasSlice
    .&&.
    conjoin [ counterexample (show (num, dir)) (got === lane)
            | ((num, dir, lane), got) <- zip table lanes ]
  where
    (hasSlice, lanes) = runSimOrThrow $ do
      policy <- Diffusion.mkEgressPolicy (mkStdGen 0) defaultEgressScheduling
      return ( isJust (Mx.egressSlice policy)
             , [ Mx.egressLaneOf policy num dir | (num, dir, _) <- table ] )
    table  = [ (chainSyncMiniProtocolNum,    ResponderDir, Mx.Scheduled)
             , (blockFetchMiniProtocolNum,   ResponderDir, Mx.Scheduled)
             , (keepAliveMiniProtocolNum,    ResponderDir, Mx.Scheduled)
             , (peerSharingMiniProtocolNum,  ResponderDir, Mx.Scheduled)
             , (txSubmissionMiniProtocolNum, ResponderDir, Mx.Direct)
             , (perasCertDiffusionMiniProtocolNum, ResponderDir, Mx.Scheduled)
             , (perasVoteDiffusionMiniProtocolNum, ResponderDir, Mx.Scheduled)
             , (chainSyncMiniProtocolNum,    InitiatorDir, Mx.Direct)
             , (blockFetchMiniProtocolNum,   InitiatorDir, Mx.Direct)
             , (keepAliveMiniProtocolNum,    InitiatorDir, Mx.Direct)
             , (peerSharingMiniProtocolNum,  InitiatorDir, Mx.Direct)
             , (txSubmissionMiniProtocolNum, InitiatorDir, Mx.Slice)
             , (perasCertDiffusionMiniProtocolNum, InitiatorDir, Mx.Direct)
             , (perasVoteDiffusionMiniProtocolNum, InitiatorDir, Mx.Direct)
             ]
