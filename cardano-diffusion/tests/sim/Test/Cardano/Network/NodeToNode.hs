{-# LANGUAGE NumericUnderscores #-}

module Test.Cardano.Network.NodeToNode (tests) where

import Cardano.Network.NodeToNode
import Ouroboros.Network.Mux (DirectionalLimits (..), MiniProtocolLimits (..))
import Ouroboros.Network.TxSubmission.Inbound.V2.Policy (TxDecisionPolicy (..))

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests = testGroup "NodeToNode ingress limits"
  [ testCase "ChainSync budgets one SDU per pipelined block header" $ do
      let params = defaults { chainSyncPipeliningHighMark = 400 }
          limits = chainSyncProtocolLimits params
      initiator limits @?= addSafetyMargin (400 * (1_400 + 8))
      responder limits @?= addSafetyMargin (65_535 + 6 * 8)

  , testCase "BlockFetch covers the Byron floor and the configured pipeline" $ do
      let params = defaults { blockFetchPipeliningMax = 1_000 }
          -- Each singleton batch adds two separately framed two-byte messages.
          byronBlock = 2_097_154 + 171 * 8 + 2 * (2 + 8)
          block      = 90_112 + 8 * 8 + 2 * (2 + 8)
      initiator (blockFetchProtocolLimits defaults) @?= addSafetyMargin (10 * byronBlock)
      initiator (blockFetchProtocolLimits params) @?= addSafetyMargin (1_000 * block)
      responder (blockFetchProtocolLimits params) @?= addSafetyMargin (1_000 * (90 + 8))
      assertBool "800 separately framed range requests fit the default limit" $
        800 * (90 + 8) <= responder (blockFetchProtocolLimits defaults)

  , testCase "TxSubmission covers separate requests and fragmented replies" $ do
      let limits = txSubmissionProtocolLimits defaults
          policy = txDecisionPolicy defaults
          params = defaults { txDecisionPolicy = policy { maxUnacknowledgedTxIds = 2_000 } }
      assertBool "a full 1,242-entry request window fits the default limit" $
        1_242 * ((48 + 8) + 2 * (5 + 8)) <= initiator limits
      initiator (txSubmissionProtocolLimits params)
        @?= addSafetyMargin (2_000 * ((48 + 8) + 2 * (5 + 8)))
      responder limits @?= addSafetyMargin (10 * ((48 + 8) + (65_540 + 6 * 8)))

  , testCase "KeepAlive and PeerSharing ingress byte budgets" $ do
      let keepAlive = keepAliveProtocolLimits defaults
          sharing   = peerSharingProtocolLimits defaults
      initiator keepAlive @?= addSafetyMargin (1_280 + 8)
      responder keepAlive @?= initiator keepAlive
      initiator sharing @?= 4 * 1_440
      responder sharing @?= addSafetyMargin 1_440

  , testCase "Peras budgets separate object ID and object replies" $ do
      let certs = perasCertDiffusionProtocolLimits defaults
          votes = perasVoteDiffusionProtocolLimits defaults
      initiator certs @?= addSafetyMargin (10 * ((4 + 9 + 8) + (4 + 20_000 + 2 * 8)))
      initiator votes @?= addSafetyMargin (50 * ((4 + 13 + 8) + (4 + 1_000 + 8)))
      responder certs @?= initiator certs
      responder votes @?= initiator votes

  , testCase "the largest BlockFetch window fits the mux limit type" $ do
      let params = defaults { blockFetchPipeliningMax = maxBound }
          bytes  = 65_535 * (90_112 + 8 * 8 + 2 * (2 + 8)) :: Integer
      toInteger (initiator (blockFetchProtocolLimits params))
        @?= min (toInteger (maxBound :: Int)) (bytes + bytes `div` 10)
  ]
  where
    defaults  = defaultMiniProtocolParameters
    initiator = maximumIngressQueue . initiatorLimits
    responder = maximumIngressQueue . responderLimits
