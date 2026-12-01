{-# LANGUAGE NumericUnderscores #-}

module Test.Cardano.Network.NodeToNode (tests) where

import Cardano.Network.Diffusion.Configuration qualified as Config
import Cardano.Network.NodeToNode
import Ouroboros.Network.Mux (DirectionalLimits (..), MiniProtocolLimits (..))

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck

tests :: TestTree
tests =
    testGroup "NodeToNode ingress limits"
      [ ingressTest "ChainSync"    prop_chainSync
      , ingressTest "BlockFetch"   prop_blockFetch
      , ingressTest "TxSubmission" prop_txSubmission
      , ingressTest "KeepAlive"    prop_keepAlive
      , ingressTest "PeerSharing"  prop_peerSharing
      , ingressTest "PerasCert"    prop_perasCert
      , ingressTest "PerasVote"    prop_perasVote
      ]
  where
    ingressTest :: String
                -> (NodeToNodeVersion -> MiniProtocolParameters -> Property)
                -> TestTree
    ingressTest name prop = testProperty name $ \(ArbMiniProtocolParameters params) ->
      checkCoverage $
      cover 10 (params == defaults) "default parameters" $
      cover 50 (params /= defaults) "generated parameters" $
      conjoin [ counterexample (show version) (prop version params)
              | version <- [minBound .. maxBound] ]

defaults :: MiniProtocolParameters
defaults =
  mkDefaultMiniProtocolParameters
    Config.defaultTxSubmissionLogicVersion
    Config.defaultNodeTxSubmissionConfig

newtype ArbMiniProtocolParameters = ArbMiniProtocolParameters MiniProtocolParameters
  deriving Show

instance Arbitrary ArbMiniProtocolParameters where
  arbitrary = ArbMiniProtocolParameters <$> frequency [(1, pure defaults), (4, generated)]
    where
      generated = do
        high <- chooseBoundedIntegral (1, maxBound)
        low  <- chooseBoundedIntegral (0, high - 1)
        depth <- oneof [ chooseBoundedIntegral (1, 1_000)
                       , chooseBoundedIntegral (1, maxBound)
                       , pure maxBound ]
        logic <- arbitraryBoundedEnum
        -- A single MsgRequestTxs carrying the whole window must fit in StIdle.
        let maxTxWindow = (65_535 - 4) `div` 44
        txWindow <- oneof [ chooseBoundedIntegral (1, maxTxWindow)
                          , elements [1_130, 1_131, maxTxWindow] ]
        txRequest <- chooseBoundedIntegral (1, fromIntegral txWindow)
        certWindow <- chooseBoundedIntegral (1, maxBound)
        voteWindow <- chooseBoundedIntegral (1, maxBound)
        pure MiniProtocolParameters {
            chainSyncPipeliningHighMark = high,
            chainSyncPipeliningLowMark = low,
            blockFetchPipeliningMax = depth,
            txSubmissionLogicVersion = logic,
            nodeTxSubmissionConfig = NodeTxSubmissionConfig txWindow txRequest,
            perasCertDiffusionMaxObjectsUnacknowledged = certWindow,
            perasVoteDiffusionMaxObjectsUnacknowledged = voteWindow
          }

  shrink (ArbMiniProtocolParameters p)
    | p == defaults = []
    | otherwise = map ArbMiniProtocolParameters $
        defaults
        : [ p { chainSyncPipeliningHighMark = high,
                chainSyncPipeliningLowMark = min (chainSyncPipeliningLowMark p) (high - 1) }
          | high <- smaller (chainSyncPipeliningHighMark p) ]
       ++ [ p { blockFetchPipeliningMax = depth }
          | depth <- smaller (blockFetchPipeliningMax p) ]
       ++ [ p { nodeTxSubmissionConfig = NodeTxSubmissionConfig window
                                           (min req (fromIntegral window)) }
          | window <- smaller (Config.maxNumUnacknowledgedTxIds config) ]
       ++ [ p { perasCertDiffusionMaxObjectsUnacknowledged = window }
          | window <- smaller (perasCertDiffusionMaxObjectsUnacknowledged p) ]
       ++ [ p { perasVoteDiffusionMaxObjectsUnacknowledged = window }
          | window <- smaller (perasVoteDiffusionMaxObjectsUnacknowledged p) ]
    where
      config = nodeTxSubmissionConfig p
      req = Config.maxNumTxIdsToRequest config
      smaller n = filter (> 0) (shrinkIntegral n)

prop_chainSync :: NodeToNodeVersion -> MiniProtocolParameters -> Property
prop_chainSync version params =
    limitsAre (chainSyncProtocolLimits version params)
              (queueLimit (toInteger (chainSyncPipeliningHighMark params) * (1_400 + 8)))
              (queueLimit (65_535 + 6 * 8))

prop_blockFetch :: NodeToNodeVersion -> MiniProtocolParameters -> Property
prop_blockFetch version params =
    cover 5 (blockFetchPipeliningMax params == maxBound) "maximum BlockFetch window" $
    limitsAre (blockFetchProtocolLimits version params)
              (queueLimit (max (10 * byronBlock) (depth * block)))
              (queueLimit (rangeRequests * (90 + 8)))
  where
    depth = toInteger (blockFetchPipeliningMax params)
    -- 729 whole 90-byte range requests cover the 65,535-byte payload floor.
    rangeRequests = max 729 depth
    -- Each singleton batch adds two separately framed two-byte messages.
    byronBlock = 2_097_154 + 171 * 8 + 2 * (2 + 8)
    block      = 90_112 + 8 * 8 + 2 * (2 + 8)

prop_txSubmission :: NodeToNodeVersion -> MiniProtocolParameters -> Property
prop_txSubmission version params =
    cover 10 (logic == TxSubmissionLogicV1 && configuredWindow /= 10) "V1 ignores configured window" $
    cover 10 (logic == TxSubmissionLogicV2 && configuredWindow /= 10) "non-default V2 window" $
    cover 5 (logic == TxSubmissionLogicV2 && configuredWindow > 1_130)
            "V2 window above the request floor" $
    limitsAre (txSubmissionProtocolLimits version params)
              requestBudget
              (queueLimit (window * ((48 + 8) + (65_540 + 6 * 8))))
  where
    -- 1,130 entries of 58 payload bytes cover the 65,535-byte request floor.
    requestBudget = queueLimit (max 1_130 window * ((48 + 8) + 2 * (5 + 8)))
    logic = txSubmissionLogicVersion params
    configuredWindow = toInteger (Config.maxNumUnacknowledgedTxIds (nodeTxSubmissionConfig params))
    window | logic == TxSubmissionLogicV2 && version >= NodeToNodeV_16 = configuredWindow
           | otherwise = 10

prop_keepAlive :: NodeToNodeVersion -> MiniProtocolParameters -> Property
prop_keepAlive version params =
    limitsAre (keepAliveProtocolLimits version params) budget budget
  where
    budget = queueLimit (1_280 + 8)

prop_peerSharing :: NodeToNodeVersion -> MiniProtocolParameters -> Property
prop_peerSharing version params =
    limitsAre (peerSharingProtocolLimits version params) (4 * 1_440) (queueLimit 1_440)

prop_perasCert :: NodeToNodeVersion -> MiniProtocolParameters -> Property
prop_perasCert version params =
    limitsAre (perasCertDiffusionProtocolLimits version params) budget budget
  where
    window = toInteger (perasCertDiffusionMaxObjectsUnacknowledged params)
    budget = queueLimit (window * ((4 + 9 + 8) + (4 + 20_000 + 2 * 8)))

prop_perasVote :: NodeToNodeVersion -> MiniProtocolParameters -> Property
prop_perasVote version params =
    limitsAre (perasVoteDiffusionProtocolLimits version params) budget budget
  where
    window = toInteger (perasVoteDiffusionMaxObjectsUnacknowledged params)
    budget = queueLimit (window * ((4 + 13 + 8) + (4 + 1_000 + 8)))

limitsAre :: DirectionalLimits -> Int -> Int -> Property
limitsAre limits initiator responder = conjoin
    [ counterexample "initiator" $ maximumIngressQueue (initiatorLimits limits) === initiator
    , counterexample "responder" $ maximumIngressQueue (responderLimits limits) === responder
    ]

-- A large pipeline can exceed Int on a 32-bit platform before adding the margin.
queueLimit :: Integer -> Int
queueLimit bytes = fromInteger (min (toInteger (maxBound :: Int)) (bytes + bytes `div` 10))
