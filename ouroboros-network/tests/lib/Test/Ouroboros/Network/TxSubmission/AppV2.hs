{-# LANGUAGE BlockArguments      #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE PackageImports      #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE TypeOperators       #-}

{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Ouroboros.Network.TxSubmission.AppV2 (tests) where

import Prelude hiding (seq)

import NoThunks.Class

import Control.Concurrent.Class.MonadSTM qualified as Lazy
import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (replicateM_, void, when)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadSay
import Control.Monad.Class.MonadST
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim
import Control.Tracer (Tracer, contramap, mkTracer, nullTracer, traceWith)

import Data.ByteString.Lazy qualified as BSL
import Data.Either (isRight)
import Data.Foldable (traverse_)
import Data.Function (on)
import Data.Hashable (Hashable)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (nubBy)
import Data.List qualified as List
import Data.List.Trace qualified as Trace
import Data.Map.Merge.Strict
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Monoid (Sum (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Typeable (Typeable)
import Data.Word (Word64)

import Network.TypedProtocol.Codec (AnyMessage (..))

import Ouroboros.Network.Channel
import Ouroboros.Network.ControlMessage (ControlMessage (..), ControlMessageSTM)
import Ouroboros.Network.Driver
import Ouroboros.Network.Protocol.TxSubmission2.Client
import Ouroboros.Network.Protocol.TxSubmission2.Codec
import Ouroboros.Network.Protocol.TxSubmission2.Server
import Ouroboros.Network.Protocol.TxSubmission2.Type
import Ouroboros.Network.Tx (HasRawTxId)
import Ouroboros.Network.TxSubmission.Inbound.V2 (txSubmissionInboundV2)
import Ouroboros.Network.TxSubmission.Inbound.V2.Policy
import Ouroboros.Network.TxSubmission.Inbound.V2.Registry
import Ouroboros.Network.TxSubmission.Inbound.V2.Types
import Ouroboros.Network.TxSubmission.Outbound
import Ouroboros.Network.Util.ShowProxy

import Test.Ouroboros.Network.TxSubmission.Impaired
import Test.Ouroboros.Network.TxSubmission.TxLogic hiding (tests)
import Test.Ouroboros.Network.TxSubmission.Types
import Test.Ouroboros.Network.Utils hiding (debugTracer)

import Test.Cardano.Base.QuickCheck qualified as BaseQC
import Test.QuickCheck
#if !MIN_VERSION_QuickCheck(2,16,0)
import "quickcheck-monoids" Test.QuickCheck.Monoids
#endif
import System.Random (mkStdGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure,
           testCase)
import Test.Tasty.QuickCheck (testProperty)


tests :: TestTree
tests = testGroup "AppV2"
  [ testGroup "Generators"
      [ testProperty "TxSubmissionState/validGen"
          prop_TxSubmissionState_validGen
      , testProperty "TxSubmissionState/shrinkValid"
          prop_TxSubmissionState_shrinkValid
      , testProperty "TxSubmissionState/shrinkSmaller"
          prop_TxSubmissionState_shrinkSmaller
      , testProperty "TxSubmissionState/shrinkNoDups"
          prop_TxSubmissionState_shrinkNoDups
      , testProperty "TxSubmissionImpairmentState/validGen"
          prop_TxSubmissionImpairmentState_validGen
      , testProperty "TxSubmissionImpairmentState/shrinkValid"
          prop_TxSubmissionImpairmentState_shrinkValid
      , testProperty "TxSubmissionImpairmentState/shrinkSmaller"
          prop_TxSubmissionImpairmentState_shrinkSmaller
      , testProperty "TxSubmissionImpairmentState/shrinkNoDups"
          prop_TxSubmissionImpairmentState_shrinkNoDups
      , testProperty "TxSubmissionDisconnectState/validGen"
          prop_TxSubmissionDisconnectState_validGen
      , testProperty "TxSubmissionDisconnectState/shrinkValid"
          prop_TxSubmissionDisconnectState_shrinkValid
      , testProperty "TxSubmissionDisconnectState/shrinkSmaller"
          prop_TxSubmissionDisconnectState_shrinkSmaller
      , testProperty "TxSubmissionDisconnectState/shrinkNoDups"
          prop_TxSubmissionDisconnectState_shrinkNoDups
      ]
  , testProperty "txSubmission"          prop_txSubmission
  , testProperty "txSubmission/splitAcknowledgements"
      prop_txSubmission_splitAcknowledgements
  , testProperty "txSubmission/gatedPeer"
                                         prop_txSubmission_gatedPeer
  , testCase     "txSubmission/stuckCapDoubles"
                                         unit_txSubmission_stuckCapDoubles
  , testCase     "txSubmission/stuckCapControl"
                                         unit_txSubmission_stuckCapControl
  , testProperty "txSubmission/fastTierWired"
                                         prop_txSubmission_fastTierWired
  , testProperty "txSubmission/sizeTolerance"
                                         prop_txSubmission_sizeTolerance
  , testProperty "txSubmission/zeroSizeAdvertised"
                                         prop_txSubmission_zeroSizeAdvertised
  , testProperty "inflight"              prop_txSubmission_inflight
  , testProperty "windowMismatch"        prop_txSubmission_windowMismatch
  , testProperty "resilientToImpairment" prop_txSubmission_resilientToImpairment
  , testProperty "peerDisconnect"        prop_txSubmission_peerDisconnect
  , testProperty "SharedTxState" $ withMaxSize 25
                                 $ BaseQC.withNumTests 25
                                 prop_sharedTxStateInvariant
  , testCase     "counterEmission/cadence"      unit_counterEmission_cadence
  , testCase     "counterEmission/subMsDurations"
                                        unit_counterEmission_subMsDurations
  , testProperty "score/batches"                prop_score_batches
  ]

data TestVersion = TestVersion
  deriving (Eq, Ord, Bounded, Enum, Show)

data TxSubmissionState =
  TxSubmissionState {
      peerMap :: Map Int ( [Tx Int]
                         , Maybe (Positive SmallDelay)
                         , Maybe (Positive SmallDelay)
                         -- ^ The delay must be smaller (<) than 5s, so that overall
                         -- delay is less than 10s, otherwise 'smallDelay' in
                         -- 'timeLimitsTxSubmission2' will kick in.
                         )
    , peerImpairment :: Map Int Impairment
    , outboundVersion :: TxOutboundVersion
    , decisionPolicy :: TxDecisionPolicy
    , submissionConfig :: TxSubmissionConfig
    , outboundWindows :: Map Int NumTxIdsToAck
    -- ^ outbound windows which differ from the inbound's
    -- (`maxNumUnacknowledgedTxIds` of `submissionConfig`); only with
    -- `TxOutboundV_2`, where the window is a local setting of each side.
    -- The outbound clamps the inbound's requests to its window.
  } deriving (Eq, Show)

instance Arbitrary TxSubmissionState where
  arbitrary = do
    ArbTxOutboundVersion outboundVersion <- arbitrary
    ArbTxDecisionPolicy decisionPolicy <- arbitrary
    ArbTxSubmissionConfig config <- arbitrary
    peersN <- choose (1, 10)
    txsN <- choose (1, 10)
    -- NOTE: using sortOn would forces tx-decision logic to download txs in the
    -- order of unacknowledgedTxIds.  This could be useful to get better
    -- properties when wrongly sized txs are present.
    txs <- fmap (nubBy (on (==) getTxId)) . divvy txsN {- . List.sortOn getTxId -} <$> vectorOf (peersN * txsN) arbitrary
    peers <- vectorOf peersN arbitrary
    peersState <- zipWith (curry (\(a, (b, c)) -> (a, b, c))) txs
              <$> vectorOf peersN arbitrary
    outboundWindows <- case outboundVersion of
      TxOutboundV_1 -> pure Map.empty
      TxOutboundV_2 -> do
        let NumTxIdsToAck window = maxNumUnacknowledgedTxIds config
        Map.fromList <$> sequence
          [ (peer,) . NumTxIdsToAck <$> frequency
              [ (3, choose (1, window))
              , (1, choose (1, 2 * window))
              ]
          | peer <- peers ]
    return TxSubmissionState  { peerMap = Map.fromList (zip peers peersState),
                                peerImpairment = Map.empty,
                                outboundVersion,
                                decisionPolicy,
                                submissionConfig = config,
                                outboundWindows
                              }
  -- TODO: peerImpairment shrinking is missing
  shrink st@TxSubmissionState { peerMap, outboundVersion, decisionPolicy,
                                submissionConfig, outboundWindows } =
       [ st { peerMap = peerMap',
              outboundWindows = outboundWindows `Map.restrictKeys` Map.keysSet peerMap' }
       | peerMap' <- shrinkMap1 peerMap
       ]
    ++ [ st { decisionPolicy = policy }
       | ArbTxDecisionPolicy policy <- shrink (ArbTxDecisionPolicy decisionPolicy)
       ]
    ++ [ st { submissionConfig = config }
       | ArbTxSubmissionConfig config <- shrink (ArbTxSubmissionConfig submissionConfig)
       ]
    ++ [ st { outboundVersion = version, outboundWindows = Map.empty }
       | ArbTxOutboundVersion version <- shrink (ArbTxOutboundVersion outboundVersion)
       ]
    ++ [ st { outboundWindows = Map.insert peer (NumTxIdsToAck window') outboundWindows }
       | (peer, NumTxIdsToAck window) <- Map.toList outboundWindows
       , window' <- shrink window
       , window' >= 1
       ]
    where
      shrinkMap1 :: (Eq v, Ord k, Arbitrary k, Arbitrary v) => Map k v -> [Map k v]
      shrinkMap1 m
        | Map.size m <= 1 = []
        | otherwise       =
            List.nub $ [Map.delete k m | k <- Map.keys m] ++ singletonMaps
        where
          singletonMaps = [Map.singleton k v | (k, v) <- Map.toList m]


-- | The number of inbound servers which exited with an exception, including
-- cancelled ones.  'runTxSubmission' traces it once every server exited.
-- Each such server may have counted a txid request which it never sent, see
-- 'prop_counterInvariants'.
--
newtype ServerExceptionExits = ServerExceptionExits Int
  deriving Show

-- | A request received by a peer's outbound, see `traceOutboundRequests`.
--
data PeerOutboundRequest peeraddr =
    PeerOutboundRequest peeraddr OutboundRequest
  deriving Show

newtype TxStateTrace peeraddr txid =
    TxStateTrace (SharedTxState peeraddr txid)
type TxStateTraceType = TxStateTrace PeerAddr TxId

-- | Per-peer inbound trace event, tagging each 'TraceTxSubmissionInbound'
-- value with the peer it was emitted for.  Tests extract these from the
-- simulation trace via 'traceSelectTraceEventsDynamic' to observe per-peer
-- score evolution (carried in 'TraceTxSubmissionProcessed') and other
-- inbound protocol events.
data PeerInboundTrace peeraddr txid tx =
    PeerInboundTrace peeraddr (TraceTxSubmissionInbound txid tx)
  deriving Show

type PeerInboundTraceType = PeerInboundTrace PeerAddr TxId (Tx TxId)


runTxSubmission
  :: forall m peeraddr txid.
     ( MonadAsync m
     , MonadDelay m
     , MonadEvaluate m
     , MonadFork  m
     , MonadMask  m
     , MonadSay   m
     , MonadST    m
     , MonadLabelledSTM m
     , MonadTime  m
     , MonadTimer m
     , MonadThrow m
     , MonadThrow (STM m)
     , MonadMonotonicTime m
     , MonadTraceSTM m
     , Ord txid
     , Eq  txid
     , ShowProxy txid
     , NoThunks (Tx txid)
     , Typeable txid
     , Show peeraddr
     , Ord peeraddr
     , Typeable peeraddr
     , Hashable peeraddr

     , txid ~ Int
     )
  => Tracer m (String, TraceSendRecv (TxSubmission2 txid (Tx txid)))
  -> Tracer m (TraceTxLogic peeraddr txid (Tx txid))
  -> Tracer m TxSubmissionCounters
  -> Tracer m (PeerInboundTrace peeraddr txid (Tx txid))
  -> Tracer m (PeerOutboundRequest peeraddr)
  -> Tracer m ServerExceptionExits
  -> Map peeraddr ( [Tx txid]
                  , ControlMessageSTM m
                  , Maybe DiffTime
                  , Maybe DiffTime
                  )
  -> Map peeraddr Impairment
  -> Map peeraddr DiffTime
     -- ^ cancel the server async for each listed peer at the given
     --   time, simulating an abrupt disconnect mid-protocol
  -> DiffTime
     -- ^ the inbound mempool blocks every add until this long after the
     --   start: backpressure
  -> Set peeraddr
     -- ^ the local roots: fast by standing
  -> TxOutboundVersion
  -> TxDecisionPolicy
  -> TxSubmissionConfig
  -> Map peeraddr NumTxIdsToAck
     -- ^ outbound windows which differ from the inbound's
  -> m ([Tx txid], [[Tx txid]], SharedTxState peeraddr txid)
  -- ^ inbound mempool, outbound mempools, final shared state
runTxSubmission tracer tracerTxLogic countersTracer inboundTracer outboundTracer
                exitsTracer
                st0
                peerImpairmentMap cancelSchedule
                mempoolStall
                localRoots
                txOutboundVersion
                txDecisionPolicy
                submissionConfig
                outboundWindows = do
    st <- traverse (\(b, c, d, e) -> do
        mempool <- newMempool b
        (outChannel, inChannel) <- createConnectedChannels
        return (mempool, c, d, e, outChannel, inChannel)
        ) st0
    inboundMempool <- emptyMempool
    let txMap = Map.fromList [ (getTxId tx, tx)
                             | (txs, _, _, _) <- Map.elems st0
                             , tx <- txs]

    duplicateTxIdsVar <- Lazy.newTVarIO []
    sharedTxStateVar <- newSharedTxStateVar emptySharedTxState
    inFlightRegistry <- newPeerTxRegistry (mkStdGen 7) (pure (`Set.member` localRoots))
    releaseAt <- addTime mempoolStall <$> getMonotonicTime
    let writer0 = getMempoolWriter duplicateTxIdsVar inboundMempool
        -- Under backpressure every add blocks until the mempool has room;
        -- here, until the release time.
        stalledWriter = writer0 {
            mempoolAddTxs = \txs -> do
              now <- getMonotonicTime
              when (now < releaseAt) $ threadDelay (releaseAt `diffTime` now)
              mempoolAddTxs writer0 txs
          }
    txCountersVar <- newTxSubmissionCountersVar mempty
    traceTVarIO sharedTxStateVar \_ -> return . TraceDynamic . TxStateTrace
    labelTVarIO sharedTxStateVar "shared-tx-state"

    let clients = (\(addr, (mempool {- txs -}, ctrlMsgSTM, outDelay, _, outChannel, _)) -> do
                    let outboundConfig =
                          maybe submissionConfig
                                (\window -> submissionConfig
                                   { maxNumUnacknowledgedTxIds = window })
                                (Map.lookup addr outboundWindows)
                        baseClient = traceOutboundRequests
                                       (PeerOutboundRequest addr `contramap` outboundTracer)
                                       (maxNumUnacknowledgedTxIds outboundConfig)
                                   $ txSubmissionOutbound
                                       (mkTracer $ say . show)
                                       outboundConfig
                                       (getMempoolReader mempool)
                                       txOutboundVersion
                                       ctrlMsgSTM
                        imp        = Map.findWithDefault noImpairment addr peerImpairmentMap
                    client <- applyImpairment imp mkUnrequested baseClient
                    runPeerWithLimits (("OUTBOUND " ++ show addr,) `contramap` tracer)
                                      txSubmissionCodec2
                                      (byteLimitsTxSubmission2 (fromIntegral . BSL.length))
                                      timeLimitsTxSubmission2
                                      (maybe id delayChannel outDelay outChannel)
                                      (txSubmissionClientPeer client)
                  )
                 <$> Map.assocs st

        servers = (\(addr, (_, _, _, inDelay, _, inChannel)) ->
                     withPeer txDecisionPolicy
                              submissionConfig
                              (getMempoolReader inboundMempool)
                              sharedTxStateVar
                              inFlightRegistry
                              txCountersVar
                              addr $ \api -> do
                                let server =
                                      txSubmissionInboundV2
                                        (PeerInboundTrace addr `contramap` inboundTracer)
                                        NoTxSubmissionInitDelay
                                        txDecisionPolicy
                                        stalledWriter
                                        getTxSize
                                        api
                                runPipelinedPeerWithLimits
                                  (("INBOUND " ++ show addr,) `contramap` tracer)
                                  txSubmissionCodec2
                                  (byteLimitsTxSubmission2 (fromIntegral . BSL.length))
                                  timeLimitsTxSubmission2
                                  (maybe id delayChannel inDelay inChannel)
                                  (txSubmissionServerPeerPipelined server)
                  ) <$> Map.assocs st

    withAsync (txCountersThreadV2 txDecisionPolicy submissionConfig countersTracer tracerTxLogic
                                  txCountersVar sharedTxStateVar inFlightRegistry)
              \countersAid -> do
      link countersAid
      withAsyncAll (zip clients servers) $ \as -> do
        let serverAsyncs = Map.fromList
                         $ zip (Map.keys st0) (snd <$> as)
        cancelAids <- traverse
                        (\(addr, t) -> async $ do
                           threadDelay t
                           mapM_ cancel (Map.lookup addr serverAsyncs))
                        (Map.toList cancelSchedule)
        results <- waitAllServers as
        traceWith exitsTracer
                  (ServerExceptionExits (length [ () | Left _ <- results ]))

        -- All peers have scrubbed their per-peer state via the
        -- 'withPeer' bracket finalizer, which left the entries they alone
        -- advertised abandoned.  Wait long enough for retained entries to
        -- expire so a sweep tick (still firing inside the running counters
        -- thread) clears them and the abandoned entries with their lookup
        -- entries.
        threadDelay (bufferedTxsMinLifetime txDecisionPolicy + 1)

        cancel countersAid
        traverse_ cancel cancelAids

        -- Every peer has exited, so the retired-peers accumulator is the
        -- complete total. Emit it as the final snapshot so the properties
        -- can compare it against the protocol trace.
        readTVarIO txCountersVar >>= traceWith countersTracer . emittedCounters

        finalSharedState <- readTVarIO sharedTxStateVar
        inmp     <- readMempool inboundMempool
        dupTxIds <- Lazy.readTVarIO duplicateTxIdsVar
        let outmp  = map (\(txs, _, _, _) -> txs)
                   $ Map.elems st0
            dupTxs = [ txMap Map.! txid | txid <- dupTxIds]

        return (inmp <> dupTxs, outmp, finalSharedState)
  where
    waitAllServers :: [(Async m x, Async m x)] -> m [Either SomeException x]
    waitAllServers [] = return []
    waitAllServers ((client, server):as) = do
      -- Observe outbound failures too: a blocking inbound request has no
      -- timeout and would otherwise wait forever after an outbound exception.
      r <- waitEitherCatch client server >>= \case
        Left (Left e)  -> throwIO e
        Left (Right _) -> waitCatch server
        Right result   -> pure result
      -- cancel client as soon as the server exits
      cancel client
      rs <- waitAllServers as
      return (r : rs)

    withAsyncAll :: MonadAsync m
                 => [(m a, m a)]
                 -> ([(Async m a, Async m a)] -> m b)
                 -> m b
    withAsyncAll xs0 action = go [] xs0
      where
        go as []         = action (reverse as)
        go as ((x,y):xs) = withAsync x (\a -> withAsync y (\b -> go ((a, b):as) xs))


txSubmissionSimulation :: forall s . TxSubmissionState
                       -> IOSim s ([Tx Int], [[Tx Int]], SharedTxState PeerAddr TxId)
                       -- ^ inbound mempool, outbound mempools, final shared state
txSubmissionSimulation = txSubmissionSimulationStalled 0

-- | 'txSubmissionSimulation' with the inbound mempool blocking every add
-- until the given time after the start: backpressure, under which a peer
-- that submitted holds its other advertised txids unrequested until the
-- mempool has room again.
txSubmissionSimulationStalled :: forall s . DiffTime -> TxSubmissionState
                              -> IOSim s ([Tx Int], [[Tx Int]], SharedTxState PeerAddr TxId)
txSubmissionSimulationStalled = txSubmissionSimulationWith Set.empty

-- | 'txSubmissionSimulationStalled' with the given peers local roots.
txSubmissionSimulationWith :: forall s . Set PeerAddr -> DiffTime -> TxSubmissionState
                           -> IOSim s ([Tx Int], [[Tx Int]], SharedTxState PeerAddr TxId)
txSubmissionSimulationWith = txSubmissionSimulationSettling 1000

-- | 'txSubmissionSimulationWith' running on for the given time after the
-- last of the peers' delays: a thousand seconds, or what a property's
-- checks read of the idle trace.
txSubmissionSimulationSettling :: forall s . DiffTime -> Set PeerAddr -> DiffTime -> TxSubmissionState
                               -> IOSim s ([Tx Int], [[Tx Int]], SharedTxState PeerAddr TxId)
txSubmissionSimulationSettling
  settle
  localRoots
  mempoolStall
  TxSubmissionState {
    peerMap = state,
    peerImpairment,
    outboundVersion,
    decisionPolicy,
    submissionConfig,
    outboundWindows
  }
  = do
  state' <- traverse (\(txs, mbOutDelay, mbInDelay) -> do
                      let mbOutDelayTime = getSmallDelay . getPositive <$> mbOutDelay
                          mbInDelayTime  = getSmallDelay . getPositive <$> mbInDelay
                      controlMessageVar <- newTVarIO Continue
                      return ( txs
                             , controlMessageVar
                             , mbOutDelayTime
                             , mbInDelayTime
                             )
                    )
                    state

  state'' <- traverse (\(txs, var, mbOutDelay, mbInDelay) -> do
                       return ( txs
                              , readTVar var
                              , mbOutDelay
                              , mbInDelay
                              )
                    )
                    state'

  let simDelayTime = Map.foldl' (\m (txs, _, mbInDelay, mbOutDelay) ->
                                  max m ( fromMaybe 1 (max <$> mbInDelay <*> mbOutDelay)
                                        * realToFrac (length txs `div` 4)
                                        )
                                )
                                0
                                state''
      controlMessageVars = (\(_, x, _, _) -> x)
                        <$> Map.elems state'

  withAsync
    (do threadDelay (simDelayTime + settle)
        atomically (traverse_ (`writeTVar` Terminate) controlMessageVars)
    ) \_ -> do
      let tracer :: forall a. (Show a, Typeable a) => Tracer (IOSim s) a
          tracer = dynamicTracer <> sayTracer -- <> verboseTracer <> debugTracer
      runTxSubmission tracer tracer tracer tracer tracer tracer
                      state'' peerImpairment
                      Map.empty
                      mempoolStall
                      localRoots
                      outboundVersion
                      decisionPolicy
                      submissionConfig
                      outboundWindows

filterValidTxs :: [Tx txid] -> [Tx txid]
filterValidTxs
  = filter getTxValid
  . takeWhile (\Tx{getTxSize, getTxAdvSize} -> getTxSize == getTxAdvSize)

-- | Mutator passed to 'applyImpairment' for the @unrequestedTx@ wrapper.
-- Returns a clone of the given body with its txid replaced by 'maxBound',
-- which is well outside the @Arbitrary Int@ range used by the generators
-- and so is guaranteed not to collide with any requested txid.
mkUnrequested :: [Int] -> Tx Int -> Tx Int
mkUnrequested _reqs tx = tx { getTxId = maxBound }

-- | Pretty-print only the say-tracer events of an IOSim trace, prefixed
-- with their simulation time.  The full 'ppTrace' includes scheduling
-- noise (ThreadDelay, Deschedule, TxCommitted, etc.) that obscures the
-- protocol-relevant events; this helper restricts the output to the
-- events that the test infrastructure forwards through 'sayTracer'
-- (protocol messages, counter snapshots, shared-state changes).
ppSayTrace :: SimTrace a -> String
ppSayTrace tr =
    List.intercalate "\n"
  $ map (\(Time t, ev) -> show t <> " " <> ev)
  $ selectTraceEventsSayWithTime' tr

-- | Documented invariants of a 'TxSubmissionState' produced by the
-- 'Arbitrary' instance.  Used by the generator/shrinker meta-tests.
validTxSubmissionState :: TxSubmissionState -> Bool
validTxSubmissionState TxSubmissionState { peerMap,
                                           peerImpairment,
                                           outboundVersion,
                                           outboundWindows,
                                           decisionPolicy = policy,
                                           submissionConfig = config
                                         } =
     not (Map.null peerMap)
  && Map.keysSet peerImpairment `Set.isSubsetOf` Map.keysSet peerMap
  && all validPeer (Map.elems peerMap)
  && isRight (saneTxDecisionPolicy policy config)
  && Map.keysSet outboundWindows `Set.isSubsetOf` Map.keysSet peerMap
  && all (>= 1) outboundWindows
  && (outboundVersion == TxOutboundV_2 || Map.null outboundWindows)
  where
    validPeer (txs, _, _) =
      let txids = getTxId <$> txs in
         not (null txs)
      && length txids == Set.size (Set.fromList txids)

prop_TxSubmissionState_validGen :: TxSubmissionState -> Property
prop_TxSubmissionState_validGen st =
    counterexample (show st)
  $ validTxSubmissionState st

prop_TxSubmissionState_shrinkValid :: TxSubmissionState -> Property
prop_TxSubmissionState_shrinkValid st = conjoin
  [ counterexample (show s) (validTxSubmissionState s)
  | s <- shrink st
  ]

-- | Every shrunk state differs from the input. Catches base cases like
-- 'shrinkMap1 = [m]' that re-emit the original.
prop_TxSubmissionState_shrinkSmaller :: TxSubmissionState -> Property
prop_TxSubmissionState_shrinkSmaller st = conjoin
  [ counterexample ("shrink emitted self: " ++ show s) (s /= st)
  | s <- shrink st
  ]

-- | Shrink output contains no duplicates. Catches 'shrinkMap1' generating
-- the same singleton via different paths and the cross-product producing
-- equivalent candidates.
prop_TxSubmissionState_shrinkNoDups :: TxSubmissionState -> Property
prop_TxSubmissionState_shrinkNoDups st =
  let shrunk = shrink st in
      counterexample ("duplicates: " ++ show (shrunk List.\\ List.nub shrunk))
    $ length (List.nub shrunk) === length shrunk


-- | Asserts that the 'SharedTxState' has been fully reclaimed after
-- all peers have exited and retained entries have been allowed to
-- expire.  Catches leaks in scrub-on-disconnect, sweep orphan
-- detection, retained-set expiry, and lookup-table cleanup.
prop_sharedStateClean :: (Show peeraddr, Show txid, HasRawTxId txid)
                      => SharedTxState peeraddr txid -> Property
prop_sharedStateClean st =
    counterexample ("final shared state: " ++ show st)
  $ conjoin
      [ counterexample "sharedTxTable not empty" $
          IntMap.null (sharedTxTable st)
      , counterexample "sharedRetainedTxs not empty" $
          IntSet.null (retainedKeysSet (sharedRetainedTxs st))
      , counterexample "sharedTxIdToKey not empty" $
          Map.null (sharedTxIdToKey st)
      , counterexample "sharedKeyToTxId not empty" $
          IntMap.null (sharedKeyToTxId st)
      ]


-- | Pin the cadence of 'txCountersThreadV2'.  After a single counter
-- bump at thread start, exactly one emission must fire at exactly the
-- first 'countersInterval' deadline; a bump after it is emitted at the
-- next deadline, not at the next sweep.  Beyond that, with no further
-- counter activity, the 'current /= previous' guard must suppress
-- subsequent emissions.  Targets:
--
-- * the 'now >= nextEmitAt' boundary and its re-arming,
-- * the 'when (current /= previous)' guard,
-- * the 'previous' update.
unit_counterEmission_cadence :: Assertion
unit_counterEmission_cadence =
    let (threadStart, timeline) = runSimOrThrow simulation
        timestamps              = map fst timeline
        emitted                 = map snd timeline in
    assertEqual ("timeline: " ++ show timeline)
                [addTime 7 threadStart, addTime 14 threadStart]
                timestamps
      >> assertEqual ("emitted: " ++ show emitted)
                     [ mempty { txIdMessagesSent = 1 }, mempty { txIdMessagesSent = 2 } ]
                     emitted
  where
    simulation :: forall s. IOSim s (Time, [(Time, TxSubmissionCounters)])
    simulation = do
      sharedTxStateVar <- newSharedTxStateVar
                            (emptySharedTxState :: SharedTxState Int Int)
      inFlightRegistry <- newPeerTxRegistry (mkStdGen 7) (pure (const False))
                            :: IOSim s (PeerTxRegistry (IOSim s) Int)
      txCountersVar    <- newTxSubmissionCountersVar mempty
      recorder         <- newTVarIO []

      let config = defaultTxSubmissionConfigV2
          policy = unsafeMkTxDecisionPolicy config
          tracer = mkTracer $ \counters -> do
                     now <- getMonotonicTime
                     atomically (modifyTVar recorder ((now, counters):))

      threadStart <- getMonotonicTime
      atomically (modifyTVar txCountersVar
                    (<> mempty { txIdMessagesSent = 1 }))

      withAsync (txCountersThreadV2 policy defaultTxSubmissionConfigV2 tracer nullTracer
                                    txCountersVar sharedTxStateVar inFlightRegistry)
                \countersAid -> do
        link countersAid
        -- A second bump after the first emission: emitted at the next
        -- deadline (threadStart + 14s), not at the next sweep.
        threadDelay 8
        atomically (modifyTVar txCountersVar
                      (<> mempty { txIdMessagesSent = 1 }))
        -- Run past the third emission boundary (threadStart + 21s) so
        -- any spurious third emission shows up in the recorder.
        threadDelay 13.5
        cancel countersAid

      timeline <- readTVarIO recorder
      pure (threadStart, reverse timeline)


-- | Durations shorter than a millisecond must still accumulate.
--
-- The counters are published in whole milliseconds. Truncating each
-- sample as it was accumulated discarded every wait shorter than one, so
-- a peer with thousands of fast blocking replies, pipeline episodes or
-- mempool submissions reported the corresponding wait as 0 indefinitely.
unit_counterEmission_subMsDurations :: Assertion
unit_counterEmission_subMsDurations = do
    assertEqual "txIdBlockingWait" 5 (txIdBlockingWait counters)
    assertEqual "txPipelineWait"   5 (txPipelineWait   counters)
    assertEqual "txSubmissionWait" 5 (txSubmissionWait counters)
  where
    counters = runSimOrThrow simulation

    -- Two live peers each accumulate three 900 us samples: 5.4 ms over
    -- the two cells, which is 5 ms once the aggregate is converted for
    -- emission; each cell converted on its own would give 2 + 2.
    subMs :: DiffTime
    subMs = 0.0009

    simulation :: forall s. IOSim s TxSubmissionCounters
    simulation = do
      mempool          <- emptyMempool
      sharedTxStateVar <- newSharedTxStateVar
                            (emptySharedTxState :: SharedTxState Int TxId)
      registry         <- newPeerTxRegistry (mkStdGen 7) (pure (const False))
                            :: IOSim s (PeerTxRegistry (IOSim s) Int)
      countersVar      <- newTxSubmissionCountersVar mempty
      let config = defaultTxSubmissionConfigV2
          policy = unsafeMkTxDecisionPolicy config
          -- a peer's samples, then the continuation while it is still live
          peer p k = withPeer policy config (getMempoolReader mempool)
                              sharedTxStateVar registry countersVar (p :: Int)
            $ \PeerTxAPI { applyReceivedTxIds, runNextPeerAction, applySubmittedTxs } -> do
                now <- getMonotonicTime
                -- Every call takes the empty peer state, so the calls are
                -- independent of one another.
                replicateM_ 3 $ do
                  void (applyReceivedTxIds now (Just subMs) 0 [] emptyPeerTxLocalState)
                  void (runNextPeerAction  now (Just subMs) emptyPeerTxLocalState)
                  void (applySubmittedTxs  now subMs [] [] emptyPeerTxLocalState)
                k
      -- Both peers are live at the snapshot, so it sums two cells.
      peer 0 $ peer 1 $ snapshotCountersWith atomically countersVar registry


-- | The replies counted by size: the answers to requests for txids.
bucketed :: TxSubmissionCounters -> Word64
bucketed s = txIdReplies0 s + txIdReplies1 s + txIdReplies2to4 s + txIdReplies5to9 s + txIdReplies10 s

-- | Invariants over the counter snapshots emitted by 'txCountersThreadV2'.
-- Asserts monotonicity of every field, protocol-level causality bounds,
-- agreement of the txid request counters with the @MsgRequestTxIds@
-- messages the inbound driver actually sent, and body accounting
-- (received bounded by requested, classified bounded by received).
--
-- The wire check compares the final snapshot, which 'runTxSubmission'
-- emits after every peer has exited.  A server which exits with an exception
-- can be interrupted between the counter bump in 'runNextPeerAction' and the
-- driver's send, so it may have counted a request which it never sent: when
-- it is cancelled, or when the driver throws, e.g. 'ExceededTimeLimit' while
-- the send waits on a slow channel.  The slack, i.e. how many requests may
-- have been counted but never sent, is the number of such servers
-- ('ServerExceptionExits').  With clean exits only it is 0 and the check is
-- an equality.
prop_counterInvariants :: SimTrace a -> Property
prop_counterInvariants tr =
    let snapshots :: [TxSubmissionCounters]
        snapshots = selectTraceEventsDynamic tr in
        counterexample ("snapshots: " ++ show (length snapshots))
      $ conjoin
          [ counterexample "monotonicity"  (checkMonotonic snapshots)
          , counterexample "causality"     (conjoin (checkCausality       <$> snapshots))
          , counterexample "wire"          (checkWire snapshots)
          , counterexample "body-accounting"
              (conjoin (checkBodyAccounting <$> snapshots))
          ]
  where
    slack :: Word64
    slack = sum [ fromIntegral n
                | ServerExceptionExits n <- selectTraceEventsDynamic tr ]

    counterFields :: [(String, TxSubmissionCounters -> Word64)]
    counterFields =
      [ ("txIdMessagesSent",      txIdMessagesSent)
      , ("txIdsRequested",        txIdsRequested)
      , ("txIdRepliesReceived",   txIdRepliesReceived)
      , ("txIdsReceived",         txIdsReceived)
      , ("txIdReplies0",          txIdReplies0)
      , ("txIdReplies1",          txIdReplies1)
      , ("txIdReplies2to4",       txIdReplies2to4)
      , ("txIdReplies5to9",       txIdReplies5to9)
      , ("txIdReplies10",         txIdReplies10)
      , ("txMessagesSent",        txMessagesSent)
      , ("txsRequested",          txsRequested)
      , ("txRepliesReceived",     txRepliesReceived)
      , ("txsReceived",           txsReceived)
      , ("txsOmitted",            txsOmitted)
      , ("lateBodies",            lateBodies)
      , ("txsAccepted",           txsAccepted)
      , ("txsRejected",           txsRejected)
      , ("txIdBlockingReqsSent",  txIdBlockingReqsSent)
      , ("txIdPipelinedReqsSent", txIdPipelinedReqsSent)
      , ("txIdSlowReqsSent",      txIdSlowReqsSent)
      , ("txIdAckOnlySent",       txIdAckOnlySent)
      , ("txIdsReceivedSlow",     txIdsReceivedSlow)
      , ("txIdBlockingWaitMs",    txIdBlockingWait)
      , ("txPipelineWaitMs",      txPipelineWait)
      , ("txSubmissionWaitMs",    txSubmissionWait)
      ]

    checkMonotonic xs = conjoin
      [ counterexample (name ++ ": " ++ show (f a) ++ " > " ++ show (f b))
          (f a <= f b)
      | (name, f) <- counterFields
      , (a, b)    <- zip xs (drop 1 xs)
      ]

    checkCausality s = conjoin
      [ counterexample "txIdRepliesReceived > txIdMessagesSent"
          (txIdRepliesReceived s <= txIdMessagesSent s)
      , counterexample "txIdSlowReqsSent > txIdMessagesSent"
          (txIdSlowReqsSent s <= txIdMessagesSent s)
      , counterexample "txIdAckOnlySent > txIdPipelinedReqsSent"
          (txIdAckOnlySent s <= txIdPipelinedReqsSent s)
      , counterexample "txIdsReceivedSlow > txIdsReceived"
          (txIdsReceivedSlow s <= txIdsReceived s)
      , counterexample "txRepliesReceived > txMessagesSent"
          (txRepliesReceived s <= txMessagesSent s)
      , counterexample "txIdsReceived > txIdsRequested"
          (txIdsReceived s <= txIdsRequested s)
      , counterexample "txsReceived > txsRequested"
          (txsReceived s <= txsRequested s)
      ]

    -- Only the inbound side sends 'MsgRequestTxIds', so every send event
    -- in the trace is one of ours.
    wire :: [TraceSendRecv (TxSubmission2 Int (Tx Int))]
    wire = map snd wireEvents

    wireEvents :: [(String, TraceSendRecv (TxSubmission2 Int (Tx Int)))]
    wireEvents = selectTraceEventsDynamic tr

    wireBlocking, wirePipelined :: Word64
    wireBlocking  = fromIntegral (length (filter isBlockingRequest  wire))
    wirePipelined = fromIntegral (length (filter isPipelinedRequest wire))

    isBlockingRequest, isPipelinedRequest
      :: TraceSendRecv (TxSubmission2 Int (Tx Int)) -> Bool
    isBlockingRequest
      (TraceSendMsg (AnyMessage (MsgRequestTxIds SingBlocking _ _)))    = True
    isBlockingRequest _                                                 = False
    isPipelinedRequest
      (TraceSendMsg (AnyMessage (MsgRequestTxIds SingNonBlocking _ _))) = True
    isPipelinedRequest _                                                = False

    checkWire [] = counterexample "no final counters snapshot" False
    checkWire snapshots =
      let final = last snapshots in
      conjoin
        [ bounded "txIdBlockingReqsSent"  (txIdBlockingReqsSent final)  wireBlocking
        , bounded "txIdPipelinedReqsSent" (txIdPipelinedReqsSent final) wirePipelined
        , bounded "txIdMessagesSent"      (txIdMessagesSent final)
                                          (wireBlocking + wirePipelined)
        ]

    bounded :: String -> Word64 -> Word64 -> Property
    bounded name counter sent =
        counterexample (name ++ ": counter " ++ show counter
                             ++ ", sent on wire " ++ show sent
                             ++ ", slack " ++ show slack)
      $ sent <= counter && counter <= sent + slack

    checkBodyAccounting s =
        counterexample
          ("accepted + rejected + late > received: "
             ++ show (txsAccepted s, txsRejected s, lateBodies s, txsReceived s))
          (txsAccepted s + txsRejected s + lateBodies s <= txsReceived s)


-- | The times at which the inbound side sent a txid request to each peer,
-- in order, from the wire trace the harness labels by peer.
txIdRequestTimes :: SimTrace a -> Map PeerAddr [Time]
txIdRequestTimes tr =
    Map.fromListWith (flip (++))
      [ (addr, [t])
      | (t, (lbl, TraceSendMsg (AnyMessage MsgRequestTxIds {})))
          <- selectTraceEventsDynamicWithTime tr
               :: [(Time, (String, TraceSendRecv (TxSubmission2 Int (Tx Int))))]
      , Just addr <- [inboundPeer lbl] ]
  where
    inboundPeer lbl = case words lbl of
      ["INBOUND", a] -> Just (read a)
      _              -> Nothing

-- | How many decisions the inbound side made for each peer: every decision
-- traces whether more txs can be requested.
decisionCounts :: SimTrace a -> Map PeerAddr Int
decisionCounts tr =
    Map.fromListWith (+)
      [ (addr, 1 :: Int)
      | PeerInboundTrace addr e <- selectTraceEventsDynamic tr :: [PeerInboundTraceType]
      , isDecision e ]
  where
    isDecision TraceTxInboundCanRequestMoreTxs {}    = True
    isDecision TraceTxInboundCannotRequestMoreTxs {} = True
    isDecision _                                     = False

-- | The peers of a wiring scenario: how many, each with how many txs.
data FastWiring = FastWiring Int Int
  deriving Show

instance Arbitrary FastWiring where
  arbitrary = FastWiring <$> choose (1, 4) <*> choose (20, 40)
  shrink (FastWiring n m) = [ FastWiring n' m | n' <- shrink n, n' >= 1 ]
                         ++ [ FastWiring n m' | m' <- shrink m, m' >= 20 ]

-- | The fast tier through the whole server: with a fast slot for every
-- peer and a long slow cadence, no peer waits the cadence between its txid
-- requests, so each peer's requests follow one another within a fraction
-- of it.  A server that never put its peers in the order would leave them
-- where they start, on the slow tier.
prop_txSubmission_fastTierWired :: FastWiring -> Property
prop_txSubmission_fastTierWired (FastWiring n m) =
    let tr    = runSimTrace (txSubmissionSimulationSettling 30 Set.empty 0 st)
        times = txIdRequestTimes tr
        gaps  = [ (addr, zipWith diffTime (drop 1 ts) ts) | (addr, ts) <- Map.toList times ]
    in counterexample (ppSayTrace tr) $
       counterexample (show gaps) $
       conjoin
         [ counterexample "every peer was asked for txids" (Map.keys times === peers)
         , conjoin [ counterexample ("peer " ++ show addr ++ " made fewer than three requests")
                       (length ts >= 3)
                   | (addr, ts) <- Map.toList times ]
         , conjoin [ counterexample ("peer " ++ show addr ++ " waited the cadence")
                       (all (< cadence / 2) gs)
                   | (addr, gs) <- gaps ]
         , prop_txSubmissionTrace st tr
         ]
  where
    cadence = 5
    peers   = [1 .. n] :: [PeerAddr]
    txsOf p = [ mkTx (p * 100 + i) True | i <- [1 .. m] ]
    st = TxSubmissionState
      { peerMap = Map.fromList
          [ (p, (txsOf p, Just (Positive (SmallDelay 0.1)), Just (Positive (SmallDelay 0.1))))
          | p <- peers ]
      , peerImpairment = Map.empty
      , outboundVersion = maxBound
      , submissionConfig = defaultTxSubmissionConfigV2
      , outboundWindows = Map.empty
      , decisionPolicy = (unsafeMkTxDecisionPolicy defaultTxSubmissionConfigV2)
          { txFastPeers = n, txSourceCount = 0, txSlowCadence = cadence, txSlowJitter = 0 }
      }

-- | A gated slow peer's scenario: the root's stream of txs, the slow
-- peer's cadence in seconds, its own txs, and the delay in seconds after
-- which the holder of the shared tx omits its body, past the slow peer's
-- park.
data GatedPeer = GatedPeer Int Int Int DiffTime
  deriving Show

instance Arbitrary GatedPeer where
  arbitrary = GatedPeer <$> choose (30, 60) <*> choose (10, 60) <*> choose (1, 8)
                        <*> (realToFrac <$> choose (0.5, 5 :: Double))
  shrink (GatedPeer stream cadence own delay) =
       [ GatedPeer stream' cadence own delay | stream' <- shrink stream, stream' >= 30 ]
    ++ [ GatedPeer stream cadence' own delay | cadence' <- shrink cadence, cadence' >= 10 ]
    ++ [ GatedPeer stream cadence own' delay | own' <- shrink own, own' >= 1 ]
    ++ [ GatedPeer stream cadence own (realToFrac d) | d <- shrink (realToFrac delay :: Double), d >= 0.5 ]

-- | A gated slow peer parks on the claimable counter, not on the
-- generation, and wakes for a release: while a root delivers a stream
-- of txs, each accept moving the generation, and a third peer holds a tx
-- the slow peer also advertises, the slow peer waiting out its cadence
-- decides at most once more than it does beside a root with one tx to
-- deliver, a handful of times, not once per accept; the holder's
-- omission releases the lease, and the slow peer delivers the shared tx
-- within seconds of it, not a cadence later; and every tx reaches the
-- mempool.  Two runs, the root streaming and the root with one tx.
prop_txSubmission_gatedPeer :: GatedPeer -> Property
prop_txSubmission_gatedPeer (GatedPeer stream cadence own delay) =
    case (outcome stream, outcome 1) of
      ((tr, Right (decisions, inmp, _)), (_, Right (decisions1, inmp1, _))) ->
        let delivered = [ t | (t, PeerInboundTrace addr (TraceTxInboundAddedToMempool txids _))
                                <- selectTraceEventsDynamicWithTime tr :: [(Time, PeerInboundTraceType)]
                            , addr == slow
                            , shared `elem` txids ]
        in counterexample (ppSayTrace tr)
         $ conjoin
             [ counterexample "the stream did not all reach the mempool"
                 (length inmp === stream + own + 1)
             , counterexample "the one tx did not reach the mempool"
                 (length inmp1 === 1 + own + 1)
             , counterexample ("the slow peer delivered the shared tx at " ++ show delivered
                                 ++ ", the release was at " ++ show delay) $
                 case delivered of
                   [Time t] -> t >= delay && t <= delay + 10
                   _        -> False
             , counterexample ("the slow peer decided " ++ show decisions ++ " times under the stream, "
                                 ++ show decisions1 ++ " times beside one tx")
                 (decisions <= decisions1 + 1)
             ]
      ((tr, Left e), _) -> counterexample (show e) $ counterexample (ppSayTrace tr) False
      (_, (tr, Left e)) -> counterexample (show e) $ counterexample (ppSayTrace tr) False
  where
    root   = 1 :: PeerAddr
    slow   = 2 :: PeerAddr
    holder = 3 :: PeerAddr
    shared = 0 :: TxId
    tx i = mkTx i True
    -- the simulation with the root delivering @n@ txs: its trace, the
    -- slow peer's decisions, the mempool and the final shared state
    outcome n =
      let tr = runSimTrace (txSubmissionSimulationSettling (fromIntegral cadence + 10) (Set.fromList [root, holder]) 0 (st n))
      in ( tr
         , (\(inmp, _, final) -> (Map.findWithDefault 0 slow (decisionCounts tr), inmp, final))
             <$> traceResult True tr )
    st n = TxSubmissionState
      { peerMap = Map.fromList
          [ (root, (map tx [1 .. n], Nothing, Nothing))
            -- a message's travel on the slow peer's channel, so that the
            -- holder leases the shared tx first
          , (slow, ( map tx [1000 .. 1000 + own - 1] ++ [tx shared]
                   , Just (Positive (SmallDelay 0.02))
                   , Just (Positive (SmallDelay 0.02)) ))
            -- the holder keeps the shared key live, leased, until it
            -- omits the body: the slow peer waits out its gate with a
            -- live key it cannot fetch, parked on the claimable counter,
            -- and the omission's release wakes it
          , (holder, ([tx shared], Nothing, Nothing))
          ]
      , peerImpairment = Map.fromList
          [ (root,   noImpairment { impairBodyDelay = Just 0.5 })
          , (holder, noImpairment { impairBodyDelay = Just delay, impairOmitProb = 1, impairSeed = 0 })
          ]
      , outboundVersion = maxBound
      , submissionConfig = defaultTxSubmissionConfigV2
      , outboundWindows = Map.empty
      , decisionPolicy = (unsafeMkTxDecisionPolicy defaultTxSubmissionConfigV2)
          { txFastPeers = 0, txSourceCount = 0, txSlowCadence = fromIntegral cadence, txSlowJitter = 0
            -- one fetch at a time and no stuck-entry bump before the
            -- holder's omission: the release is the only way to the
            -- shared tx while the root streams
          , txInflightMultiplicity = 1, inflightTimeout = fromIntegral cadence }
      }

-- | A peer fetches a tx whose inflight cap other peers' unanswered
-- requests fill once the cap has doubled, and all its txs reach the
-- mempool soon after.  The default policy; four peers leave their
-- requests unanswered, twice the policy's cap: the policy's two slots go
-- out a lease's spacing apart, the doubling's two at one instant, and
-- the next doubling's lets the peer in.
unit_txSubmission_stuckCapDoubles :: Assertion
unit_txSubmission_stuckCapDoubles =
    case stuckCapDeliveries defaultPolicy of
      Left e -> assertFailure e
      Right (requests, deliveries) -> do
        assertEqual ("the requests for the shared tx by instant, from "
                       ++ show requests)
                    [[2], [3], [4, 5], [1]]
                    [ List.sort (map snd g)
                    | g <- List.groupBy ((==) `on` fst) requests ]
        assertEqual "peer 1's txs in the mempool"
                    (Set.fromList stuckCapTxIds)
                    (Set.fromList (concatMap snd deliveries))
        assertBool ("peer 1's deliveries: " ++ show deliveries)
                   (all ((<= Time 3) . fst) deliveries)
  where
    defaultPolicy = unsafeMkTxDecisionPolicy defaultTxSubmissionConfigV2

-- | The control of 'unit_txSubmission_stuckCapDoubles': with no bump
-- inside the run, peer 1 waits for the unanswered requests to end.
unit_txSubmission_stuckCapControl :: Assertion
unit_txSubmission_stuckCapControl =
    case stuckCapDeliveries noBump of
      Left e -> assertFailure e
      Right (_, deliveries) ->
        assertBool ("peer 1's deliveries: " ++ show deliveries)
                   (not (null deliveries) && all ((> Time 5) . fst) deliveries)
  where
    noBump = (unsafeMkTxDecisionPolicy defaultTxSubmissionConfigV2)
               { inflightTimeout = 1000 }

-- | The txs peer 1 offers in 'stuckCapDeliveries', the shared one first.
stuckCapTxIds :: [TxId]
stuckCapTxIds = stuckCapShared : [1001 .. 1005]

-- | The tx the other peers of 'stuckCapDeliveries' advertise as well.
stuckCapShared :: TxId
stuckCapShared = 0

-- | The requests for the tx peer 1 advertises first, by time and peer,
-- and the times at which peer 1's txs reached the mempool, beside four
-- peers that leave their requests for that tx unanswered for nine
-- seconds.
stuckCapDeliveries :: TxDecisionPolicy
                   -> Either String ([(Time, PeerAddr)], [(Time, [TxId])])
stuckCapDeliveries policy =
    case traceResult True tr of
      Left e  -> Left (show e ++ "\n" ++ ppSayTrace tr)
      Right _ -> Right
        ( [ (t, addr)
          | (t, PeerInboundTrace addr (TraceTxInboundRequestTxs txids)) <- events
          , shared `elem` txids ]
        , [ (t, txids)
          | (t, PeerInboundTrace addr (TraceTxInboundAddedToMempool txids _)) <- events
          , addr == fetcher ] )
  where
    events  = selectTraceEventsDynamicWithTime tr :: [(Time, PeerInboundTraceType)]
    fetcher = 1 :: PeerAddr
    shared = stuckCapShared
    tx i = mkTx i True
    unanswering = noImpairment { impairBodyDelay = Just 9, impairOmitProb = 1 }
    travel d = Just (Positive (SmallDelay d))
    tr = runSimTrace (txSubmissionSimulationSettling 120 Set.empty 0 st)
    st = TxSubmissionState
      { peerMap = Map.fromList
          -- peer 1 advertises after the first two of the others
          -- requested the tx
          [ (fetcher, (map tx stuckCapTxIds, travel 0.4, travel 0.4))
          , (2, ([tx shared], Nothing, Nothing))
          , (3, ([tx shared], travel 0.02, Nothing))
          , (4, ([tx shared], travel 0.3, travel 0.3))
          , (5, ([tx shared], travel 0.3, travel 0.3))
          ]
      , peerImpairment = Map.fromList [ (p, unanswering) | p <- [2 .. 5] ]
      , outboundVersion = maxBound
      , submissionConfig = defaultTxSubmissionConfigV2
      , outboundWindows = Map.empty
      , decisionPolicy = policy
      }

-- | How far a body's size is from the advertised one, in bytes, and
-- whether the body is the larger: up to twice the tolerance and one, the
-- tolerance itself and one over drawn often, so both edges are reached.
data SizeSlack = SizeSlack Int Bool
  deriving Show

instance Arbitrary SizeSlack where
  arbitrary = SizeSlack <$> frequency [ (1, elements [tolerance, tolerance + 1])
                                      , (1, choose (0, 2 * tolerance + 1)) ]
                        <*> arbitrary
    where tolerance = fromIntegral const_MAX_TX_SIZE_DISCREPANCY
  shrink (SizeSlack slack larger) =
       [ SizeSlack slack' larger | slack' <- shrink slack ]
    ++ [ SizeSlack slack False | larger ]

-- | The inbound takes a body whose size is within
-- 'const_MAX_TX_SIZE_DISCREPANCY' of the advertised one, either way, and
-- ends the peer with a size error on one further off: a lone peer's valid
-- tx reaches the mempool exactly when its body is within the tolerance,
-- and the trace carries the size error exactly when it is not.
prop_txSubmission_sizeTolerance :: SizeSlack -> Property
prop_txSubmission_sizeTolerance (SizeSlack slack larger) =
    checkCoverage $
    cover 10 (slack == tolerance) "at the tolerance" $
    cover 10 (slack == tolerance + 1) "one over" $
    cover 30 (not larger) "a body smaller than advertised" $
    case traceResult True tr of
      Left e -> counterexample (show e) $ counterexample (ppSayTrace tr) False
      Right (inmp, _, _) ->
        counterexample (ppSayTrace tr) $
             counterexample ("in the mempool: " ++ show (map getTxId inmp))
               ((getTxId tx `elem` map getTxId inmp) === tolerated)
        .&&. counterexample ("size errors: " ++ show (length sizeErrors))
               (not (null sizeErrors) === not tolerated)
  where
    tolerance  = fromIntegral const_MAX_TX_SIZE_DISCREPANCY :: Int
    tolerated  = slack <= tolerance
    advertised = 1000 :: SizeInBytes
    body | larger    = advertised + fromIntegral slack
         | otherwise = advertised - fromIntegral slack
    tx = Tx { getTxId = 1, getTxSize = body, getTxAdvSize = advertised
            , getTxValid = True, getTxParent = Nothing }
    -- the one exchange is over in a second; settled ten seconds after it
    tr = runSimTrace (txSubmissionSimulationSettling 10 Set.empty 0 st)
    sizeErrors = [ () | PeerInboundTrace _ (TraceTxInboundError ProtocolErrorTxSizeError {})
                          <- selectTraceEventsDynamic tr :: [PeerInboundTraceType] ]
    st = TxSubmissionState
      { peerMap = Map.singleton 1 ([tx], Nothing, Nothing)
      , peerImpairment = Map.empty
      , outboundVersion = maxBound
      , submissionConfig = defaultTxSubmissionConfigV2
      , outboundWindows = Map.empty
      , decisionPolicy = unsafeMkTxDecisionPolicy defaultTxSubmissionConfigV2
      }

-- | For each tx of a lone peer, in advertisement order, whether it is
-- advertised with a size of zero: none, or any mix.
newtype ZeroSized = ZeroSized [Bool]
  deriving Show

instance Arbitrary ZeroSized where
  arbitrary = do
    n <- choose (1, 30)
    ZeroSized <$> frequency
      [ (1, pure (replicate n False))
      , (3, vectorOf n (frequency [(1, pure True), (9, pure False)]))
      ]
  shrink (ZeroSized zs) = [ ZeroSized zs' | zs' <- shrink zs, not (null zs') ]

-- | The inbound ends a peer which advertises a txid with a size of zero,
-- at the txid reply which carries it, with an error naming that reply's
-- txids of size zero. No txid of that reply or a later one is requested.
-- A blocking request is sent with nothing left unacknowledged, so when
-- its reply carries the zero, exactly the txs of the replies before it
-- were requested and are in the mempool; a zero in a pipelined reply may
-- overtake bodies still to request or submit, which leaves a prefix.
-- Without a zero every tx is requested and delivered. The bodies are
-- within the size tolerance of zero, so no size check on a body would end
-- the peer; three txs fill a body batch, so txid requests are pipelined.
prop_txSubmission_zeroSizeAdvertised :: Property
prop_txSubmission_zeroSizeAdvertised = property $ \(ZeroSized zeros) ->
  let
    txs = [ Tx { getTxId = txid
               , getTxSize = if zero then 10 else 1000
               , getTxAdvSize = if zero then 0 else 1000
               , getTxValid = True, getTxParent = Nothing }
          | (txid, zero) <- zip [1 ..] zeros ]
    isZero tx = getTxAdvSize tx == 0

    -- the exchanges are over in seconds; settled ten seconds after them
    tr = runSimTrace (txSubmissionSimulationSettling 10 Set.empty 0 st)
    events = selectTraceEventsDynamic tr :: [PeerInboundTraceType]
    errors = [ e | PeerInboundTrace _ (TraceTxInboundError e) <- events ]
    requested =
      concat [ txids
             | PeerInboundTrace _ (TraceTxInboundRequestTxs txids) <- events ]

    -- The txid replies the outbound sent, in order: whether the request
    -- was blocking, and the txs advertised.
    replies :: [(Bool, [Tx Int])]
    replies = go txs
      [ (blocking, n)
      | PeerOutboundRequest _ (RequestTxIds blocking _ _ _ n)
          <- selectTraceEventsDynamic tr :: [PeerOutboundRequest Int]
      ]
      where
        go _    []                      = []
        go rest ((blocking, n) : more) =
          let (reply, rest') = splitAt n rest in
          (blocking, reply) : go rest' more

    (clean, dirty) = break (any isZero . snd) replies
    before    = map getTxId (concatMap snd clean)
    zeroReply = case dirty of { r : _ -> Just r; [] -> Nothing }
    expectedErrors =
      [ ProtocolErrorTxSizeZero [ getTxId tx | tx <- reply, isZero tx ]
      | (_, reply) <- take 1 dirty ]

    st = TxSubmissionState
      { peerMap = Map.singleton 1 (txs, Nothing, Nothing)
      , peerImpairment = Map.empty
      , outboundVersion = maxBound
      , submissionConfig = defaultTxSubmissionConfigV2
      , outboundWindows = Map.empty
      , decisionPolicy =
          (unsafeMkTxDecisionPolicy defaultTxSubmissionConfigV2)
            { txsSizePerBatch = 3000 }
      } in
    checkCoverage $
    cover 20 (null zeroReply) "no txid of size zero" $
    cover 10 (fmap fst zeroReply == Just True)
      "a txid of size zero in a blocking reply" $
    cover 5 (fmap fst zeroReply == Just False)
      "a txid of size zero in a pipelined reply" $
    case traceResult True tr of
      Left e -> counterexample (show e) $ counterexample (ppSayTrace tr) False
      Right (inmp, _, _) ->
        let inIds = map getTxId inmp in
        counterexample (ppSayTrace tr) $
        counterexample
          ("replies: " ++ show (map (fmap (map getTxId)) replies)) $
        counterexample ("requested: " ++ show requested) $
        counterexample ("in the mempool: " ++ show inIds) $
             counterexample "errors" (errors === expectedErrors)
        .&&. case zeroReply of
               Nothing ->
                      requested === map getTxId txs
                 .&&. inIds === map getTxId txs
               Just (True, _) ->
                      requested === before
                 .&&. inIds === before
               Just (False, _) ->
                      counterexample "requested past the reply with a zero"
                        (requested `List.isPrefixOf` before)
                 .&&. counterexample "in the mempool, never requested"
                        (inIds `List.isPrefixOf` requested)

-- | The validity of a lone peer's txs, up to three batches' worth: all
-- valid, all invalid, a burst of invalid ones then valid ones, or any
-- mix.
newtype Validities = Validities [Bool]
  deriving Show

instance Arbitrary Validities where
  arbitrary = do
    n <- choose (1, 30)
    Validities <$> frequency
      [ (1, pure (replicate n True))
      , (1, pure (replicate n False))
      , (2, do k <- choose (1, n); pure (replicate k False ++ replicate (n - k) True))
      , (3, vectorOf n arbitrary)
      ]
  shrink (Validities vs) = [ Validities vs' | vs' <- shrink vs, not (null vs') ]

-- | The score through the simulation, batch by batch: a lone peer's txs,
-- each valid or not as drawn, are submitted in the batches the server
-- makes of them, each read from the trace with its accepts and
-- rejections, and each batch takes 'scoreAcceptDecrement' per accept off
-- the score it finds, no further than zero, then adds its own
-- rejections, capped at 'scoreMax'; with no decay the final score is
-- that fold.  So a stream of valid bodies leaves zero, one of invalid
-- bodies its own count, a burst followed by accepts what the accepts
-- leave, and a mixed batch after a score keeps its own rejections whole.
-- Every body is counted once, and the batches hold several bodies: a
-- fetch budget that submitted them one by one would show as coverage
-- lost, not as a wrong score.
prop_score_batches :: Validities -> Property
prop_score_batches (Validities valid) =
    checkCoverage $
    cover 10 (and valid) "every body valid" $
    cover 10 (not (or valid)) "every body invalid" $
    cover 20 (any mixed (drop 1 batches)) "a mixed batch after an earlier one" $
    cover 5 (expected == 0 && not (and valid)) "rejections forgiven to zero" $
    cover 20 (expected > 0) "a score left" $
    cover 50 (any ((> 1) . size) batches) "a batch of several bodies" $
    counterexample ("batches " ++ show batches ++ ", final scores " ++ show finalScores) $
         counterexample "every body accepted or rejected once"
           ((sum (map fst batches), sum (map snd batches)) === (length (filter id valid), length (filter not valid)))
    .&&. counterexample "the score, the fold over the batches"
           (Map.findWithDefault 0 1 finalScores === expected)
  where
    config   = defaultTxSubmissionConfigV2
    policy   = (unsafeMkTxDecisionPolicy config) { scoreRate = 0 }
    mixed (accepted, rejected) = accepted > 0 && rejected > 0
    size  (accepted, rejected) = accepted + rejected
    -- the specification, batch by batch
    step score (accepted, rejected) =
      min (scoreMax policy)
          (max 0 (score - fromIntegral accepted * scoreAcceptDecrement policy) + fromIntegral rejected)
    expected = foldl step 0 batches :: Double
    st = TxSubmissionState
      { peerMap = Map.singleton 1 ([ mkTx i v | (i, v) <- zip [0 ..] valid ], Nothing, Nothing)
      , peerImpairment = Map.empty
      , outboundVersion = maxBound
      , submissionConfig = config
      , outboundWindows = Map.empty
      , decisionPolicy = policy
      }
    -- the exchanges are over in seconds; settled half a minute after them
    tr = runSimTrace (void (txSubmissionSimulationSettling 30 Set.empty 0 st))
    finalScores = peerFinalScore tr
    -- the batches as submitted, each with its accepts and rejections, in order
    batches = [ (ptxcAccepted c, ptxcRejected c)
              | PeerInboundTrace 1 (TraceTxSubmissionProcessed c) <- events ]
    events :: [PeerInboundTraceType]
    events = Trace.toList (traceSelectTraceEventsDynamic tr)

-- | Tests overall tx submission semantics. The properties checked in this
-- property test are the same as for tx submission v1. We need this to know we
-- didn't regress.  Runs with fast and slow peers together often enough to
-- see them side by side, with every peer on the slow tier and no source
-- rule (the gate spaces the txid requests, and every valid tx must still
-- reach the mempool), and with a mempool stall from the start: none,
-- shorter than the retention or past any retention, five minutes; every
-- valid tx must still reach the mempool afterwards, so no txid may be
-- acknowledged unfetched while its peer waits for room.
--
prop_txSubmission :: Regime -> TxSubmissionState -> Property
prop_txSubmission (Regime allSlow stall0) st0@TxSubmissionState { peerMap = peers, decisionPolicy = policy0 } =
      cover 5 (not allSlow && 0 < txFastPeers policy && txFastPeers policy < Map.size peers)
              "fast and slow peers together"
    $ cover 15 allSlow "every peer slow"
    $ cover 10 (0 < stall && stall < bufferedTxsMinLifetime policy) "a stall shorter than the retention"
    $ cover 10 (stall >= bufferedTxsMinLifetime policy && stall > 0) "a stall past the retention"
    $ prop_txSubmissionStalled stall st
  where
    policy | allSlow   = policy0 { txFastPeers = 0, txSlowCadence = 0.1, txSlowJitter = 0.2, txSourceCount = 0 }
           | otherwise = policy0
    st    = st0 { decisionPolicy = policy }
    stall = stallFor policy stall0

-- | The regime a run is under: the tiers as the policy has them or every
-- peer slow, and the mempool stall it starts under: none most of the time,
-- else a share of the policy's retention lifetime, or five minutes, past
-- any.
data Regime = Regime Bool Stall
  deriving Show

instance Arbitrary Regime where
  arbitrary = Regime <$> frequency [ (3, pure False), (1, pure True) ] <*> arbitrary
  shrink (Regime allSlow stall) =
       [ Regime False stall | allSlow ]
    ++ [ Regime allSlow stall' | stall' <- shrink stall ]

-- | The mempool stall a run starts under.
data Stall = NoStall | StallShare Double | StallLong
  deriving Show

instance Arbitrary Stall where
  arbitrary = frequency [ (3, pure NoStall), (1, StallShare <$> choose (0.1, 0.9)), (1, pure StallLong) ]
  shrink NoStall        = []
  shrink (StallShare _) = [NoStall]
  shrink StallLong      = [NoStall, StallShare 0.5]

-- | The stall's length under a policy.
stallFor :: TxDecisionPolicy -> Stall -> DiffTime
stallFor _      NoStall        = 0
stallFor policy (StallShare f) = realToFrac f * bufferedTxsMinLifetime policy
stallFor _      StallLong      = 300


-- | The slow tier's txid counter against the policy: a slow request yields
-- at most the request cap of ids, and with no fast tier to be had (no coin
-- slots, no source rule; the simulation has no local roots) every id
-- received came on the slow tier.
prop_tierCounterBounds :: TxDecisionPolicy -> TxSubmissionConfig -> SimTrace a -> Property
prop_tierCounterBounds policy config tr =
    conjoin
      [ counterexample ("txIdsReceivedSlow " ++ show (txIdsReceivedSlow s)
                          ++ " > txIdSlowReqsSent " ++ show (txIdSlowReqsSent s)
                          ++ " * cap " ++ show cap)
          (txIdsReceivedSlow s <= txIdSlowReqsSent s * cap)
      .&&. (if allSlow
               then counterexample ("every peer slow, yet txIdsReceivedSlow "
                                      ++ show (txIdsReceivedSlow s) ++ " /= txIdsReceived "
                                      ++ show (txIdsReceived s))
                      (txIdsReceivedSlow s === txIdsReceived s)
               else property True)
      .&&. counterexample "reply sizes exceed the replies"
             (bucketed s <= txIdRepliesReceived s)
      .&&. counterexample "replies beyond the reply sizes and the requests for acknowledgements alone"
             (txIdRepliesReceived s <= bucketed s + txIdAckOnlySent s)
      | s <- selectTraceEventsDynamic tr :: [TxSubmissionCounters]
      ]
  where
    cap     = fromIntegral (getNumTxIdsToReq (maxNumTxIdsToRequest config))
    allSlow = txFastPeers policy == 0 && txSourceCount policy == 0

prop_txSubmissionStalled :: DiffTime -> TxSubmissionState -> Property
prop_txSubmissionStalled mempoolStall st =
    prop_txSubmissionTrace st (runSimTrace (txSubmissionSimulationStalled mempoolStall st))

-- | 'prop_txSubmission' for the given simulation trace of the state.
prop_txSubmissionTrace :: TxSubmissionState
                       -> SimTrace ([Tx Int], [[Tx Int]], SharedTxState PeerAddr TxId)
                       -> Property
prop_txSubmissionTrace st@TxSubmissionState { peerMap = peers } tr =
    let numPeersWithWronglySizedTx :: Int
        numPeersWithWronglySizedTx =
          foldr
            (\(txs, _, _) r ->
              case List.find (\tx -> getTxSize tx /= getTxAdvSize tx) txs of
                Just {} -> r + 1
                Nothing -> r
            ) 0 peers
    in
        label ("number of peers: " ++ renderRanges 3 (Map.size peers))
      . label ("number of txs: "
              ++
              renderRanges 10
                ( Set.size
                . foldMap (Set.fromList . (\(txs, _, _) -> getTxId <$> txs))
                $ Map.elems peers
                ))
      . label ("number of peers with wrongly sized tx: "
             ++ show numPeersWithWronglySizedTx)
      $ case traceResult True tr of
         Left e ->
             counterexample (show e)
           . counterexample (ppSayTrace tr)
           $ False
         Right (inmp, outmps, finalState) ->
             counterexample (ppSayTrace tr)
           $ conjoin (validate inmp `map` outmps)
             .&&. prop_counterInvariants tr
             .&&. prop_tierCounterBounds (decisionPolicy st) (submissionConfig st) tr
             .&&. prop_sharedStateClean finalState
  where
    -- | Asserts that every txid produced is present in the consumer set.
    -- On failure the counterexample names the missing txids so the
    -- diagnostic points directly at what's wrong.
    checkMempools :: [Tx Int] -> [Tx Int] -> Property
    checkMempools consumer producer =
      let producer' = Set.fromList (getTxId <$> producer)
          consumer' = Set.fromList (getTxId <$> consumer)
          missing   = producer' `Set.difference` consumer' in
        counterexample ("missing from inbound mempool: " ++ show (Set.toList missing))
      $ Set.null missing

    validate :: [Tx Int] -- the inbound mempool
             -> [Tx Int] -- one of the outbound mempools
             -> Property
    validate inmp outmp =
       let outUniqueTxIds = nubBy (on (==) getTxId) outmp
           outValidTxs    = filterValidTxs outmp in
         counterexample ("inbound mempool: "  ++ show (getTxId <$> inmp))
       . counterexample ("outbound mempool: " ++ show (getTxId <$> outmp))
       $ case ( length outUniqueTxIds == length outmp
              , length outValidTxs    == length outmp
              ) of
         (True, True) ->
             counterexample
               "case (unique-txids, all-valid): every valid tx must reach inbound"
           $ checkMempools inmp outValidTxs

         (True, False) | Nothing <- List.find (\tx -> getTxAdvSize tx /= getTxSize tx) outmp ->
             counterexample
               "case (unique-txids, has-invalid, sizes-match): every valid tx must reach inbound"
           $ checkMempools inmp outValidTxs

         (True, False) ->
             -- One tx has a wrong advertised size: the peer is cheating, no
             -- guarantee on how much we download.
             counterexample
               "case (unique-txids, has-invalid, has-size-mismatch): peer cheating, no guarantee"
           $ property True

         (False, True) ->
             counterexample
               "case (duplicate-txids, all-valid): some version of every valid txid must reach inbound"
           $ checkMempools inmp (filterValidTxs outUniqueTxIds)

         (False, False) ->
           -- If we are presented with a stream of valid and invalid Txs with
           -- duplicate txids we're content with completing the protocol
           -- without error.
           property True


-- | With `TxOutboundV_2` a peer's outbound can have a smaller window than
-- the inbound's, and clamps the inbound's requests to it (see
-- `traceOutboundRequests`).  A non-blocking request always acknowledges
-- something (see `pickRequestTxIdsAction`), so once the peer applies the
-- acknowledgement its window has room for at least that many txids: no
-- request is clamped to zero, and an empty reply means the peer has
-- nothing new rather than no room, so the inbound needs no back-off.
--
prop_txSubmission_windowMismatch :: TxSubmissionState -> Property
prop_txSubmission_windowMismatch st =
    let tr = runSimTrace (txSubmissionSimulation st)
        requests :: [PeerOutboundRequest PeerAddr]
        requests = selectTraceEventsDynamic tr
        events = [ event | PeerOutboundRequest _ (RequestTxIds _ _ _ event _)
                             <- requests ]
    -- The requests are checked as the simulation produces them: an inbound
    -- which polls with requests that acknowledge nothing fails here rather
    -- than grow the trace without bound.
    in case List.find violation requests of
         Just request ->
           counterexample ("a non-blocking request acknowledged nothing or "
                           ++ "was clamped to zero: " ++ show request)
           False
         Nothing ->
             checkCoverage
           . cover 10 (Clamped `elem` events) "clamped"
           . cover 10 (any requestsTxIds requests) "non-blocking request for txids"
           . tabulate "MsgRequestTxIds" (show <$> events)
           $ case traceResult True tr of
               Left e ->
                   counterexample (show e)
                 . counterexample (ppSayTrace tr)
                 $ False
               Right _ -> property True
  where
    violation :: PeerOutboundRequest PeerAddr -> Bool
    violation (PeerOutboundRequest _ (RequestTxIds blocking ackNo _ event _)) =
      (not blocking && ackNo == 0) || event == ClampedToZero
    violation _ = False

    requestsTxIds :: PeerOutboundRequest PeerAddr -> Bool
    requestsTxIds (PeerOutboundRequest _ (RequestTxIds False _ reqNo _ _)) =
      reqNo > 0
    requestsTxIds _ = False

-- | Reuse the application property while exercising acknowledgement-only
-- requests, which the production inbound scheduler normally suppresses.
--
-- The impairment consumes the reply to each acknowledgement-only request
-- itself, so the property checks that reply here: it must be empty, otherwise
-- the outbound's window and the inbound's would drift apart.  The outbound
-- requests are traced after the split; a split is witnessed by its second
-- half, a non-blocking request for txids that acknowledges nothing, which
-- our inbound never sends (the gate's requests for acknowledgements alone
-- are the first half's shape, so they cannot witness one).
prop_txSubmission_splitAcknowledgements :: TxSubmissionState -> Property
prop_txSubmission_splitAcknowledgements st@TxSubmissionState{peerMap} =
    let st' = st {
                peerImpairment =
                  -- use `impairmentSplitAcknowledgements` for all peers
                  impairmentSplitAcknowledgements <$ peerMap
              }
        tr  = runSimTrace (txSubmissionSimulation st')
        -- lengths of the replies to acknowledgement-only requests;
        -- `selectTraceEventsDynamic'` doesn't throw if the simulation failed,
        -- `prop_txSubmission` reports that
        ackOnly :: [Int]
        ackOnly = [ n
                  | PeerOutboundRequest _ (RequestTxIds False ack 0 _ n)
                    <- selectTraceEventsDynamic' tr
                       :: [PeerOutboundRequest PeerAddr]
                  , ack > 0 ]
        -- the second halves: requests for txids acknowledging nothing
        splits :: Int
        splits = length [ ()
                        | PeerOutboundRequest _ (RequestTxIds False 0 req _ _)
                          <- selectTraceEventsDynamic' tr
                             :: [PeerOutboundRequest PeerAddr]
                        , req > 0 ]
    in checkCoverage
     . cover 25 (splits > 0) "split happened"
     . tabulate "splits per run" [renderRanges 5 splits]
     $ counterexample "acknowledgement-only request got a non-empty reply"
         (all (== 0) ackOnly)
       .&&. prop_txSubmissionTrace st' tr


-- | This test checks that all txs are downloaded from all available peers if
-- available.
--
-- TODO: have we generated enough outbound mempools which interact in interesting
-- ways?
prop_txSubmission_inflight :: TxSubmissionState
                           -> Property
prop_txSubmission_inflight st@TxSubmissionState { peerMap = state,
                                                  decisionPolicy = policy
                                                } =
  let maxRepeatedValidTxs = Map.foldr (\(txs, _, _) r -> foldr fn r txs)
                                      Map.empty
                                      state
      hasInvalidSize =
          isJust
        $ List.find (\(txs, _, _) ->
                    isJust $ List.find (\tx -> getTxAdvSize tx /= getTxSize tx) txs
                  )
                  state
      trace = runSimTrace (txSubmissionSimulation st)
      pTrace = ppSayTrace trace
  in case traceResult True trace of
       Left err -> counterexample pTrace
                 $ counterexample (show err)
                 $ property False
       Right (inmp, _, finalState) ->
         let resultRepeatedValidTxs =
               foldr fn Map.empty inmp
         in label (if hasInvalidSize then "has wrongly sized tx" else "has no wrongly sized tx")
          . counterexample pTrace
          . counterexample ("hasInvalidSize: " <> show hasInvalidSize)
          . counterexample ("Result valid [(txid, repeated)]:\n" <> show resultRepeatedValidTxs)
          . counterexample ("Testcase max valid [(txid, repeated)]:\n" <> show maxRepeatedValidTxs)
          . (\p -> p .&&. prop_counterInvariants trace
                     .&&. prop_sharedStateClean finalState)
          . conjoin . Map.elems $ if hasInvalidSize
              then merge (mapMissing \_txid _left  -> error "impossible")
                         (mapMissing \_txid _right -> True)
                         (zipWithMatched \_txid left right ->
                             left <= right `min` inflightLimit)
                         resultRepeatedValidTxs
                         maxRepeatedValidTxs
              else merge (mapMissing \_txid _left  -> error "impossible")
                         (mapMissing \_txid _right -> False)
                         (zipWithMatched \_txid left right ->
                             left <= right `min` inflightLimit)
                         resultRepeatedValidTxs
                         maxRepeatedValidTxs
  where
    -- Loosened from txInflightMultiplicity to account for the per-tx
    -- 'currentMaxInflightMultiplicity' bumps that fire when a peer holds
    -- a lease past 'inflightTimeout'. Each peer can contribute at most one
    -- bump per stuck claim, so 'cap + peers' is a safe static upper bound.
    inflightLimit = txInflightMultiplicity policy + Map.size state

    -- we work with txid's because a repeated tx may have different advertised/actual
    -- byte size by different peers in this test, but otherwise multiplicity
    -- should be determined by txid.
    fn :: Tx TxId -> Map TxId Int -> Map TxId Int
    fn tx r' -- | getTxAdvSize tx /= getTxSize tx
             -- = empty
             -- ^ that is too severe
             | getTxValid tx
             = Map.alter (Just . maybe 1 succ) (getTxId tx) r'
             | otherwise
             = r'


-- | Resilience to per-peer impairment. With a non-empty subset of peers
-- wrapped in any combination of 'omitBodies' and 'delayBodies', every tx
-- contributed by a well-behaved peer must still reach the inbound mempool.
-- Exercises V2's cross-peer retry path (omission) and stuck-leaseholder
-- bump path (delay).  The inbound side must raise
-- 'ProtocolErrorTxSizeTooLarge' for, and only for, the peers which advertise
-- a txid above 'max_TX_SIZE'.
--
-- Contributions from an impaired peer are not asserted: omitted bodies
-- may never reach the mempool, and severely delayed bodies may not arrive
-- before the simulation terminates.
-- | A 'TxSubmissionState' carrying the additional invariants required by
-- 'prop_txSubmission_resilientToImpairment': at least two peers, with a
-- non-empty proper subset of them assigned an 'Impairment'.
newtype TxSubmissionImpairmentState =
    TxSubmissionImpairmentState
      { unTxSubmissionImpairmentState :: TxSubmissionState }
  deriving (Eq, Show)

instance Arbitrary TxSubmissionImpairmentState where
  arbitrary = do
    base <- arbitrary `suchThat` ((>= 2) . Map.size . peerMap)
    imp  <- genImpairment (Map.keys (peerMap base))
    pure $ TxSubmissionImpairmentState base { peerImpairment = imp }

  shrink (TxSubmissionImpairmentState st) =
       [ TxSubmissionImpairmentState st' { peerImpairment = imp' }
       | st' <- shrink st
       , Map.size (peerMap st') >= 2
       , let imp' = Map.restrictKeys (peerImpairment st)
                                     (Map.keysSet (peerMap st'))
       , not (Map.null imp')
       , Map.size imp' < Map.size (peerMap st')
       ]
    ++ [ TxSubmissionImpairmentState st { peerImpairment = imp' }
       | imp' <- shrinkImpairmentMap (peerImpairment st)
       , not (Map.null imp')
       ]

validTxSubmissionImpairmentState :: TxSubmissionImpairmentState -> Bool
validTxSubmissionImpairmentState (TxSubmissionImpairmentState st) =
     validTxSubmissionState st
  && Map.size (peerMap st) >= 2
  && not (Map.null (peerImpairment st))
  && Map.size (peerImpairment st) < Map.size (peerMap st)
  && all validImpairment (Map.elems (peerImpairment st))

-- Pick a non-empty proper subset of peers to impair, each given some
-- mix of body delay, per-body omission, txid-overflow, or unrequested
-- body injection.
genImpairment :: [Int] -> Gen (Map Int Impairment)
genImpairment addrs
  | length addrs < 2 = pure Map.empty
  | otherwise = do
      n        <- choose (1, length addrs - 1)
      shuffled <- shuffle addrs
      let impaired = take n shuffled
      imps <- traverse (const genOneImpairment) impaired
      pure (Map.fromList (zip impaired imps))

shrinkImpairmentMap :: Map Int Impairment -> [Map Int Impairment]
shrinkImpairmentMap m =
     [ Map.delete k m | Map.size m > 1, k <- Map.keys m ]
  ++ [ Map.insert k imp' m
     | (k, imp) <- Map.toList m
     , imp' <- shrinkImpairment imp
     ]

-- | Resilience to impaired peers: the well-behaved peers' valid txs reach
-- the mempool, no txid nobody advertised leaks in, the counters stay
-- consistent and the shared state is reclaimed; and the inbound answers
-- each kind of impairment as it should: an oversized txid ends the peer
-- with a size error, and a reply carrying a body twice, beside every
-- body asked for or in place of one, is rejected whole as a body not
-- requested, so no tx only that peer carries reaches the mempool.
prop_txSubmission_resilientToImpairment :: TxSubmissionImpairmentState
                                        -> Property
prop_txSubmission_resilientToImpairment
    (TxSubmissionImpairmentState st)
    =
    let imp       = peerImpairment st
        allAddrs  = Map.keysSet (peerMap st)
        wbAddrs   = allAddrs `Set.difference` Map.keysSet imp
        wbPeerTxs = [ txs | addr <- Set.toList wbAddrs
                          , let (txs, _, _) = peerMap st Map.! addr ]
        idsOf addr = let (txs, _, _) = peerMap st Map.! addr in Set.fromList (getTxId <$> txs)
        allOutIds = Set.unions (map idsOf (Set.toList allAddrs))
        tr        = runSimTrace (txSubmissionSimulation st)
        events    = selectTraceEventsDynamic tr :: [PeerInboundTraceType]
        -- every peer has a tx to advertise, so the first (blocking) reply of
        -- an 'impairOversizedTxIds' peer always carries an oversized txid
        oversizedAddrs = Map.keysSet (Map.filter impairOversizedTxIds imp)
        sizeErrorAddrs = Set.fromList
          [ addr | PeerInboundTrace addr (TraceTxInboundError ProtocolErrorTxSizeTooLarge {}) <- events ]
        -- a duplicate-body peer asked for bodies doubles its first reply,
        -- which is rejected as a body not requested; the txids only it
        -- carries never reach the mempool (a shrunk state may give
        -- another peer the same txid, which that peer delivers)
        duplicateAddrs = Map.keysSet (Map.filter (isJust . impairDuplicateBody) imp)
        askedAddrs     = Set.fromList
          [ addr | PeerInboundTrace addr (TraceTxInboundRequestTxs (_ : _)) <- events ]
        notRequestedAddrs = Set.fromList
          [ addr | PeerInboundTrace addr (TraceTxInboundError ProtocolErrorTxNotRequested) <- events ]
        duplicateAsked = duplicateAddrs `Set.intersection` askedAddrs
        exclusiveOf addr = idsOf addr `Set.difference` Set.unions [ idsOf a | a <- Set.toList allAddrs, a /= addr ]
        duplicateOwn   = Set.unions (map exclusiveOf (Set.toList duplicateAddrs))
    in label ("impaired peers: "     ++ show (Map.size imp))
     $ label ("well-behaved peers: " ++ show (Set.size wbAddrs))
     $ tabulate "impairment kind" (kindOf <$> Map.elems imp)
     $ checkCoverage
     $ cover 10 (not (Set.null duplicateAsked)) "a duplicate-body peer asked for bodies"
     $ case traceResult True tr of
         Left e -> counterexample (show e)
                 . counterexample (ppSayTrace tr)
                 $ False
         Right (inmp, _, finalState) ->
             let inIds = Set.fromList (getTxId <$> inmp) in
             counterexample (ppSayTrace tr)
           $ conjoin (validateWellBehaved inmp `map` wbPeerTxs)
             .&&. noContamination allOutIds inmp
             .&&. counterexample "ProtocolErrorTxSizeTooLarge not raised exactly for the oversized-txids peers"
                    (sizeErrorAddrs === oversizedAddrs)
             .&&. counterexample ("a duplicate-body peer asked for bodies, its reply not rejected: "
                                    ++ show (Set.toList (duplicateAsked `Set.difference` notRequestedAddrs)))
                    (duplicateAsked `Set.isSubsetOf` notRequestedAddrs)
             .&&. counterexample ("a duplicate-body peer's own txs in the mempool: "
                                    ++ show (Set.toList (duplicateOwn `Set.intersection` inIds)))
                    (Set.null (duplicateOwn `Set.intersection` inIds))
             .&&. prop_counterInvariants tr
             .&&. prop_sharedStateClean finalState
  where
    -- Same shape as 'validate' inside 'prop_txSubmission'. Only assert
    -- coverage when the peer's stream is all-unique-and-all-valid; the
    -- duplicate / invalid-prefix cases are out of scope here and covered
    -- by the existing 'prop_txSubmission'.
    validateWellBehaved :: [Tx Int] -> [Tx Int] -> Property
    validateWellBehaved inmp outmp =
      let outUnique = nubBy ((==) `on` getTxId) outmp
          outValid  = filterValidTxs outmp in
      if length outUnique == length outmp && length outValid == length outmp
        then
          let outIds  = Set.fromList (getTxId <$> outValid)
              inIds   = Set.fromList (getTxId <$> inmp)
              missing = outIds `Set.difference` inIds in
            counterexample ("missing: " ++ show (Set.toList missing))
          $ property (Set.null missing)
        else
          property True

    -- Inbound mempool must not contain any txid no peer ever advertised.
    -- Catches adversarial bodies (e.g. injected by 'unrequestedTx') that
    -- would slip past the inbound's protocol checks.
    noContamination :: Set.Set Int -> [Tx Int] -> Property
    noContamination allOutIds inmp =
      let inIds  = Set.fromList (getTxId <$> inmp)
          extras = inIds `Set.difference` allOutIds in
        counterexample ("contaminating txids: " ++ show (Set.toList extras))
      $ property (Set.null extras)

prop_TxSubmissionImpairmentState_validGen :: TxSubmissionImpairmentState -> Property
prop_TxSubmissionImpairmentState_validGen st =
    counterexample (show st)
  $ validTxSubmissionImpairmentState st

prop_TxSubmissionImpairmentState_shrinkValid :: TxSubmissionImpairmentState -> Property
prop_TxSubmissionImpairmentState_shrinkValid st = conjoin
  [ counterexample (show s) (validTxSubmissionImpairmentState s)
  | s <- shrink st
  ]

-- | The wrapper's own shrinks, the base state's assembled with the
-- impairment map cut down and the map's own: each differs from the
-- input, as the assembled state, not as the map alone.
prop_TxSubmissionImpairmentState_shrinkSmaller :: TxSubmissionImpairmentState -> Property
prop_TxSubmissionImpairmentState_shrinkSmaller st = conjoin
  [ counterexample ("shrink emitted self: " ++ show st') (st' /= st)
  | st' <- shrink st
  ]

-- | The wrapper's own shrinks contain no duplicates.
prop_TxSubmissionImpairmentState_shrinkNoDups :: TxSubmissionImpairmentState -> Property
prop_TxSubmissionImpairmentState_shrinkNoDups st =
  let shrunk = shrink st in
      counterexample ("duplicates: " ++ show (shrunk List.\\ List.nub shrunk))
    $ length (List.nub shrunk) === length shrunk


-- | How a disconnected peer leaves the simulation.
data ExitMethod = ExitClean | ExitCancel
  deriving (Eq, Show, Bounded, Enum)

-- | A 'TxSubmissionState' plus a per-peer early-exit schedule.
-- Invariants (encoded in the 'Arbitrary' instance):
--
-- * @peerMap@ has at least two peers.
-- * The schedule covers a non-empty proper subset of @peerMap@'s keys
--   (at least one peer runs to the end).
-- * Each scheduled time is in @[0.5, 5.0]@ seconds.
data TxSubmissionDisconnectState =
    TxSubmissionDisconnectState
      { tdsBase     :: TxSubmissionState
      , tdsSchedule :: Map Int (DiffTime, ExitMethod)
      }
  deriving (Eq, Show)

instance Arbitrary TxSubmissionDisconnectState where
  arbitrary = do
    base <- arbitrary `suchThat` ((>= 2) . Map.size . peerMap)
    sch  <- genDisconnectSchedule (Map.keys (peerMap base))
    pure (TxSubmissionDisconnectState base sch)

  shrink (TxSubmissionDisconnectState st sch) =
       [ TxSubmissionDisconnectState st' sch'
       | st' <- shrink st
       , Map.size (peerMap st') >= 2
       , let sch' = Map.restrictKeys sch (Map.keysSet (peerMap st'))
       , not (Map.null sch')
       , Map.size sch' < Map.size (peerMap st')
       ]
    ++ [ TxSubmissionDisconnectState st sch'
       | sch' <- shrinkDisconnectSchedule sch
       , not (Map.null sch')
       ]

validTxSubmissionDisconnectState :: TxSubmissionDisconnectState -> Bool
validTxSubmissionDisconnectState (TxSubmissionDisconnectState st sch) =
     validTxSubmissionState st
  && Map.size (peerMap st) >= 2
  && not (Map.null sch)
  && Map.keysSet sch `Set.isSubsetOf` Map.keysSet (peerMap st)
  && Map.size sch < Map.size (peerMap st)
  && all (\(t, _) -> t >= 0.5) (Map.elems sch)

genDisconnectSchedule :: [Int] -> Gen (Map Int (DiffTime, ExitMethod))
genDisconnectSchedule addrs
  | length addrs < 2 = pure Map.empty
  | otherwise = do
      n        <- choose (1, length addrs - 1)
      shuffled <- shuffle addrs
      let chosen = take n shuffled
      entries <- traverse (const genEntry) chosen
      pure (Map.fromList (zip chosen entries))
  where
    genEntry = do
      t <- frequency
             [ (1, choose (0.5 :: Double,  3.0))
             , (1, choose (3.0 :: Double,  5.0))
             , (3, choose (5.0 :: Double, 10.0))
             ]
      m <- elements [ExitClean, ExitCancel]
      pure (realToFrac t, m)

-- Drop a scheduled peer, simplify 'ExitCancel' to 'ExitClean', or
-- shrink the scheduled time toward 0.5 (the generator floor).
shrinkDisconnectSchedule :: Map Int (DiffTime, ExitMethod)
                    -> [Map Int (DiffTime, ExitMethod)]
shrinkDisconnectSchedule m = List.nub $
     [ Map.delete k m | Map.size m > 1, k <- Map.keys m ]
  ++ [ Map.insert k (t, ExitClean) m
     | (k, (t, ExitCancel)) <- Map.toList m
     ]
  ++ [ Map.insert k (realToFrac t', method) m
     | (k, (t, method)) <- Map.toList m
     , t' <- shrink (realToFrac t :: Double)
     , t' >= 0.5
     , realToFrac t' /= t
     ]

-- | Variant of 'txSubmissionSimulation' that lets each peer exit early
-- via the supplied schedule.
--
-- * 'ExitClean' peers get a second per-peer control TVar; their control
--   STM combines it with the global one so a 'Terminate' from either
--   source makes the outbound send 'MsgDone'.
-- * 'ExitCancel' peers are passed through to 'runTxSubmission' which
--   cancels the server async at the scheduled time, simulating an
--   abrupt disconnect.
txSubmissionSimulationDisconnect
  :: forall s. TxSubmissionDisconnectState
  -> IOSim s ( [Tx Int], [[Tx Int]], SharedTxState PeerAddr TxId )
txSubmissionSimulationDisconnect
    (TxSubmissionDisconnectState
      TxSubmissionState { peerMap = state,
                          peerImpairment,
                          outboundVersion,
                          decisionPolicy,
                          submissionConfig
                        }
      schedule)
  = do
  state' <- traverse (\(txs, mbOutDelay, mbInDelay) -> do
                      let mbOutDelayTime = getSmallDelay . getPositive <$> mbOutDelay
                          mbInDelayTime  = getSmallDelay . getPositive <$> mbInDelay
                      controlMessageVar <- newTVarIO Continue
                      return ( txs
                             , controlMessageVar
                             , mbOutDelayTime
                             , mbInDelayTime
                             )
                    )
                    state

  -- Per-peer disconnect TVar for the clean-exit subset.
  disconnectVars <- Map.fromList <$> sequence
                  [ (addr,) <$> newTVarIO Continue
                  | (addr, (_, ExitClean)) <- Map.toList schedule
                  ]

  let cancelSchedule = Map.fromList
                         [ (addr, t)
                         | (addr, (t, ExitCancel)) <- Map.toList schedule
                         ]

      -- Build a per-peer combined control STM that yields 'Terminate'
      -- when either the global or the per-peer disconnect TVar says so.
      combinedState :: Map PeerAddr ([Tx TxId], ControlMessageSTM (IOSim s), Maybe DiffTime, Maybe DiffTime)
      combinedState = Map.mapWithKey
        (\addr (txs, var, mbOutDelay, mbInDelay) ->
           let stm = case Map.lookup addr disconnectVars of
                       Nothing       -> readTVar var
                       Just disconnectVar -> do
                         g <- readTVar var
                         c <- readTVar disconnectVar
                         pure (if g == Terminate || c == Terminate
                                  then Terminate else g)
           in (txs, stm, mbOutDelay, mbInDelay))
        state'

      simDelayTime = Map.foldl' (\m (txs, _, mbInDelay, mbOutDelay) ->
                                  max m ( fromMaybe 1 (max <$> mbInDelay <*> mbOutDelay)
                                        * realToFrac (length txs `div` 4)
                                        )
                                )
                                0
                                state'
      controlMessageVars = (\(_, x, _, _) -> x) <$> Map.elems state'

  withAsync
    (do threadDelay (simDelayTime + 1000)
        atomically (traverse_ (`writeTVar` Terminate) controlMessageVars)
    ) \_ -> do
      disconnectAids <-
        traverse (\(addr, (t, _)) ->
                    case Map.lookup addr disconnectVars of
                      Just v -> async $ do
                                  threadDelay t
                                  atomically (writeTVar v Terminate)
                      Nothing -> async (pure ()))
                 [ x | x@(_, (_, ExitClean)) <- Map.toList schedule ]
      let tracer :: forall a. (Show a, Typeable a) => Tracer (IOSim s) a
          tracer = dynamicTracer <> sayTracer
      result <- runTxSubmission tracer tracer tracer tracer tracer tracer
                                combinedState
                                peerImpairment
                                cancelSchedule
                                0
                                Set.empty
                                outboundVersion
                                decisionPolicy
                                submissionConfig
                                Map.empty
      traverse_ cancel disconnectAids
      pure result


-- | Resilience to peer disconnects: with a non-empty proper subset of peers
-- exiting early (cleanly via 'MsgDone' or abruptly via cancellation),
-- the surviving peers' valid txs still reach the inbound mempool, no
-- adversarial txid leaks in, counters stay consistent, and the
-- 'SharedTxState' is fully reclaimed at end of simulation.
--
-- Exercises the 'withPeer' bracket finalizer scrub on mid-protocol
-- exit, including 'pifSubmitting'-non-empty paths reached when a peer
-- is cancelled while bodies are in submission.
prop_txSubmission_peerDisconnect :: TxSubmissionDisconnectState
                                 -> Property
prop_txSubmission_peerDisconnect
    cs@(TxSubmissionDisconnectState st schedule)
    =
    let allAddrs    = Map.keysSet (peerMap st)
        disconnected = Map.keysSet schedule
        survivors    = allAddrs `Set.difference` disconnected
        survivorTxs = [ txs | addr <- Set.toList survivors
                            , let (txs, _, _) = peerMap st Map.! addr ]
        allOutIds   = Set.fromList
                    $ concatMap (\(txs, _, _) -> getTxId <$> txs)
                    $ Map.elems (peerMap st)
        tr          = runSimTrace (txSubmissionSimulationDisconnect cs)
        -- Earliest inbound trace time per peer. A 'cancel-active'
        -- classification means the inbound emitted at least one event
        -- before the scheduled cancel, so the bracket finalizer
        -- exercised the scrub-with-non-empty-state path; 'cancel-idle'
        -- means the cancel hit a server that had not progressed past
        -- 'serverIdle'.
        inboundFirstActivity :: Map Int Time
        inboundFirstActivity =
          Map.fromListWith min
            [ (addr, t)
            | (t, PeerInboundTrace addr _)
                <- selectTraceEventsDynamicWithTime tr
                    :: [(Time, PeerInboundTraceType)]
            ]
        cancelClassifications :: [String]
        cancelClassifications =
          [ case Map.lookup addr inboundFirstActivity of
              Just firstActivity
                | firstActivity < Time t -> "cancel-active"
              _                          -> "cancel-idle"
          | (addr, (t, ExitCancel)) <- Map.toList schedule
          ]
    in label ("disconnected peers: " ++ show (Map.size schedule))
     $ label ("surviving peers: " ++ show (Set.size survivors))
     $ tabulate "exit method" (show . snd <$> Map.elems schedule)
     $ tabulate "cancel timing" cancelClassifications
     $ case traceResult True tr of
         Left e -> counterexample (show e)
                 . counterexample (ppSayTrace tr)
                 $ False
         Right (inmp, _, finalState) ->
             counterexample (ppSayTrace tr)
           $ conjoin (validateSurvivor inmp `map` survivorTxs)
             .&&. noContamination allOutIds inmp
             .&&. prop_counterInvariants tr
             .&&. prop_sharedStateClean finalState
  where
    validateSurvivor :: [Tx Int] -> [Tx Int] -> Property
    validateSurvivor inmp outmp =
      let outUnique = nubBy ((==) `on` getTxId) outmp
          outValid  = filterValidTxs outmp in
      if length outUnique == length outmp && length outValid == length outmp
        then
          let outIds  = Set.fromList (getTxId <$> outValid)
              inIds   = Set.fromList (getTxId <$> inmp)
              missing = outIds `Set.difference` inIds in
            counterexample ("missing: " ++ show (Set.toList missing))
          $ property (Set.null missing)
        else
          property True

    noContamination :: Set.Set Int -> [Tx Int] -> Property
    noContamination allOutIds inmp =
      let inIds  = Set.fromList (getTxId <$> inmp)
          extras = inIds `Set.difference` allOutIds in
        counterexample ("contaminating txids: " ++ show (Set.toList extras))
      $ property (Set.null extras)

prop_TxSubmissionDisconnectState_validGen :: TxSubmissionDisconnectState -> Property
prop_TxSubmissionDisconnectState_validGen st =
    counterexample (show st) $ validTxSubmissionDisconnectState st

prop_TxSubmissionDisconnectState_shrinkValid :: TxSubmissionDisconnectState -> Property
prop_TxSubmissionDisconnectState_shrinkValid st = conjoin
  [ counterexample (show s) (validTxSubmissionDisconnectState s) | s <- shrink st ]

-- | The wrapper's own shrinks, the base state's assembled with the
-- schedule cut down and the schedule's own: each differs from the input,
-- as the assembled state, not as the schedule alone.
prop_TxSubmissionDisconnectState_shrinkSmaller :: TxSubmissionDisconnectState -> Property
prop_TxSubmissionDisconnectState_shrinkSmaller st = conjoin
  [ counterexample ("shrink emitted self: " ++ show st') (st' /= st) | st' <- shrink st ]

-- | The wrapper's own shrinks contain no duplicates.
prop_TxSubmissionDisconnectState_shrinkNoDups :: TxSubmissionDisconnectState -> Property
prop_TxSubmissionDisconnectState_shrinkNoDups st =
  let shrunk = shrink st in
      counterexample ("duplicates: " ++ show (shrunk List.\\ List.nub shrunk))
    $ length (List.nub shrunk) === length shrunk


--
-- Score-related unit tests (decrement-on-accept tuning of peerScore).
--

-- | Build a 'Tx' with the given id, size, and validity.  Used by the
-- score tests to construct deterministic per-peer tx lists that
-- include known-valid and known-invalid bodies (the test mempool
-- rejects @getTxValid = False@ via 'getMempoolWriter').
mkTx :: TxId -> Bool -> Tx TxId
mkTx i valid = Tx { getTxId      = i
                  , getTxSize    = 100
                  , getTxAdvSize = 100
                  , getTxValid   = valid
                  , getTxParent  = Nothing
                  }

-- | Pick out the per-peer @ptxcScore@ values from the simulation
-- trace, keyed by the peer the inbound side attributed the event to.
-- The aggregator @combine@ is invoked as @combine new old@ (matching
-- 'Map.insertWith' semantics) and controls reduction across multiple
-- events for the same peer.
peerScoresBy :: (Double -> Double -> Double)
             -> SimTrace a
             -> Map PeerAddr Double
peerScoresBy combine tr =
    Map.fromListWith combine
      [ (peer, ptxcScore ptxc)
      | PeerInboundTrace peer (TraceTxSubmissionProcessed ptxc) <- events
      ]
  where
    events :: [PeerInboundTraceType]
    events = Trace.toList $ traceSelectTraceEventsDynamic tr

peerFinalScore :: SimTrace a -> Map PeerAddr Double
peerFinalScore = peerScoresBy const



prop_sharedTxStateInvariant :: TxSubmissionState
                            -> Property
prop_sharedTxStateInvariant
  initialState@TxSubmissionState { peerMap = st0 }
  =
  let tr = runSimTrace (void $ txSubmissionSimulation initialState)
      pTrace = ppSayTrace tr
  in case traceResult True tr of
    Left err -> counterexample pTrace
              . counterexample (show err)
              $ False
    Right _ ->
      let tracedStates :: [TxStateTraceType]
          tracedStates = Trace.toList $ traceSelectTraceEventsDynamic tr

          -- Fold over the trace, tracking the previous state so we can
          -- assert 'sharedGenerationBumpInvariant' between each pair of
          -- consecutive writes captured by 'traceTVarIO' on the shared
          -- state TVar.
          step
            :: (Maybe (SharedTxState PeerAddr TxId), (Every, Sum Int))
            -> TxStateTraceType
            -> (Maybe (SharedTxState PeerAddr TxId), (Every, Sum Int))
          step (mPrev, acc) (TxStateTrace st) =
            let stateInv = Every (counterexample (show st)
                                    (sharedTxStateInvariant st))
                bumpInv  = case mPrev of
                             Nothing   -> mempty
                             Just prev ->
                               Every (sharedGenerationBumpInvariant prev st) in
            (Just st, acc <> (stateInv <> bumpInv, Sum 1))

          (_, (p, Sum c)) =
            List.foldl' step (Nothing, mempty) tracedStates in
      counterexample pTrace
       $ label ("number of txs: "
                 ++
                 renderRanges 10
                   ( Set.size
                   . foldMap (Set.fromList . (\(txs, _, _) -> getTxId <$> txs))
                   $ Map.elems st0
                   ))
       . label ("number of evaluated states: "
                 ++ renderRanges 100 c)
       $ p

--
-- Utils
--

-- | Split a list into sub list of at most `n` elements.
--
divvy :: Int -> [a] -> [[a]]
divvy _ [] = []
divvy n as = take n as : divvy n (drop n as)
