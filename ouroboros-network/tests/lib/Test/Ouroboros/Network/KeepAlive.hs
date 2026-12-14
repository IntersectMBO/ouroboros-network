{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Test.Ouroboros.Network.KeepAlive (tests) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (void)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadSay
import Control.Monad.Class.MonadST
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim
import Control.Tracer
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Typeable (Typeable)
import System.Random (StdGen, mkStdGen)


import Ouroboros.Network.BlockFetch
import Ouroboros.Network.Channel
import Ouroboros.Network.Context (ConnectionId (..),
           ExpandedInitiatorContext (..), IsBigLedgerPeer (..))
import Ouroboros.Network.ControlMessage (ControlMessage (..), ControlMessageSTM)
import Ouroboros.Network.DeltaQ
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.KeepAlive
import Ouroboros.Network.Protocol.KeepAlive.Client
import Ouroboros.Network.Protocol.KeepAlive.Codec
import Ouroboros.Network.Protocol.KeepAlive.Server

import Test.QuickCheck hiding (sample)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)


tests :: TestTree
tests = testGroup "KeepAlive"
    [ testProperty "KeepAlive Convergence" prop_keepAlive_convergence
    , testCase "raw RTT is absent before the first success" unit_initialAbsence
    , testCase "raw RTT and completion time publish before slow tracing" unit_publication
    , testCase "latest raw RTT remains independent of GSV smoothing" unit_latestRaw
    , testCase "reader reacquisition preserves the live registration's sample" unit_reacquire
    , testCase "reconnect cannot revive an old reader or producer" unit_reconnect
    , testCase "a retired response publishes nothing and ends the client" unit_retiredResponse
    , testCase "a response after Terminate publishes nothing and ends the client" unit_terminatedResponse
    , testCase "cancellation retires readers and clears the registry" unit_cancellation
    , testCase "an outstanding probe does not publish a successful RTT" unit_pendingProbe
    , testCase "legacy client retains GSV behavior without raw publication" unit_legacy
    ]

-- These direct client-continuation checks model successful exchanges. The
-- convergence property below also exercises the cookie-checked wire driver.
-- 'rawClient' probes with a zero 'KeepAliveInterval', so delivering a response
-- returns the client's next probe without advancing time.

-- | The connection under test; the registry is keyed by its 'ConnectionId'.
testPeer :: ConnectionId String
testPeer = ConnectionId "local" "peer"

initiatorContext :: ConnectionId addr
                 -> ControlMessageSTM m
                 -> ExpandedInitiatorContext addr () m
initiatorContext connId controlMessageSTM = ExpandedInitiatorContext {
    eicConnectionId    = connId,
    eicControlMessage  = controlMessageSTM,
    eicIsBigLedgerPeer = IsNotBigLedgerPeer,
    eicExtraFlags      = ()
  }

-- | Register 'testPeer' on a connection whose control message says 'Continue'.
withRegistration
    :: KeepAliveRegistry (ConnectionId String) (IOSim s)
    -> (KeepAliveClientContext (ConnectionId String) (IOSim s) -> IOSim s a)
    -> IOSim s a
withRegistration registry =
    bracketKeepAliveClientWithRtt registry
      (initiatorContext testPeer (pure Continue))

-- | Send a probe; the returned action delivers its response and returns the
-- client's next step.
startProbe :: KeepAliveClient (IOSim s) ()
           -> IOSim s (IOSim s (KeepAliveClientSt (IOSim s) ()))
startProbe (KeepAliveClient start) = do
    request <- start
    case request of
      SendMsgKeepAlive _ response -> pure response
      SendMsgDone _               -> error "startProbe: expected a probe"

-- | Complete one exchange which takes @elapsed@; the client must carry on.
completeProbe :: DiffTime -> KeepAliveClient (IOSim s) () -> IOSim s ()
completeProbe elapsed client = do
    respond <- startProbe client
    threadDelay elapsed
    next <- respond
    case next of
      SendMsgKeepAlive {} -> pure ()
      SendMsgDone _       -> error "completeProbe: expected the client to continue"

-- | Whether the client ended; if it did, run its final action.
ended :: KeepAliveClientSt (IOSim s) () -> IOSim s Bool
ended (SendMsgDone done)  = True <$ done
ended SendMsgKeepAlive {} = pure False

rawClient :: Tracer (IOSim s) (TraceKeepAliveClient (ConnectionId String))
          -> KeepAliveClientContext (ConnectionId String) (IOSim s)
          -> KeepAliveClient (IOSim s) ()
rawClient tracer context =
    keepAliveClientWithRtt tracer (mkStdGen 0) context (KeepAliveInterval 0)

registeredReader :: KeepAliveRegistry (ConnectionId String) (IOSim s)
                 -> IOSim s (KeepAliveRttReader (IOSim s))
registeredReader registry = atomically $ do
    reader <- lookupKeepAliveRtt registry testPeer
    maybe (error "registeredReader: missing registration") pure reader

gsvRtt :: PeerGSV -> DiffTime
gsvRtt PeerGSV { outboundGSV = GSV outgoing _ _, inboundGSV = GSV incoming _ _ } =
    outgoing + incoming

unit_initialAbsence :: Assertion
unit_initialAbsence =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      before <- atomically (isNothing <$> lookupKeepAliveRtt registry testPeer)
      during <- withRegistration registry $ \_ -> do
        reader <- registeredReader registry
        atomically (readKeepAliveRtt reader)
      after <- atomically (isNothing <$> lookupKeepAliveRtt registry testPeer)
      pure (before, during, after))
    @?= (True, Nothing, True)

unit_publication :: Assertion
unit_publication =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      withRegistration registry $ \context -> do
        reader <- registeredReader registry
        traced <- newTVarIO Nothing
        let tracer = mkTracer $ \_ -> do
              sample <- atomically (readKeepAliveRtt reader)
              atomically (writeTVar traced sample)
              threadDelay 1
        threadDelay 1
        completeProbe 0.25 (rawClient tracer context)
        sample <- atomically (readKeepAliveRtt reader)
        tracedSample <- atomically (readTVar traced)
        now <- getMonotonicTime
        pure (sample, tracedSample, now))
    @?= (Just expected, Just expected, Time 2.25)
  where
    expected = KeepAliveRtt 0.25 (Time 1.25)

unit_latestRaw :: Assertion
unit_latestRaw =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      withRegistration registry $ \context -> do
        reader <- registeredReader registry
        threadDelay 1
        completeProbe 0.1 (rawClient nullTracer context)
        completeProbe 0.3 (rawClient nullTracer context)
        sample <- atomically (readKeepAliveRtt reader)
        estimates <- atomically (readTVar (keepAliveGsvContext context))
        let estimate = gsvRtt (estimates Map.! testPeer)
        pure (sample, estimate > 0.1 && estimate < 0.3))
    @?= (Just (KeepAliveRtt 0.3 (Time 1.4)), True)

unit_reacquire :: Assertion
unit_reacquire =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      withRegistration registry $ \context -> do
        first <- registeredReader registry
        completeProbe 0.1 (rawClient nullTracer context)
        second <- registeredReader registry
        cached <- atomically (readKeepAliveRtt second)
        completeProbe 0.2 (rawClient nullTracer context)
        currentFirst <- atomically (readKeepAliveRtt first)
        currentSecond <- atomically (readKeepAliveRtt second)
        pure (cached, currentFirst, currentSecond))
    @?= ( Just (KeepAliveRtt 0.1 (Time 0.1))
        , Just (KeepAliveRtt 0.2 (Time 0.3))
        , Just (KeepAliveRtt 0.2 (Time 0.3)) )

-- An old client's late response ends it, and does not touch the new
-- registration's RTT or GSV under the same peer key.
unit_reconnect :: Assertion
unit_reconnect =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      (oldReader, oldResponse) <- withRegistration registry $ \context -> do
        reader <- registeredReader registry
        completeProbe 0.1 (rawClient nullTracer context)
        respond <- startProbe (rawClient nullTracer context)
        pure (reader, respond)
      retired <- atomically (readKeepAliveRtt oldReader)
      threadDelay 1
      withRegistration registry $ \context -> do
        reader <- registeredReader registry
        initial <- atomically (readKeepAliveRtt reader)
        completeProbe 0.2 (rawClient nullTracer context)
        oldEnded <- oldResponse >>= ended
        old <- atomically (readKeepAliveRtt oldReader)
        current <- atomically (readKeepAliveRtt reader)
        estimates <- readTVarIO (keepAliveGsvContext context)
        let gsv = estimates Map.! testPeer
        pure (retired, initial, oldEnded, old, current, sampleTime gsv, gsvRtt gsv))
    @?= ( Nothing, Nothing, True, Nothing, Just (KeepAliveRtt 0.2 (Time 1.3))
        , Time 1.1, 0.2 )

-- A response which outlives its registration publishes nothing, leaves the
-- GSV and the trace alone, and ends the client without waiting for the next
-- interval, although the connection's control message still says 'Continue'.
unit_retiredResponse :: Assertion
unit_retiredResponse =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      traced <- newTVarIO False
      let tracer = mkTracer $ \_ -> atomically (writeTVar traced True)
      (reader, respond) <- withRegistration registry $ \context -> do
        reader <- registeredReader registry
        respond <- startProbe $
          keepAliveClientWithRtt tracer (mkStdGen 0) context (KeepAliveInterval 10)
        pure (reader, respond)
      before <- getMonotonicTime
      done <- respond >>= ended
      after <- getMonotonicTime
      sample <- atomically (readKeepAliveRtt reader)
      estimates <- readTVarIO (dqRegistry registry)
      emitted <- readTVarIO traced
      pure (done, diffTime after before, sample, Map.null estimates, emitted))
    @?= (True, 0, Nothing, True, False)

-- A response which arrives after the connection's control message says
-- 'Terminate' publishes nothing, leaves the GSV and the trace alone, and ends
-- the client without waiting for the next interval.
unit_terminatedResponse :: Assertion
unit_terminatedResponse =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      controlMessageVar <- newTVarIO Continue
      traced <- newTVarIO False
      let tracer = mkTracer $ \_ -> atomically (writeTVar traced True)
          context = initiatorContext testPeer (readTVar controlMessageVar)
      bracketKeepAliveClientWithRtt registry context $ \clientContext -> do
        reader <- registeredReader registry
        -- start after 'Time 0', the default GSV's sample time
        threadDelay 1
        respond <- startProbe $
          keepAliveClientWithRtt tracer (mkStdGen 0) clientContext
            (KeepAliveInterval 10)
        threadDelay 0.1
        atomically (writeTVar controlMessageVar Terminate)
        before <- getMonotonicTime
        done <- respond >>= ended
        after <- getMonotonicTime
        sample <- atomically (readKeepAliveRtt reader)
        estimates <- readTVarIO (keepAliveGsvContext clientContext)
        emitted <- readTVarIO traced
        pure ( done, diffTime after before, sample
             , sampleTime (estimates Map.! testPeer), emitted ))
    @?= (True, 0, Nothing, Time 0, False)

unit_cancellation :: Assertion
unit_cancellation =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      started <- newEmptyTMVarIO
      withAsync (withRegistration registry $ \context -> do
          reader <- registeredReader registry
          completeProbe 0.1 (rawClient nullTracer context)
          atomically (putTMVar started reader)
          threadDelay 100) $ \client -> do
        reader <- atomically (takeTMVar started)
        before <- atomically (readKeepAliveRtt reader)
        cancel client
        after <- atomically (readKeepAliveRtt reader)
        missing <- atomically (isNothing <$> lookupKeepAliveRtt registry testPeer)
        estimates <- atomically (readTVar (dqRegistry registry))
        pure (before, after, missing && Map.null estimates))
    @?= (Just (KeepAliveRtt 0.1 (Time 0.1)), Nothing, True)

unit_pendingProbe :: Assertion
unit_pendingProbe =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      (clientChannel, _) <- createConnectedChannels
      withAsync (runKeepAliveClient nullTracer (mkStdGen 0) (pure Continue)
                    registry testPeer clientChannel (KeepAliveInterval 10)) $ \client -> do
        reader <- atomically $ do
          current <- lookupKeepAliveRtt registry testPeer
          maybe retry pure current
        threadDelay 0.1
        sample <- atomically (readKeepAliveRtt reader)
        cancel client
        missing <- atomically (isNothing <$> lookupKeepAliveRtt registry testPeer)
        pure (sample, missing))
    @?= (Nothing, True)

unit_legacy :: Assertion
unit_legacy =
    runSimOrThrow (do
      registry <- newKeepAliveRegistry
      bracketKeepAliveClient registry testPeer $ \dqCtx -> do
        reader <- registeredReader registry
        threadDelay 1
        completeProbe 0.125 (keepAliveClient nullTracer (mkStdGen 0)
                              (pure Continue) testPeer dqCtx (KeepAliveInterval 0))
        sample <- atomically (readKeepAliveRtt reader)
        estimates <- atomically (readTVar dqCtx)
        pure (sample, gsvRtt (estimates Map.! testPeer)))
    @?= (Nothing, 0.125)

runKeepAliveClient
    :: forall m addr.
        ( MonadAsync m
        , MonadEvaluate m
        , MonadFork m
        , MonadMask m
        , MonadST m
        , MonadTimer m
        , MonadThrow (STM m)
        , Ord addr)
    => Tracer m (TraceKeepAliveClient (ConnectionId addr))
    -> StdGen
    -> ControlMessageSTM m
    -> KeepAliveRegistry (ConnectionId addr) m
    -> ConnectionId addr
    -> Channel m BL.ByteString
    -> KeepAliveInterval
    -> m ((), Maybe BL.ByteString)
runKeepAliveClient tracer rng controlMessageSTM registry peer channel keepAliveInterval =
    let kacApp context = runPeerWithLimits
                           nullTracer
                           codecKeepAlive_v2
                           (byteLimitsKeepAlive (fromIntegral . BL.length))
                           timeLimitsKeepAlive
                           channel
                           $ keepAliveClientPeer
                           $ keepAliveClientWithRtt tracer rng context keepAliveInterval in
    bracketKeepAliveClientWithRtt registry (initiatorContext peer controlMessageSTM) kacApp

runKeepAliveServer
    :: forall m.
        ( MonadAsync m
        , MonadEvaluate m
        , MonadFork m
        , MonadMask m
        , MonadST m
        , MonadTimer m
        , MonadThrow (STM m)
        )
    => Channel m BL.ByteString
    -> m ((), Maybe BL.ByteString)
runKeepAliveServer channel =
    runPeerWithLimits
        nullTracer
        codecKeepAlive_v2
        (byteLimitsKeepAlive (fromIntegral . BL.length))
        timeLimitsKeepAlive
        channel
        $ keepAliveServerPeer
        $ keepAliveServer

runKeepAliveClientAndServer
    :: forall m addr.
        ( MonadAsync m
        , MonadDelay m
        , MonadEvaluate m
        , MonadFork m
        , MonadMask m
        , MonadSay m
        , MonadST m
        , MonadTimer m
        , MonadThrow (STM m)
        , Ord addr
        )
    => NetworkDelay
    -> Int
    -> Tracer m (TraceKeepAliveClient (ConnectionId addr))
    -> ControlMessageSTM m
    -> KeepAliveRegistry (ConnectionId addr) m
    -> ConnectionId addr
    -> KeepAliveInterval
    -> m (Async m ((), Maybe BL.ByteString), Async m ((), Maybe BL.ByteString))
runKeepAliveClientAndServer (NetworkDelay nd) seed tracer controlMessageSTM registry peer keepAliveInterval = do
    (clientChannel, serverChannel) <- createConnectedChannels

    clientAsync <- async $ runKeepAliveClient tracer (mkStdGen seed) controlMessageSTM registry peer
                               (delayChannel nd clientChannel) keepAliveInterval
    serverAsync <- async $ runKeepAliveServer serverChannel
    return (clientAsync, serverAsync)

newtype NetworkDelay = NetworkDelay {
      unNetworkDelay :: DiffTime
    } deriving Show

instance Arbitrary NetworkDelay where
    arbitrary = do
        m <- choose (1, 1000 :: Int) -- A delay between 1 and 1000 ms
        return $ NetworkDelay $ (fromIntegral m) / 1000

prop_keepAlive_convergenceM
    :: forall m.
        ( MonadAsync m
        , MonadDelay m
        , MonadEvaluate m
        , MonadFork m
        , MonadLabelledSTM m
        , MonadMask m
        , MonadSay m
        , MonadST m
        , MonadTimer m
        , MonadThrow (STM m)
        )
    => Tracer m (TraceKeepAliveClient (ConnectionId String))
    -> NetworkDelay
    -> Int
    -> m ()
prop_keepAlive_convergenceM tracer (NetworkDelay nd) seed = do
    registry <- newKeepAliveRegistry
    controlMessageV <- newTVarIO Continue
    let controlMessageSTM = readTVar controlMessageV
        clientId = testPeer
        keepAliveInterval = 10

    (c_aid, s_aid) <- runKeepAliveClientAndServer (NetworkDelay nd) seed tracer controlMessageSTM
                          registry clientId (KeepAliveInterval keepAliveInterval)

    void $ wait c_aid
    void $ wait s_aid

-- Test that our estimate of PeerGSV's G terms converge to
-- a given constant delay.
prop_keepAlive_convergence :: NetworkDelay -> Int -> Property
prop_keepAlive_convergence nd seed =
    let trace = take 1000
              . selectTraceEventsDynamic
              $ runSimTrace
              $ prop_keepAlive_convergenceM dynamicTracer nd seed
     in verifyConvergence trace
  where
    verifyConvergence :: [TraceKeepAliveClient (ConnectionId String)] -> Property
    verifyConvergence [] = property False
    verifyConvergence [e] = property $ validTrace lastG e
    verifyConvergence (e:es) =
        if validTrace validG e then verifyConvergence es
                               else property False

    validTrace :: (GSV -> Bool) -> TraceKeepAliveClient (ConnectionId String) -> Bool
    validTrace vg (AddSample _ rtt PeerGSV{outboundGSV, inboundGSV}) =
        unNetworkDelay nd == rtt && vg outboundGSV && vg inboundGSV

    validG :: GSV -> Bool
    validG (GSV g _ _) = g >= 0 && g < 2 * unNetworkDelay nd

    lastG :: GSV -> Bool
    lastG (GSV g _ _) =
        let low = 0.95 * (unNetworkDelay nd) / 2
            high = 1.05 * (unNetworkDelay nd) / 2 in
        g >= low && g <= high

dynamicTracer :: Typeable a => Tracer (IOSim s) a
dynamicTracer = mkTracer traceM
