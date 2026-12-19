{-# LANGUAGE NamedFieldPuns  #-}
{-# LANGUAGE RecordWildCards #-}

module Test.Ouroboros.Network.Diffusion.EgressStanding (tests) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (foldM, forM_)
import Control.Monad.Class.MonadAsync (async, withAsync)
import Control.Monad.Class.MonadTime.SI (DiffTime, Time (..), diffTime,
           getMonotonicTime)
import Control.Monad.Class.MonadTimer.SI (threadDelay)
import Control.Monad.IOSim (runSimOrThrow)
import Control.Tracer (mkTracer)
import Data.Function (on)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (nub, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust, isNothing)

import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

import Ouroboros.Network.Diffusion.EgressStanding

tests :: TestTree
tests =
  testGroup "Ouroboros.Network.Diffusion.EgressStanding"
    [ testProperty "the registry holds the live connections under keys of their own and counts every connect" prop_registry
    , testProperty "a sweep's changes replay to the classes and pools read, its counts are of the connections read" prop_sweep_replay
    , testProperty "a change tells how long the class it leaves was held" prop_sweep_held_for
    , testProperty "a connection is counted once for every class a sweep sees it take" prop_sweep_entered
    , testProperty "the sweep thread traces every interval what the steps give" prop_sweep_thread
    ]

allClasses :: [StandingClass]
allClasses = [minBound .. maxBound]

--
-- The registry
--

-- | What happens to a registry: a connection registers, with the class and
-- the pool its reading gives before a moment and those it gives from then
-- on, and since when it is hot upstream; the release of a connection is run, of the n-th
-- registered counted round and round, whether or not it was run before;
-- time passes; or the registry is read by a clock that much behind, as when
-- connections were made since the reader read its clock. Times in
-- milliseconds.
data RegOp = RegConnect (StandingClass, Bool) (StandingClass, Bool) Int (Maybe Int)
           | RegRelease Int
           | RegWait Int
           | RegReadBehind Int
  deriving Show

newtype RegScript = RegScript [RegOp]
  deriving Show

instance Arbitrary RegScript where
  arbitrary = RegScript <$> listOf (frequency
    [ (4, RegConnect <$> genReading <*> genReading
                     <*> choose (0, 400) <*> frequency [(1, pure Nothing), (2, Just <$> choose (0, 400))])
    , (3, RegRelease <$> choose (0, 20))
    , (2, RegWait <$> choose (1, 100))
    , (2, RegReadBehind <$> choose (1, 150)) ])
    where
      genReading :: Gen (StandingClass, Bool)
      genReading = (,) <$> elements allClasses <*> arbitrary
  shrink (RegScript ops) = map RegScript (shrinkList (const []) ops)

-- | A registered connection of the model: its key, when it registered, its
-- reading and whether it is live.
data RegConn = RegConn {
    rcKey  :: Int,
    rcAt   :: Int,
    rcRead :: Int -> (StandingClass, Bool),
    rcHot  :: Maybe Int,
    rcLive :: Bool
  }

-- | The registry against a list: after every operation the connections read
-- are the model's live ones, each under the key of its registration, the
-- n-th registration under n whatever was released before, with the class
-- and the pool its reading gives at the read, or at its registering when
-- that is after the reader's clock, and the class it gave as it registered; and the
-- connects counted are every registration's, live or not.
prop_registry :: RegScript -> Property
prop_registry (RegScript ops) =
    checkCoverage $
    cover 10 (or [ True | (RegRelease _, before, _) <- steps, not (null before), all (not . rcLive) before ]) "a release with nothing live" $
    cover 20 outOfOrder "a release of an earlier connection, a later one live" $
    cover 20 (or [ True | (RegConnect {}, before, _) <- steps, any (not . rcLive) before ]) "a connect after a release" $
    cover 20 (or [ rcClass c (rcAt c) /= rcClass c 0 | (_, _, conns) <- steps, c <- conns ]) "a class at the connect other than at time zero" $
    cover 10 (or [ rcLive c && rcAt c > readAt op now && rcClass c (rcAt c) /= rcClass c (readAt op now)
                 | (op, (conns, now)) <- zip ops states, c <- conns ])
             "a read by a clock before a live connection's connect, its class then another" $
    cover 10 (or [ rcLive c && rcAt c > readAt op now && rcPool c (rcAt c) /= rcPool c (readAt op now)
                 | (op, (conns, now)) <- zip ops states, c <- conns ])
             "a read by a clock before a live connection's connect, its pool then another" $
    cover 20 (or [ rcLive c && rcPool c now /= rcPool c (rcAt c) | (conns, now) <- states, c <- conns ])
             "a live connection's pool other than at its connect" $
    counterexample (show got) $
    got === [ (expectedLive (readAt op now) conns, expectedConnected conns)
            | (op, (conns, now)) <- zip ops states ]
  where
    -- the model: the connections registered so far and the clock, after
    -- each operation
    states :: [([RegConn], Int)]
    states = drop 1 (scanl stepModel ([], 0) ops)

    -- each operation with the connections before and after it
    steps :: [(RegOp, [RegConn], [RegConn])]
    steps = zip3 ops (map fst (([], 0) : states)) (map fst states)

    stepModel :: ([RegConn], Int) -> RegOp -> ([RegConn], Int)
    stepModel (conns, now) (RegConnect c0 c1 flipAt hot) =
      (conns ++ [RegConn (length conns) now (\t -> if t < flipAt then c0 else c1) hot True], now)
    stepModel (conns, now) (RegRelease n)
      | null conns = (conns, now)
      | otherwise  = ( [ c { rcLive = rcLive c && rcKey c /= n `mod` length conns } | c <- conns ], now )
    stepModel (conns, now) (RegWait d) = (conns, now + d)
    stepModel (conns, now) (RegReadBehind _) = (conns, now)

    -- the clock the registry is read by after an operation
    readAt :: RegOp -> Int -> Int
    readAt (RegReadBehind d) now = max 0 (now - d)
    readAt _                 now = now

    outOfOrder :: Bool
    outOfOrder = or [ True
                    | (RegRelease n, before, _) <- steps
                    , not (null before)
                    , let k = n `mod` length before
                    , any (\c -> rcLive c && rcKey c == k) before
                    , any (\c -> rcLive c && rcKey c > k) before ]

    rcClass :: RegConn -> Int -> StandingClass
    rcClass c = fst . rcRead c

    rcPool :: RegConn -> Int -> Bool
    rcPool c = snd . rcRead c

    expectedLive :: Int -> [RegConn] -> IntMap (Observed Int)
    expectedLive now conns = IntMap.fromList
      [ (rcKey c, Observed (addrOf (rcKey c)) (at (rcAt c)) (rcClass c (rcAt c))
                           (rcClass c seen) (rcPool c seen) (at <$> rcHot c))
      | c <- conns
      , rcLive c
      , let seen = max now (rcAt c) ]

    expectedConnected :: [RegConn] -> [Int]
    expectedConnected conns =
      [ length [ () | c <- conns, rcClass c (rcAt c) == cls ] | cls <- allClasses ]

    got :: [(IntMap (Observed Int), [Int])]
    got = runSimOrThrow $ do
      registry <- newStandingRegistry
      let run (releases, now, out) op = do
            (releases', now') <- case op of
              RegConnect c0 c1 flipAt hot -> do
                release <- atomically $
                  register registry (addrOf (length releases)) (at now)
                           (\t -> let (cls, pool) = if toMs t < flipAt then c0 else c1
                                  in return (cls, pool, at <$> hot))
                return (releases ++ [release], now)
              RegRelease n
                | null releases -> return (releases, now)
                | otherwise     -> do
                    atomically (releases !! (n `mod` length releases))
                    return (releases, now)
              RegWait d -> return (releases, now + d)
              RegReadBehind _ -> return (releases, now)
            (observed, connected) <- atomically (readRegistry registry (at (readAt op now')))
            return (releases', now', (observed, [ countOf c connected | c <- allClasses ]) : out)
      (_, _, out) <- foldM run ([], 0 :: Int, []) ops
      return (reverse out)

--
-- The sweep
--

-- | A connection of a script, times in milliseconds: when it connects, how
-- long it lives, the class it has as it connects, the classes it takes
-- later, each from an offset after its connecting on, the offsets rising,
-- whether its address is a pool's as it connects, the offsets at which that
-- turns over, rising too, and since when it is hot upstream.
data Conn = Conn {
    cnConnect :: Int,
    cnLife    :: Maybe Int,
    cnFirst   :: StandingClass,
    cnLater   :: [(Int, StandingClass)],
    cnPool    :: Bool,
    cnFlips   :: [Int],
    cnHot     :: Maybe Int
  }
  deriving Show

-- | A sweep of a script, in milliseconds: when it reads the registry, and
-- how long before that it read its clock.
data Sweep = Sweep {
    swRead :: Int,
    swLag  :: Int
  }
  deriving Show

swClock :: Sweep -> Int
swClock Sweep { swRead, swLag } = swRead - swLag

-- | Connections, and the sweeps, their reads rising, each clock after the
-- read before. A connection made between a sweep's clock and its read is
-- read by a sweep whose clock is before its connecting.
data Script = Script [Conn] [Sweep]
  deriving Show

instance Arbitrary Script where
  arbitrary = do
    n      <- choose (0, 8)
    conns  <- vectorOf n genConn
    k      <- choose (1, 12)
    gaps   <- vectorOf k (choose (1, 40))
    lags   <- mapM (\gap -> frequency [(1, pure 0), (1, choose (0, gap - 1))]) gaps
    return (Script conns (zipWith Sweep (scanl1 (+) gaps) lags))
    where
      genConn :: Gen Conn
      genConn = do
        cnConnect <- choose (0, 200)
        cnLife    <- frequency [(1, pure Nothing), (4, Just <$> choose (1, 200))]
        cnFirst   <- elements allClasses
        j         <- choose (0, 4)
        offsets   <- scanl1 (+) <$> vectorOf j (choose (1, 80))
        later     <- vectorOf j (elements allClasses)
        cnPool    <- arbitrary
        f         <- frequency [(2, pure 0), (3, choose (1, 3))]
        cnFlips   <- scanl1 (+) <$> vectorOf f (choose (1, 80))
        cnHot     <- frequency [(1, pure Nothing), (3, Just <$> choose (0, 200))]
        return Conn { cnLater = zip offsets later, .. }
  -- dropping a connection, a sweep, a later class, a turn of the pool or a
  -- sweep's lag keeps the times rising
  shrink (Script conns sweeps) =
       [ Script conns' sweeps | conns' <- shrinkList shrinkConn conns ]
    ++ [ Script conns sweeps' | sweeps' <- shrinkList shrinkSweep sweeps, not (null sweeps') ]
    where
      shrinkConn :: Conn -> [Conn]
      shrinkConn c = [ c { cnLater = later } | later <- shrinkList (const []) (cnLater c) ]
                  ++ [ c { cnFlips = flips } | flips <- shrinkList (const []) (cnFlips c) ]

      shrinkSweep :: Sweep -> [Sweep]
      shrinkSweep sw = [ sw { swLag = 0 } | swLag sw > 0 ]

at :: Int -> Time
at t = Time (ms t)

ms :: Int -> DiffTime
ms t = fromIntegral t / 1000

toMs :: Time -> Int
toMs (Time t) = round (t * 1000)

-- | The address of the connection under a key: not the key.
addrOf :: Int -> Int
addrOf = (+ 100)

classAt :: Conn -> Int -> StandingClass
classAt Conn { cnConnect, cnFirst, cnLater } t =
  last (cnFirst : [ c | (offset, c) <- cnLater, cnConnect + offset <= t ])

poolAt :: Conn -> Int -> Bool
poolAt Conn { cnConnect, cnPool, cnFlips } t =
  cnPool /= odd (length [ () | offset <- cnFlips, cnConnect + offset <= t ])

alive :: Conn -> Int -> Bool
alive Conn { cnConnect, cnLife } t =
  cnConnect <= t && maybe True (\life -> t < cnConnect + life) cnLife

-- | The live connections as a sweep at a time reads them, each under its
-- place in the script.
observedAt :: [Conn] -> Int -> IntMap (Observed Int)
observedAt conns t = IntMap.fromList
  [ (key, Observed (addrOf key) (at (cnConnect c)) (cnFirst c) (classAt c t) (poolAt c t) (at <$> cnHot c))
  | (key, c) <- zip [0 ..] conns
  , alive c t ]

-- | A sweep of a script: the sweep, the classes and pools read at the sweep
-- before and at this one, and what the step gives.
data Round = Round {
    rdSweep   :: Sweep,
    rdBefore  :: IntMap (StandingClass, Bool),
    rdNow     :: IntMap (StandingClass, Bool),
    rdState   :: SweepState Int,
    rdChanges :: [StandingChange Int],
    rdCounts  :: StandingCounts,
    rdPools   :: StandingCounts
  }

rounds :: Script -> [Round]
rounds (Script conns sweeps) = go emptySweepState IntMap.empty sweeps
  where
    go :: SweepState Int -> IntMap (StandingClass, Bool) -> [Sweep] -> [Round]
    go _ _ [] = []
    go st before (sw : sws) =
      let observed                      = observedAt conns (swRead sw)
          now                           = (\ob -> (obClass ob, obPool ob)) <$> observed
          (st', changes, counts, pools) = sweepStep (at (swClock sw)) st observed
      in Round sw before now st' changes counts pools : go st' now sws

-- | What the sweeps given, and the registration before them, saw of a
-- connection: its class as it connected, at its connecting, then its class
-- at each sweep it was live at, by the sweep's clock.
sightings :: [Sweep] -> Conn -> NonEmpty (Int, StandingClass)
sightings sweeps c =
  (cnConnect c, cnFirst c)
    :| [ (swClock sw, classAt c (swRead sw)) | sw <- sweeps, alive c (swRead sw) ]

-- | The sightings in runs of one class.
runsOf :: NonEmpty (Int, StandingClass) -> NonEmpty (NonEmpty (Int, StandingClass))
runsOf = NonEmpty.groupBy1 ((==) `on` snd)

-- | The changes of a sweep, applied to the classes and pools the sweep
-- before read, give those this one read: each names a connection whose
-- class or pool differs, with the class it had, the one it has and its pool,
-- that of the sweep before when it is gone, none twice, and no other
-- connection's class or pool differs. The counts are of the connections
-- read, by their class, and of those of them in a pool; a change's time hot
-- upstream is the connection's at the
-- sweep, none when it is hot since after the sweep read its clock.
prop_sweep_replay :: Script -> Property
prop_sweep_replay script@(Script conns _) =
    checkCoverage $
    cover 10 (or [ maybe False (> swClock (rdSweep rd)) (cnHot (conns !! scKey ch))
                 | rd <- rds, ch <- rdChanges rd, isJust (scNew ch) ])
             "hot upstream since after the sweep read its clock" $
    cover 30 (any (\ch -> isNothing (scOld ch)) allChanges) "a new connection" $
    cover 30 (any (\ch -> isNothing (scNew ch)) allChanges) "a connection gone" $
    cover 30 (any (\ch -> isJust (scOld ch) && isJust (scNew ch) && scOld ch /= scNew ch) allChanges) "a class changed" $
    cover 30 (any (\ch -> isJust (scOld ch) && scOld ch == scNew ch) allChanges) "a pool alone changed" $
    cover 20 (or [ scPool ch | ch <- allChanges, isNothing (scNew ch) ]) "a pool's connection gone" $
    cover 30 (or [ p && not q | rd <- rds, (_, p) <- IntMap.elems (rdNow rd), (_, q) <- IntMap.elems (rdNow rd) ])
             "a sweep with a connection in a pool and one in none" $
    cover 10 (any (\rd -> not (IntMap.null (rdNow rd)) && null (rdChanges rd)) rds) "a sweep with connections and no change" $
    conjoin
      [ counterexample (show rdSweep ++ ": " ++ show rdChanges) $
             counterexample "replayed" (foldl replay rdBefore rdChanges === rdNow)
        .&&. counterexample "one change a connection" (nub keys === keys)
        .&&. conjoin [      counterexample "from" (scOld ch === (fst <$> was))
                       .&&. counterexample "to" (scNew ch === (fst <$> is))
                       .&&. counterexample "pool" (Just (scPool ch) === (snd <$> maybe was Just is))
                       .&&. counterexample "no change" (property (was /= is))
                       .&&. counterexample "address" (scAddr ch === addrOf (scKey ch))
                       .&&. counterexample "hot upstream"
                              (scHotUpstream ch === hotFor rdSweep (scKey ch) (scNew ch))
                     | ch <- rdChanges
                     , let was = IntMap.lookup (scKey ch) rdBefore
                           is  = IntMap.lookup (scKey ch) rdNow ]
        .&&. counterexample "counts"
               ([ countOf c rdCounts | c <- allClasses ]
                  === [ length (filter ((== c) . fst) (IntMap.elems rdNow)) | c <- allClasses ])
        .&&. counterexample "pool counts"
               ([ countOf c rdPools | c <- allClasses ]
                  === [ length (filter (== (c, True)) (IntMap.elems rdNow)) | c <- allClasses ])
      | Round { .. } <- rds
      , let keys = map scKey rdChanges ]
  where
    rds        = rounds script
    allChanges = concatMap rdChanges rds

    replay :: IntMap (StandingClass, Bool) -> StandingChange Int -> IntMap (StandingClass, Bool)
    replay m ch = IntMap.alter (const ((\cls -> (cls, scPool ch)) <$> scNew ch)) (scKey ch) m

    hotFor :: Sweep -> Int -> Maybe StandingClass -> Maybe DiffTime
    hotFor _ _ Nothing     = Nothing
    hotFor sw key (Just _) = (\since -> max 0 (at (swClock sw) `diffTime` at since))
                               <$> cnHot (conns !! key)

-- | A change's time held is the time, by the sweep's clock, since the class
-- the connection leaves was first seen in its last run: at a sweep, or at
-- its connecting when it holds the class it connected in, whatever its pool
-- did meanwhile; of a new connection, the time since it connected, none
-- when it connected after the sweep read its clock.
prop_sweep_held_for :: Script -> Property
prop_sweep_held_for script@(Script conns sweeps) =
    checkCoverage $
    cover 20 (or [ length (runsOf (before sw (scKey ch))) > 1 | (sw, ch) <- timed ]) "a class first seen at a sweep" $
    cover 20 (or [ isJust (scOld ch) && length (before sw (scKey ch)) > 2 && length (runsOf (before sw (scKey ch))) == 1
                 | (sw, ch) <- timed ]) "a class held from the connecting over sweeps" $
    cover 10 (or [ scOld ch /= scNew ch && or [ scKey ch' == scKey ch && scOld ch' == scNew ch' && scNew ch' == scOld ch
                                              | (sw', ch') <- timed, swRead sw' < swRead sw ]
                 | (sw, ch) <- timed, isJust (scOld ch) ])
             "a class left after its pool changed" $
    cover 10 (or [ isNothing (scOld ch) && cnConnect (conns !! scKey ch) > swClock sw | (sw, ch) <- timed ])
             "a new connection made after the sweep read its clock" $
    conjoin
      [ counterexample (show (sw, ch)) $
          scHeldFor ch === max 0 (at (swClock sw) `diffTime` at (heldSince (before sw (scKey ch))))
      | (sw, ch) <- timed ]
  where
    timed = [ (rdSweep rd, ch) | rd <- rounds script, ch <- rdChanges rd ]

    -- what was seen of the connection before a sweep
    before :: Sweep -> Int -> NonEmpty (Int, StandingClass)
    before sw key = sightings (takeWhile ((< swRead sw) . swRead) sweeps) (conns !! key)

    -- when the class last seen was first seen in its run
    heldSince :: NonEmpty (Int, StandingClass) -> Int
    heldSince = fst . NonEmpty.head . NonEmpty.last . runsOf

-- | What the sweeps count is every run of sightings of a connection but its
-- first, which its registration counted: by the run's class, and nothing
-- else, a pool's change least of all.
prop_sweep_entered :: Script -> Property
prop_sweep_entered script@(Script conns sweeps) =
    checkCoverage $
    cover 15 (or [ length (runsOf (sightings sweeps c)) > 2 | c <- conns ]) "a connection counted twice by the sweeps" $
    cover 10 (or [ map snd (take 1 (NonEmpty.tail (sightings sweeps c))) `notElem` [[], [cnFirst c]] | c <- conns ])
             "a class at the first sweep other than at the connecting" $
    cover 30 (or [ isJust (scOld ch) && scOld ch == scNew ch | rd <- rounds script, ch <- rdChanges rd ])
             "a pool alone changed" $
    conjoin
      [ counterexample (show rdSweep) $
          [ countOf c (ssEntered rdState) | c <- allClasses ]
            === [ length (filter (== c) later) | c <- allClasses ]
      | Round { rdSweep, rdState } <- rounds script
      , let later = [ snd (NonEmpty.head run)
                    | conn <- conns
                    , run <- NonEmpty.tail (runsOf (sightings (takeWhile ((<= swRead rdSweep) . swRead) sweeps) conn)) ] ]

-- | The thread sweeps every interval and traces what the steps give of the
-- connections registered then: the counts with the connects counted so far
-- added to what the sweeps counted, and the changes when there are any.
-- Connections register and end between the sweeps' instants.
prop_sweep_thread :: Script -> Property
prop_sweep_thread (Script conns0 _) =
    checkCoverage $
    cover 30 (any isChanges expected) "changes traced" $
    cover 30 (length sweepTimes > length (filter isChanges expected)) "a sweep without changes" $
    counterexample (show conns) $
    got === expected
  where
    -- seconds for the script's milliseconds, each connection off the whole
    -- second by a time of its own
    conns :: [Conn]
    conns = sortOn cnConnect
      [ c { cnConnect = 1000 * cnConnect c + 500 + i
          , cnLife    = (1000 *) <$> cnLife c
          , cnLater   = [ (1000 * offset, cls) | (offset, cls) <- cnLater c ]
          , cnFlips   = map (1000 *) (cnFlips c)
          , cnHot     = (1000 *) <$> cnHot c }
      | (i, c) <- zip [0 ..] conns0 ]

    interval :: Int
    interval = toMs (Time standingSweepInterval)

    horizon :: Int
    horizon = (maximum (0 : [ cnConnect c + fromMaybe 0 (cnLife c) | c <- conns ]) `div` interval + 2) * interval

    sweepTimes :: [Int]
    sweepTimes = [interval, 2 * interval .. horizon]

    isChanges :: TraceEgressStanding Int -> Bool
    isChanges EgressStandingChanges {} = True
    isChanges EgressStandingCounts {}  = False

    expected :: [TraceEgressStanding Int]
    expected = go emptySweepState sweepTimes
      where
        go :: SweepState Int -> [Int] -> [TraceEgressStanding Int]
        go _ [] = []
        go st (t : ts) =
          let (st', changes, counts, pools) = sweepStep (at t) st (observedAt conns t)
              connected = foldMap (countClass . cnFirst) (filter ((< t) . cnConnect) conns)
          in EgressStandingCounts counts (connected <> ssEntered st') pools
               : [ EgressStandingChanges changes | not (null changes) ]
              ++ go st' ts

    got :: [TraceEgressStanding Int]
    got = runSimOrThrow $ do
      registry <- newStandingRegistry
      out <- newTVarIO []
      let tracer = mkTracer (\ev -> atomically (modifyTVar out (ev :)))
      withAsync (standingSweep tracer registry) $ \_ -> do
        forM_ (zip [0 ..] conns) $ \(key, c) -> async $ do
          threadDelay (ms (cnConnect c))
          now <- getMonotonicTime
          release <- atomically $
            register registry (addrOf key) now
                     (\t -> return (classAt c (toMs t), poolAt c (toMs t), at <$> cnHot c))
          forM_ (cnLife c) $ \life -> do
            threadDelay (ms life)
            atomically release
        threadDelay (ms horizon + 0.0005)
      reverse <$> readTVarIO out
