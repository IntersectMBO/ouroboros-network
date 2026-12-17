{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DerivingVia         #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE NumericUnderscores  #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving  #-}

{-# OPTIONS_GHC -Wno-orphans #-}

-- | The floor's guarantee at the bucket, in IOSim: bearers are threads asking
-- the budget for batches; the oracle is the simulated clock and arithmetic
-- on the parameters, never the bucket.
--
module Test.Mux.FloorBucket (tests) where

import Control.Applicative ((<|>))
import Control.Concurrent.Class.MonadSTM.Strict
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, forever, unless, when)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork (labelThisThread)
import Control.Monad.Class.MonadTest (exploreRaces)
import Control.Monad.Class.MonadThrow (MonadMask, mask_)
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim
import Control.Monad.IOSim qualified as IOSim

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List as List (foldl', sortOn, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64, Word8)

import Network.Mux.Egress.Bucket (GrantSource (..))
import Network.Mux.Egress.Bucket qualified as Bucket
import Network.Mux.Egress.Burst qualified as Burst
import Network.Mux.Egress.Counters qualified as Counters
import Network.Mux.Egress.Floor (FloorClass, FloorState, floorClass)
import Network.Mux.Types (EgressState, MiniProtocolDir, MiniProtocolNum)
import NoThunks.Class (NoThunks (..), OnlyCheckWhnfNamed (..), noThunks,
           unsafeNoThunks)

import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Text.Read (readMaybe)

tests :: TestTree
tests =
  testGroup "Network.Mux.Egress.Bucket floor"
    [ testProperty "the budget stays the ceiling"          prop_ceiling
    , testProperty "a floor grant goes to a tier with a floor" prop_exclusion
    , testProperty "each class gets its share in bytes"   prop_class_share
    , testProperty "turns within a class differ by one"   prop_class_turns
    , testProperty "every floor wait is bounded"          prop_bounded_wait
    , testProperty "same tier: nobody starves under rotation" prop_same_tier
    , testProperty "an idle floor changes nothing"        prop_idle_floor
    , testProperty "counters match the grants"            prop_accounting
    , testProperty "the counters hold no thunks"          prop_stats_no_thunks
    , testProperty "in IO, the state holds no thunks"     prop_state_no_thunks_io
    , testProperty "the floor follows the budget's rate"  prop_floor_follows_rate
    , testProperty "a rate change wakes the floor's pick" prop_floor_rate_change_wakes
    , testProperty "a zero share attaches no floor"       prop_zero_share_floor
    , testProperty "the rest tier takes turns"            prop_rest_turns
    , testProperty "a rest bearer waits at most a round"  prop_rest_wait
    , testProperty "a credited tier is served head first" prop_credited_head_first
    , testProperty "a queued bearer follows its rule"      prop_rule_followed_while_queued
    , testProperty "no timer outlives its request"           prop_timers_follow_requests
    , testProperty "a shared credit is spent once, by whole batches" prop_shared_credit_spent_once
    , testProperty "the fast path charges the rank its rule answers now" prop_fast_path_charges_current_rank
    , testProperty "the bursts are the fold of the grants" prop_bursts_match_grants
    , testProperty "rest bearers alone open no burst"      prop_rest_alone_no_burst
    , testProperty "a cancellation after the grant leaves the counts whole" prop_cancel_after_grant
    , testProperty "a waiting bearer follows the deal"       prop_waiting_follows_deal
    , testProperty "local roots take turns"                   prop_local_root_turns
    , testProperty "a local root's small reply is not held behind a sibling's backlog" prop_local_root_small_reply
    , testProperty "the drain sweeps the burst in progress" prop_drain_sweeps
    ]

--
-- Setup
--

-- | A bearer: its tier, the batch it asks for, and when it starts. Every
-- bearer is backlogged: it asks again the moment it is granted.
data FBearer = FBearer {
    fbTier  :: !Word8,
    fbBatch :: !Int,
    fbStart :: !DiffTime
  }
  deriving Show

data FloorRun = FloorRun {
    frRate     :: !Double,      -- ^ budget, bytes/s
    frCapacity :: !Int,         -- ^ budget and floor capacity
    frPercent  :: !Int,         -- ^ the floor's share, percent
    frDuration :: !DiffTime,    -- ^ how long bearers run after the last start
    frRotation :: !(Maybe Bucket.Rotation),
    frBearers  :: ![FBearer],
    frDirect   :: ![(DiffTime, Int)]  -- ^ direct traffic taken on credit: when, bytes
  }
  deriving Show

floorRate :: FloorRun -> Double
floorRate FloorRun { frRate, frPercent } = frRate * fromIntegral frPercent / 100

lastStart :: FloorRun -> DiffTime
lastStart FloorRun { frBearers } = maximum (0 : map fbStart frBearers)

endTime :: FloorRun -> Time
endTime fr = Time (lastStart fr + frDuration fr)

maxBatch :: FloorRun -> Int
maxBatch FloorRun { frBearers } = maximum (1 : map fbBatch frBearers)

-- | Batches relative to the capacity: control, a chunk, bulk.
genBatch :: Int -> Gen Int
genBatch cap = frequency [ (4, choose (256, max 256 (cap `div` 32)))
                         , (2, choose (256, max 256 (cap `div` 4)))
                         , (1, choose (256, cap)) ]

-- | Strictly increasing start offsets: no two bearers start at once.
genStarts :: Int -> Gen [DiffTime]
genStarts n = do
  gaps <- vectorOf n (choose (1, 50 :: Int))
  return (map (\g -> fromIntegral g / 1000) (scanl1 (+) gaps))

-- | Saturators: bearers each asking for a whole capacity at a time, so one
-- grant empties the budget and the next saturator is always queued; the
-- budget's queue is then never empty. Half the runs they are local roots and
-- no credited bearer reaches the budget; in the rest they are of a credited
-- tier the run allows, so the budget's head is often a floor member too.
genSaturators :: Int -> Int -> Gen [Word8 -> DiffTime -> FBearer]
genSaturators cap n = vectorOf n $ return (\tier start -> FBearer tier cap start)

genRun :: Gen (Word8 -> Bool) -> Gen FloorRun
genRun tierOK = do
  rate    <- choose (1e5, 2e6)
  cap     <- elements [4096, 16384, 65536, 131072]
  percent <- choose (5, 30)
  dur     <- fromIntegral <$> choose (1, 4 :: Int)
  nSat    <- choose (2, 4)
  nCred   <- choose (1, 8)
  ok      <- tierOK
  satTier <- case filter ok [1, 2, 3] of
                  []       -> pure 0
                  credTier -> frequency [ (1, pure 0), (1, elements credTier) ]
  sats    <- genSaturators cap nSat
  creds   <- vectorOf nCred ((,) <$> (suchThat (choose (1, 5)) ok) <*> genBatch cap)
  starts  <- genStarts (nSat + nCred)
  let bearers = zipWith ($) (map ($ satTier) sats ++ [ \s -> FBearer t b s | (t, b) <- creds ]) starts
  return FloorRun { frRate = rate, frCapacity = cap, frPercent = percent, frDuration = dur,
                    frRotation = Nothing, frBearers = bearers, frDirect = [] }

-- | Stalls: direct traffic keeps the budget in debt, so the credited
-- bearers are served by the floor alone, and one alone in the credited queue
-- waits past the burst gap with nothing counted meanwhile. Rest-tier bearers
-- add filler.
genStallRun :: Gen FloorRun
genStallRun = do
  rate    <- choose (1e5, 2e6)
  cap     <- elements [4096, 16384, 65536, 131072]
  percent <- choose (5, 30)
  dur     <- fromIntegral <$> choose (1, 4 :: Int)
  nCred   <- choose (1, 3)
  nRest   <- choose (0, 2)
  creds   <- vectorOf nCred ((,) <$> choose (1, 3) <*> choose (Burst.burstGrantFloor, cap))
  rests   <- vectorOf nRest (genBatch cap)
  starts  <- genStarts (nCred + nRest)
  let bearers = zipWith ($) ([ FBearer t b | (t, b) <- creds ] ++ [ FBearer 4 b | b <- rests ]) starts
      end     = maximum (0 : starts) + dur
  nDirect <- choose (1, 6)
  direct  <- vectorOf nDirect $
    (,) <$> (realToFrac <$> choose (0, realToFrac end :: Double)) <*> choose (cap, 20 * cap)
  return FloorRun { frRate = rate, frCapacity = cap, frPercent = percent, frDuration = dur,
                    frRotation = Nothing, frBearers = bearers, frDirect = sortOn fst direct }

-- | Shrinking keeps at least two bearers asking for a whole capacity, so the
-- budget stays busy and the laws stated for a saturated budget keep their
-- premise.
instance Arbitrary FloorRun where
  arbitrary = genRun (pure (const True))
  shrink fr@FloorRun { frBearers, frDuration } =
       [ fr { frBearers = bs }
       | bs <- shrinkList (const []) frBearers
       , length bs >= 2, length (filter ((== frCapacity fr) . fbBatch) bs) >= 2 ]
    ++ [ fr { frDuration = d } | d <- [1, 2], d < frDuration ]
    ++ [ fr { frBearers = map smaller frBearers }
       | any (\b -> fbBatch b /= frCapacity fr && fbBatch b > 256) frBearers ]
    where
      -- the saturators keep their whole capacity
      smaller b | fbBatch b == frCapacity fr = b
                | otherwise                  = b { fbBatch = 256 }

-- | One grant seen by the harness.
data Grant = Grant {
    gBearer :: !Int,
    gTier   :: !Word8,
    gAsked  :: !Time,
    gAt     :: !Time,
    gBytes  :: !Int,
    gSource :: !GrantSource
  }
  deriving Show

-- | Run the bearers against a budget with the floor attached (or not), until
-- 'endTime'; returns the grants and the budget's counters.
runFloor :: Bool -> FloorRun -> ([Grant], Bucket.BucketStats)
runFloor withFloor fr = let (gs, st, _) = runFloor' withFloor fr in (gs, st)

-- | The same, also returning the requests still waiting at 'endTime', each
-- with the instant it was made: a bearer starved for the whole run shows up
-- here and nowhere else.
runFloor' :: Bool -> FloorRun -> ([Grant], Bucket.BucketStats, [(Int, Time)])
runFloor' withFloor fr = runSimOrThrow (runFloorM Nothing withFloor fr)

-- | 'runFloor'' in any monad, with times relative to the run's start. Given
-- @inspect@, it is handed the budget and the bearers' handles halfway through
-- the run, at its end before the bearers are cancelled, and again after;
-- without, the run is exactly the IOSim one.
runFloorM :: forall m. (MonadAsync m, MonadDelay m, MonadMask m, MonadTimer m)
          => Maybe (Bucket.Bucket m -> [Bucket.BucketHandle m] -> m ())
          -> Bool -> FloorRun -> m ([Grant], Bucket.BucketStats, [(Int, Time)])
runFloorM = runFloorOwnM (const (0, 0))

-- | 'runFloorM' with each bearer reporting its own time to the budget: the
-- wait at the writability gate and the previous batch's write, by bearer.
runFloorOwnM :: forall m. (MonadAsync m, MonadDelay m, MonadMask m, MonadTimer m)
             => (Int -> (DiffTime, DiffTime))
             -> Maybe (Bucket.Bucket m -> [Bucket.BucketHandle m] -> m ())
             -> Bool -> FloorRun -> m ([Grant], Bucket.BucketStats, [(Int, Time)])
runFloorOwnM ownOf inspect_m withFloor fr@FloorRun { frRate, frCapacity, frPercent, frRotation, frBearers, frDirect } = do
    t0 <- getMonotonicTime
    let end = (endTime fr `diffTime` Time 0) `addTime` t0
    budget <- Bucket.newBucket frRate frCapacity frRotation
    if withFloor && frPercent > 0
       then Bucket.attachFloor budget (fromIntegral frPercent / 100)
       else return ()
    grants  <- newTVarIO []
    pending <- newTVarIO Map.empty
    hsas <- forM (zip [0 ..] frBearers) $ \(i, FBearer { fbTier, fbBatch, fbStart }) -> do
      h <- Bucket.registerBearer budget
      atomically $ Bucket.setRank h (Bucket.Rank fbTier)
      fmap ((,) h) $ async $ do
        labelThisThread (bearerLabel i)
        threadDelay fbStart
        -- masked: a grant is recorded before a cancellation can land, so the
        -- harness sees every grant the bucket counted; the wait itself is
        -- blocking STM and stays interruptible
        let loop = do
              asked <- getMonotonicTime
              atomically $ modifyTVar pending (Map.insert i asked)
              mask_ $ do
                (src, _) <- let (gate, wrote) = ownOf i
                            in Bucket.awaitGrantWaited Nothing gate (Bucket.Wrote (Bucket.Rank fbTier) wrote) h fbBatch
                at <- getMonotonicTime
                atomically $ do
                  modifyTVar grants (Grant i fbTier asked at fbBatch src :)
                  modifyTVar pending (Map.delete i)
              loop
        loop
    -- spawned only when there is any, so runs without keep their schedule
    direct <- if null frDirect then return [] else fmap (: []) $ async $
      forM_ frDirect $ \(at, n) -> do
        now <- getMonotonicTime
        threadDelay ((at `addTime` t0) `diffTime` now)
        atomically $ Bucket.takeOnCredit budget (at `addTime` t0) n
    let (hs, as) = unzip hsas
    case inspect_m of
         Nothing -> return ()
         Just inspect -> do
           threadDelay ((end `diffTime` t0) / 2)
           inspect budget hs
    now <- getMonotonicTime
    threadDelay (end `diffTime` now)
    waiting <- Map.toList <$> readTVarIO pending
    mapM_ (\inspect -> inspect budget hs) inspect_m
    mapM_ cancel (direct ++ as)
    gs <- reverse <$> readTVarIO grants
    (st, _, _, _) <- atomically $ Bucket.bucketSnapshot budget end
    mapM_ (\inspect -> inspect budget hs) inspect_m
    return (gs, st, waiting)

credited :: Word8 -> Bool
credited t = t >= 1 && t <= 3

classOf :: Word8 -> Maybe FloorClass
classOf = floorClass

-- | Grants after every bearer has started and before the run ends: the
-- steady state the laws are stated for. At the final instant the harness
-- cancels the bearers one by one, and a credited bearer left alone at the
-- head for that instant takes from the budget; that is the harness, not the
-- scheduler.
steady :: FloorRun -> [Grant] -> [Grant]
steady fr = filter (\g -> gAt g >= Time (lastStart fr) && gAt g < endTime fr)

window :: FloorRun -> DiffTime
window = frDuration

--
-- Laws
--

-- | A run for the ceiling: bearers of any tier, each with a batch of its
-- own up to the capacity, and whole-capacity saturators or none, so the
-- budget is at times dry with the floor full and at times never short.
data CeilingRun = CeilingRun Bool FloorRun
  deriving Show

instance Arbitrary CeilingRun where
  arbitrary = do
    rate    <- choose (1e5, 2e6)
    cap     <- elements [4096, 16384, 65536, 131072, 262144]
    percent <- choose (5, 30)
    dur     <- fromIntegral <$> choose (1, 2 :: Int)
    nSat    <- frequency [ (2, pure 0), (1, choose (1, 3)) ]
    satTier <- choose (0, 4)
    n       <- choose (1, 6)
    bs      <- vectorOf n ((,) <$> choose (0, 4) <*> frequency [ (3, choose (cap `div` 64, cap `div` 4)), (1, choose (cap `div` 8, cap)) ])
    starts  <- genStarts (nSat + n)
    floored <- frequency [ (4, pure True), (1, pure False) ]
    let bearers = zipWith ($) (replicate nSat (FBearer satTier cap) ++ [ FBearer t b | (t, b) <- bs ]) starts
    return $ CeilingRun floored
      FloorRun { frRate = rate, frCapacity = cap, frPercent = percent, frDuration = dur,
                 frRotation = Nothing, frBearers = bearers, frDirect = [] }
  shrink (CeilingRun floored fr@FloorRun { frBearers, frDuration }) =
       [ CeilingRun floored fr { frBearers = bs } | bs <- shrinkList (const []) frBearers, not (null bs) ]
    ++ [ CeilingRun floored fr { frDuration = 1 } | frDuration > 1 ]

-- | Everything granted by any instant is within the budget's rate times the
-- time so far and one capacity, the budget starting full; and, with a floor,
-- one capacity more: the floor's bucket has the budget's capacity and lends
-- what it holds while the budget is dry, on the budget's credit, which the
-- budget then repays by granting nothing of its own.
prop_ceiling :: CeilingRun -> Property
prop_ceiling (CeilingRun floored fr) =
  let (gs, _) = runFloor floored fr
      cap     = fromIntegral (frCapacity fr) :: Double
      debt    = if floored then cap else 0
      sofar   = drop 1 (scanl (+) 0 (map gBytes gs))
      over    = [ (gAt g, granted, bound)
                | (g, granted) <- zip gs sofar
                , let bound = frRate fr * realToFrac (gAt g `diffTime` Time 0) + cap + debt
                , fromIntegral granted > bound ]
      lent    = sum [ gBytes g | g <- gs, gSource g == FromFloor ]
      -- granted past what a budget alone could have, at some instant
      borrowed = or [ fromIntegral granted > frRate fr * realToFrac (gAt g `diffTime` Time 0) + cap
                    | (g, granted) <- zip gs sofar ]
  in checkCoverage
   . cover 10 (floored && lent > 0) "the floor lent"
   . cover 5  borrowed "more granted than a budget alone holds"
   . cover 5  (not floored) "no floor"
   . counterexample ("first over the bound (at, granted, bound): " ++ show (take 1 over))
   $ null over

-- | Only tiers 1 to 3 are served by the floor, over every rank a bearer can
-- hold: the run's non-saturators are re-ranked, some to the unranked (255,
-- every handle's rank before its rule is set) and some past the rest.
prop_exclusion :: Property
prop_exclusion =
  forAllShrink gen shrinkCase $ \(fr0, os) ->
    let retier b o | fbBatch b == frCapacity fr0 = b
                   | otherwise = maybe b (\t -> b { fbTier = t }) o
        fr = fr0 { frBearers = zipWith retier (frBearers fr0) (os ++ repeat Nothing) }
        (gs, _) = runFloor True fr
        wrong = [ g | g <- gs, gSource g == FromFloor, not (credited (gTier g)) ]
        present p = any (p . fbTier) (frBearers fr)
    in checkCoverage
     $ cover 40 (any ((== FromFloor) . gSource) gs)           "a floor grant"
     $ cover 30 (present (== 4))                              "a rest bearer"
     $ cover 30 (present (== 255))                            "an unranked bearer"
     $ cover 30 (present (\t -> t > 4 && t < 255))            "a tier past rest"
     $ counterexample (show fr ++ "\n" ++ show (take 3 wrong)) $ null wrong
  where
    gen = (,) <$> arbitrary
              <*> vectorOf 12 (frequency [ (4, pure Nothing), (1, pure (Just 255))
                                         , (1, Just <$> choose (5, 254)) ])
    -- the run's own shrink, and each override back to the generated tier
    shrinkCase (fr, os) =
         [ (fr', os) | fr' <- shrink fr ]
      ++ [ (fr, take i os ++ Nothing : drop (i + 1) os) | (i, Just _) <- zip [0 :: Int ..] os ]

-- | Each credited class present receives at least its share of the floor
-- over the window, in bytes, by whichever lane served it, less two batches
-- and one capacity. The floor is a lower bound on service: when the budget
-- has slack the cascade serves the class instead, and more.
prop_class_share :: FloorRun -> Property
prop_class_share fr =
  let (gs0, _) = runFloor True fr
      gs = steady fr gs0
      classes = Map.fromListWith (+)
                  [ (c, gBytes g) | g <- gs, Just c <- [classOf (gTier g)] ]
      present = Map.keys (Map.fromList [ (c, ()) | b <- frBearers fr, Just c <- [classOf (fbTier b)] ])
      k = length present
      share = floorRate fr * realToFrac (window fr) / fromIntegral (max 1 k)
      slack = fromIntegral (2 * maxBatch fr + frCapacity fr) :: Double
      bound = share - slack
  in k > 0 ==>
     (counterexample (show (Map.toList classes) ++ " each >= " ++ show bound)
       (all (\c -> fromIntegral (Map.findWithDefault 0 c classes) >= bound) present)
     .&&. maybe (property True) lateBanks (lateRun fr))
  where
    -- A class that arrives once the floor has served others starts the bank
    -- behind the present: its first run of floor grants is at least the bank,
    -- a capacity, and at most the bank, its own batch and the largest batch,
    -- as in the pure core. Saturators are local roots, so only the floor
    -- serves the credited; all but the last credited bearer are partners, the
    -- last a pool relay starting once the floor has granted three capacities.
    lateRun r =
      let cap    = frCapacity r
          secs n = fromIntegral (ceiling (1e6 * fromIntegral n / floorRate r :: Double) :: Integer) / 1e6 :: DiffTime
          sats   = [ b { fbTier = 0 } | b <- frBearers r, fbBatch b == cap ]
          others = [ b | b <- frBearers r, fbBatch b /= cap ]
          early  = [ b { fbTier = 1 } | b <- init others ]
          t0     = maximum (0 : map fbStart (sats ++ early))
          late   = (last others) { fbTier = 2, fbStart = t0 + secs (3 * cap) }
      in if length others < 2 || length sats < 2 then Nothing
         else Just (length sats + length early,
                    r { frBearers = sats ++ early ++ [late], frDuration = secs (4 * cap) + 0.01 })
    lateBanks (n, r) =
      let (gs, _) = runFloor True r
          fl  = [ g | g <- gs, gSource g == FromFloor ]
          run = takeWhile ((== n) . gBearer) (dropWhile ((/= n) . gBearer) fl)
          got = sum (map gBytes run)
          bs  = [ fbBatch b | b <- frBearers r, fbBatch b /= frCapacity r ]
          hi  = frCapacity r + last bs + maximum bs
      in counterexample ("late class's first floor run " ++ show got ++ " not in bank "
                         ++ show (frCapacity r) ++ " .. " ++ show hi)
       $ got >= frCapacity r && got <= hi

-- | Within a class, backlogged bearers get floor turns in rotation: their
-- counts over the window differ by at most one. Stated for a saturated
-- budget: a run in which the cascade reached a credited bearer is discarded,
-- since such a grant puts that bearer at the back of its class out of turn.
prop_class_turns :: FloorRun -> Property
prop_class_turns fr =
  let (gs0, _) = runFloor True fr
      gs = steady fr gs0
      reached = or [ credited (gTier g) | g <- gs, gSource g /= FromFloor ]
      perBearer = Map.fromListWith (+) [ (gBearer g, 1 :: Int) | g <- gs, gSource g == FromFloor ]
      byClass = Map.fromListWith (++)
                  [ (c, [Map.findWithDefault 0 i perBearer])
                  | (i, b) <- zip [0 ..] (frBearers fr), Just c <- [classOf (fbTier b)] ]
      spread ns = maximum ns - minimum ns
  in classify reached "the cascade reached a credited bearer" $
     not reached ==>
     counterexample (show (Map.toList byClass))
   $ all (\ns -> spread ns <= 1) (Map.elems byClass)

-- | Every wait of a credited bearer ends within the round the floor needs
-- to reach it: the bearers ahead of it in its class a batch each and its own
-- batch; as many bytes again for each other class, plus two batches, since
-- fair queuing keeps two backlogged classes within a batch of each, and the
-- bank, a capacity, a returning class may start ahead; and the floor's
-- capacity to refill, all at the floor's rate. A request still
-- waiting at the end counts with the wait it has had: a bearer the floor
-- never reaches shows up there and nowhere else.
prop_bounded_wait :: FloorRun -> Property
prop_bounded_wait fr =
  let (gs0, _, waiting) = runFloor' True fr
      gs = [ g | g <- steady fr gs0, credited (gTier g) ]
      classes = Map.fromListWith (+) [ (c, 1 :: Int) | b <- frBearers fr, Just c <- [classOf (fbTier b)] ]
      k = Map.size classes
      boundFor tier need =
        let nc    = Map.findWithDefault 1 (maybe (error "class") id (classOf tier)) classes
            own   = (nc - 1) * maxBatch fr + need
            bytes = k * own + (k - 1) * (2 * maxBatch fr + frCapacity fr) + frCapacity fr
        in realToFrac (fromIntegral bytes / floorRate fr :: Double) + 0.001 :: DiffTime
      bound g = boundFor (gTier g) (gBytes g)
      late = [ (g, gAt g `diffTime` gAsked g, bound g) | g <- gs, gAt g `diffTime` gAsked g > bound g ]
      stillLate = [ (i, waited, b)
                  | (i, asked) <- waiting
                  , let FBearer { fbTier, fbBatch } = frBearers fr !! i
                  , credited fbTier
                  , let waited = endTime fr `diffTime` asked
                        b      = boundFor fbTier fbBatch
                  , waited > b ]
  in counterexample ("late " ++ show (take 2 late)) (null late)
     .&&. counterexample ("still waiting " ++ show (take 2 stillLate)) (null stillLate)

-- | Fifty partners, bulk batches, rotation longer than the run or re-dealt
-- every second: the cascade serves them in rotation order and the floor must
-- still give each a share, across the moves a re-deal makes at a refresh.
prop_same_tier :: Property
prop_same_tier =
  checkCoverage $
  forAllShrink gen (\fr -> [ fr { frBearers = take n (frBearers fr) } | n <- [8, 4], n < length (frBearers fr) ]) $ \fr ->
    let redeal = maybe False ((< window fr) . Bucket.roPeriod) (frRotation fr)
        turn   = fromIntegral (length (frBearers fr) * frCapacity fr) / floorRate fr
        refreshed = turn > (realToFrac Bucket.tierRefresh :: Double)
    in cover 30 redeal "re-dealt within the run" $
       cover 10 (redeal && refreshed) "re-dealt, and a floor turn outlasts a refresh" $
       cover 10 (not redeal && refreshed) "one deal, and a floor turn outlasts a refresh" $
    let (gs0, _) = runFloor True fr
        gs = steady fr gs0
        perBearer = Map.fromListWith (+) [ (gBearer g, gBytes g) | g <- gs ]
        n = length (frBearers fr)
        bound = floorRate fr * realToFrac (window fr) / fromIntegral n
              - fromIntegral (maxBatch fr + frCapacity fr)
        starved = [ (i, Map.findWithDefault 0 i perBearer) | i <- [0 .. n - 1]
                  , fromIntegral (Map.findWithDefault 0 i perBearer) < bound ]
        -- every bearer is backlogged, so the budget never idles: what the
        -- window grants, by the cascade or the floor (charged to the budget),
        -- is its rate times the window, less a capacity left at the end, the
        -- debt the floor may leave at the start (its capacity and a batch),
        -- and the microsecond a head may oversleep its bytes at each grant
        granted = sum (map gBytes gs)
        cascade = length [ g | g <- gs, gSource g /= FromFloor ]
        conserved = frRate fr * realToFrac (window fr)
                  - fromIntegral (2 * frCapacity fr + maxBatch fr)
                  - fromIntegral (cascade + 1) * frRate fr * 1e-6
    in counterexample ("bound " ++ show bound ++ " starved " ++ show starved) $
            counterexample "the bound is not positive: a window too short to tell" (bound > 0)
       .&&. null starved
       .&&. counterexample ("granted " ++ show granted ++ " < " ++ show conserved
                            ++ ": the budget idled with bearers queued")
              (fromIntegral granted >= conserved)
  where
    -- the bearer count first, then a window long enough for each bearer's
    -- share of the floor to be four batches, so the bound is positive and a
    -- starved bearer shows; the rotation longer than the run, or re-dealt
    -- every second so a waiting bearer moves at each refresh
    gen = do
      fr <- genRun (pure (const True))
      n  <- choose (8, 50)
      starts <- genStarts n
      seed <- arbitrary
      let cap = frCapacity fr
          bearers = [ FBearer 1 cap s | s <- starts ]
          dur = max (frDuration fr)
                    (fromIntegral (ceiling (4 * fromIntegral (cap * n) / floorRate fr :: Double) :: Int))
      period <- elements [1, 10 * dur + 100]
      return fr { frBearers = bearers, frDuration = dur
                , frRotation = Just (Bucket.Rotation seed period 4) }

-- | Bulk bearers and a few small senders, all in one tier, rotation longer
-- than the run, floor off: what the order within the tier does on its own.
genOneTier :: Word8 -> Gen FloorRun
genOneTier tier = do
  fr     <- genRun (pure (const True))
  nBulk  <- choose (2, 12)
  nSmall <- choose (1, 3)
  let cap = frCapacity fr
  bulk   <- vectorOf nBulk  (choose (cap `div` 4, cap))
  small  <- vectorOf nSmall (choose (256, max 256 (cap `div` 32)))
  starts <- genStarts (nBulk + nSmall)
  seed   <- arbitrary
  return fr { frBearers  = zipWith (FBearer tier) (bulk ++ small) starts
            , frPercent  = 0
            , frRotation = Just (Bucket.Rotation seed (10 * frDuration fr + 100) 4) }

shrinkOneTier :: FloorRun -> [FloorRun]
shrinkOneTier fr@FloorRun { frBearers, frDuration } =
     [ fr { frBearers = bs } | bs <- shrinkList (const []) frBearers, length bs >= 2 ]
  ++ [ fr { frDuration = d } | d <- [1, 2], d < frDuration ]

-- | In the rest tier backlogged bearers take turns: over the steady window
-- their grant counts differ by at most one, bulk and small alike, also when
-- a round outlasts a 'Bucket.tierRefresh', so every wait is asked again.
prop_rest_turns :: Property
prop_rest_turns =
  forAllShrink (oneof [genOneTier 4, slow <$> genOneTier 4]) shrinkOneTier $ \fr ->
    let (gs0, _) = runFloor False fr
        gs = steady fr gs0
        n = length (frBearers fr)
        counts = [ length [ () | g <- gs, gBearer g == i ] | i <- [0 .. n - 1] ]
        round' = fromIntegral (sum (map fbBatch (frBearers fr))) / frRate fr :: Double
    in checkCoverage $
       cover 30 (round' > realToFrac Bucket.tierRefresh) "a round outlasts a refresh" $
       cover 30 (round' <= realToFrac Bucket.tierRefresh) "a round within a refresh" $
       cover 60 (length gs > 2 * n) "several rounds" $
       counterexample (show counts)
     $ maximum counts - minimum counts <= 1
  where
    -- the rate lowered so a round, every bearer's batch once, takes two
    -- refreshes; the run four rounds long
    slow fr = let bytes = fromIntegral (sum (map fbBatch (frBearers fr))) :: Double
                  rate  = bytes / (2 * realToFrac Bucket.tierRefresh)
              in fr { frRate = rate
                    , frDuration = fromIntegral (ceiling (4 * bytes / rate) :: Int) }

-- | Local roots take turns like the rest tier, under a rotation whatever
-- the seed: backlogged roots' grant counts over the steady window differ
-- by at most one, bulk and small alike. Half the runs are slow enough that
-- every wait outlasts a 'Bucket.tierRefresh', so the turns must survive the
-- rule being asked again.
prop_local_root_turns :: Property
prop_local_root_turns =
  checkCoverage $
  forAllShrink genRootTurns shrinkOneTier $ \fr ->
    let (gs0, _) = runFloor False fr
        gs = steady fr gs0
        n = length (frBearers fr)
        counts = [ length [ () | g <- gs, gBearer g == i ] | i <- [0 .. n - 1] ]
        refreshed = any (\g -> gAt g `diffTime` gAsked g > Bucket.tierRefresh) gs
    in cover 40 refreshed "a wait outlasts a refresh" $
       cover 40 (not refreshed) "no wait reaches a refresh" $
       cover 70 (length gs > 2 * n) "several rounds" $
       counterexample (show counts)
     $ maximum counts - minimum counts <= 1
  where
    -- slow: the rate at which the others' batches, the largest left out,
    -- take 1.2 to 2 refreshes, so every wait outlasts one; three rounds
    genRootTurns = do
      fr <- genOneTier 0
      slow <- arbitrary
      if not slow then return fr else do
        f <- choose (1.2, 2 :: Double)
        let bs   = map fbBatch (frBearers fr)
            rate = fromIntegral (sum bs - maximum bs) / (f * realToFrac Bucket.tierRefresh)
            r    = fromIntegral (sum bs) / rate
        return fr { frRate = rate, frDuration = fromIntegral (ceiling (3 * r) :: Int) }

-- | The review's scenario: @k@ local roots backlogged a capacity at a time,
-- a partner backlogged too, and another local root asking for a small reply
-- at 0.01 s, under the default rotation period and whatever seed. The reply
-- waits for the @k@ sibling requests queued ahead of it and the partner's
-- floor grants, each a batch on the budget, and nothing else; in half the
-- runs @k@ makes that wait outlast a 'Bucket.tierRefresh'.
data SmallReply = SmallReply {
    srSeed     :: !Word64,
    srRate     :: !Double,
    srCap      :: !Int,
    srSiblings :: !Int
  }
  deriving Show

instance Arbitrary SmallReply where
  arbitrary = do
    seed <- arbitrary
    rate <- choose (1e5, 1e6)
    cap  <- elements [16384, 65536, 131072]
    let batch = fromIntegral cap / rate :: Double
    k <- oneof [ choose (1, 3)
               , pure (ceiling (realToFrac Bucket.tierRefresh / batch) + 1) ]
    return (SmallReply seed rate cap k)
  shrink sr@SmallReply { srSeed, srCap, srSiblings } =
       [ sr { srSeed = 0 } | srSeed /= 0 ]
    ++ [ sr { srCap = 16384 } | srCap /= 16384 ]
    ++ [ sr { srSiblings = k } | k <- shrinkIntegral srSiblings, k >= 1 ]

prop_local_root_small_reply :: Property
prop_local_root_small_reply = checkCoverage $ property $
  \SmallReply { srSeed, srRate, srCap, srSiblings = k } ->
    let batch = realToFrac (fromIntegral srCap / srRate :: Double) :: DiffTime
        own   = realToFrac (256 / srRate :: Double) :: DiffTime
        -- the reply is granted once the budget has paid the k siblings, n
        -- partner floor grants (the floor opens full at 0.01 and refills a
        -- capacity every 10 batches at 10 %) and its own bytes; a grant
        -- falling at the reply's instant is counted. A wake is rounded up to
        -- a microsecond, and a full bucket loses what it would accrue in it:
        -- a microsecond per grant up to the reply's.
        at n  = fromIntegral (k + n) * batch + own
        floors n | 0.01 + fromIntegral n * 10 * batch <= at n = floors (n + 1)
                 | otherwise                                 = n
        n0    = floors 1
        bound = at n0 + fromIntegral (k + n0 + 1) * 1e-6
        crosses = at n0 - 0.01 > Bucket.tierRefresh
        fr = FloorRun { frRate = srRate, frCapacity = srCap, frPercent = 10, frDuration = bound + 1
                      , frRotation = Just (Bucket.Rotation srSeed 599 4)
                      , frBearers = replicate k (FBearer 0 srCap 0)
                                    ++ [ FBearer 0 256 0.01, FBearer 1 srCap 0.01 ]
                      , frDirect = [] }
        (gs, _) = runFloor True fr
        served = case [ gAt g | g <- gs, gBearer g == k ] of
                      [] -> Nothing
                      ts -> Just (minimum ts)
    in cover 30 crosses "the wait outlasts a refresh" $
       cover 30 (not crosses) "the wait within a refresh" $
       cover 20 (n0 > 1) "more than one floor grant ahead" $
       cover 20 (n0 == 1) "one floor grant ahead" $
       counterexample (show (served, bound, n0)) $
         maybe False (<= Time bound) served

-- | A rest bearer never waits longer than one round: a batch for every other
-- bearer, its own, and a capacity to refill, at the budget's rate. Judged on
-- every grant and on every request still waiting when the run ends, so a
-- bearer that is never served fails it rather than escaping it.
prop_rest_wait :: Property
prop_rest_wait =
  forAllShrink (genOneTier 4) shrinkOneTier $ \fr ->
    let (gs0, _, waiting) = runFloor' False fr
        gs = steady fr gs0
        batches = sum (map fbBatch (frBearers fr))
        bound b = realToFrac (fromIntegral (batches + b + frCapacity fr) / frRate fr :: Double)
                  + 0.001 :: DiffTime
        late = [ (Left (gBearer g), gAt g `diffTime` gAsked g) | g <- gs, gAt g `diffTime` gAsked g > bound (gBytes g) ]
            ++ [ (Right i, w) | (i, asked) <- waiting, asked >= Time (lastStart fr)
               , let w = endTime fr `diffTime` asked, w > bound (fbBatch (frBearers fr !! i)) ]
    in classify (not (null waiting)) "requests still waiting at the end" $
       counterexample (show (take 2 late)) $ null late

-- | Below the threshold the dealt place decides and a backlogged head keeps
-- the tier: in a credited tier under a rotation longer than the run, with
-- the floor off, exactly one bearer is served in the steady window.
prop_credited_head_first :: Property
prop_credited_head_first =
  forAllShrink (genOneTier 2) shrinkOneTier $ \fr ->
    let (gs0, _) = runFloor False fr
        served = Map.keys (Map.fromList [ (gBearer g, ()) | g <- steady fr gs0 ])
    in counterexample (show served) $ length served === 1

-- | With nobody credited, the run with the floor is the run without it,
-- through a change of the budget's rate halfway, which the floor follows:
-- credited bearers arriving after the change are served as by a floor
-- attached at the new rate.
prop_idle_floor :: Property
prop_idle_floor =
  forAll gen $ \(fr, factor, creds) ->
    let -- credited bearers start after the change: halfway is
        -- (lastStart + 3 dur + spread) / 2, before lastStart + 2 dur
        late = fr { frBearers = frBearers fr ++
                      [ FBearer t b (lastStart fr + 2 * frDuration fr + s) | (t, b, s) <- creds ] }
        runLate atStart = runSimOrThrow $ do
          calls <- newTVarIO (0 :: Int)
          let change budget _ = do
                n <- atomically $ stateTVar calls (\k -> (k, k + 1))
                when (n == 0) $ do
                  now <- getMonotonicTime
                  atomically $ Bucket.setBucketRate budget now (frRate fr * factor)
                  unless atStart $ Bucket.attachFloor budget (fromIntegral (frPercent fr) / 100)
          (gs, _, _) <- runFloorM (Just change) atStart late
          return [ (gBearer g, gAt g, gBytes g, gSource g) | g <- gs ]
        followed = runLate True
        floorBytes = sum [ b | (_, _, b, FromFloor) <- followed ]
        run withFloor = runSimOrThrow $ do
          calls <- newTVarIO (0 :: Int)
          -- the hook runs halfway, at the end and after: the change is the first
          let change budget _ = do
                n <- atomically $ stateTVar calls (\k -> (k, k + 1))
                when (n == 0) $ do
                  now <- getMonotonicTime
                  atomically $ Bucket.setBucketRate budget now (frRate fr * factor)
          (gs, _, _) <- runFloorM (Just change) withFloor fr
          return [ (gBearer g, gAt g, gBytes g) | g <- gs ]
    in checkCoverage
     $ cover 30 (factor > 1) "rate raised"
     $ cover 20 (factor < 1) "rate lowered"
     $ cover 30 (floorBytes > frCapacity fr) "the floor refilled after the change"
     $ counterexample ("factor " ++ show factor)
     $ run True === run False
       .&&. counterexample "followed through the change vs attached after it"
              (followed === runLate False)
  where
    gen = do
      fr     <- genRun (pure (\t -> t == 0 || t >= 4))
      factor <- elements [0.5, 2, 4 :: Double]
      nC     <- choose (1, 4)
      cs     <- vectorOf nC ((,) <$> choose (1, 3) <*> genBatch (frCapacity fr))
      starts <- genStarts nC
      return (fr, factor, [ (t, b, s) | ((t, b), s) <- zip cs starts ])

-- | A floor at a zero share serves nobody: a bucket at a zero rate would
-- grant without limit, so none is attached, and a credited bearer behind
-- two saturators waits as under no floor, for longer than a floor at any
-- share takes for its batch; at any positive share, however small, it is
-- served.
prop_zero_share_floor :: Property
prop_zero_share_floor =
  forAllShrink gen shrinkCase $ \(rate, cap, tier, share) ->
    let outcome = runSimOrThrow $ do
          budget <- Bucket.newBucket rate cap Nothing
          Bucket.attachFloor budget share
          roots <- forM [0, 0.001 :: DiffTime] $ \start -> do
            h <- Bucket.registerBearer budget
            atomically $ Bucket.setRank h (Bucket.Rank 0)
            let loop = Bucket.awaitGrant h cap >> loop
            async (threadDelay start >> loop)
          threadDelay 0.01
          h <- Bucket.registerBearer budget
          atomically $ Bucket.setRank h (Bucket.Rank tier)
          grant <- async (Bucket.awaitGrant h cap)
          threadDelay (realToFrac (10 * fromIntegral cap / rate :: Double))
          still   <- poll grant
          pending <- atomically (Bucket.floorPending budget)
          cancel grant
          mapM_ cancel roots
          return (isNothing still, pending)
    in checkCoverage $
       cover 20 (share == 0) "zero share" $
       cover 20 (share < 0) "negative share" $
       cover 40 (share > 0) "positive share" $
       cover 20 (share > 0 && share < 0.05) "positive share under 5%" $
       -- two-sided: the floor opens full, so at any positive share it serves
       -- the batch at once and the window's absence is not vacuous
       outcome === (share <= 0, 0)
  where
    -- zero, the boundary, as an atom; below it, as far as a full negative
    -- rate; above it, log-uniform from a millionth to the whole budget
    gen = (,,,) <$> choose (1e3, 1e5) <*> elements [4096, 16384, 65536] <*> choose (1, 3 :: Word8)
                <*> frequency [ (1, pure 0), (1, negate <$> choose (1e-6, 1 :: Double))
                              , (2, (10 **) <$> choose (-6, 0)) ]
    shrinkCase (rate, cap, tier, share) =
         [ (rate, c, tier, share) | c <- [4096, 16384], c < cap ]
      ++ [ (rate, cap, t, share) | t <- [1 .. tier - 1] ]
      ++ [ (rate, cap, tier, s) | s <- [-1, 0, 1], abs s < abs share || (share > 0 && share < 1 && s == 1) ]

-- | A bearer's rule changes while it waits. Two tier-0 saturators keep the
-- budget busy, so a bearer at rest never reaches it. Forward: a bearer queues
-- at rest, its rule turns credited at @rcAt@, and the floor must serve it
-- within a refresh of that. Backward: a credited bearer takes one batch from
-- the floor and queues for the next while the floor refills, slowly enough
-- that the refresh comes first; its rule turns rest at @rcAt@, and within a
-- refresh it has left the floor's queue and waits at rest; cancelled then,
-- it leaves the budget's queue under the keys it holds now, not the ones it
-- queued with.
data RuleChange = RuleChange {
    rcRate    :: !Double,
    rcCap     :: !Int,
    rcPercent :: !Int,
    rcTier    :: !Word8,     -- ^ the credited tier
    rcAt      :: !DiffTime,  -- ^ when the rule changes, after the bearer queued
    rcToRest  :: !Bool       -- ^ credited to rest, else rest to credited
  }
  deriving Show

instance Arbitrary RuleChange where
  arbitrary = do
    rcCap     <- elements [16384, 65536, 131072]
    rcPercent <- choose (5, 30)
    rcTier    <- choose (1, 3)
    rcToRest  <- arbitrary
    -- backward, the floor must not refill the bearer's next batch before the
    -- refresh after the change sees it: a refill time past a refresh and
    -- the change early in it
    (rcRate, rcAt) <-
      if rcToRest
         then do
           refill <- choose (realToFrac Bucket.tierRefresh + 1, 40 :: Double)
           at'    <- choose (0.1, 2 :: Double)
           return (fromIntegral rcCap / (refill * fromIntegral rcPercent / 100), realToFrac at')
         else (,) <$> choose (1e5, 1e6) <*> (realToFrac <$> choose (0.1, 3 :: Double))
    return RuleChange { rcRate, rcCap, rcPercent, rcTier, rcAt, rcToRest }
  shrink rc@RuleChange { rcTier, rcPercent } =
       [ rc { rcTier = 1 }     | rcTier /= 1 ]
    ++ [ rc { rcPercent = 10 } | rcPercent /= 10 ]

prop_rule_followed_while_queued :: RuleChange -> Property
prop_rule_followed_while_queued rc@RuleChange { rcRate, rcCap, rcPercent, rcTier, rcAt, rcToRest } =
    counterexample (show rc) $
    classify rcToRest "credited to rest" $
      runSimOrThrow $ do
        budget <- Bucket.newBucket rcRate rcCap Nothing
        Bucket.attachFloor budget (fromIntegral rcPercent / 100)
        -- the saturators, a whole capacity at a time, forever
        sats <- forM [0, 0.001] $ \d -> do
          h <- Bucket.registerBearer budget
          atomically $ Bucket.setRank h (Bucket.Rank 0)
          async $ threadDelay d >> forever (Bucket.awaitGrant h rcCap)
        -- the bearer whose rule will change
        ruleVar <- newTVarIO (Bucket.Rank (if rcToRest then rcTier else 4))
        h <- Bucket.registerBearer budget
        atomically $ Bucket.setRankSource h (\_ -> readTVar ruleVar)
        threadDelay 0.01
        t0 <- getMonotonicTime
        victim <- async $ do
          when rcToRest $ Bucket.awaitGrant h rcCap      -- the floor's full bucket, at once
          Bucket.awaitGrant h (if rcToRest then rcCap else need)
          getMonotonicTime
        threadDelay rcAt
        atomically $ writeTVar ruleVar (Bucket.Rank (if rcToRest then 4 else rcTier))
        r <- if rcToRest
                then do
                  -- within a refresh: out of the floor's queue, waiting at rest
                  threadDelay (Bucket.tierRefresh + 0.1)
                  still <- poll victim
                  fp <- atomically $ Bucket.floorPending budget
                  (_, _, _, byTier) <- getMonotonicTime >>= atomically . Bucket.bucketSnapshot budget
                  -- cancelled, it leaves the budget's queue under its current keys
                  cancel victim
                  fp' <- atomically $ Bucket.floorPending budget
                  (_, _, queued', _) <- getMonotonicTime >>= atomically . Bucket.bucketSnapshot budget
                  return $ counterexample (show (still, fp, Map.toList byTier, fp', queued'))
                         $ isNothing still .&&. fp === 0 .&&. Map.lookup 4 byTier === Just 1
                           .&&. fp' === 0 .&&. queued' === 2
                else do
                  -- within a refresh and the floor's own time for the batch
                  let bound = rcAt + Bucket.tierRefresh
                            + realToFrac (fromIntegral need / (rcRate * fromIntegral rcPercent / 100) :: Double)
                            + 0.1
                  served <- timeout bound (wait victim)
                  return $ counterexample ("served " ++ show (fmap (`diffTime` t0) served) ++ " bound " ++ show bound)
                         $ maybe False (\at -> at `diffTime` t0 <= bound) served
        mapM_ cancel sats
        return (r .&&. headDemoted .&&. arrivalKept)
  where
    need = max 256 (rcCap `div` 4)
    -- moved by a refresh, a bearer keeps its order of arrival: queued at rest
    -- before a bearer of the credited tier, and turned credited before its
    -- refresh, it is served first at that tier. The budget is in debt past
    -- the refresh, so neither is served before it.
    arrivalKept = runSimOrThrow $ do
      budget <- Bucket.newBucket rcRate rcCap Nothing
      t0 <- getMonotonicTime
      let debt = ceiling (rcRate * realToFrac (Bucket.tierRefresh + 1)) :: Int
      atomically $ Bucket.takeOnCredit budget t0 (rcCap + debt)
      ruleVar <- newTVarIO (Bucket.Rank 4)
      hv <- Bucket.registerBearer budget
      atomically $ Bucket.setRankSource hv (\_ -> readTVar ruleVar)
      v <- async $ Bucket.awaitGrant hv need >> getMonotonicTime
      hb <- Bucket.registerBearer budget
      atomically $ Bucket.setRank hb (Bucket.Rank rcTier)
      b <- async $ threadDelay 0.001 >> Bucket.awaitGrant hb need >> getMonotonicTime
      threadDelay rcAt
      atomically $ writeTVar ruleVar (Bucket.Rank rcTier)
      tv <- wait v
      tb <- wait b
      return $ counterexample ("arrival: the moved bearer served " ++ show (tv `diffTime` t0)
                               ++ ", the later arrival " ++ show (tb `diffTime` t0))
             $ tv < tb
    -- the head's rule turns rest while it sleeps for its bytes: at the grant
    -- it moves behind the stranger queued after it, which must be woken and
    -- served when the bytes are there, not at its own refresh
    headDemoted = runSimOrThrow $ do
      budget <- Bucket.newBucket rcRate rcCap Nothing
      t0 <- getMonotonicTime
      let debt = ceiling (rcRate * (realToFrac rcAt + 0.5)) :: Int
      atomically $ Bucket.takeOnCredit budget t0 (rcCap + debt)
      ruleVar <- newTVarIO (Bucket.Rank rcTier)
      hv <- Bucket.registerBearer budget
      atomically $ Bucket.setRankSource hv (\_ -> readTVar ruleVar)
      v <- async $ Bucket.awaitGrant hv need
      hb <- Bucket.registerBearer budget
      atomically $ Bucket.setRank hb (Bucket.Rank 3)
      b <- async $ threadDelay 0.001 >> Bucket.awaitGrant hb need >> getMonotonicTime
      threadDelay rcAt
      atomically $ writeTVar ruleVar (Bucket.Rank 4)
      let ready = realToFrac (fromIntegral (debt + need) / rcRate :: Double)
          bound = ready + 0.01   -- the wake-up's microsecond rounding
      served <- timeout (bound + 1) (wait b)
      cancel v
      return $ counterexample ("head demoted: stranger served "
                               ++ show (fmap (`diffTime` t0) served) ++ " bound " ++ show bound)
             $ maybe False (\at -> at `diffTime` t0 <= bound) served

-- | So the no-thunks properties here and in "Test.Mux" can inspect a
-- bucket's counters, and in IO its whole state.
instance NoThunks Bucket.BucketStats
instance NoThunks Bucket.TierGrants
instance NoThunks Bucket.Served
instance NoThunks (Bucket.Bucket IO)
instance NoThunks (Bucket.Floor IO)
instance NoThunks (Bucket.BucketHandle IO)
instance NoThunks Bucket.BurstState
instance NoThunks Bucket.Detector
instance NoThunks Bucket.Open
instance NoThunks Bucket.Burst
instance NoThunks Bucket.Rotation
instance NoThunks Bucket.Ticket
instance NoThunks FloorState
instance NoThunks FloorClass

-- | And the scheduling counters.
instance NoThunks Counters.SchedulingCounts
instance NoThunks Counters.TierCounts
deriving via OnlyCheckWhnfNamed "EgressState" EgressState
  instance NoThunks EgressState
deriving via OnlyCheckWhnfNamed "MiniProtocolNum" MiniProtocolNum
  instance NoThunks MiniProtocolNum
deriving via OnlyCheckWhnfNamed "MiniProtocolDir" MiniProtocolDir
  instance NoThunks MiniProtocolDir

-- | A strict TVar in IO is a GHC TVar, whose contents nothunks reads.
instance NoThunks a => NoThunks (StrictTVar IO a) where
  showTypeOf _ = "StrictTVar IO"
  wNoThunks ctxt = wNoThunks ctxt . toLazyTVar

-- | With a floor attached, the budget's counters hold no thunks either; nor
-- do they after the run's grants are replayed into the served record half a
-- 'Bucket.servedWindow' apart, so its prune, which a run of seconds never
-- reaches, runs every other grant.
prop_stats_no_thunks :: FloorRun -> Property
prop_stats_no_thunks fr = case runFloor True fr of
  (gs, !st) ->
    let step s (k, g) = Bucket.recordServed (gTier g) (fromIntegral (gBearer g))
                          ((fromIntegral k * Bucket.servedWindow / 2) `addTime` gAt g) 0 0 s
        !later = List.foldl' step st (zip [1 :: Int ..] gs)
    in checkCoverage
     $ cover 95 (Bucket.bsServedPruned later > Bucket.bsServedPruned st) "pruned" $
       cover 60 (Map.size (Bucket.bsServed later) >= 2) "kept through a prune" $
            counterexample ("run: " ++ show (unsafeNoThunks st)) (isNothing (unsafeNoThunks st))
       .&&. counterexample ("replayed: " ++ show (unsafeNoThunks later)) (isNothing (unsafeNoThunks later))

-- | In IO, where a TVar's contents can be inspected: halfway through a run
-- and after it, the budget, its floor and the bearers' handles hold no thunks.
-- Wall-clock time, so the runs are short; leaving state behind does not need
-- a long one.
prop_state_no_thunks_io :: FloorRun -> Property
prop_state_no_thunks_io fr0 = withNumTests 20 $ ioProperty $ do
    found <- newIORef []
    _ <- runFloorM (Just $ \budget hs -> do
                     -- the list is the harness's, built lazily; the handles in it are not
                     _ <- evaluate (foldr seq () hs)
                     r <- (<|>) <$> noThunks ["budget"] budget <*> noThunks ["handles"] hs
                     mapM_ (\info -> modifyIORef' found (info :)) r)
                   True fr
    infos <- readIORef found
    moved <- movedNoThunks
    return $ counterexample (show infos) (null infos)
        .&&. counterexample ("moved: " ++ show moved) (isNothing moved)
  where
    fr = fr0 { frDuration = min 0.3 (frDuration fr0)
             , frBearers  = [ b { fbStart = min 0.1 (fbStart b) } | b <- frBearers fr0 ] }
    -- a run of seconds never reaches a refresh: here the head's rule turns
    -- rest while it sleeps for its bytes, so at its grant it is moved behind
    -- two backlogged strangers ('Bucket.tierRefresh' is not waited for), and
    -- the budget is inspected while it waits under the key it was moved to
    rate = max 5e5 (frRate fr0)
    cap  = frCapacity fr0
    need = min 16384 cap
    movedNoThunks = do
      budget <- Bucket.newBucket rate cap Nothing
      t0 <- getMonotonicTime
      let debt = ceiling (rate * 0.02) :: Int
      atomically $ Bucket.takeOnCredit budget t0 (cap + debt)
      ruleVar <- newTVarIO (Bucket.Rank 3)
      hv <- Bucket.registerBearer budget
      atomically $ Bucket.setRankSource hv (\_ -> readTVar ruleVar)
      v <- async $ Bucket.awaitGrant hv need
      bs <- forM [1, 2 :: Int] $ \_ -> do
        h <- Bucket.registerBearer budget
        atomically $ Bucket.setRank h (Bucket.Rank 3)
        async (threadDelay 0.001 >> forever (Bucket.awaitGrant h need) :: IO ())
      threadDelay 0.005
      atomically $ writeTVar ruleVar (Bucket.Rank 4)
      threadDelay (0.1 + realToFrac (fromIntegral (debt + need) / rate :: Double))
      r <- noThunks ["moved"] budget
      mapM_ cancel (v : bs)
      return r

-- | A run, with the bursts the budget closed over it, drained at the end
-- before the bearers are cancelled, the one in progress closed as it
-- stands: the cancellation instant interleaves leaves and grants in the
-- scheduler's order, which decides what a lapsed burst held open by the
-- queue counts, so it is kept out.
runFloorBursts :: FloorRun -> ([Grant], [(Int, Time)], [Bucket.Burst])
runFloorBursts fr = runSimOrThrow $ do
    calls  <- newTVarIO (0 :: Int)
    bursts <- newTVarIO []
    let drain budget _ = do
          n <- atomically $ stateTVar calls (\c -> (c, c + 1))
          -- the second call is the one at the end, before the cancellation
          when (n == 1) $ do
            now <- getMonotonicTime
            atomically (Bucket.drainBurstsAt budget now >>= writeTVar bursts)
    (gs, _, waiting) <- runFloorOwnM (\i -> (burstGate i, 0)) (Just drain) True fr
    (,,) gs waiting <$> readTVarIO bursts

-- | Bearer @i@'s writability wait in 'runFloorBursts': distinct per bearer and
-- never zero, so the detector's sum of them is pinned.
burstGate :: Int -> DiffTime
burstGate i = fromIntegral (i + 1) / 1e6

-- | What the budget holds at the end of a run is the fold of the grants the
-- harness saw before it over the detector's own rules, each queued request
-- of a credited bearer counted in the credited queue from its request to
-- its grant, or to the end if it is still waiting then: a grant is noted
-- while its request is still queued, so a request queued across a gap is a
-- stall inside the burst. The peak queue is compared within one: two queue
-- changes in the same simulated instant are ordered by the scheduler, not
-- by the clock, and a request granted the instant it queued is a fast-path
-- grant to the harness. Saturated runs and stalled ones.
prop_bursts_match_grants :: Property
prop_bursts_match_grants = checkCoverage $
  forAllShrink (oneof [arbitrary, genStallRun]) shrinkBursts $ \fr ->
    let (gs, waiting, got) = runFloorBursts fr
        (crossed, left)    = runRankSwitch fr
    in cover 20 crossed "a credited request queued across the switch" $
       burstsMatch fr gs waiting got
       .&&. counterexample ("busy time after the run " ++ show left)
              (maybe False (uncurry (==)) left)

-- | The same run with every bearer's rule switched halfway, credited to rest
-- and the rest to credited, so a queued request moves across with its
-- bearer: once all are cancelled the credited count is back at zero and no
-- busy time accrues. Whether a credited request was queued across the switch,
-- and the busy time just after the cancellation and a second later.
runRankSwitch :: FloorRun -> (Bool, Maybe (DiffTime, DiffTime))
runRankSwitch fr = runSimOrThrow $ do
    calls <- newTVarIO (0 :: Int)
    busy  <- newTVarIO Nothing
    let switch budget hs = do
          n <- atomically $ stateTVar calls (\c -> (c, c + 1))
          case n of
            0 -> atomically $ sequence_
                   [ Bucket.setRank h (Bucket.Rank (if credited (fbTier b) then 4 else 2))
                   | (h, b) <- zip hs (frBearers fr) ]
            2 -> do
              t0 <- getMonotonicTime
              (st0, _, _, _) <- atomically $ Bucket.bucketSnapshot budget t0
              threadDelay 1
              t1 <- getMonotonicTime
              (st1, _, _, _) <- atomically $ Bucket.bucketSnapshot budget t1
              atomically $ writeTVar busy (Just (Bucket.bsBusyTime st0, Bucket.bsBusyTime st1))
            _ -> return ()
    (gs, _, _) <- runFloorM (Just switch) True fr
    left <- readTVarIO busy
    let half = Time ((endTime fr `diffTime` Time 0) / 2)
    return ( any (\g -> credited (gTier g) && gAsked g < half && half < gAt g) gs
           , left )

-- | Any bearers kept, none of the saturated runs' premises needed.
shrinkBursts :: FloorRun -> [FloorRun]
shrinkBursts fr@FloorRun { frBearers, frDuration } =
     [ fr { frBearers = bs } | bs <- shrinkList (const []) frBearers, not (null bs) ]
  ++ [ fr { frDuration = d } | d <- [1, 2], d < frDuration ]
  ++ [ fr { frDirect = ds } | ds <- shrinkList (const []) (frDirect fr) ]

burstsMatch :: FloorRun -> [Grant] -> [(Int, Time)] -> [Bucket.Burst] -> Property
burstsMatch fr gs waiting got =
    classify (length got > 1) "more than one burst" $
    classify (any ((> 0) . Bucket.bFiller) got) "filler counted" $
    classify (any stall gs) "a floor grant ends a stall" $
    cover 50 (any ((> 0) . Bucket.bWaitWritable) got) "a writability wait recorded" $
    counterexample (show (got, want)) $
         counterexample "records" (map strip got === map strip want)
    .&&. counterexample "peaks" (and (zipWith (\a b -> abs (Bucket.bPeakQueued a - Bucket.bPeakQueued b) <= 1) got want))
  where
    gap  = Burst.gapFor (frRate fr) (frCapacity fr)
    end  = endTime fr
    strip b = b { Bucket.bPeakQueued = 0 }
    -- the events the bucket told the detector before the end, as (instant,
    -- order, event); a request still waiting at the end stays queued
    before = [ g | g <- gs, gAt g < end ]
    events = sortOn (\(t, o, _) -> (t, o)) $
         [ (gAt g, 0 :: Int, Left g) | g <- before ]
      ++ concat [ [ (gAsked g, 2, Right 1), (gAt g, 1, Right (-1)) ]
                | g <- before, gAsked g < gAt g, Burst.creditedTier (gTier g) ]
      ++ [ (asked, 2, Right 1)
         | (i, asked) <- waiting, Burst.creditedTier (fbTier (frBearers fr !! i)) ]
    step (q, d) (t, _, ev) = case ev of
      Left g  -> (q, Burst.burstGrant gap t (gTier g) (fromIntegral (gBearer g)) (gBytes g)
                                      (gAt g `diffTime` gAsked g) (burstGate (gBearer g)) d)
      Right k -> let q' = q + k in (q', Burst.burstQueued gap t q' d)
    want = fst $ Burst.takeBursts $ Burst.closeOpen $ Burst.burstSweep gap end
                                  $ snd $ List.foldl' step (0, Burst.emptyDetector) events
    -- a counting floor grant, queued since before the last counting grant,
    -- which was more than the gap ago
    counts g = Burst.countsAsBurst (gTier g) (gBytes g)
    stall g  = gSource g == FromFloor && counts g
            && case [ gAt h | h <- before, counts h, gAt h < gAt g ] of
                 [] -> False
                 ts -> let prev = maximum ts
                       in gAsked g <= prev && gAt g `diffTime` prev > gap

-- | A bearer catching up at rest rank or unranked, or several: no burst, no
-- busy period.
prop_rest_alone_no_burst :: Property
prop_rest_alone_no_burst =
  checkCoverage $
  forAllShrink (elements [4, 255] >>= genOneTier) shrinkOneTier $ \fr ->
    let (gs, _, got) = runFloorBursts fr
        (_, st) = runFloor False fr
        tiers = map fbTier (take 1 (frBearers fr))
    in cover 40 (tiers == [4]) "rest" $
       cover 40 (tiers == [255]) "unranked" $
       cover 50 (any ((>= Burst.burstGrantFloor) . gBytes) gs) "a grant at least the burst floor" $
       classify (length gs > 10) "many grants" $
       counterexample (show (got, Bucket.bsBursts st, Bucket.bsBusyTime st)) $
         got === [] .&&. Bucket.bsBursts st === 0 .&&. Bucket.bsBusyTime st === 0

-- | One credited grant, then silence: the counters' drain returns its burst
-- once the gap has passed, and nothing before.
prop_drain_sweeps :: Property
prop_drain_sweeps =
  checkCoverage $
  forAllShrink gen (const []) $ \(rate, cap, delay) ->
    let gap = specGap rate cap
        (t0, early, late) = runSimOrThrow $ do
          budget <- Bucket.newBucket rate cap Nothing
          h <- Bucket.registerBearer budget
          atomically $ Bucket.setRank h (Bucket.Rank 2)
          Bucket.awaitGrant h cap
          t <- getMonotonicTime
          e <- atomically $ Bucket.takeBurstsAt budget (delay `addTime` t)
          l <- atomically $ Bucket.takeBurstsAt budget ((gap + 1) `addTime` t)
          return (t, e, l)
        -- the one grant, granted at once, closed by the gap at that grant
        n = fromIntegral cap
        want = Burst.Burst { Burst.bStart = t0, Burst.bEnd = t0, Burst.bCapped = False
                           , Burst.bBytes = n, Burst.bBatches = 1
                           , Burst.bTiers = Map.singleton 2 (Burst.TierGrants n 1)
                           , Burst.bFiller = 0, Burst.bWidth = 1, Burst.bPeakQueued = 0
                           , Burst.bWaitTokens = 0, Burst.bWaitWritable = 0 }
    in cover 30 (delay > gap) "drained after the gap" $
       cover 20 (delay < gap) "drained before the gap" $
       cover 5 (delay == gap) "drained at the gap exactly" $
       cover 15 (gap > Burst.burstGap) "the refill sets the gap" $
       cover 15 (gap == Burst.burstGap) "the floor sets the gap" $
       counterexample (show (gap, delay, early, late)) $
         if delay > gap
            then early === [want] .&&. late === []
            else early === [] .&&. late === [want]
  where
    -- the gap from its specification, not from 'Burst.gapFor': the round
    -- trip, or the time to refill the capacity from empty if longer
    specGap :: Double -> Int -> DiffTime
    specGap rate cap = max 0.1 (realToFrac (fromIntegral cap / rate :: Double))
    -- the delay straddles the gap, lands on it now and then, and the gap
    -- is set by either term
    gen = do
      rate <- choose (1e5, 2e6)
      cap  <- elements [16384, 65536, 131072]
      f    <- frequency [(1, pure 1), (6, choose (0.05, 3 :: Double))]
      return (rate, cap, realToFrac f * specGap rate cap)

-- | A bearer cancelled in the instant its queued grant commits: the
-- exception lands after the grant's transaction and before the mask is
-- back, when the request is already out of the queue, and the credited
-- queue count must come out right. The canceller waits for the queue to
-- empty, so its throw always follows the commit; the bearer's thread dies
-- holding its grant, which is the caller's problem, not the bucket's.
-- Explored with IOSimPOR, whose default schedule lands the throw in the
-- window. A rank-0 bearer empties the bucket, a rank-2 bearer queues for a
-- second and is cancelled as it is granted, a third then queues for a
-- second. Busy time is the seconds a credited bearer was queued, and the
-- one burst closes after the gap only if the count is back at zero.
prop_cancel_after_grant :: Property
prop_cancel_after_grant =
  conjoin [ counterexample ("floor " ++ show fl) (explore fl) | fl <- [False, True] ]
  where
    -- with a floor, a rank-2 bearer drains it first, so the cancelled one
    -- waits in both queues and is granted by the budget a second later:
    -- one more second of busy time
    explore fl =
      IOSim.exploreSimTrace id (sim fl) $ \_ trace ->
        case IOSim.traceResult False trace of
          Left e -> counterexample (show e) False
          Right (survived, busy, bursts) ->
            classify survived "the bearer returned before the throw" $
            counterexample (show (survived, busy, bursts)) $
              busy === (if fl then 3 else 2) .&&. bursts === 1

    sim :: forall s. Bool -> IOSim s (Bool, DiffTime, Int)
    sim fl = do
      exploreRaces
      budget <- Bucket.newBucket 4096 4096 Nothing
      when fl $ Bucket.attachFloor budget 0.1
      let bearer tier = do
            h <- Bucket.registerBearer budget
            atomically $ Bucket.setRank h (Bucket.Rank tier)
            return h
          queued = do
            (_, _, n, _) <- Bucket.bucketSnapshot budget (Time 0)
            return n
      a <- bearer 0
      b <- bearer 2
      d <- bearer 2
      Bucket.awaitGrant a 4096                 -- the bucket is empty for a second
      when fl $ do                             -- the floor serves c, on credit:
        c <- bearer 2                          -- the budget empty for two
        Bucket.awaitGrant c 4096
      bt <- async (Bucket.awaitGrant b 4096)   -- queued until the tokens are back
      dt <- async $ do                         -- queued behind b, still queued
        atomically (queued >>= check . (== 1))  -- when b is granted and cancelled
        Bucket.awaitGrant d 4096
      canceller <- async $ do
        atomically (queued >>= check . (== 2))  -- both queued
        atomically (queued >>= check . (== 1))  -- b granted: the transaction committed
        cancel bt
      wait canceller
      survived <- either (const False) (const True) <$> waitCatch bt
      wait dt
      now <- getMonotonicTime
      (st, _, _, _) <- atomically $ Bucket.bucketSnapshot budget now
      bursts <- atomically $ Bucket.takeBurstsAt budget (3 `addTime` now)
      return (survived, Bucket.bsBusyTime st, length bursts)

-- | Two partners, both backlogged a capacity at a time, under a rotation
-- of nine to twelve seconds with the floor off: the strict cascade serves
-- whichever holds the lower key, and the other waits. The served
-- bearer re-asks on every request, so its place is the current period's
-- within a batch of each boundary; the waiting one re-asks only at its
-- refreshes, every 'Bucket.tierRefresh' from its request, so until then it
-- holds the place it queued with. It is served at the first instant its
-- key is the lower, within two batches, and never before. The places come
-- from the pure deal, not from the bucket. Those periods keep every
-- boundary at least a second from every refresh over five periods, and a
-- batch is a third of a second at most, so no two key changes fall inside
-- one service window.
data Deal = Deal {
    dlSeed   :: !Word64,
    dlPeriod :: !DiffTime,
    dlRate   :: !Double,
    dlCap    :: !Int
  }
  deriving Show

instance Arbitrary Deal where
  arbitrary = Deal <$> arbitrary
                   <*> (fromIntegral <$> choose (9, 12 :: Int))
                   <*> choose (2e5, 1e6)
                   <*> elements [16384, 65536]
  shrink Deal { dlSeed, dlPeriod, dlRate, dlCap } =
       [ Deal 0 dlPeriod dlRate dlCap | dlSeed /= 0 ]
    ++ [ Deal dlSeed 9 dlRate dlCap | dlPeriod /= 9 ]
    ++ [ Deal dlSeed dlPeriod dlRate 16384 | dlCap /= 16384 ]

prop_waiting_follows_deal :: Deal -> Property
prop_waiting_follows_deal Deal { dlSeed, dlPeriod, dlRate, dlCap } =
    classify (isJust turn) "the waiting bearer's key becomes the lower" $
    classify (maybe False snd turn) "at one of its refreshes" $
    counterexample (show (turn, firstGrant)) $
      case turn of
           Nothing       -> counterexample "served although never the lower" (isNothing firstGrant)
           Just (at', _) -> let bound = at' + 2 * batch + 0.01
                            in counterexample ("turn " ++ show at' ++ " bound " ++ show bound) $
                                 maybe False (\t -> Time at' <= t && t <= Time bound) firstGrant
  where
    rotation = Bucket.Rotation dlSeed dlPeriod 4
    periods  = 5 :: Int
    run      = fromIntegral periods * dlPeriod + Bucket.tierRefresh + 1
    batch    = realToFrac (fromIntegral dlCap / dlRate :: Double) :: DiffTime
    starts   = [0, 0.001]
    fr = FloorRun { frRate = dlRate, frCapacity = dlCap, frPercent = 0, frDuration = run - 0.001
                  , frRotation = Just rotation
                  , frBearers = [ FBearer 1 dlCap st | st <- starts ], frDirect = [] }
    (gs, _) = runFloor False fr
    place b t = Bucket.rotatedRank rotation b (Time t)
    -- a key: the place, then the ticket, which follows the start order
    keyOf b t = (place b t, b)
    loser = if keyOf 0 0 < keyOf 1 0.001 then 1 else 0 :: Word64
    winner = 1 - loser
    -- the instants at which a key can change: boundaries for the served
    -- bearer, its refreshes for the waiting one; the first at which the
    -- waiting bearer's key is the lower, and whether it was a refresh
    boundaries = [ fromIntegral k * dlPeriod | k <- [1 .. periods] ]
    refreshes  = takeWhile (< run) [ starts !! fromIntegral loser + fromIntegral n * Bucket.tierRefresh | n <- [1 :: Int ..] ]
    events = sortOn fst ([ (t, False) | t <- boundaries ] ++ [ (t, True) | t <- refreshes ])
    turn = go (keyOf loser (starts !! fromIntegral loser)) events
      where
        go _ [] = Nothing
        go lk ((t, refresh) : rest) =
          let lk' = if refresh then keyOf loser t else lk
          in if lk' < keyOf winner t then Just (t, refresh) else go lk' rest
    -- the fast path serves the first request at once, before anyone is
    -- queued; the deal orders the queue, so only queued grants count
    firstGrant = case [ gAt g | g <- gs, fromIntegral (gBearer g) == loser, gAsked g < gAt g ] of
                      [] -> Nothing
                      ts -> Just (minimum ts)

-- | Connections sharing one allowance, as a big-ledger pool's relays share
-- the pool's bucket, all queued behind a saturating local root with the
-- floor on. Their rule answers the pool tier while the shared credit is
-- positive and the rest once it is spent; each grant charges the credit in
-- the transaction that grants, while it is positive. The credit is spent by
-- whole batches: exactly as many grants are charged as it takes to empty
-- it, and the floor, which serves only credited tiers, serves none of them
-- beyond those: a request queued at the pool tier is moved to the rest
-- before it is served, not a refresh later. Without the local roots and the
-- floor, with the budget in debt when the pool starts, every request queues
-- at the pool tier and reaches the head of the budget's queue: there the
-- grant that spends the credit must move the next head to the rest.
data SharedCase = SharedCase {
    scRate   :: Double,
    scCap    :: Int,
    scPool   :: Int,      -- ^ connections sharing the allowance
    scBatch  :: Int,
    scCredit :: Int,
    scRoots  :: Bool      -- ^ saturating local roots and the floor, else the pool alone
  }
  deriving Show

instance Arbitrary SharedCase where
  arbitrary = do
    rate  <- choose (1e5, 1e6)
    cap   <- elements [16384, 65536, 131072]
    k     <- choose (2, 12)
    batch <- choose (256, cap `div` 2)
    c     <- choose (1, 4 * batch)
    SharedCase rate cap k batch c <$> arbitrary
  shrink sc@SharedCase { scPool, scCredit, scRoots } =
       [ sc { scRoots = False } | scRoots ]
    ++ [ sc { scPool = k } | k <- shrink scPool, k >= 2 ]
    ++ [ sc { scCredit = c } | c <- shrink scCredit, c >= 1 ]

prop_shared_credit_spent_once :: SharedCase -> Property
prop_shared_credit_spent_once sc@SharedCase { scPool, scBatch, scCredit, scRoots } =
    checkCoverage $
    counterexample (show (charges, floorGrants, poolGrants)) $
    classify (needed < scPool) "fewer batches paid for than connections queued" $
    cover 35 (scRoots && floorGrants > 0) "the floor served the pool" $
    cover 35 (not scRoots && poolGrants > needed) "the pool alone, granted past its credit" $
         counterexample "charges while in credit" (paid === min needed poolGrants)
    .&&. counterexample "floor grants beyond those" (floorGrants <= paid)
    .&&. counterexample "every grant charged once" (length charges === poolGrants)
    .&&. counterexample "the sink receives the granted tier"
           (property (all (\(c, r) -> r == Bucket.Rank (if c > 0 then 2 else 4)) charges))
  where
    needed = (scCredit + scBatch - 1) `div` scBatch
    (charges, floorGrants, poolGrants) = runShared sc
    paid = length (filter ((> 0) . fst) charges)

-- | A partner's grants with nobody else asking: every grant takes the fast
-- path. Its rule answers the partner tier while its own credit lasts, its
-- pool's tier while the pool's lasts, and the rest after; each grant charges
-- the bucket that gave the rank the rule last answered. Asked at every
-- charging grant, the rule moves on as each credit runs out: the own credit
-- pays for as many whole batches as it takes to spend it, then the pool's,
-- then nothing. The callback receives the granted rank. A rank cached from
-- an earlier grant would keep charging the spent own credit, which charges
-- nothing, and leave the pool's untouched.
data FastCase = FastCase { fcBatch :: Int, fcOwn :: Int, fcPool :: Int }
  deriving Show

instance Arbitrary FastCase where
  arbitrary = do
    b <- choose (256, 4096)
    FastCase b <$> choose (1, 5 * b) <*> choose (1, 5 * b)
  shrink fc@FastCase { fcOwn, fcPool } =
       [ fc { fcOwn = o } | o <- shrink fcOwn, o >= 1 ]
    ++ [ fc { fcPool = q } | q <- shrink fcPool, q >= 1 ]

prop_fast_path_charges_current_rank :: FastCase -> Property
prop_fast_path_charges_current_rank fc@FastCase { fcBatch, fcOwn, fcPool } =
    counterexample (show fc) $
         counterexample "the charges" (map (\(n, _, _, _) -> n) entries === expected)
    .&&. counterexample "the rule asked and the charge made at the grant's time"
           (map (\(_, a, c, _) -> (a, c)) entries === [ (t, t) | t <- grantTimes ])
    .&&. counterexample "every grant on the fast path: nobody queued as it charges"
           (map (\(_, _, _, q) -> q) entries === replicate grants 0)
    .&&. counterexample "the grant returns the rank it charged" (returned === charged)
  where
    batches c = (c + fcBatch - 1) `div` fcBatch
    grants    = batches fcOwn + batches fcPool + 3
    expected  = replicate (batches fcOwn) "own" ++ replicate (batches fcPool) "pool"
             ++ replicate 3 "nothing"
    -- one grant a second, so a rule or a charge handed a stale time shows
    grantTimes = [ Time (fromIntegral i) | i <- [0 .. grants - 1] ]
    (entries, charged, returned) = runSimOrThrow run

    run :: IOSim s ([(String, Time, Time, Int)], [Bucket.Rank], [Bucket.Rank])
    run = do
      budget <- Bucket.newBucket 1e12 1000000000 Nothing
      own    <- newTVarIO fcOwn
      pool   <- newTVarIO fcPool
      log_   <- newTVarIO []
      ranks  <- newTVarIO []
      askedAt <- newTVarIO (Time (-1))
      h <- Bucket.registerBearer budget
      let rule now = do
            writeTVar askedAt now
            o <- readTVar own
            q <- readTVar pool
            let tier | o > 0     = 1
                     | q > 0     = 2
                     | otherwise = 4
            return (Bucket.Rank tier)
          note now name = do
            a <- readTVar askedAt
            -- a queued grant charges before it leaves the queue
            (_, _, queued, _) <- Bucket.bucketSnapshot budget now
            modifyTVar log_ ((name, a, now, queued) :)
          spend now var name = do
            c <- readTVar var
            if c > 0 then writeTVar var (c - fcBatch) >> note now name
                     else note now "nothing"
          charge now r@(Bucket.Rank t) = do
            modifyTVar ranks (r :)
            case t of
                 1 -> spend now own "own"
                 2 -> spend now pool "pool"
                 _ -> note now "nothing"
      atomically $ Bucket.setRankSource h rule
      rs <- forM [1 .. grants] $ \_ -> do
        (_, r) <- Bucket.awaitGrantCharged Nothing 0 Bucket.NoWrite charge h fcBatch
        threadDelay 1
        return r
      (,,) <$> (reverse <$> readTVarIO log_) <*> (reverse <$> readTVarIO ranks) <*> pure rs

-- | The run: the credit before each charge, in order, and the pool
-- connections' floor grants and all their grants.
runShared :: SharedCase -> ([(Int, Bucket.Rank)], Int, Int)
runShared SharedCase { scRate, scCap, scPool, scBatch, scCredit, scRoots } = runSimOrThrow $ do
    budget <- Bucket.newBucket scRate scCap Nothing
    when scRoots $ Bucket.attachFloor budget 0.1
    credit  <- newTVarIO scCredit
    charges <- newTVarIO []
    grants  <- newTVarIO []
    let end = if scRoots then 2 else 5 :: DiffTime
    -- alone, the pool finds the budget in debt until after the last starts,
    -- so no request takes the fast path and every one queues at the pool tier
    unless scRoots $ getMonotonicTime >>= \now ->
      atomically $ Bucket.takeOnCredit budget now (scCap + ceiling (scRate * 0.03))
    -- two local roots asking a capacity at a time keep the budget's queue
    -- full, so every pool request queues
    roots <- forM (if scRoots then [0, 0.001 :: DiffTime] else []) $ \start -> do
      h <- Bucket.registerBearer budget
      atomically $ Bucket.setRank h (Bucket.Rank 0)
      async $ threadDelay start >> forever (Bucket.awaitGrant h scCap)
    let rule _ = do
          c <- readTVar credit
          return (Bucket.Rank (if c > 0 then 2 else 4))
        charge _ rank = do
          c <- readTVar credit
          modifyTVar charges ((c, rank) :)
          when (c > 0) $ writeTVar credit (c - scBatch)
    pool <- forM [1 .. scPool] $ \i -> do
      h <- Bucket.registerBearer budget
      atomically $ Bucket.setRankSource h rule
      async $ do
        threadDelay (0.01 + fromIntegral i / 1000)
        forever $ mask_ $ do
          (src, _) <- Bucket.awaitGrantCharged Nothing 0 Bucket.NoWrite charge h scBatch
          atomically $ modifyTVar grants (src :)
    threadDelay end
    -- read before cancelling, so no grant is half recorded
    (cs, gs) <- atomically $ (,) <$> readTVar charges <*> readTVar grants
    mapM_ cancel (roots ++ pool)
    return (reverse cs, length (filter (== FromFloor) gs), length gs)

-- | The label of a bearer's thread in 'runFloorM', and the bearer it names.
bearerLabel :: Int -> String
bearerLabel i = "bearer " ++ show i

bearerOf :: String -> Maybe Int
bearerOf lbl = stripPrefix "bearer " lbl >>= readMaybe

-- | No timer outlives the request it was set for. A queued request sets a
-- refresh timer, and one more for each sleep until the bytes are there; when
-- the request is granted or cancelled, every timer it set has fired or is
-- cancelled in that instant, so what the runtime holds for the queue is the
-- queue, not the recent turnover. Read off the IOSim trace: a timer belongs
-- to a request its bearer had under way when it was created, and must have
-- fired or been cancelled by the instant that request was granted, or the
-- run's end that cancelled it. Half the runs outlast a refresh, at a rate as
-- many times lower, so with no more grants than a short run a starved
-- request's refresh fires and the timer it installs next is checked too.
prop_timers_follow_requests :: FloorRun -> Property
prop_timers_follow_requests fr0 = checkCoverage $
  forAllShrink arbitrary shrink $ \long ->
    timersFollowRequests (if long then slow fr0 else fr0)
  where
    outlast = Bucket.tierRefresh + 1
    slow fr = fr { frDuration = outlast
                 , frRate     = frRate fr * realToFrac (frDuration fr / outlast) }

timersFollowRequests :: FloorRun -> Property
timersFollowRequests fr =
  case traceResult False trace of
    Left e -> counterexample (show e) False
    Right (grants, _, waiting) ->
      let windows = Map.fromListWith (++) $
               [ (gBearer g, [(gAsked g, gAt g)]) | g <- grants ]
            ++ [ (i, [(asked, endTime fr)]) | (i, asked) <- waiting ]
          -- the requests under way at @c@: the fast path grants in the
          -- instant it asks, so many share an instant with the one queued
          requestEnd i c = case [ d | (a, d) <- Map.findWithDefault [] i windows, a <= c, c <= d ] of
                                [] -> Nothing
                                ds -> Just (maximum ds)
          outlives (i, tmid, c) = case (requestEnd i c, Map.lookup tmid ends) of
                                       (Just d, Just (_, e)) -> e > d
                                       _                     -> True
          bad = filter outlives created
          refreshed = any (\g -> gAt g `diffTime` gAsked g > Bucket.tierRefresh) grants
                   || any (\(_, asked) -> endTime fr `diffTime` asked > Bucket.tierRefresh) waiting
      in cover 90 (not (null created)) "a timer set" $
         cover 20 refreshed "a request outlived a refresh" $
         cover 70 (any ((== Just True) . fmap fst . (`Map.lookup` ends) . (\(_, t, _) -> t)) created)
                  "a timer cancelled" $
         counterexample (show (take 5 bad)) (null bad)
  where
    trace  = runSimTrace (runFloorM Nothing True fr)
    events = traceEvents trace
    -- every timer a bearer sets, cancellable or not: one set with
    -- 'registerDelay' cannot be cancelled and must have fired by the grant
    created = [ (i, tmid, t) | (t, _, Just lbl, e) <- events, Just tmid <- [createdOf e]
                             , Just i <- [bearerOf lbl] ]
    createdOf (EventTimerCreated tmid _ _)         = Just tmid
    createdOf (EventRegisterDelayCreated tmid _ _) = Just tmid
    createdOf _                                    = Nothing
    -- when each timer ended, and whether by cancellation
    ends = Map.fromListWith (\a b -> if snd a <= snd b then a else b)
             [ (tmid, (cancelled, t)) | (t, _, _, e) <- events, Just (tmid, cancelled) <- [endOf e] ]
    endOf (EventTimerCancelled tmid)     = Just (tmid, True)
    endOf (EventTimerFired tmid)         = Just (tmid, False)
    endOf (EventRegisterDelayFired tmid) = Just (tmid, False)
    endOf _                              = Nothing

-- | Every grant, the floor's included, is counted at its tier: bytes,
-- batches, token waits, and each bearer's standing, its last grant and its
-- decayed wait and own time, replayed from the grants with
-- 'Bucket.servedStep'; and the gate waits each bearer reported, summed.
prop_accounting :: FloorRun -> Property
prop_accounting fr =
  forAllShrink (vectorOf (length (frBearers fr)) genOwn) shrinkOwn $ \owns ->
  let ownOf i  = owns !! i
      (gs, st, _) = runSimOrThrow (runFloorOwnM ownOf Nothing True fr)
      waitOf g = gAt g `diffTime` gAsked g
      gateOf g = fst (ownOf (gBearer g))
      -- in grant order: fromListWith (.) applies the earlier step first
      served   = Map.mapMaybe ($ Nothing) $ Map.fromListWith (.)
                   [ ((gTier g, fromIntegral (gBearer g)),
                      Just . Bucket.servedStep (gAt g) (waitOf g) (gateOf g) . fmap (wrote (snd (ownOf (gBearer g)))))
                   | g <- gs ]
      -- the write a request reports is added to the standing there is
      wrote w sv = sv { Bucket.svOwn = Bucket.svOwn sv + realToFrac (w :: DiffTime) }
      tiers    = Map.fromListWith (<>)
                   [ (gTier g, Bucket.TierGrants (fromIntegral (gBytes g)) 1) | g <- gs ]
      waits    = map waitOf gs
      atFloor  = [ g | g <- gs, gSource g == FromFloor ]
  in checkCoverage $
     cover 30 (any ((== FromFloor) . gSource) gs) "a floor grant" $
     cover 30 (any ((> 0) . waitOf) atFloor) "a floor grant that waited" $
     cover 30 (any ((> 0) . gateOf) atFloor) "a floor grant after a gate wait" $
     cover 30 (any ((> 0) . gateOf) [ g | g <- gs, gSource g /= FromFloor ])
              "a budget grant after a gate wait" $
     cover 90 (any ((> 0) . waitOf) gs) "a grant that waited" $
          counterexample "served" (served === Bucket.bsServed st)
     .&&. counterexample "gate waits" (sum (map gateOf gs) === Bucket.bsWaitWritable st)
     .&&. counterexample "tiers"  (tiers === Bucket.bsTiers st)
     .&&. counterexample "bytes"  (fromIntegral (sum (map gBytes gs)) === Bucket.bsBytes st)
     .&&. counterexample "batches" (fromIntegral (length gs) === Bucket.bsBatches st)
     .&&. counterexample "token waits" (sum waits === Bucket.bsWaitTokens st)
     .&&. counterexample "waits over"
            ([ fromIntegral (length (filter (> b) waits)) | b <- Bucket.waitBounds ]
               === Bucket.bsWaitsOver st)
  where
    -- a bearer's gate wait and write, in microseconds up to 10 ms, or none
    genOwn = (,) <$> micros <*> micros
    micros = frequency [ (1, pure 0)
                       , (3, (\us -> fromIntegral (us :: Int) / 1000000) <$> choose (1, 10000)) ]
    -- one bearer's own time to none at a time; the length is the bearers'
    shrinkOwn os = [ take i os ++ [(0, 0)] ++ drop (i + 1) os
                   | (i, o) <- zip [0 ..] os, o /= (0, 0) ]

-- | A bearer asleep at the floor under the old rate is woken by
-- 'setBucketRate': a credited bearer behind two saturators, served by the
-- floor alone, has emptied the floor and sleeps until the old rate would
-- refill its batch; the rate is multiplied part way through that wait, and
-- the batch comes within what the new rate takes for it, not the old.
prop_floor_rate_change_wakes :: Property
prop_floor_rate_change_wakes =
  forAllShrink gen shrinkCase $ \(rate, cap, pct, factor, rival) ->
    let share    = fromIntegral pct / 100 :: Double
        oldWait  = fromIntegral cap / (rate * share)      -- the floor refilling a capacity
        changeAt = realToFrac (oldWait / 4) :: DiffTime
        -- the level is kept across the change: what the old rate had left
        -- to refill comes at the new rate, the wake rounded up to a microsecond
        expected = realToFrac changeAt + (oldWait - realToFrac changeAt) / factor
        bound    = 2e-6 :: Double
        second = runSimOrThrow $ do
          budget <- Bucket.newBucket rate cap Nothing
          Bucket.attachFloor budget share
          -- two local roots keep the budget's head busy
          roots <- forM [0, 0.001 :: DiffTime] $ \start -> do
            h <- Bucket.registerBearer budget
            atomically $ Bucket.setRank h (Bucket.Rank 0)
            let loop = Bucket.awaitGrant h cap >> loop
            async (threadDelay start >> loop)
          threadDelay 0.01
          h <- Bucket.registerBearer budget
          atomically $ Bucket.setRank h (Bucket.Rank 2)
          -- the first floor grant empties the floor; the second waits for it.
          -- With a rival, a partner takes the first grant and waits again:
          -- the lower class, the floor's least key, but a capacity later in
          -- virtual time, so not the pick
          others <- if rival
            then do
              p <- Bucket.registerBearer budget
              atomically $ Bucket.setRank p (Bucket.Rank 1)
              Bucket.awaitGrant p cap
              (: []) <$> async (Bucket.awaitGrant p cap)
            else [] <$ Bucket.awaitGrant h cap
          t0 <- getMonotonicTime
          grant <- async (Bucket.awaitGrant h cap >> getMonotonicTime)
          threadDelay changeAt
          now <- getMonotonicTime
          atomically $ Bucket.setBucketRate budget now (rate * factor)
          t1 <- wait grant
          mapM_ cancel (others ++ roots)
          return (realToFrac (t1 `diffTime` t0) :: Double)
    in checkCoverage $
       cover 30 rival "a lower class waits, not the pick" $
       cover 30 (not rival) "the pick waits alone" $
       counterexample (show (second, expected, oldWait)) (abs (second - expected) <= bound)
  where
    gen = do
      rate   <- choose (1e3, 1e5)
      cap    <- elements [4096, 16384, 65536]
      pct    <- choose (5, 30 :: Int)
      factor <- elements [4, 16, 64, 256]
      rival  <- arbitrary
      return (rate, cap, pct, factor, rival)
    shrinkCase (rate, cap, pct, factor, rival) =
         [ (rate, cap, pct, f, rival) | f <- [4, 16, 64], f < factor ]
      ++ [ (rate, c, pct, factor, rival) | c <- [4096, 16384], c < cap ]

-- | After 'setBucketRate' the floor hands out its share of the new rate: a
-- credited bearer served only by the floor, behind two saturators, receives
-- share times the new rate over the second phase, within two batches and a
-- capacity, and the old rate's share over the first.
prop_floor_follows_rate :: Property
prop_floor_follows_rate =
  forAllShrink gen (const []) $ \(rate, cap, pct, factor, batch) ->
    let share = fromIntegral pct / 100 :: Double
        phase = 2 :: DiffTime
        slack = fromIntegral (2 * batch + cap) :: Double
        -- the floor opens full, so the first phase carries a capacity; at
        -- the change it keeps its level, under a batch, so the second does not
        slack2 = fromIntegral (2 * batch) :: Double
        (b1, b2) = runSimOrThrow $ do
          budget <- Bucket.newBucket rate cap Nothing
          Bucket.attachFloor budget share
          bytes <- newTVarIO (0 :: Int)
          let bearer tier need = do
                h <- Bucket.registerBearer budget
                atomically $ Bucket.setRank h (Bucket.Rank tier)
                async $ let loop = do
                              (src, _) <- Bucket.awaitGrantWaited Nothing 0 Bucket.NoWrite h need
                              when' (src == FromFloor) $ atomically $ modifyTVar bytes (+ need)
                              loop
                        in loop
          as <- sequence [bearer 0 cap, bearer 0 cap, bearer 2 batch]
          threadDelay phase
          b1' <- atomically $ swapTVar bytes 0
          t0 <- getMonotonicTime
          atomically $ Bucket.setBucketRate budget t0 (rate * factor)
          threadDelay phase
          b2' <- readTVarIO bytes
          mapM_ cancel as
          return (b1', b2')
        expect r = share * r * realToFrac phase
    in counterexample (show (b1, expect rate, b2, expect (rate * factor)))
     $ abs (fromIntegral b1 - expect rate) <= slack
       .&&. abs (fromIntegral b2 - expect (rate * factor)) <= slack2
  where
    gen = do
      rate   <- choose (2e5, 2e6)
      cap    <- elements [16384, 65536]
      pct    <- choose (5, 30 :: Int)
      factor <- elements [0.25, 0.5, 2, 4]
      batch  <- choose (256, cap `div` 16)
      return (rate, cap, pct, factor, batch)
    when' c a = if c then a else return ()
