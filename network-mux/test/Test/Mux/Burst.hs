{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE NumericUnderscores  #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The burst detector against a replay of its events: grants, changes of
-- the credited queue and sweeps, at strictly increasing instants, folded
-- through the detector and through an oracle written from the rules.
--
module Test.Mux.Burst (tests) where

import Control.Monad.Class.MonadTime.SI

import Data.List as List (foldl', isSubsequenceOf, zip5)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Word (Word64, Word8)

import Network.Mux.Egress.Burst

import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup "Network.Mux.Egress.Burst"
    [ testProperty "the records are the replay's"               prop_replay
    , testProperty "every credited grant is in exactly one record" prop_partition
    , testProperty "no record is longer than the cap"            prop_cap
    , testProperty "without counting grants there is no burst"   prop_no_credited
    , testProperty "a record's end never moves back"              prop_end_monotone
    ]

-- | One thing the bucket tells the detector, at an offset from the start.
data Event = Event {
    evAt   :: !DiffTime,
    evWhat :: !What
  }
  deriving (Show, Eq)

data What =
    EGrant !GrantEv
  | EQueued !Int      -- ^ the credited bearers queued, after the change
  | ESweep
  deriving (Show, Eq)

data GrantEv = GrantEv {
    gvTier         :: !Word8,
    gvBearer       :: !Word64,
    gvBytes        :: !Int,
    gvWaitTokens   :: !DiffTime,
    gvWaitWritable :: !DiffTime
  }
  deriving (Show, Eq)

-- | Events at strictly increasing offsets from the start, and the gap.
data Script = Script {
    scGap    :: !DiffTime,
    scEvents :: ![Event]
  }
  deriving Show

-- | Spacings that straddle the gap, land on it exactly, and now and then
-- pass the cap; each but the exact one a microsecond off a round number,
-- so no two events coincide and the exact one is the only equality.
genSpacing :: DiffTime -> Gen DiffTime
genSpacing gap = frequency
  [ (6, off . ms <$> choose (1, 50))
  , (3, (\d -> off (gap + ms d)) <$> choose (-30, 30))
  , (2, pure gap)
  , (2, off . ms <$> choose (200, 5000))
  , (1, off . ms <$> choose (30_000, 70_000)) ]
  where
    ms :: Int -> DiffTime
    ms n = fromIntegral n / 1000
    off d = d + 0.000_001

genEvent :: DiffTime -> Gen Event
genEvent t = Event t <$> frequency
  [ (6, EGrant <$> (GrantEv <$> frequency [ (4, choose (0, 3)), (2, pure 4), (1, pure 255), (1, pure 7) ]
                            <*> choose (0, 5)
                            <*> frequency [ (3, choose (1, burstGrantFloor - 1))
                                          , (1, pure burstGrantFloor)
                                          , (6, choose (burstGrantFloor, 65536)) ]
                            <*> (realToFrac <$> choose (0, 2 :: Double))
                            <*> (realToFrac <$> choose (0, 0.5 :: Double))))
  , (2, EQueued <$> choose (0, 3))
  , (1, pure ESweep) ]

instance Arbitrary Script where
  arbitrary = do
    gap <- elements [0.1, 0.2, 0.5]
    n   <- choose (0, 60)
    spacings <- vectorOf n (genSpacing gap)
    Script gap <$> mapM genEvent (scanl1 (+) spacings)
  shrink Script { scGap, scEvents } =
       [ Script scGap es | es <- shrinkList shrinkEvent scEvents ]
    where
      shrinkEvent e@Event { evWhat = EGrant g@GrantEv { gvTier, gvBytes } }
        | gvTier /= 4                = [ e { evWhat = EGrant g { gvTier = 4 } } ]
        | gvBytes /= burstGrantFloor = [ e { evWhat = EGrant g { gvBytes = burstGrantFloor } } ]
      shrinkEvent _ = []

-- | The detector run over the script, closed by a sweep well after the end.
runDetector :: Script -> [Burst]
runDetector Script { scGap, scEvents } =
    fst (takeBursts (burstSweep scGap (at (far scEvents))
                                (List.foldl' (stepEvent scGap) emptyDetector scEvents)))

-- | One event through the detector.
stepEvent :: DiffTime -> Detector -> Event -> Detector
stepEvent gap d Event { evAt, evWhat } = case evWhat of
  EGrant GrantEv { gvTier, gvBearer, gvBytes, gvWaitTokens, gvWaitWritable } ->
    burstGrant gap (at evAt) gvTier gvBearer gvBytes gvWaitTokens gvWaitWritable d
  EQueued n -> burstQueued gap (at evAt) n d
  ESweep    -> burstSweep gap (at evAt) d

-- | Grants commit in another order than their instants now and then, each
-- bearer having read the clock before its transaction: a record's end
-- never moves back. The script's events, neighbours swapped where the
-- swaps say, go through the detector in that order; after each step the
-- burst in progress, closed as it stands, ends no earlier than after the
-- step before.
prop_end_monotone :: Script -> Property
prop_end_monotone Script { scGap, scEvents } =
  forAllShrink (listOf (choose (0, max 0 (length scEvents - 2)))) shrink $ \swaps ->
    let order = List.foldl' swapAt scEvents swaps
        steps = scanl (stepEvent scGap) emptyDetector order
        -- open before and after a step that closed no record: the same burst
        states = zip (map open steps) (map (length . fst . takeBursts) steps)
        pairs = [ (e, a, b) | (e, (Just a, n), (Just b, m)) <- zip3 order states (drop 1 states), n == m ]
        -- a step that closed a record: the burst open before it, the
        -- credited queue before it, and the record
        closes = [ (e, a, dQueued d, last (fst (takeBursts d')))
                 | (e, d, d', (Just a, n), (_, m)) <- zip5 order steps (drop 1 steps) states (drop 1 states)
                 , m == n + 1 ]
        byGap e a q = at (evAt e) `diffTime` bEnd a > scGap && q == 0
        byCap e a   = at (evAt e) `diffTime` bStart a > burstCap
    in checkCoverage
     . cover 50 (not (null pairs)) "a burst spanned a step"
     . cover 20 (any (\(_, a, b) -> bEnd b > bEnd a) pairs) "an end advanced"
     . cover 20 (any (\(e, a, _) -> at (evAt e) < bEnd a) pairs) "a step before the end"
     . cover 20 (any (\(e, a, q, _) -> byGap e a q) closes) "a step closed a record by the gap"
     . cover 10 (any (\(e, a) -> at (evAt e) `diffTime` bEnd a < negate scGap)
                     [ (e, a) | (e, (Just a, _)) <- zip order states ])
                "a step more than the gap before the end"
     $ conjoin ([ counterexample (show (e, a, b)) (bStart b === bStart a .&&. bEnd b >= bEnd a)
                | (e, a, b) <- pairs ]
             ++ [ counterexample ("close " ++ show (e, q, a, r))
                    (     bStart r === bStart a .&&. bEnd r === bEnd a
                     .&&. counterexample "closed without the gap or the cap" (byGap e a q || byCap e a)
                     .&&. bCapped r === not (byGap e a q))
                | (e, a, q, r) <- closes ])
  where
    -- the burst in progress, closed as it stands: one record more than
    -- without closing it, and the last
    open d =
      let asIs = fst (takeBursts d)
          shut = fst (takeBursts (closeOpen d))
      in case reverse shut of
              r : _ | length shut == length asIs + 1 -> Just r
              _                                      -> Nothing
    swapAt es i = case splitAt i es of
      (xs, a : b : ys) -> xs ++ b : a : ys
      _                -> es

at :: DiffTime -> Time
at d = d `addTime` Time 0

-- | An instant after the last event by more than the cap and the gap, with
-- nothing queued by then: whatever is open is over.
far :: [Event] -> DiffTime
far es = maximum (0 : map evAt es) + burstCap + 1

-- | The oracle: the counting grants, credited and at least the floor, cut
-- into runs. A run ends at the first event (the final sweep included) that
-- comes more than the gap after the run's last grant while nothing credited
-- is queued, or more than the cap after its first; the next counting grant
-- starts the next run. Filler is what was granted without counting while a
-- run was open, and the peak is the largest credited queue told to the
-- detector while it was.
oracle :: Script -> [Burst]
oracle Script { scGap, scEvents } = go 0 Nothing (scEvents ++ [Event (far scEvents) ESweep])
  where
    go _ _ [] = []
    go queued open (Event { evAt = t, evWhat } : es) =
      let -- is the open run over at this event?
          (closed, open') = case open of
            Just r | t - rLast r > scGap && queued == 0 -> ([finish False r], Nothing)
                   | t - rStart r > burstCap            -> ([finish True r], Nothing)
            _ -> ([], open)
      in closed ++ case evWhat of
           EGrant GrantEv { gvTier, gvBearer, gvBytes, gvWaitTokens, gvWaitWritable }
             | creditedTier gvTier && gvBytes >= burstGrantFloor ->
                 let n = fromIntegral gvBytes
                     r = case open' of
                       Nothing -> Run t t n 1 (Map.singleton gvTier (TierGrants n 1)) 0
                                      (Set.singleton gvBearer) queued gvWaitTokens gvWaitWritable
                       Just r0 -> r0 { rLast = t, rBytes = rBytes r0 + n, rBatches = rBatches r0 + 1
                                     , rTiers = Map.insertWith (<>) gvTier (TierGrants n 1) (rTiers r0)
                                     , rBearers = Set.insert gvBearer (rBearers r0)
                                     , rWaitTokens = max (rWaitTokens r0) gvWaitTokens
                                     , rWaitWritable = rWaitWritable r0 + gvWaitWritable }
                 in go queued (Just r) es
             | otherwise ->
                 go queued (fmap (\r -> r { rFiller = rFiller r + fromIntegral gvBytes }) open') es
           EQueued n ->
             go n (fmap (\r -> r { rPeak = max (rPeak r) n }) open') es
           ESweep -> go queued open' es

    finish capped Run { rStart, rLast, rBytes, rBatches, rTiers, rFiller, rBearers, rPeak
                      , rWaitTokens, rWaitWritable } =
      Burst { bStart = at rStart, bEnd = at rLast, bCapped = capped, bBytes = rBytes
            , bBatches = rBatches, bTiers = rTiers, bFiller = rFiller
            , bWidth = Set.size rBearers, bPeakQueued = rPeak
            , bWaitTokens = rWaitTokens, bWaitWritable = rWaitWritable }

data Run = Run {
    rStart, rLast :: !DiffTime,
    rBytes        :: !Word64,
    rBatches      :: !Word64,
    rTiers        :: !(Map.Map Word8 TierGrants),
    rFiller       :: !Word64,
    rBearers      :: !(Set.Set Word64),
    rPeak         :: !Int,
    rWaitTokens   :: !DiffTime,
    rWaitWritable :: !DiffTime
  }

-- | The grants that open or extend a burst.
countingGrants :: Script -> [Event]
countingGrants Script { scEvents } =
  [ e | e@Event { evWhat = EGrant GrantEv { gvTier, gvBytes } } <- scEvents
      , creditedTier gvTier, gvBytes >= burstGrantFloor ]

-- | The script after @k@ isolated counting grants, one a second, so the
-- records reach, meet and pass 'burstKeep': the first 'burstKeep' are kept,
-- the rest counted as dropped.
prop_replay :: Script -> Property
prop_replay sc0 =
    forAllShrink (frequency [ (2, pure 0), (1, elements [burstKeep - 1, burstKeep, burstKeep + 1])
                            , (1, choose (0, 2 * burstKeep)) ]) shrink $ \k ->
    let sc@Script { scGap = gap, scEvents = es } = pad k
        d = burstSweep gap (at (far es))
                       (List.foldl' (stepEvent gap) emptyDetector es)
        (got, d') = takeBursts d
        want = oracle sc
        dropped = max 0 (length want - burstKeep)
    in checkCoverage $
       cover 10 (dropped > 0) "records dropped past the keep" $
       cover 1 (length want == burstKeep) "exactly the keep, none dropped" $
       cover 30 (length want > 1) "more than one record" $
       cover 30 (any (not . bCapped) want) "a record closed by the gap" $
       cover 30 (any bCapped want) "a record closed by the cap" $
       cover 30 (any ((> 1) . bBatches) want) "a record extended" $
       cover 30 (any ((> 0) . bFiller) want) "filler counted" $
       cover 30 (any (\Event { evWhat } -> case evWhat of
                         EGrant GrantEv { gvTier, gvBytes } -> creditedTier gvTier && gvBytes < burstGrantFloor
                         _ -> False) (scEvents sc0)) "a credited grant under the floor" $
       cover 30 (any ((> 1) . bWidth) want) "more than one bearer in a record" $
       cover 30 (any ((> 0) . bPeakQueued) want) "a credited queue inside a record" $
       counterexample (show got) $
            got === take burstKeep want
       .&&. counterexample "dropped" (burstsDropped d' === fromIntegral dropped)
  where
    pad k = sc0 { scEvents =
                    [ Event (fromIntegral i) (EGrant (GrantEv 1 0 burstGrantFloor 0 0))
                    | i <- [0 .. k - 1] ]
                    ++ [ e { evAt = evAt e + fromIntegral k } | e <- scEvents sc0 ] }

-- | The records are disjoint, in order, start and end at counting grants,
-- and between them hold every counting grant once. Taken at every sweep
-- after a flood of @k@ one-grant records, a take holds at most 'burstKeep',
-- a record is dropped only when the take is full, and the kept and the
-- dropped are the replay's records.
prop_partition :: Script -> Property
prop_partition sc =
    checkCoverage $
    partitioned sc .&&. forAllShrink genFlood shrink keptLaw
  where
    genFlood = frequency [ (1, elements [burstKeep - 1, burstKeep, burstKeep + 1])
                         , (2, choose (0, 2 * burstKeep)) ]
    keptLaw k =
      let fl      = flooded k sc
          ws      = runTaking fl
          want    = oracle fl
          kept    = concatMap fst ws
          dropped = sum (map snd ws)
      in cover 20 (dropped > 0) "records dropped"
       . cover 20 (dropped == 0) "nothing dropped"
       . cover 1 (any (\(bs, n) -> n == 0 && length bs == burstKeep) ws)
                 "a take exactly full, nothing dropped"
       . counterexample (show (k, map (\(bs, n) -> (length bs, n)) ws))
       $      counterexample "a take over the keep" (all ((<= burstKeep) . length . fst) ws)
         .&&. counterexample "a drop with room"
                (all (\(bs, n) -> n == 0 || length bs == burstKeep) ws)
         .&&. counterexample "kept and dropped add up"
                (fromIntegral (length kept) + dropped === (fromIntegral (length want) :: Word64))
         .&&. counterexample "kept are the replay's" (kept `isSubsequenceOf` want)

-- | @k@ counting grants, each its own record, before the script.
flooded :: Int -> Script -> Script
flooded k Script { scGap, scEvents } = Script scGap (lead ++ map shift scEvents)
  where
    step = 2 * scGap + 0.000_001
    lead = [ Event (fromIntegral i * step) (EGrant (GrantEv 1 0 burstGrantFloor 0 0))
           | i <- [1 .. k] ]
    shift e = e { evAt = evAt e + fromIntegral (k + 1) * step }

-- | The detector over the script with the records taken at every sweep, as
-- the counters loop does, and once more after a final sweep: per take, the
-- records and how many were dropped since the take before.
runTaking :: Script -> [([Burst], Word64)]
runTaking Script { scGap, scEvents } = reverse (final : ws)
  where
    (ws, n0, dEnd) = List.foldl' step ([], 0, emptyDetector) scEvents
    step (acc, n, d) e =
      let d' = stepEvent scGap d e
      in case evWhat e of
           ESweep -> let (bs, d'') = takeBursts d'
                     in ((bs, burstsDropped d' - n) : acc, burstsDropped d', d'')
           _      -> (acc, n, d')
    dFar  = burstSweep scGap (at (far scEvents)) dEnd
    final = (fst (takeBursts dFar), burstsDropped dFar - n0)

partitioned :: Script -> Property
partitioned sc =
    counterexample (show got) $
         counterexample "ordered" (and (zipWith (\a b -> bEnd a < bStart b) got (drop 1 got)))
    .&&. counterexample "bounds are grants"
           (all (\b -> bStart b `elem` instants && bEnd b `elem` instants) got)
    .&&. counterexample "each grant in one record"
           (all (\t -> length [ () | b <- got, bStart b <= t, t <= bEnd b ] == 1) instants)
    .&&. counterexample "batches add up"
           (sum (map bBatches got) === fromIntegral (length instants))
  where
    got = runDetector sc
    instants = map (at . evAt) (countingGrants sc)

-- | No record is longer than the cap, and a record reaches it: after the
-- script, a run opened after a gap and held open by a queued bearer gets a
-- grant @eps@ off the cap from its start. At @eps <= 0@ the grant extends
-- the run to exactly @burstCap + eps@; past it, no record is longer.
prop_cap :: Script -> Property
prop_cap sc@Script { scEvents } =
  forAllShrink genEps shrinkEps $ \eps ->
    let l    = maximum (0 : map evAt scEvents)
        t0   = l + 2
        tail' = [ Event (l + 1) (EQueued 0)
                , Event t0 (EGrant (GrantEv 0 9 burstGrantFloor 0 0))
                , Event (t0 + 0.000_001) (EQueued 1)
                , Event (t0 + burstCap + eps) (EGrant (GrantEv 0 9 burstGrantFloor 0 0))
                , Event (t0 + burstCap + eps + 0.000_001) (EQueued 0) ]
        got  = runDetector sc { scEvents = scEvents ++ tail' }
        reached = any (\b -> bStart b == at t0 && burstDuration b == burstCap + eps) got
    in checkCoverage
     . cover 15 (eps == 0) "a grant exactly at the cap"
     . cover 15 (eps > 0 && eps <= 0.001) "a grant just past the cap"
     . cover 15 (eps < 0) "a grant just inside the cap"
     . counterexample (show got)
     $ counterexample "longer than the cap"
         (all (\b -> burstDuration b <= burstCap) got)
       .&&. counterexample "the cap closed a record early" (eps > 0 || reached)
  where
    us :: Int -> DiffTime
    us n = fromIntegral n / 1_000_000
    genEps = frequency [ (1, pure 0), (1, us <$> choose (1, 1000))
                       , (1, us . negate <$> choose (1, 1000)) ]
    shrinkEps e | e > 0.000_001  = [0.000_001]
                | e < -0.000_001 = [-0.000_001]
                | otherwise      = []

-- | A peer catching up at rest rank, however long, or a credited one that
-- only ever sends headers and keep-alives, under 1 KiB: no burst. The
-- sizes are the module's own words, not 'burstGrantFloor': a credited body,
-- 64 KiB, alone opens one.
prop_no_credited :: Script -> Bool -> Property
prop_no_credited sc@Script { scGap, scEvents } small =
    checkCoverage $
    cover 40 small "small grants instead of rest rank" $
    cover 40 (not small) "rest rank instead of credited" $
    cover 30 (any clamped scEvents) "a credited grant of 1 KiB or more made small" $
    counterexample (show got) (got === [])
    .&&. counterexample "a credited body opened no burst"
           (length (runDetector (Script scGap [Event 0 (EGrant (GrantEv 0 0 65536 0 0))])) === 1)
  where
    smallBytes = 1023
    clamped Event { evWhat = EGrant GrantEv { gvTier, gvBytes } } =
      small && creditedTier gvTier && gvBytes > smallBytes
    clamped _ = False
    quiet e@Event { evWhat } = case evWhat of
      EGrant g@GrantEv { gvTier, gvBytes }
        | creditedTier gvTier ->
            e { evWhat = EGrant (if small then g { gvBytes = min gvBytes smallBytes }
                                          else g { gvTier = 4 }) }
      _ -> e
    got = runDetector sc { scEvents = map quiet scEvents }
