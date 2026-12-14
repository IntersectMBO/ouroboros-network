{-# LANGUAGE NamedFieldPuns     #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE RecordWildCards    #-}

module Test.Ouroboros.Network.Diffusion.EgressRule (tests) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (forM, forM_, forever, when)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadThrow (try)
import Control.Monad.Class.MonadTime.SI (Time (..), addTime, diffTime,
           getMonotonicTime)
import Control.Monad.Class.MonadTimer.SI (threadDelay, timeout)
import Control.Monad.IOSim (runSimOrThrow)
import Data.Functor.Identity (runIdentity)
import Data.IntMap.Strict qualified as IntMap
import Data.List (tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word16, Word8)
import Network.Mux (EgressPolicy (..), MiniProtocolNum (..), Rank (..),
           Tier (..), directionSplit, numberTier, tierNumber)
import Network.Mux.Egress.Bucket qualified as Bucket
import Network.Mux.Egress.Floor (FloorClass (..), floorClass)
import System.Random (mkStdGen)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

import Ouroboros.Network.ConnectionManager.Types (DataFlow (..))
import Ouroboros.Network.Diffusion (mkEgressPolicy)
import Ouroboros.Network.Diffusion.Configuration (defaultEgressSchedulingWith)
import Ouroboros.Network.Diffusion.EgressStanding (StandingClass (..),
           classStanding, standingClassWith)
import Ouroboros.Network.Diffusion.PoolAllowances
import Ouroboros.Network.Diffusion.Types (EgressScheduling (..), Failure (..),
           egressSharesFit)
import Ouroboros.Network.PeerSelection.State.LocalRootPeers (HotValency (..),
           LocalRootConfig, WarmValency (..))
import Ouroboros.Network.PeerSelection.State.LocalRootPeers qualified as LocalRootPeers

import Test.Ouroboros.Network.Diffusion.PoolAllowances (freshAt, fullCharged,
           relaysOf)
import Test.Ouroboros.Network.OrphanInstances ()
import Test.Ouroboros.Network.PeerSelection.Instances (PeerAddr (..))

tests :: TestTree
tests =
  testGroup "Ouroboros.Network.Diffusion.EgressRule"
    [ testProperty "a connection's rule and sink follow the decision table" prop_rule
    , testProperty "the quota charges nothing exactly when a stream keeps to its burst and rate" prop_quota
    , testProperty "a partner within the quota keeps its tier; one beyond it by more than its credit loses it" prop_quota_tier
    , testProperty "a grant charges its current rank after standing or rank changes" prop_granted_rank
    , testProperty "a stranger's lock is wall-clock time, whatever the reading does" prop_lock_is_time
    , testProperty "the allowance is read at every use, so a smaller one caps a charge at once" prop_allowance_follows_reading
    , testProperty "the floor's classes and the turns threshold follow the rule's tiers" prop_floorClass_follows_rank
    , testProperty "a relay queued dry is served once its credit refills" prop_refill_reaches_queued
    , testProperty "the slice's and the floor's shares fit the budget or are refused" prop_shares_fit
    , testProperty "a standing and its class follow the groups, the tenure and the remote side, asking no more than they need" prop_standing
    ]

-- | What happens to a connection, at a time in seconds: a batch is granted
-- at the rank the rule answers, in one transaction, an empty batch being a
-- bare query; a batch is granted at a rank given without asking the rule;
-- the pool list is rebuilt under it; or its standing changes.
data Op = Charge Double [(Word16, Int)]
        | ChargeAt Double Word8 [(Word16, Int)]
        | Rebuild Double
        | SetStanding Standing
  deriving Show

data Case = Case {
    cStanding  :: Standing,    -- ^ the standing until a 'SetStanding'
    cPools     :: [Int],       -- ^ the matched buckets' charged totals; none for a stranger
    cUncharged :: [Word16],
    cQuota     :: UnchargedQuota,
    cLock      :: Double,      -- ^ the stranger lock, in seconds of the clock
    cStart     :: Double,      -- ^ the connection's start; the ops come after it
    cOps       :: [Op]
  }
  deriving Show

freshMax :: Int
freshMax = 100_000

allowance :: Allowance
allowance = Allowance freshMax

-- | A kilobyte of fresh bytes a second.
clock :: Time -> Fresh
clock = freshAt 1000 (Time 0)

at :: Double -> Time
at t = Time (realToFrac t)

rankOf :: Tier -> Rank
rankOf = Rank . tierNumber

-- | For a rule with no uncharged protocols, where the quota never pays.
noQuota :: UnchargedQuota
noQuota = UnchargedQuota 0 0

instance Arbitrary Case where
  arbitrary = do
    cStanding <- elements [LocalRoot, Partner, Other]
    k <- choose (0, 3)
    cPools <- vectorOf k (choose (- capacity allowance, 3 * capacity allowance))
    cUncharged <- sublistOf [2, 3, 8, 18]
    -- none, more than a run can spend, or anything between
    cQuota <- frequency
      [ (1, pure noQuota)
      , (1, pure (UnchargedQuota maxBound 0))
      , (4, UnchargedQuota <$> choose (0, 3 * freshMax) <*> choose (0, freshMax)) ]
    cLock <- frequency [(1, pure 0), (3, choose (0, 100))]
    -- a connection made at the clock's start, or a reconnection later
    cStart <- frequency [(1, pure 0), (3, choose (0, 200))]
    n <- choose (0, 60)
    deltas <- vectorOf n (choose (0, 5 :: Double))
    cOps <- forM (map (+ cStart) (scanl1 (+) deltas)) $ \t -> frequency
      [ (2, pure (Charge t []))
      , (3, Charge t <$> batch)
      , (3, ChargeAt t <$> rank <*> batch)
      , (1, pure (Rebuild t))
      , (1, SetStanding <$> elements [LocalRoot, Partner, Other]) ]
    return Case { cStanding, cPools, cUncharged, cQuota, cLock, cStart, cOps }
    where
      rank = frequency [(4, tierNumber <$> elements [minBound .. maxBound]), (1, arbitrary)]
      batch = do
        k <- choose (1, 3)
        vectorOf k ((,) <$> elements [2, 3, 4, 8, 10, 18, 19] <*> choose (1, 2 * freshMax))
  shrink c@Case { cStanding, cPools, cUncharged, cQuota, cLock, cStart, cOps } =
       [ c { cOps = ops } | ops <- shrinkList shrinkOp cOps ]
    ++ [ c { cPools = ps } | ps <- shrinkList (const []) cPools ]
    ++ [ c { cUncharged = us } | us <- shrinkList (const []) cUncharged ]
    ++ [ c { cQuota = q } | q <- shrinkQuota cQuota ]
    ++ [ c { cStanding = Other } | cStanding /= Other ]
    ++ [ c { cLock = 0 } | cLock /= 0 ]
    ++ [ c { cStart = 0 } | cStart /= 0 ]
    where
      batches = shrinkList (\(num, n) -> [(num, n') | n' <- shrink n, n' > 0])
      shrinkOp (Charge t batch) = [Charge t bs | bs <- batches batch]
      shrinkOp (ChargeAt t rank batch) =
           [ChargeAt t rank bs | bs <- batches batch]
        ++ [ChargeAt t r batch | r <- shrink rank]
      shrinkOp _ = []
      shrinkQuota (UnchargedQuota cap rate) =
           [UnchargedQuota cap' rate | cap' <- shrink cap, cap' >= 0]
        ++ [UnchargedQuota cap rate' | rate' <- shrink rate, rate' >= 0]

-- | The table, stepped by hand with the ranks written out, so the rule's own
-- 'rankFor' is judged rather than echoed: the standing and rank at every
-- grant, and the pool buckets at the end. Only a query opens the own
-- bucket. A grant charges by its rank alone, whatever was asked before: the
-- own bucket at the partner and stranger tiers, the pool's at the pool
-- tier, nothing otherwise. A batch is charged once, its charged protocols'
-- bytes summed with what the quota could not pay of its uncharged ones: the
-- quota, full when the rule is made, pays at every grant whatever its rank.
-- 'spendQuota' is judged by its own laws, so it is used here as it stands.
model :: Case -> ([(Standing, Rank)], [Charged], Int)
model c@Case { cStanding, cPools, cUncharged, cQuota, cLock, cStart, cOps } =
    let (observed, (pools, own)) =
          go cStanding (map (Charged . toInteger) cPools) Nothing (fullQuota cQuota (at cStart)) cOps
        -- the probe opens the own bucket if no query did
        own' = fromMaybe (error "past the lock") (openAt (probeAt c) own)
    in (observed, pools, runIdentity (leastReading (\f -> pure (credit allowance (Fresh (fromIntegral f)) own' > 0))))
  where
    matched = not (null cPools)
    -- the lock runs from the connection's start, not the clock's
    openAt t own = case own of
      Just _ -> own
      Nothing | at t >= realToFrac cLock `addTime` at cStart -> Just (emptyCharged (clock (at t)))
              | otherwise -> Nothing
    go _ pools own _ [] = ([], (pools, own))
    go standing pools own quota (op : ops) =
      let query t =
            let own' = if standing == LocalRoot then own else openAt t own
                fresh = clock (at t)
                credited = maybe False ((> 0) . credit allowance fresh) own'
                other | matched = if any ((> 0) . credit allowance fresh) pools then PoolTier else RestTier
                      | credited = StrangerTier
                      | otherwise = RestTier
                tier = case standing of
                  LocalRoot -> LocalRootTier
                  Partner | credited -> PartnerTier
                          | otherwise -> other
                  Other -> other
            in (own', rankOf tier)
          grant t rank@(Rank r) batch own' =
            let unpaid = sum [bytes | (num, bytes) <- batch, num `elem` cUncharged]
                (excess, quota')
                  | unpaid <= 0 = (0, quota)
                  | otherwise   = spendQuota cQuota (at t) unpaid quota
                n = sum [bytes | (num, bytes) <- batch, num `notElem` cUncharged] + excess
                spend = charge allowance (clock (at t)) n
                balances = case numberTier r of
                  Just LocalRootTier -> (pools, own')
                  Just PartnerTier   -> (pools, spend <$> own')
                  Just PoolTier      -> (map spend pools, own')
                  Just StrangerTier  -> (pools, spend <$> own')
                  Just RestTier      -> (pools, own')
                  Nothing            -> (pools, own')
                (pools', own'') = if n <= 0 then (pools, own') else balances
                (observed, final) = go standing pools' own'' quota' ops
            in ((standing, rank) : observed, final)
      in case op of
        Charge t batch -> let (own', rank) = query t in grant t rank batch own'
        ChargeAt t r batch -> grant t (Rank r) batch own
        Rebuild t -> go standing (map (const (emptyCharged (clock (at t)))) pools) own quota ops
        SetStanding s -> go s pools own quota ops

-- | After every op and past the lock: when the own bucket is probed.
probeAt :: Case -> Double
probeAt Case { cLock, cStart, cOps } =
  cStart + cLock + 1 + maximum (0 : [ t | op <- cOps, t <- case op of
                                                            Charge t' _     -> [t']
                                                            ChargeAt t' _ _ -> [t']
                                                            Rebuild t'      -> [t']
                                                            SetStanding _   -> [] ])

-- | The least reading in [0, 2^40] at which a monotone predicate holds, by
-- bisection: the own bucket's charged total, read through credit alone.
leastReading :: Monad m => (Int -> m Bool) -> m Int
leastReading p = go 0 (2 ^ (40 :: Int))
  where
    go lo hi
      | lo >= hi  = return hi
      | otherwise = do
          let mid = (lo + hi) `div` 2
          ok <- p mid
          if ok then go lo mid else go (mid + 1) hi

-- | The same, through 'mkEgressRule' and the buckets in IOSim: the reading
-- is the clock's at each op's time, and a rebuild installs a list of new
-- pools, so its buckets start empty. Afterwards the own bucket is probed as
-- a partner's: the least reading at which it has credit.
run :: Case -> ([(Standing, Rank)], [Charged], Int)
run cs@Case { cStanding, cPools, cUncharged, cQuota, cLock, cStart, cOps } = runSimOrThrow $ do
    reading <- newTVarIO (Fresh 0)
    pa <- newPoolAllowances (return allowance) (readTVar reading) (realToFrac cLock)
    let key = "peer" :: String
        k = length cPools
        index = Map.singleton key [0 .. k - 1]
    _ <- atomically $ rebuild pa (relaysOf 0 k) index
    buckets0 <- readTVarIO (paBuckets pa)
    forM_ (zip [0 ..] cPools) $ \(i, c) ->
      atomically $ writeTVar (snd (buckets0 IntMap.! i)) (Charged (toInteger c))
    standing <- newTVarIO cStanding
    generation <- newTVarIO (0 :: Int)
    (rule, sink) <- mkEgressRule pa (map MiniProtocolNum cUncharged) cQuota key
                                 (const (readTVar standing)) (at cStart)
    observed <- fmap concat . forM cOps $ \op -> atomically $ do
      let grant t rank batch = do
            sink (at t) rank (Map.fromListWith (+) [(MiniProtocolNum num, n) | (num, n) <- batch])
            s <- readTVar standing
            return [(s, rank)]
          tick t = writeTVar reading (clock (at t))
      case op of
        Charge t batch     -> tick t >> rule (at t) >>= \rank -> grant t rank batch
        ChargeAt t r batch -> tick t >> grant t (Rank r) batch
        Rebuild t          -> do tick t
                                 g <- stateTVar generation (\g -> (g + 1, g + 1))
                                 [] <$ rebuild pa (relaysOf g k) index
        SetStanding s      -> [] <$ writeTVar standing s
    buckets <- readTVarIO (paBuckets pa)
    final <- mapM (readTVarIO . snd) (IntMap.elems buckets)
    let tP = at (probeAt cs)
    atomically $ do
      writeTVar standing Partner
      writeTVar reading (clock tP)
      _ <- rule tP
      return ()
    threshold <- leastReading $ \f -> atomically $ do
      writeTVar reading (Fresh (fromIntegral f))
      (== rankOf PartnerTier) <$> rule tP
    return (observed, final, threshold)

prop_rule :: Case -> Property
prop_rule c@Case { cOps } =
    classify (not (null (ranksFor LocalRoot))) "local root observed"
  . classify (not (null (ranksFor Partner))) "partner observed"
  . classify (rankOf PartnerTier `elem` ranksFor Partner && any (/= rankOf PartnerTier) (ranksFor Partner))
             "partner observed both at partner and another tier"
  . classify (rankOf PoolTier `elem` ranksFor Partner) "partner observed at pool tier"
  . classify (any isOverride cOps) "explicit grant rank"
  . classify (any isRebuild cOps) "pool list rebuilt"
  . classify (any spansProtocols cOps) "batch spans protocols"
  . classify (any changesStanding cOps) "standing changes"
  . classify beyondQuota "uncharged bytes beyond the quota"
  . classify (any (\t -> t >= cLock c && t < cStart c + cLock c) [ t | Charge t _ <- cOps ])
             "a query past the lock from the clock's start, within it from the connection's"
  $ got === model c
  where
    got = run c
    (observedRanks, _, _) = got
    ranksFor s = [rank | (standing, rank) <- observedRanks, standing == s]
    isOverride ChargeAt {} = True
    isOverride _           = False
    isRebuild Rebuild {} = True
    isRebuild _          = False
    spansProtocols (Charge _ batch)     = length (Map.fromList batch) > 1
    spansProtocols (ChargeAt _ _ batch) = length (Map.fromList batch) > 1
    spansProtocols _                    = False
    changesStanding SetStanding {} = True
    changesStanding _              = False
    beyondQuota =
      let UnchargedQuota cap rate = cQuota c
          unpaid = sum [ toInteger n | op <- cOps, (num, n) <- batchOf op, num `elem` cUncharged c ]
          end = maximum (0 : [ t - cStart c | op <- cOps, t <- timeOf op ])
      in fromInteger unpaid > fromIntegral cap + fromIntegral rate * end
    batchOf (Charge _ b)     = b
    batchOf (ChargeAt _ _ b) = b
    batchOf _                = []
    timeOf (Charge t _)     = [t]
    timeOf (ChargeAt t _ _) = [t]
    timeOf (Rebuild t)      = [t]
    timeOf _                = []

-- | Spends from a quota at times in picoseconds, in order.
data QuotaCase = QuotaCase {
    qcQuota  :: UnchargedQuota,
    qcSpends :: [(Integer, Int)],   -- ^ at a time in ps, bytes
    qcBack   :: Integer             -- ^ ps before the last spend, for a late one
  }
  deriving Show

psPerS :: Integer
psPerS = 1_000_000_000_000

instance Arbitrary QuotaCase where
  arbitrary = do
    cap <- frequency [(1, pure 0), (6, choose (1, 300_000))]
    -- a rate of 2^a 5^b refills whole bytes at instants off the microsecond grid
    rate <- frequency
      [ (1, pure 0), (3, choose (1, 50_000))
      , (3, elements [ r | a <- [0 .. 15 :: Int], b <- [0 .. 6 :: Int]
                         , let r = 2 ^ a * 5 ^ b, r <= 50_000 ]) ]
    n <- choose (0, 40)
    -- the picoseconds a whole byte takes to refill
    let whole = psPerS `div` gcd (max 1 (toInteger rate)) psPerS
        full  = toInteger cap * psPerS
    -- whole milliseconds, any picosecond, or whole bytes of refill: the
    -- level is exact in all
    deltas <- vectorOf n (frequency
      [ (1, pure 0)
      , (2, (* 1_000_000_000) <$> choose (1, 3000))
      , (2, choose (1, 3 * psPerS))
      , (2, (* whole) <$> choose (1, max 1 (3 * psPerS `div` whole))) ])
    -- the level, in picobytes, is tracked only to steer the sizes to the
    -- edge; the oracle remains the window condition
    let sizesFrom :: Integer -> [Integer] -> Gen [Int]
        sizesFrom _ [] = pure []
        sizesFrom lvl (d : ds) = do
          let lvl' = min full (lvl + toInteger rate * d)
          size <- frequency
            [ (2, pure (fromInteger (lvl' `div` psPerS)))    -- all it holds
            , (1, pure (fromInteger (toInteger rate * d `div` psPerS)))
            , (2, choose (0, cap `div` 4 + 1))
            , (1, choose (0, 2 * cap + 1)) ]
          (size :) <$> sizesFrom (lvl' - min lvl' (toInteger size * psPerS)) ds
    sizes <- sizesFrom full deltas
    qcBack <- choose (0, 5 * psPerS)
    return QuotaCase { qcQuota = UnchargedQuota cap rate, qcSpends = zip (scanl1 (+) deltas) sizes, qcBack }
  shrink c@QuotaCase { qcQuota = UnchargedQuota cap rate, qcSpends, qcBack } =
       [ c { qcSpends = ss } | ss <- shrinkList (\(t, n) -> [ (t, n') | n' <- shrink n, n' >= 0 ]) qcSpends ]
    ++ [ c { qcQuota = UnchargedQuota cap' rate } | cap' <- shrink cap, cap' >= 0 ]
    ++ [ c { qcQuota = UnchargedQuota cap rate' } | rate' <- shrink rate, rate' >= 0 ]
    ++ [ c { qcBack = b } | b <- shrink qcBack, b >= 0 ]

msAt :: Integer -> Time
msAt ms = Time (fromRational (toRational ms / 1000))

psAt :: Integer -> Time
psAt ps = Time (fromRational (toRational ps / toRational psPerS))

-- | 'overBy' for a span in ps, in picobytes.
overByPs :: UnchargedQuota -> (Integer, Integer) -> Integer
overByPs (UnchargedQuota cap rate) (span_, bytes) =
  psPerS * bytes - (psPerS * toInteger cap + toInteger rate * span_)

-- | Every window of a stream of spends, from one spend to a later one or
-- itself: its span in ms and its bytes.
windowsOf :: [(Integer, Int)] -> [(Integer, Integer)]
windowsOf spends =
  concat [ zip [ t' - t | (t', _) <- rest ] (scanl1 (+) [ toInteger n | (_, n) <- rest ])
         | rest@((t, _) : _) <- tails spends ]

-- | Each spend's excess from the min-plus form of a full-opening token
-- bucket, with no level carried: what it holds at a spend is the least, over
-- it and every earlier spend, of the burst plus the rate since then less what
-- was paid since; it pays what it holds, the rest rounded up.
quotaExcess :: UnchargedQuota -> [(Integer, Int)] -> [Int]
quotaExcess (UnchargedQuota cap rate) = go []
  where
    capP = toInteger cap * psPerS
    -- the earlier spends, latest first: time and what each was paid
    go _ [] = []
    go earlier ((t, n) : rest) =
      let held = minimum (capP : [ capP + toInteger rate * (t - tj) - since
                                 | ((tj, _), since) <- zip earlier (scanl1 (+) (map snd earlier)) ])
          need = toInteger n * psPerS
          paid = min need held
      in fromInteger ((need - paid + psPerS - 1) `div` psPerS) : go ((t, paid) : earlier) rest

-- | By how much a window exceeds the burst and the rate over its span, in
-- thousandths of a byte, exactly.
overBy :: UnchargedQuota -> (Integer, Integer) -> Integer
overBy (UnchargedQuota cap rate) (span_, bytes) =
  1000 * bytes - (1000 * toInteger cap + toInteger rate * span_)

-- | A quota opening full pays a stream in full exactly when every window of
-- it keeps to the burst plus the rate over its span (the token bucket's
-- conformance, an oracle that knows nothing of the level); whatever the
-- stream, each spend pays at most what it asks, and what is paid over any
-- window keeps to the same bound. A spend dated before the last reading
-- fares as one at the last reading.
prop_quota :: QuotaCase -> Property
prop_quota QuotaCase { qcQuota, qcSpends, qcBack } =
    checkCoverage
  . cover 5 conforming "keeps to the quota"
  . cover 5 (not conforming) "exceeds the quota"
  . cover 1 (any (\w -> overByPs qcQuota w == 0) (windowsOf qcSpends)) "a window exactly on the bound"
  . cover 20 (any (\(t, _) -> t `mod` 1_000_000_000 /= 0) qcSpends) "a spend off the millisecond grid"
  . cover 2 (conforming && any (\w -> overByPs qcQuota w == 0) (windowsOf qcSpends)
             && any (\(t, _) -> t `mod` 1_000_000 /= 0) qcSpends)
            "keeps to the quota, on the bound, off the microsecond grid"
  $ counterexample (show steps) $
         counterexample "a spend paid more than it asked or less than nothing"
           (and [ excess >= 0 && excess <= n | (_, n, excess) <- steps ])
    .&&. counterexample "charged nothing /= keeps to the quota"
           ((sum [ excess | (_, _, excess) <- steps ] == 0) === conforming)
    .&&. counterexample "paid beyond the burst and the rate in a window"
           (all (\w -> overByPs qcQuota w <= 0) (windowsOf [ (t, n - excess) | (t, n, excess) <- steps ]))
    .&&. counterexample "a spend's excess /= the min-plus level's"
           ([ excess | (_, _, excess) <- steps ] === quotaExcess qcQuota qcSpends)
    .&&. counterexample "a late spend refilled"
           (spendQuota qcQuota (psAt (lastAt - qcBack)) lateN final
              === spendQuota qcQuota (psAt lastAt) lateN final)
  where
    conforming = all (\w -> overByPs qcQuota w <= 0) (windowsOf qcSpends)
    (steps, final) = go (fullQuota qcQuota (Time 0)) qcSpends
    go q [] = ([], q)
    go q ((t, n) : rest) =
      let (excess, q') = spendQuota qcQuota (psAt t) n q
          (more, q'') = go q' rest
      in ((t, n, excess) : more, q'')
    lastAt = case qcSpends of
      [] -> 0
      _  -> fst (last qcSpends)
    lateN = uqCapacity qcQuota `div` 2 + 1

-- | A partner whose credit no reading refills, sending uncharged bytes once
-- at the start and then a burst every period.
data TierCase = TierCase {
    rcQuota   :: UnchargedQuota,
    rcFresh   :: Int,       -- ^ the allowance; the partner's own credit is its capacity
    rcFirst   :: Int,       -- ^ the first read, at the start
    rcBurst   :: Int,
    rcPeriod  :: Integer,   -- ^ ms
    rcRepeats :: Int
  }
  deriving Show

instance Arbitrary TierCase where
  arbitrary = do
    small <- frequency [(3, pure False), (1, pure True)]
    rcQuota@(UnchargedQuota cap rate) <- UnchargedQuota <$> choose (1000, 300_000) <*> choose (1000, 50_000)
    rcFresh <- choose (1, 5000)
    rcPeriod <- choose (10, 5000)
    -- anywhere, or the burst spent at once and then just over the refill of
    -- a period, so the stream exceeds the quota by a little at every spend
    rcFirst <- if small then pure cap else choose (0, 300_000)
    rcBurst <- if small
      then (\d -> max 100 (fromInteger (toInteger rate * rcPeriod `div` 1000) + d))
             <$> choose (1, max 1 (rcFresh `div` 1000))
      else choose (100, 100_000)
    rcRepeats <- choose (0, 60)
    return TierCase { rcQuota, rcFresh, rcFirst, rcBurst, rcPeriod, rcRepeats }
  shrink c@TierCase { rcFresh, rcFirst, rcBurst, rcPeriod, rcRepeats } =
       [ c { rcRepeats = n } | n <- shrink rcRepeats, n >= 0 ]
    ++ [ c { rcFirst = n } | n <- shrink rcFirst, n >= 0 ]
    ++ [ c { rcBurst = n } | n <- shrink rcBurst, n >= 100 ]
    ++ [ c { rcPeriod = p } | p <- shrink rcPeriod, p >= 10 ]
    ++ [ c { rcFresh = n } | n <- shrink rcFresh, n >= 1 ]

-- | The requirement: a stream that keeps to the quota never costs a partner
-- its tier, and one that exceeds it, in some window, by more than the
-- partner's credit loses it -- the quota pays at most the burst plus the
-- rate over any window, so the rest is charged. And the quota pays what it
-- holds: a spend is charged at most the worst overshoot of a window ending
-- at it, so a partner whose overshoots sum below its credit keeps its tier.
prop_quota_tier :: TierCase -> Property
prop_quota_tier c@TierCase { rcQuota, rcFresh, rcFirst, rcBurst, rcPeriod, rcRepeats } =
    checkCoverage
  . cover 10 conforming "keeps to the quota"
  . cover 20 beyond "beyond the quota by more than the credit"
  . cover 5 (not conforming && smallExcess) "beyond the quota by less than the credit"
  $ counterexample (show (c, ranks, final, excessBound)) $
         counterexample "a stream within the quota cost the partner its tier"
           (not conforming || all (== rankOf PartnerTier) ranks)
    .&&. counterexample "a partner beyond the quota kept its tier"
           (not beyond || final == Rank restTier)
    .&&. counterexample "a stream overshooting by less than the credit cost the partner its tier"
           (not smallExcess || all (== rankOf PartnerTier) (ranks ++ [final]))
  where
    al = Allowance rcFresh
    spends = (0, rcFirst) : [ (toInteger k * rcPeriod, rcBurst) | k <- [1 .. rcRepeats] ]
    windows = windowsOf spends
    conforming = all (\w -> overBy rcQuota w <= 0) windows
    beyond = any (\w -> overBy rcQuota w > 1000 * toInteger (capacity al)) windows
    -- the bucket is full at the start; at a spend, take the last spend at
    -- which it was full: what it holds is at least the burst plus the rate
    -- since then less what was asked since, so each spend's excess is at
    -- most the worst window ending at it, in whole bytes rounded up
    worstEndingAt pre =
      let tk = fst (last pre)
      in maximum [ overBy rcQuota (tk - tj, sum [ toInteger n | (_, n) <- suf ])
                 | suf@((tj, _) : _) <- tails pre ]
    excessBound = sum [ (max 0 (worstEndingAt pre) + 999) `div` 1000
                      | k <- [1 .. length spends], let pre = take k spends ]
    smallExcess = excessBound < toInteger (capacity al)
    end = msAt (fst (last spends))
    (ranks, final) = runSimOrThrow $ do
      reading <- newTVarIO (Fresh 0)
      pa <- newPoolAllowances (return al) (readTVar reading) 0
      _ <- atomically $ rebuild pa [] Map.empty
      (rule, sink) <- mkEgressRule pa [MiniProtocolNum 8] rcQuota ("peer" :: String)
                                   (const (return Partner)) (Time 0)
      atomically $ do
        _ <- rule (Time 0)                        -- opens the own bucket, empty
        writeTVar reading (Fresh (fromIntegral (2 * rcFresh)))   -- and fills it, for good
      rs <- forM spends $ \(t, n) -> atomically $ do
        rank <- rule (msAt t)
        sink (msAt t) rank (Map.singleton (MiniProtocolNum 8) n)
        return rank
      f <- atomically (rule end)
      return (rs, f)

-- | One grant through the bucket, its standing changed, or its rank fixed,
-- after the rule is installed: before a fast-path grant, or while the
-- request waits at the head of the queue. The queue barrier and a fixed
-- reading take scheduling choices out of the oracle. A probe as a partner
-- afterwards observes the own allowance even when there are pools.
data GrantCase = GrantCase {
    gcFreshMax :: Int,         -- ^ the allowance
    gcNeed     :: Int,         -- ^ the batch, and the bucket's rate and capacity
    gcPools    :: Bool,        -- ^ whether the peer has a pool bucket
    gcInitial  :: Standing,    -- ^ the standing when the rule is installed
    gcFinal    :: Standing,    -- ^ the standing at the grant
    gcQueued   :: Bool,        -- ^ granted from the queue rather than the fast path
    gcOverride :: Bool,        -- ^ the rank is also fixed to the final tier
    gcChangeAt :: Int          -- ^ tenths of a second into the wait, when queued
  }
  deriving Show

instance Arbitrary GrantCase where
  arbitrary = do
    gcFreshMax <- choose (1, 10000)
    gcNeed <- choose (1, 2 * capacity (Allowance gcFreshMax))
    gcPools <- arbitrary
    gcInitial <- elements [LocalRoot, Partner, Other]
    gcFinal <- elements [LocalRoot, Partner, Other]
    gcQueued <- arbitrary
    gcOverride <- arbitrary
    gcChangeAt <- choose (1, 9)
    return GrantCase { gcFreshMax, gcNeed, gcPools, gcInitial, gcFinal, gcQueued, gcOverride, gcChangeAt }
  shrink c@GrantCase { gcFreshMax, gcNeed, gcPools, gcInitial, gcFinal, gcQueued, gcOverride, gcChangeAt } =
       [c { gcFreshMax = n } | n <- shrink gcFreshMax, n > 0]
    ++ [c { gcNeed = n } | n <- shrink gcNeed, n > 0]
    ++ [c { gcPools = False } | gcPools]
    ++ [c { gcInitial = LocalRoot } | gcInitial /= LocalRoot]
    ++ [c { gcFinal = LocalRoot } | gcFinal /= LocalRoot]
    ++ [c { gcQueued = False } | gcQueued]
    ++ [c { gcOverride = False } | gcOverride]
    ++ [c { gcChangeAt = n } | n <- shrink gcChangeAt, n > 0]

prop_granted_rank :: GrantCase -> Property
prop_granted_rank c@GrantCase { gcFreshMax, gcNeed, gcPools, gcInitial, gcFinal, gcQueued, gcOverride, gcChangeAt } =
    checkCoverage
  . cover 30 gcQueued "granted from the queue"
  . cover 30 (not gcQueued) "granted on the fast path"
  . cover 15 (gcQueued && currentTier /= initialTier) "the tier changes while queued"
  . cover 10 (currentTier == LocalRootTier) "granted at the local root tier"
  . cover 10 (currentTier == PartnerTier) "granted at the partner tier"
  . cover 5 (currentTier == PoolTier) "granted at the pool tier"
  . cover 5 (currentTier == StrangerTier) "granted at the stranger tier"
  . classify gcOverride "rank overridden"
  . classify gcPools "shared pool and private allowance"
  $ counterexample (show (c, got)) $ got === expected
  where
    al = Allowance gcFreshMax
    fresh = Fresh (fromIntegral (2 * gcFreshMax))
    tierOf s = case s of
      LocalRoot -> LocalRootTier
      Partner   -> PartnerTier
      Other     -> if gcPools then PoolTier else StrangerTier
    currentTier = tierOf gcFinal
    initialTier = tierOf gcInitial
    spend = charge al fresh gcNeed (Charged 0)
    ownCharged = case currentTier of
      LocalRootTier -> Charged 0
      PartnerTier   -> spend
      PoolTier      -> Charged 0
      StrangerTier  -> spend
      RestTier      -> Charged 0
    poolCharged = if currentTier == PoolTier then spend else Charged 0
    ownRemaining = credit al fresh ownCharged
    fallback = rankOf (if gcPools && credit al fresh poolCharged > 0 then PoolTier else RestTier)
    expected = (rankOf currentTier, [poolCharged | gcPools],
                if ownRemaining > 0 then rankOf PartnerTier else fallback, fallback, (True, True))
    got = runSimOrThrow $ do
      reading <- newTVarIO (Fresh 0)
      standing <- newTVarIO Partner
      pa <- newPoolAllowances (return al) (readTVar reading) 0
      _ <- atomically $ rebuild pa (relaysOf 0 (fromEnum gcPools))
                                   (Map.singleton ("peer" :: String) [0 | gcPools])
      (rule, sink) <- mkEgressRule pa [] noQuota "peer" (const (readTVar standing)) (Time 0)
      atomically $ do
        _ <- rule (Time 0) -- open the private allowance before it earns credit
        writeTVar reading fresh
        writeTVar standing gcInitial
        _ <- rule (Time 0)
        return ()
      bucket <- Bucket.newBucket (fromIntegral gcNeed) gcNeed Nothing
      h <- Bucket.registerBearer bucket
      chargedRank <- newEmptyTMVarIO
      let grant = Bucket.awaitGrantCharged Nothing 0 Bucket.NoWrite
            (\at' rank -> sink at' rank (Map.singleton (MiniProtocolNum 2) gcNeed)
                            >> putTMVar chargedRank (at', rank)) h gcNeed
                    >>= \(_, returned) -> (,) returned <$> getMonotonicTime
          change = atomically $ do
            writeTVar standing gcFinal
            when gcOverride $ Bucket.setRank h (rankOf currentTier)
      atomically $ Bucket.setRankSource h rule
      (returnedRank, grantedAt) <- if gcQueued then do
        atomically $ Bucket.takeOnCredit bucket (Time 0) gcNeed
        worker <- async grant
        atomically $ do
          (_, _, queued, _) <- Bucket.bucketSnapshot bucket (Time 0)
          check (queued == 1)
        threadDelay (fromIntegral gcChangeAt / 10)
        change
        wait worker
      else do
        change
        grant
      (chargedAt, rank) <- atomically $ readTMVar chargedRank
      now <- getMonotonicTime
      pools <- readTVarIO (paBuckets pa)
      totals <- mapM (readTVarIO . snd) (IntMap.elems pools)
      (oneLeft, noneLeft) <- atomically $ do
        writeTVar standing Partner
        sink now (rankOf PartnerTier) (Map.singleton (MiniProtocolNum 2) (max 0 (ownRemaining - 1)))
        one <- rule now
        sink now (rankOf PartnerTier) (Map.singleton (MiniProtocolNum 2) 1)
        none <- rule now
        return (one, none)
      -- the charge is handed the grant's time, and the caller the rank charged
      return (rank, totals, oneLeft, noneLeft, (chargedAt == grantedAt, returnedRank == rank))

-- | A pool relay queues for a batch while its allowance is spent, behind
-- two local roots that keep the budget busy, so at rest it never reaches
-- the budget. Its credit refills with the reading alone, no write to any
-- variable of its own; the same request, never resubmitted, must be served
-- once the rule answers the pool's tier, within a refresh, the floor's time
-- for the batch and a sample. Over budgets, batches, floors, allowances and
-- refill rates: the floor is the relay's only way while the roots keep the
-- budget, and the refresh the only way a queued request learns its tier.
data Refill = Refill {
    rfRate  :: !Double,   -- ^ the budget, bytes/s
    rfCap   :: !Int,      -- ^ its capacity, and the roots' batch
    rfFloor :: !Int,      -- ^ the floor, percent
    rfBatch :: !Int,      -- ^ the relay's batch
    rfFresh :: !Double,   -- ^ fresh bytes a second
    rfMax   :: !Int       -- ^ the allowance: the most one announcement carries
  }
  deriving Show

-- | Budgets and capacities such that the roots take at most a hundred
-- batches a second, and refill rates such that the credit is back within
-- twenty seconds: a few thousand grants a run.
instance Arbitrary Refill where
  arbitrary = do
    rfRate  <- choose (1e3, 1e5)
    rfCap   <- elements [1000, 10000]
    rfFloor <- choose (5, 30)
    rfBatch <- choose (1, rfCap)
    rfFresh <- choose (100, 1e4)
    rfMax   <- choose (10, 1000)
    return Refill { .. }
  shrink rf@Refill { rfCap, rfBatch, rfMax } =
       [ rf { rfBatch = b }          | b <- shrink rfBatch, b >= 1 ]
    ++ [ rf { rfCap = c, rfBatch = min rfBatch c } | c <- [1000], c < rfCap ]
    ++ [ rf { rfMax = m }            | m <- shrink rfMax, m >= 10 ]

-- | The slice's and the floor's shares fit the budget together or not at
-- all: both charge it on credit, so beyond it the budget's own queue
-- starves; and a negative share is refused, since read as none it would
-- let the other past the budget. The policy is built exactly for shares
-- that fit, with a slice bucket exactly for a share above zero, and refused
-- with the shares otherwise.
prop_shares_fit :: Property
prop_shares_fit = checkCoverage $
  forAllShrink genShare shrink $ \slicePct ->
  forAllShrink genShare shrink $ \floorPct ->
    let es = (defaultEgressSchedulingWith directionSplit)
               { esSlicePercent = slicePct, esFloorPercent = floorPct }
        share p = p >= 0 && p <= 100
        fits    = share slicePct && share floorPct && slicePct + floorPct <= 100
        -- a bucket's rate, read off its level: charged into a debt of more
        -- than a second at time 0, it refills by exactly its rate by time 1
        rateOf b = do
          atomically $ Bucket.takeOnCredit b (Time 0) (ceiling (2 * esBudget es))
          (_, l0, _, _) <- atomically $ Bucket.bucketSnapshot b (Time 0)
          (_, l1, _, _) <- atomically $ Bucket.bucketSnapshot b (Time 1)
          return (l1 - l0)
        built :: Either Failure (Maybe Double, Double)
        built = runSimOrThrow $ try $ do
          policy <- mkEgressPolicy (mkStdGen 0) es
          (,) <$> traverse rateOf (egressSlice policy) <*> rateOf (egressBudget policy)
        close x y = counterexample (show x ++ " /= " ++ show y) (abs (x - y) <= 1e-6 * y)
    in cover 20 (slicePct + floorPct > 100) "over the budget"
     . cover 20 (slicePct < 0 || floorPct < 0) "a negative share"
     . cover 5 (fits && slicePct > 0) "the shares fit, with a slice"
     . cover 2 (fits && slicePct == 0) "the shares fit, without a slice"
     $ egressSharesFit es === fits
       .&&. case built of
                 Right (sliceRate, budgetRate) ->
                   counterexample "built" $
                          fits
                     .&&. isJust sliceRate === (slicePct > 0)
                     .&&. counterexample "the budget's rate" (close budgetRate (esBudget es))
                     .&&. counterexample "the slice's rate"
                            (maybe (property True)
                                   (`close` (esBudget es * fromIntegral slicePct / 100))
                                   sliceRate)
                 Left (EgressSharesOverBudget sl fl) ->
                   counterexample "refused" (not fits .&&. (sl, fl) === (slicePct, floorPct))
                 Left e ->
                   counterexample (show e) False
  where
    -- none and the whole budget as atoms
    genShare :: Gen Int
    genShare = frequency [(1, pure 0), (1, pure 100), (8, choose (-50, 150))]

-- | What the node knows of a peer when its standing is asked: the governor's
-- local root groups, since when the peer is hot upstream and for how long
-- at the query, the tenure threshold, all in milliseconds, the data flow,
-- and whether the remote side is hot.
data StandingCase = StandingCase {
    stGroups    :: [(HotValency, WarmValency, Map PeerAddr (LocalRootConfig ()))],
    stPeer      :: PeerAddr,
    stSince     :: Maybe Int,
    stHotFor    :: Int,
    stThreshold :: Int,
    stDuplex    :: Bool,
    stRemoteHot :: Bool
  }
  deriving Show

instance Arbitrary StandingCase where
  arbitrary = do
    n           <- choose (0, 4)
    stGroups    <- vectorOf n $ do
      hot   <- frequency [(1, pure 0), (3, choose (1, 3))]
      warm  <- frequency [(1, pure 0), (3, choose (1, 3))]
      peers <- sublistOf [0 .. 7]
      cfgs  <- vectorOf (length peers) arbitrary
      return (HotValency hot, WarmValency warm, Map.fromList (zip (map PeerAddr peers) cfgs))
    stPeer      <- PeerAddr <$> choose (0, 9)
    stSince     <- frequency [(1, pure Nothing), (4, Just <$> choose (0, 10_000))]
    stThreshold <- choose (0, 5000)
    -- the threshold itself and a millisecond short of it as atoms
    stHotFor    <- frequency [ (1, pure stThreshold), (1, pure (max 0 (stThreshold - 1)))
                             , (3, choose (0, 10_000)) ]
    stDuplex    <- arbitrary
    stRemoteHot <- arbitrary
    return StandingCase { .. }
  shrink st@StandingCase { stGroups, stSince, stHotFor, stThreshold } =
       [ st { stGroups = gs }    | gs <- shrinkList (const []) stGroups ]
    ++ [ st { stSince = Just t } | Just t0 <- [stSince], t <- shrink t0, t >= 0 ]
    ++ [ st { stHotFor = t }     | t <- shrink stHotFor, t >= 0 ]
    ++ [ st { stThreshold = t }  | t <- shrink stThreshold, t >= 0 ]

data Asked = AskedSince | AskedRemote
  deriving (Eq, Show)

-- | A peer's standing against the definition that builds the structure: a
-- local root is a member of the groups' 'LocalRootPeers.fromGroups'; a
-- partner is a duplex peer hot upstream for the threshold or longer whose
-- remote side is hot; the rest are the others. Its class tells the others
-- apart: past the threshold with the remote side not hot, past it over a
-- connection that is not duplex, hot upstream but short of it, or not hot
-- upstream. Since when a peer is hot is asked of no local root, the remote
-- side only of a duplex peer past the threshold, once each.
prop_standing :: StandingCase -> Property
prop_standing StandingCase { .. } = checkCoverage $
    cover 10 member "a local root"
  . cover 5 (named && not member) "named by a group without a valency"
  . cover 5 (not member && tenured && stRemoteHot) "a partner"
  . cover 5 (not member && tenured && not stRemoteHot) "tenured, the remote side not hot"
  . cover 5 (not member && stDuplex && isJust stSince && not longEnough) "duplex, short of the threshold"
  . cover 5 (not member && not stDuplex && longEnough) "long enough, not duplex"
  . cover 5 (not member && isNothing stSince) "not hot upstream"
  . cover 2 (not member && stDuplex && isJust stSince && stHotFor == stThreshold) "at the threshold"
  $ got === (expectedClass, expectedStanding, expectedAsked)
  where
    ms :: Fractional a => Int -> a
    ms n = fromIntegral n / 1000
    now        = Time (ms (fromMaybe 0 stSince + stHotFor))
    member     = LocalRootPeers.member stPeer (LocalRootPeers.fromGroups stGroups)
    named      = any (\(_, _, g) -> Map.member stPeer g) stGroups
    longEnough = isJust stSince && stHotFor >= stThreshold
    tenured    = stDuplex && longEnough
    (expectedStanding, expectedAsked)
      | member    = (LocalRoot, [])
      | tenured   = (if stRemoteHot then Partner else Other, [AskedSince, AskedRemote])
      | otherwise = (Other, [AskedSince])
    expectedClass
      | member                 = ClassLocalRoot
      | tenured && stRemoteHot = ClassPartner
      | tenured                = ClassTenuredRemoteNotHot
      | longEnough             = ClassTenuredOneWay
      | isJust stSince         = ClassBelowTenure
      | otherwise              = ClassOther
    got = runSimOrThrow $ do
      asked <- newTVarIO []
      let askSince  = modifyTVar asked (AskedSince :)  >> return (Time . ms <$> stSince)
          askRemote = modifyTVar asked (AskedRemote :) >> return stRemoteHot
      cls <- atomically $
        standingClassWith stGroups askSince (ms stThreshold)
                          (if stDuplex then Duplex else Unidirectional)
                          askRemote now stPeer
      (,,) cls (classStanding cls) . reverse <$> readTVarIO asked

prop_refill_reaches_queued :: Refill -> Property
prop_refill_reaches_queued Refill { rfRate, rfCap, rfFloor, rfBatch, rfFresh, rfMax } =
    counterexample (show (entry, firstCredited, served, bound)) $
         counterexample "not at rest while spent" (entry === Rank 4)
    .&&. counterexample "the credit never came back" (property (isJust firstCredited))
    .&&. case (served, firstCredited) of
           (Just servedAt, Just c) ->
             counterexample "served late" (property (servedAt `diffTime` c <= bound))
           _ -> counterexample "never served" (property False)
  where
    floorRate = rfRate * fromIntegral rfFloor / 100
    tick      = 0.01
    samplePeriod = 0.1
    -- a refresh; the floor's time for the batch, after a capacity to
    -- refill; a sample's lateness in noticing the credit; a tick
    bound = Bucket.tierRefresh
          + realToFrac (fromIntegral (rfBatch + rfCap) / floorRate :: Double)
          + samplePeriod + tick
    -- the credit is back once the reading has grown by two allowances
    refill = realToFrac (2 * fromIntegral rfMax / rfFresh :: Double)
    (entry, firstCredited, served) = runSimOrThrow $ do
      budget <- Bucket.newBucket rfRate rfCap (Just (Bucket.Rotation 42 599 4))
      Bucket.attachFloor budget (fromIntegral rfFloor / 100)
      reading <- newTVarIO (Fresh 0)
      t0 <- getMonotonicTime
      clockThread <- async $ forever $ do
        threadDelay tick
        now <- getMonotonicTime
        atomically $ writeTVar reading (freshAt rfFresh t0 now)
      pa <- newPoolAllowances (return (Allowance rfMax)) (readTVar reading) 1
      _ <- atomically $ rebuild pa (relaysOf 0 1) (Map.singleton ("relay" :: String) [0])
      (rule, sink) <- mkEgressRule pa [] noQuota "relay" (const (return Other)) t0
      roots <- forM [1 .. 2 :: Int] $ \_ -> do
        h <- Bucket.registerBearer budget
        atomically $ Bucket.setRank h (Rank 0)
        async $ forever $ Bucket.awaitGrant h rfCap
      threadDelay 0.01
      h <- Bucket.registerBearer budget
      now <- getMonotonicTime
      entered <- atomically $ do
        rank <- rule now
        -- spent: whatever the first ticks granted is charged away
        sink now rank (Map.singleton (MiniProtocolNum 2) (capacity (Allowance rfMax)))
        Bucket.setRankSource h rule
        rule now
      victim <- async $ Bucket.awaitGrant h rfBatch >> getMonotonicTime
      -- when the rule first answers the pool's tier again, sampled
      credited <- newTVarIO Nothing
      sampler <- async $ forever $ do
        t <- getMonotonicTime
        r <- atomically (rule t)
        when (r /= Rank 4) $ atomically $ modifyTVar credited (maybe (Just t) Just)
        threadDelay samplePeriod
      outcome <- timeout (refill + 3 * bound + 10) (wait victim)
      creditedAt <- readTVarIO credited
      mapM_ cancel (clockThread : sampler : roots)
      return (entered, creditedAt, outcome)

-- | What gives the floor's tier numbers their meaning is 'rankFor'. Over
-- every standing and credit state: a local root has no class, a partner
-- with its own credit is class 0, a pool relay with pool credit class 1, a
-- stranger with its own credit class 2, and a peer without the credit its
-- tier needs has none; and exactly the peers without credit are at or above
-- 'restTier', where the order within a tier is turns. A partner without
-- its own credit is classed as the peer it otherwise is. A renumbering of
-- the tiers on either side fails here.
prop_floorClass_follows_rank :: Property
prop_floorClass_follows_rank = once $ conjoin
  [ counterexample (show (standing, own, pools))
  $ floorClass tier === expected
    .&&. (tier >= restTier) === (expected == Nothing && standing /= LocalRoot)
    .&&. counterexample "turns" (turns tier === (expected == Nothing))
    .&&. counterexample "the policy's budget" (policyServesInTurns tier === (expected == Nothing))
  | let ro = egressRotation 0x5eed 599
        -- under the node's rotation the tier is served in turns: no bearer
        -- is dealt a place, its key is the key without a rotation
        turns t = and [ Bucket.queueRank (Just ro) b (Rank t) (Time 0)
                          == Bucket.queueRank Nothing b (Rank t) (Time 0)
                      | b <- [0 .. 15] ]
  , standing <- [LocalRoot, Partner, Other]
  , own      <- [False, True]
  , pools    <- [Nothing, Just False, Just True]
  , let Rank tier = rankFor standing own pools
        other = case pools of
                     Just True        -> Just (FloorClass 1)
                     Just False       -> Nothing
                     Nothing | own    -> Just (FloorClass 2)
                             | otherwise -> Nothing
        expected = case standing of
                        LocalRoot      -> Nothing
                        Partner | own  -> Just (FloorClass 0)
                                | otherwise -> other
                        Other          -> other
  ]

-- | Whether the budget 'mkEgressPolicy' builds, the node's own, serves
-- sixteen bearers of one tier in the order they queued. All queue: the
-- budget is a second in debt before the first asks.
policyServesInTurns :: Word8 -> Bool
policyServesInTurns t = runSimOrThrow $ do
    let es = (defaultEgressSchedulingWith directionSplit) { esFloorPercent = 0 }
    policy <- mkEgressPolicy (mkStdGen 0) es
    let budget = egressBudget policy
    hs <- forM [0 .. 15 :: Int] $ \_ -> do
      h <- Bucket.registerBearer budget
      atomically (Bucket.setRank h (Rank t))
      return h
    now <- getMonotonicTime
    atomically $ Bucket.takeOnCredit budget now (esCapacity es + ceiling (esBudget es))
    served <- newTVarIO []
    ws <- forM hs $ \h -> do
      w <- async $ do
        Bucket.awaitGrant h 1
        atomically $ modifyTVar served (Bucket.bearerId h :)
      threadDelay 0.000001
      return w
    mapM_ wait ws
    (== map Bucket.bearerId hs) . reverse <$> readTVarIO served

-- | A fresh rate from a byte to a gigabyte a second, log-uniform, shrinking
-- towards the slow end.
newtype FreshRate = FreshRate Double
  deriving Show

instance Arbitrary FreshRate where
  arbitrary = FreshRate . (10 **) <$> choose (0, 9)
  shrink (FreshRate r) =
    [ FreshRate (10 ** e') | e' <- shrink (logBase 10 r), e' >= 0, e' < logBase 10 r ]

-- | The requirement behind the lock: a stranger's own credit is zero for the
-- lock's length of wall-clock time after its connection, however fast the
-- reading moves, up to a gigabyte a second; at the lock the bucket opens
-- empty; after it the bucket fills at the fresh rate, so once the reading
-- has moved by two fresh bytes the stranger is served at its own tier.
-- Judged through the rule's answers, for a connection with no pool and no
-- partner standing: rank 4 while dry, rank 3 with credit. The connection
-- starts at @start@ on a clock the reading has run on since 0, so the lock
-- is timed from the connection, not from the clock's origin.
prop_lock_is_time :: FreshRate -> NonNegative Double -> NonNegative Double -> Double -> Positive Double -> Property
prop_lock_is_time (FreshRate rate) (NonNegative start) (NonNegative lock) before (Positive delay) =
    counterexample ("start " ++ show start ++ ", early " ++ show early ++ ", at the lock " ++ show opening ++ ", later " ++ show later) $
      conjoin
        [ counterexample "credit before the lock" (lock == 0 .||. early === Rank 4)
        , counterexample "not empty at the lock" (opening === Rank 4)
        , counterexample "no credit after the lock" (rate * delay < 2 .||. later === Rank 3)
        ]
  where
    reading = freshAt rate (Time 0)
    -- some point before the lock (the lock itself when there is none)
    tEarly = lock * (before - fromIntegral (floor before :: Int)) * 0.999
    (early, opening, later) = runSimOrThrow $ do
      readingVar <- newTVarIO (Fresh 0)
      pa <- newPoolAllowances (return allowance) (readTVar readingVar) (realToFrac lock)
      (rule, _) <- mkEgressRule pa [] noQuota ("peer" :: String) (const (return Other)) (at start)
      -- the rule asked a time after the connection, with the clock's reading
      -- then; summed as 'Time', as the lock is, so the lock's instant is exact
      let ask t = let now = realToFrac t `addTime` at start
                  in atomically (writeTVar readingVar (reading now) >> rule now)
      e <- ask tEarly
      o <- ask lock
      l <- ask (lock + delay)
      return (e, o, l)

-- | The requirement behind reading the allowance at every use: when the chain's
-- maxima shrink, a bucket's credit is capped at the new capacity from the next
-- use on. A pool relay with a full bucket under a large allowance; the
-- allowance is switched to a small one; a charge of at least the small
-- capacity drains the bucket, so the next ask leaves the pool's tier, whereas
-- under the large allowance the same charge would not have.
prop_allowance_follows_reading :: Positive Int -> Positive Int -> Positive Int -> Property
prop_allowance_follows_reading (Positive big) (Positive small0) (Positive extra) =
    counterexample ("after the switch and a charge of " ++ show n ++ ": " ++ show (afterSwitch, stillBig)) $
      conjoin
        [ counterexample "the charge did not drain the bucket at the small allowance" (afterSwitch === Rank 4)
        , counterexample "the same charge drained it at the large allowance" (stillBig === Rank 2)
        , counterexample "own bucket: the charge did not drain it at the small allowance" (ownRun tiny === (Rank 3, Rank 4))
        , counterexample "own bucket: the same charge drained it at the large allowance" (ownRun large === (Rank 3, Rank 3))
        , counterexample "own bucket: a larger allowance gave no room above the small capacity" (growRun === (Rank 3, Rank 3))
        ]
  where
    small = min small0 big
    large = Allowance (big + small)          -- strictly larger capacity than the small one
    tiny  = Allowance small
    -- at least the small capacity, short of the large one: drains the one, not the other
    n     = capacity tiny + extra `mod` (capacity large - capacity tiny)
    key = "relay" :: String
    (afterSwitch, stillBig) = runSimOrThrow $ do
      alVar <- newTVarIO large
      pa <- newPoolAllowances (readTVar alVar) (return (Fresh 0)) 0
      _ <- atomically $ rebuild pa (relaysOf 0 1) (Map.singleton key [0])
      buckets <- readTVarIO (paBuckets pa)
      -- the bucket full under the large allowance
      atomically $ writeTVar (snd (buckets IntMap.! 0)) (fullCharged large (Fresh 0))
      (rule, sink) <- mkEgressRule pa [] noQuota key (const (return Other)) (at 0)
      r0 <- atomically (rule (at 0))
      -- switch, charge, ask
      a <- atomically $ do
        writeTVar alVar tiny
        rank <- rule (at 0)
        sink (at 0) rank (Map.singleton (MiniProtocolNum 2) n)
        rule (at 0)
      -- the same from a full bucket under the large allowance alone
      pa' <- newPoolAllowances (return large) (return (Fresh 0)) 0
      _ <- atomically $ rebuild pa' (relaysOf 0 1) (Map.singleton key [0])
      buckets' <- readTVarIO (paBuckets pa')
      atomically $ writeTVar (snd (buckets' IntMap.! 0)) (fullCharged large (Fresh 0))
      (rule', sink') <- mkEgressRule pa' [] noQuota key (const (return Other)) (at 0)
      b <- atomically $ do
        rank <- rule' (at 0)
        sink' (at 0) rank (Map.singleton (MiniProtocolNum 2) n)
        rule' (at 0)
      return (if r0 == Rank 2 then a else Rank 0, b)
    -- the same through a stranger's own bucket (no pool, no lock): opened
    -- empty, filled to the large capacity by the reading, then the switch
    ownRun switchTo = runSimOrThrow $ do
      alVar <- newTVarIO large
      frVar <- newTVarIO (Fresh 0)
      pa <- newPoolAllowances (readTVar alVar) (readTVar frVar) 0
      (rule, sink) <- mkEgressRule pa [] noQuota key (const (return Other)) (at 0)
      _ <- atomically (rule (at 0))
      atomically $ writeTVar frVar (Fresh (fromIntegral (2 * (big + small))))
      r0 <- atomically (rule (at 0))
      a <- atomically $ do
        writeTVar alVar switchTo
        rank <- rule (at 0)
        sink (at 0) rank (Map.singleton (MiniProtocolNum 2) n)
        rule (at 0)
      return (r0, a)
    -- the other way: filled to the small capacity, then the large allowance;
    -- the reading already holds the large capacity's worth, so a charge
    -- short of it leaves credit at once
    growRun = runSimOrThrow $ do
      alVar <- newTVarIO tiny
      frVar <- newTVarIO (Fresh 0)
      pa <- newPoolAllowances (readTVar alVar) (readTVar frVar) 0
      (rule, sink) <- mkEgressRule pa [] noQuota key (const (return Other)) (at 0)
      _ <- atomically (rule (at 0))
      atomically $ writeTVar frVar (Fresh (fromIntegral (2 * (big + small))))
      r0 <- atomically (rule (at 0))
      a <- atomically $ do
        writeTVar alVar large
        rank <- rule (at 0)
        sink (at 0) rank (Map.singleton (MiniProtocolNum 2) n)
        rule (at 0)
      return (r0, a)
