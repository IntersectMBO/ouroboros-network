{-# LANGUAGE NamedFieldPuns     #-}
{-# LANGUAGE NumericUnderscores #-}

module Test.Ouroboros.Network.Diffusion.PoolAllowances
  ( tests
    -- * For the egress rule's tests
  , fullCharged
  , freshAt
  , relaysOf
  ) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (forM, forM_)
import Control.Monad.Class.MonadTime.SI (Time (..), diffTime)
import Control.Monad.IOSim (runSimOrThrow)
import Data.ByteString.Char8 qualified as BSC
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word64)
import Network.Mux (MiniProtocolNum (..), Rank (..), Tier (..), tierNumber)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

import Ouroboros.Network.Diffusion.PoolAllowances
import Ouroboros.Network.PeerSelection.RelayAccessPoint (RelayAccessPoint (..))

tests :: TestTree
tests =
  testGroup "Ouroboros.Network.Diffusion.PoolAllowances"
    [ testProperty "agrees with the token bucket after every step" prop_oracle
    , testProperty "credit within bounds and monotone in fresh"     prop_bounds
    , testProperty "nothing charged at zero credit"                  prop_zero
    , testProperty "a full bucket reads the capacity"                prop_full
    , testProperty "an empty bucket reads zero and fills at kappa"   prop_empty
    , testProperty "a connection's rule follows every reindex"        prop_rule_follows_reindex
    ]

-- | A full bucket at this reading: the capacity's worth of credit.
fullCharged :: Allowance -> Fresh -> Charged
fullCharged al fresh = Charged (kappa fresh - toInteger (capacity al))

-- | A clock reading: fresh bytes growing at a rate from an origin, the
-- reading the tests use where production reads consensus's count.
freshAt :: Double -> Time -> Time -> Fresh
freshAt rate t0 now = Fresh (floor (max 0 (rate * realToFrac (now `diffTime` t0) :: Double)))

-- | @n@ pools' relay lists, distinct from every other generation's.
relaysOf :: Int -> Int -> [NonEmpty RelayAccessPoint]
relaysOf generation n =
  [ RelayAccessDomain (BSC.pack ("pool" ++ show generation ++ "-" ++ show i)) 3001 :| []
  | i <- [1 .. n] ]

-- | What happens to a bucket: fresh bytes are announced, or bytes are served.
data Op = Advance Int | Charge Int
  deriving Show

-- | How a bucket starts: full, or empty.
data Start = Full | Empty
  deriving Show

data Run = Run {
    rAllowance :: Allowance,
    rStart     :: Start,
    rBase      :: Word64,     -- ^ the reading the run starts at
    rOps       :: [Op]
  }
  deriving Show

-- | A reading to start from: a node just started, or one whose count has
-- passed where a 32-bit or a 64-bit total, signed or not, or three times
-- it, would wrap; with room for the run's advances below the count's own end.
genBase :: Gen Word64
genBase = frequency
  [ (3, pure 0)
  , (1, near (2 ^ (31 :: Int) `div` 3))
  , (1, near (2 ^ (31 :: Int)))
  , (1, near (2 ^ (32 :: Int)))
  , (1, near (2 ^ (63 :: Int) `div` 3))
  , (1, near (2 ^ (63 :: Int)))
  , (1, near (maxBound `div` 3))
  , (1, (\d -> maxBound - 2 * room + d) <$> choose (0, room)) ]
  where
    room = 10 ^ (11 :: Int)
    near :: Word64 -> Gen Word64
    near x = (\d -> x - 1000000 + d) <$> choose (0, 2000000)

-- | Towards a node just started.
shrinkBase :: Word64 -> [Word64]
shrinkBase 0 = []
shrinkBase _ = [0]

instance Arbitrary Run where
  arbitrary = do
    fmax  <- choose (1_000, 20_000_000)
    start <- elements [Full, Empty]
    n     <- choose (0, 200)
    ops   <- vectorOf n $ frequency
               [ (3, Advance <$> choose (1, fmax))        -- up to one object at a time
               , (3, Charge  <$> choose (1, 2 * fmax)) ]  -- up to a whole capacity at a time
    base  <- genBase
    return Run { rAllowance = Allowance fmax, rStart = start, rBase = base, rOps = ops }
  shrink Run { rAllowance = Allowance fmax, rStart, rBase, rOps } =
       [ Run (Allowance fmax) rStart rBase ops' | ops' <- shrinkList shrinkOp rOps ]
    ++ [ Run (Allowance f) rStart rBase rOps    | f <- shrink fmax, f >= 1 ]
    ++ [ Run (Allowance fmax) s rBase rOps      | s <- shrinkStart rStart ]
    ++ [ Run (Allowance fmax) rStart b rOps     | b <- shrinkBase rBase ]
    where
      shrinkOp (Advance d) = [ Advance d' | d' <- shrink d, d' >= 1 ]
      shrinkOp (Charge n)  = [ Charge n'  | n' <- shrink n, n' >= 1 ]
      shrinkStart Full  = []
      shrinkStart Empty = [Full]

-- | The oracle: an explicit token bucket, with the policy's numbers written
-- out so that this pins them: κ of a reading is one and a half times it,
-- and the capacity is twice κ of the largest announcement. Tokens start
-- full or at zero, an advance adds κ of the bytes capped at the capacity, a
-- charge subtracts while tokens are positive and may run them into debt,
-- and the credit shown is the tokens floored at zero. Refills follow κ of
-- the cumulative reading so the rounding is the implementation's. In
-- integers without a bound, from the reading the run starts at.
oracle :: Allowance -> Start -> Word64 -> [Op] -> [Int]
oracle (Allowance fmax) start base = map fromInteger . go (tokens0 start) (toInteger base) . map wide
  where
    wide (Advance d) = Left (toInteger d)
    wide (Charge n)  = Right (toInteger n)
    kappa' :: Integer -> Integer
    kappa' f = f + f `div` 2
    cap      = 2 * kappa' (toInteger fmax)
    tokens0 Full  = cap
    tokens0 Empty = 0
    go :: Integer -> Integer -> [Either Integer Integer] -> [Integer]
    go _ _ [] = []
    go tokens fresh (op : ops) =
      case op of
           Left d ->
             let fresh'  = fresh + d
                 tokens' = min cap (tokens + kappa' fresh' - kappa' fresh)
             in max 0 tokens' : go tokens' fresh' ops
           Right n ->
             let tokens' = if tokens > 0 then tokens - n else tokens
             in max 0 tokens' : go tokens' fresh ops

-- | The implementation, stepped the same way.
impl :: Allowance -> Start -> Word64 -> [Op] -> [Int]
impl al start base = go (Fresh base) (charged0 start)
  where
    charged0 Full  = fullCharged al (Fresh base)
    charged0 Empty = emptyCharged (Fresh base)
    go _ _ [] = []
    go fresh ch (op : ops) =
      case op of
           Advance d ->
             let fresh' = Fresh (unFresh fresh + fromIntegral d)
             in credit al fresh' ch : go fresh' ch ops
           Charge n ->
             let ch' = charge al fresh n ch
             in credit al fresh ch' : go fresh ch' ops

prop_oracle :: Run -> Property
prop_oracle Run { rAllowance, rStart, rBase, rOps } =
  let got = impl rAllowance rStart rBase rOps
      zeros = length (filter (== 0) got)
      empty = case rStart of { Empty -> True; Full -> False }
  in classify (zeros > 0) "runs dry at some point"
   . classify (zeros > length got `div` 2) "dry more than half the time"
   . classify (any (== capacity rAllowance) got) "reads the capacity at some point"
   . classify empty "starts empty"
   . classify (empty && any (> 0) got) "earns credit during the run"
   . cover 10 (rBase > 2 ^ (61 :: Int)) "a count around or past where three times it fits 64 bits"
   . cover 10 (rBase > 0 && rBase < 2 ^ (33 :: Int)) "a count around where it fits 32 bits"
   $ got === oracle rAllowance rStart rBase rOps

-- | A reading and a charged total, unrelated: any point of the state space.
data Point = Point Allowance Fresh Charged
  deriving Show

instance Arbitrary Point where
  arbitrary = do
    fmax <- choose (1_000, 20_000_000)
    base <- genBase
    f    <- (base +) . fromInteger <$> choose (0, 100 * toInteger fmax)
    -- around what the reading has granted
    c    <- (kappa (Fresh base) +) <$> choose (-10 * toInteger fmax, 200 * toInteger fmax)
    return (Point (Allowance fmax) (Fresh f) (Charged c))
  shrink (Point (Allowance fmax) (Fresh f) (Charged c)) =
       [ Point (Allowance fmax) (Fresh f') (Charged c) | f' <- shrink f ]
    ++ [ Point (Allowance fmax) (Fresh f) (Charged c') | c' <- shrink c ]

prop_bounds :: Point -> NonNegative Int -> Property
prop_bounds (Point al fresh ch) (NonNegative d) =
  let now   = credit al fresh ch
      later = credit al (Fresh (unFresh fresh + fromIntegral d)) ch
  in counterexample (show (now, later))
   $ now >= 0 .&&. now <= capacity al .&&. later >= now

prop_zero :: Point -> Positive Int -> Positive Int -> Property
prop_zero (Point al fresh _) (Positive k) (Positive n) =
  let ch = Charged (kappa fresh + toInteger k)   -- past what was granted: dry
  in credit al fresh ch === 0 .&&. charge al fresh n ch === ch

-- | A full bucket, however long it was left alone (any charged total at or
-- below the full line), reads the capacity now and at any later reading; a
-- charge of n leaves capacity − n, into debt past the capacity, and a later
-- reading refills from there, capped at the capacity.
prop_full :: Point -> Property
prop_full (Point al fresh (Charged c)) = checkCoverage $
  forAllShrink genN (filter (>= 1) . shrink) $ \n ->
  forAllShrink (choose (0, 2 * cap)) (filter (>= 0) . shrink) $ \d ->
  let later = Fresh (unFresh fresh + fromIntegral d)
      spent = charge al fresh n ch
      left  = toInteger cap - toInteger n + (kappa later - kappa fresh)
  in cover 10 (c < unCharged full)  "left alone past full"
   . cover 10 (n <  cap)            "a charge within the capacity"
   . cover 10 (n == cap)            "a charge of exactly the capacity"
   . cover 10 (n >  cap)            "a charge past the capacity"
   . cover 5  (left <= 0)           "still in debt at the later reading"
   . cover 10 (left > 0 && left < toInteger cap) "refilled part way"
   . cover 10 (left >= toInteger cap) "refilled to the capacity"
   . counterexample (show (n, d, credit al later spent))
   $    credit al fresh ch    === cap
   .&&. credit al later ch    === cap
   .&&. credit al fresh spent === max 0 (cap - n)
   .&&. credit al later spent === fromInteger (max 0 (min (toInteger cap) left))
  where
    cap  = capacity al
    full = fullCharged al fresh
    ch   = Charged (min c (unCharged full))
    genN = oneof [ choose (1, 3 * cap), elements [cap - 1, cap, cap + 1] ]

-- | An empty bucket reads zero at its reading, takes no charge there, and
-- at a later reading holds what κ granted in between, up to the capacity.
prop_empty :: Point -> Positive Int -> NonNegative Int -> Property
prop_empty (Point al fresh _) (Positive n) (NonNegative d) =
  let ch    = emptyCharged fresh
      later = Fresh (unFresh fresh + fromIntegral d)
  in counterexample (show (credit al later ch))
   $    credit al fresh ch === 0
   .&&. charge al fresh n ch === ch
   .&&. credit al later ch === fromInteger (min (toInteger (capacity al)) (kappa later - kappa fresh))

-- | A pool list of @n@ positions, and steps: the index swapped in, by address,
-- and the positions holding credit at that step.
data Reindexes = Reindexes Int [(Map Int [Int], [Int])]
  deriving Show

instance Arbitrary Reindexes where
  arbitrary = do
    n     <- choose (1, 4)
    steps <- resize 6 $ listOf1 $ do
               idx <- Map.fromList <$> (sublistOf addresses >>= mapM (\a -> (,) a <$> sublistOf [0 .. n - 1]))
               (,) idx <$> sublistOf [0 .. n - 1]
    return (Reindexes n steps)
  shrink (Reindexes n steps) =
    [ Reindexes n steps' | steps' <- shrinkList (const []) steps, not (null steps') ]

addresses :: [Int]
addresses = [0 .. 4]

-- | A connection's rule and sink follow every reindex: after each one, its
-- rank is the one the new index and the buckets' credit give, and a grant at
-- the pool tier charges exactly the credited buckets the new index names,
-- though the rule and sink were made, and used, before any of them. The
-- stranger lock never passes, so the own bucket stays shut: a pool relay
-- with credit is at the pool tier, every other address at the rest.
prop_rule_follows_reindex :: Reindexes -> Property
prop_rule_follows_reindex (Reindexes n steps) =
    classify (any gains (zip (Map.empty : map fst steps) (map fst steps))) "an address gains positions" $
    classify (any moved (zip (map fst steps) (drop 1 (map fst steps)))) "positions move, membership kept" $
    checkCoverage $
    cover 50 (any (elem (Rank (tierNumber PoolTier)) . fst) expected) "an address at the pool tier" $
    cover 50 (or [ not (null ps) && not (any (`elem` cr) ps) | (idx, cr) <- steps, ps <- Map.elems idx ])
          "an address in a pool, no credit: rest" $
    cover 50 (or [ null (Map.findWithDefault [] a idx) | (idx, _) <- steps, a <- addresses ])
          "an address in no pool: rest" $
    cover 20 (or [ any (`elem` cr) ps && not (all (`elem` cr) ps) | (idx, cr) <- steps, ps <- Map.elems idx ])
          "a sink charges some of its buckets, not all" $
      observed === expected
  where
    expected = [ ( [ Rank (tierNumber (if any (`elem` credited) ps then PoolTier else RestTier))
                   | ps <- positions ]
                 , [ [ i | i <- [0 .. n - 1], i `elem` ps, i `elem` credited ] | ps <- positions ] )
               | (idx, credited) <- steps
               , let positions = [ Map.findWithDefault [] a idx | a <- addresses ] ]
    observed = runSimOrThrow $ do
      pa <- newPoolAllowances (return (Allowance 1_000)) (return (Fresh 0)) 1_000_000
      _  <- atomically $ rebuild pa (relaysOf 0 n) Map.empty
      conns <- mapM (\a -> mkEgressRule pa [] (UnchargedQuota 0 0) a (\_ -> return Other) (Time 0)) addresses
      let level credited i = if i `elem` credited then Charged (-1_000) else Charged 1_000_000_000
          setLevels credited = do
            bs <- readTVar (paBuckets pa)
            forM_ (IntMap.toList bs) $ \(i, (_, tv)) -> writeTVar tv (level credited i)
          -- the positions a grant of one byte at the pool tier charges
          charges credited sink = atomically $ do
            setLevels credited
            () <- sink (Time 0) (Rank (tierNumber PoolTier)) (Map.singleton (MiniProtocolNum 2) 1)
            bs <- readTVar (paBuckets pa)
            changed <- forM (IntMap.toList bs) $ \(i, (_, tv)) ->
              (\c -> [ i | c /= level credited i ]) <$> readTVar tv
            return (concat changed)
      -- every rule and sink looks its buckets up once, before the first reindex
      mapM_ (\(r, _) -> atomically (r (Time 0))) conns
      mapM_ (charges [0 .. n - 1] . snd) conns
      forM steps $ \(idx, credited) -> do
        atomically $ reindex pa idx >> setLevels credited
        ranks <- mapM (\(r, _) -> atomically (r (Time 0))) conns
        charged <- mapM (charges credited . snd) conns
        return (ranks, charged)
    gains (old, new) = or [ null (Map.findWithDefault [] a old) && not (null ps)
                          | (a, ps) <- Map.toList (new :: Map Int [Int]) ]
    moved (old, new) = or [ not (null ps) && not (null ps') && ps /= ps'
                          | (a, ps) <- Map.toList old, let ps' = Map.findWithDefault [] a new ]
