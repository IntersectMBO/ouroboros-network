-- | The egress standing trace instance: every event's namespace is one the
-- instance enumerates, so configuration by namespace reaches it, and the
-- counts' metrics are the documented ones.
module Test.Ouroboros.Network.Tracing.EgressStanding (tests) where

import Cardano.Logging (LogFormatting (..), MetaTrace (..), Metric (..),
           Namespace)
import Data.List (nub)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text

import Ouroboros.Network.Diffusion.EgressStanding
import Ouroboros.Network.Tracing ()

import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup "Ouroboros.Network.Tracing.EgressStanding"
    [ testProperty "every event's namespace is enumerated, and only those"
                   prop_standing_namespaces
    , testProperty "the counts' metrics are the documented ones, each count under its class; the changes trace none"
                   prop_standing_metrics
    ]

-- | An event of a sweep: its counts, each number its own, or its changes.
newtype Event = Event (TraceEgressStanding Int)
  deriving Show

instance Arbitrary Event where
  arbitrary = Event <$> oneof
    [ EgressStandingCounts <$> genCounts <*> genCounts <*> genCounts
    , EgressStandingChanges <$> listOf genChange ]
    where
      genCounts :: Gen StandingCounts
      genCounts = StandingCounts <$> n <*> n <*> n <*> n <*> n <*> n

      n :: Gen Int
      n = getNonNegative <$> arbitrary

      genChange :: Gen (StandingChange Int)
      genChange = StandingChange <$> arbitrary <*> arbitrary
                                 <*> genClass <*> genClass <*> arbitrary
                                 <*> (fromIntegral <$> choose (0, 100000 :: Int))
                                 <*> oneof [ pure Nothing
                                           , Just . fromIntegral <$> choose (0, 100000 :: Int) ]

      genClass :: Gen (Maybe StandingClass)
      genClass = oneof [pure Nothing, Just <$> elements [minBound .. maxBound]]

  shrink (Event (EgressStandingCounts connections entered pool)) =
       [ Event (EgressStandingCounts connections' entered pool) | connections' <- shrinkCounts connections ]
    ++ [ Event (EgressStandingCounts connections entered' pool) | entered' <- shrinkCounts entered ]
    ++ [ Event (EgressStandingCounts connections entered pool') | pool' <- shrinkCounts pool ]
    where
      shrinkCounts :: StandingCounts -> [StandingCounts]
      shrinkCounts (StandingCounts a b c d e f) =
        [ StandingCounts a' b' c' d' e' f'
        | (a', b', c', d', e', f') <- shrink (a, b, c, d, e, f)
        , all (>= 0) [a', b', c', d', e', f'] ]
  shrink (Event (EgressStandingChanges changes)) =
    [ Event (EgressStandingChanges changes') | changes' <- shrinkList (const []) changes ]

-- | An event's namespace is one the instance lists, with a severity and a
-- documentation; and every namespace listed is some event's.
prop_standing_namespaces :: Event -> Property
prop_standing_namespaces (Event ev) =
    checkCoverage $
    flip (foldr (\l -> cover 20 (l == ns) ("an event under " ++ show l))) listed $
         counterexample ("not enumerated: " ++ show ns) (ns `elem` listed)
    .&&. counterexample "no severity" (isJust (severityFor ns (Just ev)))
    .&&. counterexample "no documentation" (isJust (documentFor ns))
  where
    ns :: Namespace (TraceEgressStanding Int)
    ns = namespaceFor ev

    listed :: [Namespace (TraceEgressStanding Int)]
    listed = allNamespaces

-- | The counts event traces, for every class, the connections holding it,
-- the times it was taken and the connections holding it that are a pool's
-- under the class's name, each number where its name says, and the changes event traces no metric; every name is
-- documented under the event's namespace, every documented name traced,
-- none twice.
prop_standing_metrics :: Event -> Property
prop_standing_metrics (Event ev) =
    checkCoverage $
    cover 30 (not (null expected)) "counts" $
    cover 30 (null expected) "changes" $
         counterexample ("traced: " ++ show traced) (traced === expected)
    .&&. counterexample "a metric that is no count" (length (asMetrics ev) === length traced)
    .&&. counterexample ("traced, not documented: " ++ show undocumented) (null undocumented)
    .&&. counterexample ("documented, never traced: " ++ show unemitted) (null unemitted)
    .&&. counterexample "traced twice" (nub (map fst traced) === map fst traced)
  where
    traced :: [(Text, Integer)]
    traced = [ (name, v) | IntM name v <- asMetrics ev ]

    expected :: [(Text, Integer)]
    expected = case ev of
      EgressStandingChanges {} -> []
      EgressStandingCounts connections entered pool -> concat
        [ [ (name ".connections", fromIntegral (countOf c connections))
          , (name ".entered", fromIntegral (countOf c entered))
          , (name ".pool", fromIntegral (countOf c pool)) ]
        | c <- [minBound .. maxBound]
        , let name suffix = Text.pack ("egress.standing." ++ standingClassName c ++ suffix) ]

    documented   = map fst (metricsDocFor (namespaceFor ev))
    undocumented = filter (`notElem` documented) (map fst traced)
    unemitted    = filter (`notElem` map fst traced) documented
