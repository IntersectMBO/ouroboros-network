{-# LANGUAGE LambdaCase #-}

-- | The mux counters' trace instance: every event's namespace is one the
-- instance enumerates, so configuration by namespace reaches it, and the
-- enumeration lists nothing no event has.
module Test.Ouroboros.Network.Tracing.MuxCounters (tests) where

import Cardano.Logging (LogFormatting (..), MetaTrace (..), Metric (..),
           Namespace)
import Control.Monad.Class.MonadTime.SI (Time (..))
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.String (fromString)
import Network.Mux qualified as Mux
import Network.Mux.Tracing ()
import Network.Mux.Types (MiniProtocolDir (..))

import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup "Network.Mux.Tracing"
    [ testProperty "every counters event's namespace is enumerated, and only those"
                   (once prop_counters_namespaces)
    ]

-- | One event of each constructor; the namespace depends on nothing else,
-- so the check is exhaustive.
events :: [Mux.CountersTrace]
events =
    [ Mux.TraceRemoteCounters Mux.noCounts
    , Mux.TraceLocalCounters Mux.noCounts
    , Mux.TraceEgressCounters scheduling
    , Mux.TraceEgressBurst 0 burst
    ]
  where
    scheduling = Mux.SchedulingCounts 0 0 0 0 0 0 0 0 0 0 [] 0 0 0 0 0 0 [] [] 0 []
    burst      = Mux.Burst (Time 0) (Time 0) False 0 0 Map.empty 0 0 0 0 0

-- | A new constructor fails to compile here: 'events' is then to list it.
_covered :: Mux.CountersTrace -> ()
_covered = \case
    Mux.TraceRemoteCounters {} -> ()
    Mux.TraceLocalCounters {}  -> ()
    Mux.TraceEgressCounters {} -> ()
    Mux.TraceEgressBurst {}    -> ()

prop_counters_namespaces :: Property
prop_counters_namespaces =
         counterexample ("produced, not enumerated: " ++ show missing) (null missing)
    .&&. counterexample ("enumerated, never produced: " ++ show extra) (null extra)
    .&&. counterexample ("no severity: " ++ show noSeverity) (null noSeverity)
    .&&. counterexample ("no documentation: " ++ show noDoc) (null noDoc)
    .&&. counterexample ("egress metrics traced, not documented: " ++ show undocumented)
                        (null undocumented)
    .&&. counterexample ("egress metrics documented, never traced: " ++ show unemitted)
                        (null unemitted)
    .&&. conjoin [ sideMetrics ev | ev <- [ Mux.TraceRemoteCounters counts
                                          , Mux.TraceLocalCounters counts ] ]
    .&&. counterexample ("egress metric traced twice: " ++ show traced)
                        (nub traced == traced)
  where
    produced = map namespaceFor events :: [Namespace Mux.CountersTrace]
    listed   = allNamespaces :: [Namespace Mux.CountersTrace]
    missing  = filter (`notElem` listed) produced
    extra    = filter (`notElem` produced) listed
    noSeverity = [ ns | ns <- listed, Nothing <- [severityFor ns Nothing] ]
    noDoc      = [ ns | ns <- listed, Nothing <- [documentFor ns] ]
    -- the egress snapshot as 'Mux.schedulingCounts' shapes it: one entry per
    -- bound and width, every tier and the unranked place, each with one
    -- slowdown count per bound
    full    = Mux.TraceEgressCounters $
      Mux.SchedulingCounts 0 0 0 0 0 0 0 0 0 0
        [ (b, 0) | b <- Mux.egressWaitBounds ] 0 0 0 0 0 0
        [ (b, 0) | b <- Mux.egressBurstBounds ]
        [ (w, 0) | w <- Mux.egressBurstWidths ] 0
        [ (t, Mux.TierCounts 0 0 0 0 [ (f, 0) | f <- Mux.egressSlowdownBounds ])
        | t <- map Mux.tierNumber [minBound .. maxBound] ++ [maxBound] ]
    traced     = map metricName (asMetrics full)
    documented = map (Just . fst) (metricsDocFor (namespaceFor full))
    undocumented = filter (`notElem` documented) traced
    unemitted    = filter (`notElem` traced) documented
    metricName = \case
      IntM n _    -> Just n
      DoubleM n _ -> Just n
      _           -> Nothing
    -- a side's counts with one mini-protocol in each direction, so the
    -- per-protocol names appear beside the totals
    perProto = Map.fromList [ ((Mux.MiniProtocolNum 2, InitiatorDir), 1)
                            , ((Mux.MiniProtocolNum 3, ResponderDir), 1) ]
    counts   = Mux.Counts Mux.noFailures { Mux.mfMiniProtocols = perProto }
                          perProto perProto
    -- a side's metrics against its documentation: each traced name is a
    -- documented one, or a documented total with ".<num>.<initiator|responder>"
    -- as its documentation says; every documented name is traced; none twice
    sideMetrics ev =
      let names = map metricName (asMetrics ev)
          docs  = map (Just . fst) (metricsDocFor (namespaceFor ev))
          under d = d : [ (<> fromString ("." ++ show n ++ "." ++ dir)) <$> d
                        | (n, dir) <- [(2 :: Int, "initiator"), (3, "responder")] ]
          allowed = concatMap under docs
          bad   = filter (`notElem` allowed) names
          unseen = filter (`notElem` names) docs
      in counterexample (show (namespaceFor ev)) $
              counterexample ("traced, not documented: " ++ show bad) (null bad)
         .&&. counterexample ("documented, never traced: " ++ show unseen) (null unseen)
         .&&. counterexample ("traced twice: " ++ show names) (nub names == names)
