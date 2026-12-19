{-# LANGUAGE NamedFieldPuns #-}

-- | The standings the node's connections hold in scheduled egress, reported
-- off the scheduling path: a registry of the live scheduled connections, and
-- a sweep that reads it on a timer and traces how many connections hold each
-- standing, how many of them are a pool's, and which changed theirs.
--
-- A standing can change without an event, the tenure simply elapsing, so the
-- sweep polls. What it traces is what it saw: a connection that starts and
-- ends between two sweeps is in no list of changes, and a class left and
-- taken again between two sweeps is no change, nor is a pool. The counters of connections
-- are exact for the class a connection has as it connects, which the
-- registration counts.
--
module Ouroboros.Network.Diffusion.EgressStanding
  ( -- * A connection's class
    StandingClass (..)
  , standingClassWith
  , classStanding
  , standingClassName
    -- * The registry of live connections
  , StandingRegistry
  , newStandingRegistry
  , register
  , readRegistry
    -- * The sweep
  , Observed (..)
  , Held (..)
  , SweepState (..)
  , emptySweepState
  , sweepStep
  , standingSweep
  , standingSweepInterval
    -- * What is traced
  , TraceEgressStanding (..)
  , StandingChange (..)
  , StandingCounts (..)
  , countClass
  , countOf
  ) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (unless)
import Control.Monad.Class.MonadTime.SI (DiffTime, Time, diffTime,
           getMonotonicTime)
import Control.Monad.Class.MonadTimer.SI (MonadDelay, threadDelay)
import Control.Tracer (Tracer, traceWith)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Void (Void)

import Ouroboros.Network.ConnectionManager.Types (DataFlow (..))
import Ouroboros.Network.Diffusion.PoolAllowances (Standing (..))
import Ouroboros.Network.PeerSelection.State.LocalRootPeers qualified as LocalRootPeers

--
-- A connection's class
--

-- | A peer's standing, with the reason a peer is not a partner told apart.
data StandingClass
  = ClassLocalRoot
  | ClassPartner
  | ClassTenuredRemoteNotHot
    -- ^ duplex and hot upstream for the tenure threshold, but not hot from
    -- the remote side
  | ClassTenuredOneWay
    -- ^ hot upstream for the tenure threshold over a connection that is not
    -- duplex
  | ClassBelowTenure
    -- ^ hot upstream for less than the tenure threshold
  | ClassOther
    -- ^ not hot upstream
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | The standing scheduled egress ranks a class by.
classStanding :: StandingClass -> Standing
classStanding ClassLocalRoot           = LocalRoot
classStanding ClassPartner             = Partner
classStanding ClassTenuredRemoteNotHot = Other
classStanding ClassTenuredOneWay       = Other
classStanding ClassBelowTenure         = Other
classStanding ClassOther               = Other

-- | A class as metrics and logs name it.
standingClassName :: StandingClass -> String
standingClassName ClassLocalRoot           = "localRoot"
standingClassName ClassPartner             = "partner"
standingClassName ClassTenuredRemoteNotHot = "tenuredRemoteNotHot"
standingClassName ClassTenuredOneWay       = "tenuredOneWay"
standingClassName ClassBelowTenure         = "belowTenure"
standingClassName ClassOther               = "other"

-- | A peer's class from what the node knows of it: a local root, by the
-- governor's groups, a peer's membership read without building the
-- structure; a partner, a duplex peer hot upstream for the tenure threshold
-- and hot from the remote side; or one of the rest, whom the credit buckets
-- then class. Since when the peer is hot upstream is asked only of a peer
-- that is no local root, the remote side only of a duplex peer past the
-- threshold.
standingClassWith :: (Monad f, Ord addr)
                  => [( LocalRootPeers.HotValency, LocalRootPeers.WarmValency
                      , Map addr (LocalRootPeers.LocalRootConfig extraFlags) )]
                  -> f (Maybe Time)  -- ^ hot upstream since
                  -> DiffTime        -- ^ the tenure threshold
                  -> DataFlow
                  -> f Bool          -- ^ hot from the remote side
                  -> Time
                  -> addr
                  -> f StandingClass
standingClassWith groups hotSince tenureThreshold dataFlow remoteHot now addr =
  if LocalRootPeers.memberOfGroups addr groups
     then return ClassLocalRoot
     else do
       since <- hotSince
       case since of
            Nothing -> return ClassOther
            Just t
              | now `diffTime` t < tenureThreshold -> return ClassBelowTenure
              | Unidirectional <- dataFlow         -> return ClassTenuredOneWay
              | otherwise -> do
                  hot <- remoteHot
                  return (if hot then ClassPartner else ClassTenuredRemoteNotHot)

--
-- The registry
--

-- | A live scheduled connection.
data Registered m addr = Registered {
    rgAddr      :: !addr,
    rgConnected :: !Time,
    -- | the class it was counted under as it connected
    rgClass     :: !StandingClass,
    -- | its class at a moment, whether its address is a pool's then, and
    -- since when it is hot upstream: the reading its egress rule ranks it by
    rgObserve   :: !(Time -> STM m (StandingClass, Bool, Maybe Time))
  }

-- | The live scheduled connections, each under a key of its own, never an
-- address: a second connection to an address is another entry. Beside them,
-- how many connections connected in each class.
data StandingRegistry m addr = StandingRegistry {
    srLive      :: !(StrictTVar m (IntMap (Registered m addr))),
    srNext      :: !(StrictTVar m Int),
    srConnected :: !(StrictTVar m StandingCounts)
  }

newStandingRegistry :: MonadSTM m => m (StandingRegistry m addr)
newStandingRegistry =
  StandingRegistry <$> newTVarIO IntMap.empty <*> newTVarIO 0 <*> newTVarIO mempty

-- | Register a connection made at the given time, counting it under the
-- class its reading gives then. The result removes it; removing it again
-- changes nothing.
register :: MonadSTM m
         => StandingRegistry m addr
         -> addr
         -> Time
         -> (Time -> STM m (StandingClass, Bool, Maybe Time))
         -> STM m (STM m ())
register StandingRegistry { srLive, srNext, srConnected } addr now observe = do
  (cls, _, _) <- observe now
  key <- readTVar srNext
  writeTVar srNext (key + 1)
  modifyTVar srLive (IntMap.insert key (Registered addr now cls observe))
  modifyTVar srConnected (<> countClass cls)
  return (modifyTVar srLive (IntMap.delete key))

-- | Every live connection read at a moment, and the connections counted as
-- they connected. The moment is the reader's clock, read before the
-- transaction: a connection made in between is read as of its connecting.
readRegistry :: MonadSTM m
             => StandingRegistry m addr -> Time
             -> STM m (IntMap (Observed addr), StandingCounts)
readRegistry StandingRegistry { srLive, srConnected } now = do
  live <- readTVar srLive
  observed <- traverse
    (\Registered { rgAddr, rgConnected, rgClass, rgObserve } ->
       (\(cls, pool, since) -> Observed rgAddr rgConnected rgClass cls pool since)
         <$> rgObserve (max now rgConnected))
    live
  connected <- readTVar srConnected
  return (observed, connected)

--
-- The sweep
--

-- | A live connection as a sweep reads it.
data Observed addr = Observed {
    obAddr      :: !addr,
    obConnected :: !Time,
    -- | the class it was counted under as it connected
    obFirst     :: !StandingClass,
    obClass     :: !StandingClass,
    -- | its address is a pool's
    obPool      :: !Bool,
    -- | since when it is hot upstream
    obHotSince  :: !(Maybe Time)
  }
  deriving (Eq, Show)

-- | A connection as the sweep before left it.
data Held addr = Held {
    hdAddr  :: !addr,
    hdClass :: !StandingClass,
    -- | since when it holds the class: the sweep that first saw it there,
    -- or its connecting if it holds the class it connected in
    hdSince :: !Time,
    hdPool  :: !Bool
  }
  deriving (Eq, Show)

-- | What a sweep keeps for the next: the connections as it saw them, and how
-- many times it saw a connection in a class other than the one it was last
-- counted under.
data SweepState addr = SweepState {
    ssHeld    :: !(IntMap (Held addr)),
    ssEntered :: !StandingCounts
  }
  deriving (Eq, Show)

emptySweepState :: SweepState addr
emptySweepState = SweepState IntMap.empty mempty

-- | The seconds between two sweeps: a prime, so the sweeps do not fall into
-- step with the counters' snapshots.
standingSweepInterval :: DiffTime
standingSweepInterval = 13

-- | One sweep: from the sweep before and the connections read now, the state
-- for the next sweep, the connections that are new, gone, in another class
-- or in or out of a pool, by their keys, how many connections hold each
-- class, and how many of them are a pool's.
--
-- A connection is counted once for every class it takes: as it connects, by
-- its registration, and here when it is seen in a class other than the one
-- it was last counted under. Its pool changing counts nothing and leaves
-- the time it holds its class as it is.
sweepStep :: Time
          -> SweepState addr
          -> IntMap (Observed addr)
          -> (SweepState addr, [StandingChange addr], StandingCounts, StandingCounts)
sweepStep now SweepState { ssHeld, ssEntered } observed =
    ( SweepState {
          ssHeld    = IntMap.mapMaybe stHeld steps,
          ssEntered = ssEntered <> foldMap (maybe mempty countClass . stEntered) steps
        }
    , mapMaybe stChange (IntMap.elems steps)
    , foldMap (countClass . obClass) observed
    , foldMap (countClass . obClass) (IntMap.filter obPool observed)
    )
  where
    steps = IntMap.mergeWithKey (\key held ob -> Just (seen key held ob))
                                (IntMap.mapWithKey gone)
                                (IntMap.mapWithKey new)
                                ssHeld observed

    -- the time since a moment: none since one after the sweep's clock,
    -- which is read before the registry is
    since :: Time -> DiffTime
    since t = max 0 (now `diffTime` t)

    hotFor :: Observed addr -> Maybe DiffTime
    hotFor Observed { obHotSince } = since <$> obHotSince

    seen :: Int -> Held addr -> Observed addr -> Step addr
    seen key held@Held { hdClass, hdSince, hdPool } ob@Observed { obAddr, obClass, obPool }
      | obClass == hdClass, obPool == hdPool
      = Step (Just held) Nothing Nothing
      | otherwise
      = Step (Just (Held obAddr obClass (if obClass == hdClass then hdSince else now) obPool))
             (Just StandingChange {
                       scKey         = key,
                       scAddr        = obAddr,
                       scOld         = Just hdClass,
                       scNew         = Just obClass,
                       scPool        = obPool,
                       scHeldFor     = since hdSince,
                       scHotUpstream = hotFor ob
                     })
             (if obClass == hdClass then Nothing else Just obClass)

    gone :: Int -> Held addr -> Step addr
    gone key Held { hdAddr, hdClass, hdSince, hdPool } =
      Step Nothing
           (Just StandingChange {
                     scKey         = key,
                     scAddr        = hdAddr,
                     scOld         = Just hdClass,
                     scNew         = Nothing,
                     scPool        = hdPool,
                     scHeldFor     = since hdSince,
                     scHotUpstream = Nothing
                   })
           Nothing

    new :: Int -> Observed addr -> Step addr
    new key ob@Observed { obAddr, obConnected, obFirst, obClass, obPool } =
      Step (Just (Held obAddr obClass (if obClass == obFirst then obConnected else now) obPool))
           (Just StandingChange {
                     scKey         = key,
                     scAddr        = obAddr,
                     scOld         = Nothing,
                     scNew         = Just obClass,
                     scPool        = obPool,
                     scHeldFor     = since obConnected,
                     scHotUpstream = hotFor ob
                   })
           (if obClass == obFirst then Nothing else Just obClass)

-- | A connection through one sweep: how the next sweep finds it, the change
-- to trace, and the class to count it under.
data Step addr = Step {
    stHeld    :: !(Maybe (Held addr)),
    stChange  :: !(Maybe (StandingChange addr)),
    stEntered :: !(Maybe StandingClass)
  }

-- | The sweep's thread: every 'standingSweepInterval' it reads the registry
-- in one transaction and traces the counts, and the changes when there are
-- any.
standingSweep :: (MonadDelay m, MonadSTM m)
              => Tracer m (TraceEgressStanding addr)
              -> StandingRegistry m addr
              -> m Void
standingSweep tracer registry = go emptySweepState
  where
    go st = do
      threadDelay standingSweepInterval
      now <- getMonotonicTime
      (observed, connected) <- atomically (readRegistry registry now)
      let (st', changes, counts, pools) = sweepStep now st observed
      traceWith tracer (EgressStandingCounts counts (connected <> ssEntered st') pools)
      unless (null changes) $
        traceWith tracer (EgressStandingChanges changes)
      -- forced, whatever the tracer reads
      go $! st'

--
-- What is traced
--

data TraceEgressStanding addr
  = EgressStandingCounts !StandingCounts !StandingCounts !StandingCounts
    -- ^ Every sweep: how many connections hold each class at the sweep, how
    -- many times a connection took each class since the node started, and
    -- how many of the connections holding each class are a pool's, their
    -- address one the pools' buckets are shared by. All count connections,
    -- not distinct addresses. A connection is counted for the class it has
    -- as it connects, exactly, and for a class it takes later when a sweep
    -- sees it there.
  | EgressStandingChanges [StandingChange addr]
    -- ^ The connections a sweep found new, gone, in another class or in or
    -- out of a pool since the sweep before. What happens between two sweeps
    -- is not listed.
  deriving (Eq, Show)

data StandingChange addr = StandingChange {
    -- | the connection's key in the registry: the same in every change of
    -- one connection, never used again
    scKey         :: !Int,
    scAddr        :: !addr,
    -- | 'Nothing': connected since the sweep before
    scOld         :: !(Maybe StandingClass),
    -- | 'Nothing': the connection ended; the old class again: only its pool
    -- changed
    scNew         :: !(Maybe StandingClass),
    -- | its address is a pool's; of a connection that ended, as the sweep
    -- before saw it
    scPool        :: !Bool,
    -- | how long it held the old class, as the sweeps saw it; of a new
    -- connection, how long it is connected
    scHeldFor     :: !DiffTime,
    -- | how long it is hot upstream, if it is; 'Nothing' of a connection
    -- that ended
    scHotUpstream :: !(Maybe DiffTime)
  }
  deriving (Eq, Show)

-- | A number of connections for each class.
data StandingCounts = StandingCounts {
    stLocalRoot           :: !Int,
    stPartner             :: !Int,
    stTenuredRemoteNotHot :: !Int,
    stTenuredOneWay       :: !Int,
    stBelowTenure         :: !Int,
    stOther               :: !Int
  }
  deriving (Eq, Show)

instance Semigroup StandingCounts where
  StandingCounts a b c d e f <> StandingCounts a' b' c' d' e' f' =
    StandingCounts (a + a') (b + b') (c + c') (d + d') (e + e') (f + f')

instance Monoid StandingCounts where
  mempty = StandingCounts 0 0 0 0 0 0

-- | One connection of a class.
countClass :: StandingClass -> StandingCounts
countClass ClassLocalRoot           = mempty { stLocalRoot = 1 }
countClass ClassPartner             = mempty { stPartner = 1 }
countClass ClassTenuredRemoteNotHot = mempty { stTenuredRemoteNotHot = 1 }
countClass ClassTenuredOneWay       = mempty { stTenuredOneWay = 1 }
countClass ClassBelowTenure         = mempty { stBelowTenure = 1 }
countClass ClassOther               = mempty { stOther = 1 }

-- | The connections of a class.
countOf :: StandingClass -> StandingCounts -> Int
countOf ClassLocalRoot           = stLocalRoot
countOf ClassPartner             = stPartner
countOf ClassTenuredRemoteNotHot = stTenuredRemoteNotHot
countOf ClassTenuredOneWay       = stTenuredOneWay
countOf ClassBelowTenure         = stBelowTenure
countOf ClassOther               = stOther
