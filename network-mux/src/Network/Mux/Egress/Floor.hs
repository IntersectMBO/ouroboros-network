{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- Without CPR: GHC 9.12 would hand 'floorGranted' back as its two fields
-- and rebuild the record at the call site, where a strict variable receives
-- it as a thunk that evaluates them, which the no-thunks property sees.
{-# OPTIONS_GHC -fno-cpr-anal #-}

-- | The byte floor's pure core.
--
-- Scheduled egress is strict priority: while a lower tier can fill the
-- budget, the tiers above it are not served at all. The floor is a small
-- allowance for the credited bearers among them, shared fairly in bytes
-- across three classes and first come first served within a class. Bytes
-- across classes, because a class sending large batches would otherwise take
-- the floor from one sending single-SDU votes by the ratio of their batch
-- sizes; turns within a class, because what a starved bearer needs is for its
-- one small message to go. A bearer whose allowance is spent has no class: it
-- is served when the budget idles, and under saturation its keep-alive lapses
-- and the peer leaves.
--
-- The sharing is start-time fair queuing over the classes: every class has a
-- virtual finish time in bytes, a grant starts at the later of that and the
-- floor's virtual time, the latest grant's start, less a bank, and advances
-- the class by its bytes; the next grant goes to the waiting head with the
-- earliest start. Two backlogged classes never differ by more than a batch
-- of each, and a class that was idle banks at most the bank. The bank, one
-- capacity of the floor, covers the gap between a bearer being granted and
-- asking again, its batch's write, during which its class may be empty and
-- other classes served: without it, a class of one bearer would lose those
-- grants' bytes at every gap. Deficit round-robin was tried first and
-- degenerated to turns on exactly that gap.
--
-- This module decides who is next and keeps the virtual times; it knows
-- nothing of real time, tokens or threads. "Network.Mux.Egress.Bucket"
-- drives it.
--
module Network.Mux.Egress.Floor
  ( -- * Classes
    FloorClass (..)
  , floorClass
  , floorClasses
  , classHeads
    -- * Fair queuing
  , FloorState (..)
  , newFloorState
  , startTag
  , floorPick
  , floorGranted
  ) where

import Data.List as List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word8)
import GHC.Generics (Generic)

import Network.Mux.Types (Tier (..), numberTier)


-- | The classes the floor serves: partners, pool relays, strangers with
-- credit. Local roots have no class, they head the cascade; neither has
-- anything at or below rest, the exhausted and the unranked.
newtype FloorClass = FloorClass Word8
  deriving (Eq, Ord, Show, Generic)

-- | The class of a tier, if the tier is served by the floor: partners, pool
-- relays and strangers; local roots, the rest and the unranked, none.
floorClass :: Word8 -> Maybe FloorClass
floorClass n =
  case numberTier n of
       Just PartnerTier  -> Just (FloorClass 0)
       Just PoolTier     -> Just (FloorClass 1)
       Just StrangerTier -> Just (FloorClass 2)
       _                 -> Nothing

floorClasses :: [FloorClass]
floorClasses = map FloorClass [0 .. 2]

-- | Each class's first waiter in a queue keyed by class and then by ticket:
-- one lookup per class, so the cost is in the classes, not the waiters.
classHeads :: Map (FloorClass, t) a -> Map FloorClass (t, a)
classHeads q =
  Map.fromList
    [ (c, (t, a))
    | c <- floorClasses
    , Just ((c', t), a) <- [Map.lookupMin (Map.dropWhileAntitone ((< c) . fst) q)]
    , c' == c ]

-- | The virtual clock, in bytes: the latest start of a grant, each class's
-- finish, the start of its last grant plus its bytes, and the bank.
data FloorState = FloorState {
    fsVirtual :: !Integer,
    fsFinish  :: !(Map FloorClass Integer),
    fsBank    :: !Integer
  }
  deriving (Eq, Show, Generic)

-- | A floor with nothing granted, and a bank of this many bytes.
newFloorState :: Int -> FloorState
newFloorState bank = FloorState { fsVirtual = 0, fsFinish = Map.empty, fsBank = toInteger bank }

-- | When a grant to the class would start: after its last one, and not
-- earlier than the bank before the present, so an idle class returns with
-- at most the bank.
startTag :: FloorState -> FloorClass -> Integer
startTag FloorState { fsVirtual, fsFinish, fsBank } c =
  max (fsVirtual - fsBank) (Map.findWithDefault 0 c fsFinish)

-- | The bearer the floor serves next, given each non-empty class's head by
-- its ticket: the class with the earliest start, the lower class on a tie,
-- and that class's head. Nothing when no class has a head. A pure choice:
-- asking again with the same state and heads gives the same answer.
--
floorPick :: forall t. FloorState -> Map FloorClass t -> Maybe (FloorClass, t)
floorPick st heads =
  case Map.toAscList heads of
       []       -> Nothing
       (h : hs) -> Just (snd (List.foldl' earlier (tag h) (map tag hs)))
  where
    tag (c, t) = (startTag st c, (c, t))
    earlier best@(s, _) cand@(s', _) = if s' < s then cand else best

-- | A bearer of the class was granted its batch: the grant started at the
-- class's start tag, which becomes the present unless a banked start lies
-- behind it, and the class finishes its bytes later.
floorGranted :: FloorClass -> Int -> FloorState -> FloorState
floorGranted c need st =
  let s = startTag st c
  in st { fsVirtual = max (fsVirtual st) s, fsFinish = Map.insert c (s + fromIntegral need) (fsFinish st) }
