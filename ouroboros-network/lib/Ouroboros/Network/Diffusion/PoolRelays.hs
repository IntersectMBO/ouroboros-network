{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Which addresses belong to a big-ledger pool, for the residual tier's
-- credit buckets: a thread that follows the ledger's pool list, resolves
-- every relay and keeps 'PoolAllowances' in step with it.
module Ouroboros.Network.Diffusion.PoolRelays
  ( PoolRelaysArgs (..)
  , TracePoolRelays (..)
  , poolRelaysThread
  , poolRelaysLookups
  , poolRelaysMaxRelays
  , poolRelaysMaxAddresses
  , poolRelaysMaxEntries
  , sockAddrWithoutPort
  ) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Exception (SomeAsyncException (..))
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Tracer (Tracer, traceWith)
import Data.Bits (shiftR)
import Data.List as List (foldl')
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Void (Void)
import Network.DNS qualified as DNS
import Network.Socket qualified as Socket

import Ouroboros.Network.Block (SlotNo)
import Ouroboros.Network.Diffusion.PoolAllowances
import Ouroboros.Network.PeerSelection.LedgerPeers
import Ouroboros.Network.PeerSelection.RootPeersDNS.DNSActions (DNSActions (..),
           DNSPeersKind (..), DNSorIOError (..), PeerActionsDNS (..),
           Resource (..))

data PoolRelaysArgs extraAPI ntnAddr resolver m = PoolRelaysArgs {
    prTracer        :: Tracer m TracePoolRelays,
    prConsensus     :: LedgerPeersConsensusInterface extraAPI m,
    prUseLedger     :: STM m UseLedgerPeers,
    prSnapshot      :: STM m (Maybe (LedgerPeerSnapshot BigLedgerPeers)),
    prSRVPrefix     :: SRVPrefix,
    prDNS           :: PeerActionsDNS ntnAddr resolver m,
    prAddressKey    :: ntnAddr -> ntnAddr,
    -- ^ the address as the index keys it: without its port, since a relay
    -- behind a NAT may connect from an ephemeral one
    prMaxRelays     :: Int,
    -- ^ a pool's relays that enter the index: of the first so many entries
    -- of its list, an SRV name among them standing for its targets, the
    -- first so many again after that expansion; 'poolRelaysMaxRelays'
    prMaxAddresses  :: Int,
    -- ^ addresses kept per name and record type, the smallest so many of
    -- an answer; 'poolRelaysMaxAddresses'
    prMaxEntries    :: Int,
    -- ^ addresses the index holds at most, filled in rounds across the
    -- pools; 'poolRelaysMaxEntries'
    prPollInterval  :: DiffTime,
    -- ^ how often the ledger list is read and its relays resolved
    prRetryInterval :: DiffTime
    -- ^ how soon after a poll that failed, that looked names up and got no
    -- answer at all, as at boot before DNS answers, or that had an empty
    -- list
  }

-- | Lookups in flight at once: a thousand names every hour, at a
-- trickle, on the thread's own workers, so the lookups the governor waits
-- for never queue behind them.
poolRelaysLookups :: Int
poolRelaysLookups = 2

-- | What one pool can put into the index, and what the index holds in all.
-- A DNS answer over TCP carries thousands of records, a pool's relay list
-- hundreds of entries, and the thread keeps what it learns across polls,
-- so without bounds one registration could fill a node's memory. On
-- mainnet (2026-11) no pool lists more than 16 relays, no name answers
-- more than 8 addresses of a type, and the big-ledger pools resolve to
-- under a thousand addresses in all.
poolRelaysMaxRelays, poolRelaysMaxAddresses, poolRelaysMaxEntries :: Int
poolRelaysMaxRelays    = 16
poolRelaysMaxAddresses = 8
poolRelaysMaxEntries   = 8192

data TracePoolRelays =
    PoolRelaysPolled Int Int Int Int Int Int
    -- ^ a poll through: pools in the list, buckets kept from the poll
    -- before, addresses indexed, names kept as last known because their
    -- lookup failed for the moment, relays, targets and addresses left out
    -- by the bounds per pool and per name, and addresses beyond the budget,
    -- left out of the index
  | PoolRelaysDisabled
    -- ^ ledger peers are off, so there are no buckets
  | PoolRelaysResolveFailed String
    -- ^ the resolver failed; what was published so far stands
  deriving (Eq, Show)

-- | What a poll's resolution counts.
data Polled = Polled {
    plIndexed  :: !Int,   -- ^ addresses the index holds
    plHeld     :: !Int,   -- ^ names kept as last known, their lookup failing for the moment
    plAsked    :: !Int,   -- ^ lookups made
    plAnswered :: !Int,   -- ^ lookups answered, a name error included
    plCut      :: !Int,   -- ^ relays, targets and addresses the bounds left out
    plUnplaced :: !Int    -- ^ addresses beyond the budget
  }

-- | The pool list and the stake maps the selection caches between reads.
data Followed = Followed {
    fPeerMap    :: !(Map AccPoolStake (PoolStake, NonEmpty RelayAccessPoint)),
    fBigPeerMap :: !(Map AccPoolStake (PoolStake, NonEmpty RelayAccessPoint)),
    fCachedSlot :: !(Maybe SlotNo)
  }

-- | What the thread last learned of each name: the targets of each SRV
-- name, and by record type the addresses of each name, kept across polls
-- so that a lookup failing for the moment costs nothing, cut to the bounds
-- as learnt, and pruned to the names the list has.
data Known = Known {
    knTargets :: !(Map DNS.Domain [(DNS.Domain, Socket.PortNumber)]),
    knIPs     :: !(Map (DNS.Domain, DNS.TYPE) (Set IP))
  }

-- | What each name reaches: the positions and ports of the relays named so,
-- and of the services whose targets name it.
type Refs = Map DNS.Domain [(Int, Socket.PortNumber)]

-- | A relay as the index takes it: a literal address, or a name, with its
-- port.
type Entry = Either (IP, Socket.PortNumber) (DNS.Domain, Socket.PortNumber)

-- | A pool's relays that enter the index: of the first @most@ entries of
-- its list in registration order, an SRV name among them standing for its
-- targets in priority order, the first @most@ again, each taking a slot;
-- and how many were left out, entries past the first @most@ and what the
-- expansion cut. The entries considered are bounded before any lookup, so
-- a list of hundreds of SRV names costs a pool at most @most@ lookups,
-- though an SRV name past the bound is never consulted even when the
-- ones before it expand to less than @most@.
relaysOf :: Int -> Map DNS.Domain [(DNS.Domain, Socket.PortNumber)]
         -> NonEmpty RelayAccessPoint -> ([Entry], Int)
relaysOf most targets rs =
  (take most entries, max 0 (length raw - most) + max 0 (length entries - most))
  where
    raw     = NonEmpty.toList rs
    entries = concatMap expand (take most raw)
    expand (RelayAccessAddress ip port) = [Left (ip, port)]
    expand (RelayAccessDomain d port)   = [Right (d, port)]
    expand (RelayAccessSRVDomain s)     = map Right (Map.findWithDefault [] s targets)

-- | A route's key: its round, the address's ordinal in its pool's address
-- list, and the pool's position.
type Key = (Int, Int)

-- | The index with its reasons: for each address its routes by key and how
-- many there are of each, a route being a pool's relay, a name and port
-- with one of the name's records or a literal address, at its ordinal in
-- the pool's address list; the counts let an answer change only the pools
-- its name reaches. The index is the positions of the first 'cBudget'
-- addresses by rank, an address ranked by its best key and then by
-- itself: filled in rounds, every pool's first address before any pool's
-- second and the larger pool first within a round, so a pool resolving to
-- many addresses cannot crowd out a smaller one, and the index is the
-- same whatever order the answers came in.
data Contributions ntnAddr = Contributions {
    cRoutes :: !(Map ntnAddr (Map Key Int)),
    cRank   :: !(Set (Key, ntnAddr)),
    cBudget :: !Int
  }

emptyContributions :: Int -> Contributions ntnAddr
emptyContributions = Contributions Map.empty Set.empty

addRoute :: Ord ntnAddr => (ntnAddr, Key) -> Contributions ntnAddr -> Contributions ntnAddr
addRoute (a, p) c@Contributions { cRoutes = routes, cRank = rank } =
  case Map.lookup a routes of
       Just ps ->
         let q = fst (Map.findMin ps)
         in c { cRoutes = Map.insert a (Map.insertWith (+) p 1 ps) routes,
                cRank   = if p < q then Set.insert (p, a) (Set.delete (q, a) rank) else rank }
       Nothing ->
         c { cRoutes = Map.insert a (Map.singleton p 1) routes, cRank = Set.insert (p, a) rank }

dropRoute :: Ord ntnAddr => (ntnAddr, Key) -> Contributions ntnAddr -> Contributions ntnAddr
dropRoute (a, p) c@Contributions { cRoutes = routes, cRank = rank } =
  case Map.lookup a routes of
       Nothing -> c
       Just ps ->
         let q   = fst (Map.findMin ps)
             ps' = Map.update (\n -> if n <= 1 then Nothing else Just (n - 1)) p ps
         in if Map.null ps'
               then c { cRoutes = Map.delete a routes, cRank = Set.delete (q, a) rank }
               else let q' = fst (Map.findMin ps')
                    in c { cRoutes = Map.insert a ps' routes,
                           cRank   = if q' == q then rank
                                                else Set.insert (q', a) (Set.delete (q, a) rank) }

addRoutes, dropRoutes :: Ord ntnAddr => [(ntnAddr, Key)] -> Contributions ntnAddr -> Contributions ntnAddr
addRoutes rs c  = List.foldl' (flip addRoute) c rs
dropRoutes rs c = List.foldl' (flip dropRoute) c rs

-- | The addresses the index holds: the first 'cBudget' by rank.
published :: Ord ntnAddr => Contributions ntnAddr -> Set ntnAddr
published Contributions { cRank, cBudget } = Set.fromList (map snd (Set.toList (Set.take cBudget cRank)))

indexFrom :: Ord ntnAddr => Contributions ntnAddr -> Map ntnAddr [Int]
indexFrom c = Map.map positions (Map.restrictKeys (cRoutes c) (published c))

-- | The positions of an address's routes, each once.
positions :: Map Key Int -> [Int]
positions = Set.toAscList . Set.fromList . map snd . Map.keys

-- | An address's entry: its positions when the index holds it, else none.
entryOf :: Ord ntnAddr => Contributions ntnAddr -> ntnAddr -> [Int]
entryOf Contributions { cRoutes, cRank, cBudget } a =
  case Map.lookup a cRoutes of
       Just ps | Just i <- Set.lookupIndex (fst (Map.findMin ps), a) cRank, i < cBudget -> positions ps
       _ -> []

-- | The addresses that may have crossed the budget's edge between two
-- states, besides those the change touched: an untouched address moves at
-- most @t@ places in the rank, @t@ the rank entries the change could have
-- added, removed or moved, so only the @t@ ranks either side of the edge,
-- in either state, can have crossed; none while the budget does not bind.
-- Each is re-read with 'entryOf', so naming more than crossed costs
-- nothing but the reads.
crossed :: Ord ntnAddr => Int -> Contributions ntnAddr -> Contributions ntnAddr -> Set ntnAddr
crossed t before after
  | Set.size (cRank before) <= cBudget before && Set.size (cRank after) <= cBudget after = Set.empty
  | otherwise = Set.fromList (edge before ++ edge after)
  where
    edge Contributions { cRank, cBudget } =
      map snd (Set.toList (Set.take (2 * t) (Set.drop (max 0 (cBudget - t)) cRank)))

-- | Follow the big-ledger pools: on every poll take the same selection the
-- ledger peers thread samples from, the ledger when young enough and the
-- snapshot when too old, install it, and resolve every relay in two stages,
-- each SRV name to its targets and then every name, the relays' own and the
-- targets, by record type. The second stage publishes after every answer,
-- so no name waits for another. An answer replaces what was known of a
-- name, a name that does not exist is forgotten, and any other failure
-- keeps what was known. The index is bounded: a pool's first
-- 'prMaxRelays' relays, an SRV name standing for its targets, the
-- 'prMaxAddresses' smallest addresses of a name per record type, and
-- 'prMaxEntries' addresses in all, filled in rounds: every pool's first
-- address before any pool's second, the larger pool first within a round,
-- so no pool's registration can crowd another out. A pool keeps
-- its bucket from poll to poll by its
-- relay list, whatever its stake or position; a pool new to the list
-- starts empty, and one that left loses its bucket. With ledger peers
-- disabled there are no buckets at all. A poll that failed, that looked
-- names up and got no answer at all, or that had an empty list, is followed
-- by the next after the retry interval rather than the poll interval, and a
-- change of the ledger peers setting ends the wait between polls.
poolRelaysThread :: forall extraAPI ntnAddr resolver m.
                    ( MonadAsync m
                    , MonadCatch m
                    , MonadTimer m
                    , Ord ntnAddr
                    )
                 => PoolRelaysArgs extraAPI ntnAddr resolver m
                 -> PoolAllowances m ntnAddr
                 -> m Void
poolRelaysThread PoolRelaysArgs { .. } allowances =
    go (Followed Map.empty Map.empty Nothing) False (Known Map.empty Map.empty) (Known Map.empty Map.empty)
  where
    -- @cleared@ is whether the buckets were dropped for disabled ledger
    -- peers already; @settled@ is what was known as the last poll to run
    -- its course ended, which bounds what a poll ended early keeps. All
    -- are forced on entry: left lazy, a failed poll's next state would
    -- hold its maps until a poll succeeds.
    go :: Followed -> Bool -> Known -> Known -> m Void
    go !followed !cleared !known !settled = do
      useLedger <- atomically prUseLedger
      (followed', cleared', known', settled', wait_m) <-
        case useLedger of
             DontUseLedgerPeers -> do
               unless cleared $ do
                 _ <- atomically $ rebuild allowances [] Map.empty
                 traceWith prTracer PoolRelaysDisabled
               return (followed, True, known, settled, Just prPollInterval)

             UseLedgerPeers useLedgerAfter -> do
               (ledgerWithOrigin, ledgerPeers, peerSnapshot) <- atomically $
                 (,,) <$> lpGetLatestSlot prConsensus
                      <*> getLedgerPeers prSRVPrefix prConsensus useLedgerAfter
                      <*> prSnapshot
               let (peerMap, bigPeerMap, cachedSlot) =
                     stakeMapWithSlotOverSource StakeMapOverSource {
                         ledgerWithOrigin,
                         ledgerPeers,
                         peerSnapshot,
                         cachedSlot = fCachedSlot followed,
                         peerMap    = fPeerMap followed,
                         bigPeerMap = fBigPeerMap followed,
                         useLedgerAfter,
                         srvPrefix  = prSRVPrefix
                       }
                   followedNow = Followed peerMap bigPeerMap cachedSlot
                   pools       = Map.elems bigPeerMap
               -- the poll is the setting's it began with: once a
               -- transaction of its own has seen the setting be another
               -- the poll writes nothing more and starts no lookup,
               -- whatever the setting is afterwards
               endedVar <- newTVarIO False
               let live = do
                     ended <- readTVar endedVar
                     if ended
                        then return False
                        else do
                          setting <- prUseLedger
                          if setting == useLedger
                             then return True
                             else False <$ writeTVar endedVar True
               -- what is known serves at once; a pool new to the list
               -- starts empty
               kept <- atomically $ do
                 ok <- live
                 if ok then rebuild allowances (map snd pools) (indexOf pools known)
                       else return 0
               knownVar <- newTVarIO known
               -- a change of the setting ends the poll: its lookups are
               -- cancelled, and have ended, before the setting is read
               -- again. Ledger peers disabled, the buckets go in the
               -- transaction that sees it
               r <- race (atomically $ do
                            live >>= check . not
                            setting <- prUseLedger
                            when (setting == DontUseLedgerPeers) $
                              void $ rebuild allowances [] Map.empty)
                         (try $ resolvePools live pools knownVar)
               (knownNow, settledNow, wait_m) <- case r of
                 Left () -> do
                   -- what the poll knew or learned is kept for the names
                   -- of its list and those known as the last poll to run
                   -- its course ended: nothing is forgotten for a list
                   -- whose names the poll did not get to, and polls ended
                   -- one after another keep no more than two lists' names.
                   -- The next poll follows at once, whatever the setting
                   -- is by now
                   kn <- readTVarIO knownVar
                   return (retain settled pools kn, settled, Nothing)
                 Right (Left e)
                        | Just (SomeAsyncException _) <- fromException e -> throwIO e
                        | otherwise -> do
                            traceWith prTracer (PoolRelaysResolveFailed (show e))
                            -- what the poll learned before the failure is
                            -- kept, as the index already shows it
                            kn <- readTVarIO knownVar
                            let kn' = prune pools kn
                            return (kn', kn', Just prRetryInterval)
                 Right (Right (knownNow, Polled { plIndexed, plHeld, plAsked, plAnswered, plCut, plUnplaced })) -> do
                   traceWith prTracer (PoolRelaysPolled (length pools) kept plIndexed plHeld plCut plUnplaced)
                   -- lookups made and none answered: DNS not answering, as
                   -- at boot, whatever literal addresses the list indexed.
                   -- A name kept as last known among others that answered
                   -- is the ordinary case. An empty list, before the ledger
                   -- or a snapshot names a pool, looks nothing up and is
                   -- polled again soon as well
                   return ( knownNow, knownNow
                          , Just (if null pools || (plAsked > 0 && plAnswered == 0)
                                     then prRetryInterval else prPollInterval) )
               return (followedNow, False, knownNow, settledNow, wait_m)

      -- the wait to the next poll, ended early by a change of the setting:
      -- the timer and the setting read in one transaction; the timer goes
      -- with the wait, however it ends
      forM_ wait_m $ \delay ->
        bracket (registerDelayCancellable delay) snd $ \(readTimer, _) ->
          atomically $ (readTimer >>= check . (/= TimeoutPending))
              `orElse` (prUseLedger >>= check . (/= useLedger))
      go followed' cleared' known' settled'

    -- resolve the list's names in two stages, each answer learnt into
    -- @knownVar@ as it comes, publishing after every answer of the second;
    -- what is known afterwards, pruned to the list, and the poll's counts
    resolvePools :: STM m Bool -> [(PoolStake, NonEmpty RelayAccessPoint)] -> StrictTVar m Known
                 -> m (Known, Polled)
    resolvePools live pools knownVar = do
      heldVar     <- newTVarIO (0 :: Int)
      askedVar    <- newTVarIO (0 :: Int)
      answeredVar <- newTVarIO (0 :: Int)
      cutVar      <- newTVarIO (0 :: Int)
      let count r = do modifyTVar askedVar (+ 1)
                       when (answered r) $ modifyTVar answeredVar (+ 1)
      withResolver $ \resolver ->
        lookups live
                [ do r <- dnsLookupSRV acts DNSPoolRelay d conf resolver
                     atomically $ do
                       count r
                       kn <- readTVar knownVar
                       -- the targets cut to what a pool can hold
                       let (targets, held) = learn d (take prMaxRelays <$> r) (knTargets kn)
                       writeTVar knownVar kn { knTargets = targets }
                       when held $ modifyTVar heldVar (+ 1)
                       modifyTVar cutVar (+ either (const 0) (\ts -> max 0 (length ts - prMaxRelays)) r)
                | d <- Set.toList (srvNamesOf pools) ]
      -- the targets are settled, so what each name reaches is fixed for
      -- the second stage; the index is kept as contributions, published
      -- as it stands and then patched where an answer changes it
      kn1 <- readTVarIO knownVar
      let (entries, cutRelays) = entriesOf pools (knTargets kn1)
          refs                 = refsOf entries
          byPool               = poolEntries entries
          contrib0             = contributionsOf entries (knIPs kn1)
      contribVar <- newTVarIO contrib0
      turnVar    <- newTVarIO False
      let inTurn :: m a -> m a
          inTurn = bracket_ (atomically $ readTVar turnVar >>= check . not >> writeTVar turnVar True)
                            (atomically $ writeTVar turnVar False)
      atomically $ do
        modifyTVar cutVar (+ cutRelays)
        ok <- live
        when ok $ reindex allowances (indexFrom contrib0)
      -- the names in the order of the pools they reach, the largest first,
      -- so that under a binding budget theirs are the lookups made first
      withResolver $ \resolver ->
        lookups live
                [ do rs <- dnsLookupIPs acts DNSPoolRelay d conf resolver
                     -- one answer at a time: what it changes is worked out
                     -- from what the workers alone write, outside the
                     -- transaction that publishes it, which then cannot
                     -- be run again for the other worker's answer
                     inTurn $ do
                       kn      <- readTVarIO knownVar
                       contrib <- readTVarIO contribVar
                       -- a name error is the name's, not the record
                       -- type's: with one, a type that failed otherwise
                       -- keeps nothing either
                       let gone = or [ definitive e | (_, Left e) <- rs ]
                           -- an answer cut to the smallest addresses a name
                           -- may hold per type
                           step (m, n, o) (ty, r) =
                             let full       = Set.fromList . map fst <$> r
                                 (m', kept)
                                   | gone, Left _ <- r = (Map.delete (d, ty) m, False)
                                   | otherwise = learn (d, ty) (Set.take prMaxAddresses <$> full) m
                                 cut        = either (const 0) (\s -> max 0 (Set.size s - prMaxAddresses)) full
                             in (m', if kept then n + 1 else n, o + cut)
                           (ips, held, over) = List.foldl' step (knIPs kn, 0, 0) rs
                           -- every pool the name reaches, since an answer
                           -- moves the ordinals of the pool's later addresses
                           reached = Set.toList (Set.fromList (map fst (Map.findWithDefault [] d refs)))
                           routes is = concat [ routesOf p (Map.findWithDefault [] p byPool) is | p <- reached ]
                           before = routes (knIPs kn)
                           after  = routes ips
                           -- the name's addresses as they were: an answer
                           -- that repeats them, or a failure that keeps
                           -- them, moves no route, and the index is left
                           -- alone
                           same = and [ Map.lookup (d, ty) ips == Map.lookup (d, ty) (knIPs kn)
                                      | (ty, _) <- rs ]
                           contrib' = addRoutes after (dropRoutes before contrib)
                           -- the entries of what the answer touched, and of
                           -- what crossed the budget's edge either way: each
                           -- route dropped or added moves one rank entry at most
                           touched = Set.fromList (map fst (before ++ after))
                           patch
                             | same      = []
                             | otherwise =
                                 [ (a, entryOf contrib' a)
                                 | a <- Set.toList (touched `Set.union` crossed (length before + length after) contrib contrib') ]
                           !_ = List.foldl' (\() (a, e) -> a `seq` e `seq` ()) () patch
                       atomically $ do
                         mapM_ (count . snd) rs
                         writeTVar knownVar kn { knIPs = ips }
                         modifyTVar heldVar (+ held)
                         modifyTVar cutVar (+ over)
                         ok <- live
                         when (ok && not same) $ do
                           writeTVar contribVar contrib'
                           patchIndex allowances patch
                | d <- byPosition refs ]
      known   <- prune pools <$> readTVarIO knownVar
      contrib <- readTVarIO contribVar
      held    <- readTVarIO heldVar
      asked   <- readTVarIO askedVar
      got     <- readTVarIO answeredVar
      cut     <- readTVarIO cutVar
      let indexed = min (cBudget contrib) (Map.size (cRoutes contrib))
      return (known, Polled { plIndexed = indexed, plHeld = held, plAsked = asked, plAnswered = got,
                              plCut = cut, plUnplaced = Map.size (cRoutes contrib) - indexed })

    acts = paDnsActions prDNS
    conf = DNS.defaultResolvConf

    -- a lookup's outcome applied to what is known under a key: an answer
    -- replaces, a name that does not exist is forgotten, and any other
    -- failure keeps what was known, which is the True
    learn :: Ord k => k -> Either DNS.DNSError v -> Map k v -> (Map k v, Bool)
    learn k (Right v) m = (Map.insert k v m, False)
    learn k (Left e)  m
      | definitive e = (Map.delete k m, False)
      | otherwise    = (m, Map.member k m)

    definitive :: DNS.DNSError -> Bool
    definitive DNS.NameError     = True
    definitive DNS.IllegalDomain = True
    definitive _                 = False

    -- whether DNS answered a lookup: records, or a definitive error
    answered :: Either DNS.DNSError v -> Bool
    answered (Right _) = True
    answered (Left e)  = definitive e

    -- the resolver for a stage; its failure is the stage's
    withResolver :: (resolver -> m a) -> m a
    withResolver k = do
      rr <- dnsResolverResource acts conf
      (er, _) <- withResource rr
      case er of
           Left (DNSError e) -> throwIO e
           Left (IOError e)  -> throwIO e
           Right resolver    -> k resolver

    -- the lookups in turn on 'poolRelaysLookups' workers, none taken once
    -- the poll is not @live@, when it goes no further either: it waits
    -- there to be ended. One that throws ends them all
    lookups :: STM m Bool -> [m ()] -> m ()
    lookups live jobs = do
      queue <- newTVarIO jobs
      let worker = do
            next <- atomically $ do
              ok <- live
              if ok then stateTVar queue $ \case
                           []     -> (Nothing, [])
                           j : js -> (Just j, js)
                    else return Nothing
            case next of
                 Nothing -> return ()
                 Just j  -> j >> worker
      replicateConcurrently_ poolRelaysLookups worker
      atomically $ live >>= check

    -- the SRV names to look up: among a pool's first 'prMaxRelays' entries,
    -- the only ones 'relaysOf' expands
    srvNamesOf :: [(PoolStake, NonEmpty RelayAccessPoint)] -> Set DNS.Domain
    srvNamesOf pools = Set.fromList [ d | (_, rs) <- pools
                                        , RelayAccessSRVDomain d <- take prMaxRelays (NonEmpty.toList rs) ]

    -- every pool's entries with its position, the bounds per pool applied,
    -- and how many relays and targets they left out
    entriesOf :: [(PoolStake, NonEmpty RelayAccessPoint)]
              -> Map DNS.Domain [(DNS.Domain, Socket.PortNumber)] -> ([(Int, Entry)], Int)
    entriesOf pools targets =
      ( [ (position, e) | (position, (es, _)) <- perPool, e <- es ]
      , sum [ n | (_, (_, n)) <- perPool ] )
      where
        perPool = [ (position, relaysOf prMaxRelays targets rs)
                  | (position, (_, rs)) <- zip [0 ..] pools ]

    -- the names to look up: the relays' own and the targets of its SRV
    -- names, within the bounds
    namesOf :: [(PoolStake, NonEmpty RelayAccessPoint)]
            -> Map DNS.Domain [(DNS.Domain, Socket.PortNumber)] -> Set DNS.Domain
    namesOf pools targets =
      Set.fromList [ d | (_, Right (d, _)) <- fst (entriesOf pools targets) ]

    -- forget the names the list no longer has
    prune :: [(PoolStake, NonEmpty RelayAccessPoint)] -> Known -> Known
    prune pools Known { knTargets, knIPs } =
      let targets = Map.restrictKeys knTargets (srvNamesOf pools)
          names   = namesOf pools targets
      in Known targets (Map.filterWithKey (\(d, _) _ -> Set.member d names) knIPs)

    -- of what a poll ended early knows, the names its list has and those
    -- of @settled@
    retain :: Known -> [(PoolStake, NonEmpty RelayAccessPoint)] -> Known -> Known
    retain Known { knTargets = settledTargets, knIPs = settledIPs } pools Known { knTargets, knIPs } =
      let targets = Map.restrictKeys knTargets
                      (srvNamesOf pools `Set.union` Map.keysSet settledTargets)
          names   = namesOf pools targets `Set.union` Set.map fst (Map.keysSet settledIPs)
      in Known targets (Map.filterWithKey (\(d, _) _ -> Set.member d names) knIPs)

    -- what each name reaches, from the entries
    refsOf :: [(Int, Entry)] -> Refs
    refsOf entries =
      Map.fromListWith (++) [ (d, [(position, port)]) | (position, Right (d, port)) <- entries ]

    -- the names by the lowest position they reach
    byPosition :: Refs -> [DNS.Domain]
    byPosition refs =
      map snd (Set.toAscList (Set.fromList [ (minimum (map fst ps), d) | (d, ps) <- Map.toList refs ]))

    -- each pool's entries in order, by position
    poolEntries :: [(Int, Entry)] -> Map Int [Entry]
    poolEntries entries = Map.fromListWith (flip (++)) [ (p, [e]) | (p, e) <- entries ]

    -- a pool's routes: its address list, each entry's addresses in entry
    -- order, a name's by record type and then in order, an address without
    -- its port keyed by its ordinal in the list and the pool's position
    routesOf :: Int -> [Entry] -> Map (DNS.Domain, DNS.TYPE) (Set IP) -> [(ntnAddr, Key)]
    routesOf position es ips =
      [ (a, (ordinal, position)) | (ordinal, a) <- zip [0 ..] (concatMap addresses es) ]
      where
        addresses (Left (ip, port))  = [prAddressKey (paToPeerAddr prDNS ip port)]
        addresses (Right (d, port)) =
          [ prAddressKey (paToPeerAddr prDNS ip port)
          | ty <- [DNS.A, DNS.AAAA]
          , ip <- Set.toList (Map.findWithDefault Set.empty (d, ty) ips) ]

    -- the whole index as contributions: every pool's routes from what is
    -- known of its names
    contributionsOf :: [(Int, Entry)] -> Map (DNS.Domain, DNS.TYPE) (Set IP) -> Contributions ntnAddr
    contributionsOf entries ips =
      addRoutes (concat [ routesOf p es ips | (p, es) <- Map.toList (poolEntries entries) ])
                (emptyContributions prMaxEntries)

    -- the index from what is known: each address, without its port, to the
    -- positions of the pools it belongs to
    indexOf :: [(PoolStake, NonEmpty RelayAccessPoint)] -> Known -> Map ntnAddr [Int]
    indexOf pools Known { knTargets, knIPs } =
      indexFrom (contributionsOf (fst (entriesOf pools knTargets)) knIPs)

-- | A socket address as the index keys it: its port removed, since a relay
-- behind a NAT may connect from an ephemeral port, an IPv4 address a
-- dual-stack socket presents as IPv4-mapped IPv6 (::ffff:a.b.c.d) as the
-- IPv4 address, the form an A record resolves to, and an IPv6 address
-- without the flow label and scope an accepting socket may carry, which
-- a resolved address never has.
sockAddrWithoutPort :: Socket.SockAddr -> Socket.SockAddr
sockAddrWithoutPort (Socket.SockAddrInet  _ h)      = Socket.SockAddrInet  0 h
sockAddrWithoutPort (Socket.SockAddrInet6 _ _ (0, 0, 0xffff, h) _) =
  Socket.SockAddrInet 0 (Socket.tupleToHostAddress
                           ( fromIntegral (h `shiftR` 24), fromIntegral (h `shiftR` 16)
                           , fromIntegral (h `shiftR` 8),  fromIntegral h ))
sockAddrWithoutPort (Socket.SockAddrInet6 _ _ h _)  = Socket.SockAddrInet6 0 0 h 0
sockAddrWithoutPort addr                            = addr
