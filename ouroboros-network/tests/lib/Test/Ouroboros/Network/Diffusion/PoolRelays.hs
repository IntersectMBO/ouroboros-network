{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Test.Ouroboros.Network.Diffusion.PoolRelays (tests) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (forM, forM_, when)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadTest (exploreRaces)
import Control.Monad.Class.MonadThrow (MonadCatch, bracket_, onException,
           throwIO)
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim
import Control.Tracer (Tracer (..), emit, nullTracer)
import Data.ByteString.Char8 qualified as BSC
import Data.IntMap.Strict qualified as IntMap
import Data.IP qualified as IP
import Data.List (elemIndex, mapAccumL, nub, sortOn, zip4)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Ratio ((%))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word16)
import Network.DNS qualified as DNS
import Network.Socket (PortNumber, SockAddr (..))

import Ouroboros.Network.Block (SlotNo (..))
import Ouroboros.Network.Diffusion.PoolAllowances
import Ouroboros.Network.Diffusion.PoolRelays
import Ouroboros.Network.PeerSelection.LedgerPeers
import Ouroboros.Network.PeerSelection.RootPeersDNS (DNSActions (..),
           DNSLookupType (..), PeerActionsDNS (..))
import Ouroboros.Network.Point (WithOrigin (..))

import Test.Ouroboros.Network.Data.Script (initScript', singletonScript)
import Test.Ouroboros.Network.PeerSelection.RootPeersDNS (DNSLookupDelay (..),
           DNSTimeout (..), MockDNSMap, mockDNSActions)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup "Ouroboros.Network.Diffusion.PoolRelays"
    [ testProperty "the index follows the ledger and what was last known; a pool keeps its bucket by its relays" prop_follows
    , testProperty "a slow name delays no other"  prop_slow_name
    , testProperty "an answer replaces its name's addresses as it comes" prop_answer_replaces
    , testProperty "a name error under one record type forgets the name's other type too, unless that one answered" prop_name_error_forgets_name
    , testProperty "a setting change ends the wait; a poll nothing answered, or an empty list, is retried" prop_wakes_and_retries
    , testProperty "ledger peers turned off ends the poll: no lookup after, the index empty" prop_off_ends_poll
    , testProperty "ledger peers turned off and on in a poll: the next poll at once, no entry without a bucket" prop_off_and_on
    , testProperty "polls ended one after another keep the names of the last and of the last to run its course" prop_ended_polls_bounded
    , testProperty "ledger peers turned off as a poll's transactions run, schedules explored: nothing written but empty after" (prop_off_races 100)
    , testProperty "an answer that repeats its name's addresses leaves the index unwritten" prop_same_answer_no_write
    , testProperty "an IPv4-mapped address keys as the IPv4 address" prop_key_unmaps
    , testProperty "what a poll learns before a lookup throws stays learnt" prop_answers_outlive_a_throw
    , testProperty "the bounds: a pool's first relays, a name's smallest addresses, entries in rounds" prop_caps
    , testProperty "the index never holds more than the budget" prop_index_bounded
    , testProperty "no pool's addresses crowd another pool out of the index" prop_rounds_keep_every_pool
    ]

-- | A relay as a pool registers it: one of six names, or a literal address,
-- each on one of two ports, or one of three service names whose SRV answer
-- the phase gives.
data Relay = Named Int PortNumber | Literal IP.IPv4 PortNumber | Service Int
  deriving (Show, Eq)

-- | One SRV target: one of the six names, whose A records the phase has or
-- not, or the "." marker that is never resolved; at a priority and a weight,
-- on a port.
data Target = Target {
    tName     :: Maybe Int,
    tPriority :: Word16,
    tWeight   :: Word16,
    tPort     :: PortNumber
  }
  deriving (Show, Eq)

-- | One stretch of the run: the pools with their weights, or ledger peers
-- off; the A records DNS has for each name and the SRV records it has for
-- each service name (absent: a name error); the names and services whose
-- lookups fail for the moment, with a timeout; and the names of which one
-- record type's lookup does.
data Phase = Phase {
    phPools         :: Maybe [(Int, NonEmpty Relay)],
    phDns           :: Map Int [IP.IPv4],   -- ^ A under n, AAAA under -n ('ipOf')
    phSrv           :: Map Int [Target],
    phTransient     :: Set Int,
    phSrvTransient  :: Set Int,
    phTypeTransient :: Set Int             -- ^ one record type of a name, keyed as 'phDns'
  }
  deriving Show

newtype Schedule = Schedule [Phase]
  deriving Show

testSRVPrefix :: SRVPrefix
testSRVPrefix = "_cardano._tcp"

domainName :: Int -> DNS.Domain
domainName i = BSC.pack ("test" ++ show i)

-- | A service name as the ledger carries it, and as the thread looks it up.
serviceName, srvDomain :: Int -> DNS.Domain
serviceName i = BSC.pack ("svc" ++ show i)
srvDomain i   = testSRVPrefix <> "." <> serviceName i

genIPv4 :: Gen IP.IPv4
genIPv4 = IP.toIPv4 <$> vectorOf 4 (choose (1, 254))

genRelay :: Gen Relay
genRelay = frequency
  [ (3, Named   <$> choose (1, 6) <*> elements [3001, 3002])
  , (1, Literal <$> genIPv4       <*> elements [3001, 3002])
  , (2, Service <$> choose (1, 3)) ]

genTarget :: Gen Target
genTarget = Target <$> frequency [ (8, Just <$> choose (1, 6)), (1, pure Nothing) ]
                   <*> elements [0, 1]
                   <*> elements [1, 2]
                   <*> elements [3001, 3002]

genSubset :: [Int] -> Gen (Set Int)
genSubset xs = Set.fromList . concat <$> forM xs (\x -> frequency [ (5, pure []), (1, pure [x]) ])

genPhase :: Gen Phase
genPhase = do
  disabled <- frequency [ (1, pure True), (6, pure False) ]
  n        <- choose (0, 8)
  pools    <- vectorOf n $ (,) <$> choose (1, 100) <*> (do k  <- choose (1, 3)
                                                           rs <- vectorOf k genRelay
                                                           return (NonEmpty.fromList rs))
  dns      <- fmap (Map.fromList . concat) $ forM [1 .. 6] $ \i -> do
                present <- frequency [ (5, pure True), (1, pure False) ]
                ips     <- choose (1, 2) >>= \k -> vectorOf k genIPv4
                six     <- frequency [ (2, pure []), (1, choose (1, 2) >>= \k -> vectorOf k genIPv4) ]
                return ([ (i, ips) | present ] ++ [ (negate i, six) | not (null six) ])
  srv      <- fmap (Map.fromList . concat) $ forM [1 .. 3] $ \i -> do
                present <- frequency [ (5, pure True), (1, pure False) ]
                targets <- choose (1, 3) >>= \k -> vectorOf k genTarget
                return [ (i, targets) | present ]
  transient    <- genSubset [1 .. 6]
  srvTransient <- genSubset [1 .. 3]
  typeTransient <- genSubset (concat [ [i, negate i] | i <- [1 .. 6] ])
  return Phase { phPools = if disabled then Nothing else Just pools, phDns = dns, phSrv = srv,
                 phTransient = transient, phSrvTransient = srvTransient,
                 phTypeTransient = typeTransient }

-- | Phases in sequence: some keep the previous phase's pools and change only
-- DNS; some keep the number of pools and change their stake and relays; and
-- some keep the pools' relays and change their stakes, dropping a pool
-- maybe, so a bucket moving with its pool is exercised.
instance Arbitrary Schedule where
  arbitrary = do
    n  <- choose (1, 4)
    p0 <- genPhase
    Schedule . reverse <$> go (n - 1) [p0]
    where
      go :: Int -> [Phase] -> Gen [Phase]
      go 0 acc = return acc
      go k acc@(prev : _) = do
        next <- frequency
          [ (2, genPhase)
          , (1, do fresh <- genPhase
                   return prev { phDns = phDns fresh, phSrv = phSrv fresh,
                                 phTransient = phTransient fresh, phSrvTransient = phSrvTransient fresh,
                                 phTypeTransient = phTypeTransient fresh })
          , (1, case phPools prev of
                     Just ps@(_ : _) -> do
                       fresh <- genPhase
                       ps'   <- forM ps $ \_ -> (,) <$> choose (1, 100)
                                                     <*> (NonEmpty.fromList <$> (choose (1, 3) >>= \nr -> vectorOf nr genRelay))
                       return fresh { phPools = Just ps' }
                     _ -> genPhase)
          , (1, case phPools prev of
                     Just ps@(_ : _) -> do
                       fresh <- genPhase
                       ps'   <- forM ps $ \(_, rs) -> (,) <$> choose (1, 100) <*> pure rs
                       kept  <- frequency
                                  [ (2, pure ps')
                                  , (1, (\i -> take i ps' ++ drop (i + 1) ps') <$> choose (0, length ps' - 1)) ]
                       return fresh { phPools = Just kept }
                     _ -> genPhase) ]
        go (k - 1) (next : acc)
      go _ [] = return []
  shrink (Schedule phases) =
       [ Schedule ps | ps <- shrinkList shrinkPhase phases, not (null ps) ]

instance Arbitrary Phase where
  arbitrary = genPhase
  shrink    = shrinkPhase

shrinkPhase :: Phase -> [Phase]
shrinkPhase ph@Phase { phPools = Just pools } =
     [ ph { phPools = Just ps } | ps <- shrinkList (const []) pools ]
  ++ shrinkRecords ph
shrinkPhase ph = shrinkRecords ph

shrinkRecords :: Phase -> [Phase]
shrinkRecords ph@Phase { phDns, phSrv, phTransient, phSrvTransient, phTypeTransient } =
     [ ph { phDns = Map.fromList d } | d <- shrinkList (const []) (Map.toList phDns) ]
  ++ [ ph { phSrv = Map.fromList s } | s <- shrinkList shrinkTargets (Map.toList phSrv) ]
  ++ [ ph { phTransient = Set.fromList t } | t <- shrinkList (const []) (Set.toList phTransient) ]
  ++ [ ph { phSrvTransient = Set.fromList t } | t <- shrinkList (const []) (Set.toList phSrvTransient) ]
  ++ [ ph { phTypeTransient = Set.fromList t } | t <- shrinkList (const []) (Set.toList phTypeTransient) ]
  where
    shrinkTargets (i, ts) = [ (i, ts') | ts' <- shrinkList (const []) ts ]

toLedger :: [(Int, NonEmpty Relay)] -> [(PoolStake, NonEmpty LedgerRelayAccessPoint)]
toLedger pools =
    [ (PoolStake (fromIntegral w % weight), fmap relay rs) | (w, rs) <- pools ]
  where
    weight = fromIntegral (max 1 (sum (map fst pools))) :: Integer
    relay (Named i port)    = LedgerRelayAccessDomain (domainName i) port
    relay (Literal ip port) = LedgerRelayAccessAddress (IP.IPv4 ip) port
    relay (Service i)       = LedgerRelayAccessSRVDomain (serviceName i)

-- | A name's records under a key of 'phDns': its A records under the name's
-- number, its AAAA records under the number negated, an IPv4 address
-- a.b.c.d there standing for 2001:db8::a.b.c.d.
ipOf :: Int -> IP.IPv4 -> IP.IP
ipOf k ip
  | k > 0     = IP.IPv4 ip
  | otherwise = IP.IPv6 (IP.toIPv6 ([0x2001, 0xdb8, 0, 0, 0, 0] ++ halves (IP.fromIPv4 ip)))
  where
    halves [a, b, c, d] = [a * 256 + b, c * 256 + d]
    halves _            = error "four octets"

toDns :: Map Int [IP.IPv4] -> Map Int [Target] -> MockDNSMap
toDns dns srv = Map.fromList $
     [ ((domainName (abs i), if i > 0 then DNS.A else DNS.AAAA), Left [ (ipOf i ip, 300) | ip <- ips ])
     | (i, ips) <- Map.toList dns ]
  ++ [ ((srvDomain i, DNS.SRV), Right [ (maybe "." domainName tName, tPriority, tWeight, tPort)
                                      | Target { tName, tPriority, tWeight, tPort } <- targets ])
     | (i, targets) <- Map.toList srv ]

-- | The big-ledger prefix as the thread must see it: positions in
-- descending stake, every relay resolved, ports stripped.
expectedBig :: Phase -> Map AccPoolStake (PoolStake, NonEmpty RelayAccessPoint)
expectedBig Phase { phPools = Nothing }    = Map.empty
expectedBig Phase { phPools = Just pools } =
  accBigPoolStakeMap [ (s, fmap (prefixLedgerRelayAccessPoint testSRVPrefix) rs)
                     | (s, rs) <- toLedger pools ]

-- | The services and the names the phase's big-ledger pools register: the
-- thread sees the prefix, not every pool; and only the services among a
-- pool's first 'cRelays' relays, the only ones it looks up.
services :: Caps -> Phase -> Set Int
services Caps { cRelays } ph =
  Set.fromList [ i | (_, rs) <- Map.elems (expectedBig ph)
                   , RelayAccessSRVDomain d <- take cRelays (NonEmpty.toList rs)
                   , i <- [1 .. 3], srvDomain i == d ]

names :: Phase -> Set Int
names ph = Set.fromList [ i | RelayAccessDomain d _ <- bigRelays ph, i <- [1 .. 6], domainName i == d ]

bigRelays :: Phase -> [RelayAccessPoint]
bigRelays = concatMap (NonEmpty.toList . snd) . Map.elems . expectedBig

-- | What the thread knows: each service's targets and each name's
-- addresses, as last answered.
data Memory = Memory {
    memTargets :: Map Int [Target],
    memAddrs   :: Map Int [IP.IP]    -- ^ keyed as 'phDns'
  }
  deriving Show

-- | A lookup's outcome applied to what is known under a key: an answer
-- replaces, a name error forgets, a transient failure keeps.
learn :: Ord k => Set k -> Map k v -> k -> Map k v -> Map k v
learn transient answers k m
  | Set.member k transient = m
  | otherwise = case Map.lookup k answers of
                     Just v  -> Map.insert k v m
                     Nothing -> Map.delete k m

-- | The bounds, as the thread's arguments carry them.
data Caps = Caps {
    cRelays    :: Int,   -- ^ a pool's relays that enter the index
    cAddresses :: Int,   -- ^ addresses kept per name and record type
    cEntries   :: Int    -- ^ addresses the index holds at most
  }
  deriving Show

-- | Bounds the schedules' generators never reach, so the properties over
-- them read as without bounds.
wideCaps :: Caps
wideCaps = Caps 16 8 8192

-- | Bounds small enough to bind on the generators' cases, shrinking
-- towards the wide ones.
instance Arbitrary Caps where
  arbitrary = Caps <$> choose (1, 6) <*> choose (1, 5) <*> choose (1, 12)
  shrink Caps { cRelays, cAddresses, cEntries } =
       [ Caps r cAddresses cEntries | r <- [cRelays + 1 .. 6] ]
    ++ [ Caps cRelays a cEntries | a <- [cAddresses + 1 .. 5] ]
    ++ [ Caps cRelays cAddresses e | e <- [cEntries + 1 .. 12] ]

-- | One phase's poll, settled: the memory after it, and the index it
-- publishes. Stage one learns the services' targets, in priority order
-- and cut to what a pool can hold; stage two learns the names, the
-- relays' own and the targets', each name's addresses cut to the smallest
-- 'cAddresses'; both are then pruned to the list. The index is the routes
-- of every pool's first 'cRelays' entries, a service standing for its
-- targets, cut to the first 'cEntries' addresses in rounds: an address
-- ranked by its best ordinal in a pool's address list, then by that pool's
-- position, then by itself.
-- With ledger peers off nothing is polled, and what was known keeps until
-- the next poll prunes it.
pollPhase :: Caps -> Memory -> Phase -> (Memory, Map SockAddr [Int])
pollPhase _ mem Phase { phPools = Nothing } = (mem, Map.empty)
pollPhase caps@Caps { cAddresses, cEntries } mem@Memory { memAddrs } ph@Phase { phDns, phTransient, phTypeTransient } =
    (mem', index)
  where
    (targets, nms) = stages caps mem ph
    -- each name per record type: A under n, AAAA under -n
    keys     = Set.fromList (concat [ [n, negate n] | n <- Set.toList nms ])
    trans    = Set.fromList (concat [ [n, negate n] | n <- Set.toList phTransient ]) `Set.union` phTypeTransient
    -- a name error under one record type forgets the name: the other
    -- type's addresses go too when its lookup failed for the moment
    gone k   = Set.notMember k trans && Map.notMember k answers
    learnAddrs k m
      | Set.member k trans, gone (negate k) = Map.delete k m
      | otherwise                           = learn trans answers k m
    answers  = Map.mapWithKey (\k -> take cAddresses . Set.toAscList . Set.fromList . map (ipOf k)) phDns
    addrs    = Map.restrictKeys (foldr learnAddrs memAddrs (Set.toList keys)) keys
    mem'     = Memory targets addrs
    routes   = [ (sockAddrWithoutPort a, (ordinal, pos))
               | (pos, (_, rs)) <- zip [0 ..] (Map.elems (expectedBig ph))
               , (ordinal, a) <- zip [0 :: Int ..] (concatMap addressesOf (entriesOf caps targets rs)) ]
    byAddr   = Map.fromListWith Set.union [ (a, Set.singleton k) | (a, k) <- routes ]
    index    = Map.fromList [ (a, Set.toAscList (Set.map snd ks))
                            | (a, ks) <- take cEntries (sortOn (\(a, ks) -> (Set.findMin ks, a)) (Map.toList byAddr)) ]
    addressesOf (Left (ip, port)) = [IP.toSockAddr (IP.IPv4 ip, port)]
    addressesOf (Right (n, port)) = [ IP.toSockAddr (ip, port)
                                    | ip <- Map.findWithDefault [] n addrs ++ Map.findWithDefault [] (negate n) addrs ]

-- | A pool's entries as the index takes them: of the first 'cRelays' of its
-- list, a service among them standing for its targets as learnt, the first
-- 'cRelays' again, each taking a slot.
entriesOf :: Caps -> Map Int [Target] -> NonEmpty RelayAccessPoint
          -> [Either (IP.IPv4, PortNumber) (Int, PortNumber)]
entriesOf Caps { cRelays } targets = take cRelays . concatMap expand . take cRelays . NonEmpty.toList
  where
    expand (RelayAccessAddress (IP.IPv4 ip) port) = [Left (ip, port)]
    expand (RelayAccessAddress _ _)               = []
    expand (RelayAccessDomain d port)             = [ Right (n, port) | n <- [1 .. 6], domainName n == d ]
    expand (RelayAccessSRVDomain d)               =
      [ Right (n, tPort) | i <- [1 .. 3], srvDomain i == d
                         , Target { tName = Just n, tPort } <- Map.findWithDefault [] i targets ]

-- | A poll's two stages, from what is known: the services' targets after
-- stage one, as the resolver gives them, in priority order with the "."
-- marker left out, cut to what a pool can hold; and the names stage two
-- looks up, the relays' own and the targets' of what the services
-- answered or the memory kept, within the bounds.
stages :: Caps -> Memory -> Phase -> (Map Int [Target], Set Int)
stages caps@Caps { cRelays } Memory { memTargets } ph@Phase { phSrv, phSrvTransient } = (targets, nms)
  where
    svcs    = services caps ph
    answers = Map.map (take cRelays . filter (isJust . tName) . sortOn tPriority) phSrv
    targets = Map.restrictKeys (foldr (learn phSrvTransient answers) memTargets (Set.toList svcs)) svcs
    nms     = Set.fromList [ n | (_, rs) <- Map.elems (expectedBig ph), Right (n, _) <- entriesOf caps targets rs ]

-- | The names a poll asks, services and hosts, and how many of them answer:
-- a transient failure is no answer, a name error is one. The code counts a
-- lookup per name and address type; only zero or not is compared. None
-- with ledger peers off.
lookupsOf :: Caps -> Memory -> Phase -> (Int, Int)
lookupsOf _ _ Phase { phPools = Nothing } = (0, 0)
lookupsOf caps mem ph@Phase { phTransient, phSrvTransient, phTypeTransient } =
    ( Set.size svcs + Set.size nms
    , Set.size (svcs `Set.difference` phSrvTransient) + Set.size (nms `Set.difference` unanswered) )
  where
    -- a name both of whose record types fail has no answer either
    unanswered = phTransient `Set.union`
                 Set.filter (\i -> Set.member (negate i) phTypeTransient) (Set.filter (> 0) phTypeTransient)
    svcs     = services caps ph
    (_, nms) = stages caps mem ph

-- | The index after each phase, from nothing known at the start.
expectedIndices :: Caps -> [Phase] -> [Map SockAddr [Int]]
expectedIndices caps = snd . mapAccumL (pollPhase caps) (Memory Map.empty Map.empty)

-- | The keys of a phase's pools, in position order: their relay lists as
-- the thread sees them, with ordinals among equal lists.
expectedKeys :: Phase -> [PoolKey]
expectedKeys = poolKeys . map snd . Map.elems . expectedBig

-- | What the harness marks the bucket at a position with after observing a
-- phase: a charged total the buckets would never reach by themselves, and
-- a different one per bucket, so a pool seen with another pool's bucket
-- reads another credit.
mark :: Int -> Charged
mark i = Charged (-(1 + toInteger i))

-- | Every bucket's credit after each phase, with its key: the mark the
-- harness left in the phase before on the bucket of the pool with the same
-- key, when the pool was in that phase's list too and so kept its bucket;
-- zero otherwise, since a new bucket starts empty and the reading never
-- moves.
expectedCredits :: [Phase] -> [[(PoolKey, Int)]]
expectedCredits phases =
  [ [ (k, maybe 0 (credit testAllowance (Fresh 0) . mark) (elemIndex k before))
    | k <- expectedKeys ph ]
  | (before, ph) <- zip ([] : map expectedKeys phases) phases ]

testAllowance :: Allowance
testAllowance = Allowance 1000

-- | The thread under test with a mock DNS: the current phase is applied
-- through @apply@, and @slow@ names each lookup's extra delay. Transient
-- failures are the harness's own: a timeout returned without the mock, so
-- the mock's answer for the name stays what the phase says. Also the most
-- lookups ever in flight at once.
data Harness m = Harness {
    hApply      :: Phase -> m (),
    hAllowances :: PoolAllowances m SockAddr,
    hThread     :: m (),
    hInFlight   :: StrictTVar m (Int, Int),
    hThrow      :: Set Int -> m (),     -- ^ the names whose lookup throws
    hSetting    :: AfterSlot -> m (),   -- ^ ledger peers on, after the slot
    hLinger     :: DiffTime -> m (),    -- ^ how long a cancelled name lookup takes to end
    hUse        :: StrictTVar m UseLedgerPeers,   -- ^ the setting the thread reads
    hAsked      :: StrictTVar m (Set (Either Int Int)),
    -- ^ the lookups made: a service's, Left, and a name's, Right
    hTraces     :: StrictTVar m [TracePoolRelays]
    -- ^ the thread's trace, latest first
  }

newHarness :: forall m. (MonadAsync m, MonadCatch m, MonadDelay m, MonadTimer m)
           => Caps                -- ^ the bounds
           -> (Int -> DiffTime)   -- ^ each name's extra lookup delay
           -> DiffTime            -- ^ the poll interval
           -> DiffTime            -- ^ the retry interval
           -> m (Harness m)
newHarness Caps { cRelays, cAddresses, cEntries } slow pollEvery retryAfter = do
    ledgerVar  <- newTVarIO []
    useVar     <- newTVarIO DontUseLedgerPeers
    dnsMapVar  <- newTVarIO Map.empty
    transVar   <- newTVarIO (Set.empty, Set.empty)
    typeTransVar <- newTVarIO Set.empty
    throwVar   <- newTVarIO Set.empty
    lingerVar  <- newTVarIO 0
    timeouts   <- initScript' (singletonScript (DNSTimeout 10))
    delays     <- initScript' (singletonScript (DNSLookupDelay 0.01))
    allowances <- newPoolAllowances (return testAllowance) (return (Fresh 0)) 0
    inFlight   <- newTVarIO (0 :: Int, 0 :: Int)      -- now, and the most ever
    asked      <- newTVarIO Set.empty
    traces     <- newTVarIO []
    let apply Phase { phPools, phDns, phSrv, phTransient, phSrvTransient, phTypeTransient } = atomically $ do
          writeTVar ledgerVar (maybe [] toLedger phPools)
          writeTVar useVar (if isNothing phPools then DontUseLedgerPeers else UseLedgerPeers Always)
          writeTVar dnsMapVar (toDns phDns phSrv)
          writeTVar transVar (phTransient, phSrvTransient)
          writeTVar typeTransVar phTypeTransient
        interface = LedgerPeersConsensusInterface {
            lpGetLatestSlot  = pure (At (SlotNo 1000)),
            lpGetLedgerPeers = readTVar ledgerVar,
            lpExtraAPI       = ()
          }
        mock = mockDNSActions nullTracer LookupReqAAndAAAA (curry IP.toSockAddr)
                              dnsMapVar timeouts delays
        -- every lookup counted while it runs
        counted :: m a -> m a
        counted = bracket_ (atomically $ modifyTVar inFlight (\(n, most) -> (n + 1, max most (n + 1))))
                           (atomically $ modifyTVar inFlight (\(n, most) -> (n - 1, most)))
        nameOf d  = [ i | i <- [1 .. 6], domainName i == d ]
        serviceOf d = [ i | i <- [1 .. 3], srvDomain i == d ]
        actions = mock {
            dnsLookupSRV = \kind d conf resolver -> counted $ do
              atomically $ modifyTVar asked (Set.union (Set.fromList (map Left (serviceOf d))))
              (_, srvTransient) <- readTVarIO transVar
              if any (`Set.member` srvTransient) (serviceOf d)
                 then return (Left DNS.TimeoutExpired)
                 else dnsLookupSRV mock kind d conf resolver,
            dnsLookupIPs = \kind d conf resolver -> (`onException` (readTVarIO lingerVar >>= threadDelay)) $ do
              atomically $ modifyTVar asked (Set.union (Set.fromList (map Right (nameOf d))))
              throwing <- readTVarIO throwVar
              when (any (`Set.member` throwing) (nameOf d)) $ do
                mapM_ (threadDelay . slow) (nameOf d)
                throwIO (userError "lookup failed")
              counted $ do
               (transient, _) <- readTVarIO transVar
               mapM_ (threadDelay . slow) (nameOf d)
               if any (`Set.member` transient) (nameOf d)
                  then return [(DNS.AAAA, Left DNS.TimeoutExpired), (DNS.A, Left DNS.TimeoutExpired)]
                  else do
                    typeTransient <- readTVarIO typeTransVar
                    let failing ty = or [ Set.member (if ty == DNS.A then n else negate n) typeTransient
                                        | n <- nameOf d ]
                    map (\(ty, r) -> (ty, if failing ty then Left DNS.TimeoutExpired else r))
                      <$> dnsLookupIPs mock kind d conf resolver
          }
        dns = PeerActionsDNS {
            paToPeerAddr = curry IP.toSockAddr,
            paDnsActions = actions
          }
        args = PoolRelaysArgs {
            prTracer       = Tracer (emit (\t -> atomically (modifyTVar traces (t :)))),
            prConsensus    = interface,
            prUseLedger    = readTVar useVar,
            prSnapshot     = pure Nothing,
            prSRVPrefix    = testSRVPrefix,
            prDNS          = dns,
            prAddressKey   = sockAddrWithoutPort,
            prMaxRelays    = cRelays,
            prMaxAddresses = cAddresses,
            prMaxEntries   = cEntries,
            prPollInterval = pollEvery,
            prRetryInterval = retryAfter
          }
    return Harness { hApply = apply, hAllowances = allowances,
                     hThread = () <$ poolRelaysThread args allowances, hInFlight = inFlight,
                     hThrow = atomically . writeTVar throwVar, hAsked = asked, hTraces = traces,
                     hSetting = atomically . writeTVar useVar . UseLedgerPeers,
                     hLinger = atomically . writeTVar lingerVar, hUse = useVar }

-- | Run the thread through the schedule, settling 3 s after each phase: a
-- poll a second with a 10 ms DNS delay per lookup, so both a list change and
-- a DNS change have taken effect by then. Also the most lookups ever in
-- flight at once.
runSchedule :: Schedule -> ([(Map SockAddr [Int], [(PoolKey, Int)])], Int)
runSchedule (Schedule phases) = runSimOrThrow $ do
    Harness { hApply, hAllowances = allowances, hThread, hInFlight } <- newHarness wideCaps (const 0) 1 1
    case phases of
         []       -> return ([], 0)
         p0 : _   -> do
           hApply p0
           observed <- withAsync hThread $ \_ ->
             forM phases $ \ph -> do
               hApply ph
               threadDelay 3
               atomically $ do
                 idx     <- readTVar (paIndex allowances)
                 buckets <- IntMap.toList <$> readTVar (paBuckets allowances)
                 credits <- mapM (\(_, (k, tv)) -> (,) k . credit testAllowance (Fresh 0) <$> readTVar tv)
                                 buckets
                 mapM_ (\(i, (_, tv)) -> writeTVar tv (mark i)) buckets
                 return (idx, credits)
           most <- snd <$> readTVarIO hInFlight
           return (observed, most)

prop_follows :: Schedule -> Property
prop_follows sched@(Schedule phases) =
    checkCoverage
  . counterexample (show observed)
  . cover 20 (any (any isSix . Map.keys) expected) "an AAAA address indexed"
  . cover 10 (any (isNothing . phPools) phases) "a phase with ledger peers off"
  . cover 10 keptName "a name kept as last known through a transient failure (cover)"
  . cover 10 forgotten "a name forgotten on a name error after being known (cover)"
  . classify dnsOnlyChange "a DNS-only change between phases"
  . classify (any ((> 1) . Map.size . expectedBig) phases) "more than one pool"
  . tabulate "addresses indexed" (map (show . Map.size) expected)
  . classify (mostInFlight == 2) "both DNS slots used at once"
  . classify sameCountChange "a list change keeping the pool count"
  . classify keptBucket "a pool kept its bucket through a list change"
  . classify movedBucket "a pool kept its bucket at another position"
  . classify (anyService distinctTargets) "a service whose targets reach distinct addresses"
  . classify (anyService backupPriority) "a service with a backup priority"
  . classify (anyService failingTarget) "a service with a target that fails"
  . classify (anyService unanswered) "a service without an SRV answer"
  . classify keptName "a name kept as last known through a transient failure"
  . classify keptService "a service kept as last known through a transient failure"
  . classify forgotten "a name forgotten on a name error after being known"
  $ conjoin [ counterexample ("phase " ++ show i) (idx === expectedIdx)
            | (i, expectedIdx, (idx, _)) <- zip3 [0 :: Int ..] expected observed ]
    .&&. counterexample "bucket credits" ([ c | (_, c) <- observed ] === expectedCredits phases)
    -- the thread looks names up on two workers by design, stated here as
    -- a number so a change to the constant is a change to the test
    .&&. counterexample ("lookups in flight at once: " ++ show mostInFlight)
           (mostInFlight <= 2)
  where
    (observed, mostInFlight) = runSchedule sched
    expected = expectedIndices wideCaps phases
    isSix SockAddrInet6 {} = True
    isSix _                = False
    -- what was known entering each phase
    befores  = take (length phases) (scanl (\m ph -> fst (pollPhase wideCaps m ph)) (Memory Map.empty Map.empty) phases)
    dnsOnlyChange = or [ expectedBig a == expectedBig b && ia /= ib
                       | ((a, ia), (b, ib)) <- zip (zip phases expected) (drop 1 (zip phases expected)) ]
    anyService p = or [ p ph i | ph <- phases, i <- Set.toList (services wideCaps ph) ]
    -- what tells enumeration from a pick: two targets that resolve, to
    -- different addresses
    distinctTargets ph i =
      Set.size (Set.fromList [ hosts | hosts <- map (map sockAddrWithoutPort) (targetAddrs ph i)
                                     , not (null hosts) ]) >= 2
    backupPriority ph i =
      Set.size (Set.fromList (map tPriority (Map.findWithDefault [] i (phSrv ph)))) >= 2
    failingTarget ph i = or [ Map.notMember n (phDns ph)
                            | Target { tName = Just n } <- Map.findWithDefault [] i (phSrv ph) ]
    unanswered ph i = Map.notMember i (phSrv ph)
    sameCountChange = or [ expectedBig a /= expectedBig b
                           && Map.size (expectedBig a) == Map.size (expectedBig b)
                           && Map.size (expectedBig a) > 0
                         | (a, b) <- zip phases (drop 1 phases) ]
    keptBucket = or [ expectedBig a /= expectedBig b && any (`elem` expectedKeys a) (expectedKeys b)
                    | (a, b) <- zip phases (drop 1 phases) ]
    movedBucket = or [ maybe False (/= j) (elemIndex k (expectedKeys a))
                     | (a, b) <- zip phases (drop 1 phases), (j, k) <- zip [0 :: Int ..] (expectedKeys b) ]
    -- a transient failure with something known under the name, or service
    keptName    = or [ Set.member n (phTransient ph) && Map.member n (memAddrs before) && Set.member n (names ph)
                     | (ph, before) <- zip phases befores, n <- [1 .. 6] ]
    keptService = or [ Set.member i (phSrvTransient ph) && Map.member i (memTargets before) && Set.member i (services wideCaps ph)
                     | (ph, before) <- zip phases befores, i <- [1 .. 3] ]
    forgotten   = or [ Map.notMember n (phDns ph) && Set.notMember n (phTransient ph)
                       && Map.member n (memAddrs before) && Set.member n (names ph)
                     | (ph, before) <- zip phases befores, n <- [1 .. 6] ]
    targetAddrs ph i =
      [ [ IP.toSockAddr (IP.IPv4 ip, tPort) | ip <- Map.findWithDefault [] n (phDns ph) ]
      | Target { tName = Just n, tPort } <- Map.findWithDefault [] i (phSrv ph) ]

-- | One slow name among fast ones: its lookup takes 20 s, theirs 10 ms,
-- and the index has the fast names' addresses by the settle point, and the
-- slow one's only once its lookup is through. Published lookup by lookup,
-- no name waits for another, not even one of its own batch. The slow
-- name's pool sits at position @p@ of equal-stake pools, so its lookup is
-- made first, last or between fast ones.
prop_slow_name :: Property
prop_slow_name =
  checkCoverage $
  forAllShrink genKP shrinkKP $ \(k, p) ->
  forAll (vectorOf 6 genIPv4) $ \ips ->
    let slowName  = 6
        fastNames = [1 .. k]
        order     = take p fastNames ++ [slowName] ++ drop p fastNames
        phase = Phase { phPools = Just [ (1, Named n 3001 :| []) | n <- order ],
                        phDns = Map.fromList (zip [1 .. 6] (map (: []) ips)),
                        phSrv = Map.empty, phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
        addr n = IP.toSockAddr (IP.IPv4 (ips !! (n - 1)), 0)
        (early, late) = runSimOrThrow $ do
          Harness { hApply, hAllowances, hThread } <- newHarness wideCaps (\n -> if n == slowName then 20 else 0) 1 1
          hApply phase
          withAsync hThread $ \_ -> do
            threadDelay 3
            e <- readTVarIO (paIndex hAllowances)
            threadDelay 17.5
            l <- readTVarIO (paIndex hAllowances)
            return (e, l)
    in cover 10 (p == 0) "the slow name looked up first"
     . cover 10 (p == k) "the slow name looked up last"
     . cover 10 (0 < p && p < k) "the slow name between fast ones"
     . counterexample (show (early, late)) $
            counterexample "fast names by 3 s" (all (`Map.member` early) (map addr fastNames))
       .&&. counterexample "the slow name not yet" (Map.notMember (addr slowName) early)
       .&&. counterexample "every name once the slow answer is in, before the next poll"
              (Map.keysSet late === Set.fromList (map addr (slowName : fastNames)))
  where
    genKP = do k <- choose (1, 5); p <- choose (0, k); return (k, p)
    -- fewer fast names, the slow one moved toward the front
    shrinkKP (k, p) = [ (k', min p k') | k' <- shrink k, k' >= 1 ]
                   ++ [ (k, p') | p' <- shrink p ]

-- | What a record type's lookup comes to in the second poll.
data Outcome = Answers [IP.IPv4] | TimesOut | NoName
  deriving (Show, Eq)

-- | A name known under both record types, and each type's outcome at the
-- next poll.
data NameGone = NameGone [IP.IPv4] [IP.IPv4] Outcome Outcome
  deriving Show

instance Arbitrary NameGone where
  arbitrary = NameGone <$> ips 1 <*> ips 1 <*> outcome <*> outcome
    where
      ips k   = choose (k, 2) >>= \n -> vectorOf n genIPv4
      outcome = frequency [ (2, Answers <$> ips 0), (3, pure TimesOut), (3, pure NoName) ]
  shrink (NameGone a b x y) =
       [ NameGone a' b x y | a' <- shrinkList (const []) a, not (null a') ]
    ++ [ NameGone a b' x y | b' <- shrinkList (const []) b, not (null b') ]
    ++ [ NameGone a b x' y | x' <- answer x ] ++ [ NameGone a b x y' | y' <- answer y ]
    where
      answer (Answers []) = []
      answer _            = [Answers []]

-- | A name error is the name's: when one record type's lookup comes to one
-- and the other's fails for the moment, the addresses last known under the
-- other type leave the index as well. An answer under the other type, an
-- empty one too, stands, and with no name error a failed type keeps what
-- was known.
prop_name_error_forgets_name :: NameGone -> Property
prop_name_error_forgets_name ng@(NameGone v4 v6 a aaaa) =
    counterexample (show ng)
  . cover 10 (a == NoName && aaaa == TimesOut) "A a name error, AAAA timed out"
  . cover 10 (a == TimesOut && aaaa == NoName) "AAAA a name error, A timed out"
  . cover 10 (a == TimesOut && aaaa == TimesOut) "both timed out"
  . cover 5  (timedOutBesideAnswer) "one timed out, the other answered"
  $ map fst observed === expectedIndices wideCaps phases
  where
    phase dns ty = Phase { phPools = Just [ (1, Named 1 3001 :| []) ], phDns = dns, phSrv = Map.empty,
                           phTransient = Set.empty, phSrvTransient = Set.empty,
                           phTypeTransient = ty }
    records k (Answers ips) = [ (k, ips) ]
    records _ _             = []
    phases = [ phase (Map.fromList [ (1, v4), (-1, v6) ]) Set.empty
             , phase (Map.fromList (records 1 a ++ records (-1) aaaa))
                     (Set.fromList ([ 1 | a == TimesOut ] ++ [ -1 | aaaa == TimesOut ])) ]
    (observed, _) = runSchedule (Schedule phases)
    timedOutBesideAnswer = case (a, aaaa) of
      (TimesOut, Answers _) -> True
      (Answers _, TimesOut) -> True
      _                     -> False

-- | An answer replaces what was known of its name the moment it comes, not
-- at the end of the poll: a name whose address changed between polls has
-- its new address in the index and not its old one while a slow name's
-- lookup of the same poll is still pending, that one's address kept as
-- last known.
prop_answer_replaces :: Property
prop_answer_replaces =
  forAll (vectorOf 3 genIPv4) $ \ips ->
    ips == nub ips ==>
    let (ipA, ipB, ipS) = case ips of { [a, b, s] -> (a, b, s); _ -> error "three addresses" }
        slowName = 6
        pools = Just [ (1, Named 1 3001 :| []), (1, Named slowName 3001 :| []) ]
        phase dns = Phase { phPools = pools, phDns = dns, phSrv = Map.empty,
                            phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
        addr ip = IP.toSockAddr (IP.IPv4 ip, 0)
        (atB, later) = runSimOrThrow $ do
          Harness { hApply, hAllowances, hThread } <- newHarness wideCaps (\n -> if n == slowName then 20 else 0) 1 1
          hApply (phase (Map.fromList [(1, [ipA]), (slowName, [ipS])]))
          withAsync hThread $ \_ -> do
            -- the first poll through: both names known
            atomically $ readTVar (paIndex hAllowances) >>= check . Map.member (addr ipS)
            hApply (phase (Map.fromList [(1, [ipB]), (slowName, [ipS])]))
            -- the next poll answers the fast name in its first instants
            atomically $ readTVar (paIndex hAllowances) >>= check . Map.member (addr ipB)
            e <- readTVarIO (paIndex hAllowances)
            threadDelay 25
            l <- readTVarIO (paIndex hAllowances)
            return (e, l)
    in counterexample (show (atB, later)) $
            counterexample "the old address stayed" (Map.notMember (addr ipA) atB)
       .&&. counterexample "the slow name's address was dropped" (Map.member (addr ipS) atB)
       .&&. counterexample "later" (Map.keysSet later === Set.fromList [addr ipB, addr ipS])

-- | Names on pools of their own, each lookup taking so many seconds, and
-- the instant ledger peers are turned off, in hundredths of a second.
data OffDuringPoll = OffDuringPoll [Int] Int
  deriving Show

-- | The index written, empty or not, and ledger peers turned off.
data OffEvent = IndexSet Bool | TurnedOff
  deriving (Show, Eq)

instance Arbitrary OffDuringPoll where
  arbitrary = do
    k     <- choose (2, 6)
    slows <- vectorOf k (choose (1, 10))
    -- two lookups run at a time: within the poll, as a rule; as an answer
    -- comes, just after one, or at any instant
    let most = max 1 (sum slows `div` 2)
    off   <- frequency [ (2, (* 100) <$> choose (1, most))
                       , (2, (\s -> s * 100 + 1) <$> choose (1, most))
                       , (2, choose (1, 100 * most)) ]
    return (OffDuringPoll slows off)
  shrink (OffDuringPoll slows off) =
       [ OffDuringPoll slows' off | slows' <- shrinkList (const []) slows, length slows' >= 2 ]
    ++ [ OffDuringPoll slows off' | off' <- shrink off, off' >= 1 ]

-- | Ledger peers turned off while a poll's lookups are out ends the poll:
-- no lookup is made afterwards, and the index is empty from then on and
-- never written otherwise, whatever lookups were out answering later.
prop_off_ends_poll :: OffDuringPoll -> Property
prop_off_ends_poll (OffDuringPoll slows off) =
  forAll (vectorOf 6 genIPv4) $ \ips ->
  -- a cancelled lookup ending at once, or taking its time
  forAll (elements [0, 0.5]) $ \linger ->
    let nms = [1 .. length slows]
        phase = Phase { phPools = Just [ (1, Named n 3001 :| []) | n <- nms ],
                        phDns = Map.fromList (zip [1 .. 6] (map (: []) ips)),
                        phSrv = Map.empty, phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
        slow n = fromIntegral (slows !! (n - 1))
        simTrace = runSimTrace sim
        (before, askedAtOff, soonAfter, askedLater, later, out, traces) =
          either (error . show) id (traceResult False simTrace)
        writesAfter = drop 1 (dropWhile (/= TurnedOff) (selectTraceEventsDynamic simTrace))
        sim :: IOSim s (Map SockAddr [Int], Set (Either Int Int), Map SockAddr [Int],
                        Set (Either Int Int), Map SockAddr [Int], Int, [TracePoolRelays])
        sim = do
          Harness { hApply, hAllowances, hThread, hAsked, hInFlight, hTraces, hLinger }
            <- newHarness wideCaps slow 1000 1000
          hLinger linger
          traceTVarIO (paIndex hAllowances) (\_ new -> return (TraceDynamic (IndexSet (Map.null new))))
          hApply phase
          withAsync hThread $ \_ -> do
            threadDelay (fromIntegral off / 100)
            b  <- readTVarIO (paIndex hAllowances)
            o  <- fst <$> readTVarIO hInFlight
            hApply phase { phPools = Nothing }
            traceM TurnedOff
            a0 <- readTVarIO hAsked
            threadDelay 0.001
            s  <- readTVarIO (paIndex hAllowances)
            threadDelay 100
            a1 <- readTVarIO hAsked
            l  <- readTVarIO (paIndex hAllowances)
            ts <- readTVarIO hTraces
            return (b, a0, s, a1, l, o, ts)
    in checkCoverage
     . cover 50 (out > 0)                             "a lookup out as ledger peers are turned off"
     . cover 30 (Set.size askedAtOff < length slows)  "a name not looked up yet"
     . cover 30 (not (Map.null before))               "an address indexed before"
     . counterexample (show (before, askedAtOff, soonAfter, askedLater, later)) $
            counterexample "a lookup made after" (askedLater === askedAtOff)
       .&&. counterexample "the index written after" (writesAfter === filter (== IndexSet True) writesAfter)
       .&&. counterexample "the index at once" (soonAfter === Map.empty)
       .&&. counterexample "the index later" (later === Map.empty)
       .&&. counterexample "not traced as disabled"
              (not (null [ () | PoolRelaysDisabled <- traces ]))

-- | Pools of names, of literal addresses, which are indexed with no
-- lookup, or of the one service whose target is a name, and when ledger
-- peers are turned off: as the thread starts, or as so many of the poll's
-- lookups have ended. Either is an instant the poll's own transactions
-- run, and no timer of the test's stands between them.
data OffRace = OffRace [NonEmpty Relay] Int
  deriving Show

instance Arbitrary OffRace where
  arbitrary = do
    k     <- choose (1, 3)
    pools <- vectorOf k $ (:|) <$> relay <*> frequency [ (2, pure []), (1, (: []) <$> relay) ]
    OffRace pools <$> choose (0, 3)
    where
      relay = frequency [ (3, Named <$> choose (1, 3) <*> pure 3001), (2, pure (Service 1))
                        , (2, Literal <$> genIPv4 <*> pure 3001) ]
  shrink (OffRace pools off) =
       [ OffRace pools' off | pools' <- shrinkList (const []) pools, not (null pools') ]
    ++ [ OffRace pools off' | off' <- shrink off ]

-- | Ledger peers turned off at an instant a poll's own transactions run,
-- in the orders of them the exploration reaches: once the setting is off
-- neither the index nor the buckets are written but empty, and the index
-- is empty in the end.
prop_off_races :: Int -> OffRace -> Property
prop_off_races bound (OffRace pools off) =
  forAll (vectorOf 4 genIPv4) $ \ips ->
    let phase = Phase { phPools = Just (zip [1 ..] pools),
                        phDns = Map.fromList (zip [1 .. 4] (map (: []) ips)),
                        phSrv = Map.singleton 1 [Target (Just 4) 0 1 3001],
                        phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
        sim :: IOSim s (Map SockAddr [Int])
        sim = do
          exploreRaces
          Harness { hApply, hAllowances, hThread, hUse, hAsked, hInFlight }
            <- newHarness wideCaps (const 0) 1000 1000
          traceTVarIO (paIndex hAllowances) (\_ new -> return (TraceDynamic (IndexSet (Map.null new))))
          traceTVarIO (paBuckets hAllowances) (\_ new -> return (TraceDynamic (IndexSet (IntMap.null new))))
          traceTVarIO hUse (\_ new -> return (TraceDynamic (if new == DontUseLedgerPeers then TurnedOff else IndexSet True)))
          hApply phase
          let turnOff = do
                atomically $ do
                  asked     <- readTVar hAsked
                  (out, _)  <- readTVar hInFlight
                  check (Set.size asked - out >= off)
                hApply phase { phPools = Nothing }
          withAsync turnOff $ \_ -> withAsync hThread $ \_ -> do
            threadDelay 1
            readTVarIO (paIndex hAllowances)
    in exploreSimTrace (\o -> o { explorationScheduleBound = bound }) sim $ \_ trace ->
         let events = selectTraceEventsDynamic trace
             later  = drop 1 (dropWhile (/= TurnedOff) events) in
         tabulate "turned off" [ if TurnedOff `elem` events then "after " ++ show off ++ " lookups" else "never" ] $
              counterexample "the index or the buckets written after" (later === filter (== IndexSet True) later)
         .&&. counterexample "the index in the end"
                (TurnedOff `notElem` events
                 .||. either (const Map.empty) id (traceResult False trace) === Map.empty)

-- | 'OffDuringPoll', how long after ledger peers are turned on again, and
-- how long a cancelled lookup takes to end, both in hundredths of a second.
data OffOn = OffOn OffDuringPoll Int Int
  deriving Show

instance Arbitrary OffOn where
  arbitrary = OffOn <$> arbitrary
                    <*> frequency [ (2, pure 0), (1, pure 1), (2, choose (2, 300)) ]
                    <*> frequency [ (1, pure 0), (2, choose (1, 300)) ]
  shrink (OffOn o back linger) =
       [ OffOn o' back linger | o' <- shrink o ]
    ++ [ OffOn o back' linger | back' <- shrink back ]
    ++ [ OffOn o back linger' | linger' <- shrink linger ]

-- | Ledger peers turned off while a poll's lookups are out and on again,
-- at once or later, the lookups cancelled taking their time to end one
-- after another: the poll that was running writes nothing more, the
-- next one starts with the setting and not an interval later, and at no
-- time does the index hold a position there is no bucket for.
prop_off_and_on :: OffOn -> Property
prop_off_and_on (OffOn (OffDuringPoll slows off) back linger) =
  forAll (vectorOf 6 genIPv4) $ \ips ->
    let nms = [1 .. length slows]
        phase = Phase { phPools = Just [ (1, Named n 3001 :| []) | n <- nms ],
                        phDns = Map.fromList (zip [1 .. 6] (map (: []) ips)),
                        phSrv = Map.empty, phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
        slow n = fromIntegral (slows !! (n - 1))
        (orphans, out, final, buckets) = runSimOrThrow $ do
          Harness { hApply, hAllowances, hThread, hInFlight, hLinger }
            <- newHarness wideCaps slow 1000 1000
          hLinger (fromIntegral linger / 100)
          orphanVar <- newTVarIO (0 :: Int)
          let watch = do
                n <- atomically $ do
                  index <- readTVar (paIndex hAllowances)
                  bs    <- readTVar (paBuckets hAllowances)
                  return (length [ () | ps <- Map.elems index, i <- ps, IntMap.notMember i bs ])
                atomically $ modifyTVar orphanVar (+ n)
                threadDelay 0.01
                watch
          hApply phase
          withAsync hThread $ \_ -> do
            threadDelay (fromIntegral off / 100)
            o <- fst <$> readTVarIO hInFlight
            hApply phase { phPools = Nothing }
            withAsync watch $ \_ -> do
              threadDelay (fromIntegral back / 100)
              hApply phase
              -- every lookup anew, two at a time, well inside the interval
              threadDelay (fromIntegral (sum slows) + 2 * fromIntegral linger / 100 + 5)
              orphaned <- readTVarIO orphanVar
              f  <- readTVarIO (paIndex hAllowances)
              bs <- readTVarIO (paBuckets hAllowances)
              return (orphaned, o, f, IntMap.size bs)
    in checkCoverage
     . cover 50 (out > 0)   "a lookup out as ledger peers are turned off"
     . cover 30 (back == 0) "turned on again at once"
     . cover 20 (0 < back && back < linger) "turned on again as the lookups are ending"
     . counterexample (show (orphans, final, buckets)) $
            counterexample "an entry without a bucket" (orphans === 0)
       .&&. counterexample "the index" (final === snd (pollPhase wideCaps (Memory Map.empty Map.empty) phase))
       .&&. counterexample "the buckets" (buckets === length nms)

-- | Polls ended early one after another, each over a list of its own, and
-- whether a poll ran its course before them.
data EndedPolls = EndedPolls Int Bool
  deriving Show

instance Arbitrary EndedPolls where
  arbitrary = EndedPolls <$> choose (2, 4) <*> arbitrary
  shrink (EndedPolls n settle) = [ EndedPolls n' settle | n' <- [2 .. n - 1] ] ++ [ EndedPolls n False | settle ]

-- | Polls ended early by a change of the setting, each over a list with a
-- name of its own that answered and a slow one that did not: what is kept
-- is the names of the last of them and those known as the last poll to
-- run its course ended, not every name any of them looked up. The final
-- list has every name and no lookup answers, so the index is what was
-- kept.
prop_ended_polls_bounded :: EndedPolls -> Property
prop_ended_polls_bounded (EndedPolls n settle) =
  forAll (vectorOf 6 genIPv4 `suchThat` (\ips -> Set.size (Set.fromList ips) == 6)) $ \ips ->
    let dns = Map.fromList (zip [1 .. 6] (map (: []) ips))
        phase relays = Phase { phPools = Just [ (1, relays) ], phDns = dns, phSrv = Map.empty,
                               phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
        addr i = IP.toSockAddr (IP.IPv4 (ips !! (i - 1)), 0)
        slow i = if i == 6 then 100 else 1
        final = runSimOrThrow $ do
          Harness { hApply, hAllowances, hThread, hSetting } <- newHarness wideCaps slow 1000 1000
          hApply (if settle then phase (Named 1 3001 :| []) else (phase (Named 1 3001 :| [])) { phPools = Just [] })
          withAsync hThread $ \_ -> do
            threadDelay 3
            forM_ [1 .. n] $ \j -> do
              hApply (phase (Named (j + 1) 3001 :| [Named 6 3001]))
              hSetting (After (SlotNo (fromIntegral j)))
              -- its own name answered, the slow one out
              threadDelay 3
            hApply (phase (Named 1 3001 :| [ Named i 3001 | i <- [2 .. 6] ])) { phTransient = Set.fromList [1 .. 6] }
            hSetting (After (SlotNo 99))
            threadDelay 150
            readTVarIO (paIndex hAllowances)
    in cover 30 settle "a poll ran its course before" $
       Map.keysSet final === Set.fromList (addr (n + 1) : [ addr 1 | settle ])

-- | What a name answers in the second of two polls: the same address,
-- another, nothing for a transient failure, or that it does not exist.
data Again = Same | Moved | Transient | Gone
  deriving (Eq, Show, Enum, Bounded)

-- | A mark in the simulation's trace, and a write of the index.
data IndexEvent = SecondPoll | IndexWritten
  deriving (Eq, Show)

-- | The index is read on every grant, so a poll writes it only where an
-- answer moves a route: twice as it starts, for the list and for what is
-- known, and once for every name whose addresses are other than they were.
-- A name answering as before, or kept as last known through a transient
-- failure, writes nothing.
prop_same_answer_no_write :: Property
prop_same_answer_no_write =
  forAllShrink (choose (1, 6) >>= \k -> vectorOf k (elements [minBound .. maxBound]))
               (filter (not . null) . shrinkList (\a -> [ Same | a /= Same ])) $ \agains ->
  forAll (vectorOf 12 genIPv4) $ \ips ->
    ips == nub ips ==>
    let nms  = [1 .. length agains]
        pools  = Just [ (1, Named n 3001 :| []) | n <- nms ]
        first  = Phase { phPools = pools, phDns = Map.fromList [ (n, [ips !! (n - 1)]) | n <- nms ],
                         phSrv = Map.empty, phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
        second = first { phDns = Map.fromList [ (n, [ips !! (if a == Moved then n + 5 else n - 1)])
                                              | (n, a) <- zip nms agains, a /= Gone ],
                         phTransient = Set.fromList [ n | (n, Transient) <- zip nms agains ] }
        moved  = length (filter (`elem` [Moved, Gone]) agains)
        sim :: IOSim s (Map SockAddr [Int])
        sim = do
          Harness { hApply, hAllowances, hThread } <- newHarness wideCaps (const 0) 1000 1000
          traceTVarIO (paIndex hAllowances) (\_ _ -> return (TraceDynamic IndexWritten))
          hApply first
          withAsync hThread $ \_ -> do
            threadDelay 500
            traceM SecondPoll
            -- the same list and the same setting: polled a period on
            hApply second
            threadDelay 1000
            readTVarIO (paIndex hAllowances)
        trace  = runSimTrace sim
        writes = length (filter (== IndexWritten) (drop 1 (dropWhile (/= SecondPoll) (selectTraceEventsDynamic trace))))
        expected = snd (pollPhase wideCaps (fst (pollPhase wideCaps (Memory Map.empty Map.empty) first)) second)
    in checkCoverage
     . cover 10 (moved == 0)                         "no name's addresses moved"
     . cover 20 (Same `elem` agains && moved > 0)    "a name as before beside one that moved"
     . cover 20 (Transient `elem` agains)            "a name kept as last known"
     . counterexample (show (writes, moved)) $
            counterexample "the index's writes in the second poll" (writes === 2 + moved)
       .&&. counterexample "the index" (either (const Map.empty) id (traceResult False trace) === expected)

-- | The wait between polls ends when the ledger peers setting changes, so
-- a phase applied after a toggle is polled at once, not a period later; a
-- poll whose lookups all failed transiently, DNS not answering as at boot,
-- is followed by the next after the retry interval, whatever literal
-- addresses it indexed; and one that got any answer waits the period, a
-- name kept as last known among others included, so a dead name on one pool
-- does not shorten the cadence; an empty list, with nothing to look up, is
-- polled again after the retry interval too. The schedule's phases are
-- polled in turn,
-- each but the first on the wake a toggle of the setting gives, 3 s apart;
-- the last is applied without a toggle, well inside the period, and the
-- index is read 3 s after it. With @failing@ every name and service of the
-- first phase fails; with @throwing@ every name lookup of the last polled
-- phase throws, a poll that failed, retried too. With @slotChange@ the
-- final phase, ledger peers on, is applied with the setting moved from
-- 'Always' to 'After' slot 0: the same list, another setting, a wake too.
prop_wakes_and_retries :: Schedule -> Bool -> Bool -> Bool -> Property
prop_wakes_and_retries (Schedule phases) failing throwing slotChange =
    checkCoverage
  . counterexample (show (polled, final, observed))
  . cover 5   threw                                     "retried: a poll that threw"
  . cover 5   (not threw && empty)                      "retried: an empty list (cover)"
  . cover 2   (not threw && soon && not empty)          "retried: nothing answered (cover)"
  . cover 0.5 (not threw && not soon && toggled)        "woken by the setting"
  . cover 5   (not threw && not soon && not toggled && afterSet) "woken by the slot of the setting"
  . cover 10  (not threw && not soon && not woken)      "waited the period"
  . classify (isNothing (phPools lastPolled) && not (isNothing (phPools final))) "ledger peers turned on"
  . classify empty "retried: an empty list"
  . classify (soon && not empty) "retried: nothing answered"
  . classify (soon && any literal (bigRelays lastPolled)) "retried with a literal relay indexed"
  . classify (kept && not soon && not woken && snd (pollPhase wideCaps memLast final) /= idxLast) "a name kept as last known, the final phase answering otherwise"
  $ observed === expected
  where
    first = case phases of
      p : _ | failing   -> p { phTransient = Set.fromList [1 .. 6], phSrvTransient = Set.fromList [1 .. 3] }
            | otherwise -> p
      []                -> error "a schedule has a phase"
    polled     = first : drop 1 (init phases)
    final      = last phases
    lastPolled = last polled
    -- the model, polled phase by polled phase: a toggle changes nothing
    -- known, and the thread keeps what it knows through it
    step (m, _) ph = pollPhase wideCaps m ph
    memBefore  = fst (foldl step (Memory Map.empty Map.empty, Map.empty) (init polled))
    (memLast, idxLast) = step (memBefore, Map.empty) lastPolled
    -- DNS not answering: something was looked up and nothing answered,
    -- whatever the literal addresses in the list; or an empty list with
    -- ledger peers on, nothing to look up
    (asked, answered) = lookupsOf wideCaps memBefore lastPolled
    empty = maybe False null (phPools lastPolled)
    soon  = empty || (asked > 0 && answered == 0)
    literal RelayAccessAddress {} = True
    literal _                     = False
    toggled  = isNothing (phPools lastPolled) /= isNothing (phPools final)
    afterSet = slotChange && isJust (phPools final)
    woken    = toggled || afterSet
    -- a poll that throws learns its services' targets and no address
    threw     = throwing && not (Set.null (snd (stages wideCaps memBefore lastPolled)))
    memThrown = fst (pollPhase wideCaps memBefore lastPolled { phTransient = Set.fromList [1 .. 6] })
    expected | threw         = snd (pollPhase wideCaps memThrown final)
             | soon || woken = snd (pollPhase wideCaps memLast final)
             | otherwise     = idxLast
    kept  = or [ Set.member n (phTransient lastPolled) && Map.member n (memAddrs memBefore)
               | n <- Set.toList (names lastPolled) ]
         || or [ Set.member i (phSrvTransient lastPolled) && Map.member i (memTargets memBefore)
               | i <- Set.toList (services wideCaps lastPolled) ]
    observed = runSimOrThrow $ do
      Harness { hApply, hAllowances, hThread, hThrow, hSetting } <- newHarness wideCaps (const 0) 1000 1
      let throwAt i = when (throwing && i == length polled - 1) (hThrow (Set.fromList [1 .. 6]))
      throwAt 0
      hApply first
      withAsync hThread $ \_ -> do
        forM_ (zip [1 ..] (drop 1 polled)) $ \(i, ph) -> do
          threadDelay 2
          hApply ph { phPools = Nothing }
          throwAt i
          threadDelay 1
          hApply ph
        threadDelay 2
        hApply final
        hThrow Set.empty
        when afterSet (hSetting (After (SlotNo 0)))
        threadDelay 3
        readTVarIO (paIndex hAllowances)

-- | What a poll learns before a lookup throws stays learnt: a name's answer
-- replaces its address in the index and in what is known, so a later poll
-- that keeps the name as last known, its lookup failing transiently, keeps
-- the new address, not the one from before the failed poll. The throwing
-- name is the last looked up, and slow, so the answer lands first. The
-- final phase moves the throwing name to a new address, seen only if the
-- failed poll is retried at the retry interval, not the poll interval.
data AnswerThenThrow = AnswerThenThrow {
    atName  :: !Int,        -- ^ the answering name, 1 to 5
    atOld   :: !IP.IPv4,    -- ^ its address before
    atNew   :: !IP.IPv4,    -- ^ its address after, another
    atOther :: !IP.IPv4,    -- ^ the throwing name's address, name 6
    atLater :: !IP.IPv4,    -- ^ name 6's address in the final phase
    atStake :: !Int
  }
  deriving Show

instance Arbitrary AnswerThenThrow where
  arbitrary = do
    atName  <- choose (1, 5)
    atOld   <- genIPv4
    atNew   <- genIPv4 `suchThat` (/= atOld)
    atOther <- genIPv4 `suchThat` (`notElem` [atOld, atNew])
    atLater <- genIPv4 `suchThat` (`notElem` [atOld, atNew, atOther])
    atStake <- choose (1, 100)
    return (AnswerThenThrow atName atOld atNew atOther atLater atStake)
  shrink at@AnswerThenThrow { atName, atStake } =
       [ at { atName = n } | n <- shrink atName, n >= 1 ]
    ++ [ at { atStake = s } | s <- shrink atStake, s >= 1 ]

prop_answers_outlive_a_throw :: AnswerThenThrow -> Property
prop_answers_outlive_a_throw AnswerThenThrow { atName, atOld, atNew, atOther, atLater, atStake } =
    counterexample (show (afterThrow, credits, observed))
  $ counterexample "the index after the throw" (Map.keysSet afterThrow === Set.fromList [key atNew, key atOther])
    .&&. counterexample "the pool's bucket through the throws" (credits === [credit testAllowance (Fresh 0) (mark 0)])
    .&&. Map.keysSet observed === Set.fromList [key atNew, key atLater]
  where
    key ip = IP.toSockAddr (IP.IPv4 ip, 0)
    pools  = Just [ (atStake, NonEmpty.fromList [Named atName 3001, Named 6 3001]) ]
    phase dns transient = Phase { phPools = pools, phDns = dns, phSrv = Map.empty,
                                  phTransient = transient, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
    initial = phase (Map.fromList [(atName, [atOld]), (6, [atOther])]) Set.empty
    failing = phase (Map.fromList [(atName, [atNew]), (6, [atOther])]) Set.empty
    final  = phase (Map.fromList [(atName, [atNew]), (6, [atLater])]) (Set.singleton atName)
    (afterThrow, credits, observed) = runSimOrThrow $ do
      -- the throwing name is the slowest, so every other answer lands first
      Harness { hApply, hAllowances, hThread, hThrow } <-
        newHarness wideCaps (\i -> if i == 6 then 0.5 else 0) 1000 1
      hApply initial
      withAsync hThread $ \_ -> do
        threadDelay 3
        -- the second phase, polled on the wake a toggle gives, throws at
        -- its last name and is retried every second
        hApply failing { phPools = Nothing }
        hThrow (Set.singleton 6)
        threadDelay 1
        hApply failing
        -- polled at 4 s, thrown at 4.5 s (name 6's delay), retried at 5.5 s
        -- (the retry interval): between, what was published stands, and the
        -- pool's bucket, marked here, is kept through every failed poll
        threadDelay 0.75
        mid <- atomically $ do
          buckets <- readTVar (paBuckets hAllowances)
          mapM_ (\(i, (_, tv)) -> writeTVar tv (mark i)) (IntMap.toList buckets)
          readTVar (paIndex hAllowances)
        threadDelay 2.25
        -- the next poll completes, the answering name kept as last known
        hApply final
        hThrow Set.empty
        threadDelay 3
        cs <- atomically $ do
          buckets <- readTVar (paBuckets hAllowances)
          mapM (\(_, (_, tv)) -> credit testAllowance (Fresh 0) <$> readTVar tv) (IntMap.toList buckets)
        idx <- readTVarIO (paIndex hAllowances)
        return (mid, cs, idx)

-- | The bounds, with the index settled: every pool's first 'cRelays'
-- entries, a service's targets in priority order each taking a slot; each
-- name's 'cAddresses' smallest addresses; and of all that the 'cEntries'
-- addresses the largest pools reach first, whatever order the answers
-- came in, a lower pool's address giving way to a higher pool's. Two
-- phases over the same pools, the second with other answers, so addresses
-- are replaced and cross the budget's edge on the way, each phase polled
-- once; the names' lookups take unequal times.
data CapsCase = CapsCase {
    ccCaps  :: Caps,
    ccPools :: [(Int, NonEmpty Relay)],
    ccDns   :: [(Map Int [IP.IPv4], Map Int [Target])],   -- ^ per phase
    ccSlow  :: Map Int DiffTime                             -- ^ per name
  }
  deriving Show

instance Arbitrary CapsCase where
  arbitrary = do
    caps  <- arbitrary
    n     <- choose (1, 6)
    pools <- vectorOf n $ (,) <$> choose (1, 100)
                             <*> (NonEmpty.fromList <$> (choose (1, 6) >>= \k -> vectorOf k genRelay))
    dns   <- vectorOf 2 $ do
      ips <- fmap (Map.fromList . concat) $ forM [1 .. 6] $ \i -> do
               present <- frequency [ (5, pure True), (1, pure False) ]
               addrs   <- choose (1, 5) >>= \k -> vectorOf k genIPv4
               return [ (i, addrs) | present ]
      srv <- fmap Map.fromList $ forM [1 .. 3] $ \i -> (,) i <$> (choose (0, 6) >>= \k -> vectorOf k genTarget)
      return (ips, srv)
    slow  <- Map.fromList <$> forM [1 .. 6] (\i -> (,) i . (/ 100) . fromIntegral <$> choose (0, 50 :: Int))
    return (CapsCase caps pools dns slow)
  shrink CapsCase { ccCaps, ccPools, ccDns, ccSlow } =
       [ CapsCase c ccPools ccDns ccSlow | c <- shrink ccCaps ]
    ++ [ CapsCase ccCaps ps ccDns ccSlow | ps <- shrinkList shrinkPool ccPools, not (null ps) ]
    ++ [ CapsCase ccCaps ccPools (take i ccDns ++ d' : drop (i + 1) ccDns) ccSlow
       | (i, d) <- zip [0 ..] ccDns, d' <- shrinkDns d ]
    ++ [ CapsCase ccCaps ccPools ccDns (Map.map (const 0) ccSlow) | any (> 0) (Map.elems ccSlow) ]
    where
      shrinkPool (w, rs) = [ (w, NonEmpty.fromList rs') | rs' <- shrinkList (const []) (NonEmpty.toList rs), not (null rs') ]
      shrinkDns (ips, srv) =
           [ (Map.fromList ips', srv) | ips' <- shrinkList shrinkIPs (Map.toList ips) ]
        ++ [ (ips, Map.fromList srv') | srv' <- shrinkList shrinkTargets (Map.toList srv) ]
      shrinkIPs (i, as)     = [ (i, as') | as' <- shrinkList (const []) as, not (null as') ]
      shrinkTargets (i, ts) = [ (i, ts') | ts' <- shrinkList (const []) ts ]

prop_caps :: CapsCase -> Property
prop_caps CapsCase { ccCaps = caps@Caps { cRelays, cAddresses, cEntries }, ccPools, ccDns, ccSlow } =
    counterexample (show (observed, expected))
  . classify relaysBound "a pool beyond the relays bound"
  . classify addressesCut "a name beyond the addresses bound"
  . classify budgetBinds "the budget binds"
  . classify (budgetBinds && unequal) "the budget binds with unequal lookup times"
  . classify srvPast "a service past the relays bound only"
  $ conjoin [ counterexample ("phase " ++ show i) (idx === ex .&&. got === want .&&. pol === [pw])
            | (i, (idx, got, pol), ex, (want, pw)) <- zip4 [0 :: Int ..] observed expected (zip lookups polled) ]
  where
    phases   = [ Phase { phPools = Just ccPools, phDns = ips, phSrv = srv,
                         phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
               | (ips, srv) <- ccDns ]
    expected = expectedIndices caps phases
    -- the lookups each poll makes: the services among a pool's first
    -- 'cRelays' entries and the names within the bounds, no others
    mems     = scanl (\m ph -> fst (pollPhase caps m ph)) (Memory Map.empty Map.empty) phases
    lookups  = [ Set.map Left (services caps ph) `Set.union` Set.map Right (snd (stages caps m ph))
               | (m, ph) <- zip mems phases ]
    -- the poll's traced counts: what the bounds left out (relays past
    -- 'cRelays', targets past it after expansion, a service's targets past
    -- it, a name's addresses past 'cAddresses'), addresses indexed, and
    -- addresses past the budget
    unbounded = expectedIndices caps { cEntries = maxBound } phases
    polled   = [ (cutOf m ph, Map.size ex, Map.size full - Map.size ex)
               | (m, ph, ex, full) <- zip4 mems phases expected unbounded ]
    excess k = max 0 (k - cRelays)
    cutOf m ph@Phase { phDns, phSrv } =
        sum [ excess (length rs) + excess (sum (map width (take cRelays rs)))
            | (_, rs0) <- Map.elems (expectedBig ph), let rs = NonEmpty.toList rs0 ]
      + sum [ excess (length (filter (isJust . tName) (Map.findWithDefault [] i phSrv)))
            | i <- Set.toList (services caps ph) ]
      + sum [ max 0 (Set.size (Set.fromList as) - cAddresses)
            | n <- Set.toList nms, Just as <- [Map.lookup n phDns] ]
      where
        (targets, nms) = stages caps m ph
        width (RelayAccessSRVDomain d) =
          sum [ length (Map.findWithDefault [] i targets) | i <- [1 .. 3 :: Int], srvDomain i == d ]
        width _ = 1
    srvPast  = or [ i `Set.notMember` Set.unions (map (services caps) phases)
                  | (_, rs) <- ccPools, Service i <- drop cRelays (NonEmpty.toList rs) ]
    -- the lookups of a poll, every name's twice over, well within
    settle   = 3 + 2 * sum (Map.elems ccSlow)
    -- one poll per phase, the second on the wake a toggle of the setting
    -- gives, so the index read is that poll's own patching, answer by
    -- answer, not a later poll's rebuild
    observed = runSimOrThrow $ do
      Harness { hApply, hAllowances, hThread, hAsked, hTraces } <-
        newHarness caps (\i -> Map.findWithDefault 0 i ccSlow) 1000 1
      mapM_ hApply (take 1 phases)
      withAsync hThread $ \_ -> forM (zip [0 :: Int ..] phases) $ \(i, ph) -> do
        atomically $ writeTVar hAsked Set.empty >> writeTVar hTraces []
        when (i > 0) $ hApply ph { phPools = Nothing } >> threadDelay 1
        hApply ph
        threadDelay settle
        (,,) <$> readTVarIO (paIndex hAllowances) <*> readTVarIO hAsked
             <*> ((\ts -> [ (c, n, u) | PoolRelaysPolled _ _ n _ c u <- ts ]) <$> readTVarIO hTraces)
    -- what binds, from the phases' data: more entries than the bound in
    -- some pool, a service's targets each counted; more addresses than the
    -- bound under some name; more addresses than the budget without it
    relaysBound  = or [ length rs + sum [ length (Map.findWithDefault [] i srv) | Service i <- NonEmpty.toList rs ] > cRelays
                      | (_, srv) <- ccDns, (_, rs) <- ccPools ]
    addressesCut = or [ length as > cAddresses | (ips, _) <- ccDns, as <- Map.elems ips ]
    budgetBinds  = any ((> cEntries) . Map.size) (expectedIndices caps { cEntries = maxBound } phases)
    unequal      = Set.size (Set.fromList (Map.elems ccSlow)) > 1

-- | The index never holds more than the budget, at any instant of a
-- schedule: a poll's first publication, a list change, and an answer's
-- routes with the eviction they cause each reach it in one transaction.
-- Every state the index takes is seen.
-- | No pool's addresses crowd another pool out of the index: larger pools
-- each resolving to many addresses, and smaller ones each with a literal
-- relay, under a budget of one address per listed pool, which the larger
-- pools' addresses alone exceed; every listed pool keeps an address, as
-- the index fills in rounds.
data Crowd = Crowd {
    crLarge :: [(Int, NonEmpty Int)],   -- ^ stake and names, of 1 to 6
    crSmall :: [(Int, IP.IPv4)],        -- ^ stake and the literal relay
    crDns   :: Map Int [IP.IPv4]        -- ^ each name's addresses
  }
  deriving Show

instance Arbitrary Crowd where
  arbitrary = do
    nl    <- choose (1, 4)
    large <- vectorOf nl $ (,) <$> choose (20, 40)
                               <*> (NonEmpty.fromList . nub <$> listOf1 (choose (1, 6)))
    ns    <- choose (1, 8)
    small <- vectorOf ns $ (,) <$> choose (5, 19) <*> genIPv4
    dns   <- Map.fromList <$> forM [1 .. 6] (\i -> (,) i . nub <$> (choose (3, 8) >>= \k -> vectorOf k genIPv4))
    return (Crowd large small dns)
  shrink Crowd { crLarge, crSmall, crDns } =
       [ Crowd l crSmall crDns | l <- shrinkList shrinkNames crLarge, not (null l) ]
    ++ [ Crowd crLarge s crDns | s <- shrinkList (const []) crSmall, not (null s) ]
    where
      shrinkNames (w, ns) = [ (w, NonEmpty.fromList ns') | ns' <- shrinkList (const []) (NonEmpty.toList ns), not (null ns') ]

prop_rounds_keep_every_pool :: Crowd -> Property
prop_rounds_keep_every_pool Crowd { crLarge, crSmall, crDns } =
  checkCoverage $
  forAllShrink (choose (length listed, everything + 1)) (filter (>= length listed) . shrink) $ \budget ->
    let caps     = wideCaps { cEntries = budget }
        expected = snd (pollPhase caps (Memory Map.empty Map.empty) phase)
    in counterexample (show (listed, budget, expected))
     . classify (length listed > length crLarge) "a smaller pool listed"
     . cover 1  (budget == length listed) "one address per pool"
     . cover 50 (budget > length listed && budget < everything) "the budget binds past the first round"
     . cover 1  (budget >= everything) "the budget does not bind"
     $ conjoin [ counterexample ("state " ++ show i ++ ": " ++ show idx)
                   (idx === expected .&&. conjoin [ counterexample ("position " ++ show p) (any (p `elem`) (Map.elems idx))
                                                  | p <- listed ])
               | (i, idx) <- zip [0 :: Int ..] (states caps) ]
  where
    pools  = [ (w, fmap (`Named` 3001) ns) | (w, ns) <- crLarge ]
          ++ [ (w, Literal ip 3001 :| []) | (w, ip) <- crSmall ]
    phase  = Phase { phPools = Just pools, phDns = crDns, phSrv = Map.empty,
                     phTransient = Set.empty, phSrvTransient = Set.empty, phTypeTransient = Set.empty }
    listed = [0 .. Map.size (expectedBig phase) - 1]
    -- the distinct addresses of all pools, the budget that no longer binds
    everything = Map.size (snd (pollPhase wideCaps (Memory Map.empty Map.empty) phase))
    -- every state the index takes once the first poll has learnt every
    -- name: the next polls' first publications from what is known, their
    -- contributions and patches
    states caps = runSimOrThrow $ do
      Harness { hApply, hAllowances, hThread } <- newHarness caps (const 0) 1 1
      hApply phase
      seen <- newTVarIO []
      let watch prev = do
            idx <- atomically $ do
              idx <- readTVar (paIndex hAllowances)
              check (idx /= prev)
              modifyTVar seen (idx :)
              return idx
            watch idx
      withAsync hThread $ \_ -> do
        threadDelay 1
        idx0 <- readTVarIO (paIndex hAllowances)
        atomically $ modifyTVar seen (idx0 :)
        withAsync (watch idx0) $ \_ -> threadDelay 2
      reverse <$> readTVarIO seen

prop_index_bounded :: Schedule -> Caps -> Property
prop_index_bounded (Schedule phases) caps@Caps { cEntries } =
    withNumTests 1000
  . checkCoverage
  . counterexample (show (sizes, cEntries))
  . cover 20 binds "the budget binds"
  . cover 20 (not binds) "the budget does not bind"
  $ counterexample "a state over the budget" (all (<= cEntries) sizes)
    .&&. conjoin [ counterexample ("phase " ++ show i) (idx === ex)
                 | (i, idx, ex) <- zip3 [0 :: Int ..] settled (expectedIndices caps phases) ]
  where
    binds = any ((> cEntries) . Map.size) (expectedIndices caps { cEntries = maxBound } phases)
    -- one poll per phase, woken by a toggle of the setting, and no retry,
    -- so the index read at the settle is that poll's own patching, and no
    -- poll straddles a phase change
    (sizes, settled) = runSimOrThrow $ do
      Harness { hApply, hAllowances, hThread } <- newHarness caps (const 0) 1000 1000
      seen <- newTVarIO []
      let watch prev = do
            idx <- atomically $ do
              idx <- readTVar (paIndex hAllowances)
              check (idx /= prev)
              modifyTVar seen (Map.size idx :)
              return idx
            watch idx
      mapM_ hApply (take 1 phases)
      st <- withAsync hThread $ \_ ->
        withAsync (watch Map.empty) $ \_ ->
          forM (zip [0 :: Int ..] phases) $ \(i, ph) -> do
            when (i > 0) $ hApply ph { phPools = Nothing } >> threadDelay 1
            hApply ph
            threadDelay 3
            readTVarIO (paIndex hAllowances)
      sz <- readTVarIO seen
      return (sz, st)

-- | The index key of an IPv4 address a dual-stack socket presents as
-- IPv4-mapped IPv6 is the IPv4 address's own key; any other address keeps
-- its form with its port dropped, an IPv6 address its flow label and scope
-- as well.
prop_key_unmaps :: Property
prop_key_unmaps =
  checkCoverage $
  forAllShrink genIPv4 shrinkIPv4 $ \ip ->
  forAllShrink genIPv6 shrinkIPv6 $ \ip6 ->
  forAllShrink (choose (1, 65535 :: Int)) shrink $ \p ->
  forAllShrink (choose (1, 1048575 :: Int)) shrink $ \fl ->
  forAllShrink (choose (1, 4294967295 :: Int)) shrink $ \sc ->
    let port   = fromIntegral p
        plain  = IP.toSockAddr (IP.IPv4 ip, port)
        mapped = IP.toSockAddr (IP.IPv6 (IP.ipv4ToIPv6 ip), port)
        v6     = IP.toSockAddr (IP.IPv6 ip6, port)
        -- with the flow label and scope an accepting socket may carry
        scoped = case v6 of
                      SockAddrInet6 pt _ h _ -> SockAddrInet6 pt (fromIntegral fl) h (fromIntegral sc)
                      other                  -> other
        mappedScoped = case mapped of
                      SockAddrInet6 pt _ h _ -> SockAddrInet6 pt (fromIntegral fl) h (fromIntegral sc)
                      other                  -> other
        near   = length (filter id (zipWith (/=) (take 6 (IP.fromIPv6 ip6)) mappedPrefix)) == 1
    in     cover 30 near       "IPv6 one word off the mapped prefix"
         . cover 30 (not near) "IPv6 far from the mapped prefix"
         $ counterexample "mapped" (sockAddrWithoutPort mapped === sockAddrWithoutPort plain)
      .&&. counterexample "mapped scoped" (sockAddrWithoutPort mappedScoped === IP.toSockAddr (IP.IPv4 ip, 0))
      .&&. counterexample "plain"  (sockAddrWithoutPort plain  === IP.toSockAddr (IP.IPv4 ip, 0))
      .&&. counterexample "v6"     (sockAddrWithoutPort v6     === IP.toSockAddr (IP.IPv6 ip6, 0))
      .&&. counterexample "scoped" (sockAddrWithoutPort scoped === IP.toSockAddr (IP.IPv6 ip6, 0))
  where
    shrinkIPv4 ip = [ IP.toIPv4 os | os <- shrink (IP.fromIPv4 ip), length os == 4, all octet os ]
    octet o = o >= 0 && o <= 255
    -- any IPv6 address but an IPv4-mapped one, half of them one word off
    -- the mapped prefix ::ffff:0:0/96 (::a.b.c.d, ::1, ::fffe:a.b.c.d, ...)
    genIPv6 = oneof [genFar, genNear]
    genFar = do
      ws5 <- vectorOf 5 (choose (0, 65535))
      w5  <- choose (0, 65534)
      ws2 <- vectorOf 2 (choose (0, 65535))
      return (IP.toIPv6 (ws5 ++ [w5] ++ ws2))
    genNear = do
      i  <- choose (0, 5)
      w  <- oneof [ choose (0, 65535), elements [0, 1, 0xfffe, 0xffff] ]
              `suchThat` (/= mappedPrefix !! i)
      lo <- vectorOf 2 (choose (0, 65535))
      return (IP.toIPv6 (take i mappedPrefix ++ [w] ++ drop (i + 1) mappedPrefix ++ lo))
    mappedPrefix = [0, 0, 0, 0, 0, 0xffff]
    shrinkIPv6 ip6 = [ IP.toIPv6 ws | ws <- shrink (IP.fromIPv6 ip6), length ws == 8
                                    , all (\w -> w >= 0 && w <= 65535) ws
                                    , take 6 ws /= [0, 0, 0, 0, 0, 0xffff] ]
