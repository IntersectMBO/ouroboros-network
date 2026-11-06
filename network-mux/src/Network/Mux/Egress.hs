{-# LANGUAGE BangPatterns          #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TypeFamilies          #-}

module Network.Mux.Egress
  ( muxer
  , Lane (..)
  , laneName
  , LaneEgress (..)
  , ChargeSink
  , Lanes (..)
    -- * The write lock
  , WriteLock
  , newWriteLock
  , withWriteLock
  , LockStatus (..)
  , LockState (..)
  , lockFree
  , lockTake
  , lockArrive
  , lockLeave
  , lockRelease
  , lockBreak
    -- $egress
    -- $servicingsSemantics
  , EgressQueue
  , TranslocationServiceRequest (..)
  , Wanton (..)
  , egressSoftBufferLimit
  , newWanton
  ) where

import Control.Monad
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.Map.Strict qualified as Map

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI hiding (timeout)
import Control.Tracer (Tracer, traceWith)

import Data.Char (toLower)

import Network.Mux.Counters (Counters, countGateTimeout)
import Network.Mux.Egress.Bucket (Bucket, BucketHandle, GrantSource (..),
           awaitGrantCharged, awaitGrantWaited, takeOnCredit)
import Network.Mux.Timeout
import Network.Mux.Trace (Error (SDUWriteTimeout))
import Network.Mux.Types

-- $servicingsSemantics
-- = Desired Servicing Semantics
--
--  == /Constructing Fairness/
--
--   In this context we are defining fairness as:
--    - no starvation
--    - when presented with equal demand (from a selection of mini
--      protocols) deliver "equal" service.
--
--   Equality here might be in terms of equal service rate of
--   requests (or segmented requests) and/or in terms of effective
--   (SDU) data rates.
--
--
--  Notes:
--
--   1) It is assumed that (for a given peer) that bulk delivery of
--      blocks (i.e. in recovery mode) and normal, interactive,
--      operation (e.g. chain following) are mutually exclusive. As
--      such there is no requirement to create a notion of
--      prioritisation between such traffic.
--
--   2) We are assuming that the underlying TCP/IP bearer is managed
--      so that individual Mux-layer PDUs are paced. a) this is necessary
--      to mitigate head-of-line blocking effects (i.e. arbitrary
--      amounts of data accruing in the O/S kernel); b) ensuring that
--      any host egress data rate limits can be respected / enforced.
--
--  == /Current Caveats/
--
--  1) Not considering how mini-protocol associations are constructed
--     (depending on deployment model this might be resolved within
--     the instantiation of the peer relationship)
--
--  2) Not yet considered notion of orderly termination - this not
--     likely to be used in an operational context, but may be needed
--     for test harness use.
--
--  == /Principle of Operation/
--
--
--  Egress direction (mini protocol instance to remote peer)
--
--  The request for service (the demand) from a mini protocol is
--  encapsulated in a `Wanton`, such `Wanton`s are placed in a (finite)
--  queue (e.g TBMQ) of `TranslocationServiceRequest`s.
--

-- $egress
-- = Egress Path
--
-- > ┌───────────┐ ┌───────────┐ ┌───────────┐ ┌───────────┐ Every mode per miniprotocol
-- > │ muxDuplex │ │ muxDuplex │ │ muxDuplex │ │ muxDuplex │ has a dedicated thread which
-- > │ Initiator │ │ Responder │ │ Initiator │ │ Responder │ will send ByteStrings of CBOR
-- > │ ChainSync │ │ ChainSync │ │ BlockFetch│ │ BlockFetch│ encoded data.
-- > └─────┬─────┘ └─────┬─────┘ └─────┬─────┘ └─────┬─────┘
-- >       │             │             │             │
-- >       │             │             │             │
-- >       ╰─────────────┴──────┬──────┴─────────────╯
-- >                            │
-- >                     application data
-- >                            │
-- >                         ░░░▼░░
-- >                         ░│  │░ For a given Mux Bearer there is one egress queue
-- >                         ░│ci│░ per lane in use, shared among the lane's
-- >                         ░│cr│░ miniprotocols. To ensure fairness each miniprotocol
-- >                         ░└──┘░ can at most have one message in its queue, see
-- >                         ░░░│░░ Desired Servicing Semantics.
-- >                           ░│░
-- >                       ░░░░░▼░░░
-- >                       ░┌─────┐░ Each egress queue is served by a dedicated thread
-- >                       ░│ mux │░ which chops up the CBOR data into MuxSDUs with at
-- >                       ░└─────┘░ most sduSize bytes of data in them.
-- >                       ░░░░│░░░░
-- >                          ░│░ MuxSDUs
-- >                          ░│░
-- >                  ░░░░░░░░░▼░░░░░░░░░░
-- >                  ░┌────────────────┐░
-- >                  ░│ Bearer.write() │░ Mux Bearer implementation specific write
-- >                  ░└────────────────┘░
-- >                  ░░░░░░░░░│░░░░░░░░░░
-- >                           │ ByteStrings
-- >                           ▼
-- >                           ●

type EgressQueue m = StrictTBQueue m (TranslocationServiceRequest m)

-- | Which egress lane an SDU travels in. 'Direct' is the node's own requests:
-- charged to the budget on credit, never waiting for tokens, though it waits
-- at the writability gate and for the write lock like every lane. 'Slice' is
-- a reserved share with its own bucket, also charged to the budget.
-- 'Scheduled' is what the node serves, ranked in the budget's bucket.
data Lane = Direct | Slice | Scheduled
  deriving (Eq, Ord, Show, Enum, Bounded)

laneName :: Lane -> String
laneName = map toLower . show

-- | The lock the lanes of a bearer write through: free, held by the lane
-- writing, or broken by a write that did not complete.
data LockStatus = LockFree | LockHeld | LockBroken
  deriving (Eq, Show)

-- | The lock's status and the lanes waiting for it, the first to arrive
-- first.
data LockState k = LockState {
    lsStatus  :: !LockStatus,
    lsWaiting :: ![k]
  }
  deriving (Eq, Show)

lockFree :: LockState k
lockFree = LockState LockFree []

-- | Take the lock: only when it is free, and no other lane arrived before.
lockTake :: Eq k => k -> LockState k -> Maybe (LockState k)
lockTake _ (LockState LockFree [])                 = Just (LockState LockHeld [])
lockTake k (LockState LockFree (k' : ks)) | k == k' = Just (LockState LockHeld ks)
lockTake _ _                                       = Nothing

-- | Join the lanes waiting, behind those already there.
lockArrive :: Eq k => k -> LockState k -> LockState k
lockArrive k st@(LockState status ks)
  | k `elem` ks = st
  | otherwise   = LockState status (ks ++ [k])

-- | Give up waiting.
lockLeave :: Eq k => k -> LockState k -> LockState k
lockLeave k (LockState status ks) = LockState status (filter (/= k) ks)

-- | The write completed: the lock is for the lane waiting longest.
lockRelease :: LockState k -> LockState k
lockRelease (LockState _ ks) = LockState LockFree ks

-- | The write did not complete: no lane takes the lock again.
lockBreak :: LockState k -> LockState k
lockBreak (LockState _ ks) = LockState LockBroken ks

newtype WriteLock m k = WriteLock (StrictTVar m (LockState k))

newWriteLock :: MonadSTM m => m (WriteLock m k)
newWriteLock = WriteLock <$> newTVarIO lockFree

-- | Run a write of lane @k@ with the lock held. The lanes take the lock in
-- the order they came for it, so a lane which wrote and comes again writes
-- after every lane that waited meanwhile. A write that throws, or is
-- cancelled, leaves the lock broken: part of an SDU may be on the wire, and
-- nothing is to follow it. The lanes waiting stay blocked until the mux,
-- failing with the write, cancels them.
withWriteLock :: (MonadSTM m, MonadMask m, Eq k) => WriteLock m k -> k -> m a -> m a
withWriteLock (WriteLock var) k write =
  mask $ \restore -> do
    took <- atomically $ stateTVar var $ \st ->
              case lockTake k st of
                   Just st' -> (True, st')
                   Nothing  -> (False, lockArrive k st)
    -- blocked under the mask, the wait is interruptible, and a transaction
    -- that commits is not interrupted: the lane has left the queue, or holds
    -- the lock
    unless took $
      atomically (readTVar var >>= maybe retry (writeTVar var) . lockTake k)
        `onException` atomically (modifyTVar var (lockLeave k))
    r <- restore write `onException` atomically (modifyTVar var lockBreak)
    atomically (modifyTVar var lockRelease)
    return r

-- | What a lane's muxer does before writing a batch.
data LaneEgress m =
    Unscheduled
  | Credit     !(Bucket m)                      -- ^ 'Direct': the budget, on credit
  | Reserved   !(BucketHandle m) !(Bucket m)    -- ^ 'Slice': its bucket or the budget's idle
                                                --   capacity; the former charged on credit
  | Scheduled_ !(BucketHandle m)                -- ^ 'Scheduled': the budget, ranked; what
               !(StrictTVar m (ChargeSink m))   --   a batch carried is handed to the sink

-- | Where the scheduled lane reports what a batch carries: bytes per
-- mini-protocol, SDU headers included, and when, in the transaction that
-- grants the batch, so the rank rule asked by the next grant already sees
-- it. The whole batch is reported at once, since its rank was chosen for
-- all of it. The policy that installs it decides what counts against which
-- allowance; the mux only reports. Direct and slice batches are never
-- reported, so what rides those lanes is never charged.
type ChargeSink m = Time -> Map.Map MiniProtocolNum Int -> STM m ()

-- | A bearer's egress queues, one per lane in use, and the lane of each
-- mini-protocol. An unscheduled mux has one queue and every SDU goes to it.
data Lanes m = Lanes {
    laneQueue :: Lane -> EgressQueue m,
    laneOf    :: MiniProtocolNum -> MiniProtocolDir -> Lane,
    laneAll   :: [(Lane, EgressQueue m)]
  }

-- | A TranslocationServiceRequest is a demand for the translocation
--  of a single mini-protocol message. This message can be of
--  arbitrary (yet bounded) size. This multiplexing layer is
--  responsible for the segmentation of concrete representation into
--  appropriate SDU's for onward transmission.
data TranslocationServiceRequest m =
     TLSRDemand !MiniProtocolNum !MiniProtocolDir !(Wanton m)

-- | A Wanton represent the concrete data to be translocated, note that the
--  TVar becoming empty indicates that the last fragment of the data has been
--  taken by a muxer, and 'held' reaching zero that the muxer has written it.
data Wanton m = Wanton {
    want :: !(StrictTVar m BL.ByteString),
    held :: !(EgressVar m)
    -- ^ the mini-protocol's standing: batches a muxer has taken some of its
    -- bytes into and not yet written, and the bytes written for it, counted
    -- in the write that releases a batch
  }

-- | An empty 'Wanton' on the mini-protocol's @held@.
newWanton :: MonadSTM m => EgressVar m -> m (Wanton m)
newWanton held = do
    want <- newTVarIO BL.empty
    return Wanton { want, held }

-- | A soft limit on the egress buffer ('Wanton') size, 0x3ffff bytes, one
-- short of 256 KiB. A mini-protocol's send appends to its buffer only while
-- the buffer holds fewer bytes, and forces its message's encoding up to it,
-- to a chunk boundary; the one limit bounds both by design: the check counts
-- the buffer no further, and a message within it is admitted whole and
-- forced whole. A sender blocked behind the limit holds its buffer, the
-- limit's worth and more, and the forced prefix of the message it waits
-- with, so a channel's forced footprint is up to about twice the limit.
--
-- There is no hard limit: an investigation showed that one would only limit
-- the performance of data-intensive mini-protocols, and the mux is already
-- fair when the bandwidth is limited. See issue #5271.
--
egressSoftBufferLimit :: Int64
egressSoftBufferLimit = 0x3ffff


-- | Process the messages of a lane's mini protocols: its queue is a
-- shared FIFO that contains the items of work. This is processed so
-- that each active demand gets a `maxSDU`s work of data processed
-- each time it gets to the front of the queue
muxer
    :: forall m void.
       ( MonadAsync m
       , MonadDelay m
       , MonadFork m
       , MonadMask m
       , MonadThrow (STM m)
       , MonadTimer m
       )
    => EgressQueue m
    -> Tracer m BearerTrace
    -> Maybe (Counters m)
    -- ^ the node's counters, for a gate that times out
    -> LaneEgress m
    -> Bearer m
    -> m void
muxer egressQueue tracer counters laneEgress
      Bearer { writeMany, sduSize, batchSize, egressInterval, awaitWritable } =
    withTimeoutSerial $ \timeout ->
    -- The loop runs masked, so a count means bytes handed to the kernel:
    -- nothing lands between the write's return and the count. A
    -- cancellation lands in the write, where the bearer's timeout lands
    -- too, or in the bearer's tail once the kernel has the bytes, which
    -- leaves that batch uncounted on a mux that is ending anyway, or at the
    -- loop's other blocking points: the queue read, the writability gate,
    -- the wait for a grant and the poll delay. The write runs unmasked to
    -- work around an io-sim bug: a timeout under a mask leaks its exception
    -- past its frame when the timed call finishes as the timer fires
    -- (IntersectMBO/io-sim#269), which GHC retracts; once that is fixed the
    -- unmask can go, the write blocking interruptibly under the mask as the
    -- queue read does. Masked once, outside the loop, a batch pays the one
    -- unmask application.
    mask $ \unmask -> batch timeout unmask 0
  where
    -- one batch, then the next, carrying how long the batch took to write,
    -- for the bearer's standing in the budget's counters
    batch :: TimeoutFn m -> (forall a. m a -> m a) -> DiffTime -> m void
    batch timeout unmask !wrote = do
      start <- getMonotonicTime
      -- the demand and its fragment in one transaction: between the two the
      -- queue would read empty with nothing held, and a drain waiting for
      -- both would let the mux go with the fragment unsent
      (mpc, md, d, sdu) <- atomically $ do
        TLSRDemand mpc md d <- readTBQueue egressQueue
        sdu <- takeSingleWanton egressQueue sduSize mpc md d True
        return (mpc, md, d, sdu)
      (sdus, len, perProtocol, taken) <- buildBatch sdu mpc md d
      -- the batch, and each mini-protocol it carries, released once written,
      -- and the protocol's bytes counted in the same write: the count rides
      -- a variable the release updates anyway, so it costs no update of its
      -- own
      let release =
            forM_ taken $ \(key, w) ->
              let n = fromIntegral (Map.findWithDefault 0 key perProtocol)
              in modifyTVar (held w) (\(EgressState h s) -> EgressState (h - 1) (s + n))

      -- Scheduled egress: a batch is written only once the bearer is writable
      -- AND its lane has the bytes -- granted by the budget's bucket or the
      -- slice's, or, for the node's own requests, taken on credit once
      -- written. A bearer whose peer is not draining never consumes tokens.
      -- Each lane ends at the instant the write may start.
      t2 <- case laneEgress of
           Unscheduled -> getMonotonicTime
           Credit _ -> gate timeout >> getMonotonicTime
           Reserved slice budget -> do
             t0 <- getMonotonicTime
             gate timeout
             t1 <- getMonotonicTime
             -- the slice's own share, charged to the budget on credit in the
             -- same transaction, or the budget's idle capacity
             void $ awaitGrantWaited (Just budget) (t1 `diffTime` t0) wrote slice len
             getMonotonicTime
           Scheduled_ bucketHandle chargeVar -> do
             let chargeNow t = do
                   sink <- readTVar chargeVar
                   sink t (Map.mapKeysWith (+) fst perProtocol)
             t0 <- getMonotonicTime
             gate timeout
             t1 <- getMonotonicTime
             -- charged in the grant's transaction, so connections sharing
             -- an allowance see each other's spending at once
             source <- awaitGrantCharged Nothing (t1 `diffTime` t0) wrote chargeNow bucketHandle len
             t2 <- getMonotonicTime
             traceWith tracer (TraceEgressGrant len (t1 `diffTime` t0) (t2 `diffTime` t1)
                                                (source == FromFloor))
             return t2
      -- A write that throws, part of the batch sent or none, is not counted,
      -- and the credit lane does not charge it; a grant's charge, made as
      -- the batch was granted, stands: the connection is gone with it.
      unmask (void (writeMany tracer timeout sdus))
      end <- getMonotonicTime
      -- one transaction after every write: the release, which counts the
      -- bytes, the credit charge (bytes handed to the kernel; the scheduled
      -- lane's allowance was charged at its grant) and whether there is more
      -- to send
      empty <- atomically $ do
        release
        case laneEgress of
             Credit budget -> takeOnCredit budget end len
             _             -> return ()
        isEmptyTBQueue egressQueue
      when empty $ do
        let delta = diffTime end start
        threadDelay (egressInterval - delta)
      batch timeout unmask (end `diffTime` t2)

    -- the writability gate; a timeout there is counted before it kills the mux
    gate :: TimeoutFn m -> m ()
    gate timeout =
      awaitWritable tracer timeout `catch` \e -> do
        case fromException e of
             Just SDUWriteTimeout -> atomically (countGateTimeout counters)
             _                    -> return ()
        throwIO (e :: SomeException)
    maxSDUsPerBatch :: Int
    maxSDUsPerBatch = 100

    sduLength :: SDU -> Int
    sduLength sdu = fromIntegral msHeaderLength + fromIntegral (msLength sdu)

    -- Build a batch of SDUs to submit in one go to the bearer.
    -- The egress queue is still processed one SDU at the time
    -- to ensure that we don't cause starvation.
    -- The batch size is either limited by the bearer
    -- (e.g the SO_SNDBUF for Socket) or number of SDUs.
    --
    -- Returns the SDUs in order, their length with headers, and that length
    -- per mini-protocol and direction, and the mini-protocols held with
    -- their keys, all accumulated as the batch is built so nothing walks it
    -- again.
    buildBatch :: SDU -> MiniProtocolNum -> MiniProtocolDir -> Wanton m
               -> m ([SDU], Int, Map.Map (MiniProtocolNum, MiniProtocolDir) Int,
                     [((MiniProtocolNum, MiniProtocolDir), Wanton m)])
    buildBatch sdu0 mpc0 md0 w0 = go [sdu0] 1 len0 (Map.singleton key0 len0) [(key0, w0)]
     where
      len0 = sduLength sdu0
      key0 = (mpc0, md0)
      go sdus !n !len per taken
        | n >= maxSDUsPerBatch || len >= batchSize = return (reverse sdus, len, per, taken)
        | otherwise = do
            demand_m <- atomically $ tryReadTBQueue egressQueue
            case demand_m of
                 Just (TLSRDemand mpc md d) -> do
                   -- a mini-protocol is held once per batch, at its first SDU
                   let key   = (mpc, md)
                       first = Map.notMember key per
                   sdu <- processSingleWanton egressQueue sduSize mpc md d first
                   let !l = sduLength sdu
                   go (sdu:sdus) (n + 1) (len + l) (Map.insertWith (+) key l per)
                      (if first then (key, d) : taken else taken)
                 Nothing -> return (reverse sdus, len, per, taken)

-- | Pull a `maxSDU`s worth of data out out the `Wanton` - if there is
-- data remaining requeue the `TranslocationServiceRequest` (this
-- ensures that any other items on the queue will get some service
-- first.
processSingleWanton :: MonadSTM m
                    => EgressQueue m
                    -> SDUSize
                    -> MiniProtocolNum
                    -> MiniProtocolDir
                    -> Wanton m
                    -> Bool         -- ^ the batch's first SDU of this mini-protocol
                    -> m SDU
processSingleWanton egressQueue sduSize mpc md wanton first =
    atomically (takeSingleWanton egressQueue sduSize mpc md wanton first)

-- | 'processSingleWanton' as a transaction.
takeSingleWanton :: MonadSTM m
                 => EgressQueue m
                 -> SDUSize
                 -> MiniProtocolNum
                 -> MiniProtocolDir
                 -> Wanton m
                 -> Bool
                 -> STM m SDU
takeSingleWanton egressQueue (SDUSize sduSize)
                 mpc md wanton first = do
    blob <- do
      -- extract next SDU
      d <- readTVar (want wanton)
      let (frag, rest) = BL.splitAt (fromIntegral sduSize) d
      -- if more to process then enqueue remaining work
      if BL.null rest
        then writeTVar (want wanton) BL.empty
        else do
          -- Note that to preserve bytestream ordering within a given
          -- miniprotocol the readTVar and writeTVar operations
          -- must be inside the same STM transaction.
          writeTVar (want wanton) rest
          writeTBQueue egressQueue (TLSRDemand mpc md wanton)
      -- held until written, once per batch: the muxer releases it after
      -- the write
      when first $ modifyTVar (held wanton) (\es -> es { esHeld = esHeld es + 1 })
      -- return data to send
      pure frag
    let sdu = SDU {
                msHeader = SDUHeader {
                    mhTimestamp = RemoteClockModel 0,
                    mhNum       = mpc,
                    mhDir       = md,
                    mhLength    = fromIntegral $ BL.length blob
                  },
                msBlob = blob
              }
    return sdu
    --paceTransmission tNow
