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
  , maxSDUsPerBatch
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
           Wrote (..), awaitGrantCharged, awaitGrantWaited, takeOnCredit)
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
-- mini-protocol, SDU headers included, the granted rank and the time of the
-- grant, in the transaction that grants the batch, so the next grant's rank
-- rule sees it. The whole batch is reported at once, since its rank was chosen for
-- all of it. The policy that installs it decides what counts against which
-- allowance; the mux only reports. Direct and slice batches are never
-- reported, so what rides those lanes is never charged.
type ChargeSink m = Time -> Rank -> Map.Map MiniProtocolNum Int -> STM m ()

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

-- | An entry owns one increment of 'esHeld' on 'protocolState', released
-- by 'completeBatch' after a successful write. Its byte count includes SDU
-- headers. Further SDUs of the same protocol and direction add bytes to the
-- entry without taking another hold.
data BatchProtocol m = BatchProtocol {
    protocolState :: !(EgressVar m),
    protocolBytes :: !Int
  }

data Batch m = Batch {
    -- SDUs are accumulated in reverse; buildBatch returns them in wire order.
    batchSDUs      :: [SDU],
    batchBytes     :: !Int,
    batchProtocols :: !(Map.Map (MiniProtocolNum, MiniProtocolDir) (BatchProtocol m))
  }

emptyBatch :: Batch m
emptyBatch = Batch [] 0 Map.empty

-- | Add an `SDU` to a `Batch`.
--
-- NOTE: the `key` and `len` arguments could be derived from `SDU`, but we
-- are passing them directly since they are already evaluated at the call
-- site.
addToBatch :: (MiniProtocolNum, MiniProtocolDir)
           -> SDU
           -> Int
           -- ^ SDU size including the header
           -> BatchProtocol m
           -> Batch m
           -> Batch m
addToBatch
  key sdu len
  batchProtocol
  Batch {
    batchSDUs,
    batchBytes,
    batchProtocols
  }
  =
  Batch {
    batchSDUs      = sdu : batchSDUs,
    batchBytes     = batchBytes + len,
    batchProtocols = Map.insert key batchProtocol batchProtocols
  }


-- | Build a batch of SDUs to submit in one go to the bearer. The egress
-- queue is processed one SDU at a time to ensure that we don't cause
-- starvation. The batch size is limited by the bearer (e.g. the SO_SNDBUF
-- for Socket) or the number of SDUs.
--
-- Each SDU is taken in its own transaction. Every protocol entry owns one
-- hold, acquired by 'takeIntoBatch' in the transaction that first takes
-- its bytes. Both exit paths preserve those entries for 'completeBatch'.
--
-- Although 'withBatch' has the @with@ prefix, it does not release the holds
-- when the continuation throws, and must not: the batch was not (fully)
-- written, and a release would let a mini-protocol job waiting for 'esHeld'
-- to reach zero report success.  A synchronous exception fails the mux; an
-- asynchronous one only arrives when the mux is already being torn down.
withBatch :: forall m a b.
             ( MonadMonotonicTime m
             , MonadSTM m
             )
          => EgressQueue m
          -> SDUSize
          -> Int
          -- ^ stop after reaching this many bytes, including SDU headers.
          -> (Time -> Batch m -> STM m b)
          -- ^ completion callback
          -> (Batch m -> m a)
          -- ^ continuation to run once a batch is formed. That's where the
          -- socket write is scheduled.
          -> m (Time, a, b)
withBatch egressQueue sduSize batchSize completeHook k = do
    batch <- buildBatch
    a <- k batch
    end <- getMonotonicTime
    atomically $ do
      completeBatch batch
      b <- completeHook end batch
      return (end, a, b)
  where
    buildBatch :: m (Batch m)
    buildBatch = do
        batch <- atomically $ do
          demand <- readTBQueue egressQueue
          takeIntoBatch emptyBatch demand
        go 1 batch
      where
        finish :: Batch m -> Batch m
        finish b = b { batchSDUs = reverse (batchSDUs b) }

        go :: Int -> Batch m -> m (Batch m)
        go !n batch
          | n >= maxSDUsPerBatch
          = return (finish batch)

          | batchBytes batch >= batchSize
          = return (finish batch)

          | otherwise = do
              next <- atomically $ do
                demand <- tryReadTBQueue egressQueue
                traverse (takeIntoBatch batch) demand
              case next of
                 Just batch' -> go (n + 1) batch'
                 Nothing     -> return (finish batch)

        -- The caller dequeues the demand in this transaction too: it
        -- reserves room for requeueing the remainder, and prevents a drain
        -- from seeing an empty queue before the fragment is held.
        -- Recording a new protocol and incrementing its held count always
        -- happen together, including for the batch's first SDU.
        takeIntoBatch
            :: Batch m
            -> TranslocationServiceRequest m
            -> STM m (Batch m)
        takeIntoBatch batch@Batch { batchProtocols }
                      (TLSRDemand mpc md w) = do
            sdu <- takeSingleWanton egressQueue sduSize mpc md w
            let key = (mpc, md)
                !bytes = sduLength sdu
            batchProtocol <- case Map.lookup key batchProtocols of
               Nothing -> do
                 -- We are inserting a new key (miniProtocolNum,
                 -- miniProtocolDir) into the batch, thus increment the
                 -- `esHeld` in `EgressState`
                 modifyTVar (held w) $ \es -> es { esHeld = esHeld es + 1 }
                 return (BatchProtocol (held w) bytes)
               Just p -> return $! p { protocolBytes = protocolBytes p + bytes }
            return $! addToBatch key sdu bytes batchProtocol batch
          where
            sduLength :: SDU -> Int
            sduLength sdu = fromIntegral msHeaderLength + fromIntegral (msLength sdu)

    -- | Release each hold and count its bytes in the same transaction,
    -- once the whole batch has been written.
    completeBatch :: Batch m -> STM m ()
    completeBatch Batch { batchProtocols } =
        forM_ batchProtocols $ \BatchProtocol { protocolState, protocolBytes } ->
          modifyTVar protocolState $ \EgressState { esHeld, esSent } ->
            EgressState { esHeld = esHeld - 1,
                          esSent = esSent + fromIntegral protocolBytes }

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

-- | The most SDUs the muxer puts in one batch, whatever the bearer's
-- 'batchSize'.
--
maxSDUsPerBatch :: Int
maxSDUsPerBatch = 100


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
    mask $ \unmask -> batch timeout unmask NoWrite
  where
    completionHook :: Time -> Batch m -> STM m Bool
    completionHook = \end Batch { batchBytes = len } -> do
      case laneEgress of
        Credit budget -> takeOnCredit budget end len
        _             -> return ()
      isEmptyTBQueue egressQueue

    -- one batch, then the next, carrying the rank the batch was granted at
    -- and how long it took to write, for the bearer's standing in the
    -- budget's counters
    batch :: TimeoutFn m -> (forall a. m a -> m a) -> Wrote -> m void
    batch timeout unmask !wrote = do
      start <- getMonotonicTime
      (end, (t2, rank_m), empty) <-
        withBatch egressQueue sduSize batchSize completionHook $
          \Batch { batchSDUs = sdus, batchBytes = len, batchProtocols } -> do

          -- Scheduled egress: a batch is written only once the bearer is
          -- writable AND its lane has the bytes -- granted by the budget's
          -- bucket or the slice's, or, for the node's own requests, taken on
          -- credit once written. A bearer whose peer is not draining never
          -- consumes tokens. Each lane ends at the instant the write may
          -- start.
          granted <- case laneEgress of
             Unscheduled -> (\t -> (t, Nothing)) <$> getMonotonicTime

             Credit _    -> gate timeout
                         >> (\t -> (t, Nothing)) <$> getMonotonicTime

             Reserved slice budget -> do
               t0 <- getMonotonicTime
               gate timeout
               t1 <- getMonotonicTime
               -- the slice's own share, charged to the budget on credit in the
               -- same transaction, or the budget's idle capacity
               (_, rank) <- awaitGrantWaited (Just budget) (t1 `diffTime` t0) wrote slice len
               t2 <- getMonotonicTime
               return (t2, Just rank)

             Scheduled_ bucketHandle chargeVar -> do
               let chargeNow :: Time -> Rank -> STM m ()
                   chargeNow now rank = do
                     sink <- readTVar chargeVar
                     sink now rank $ Map.foldlWithKey'
                                     (\m (miniProtocolNum, _) BatchProtocol { protocolBytes } ->
                                       Map.insertWith (+) miniProtocolNum protocolBytes m
                                     )
                                     Map.empty
                                     batchProtocols
               t0 <- getMonotonicTime
               gate timeout
               t1 <- getMonotonicTime
               -- charged in the grant's transaction, so connections sharing
               -- an allowance see each other's spending at once
               (source, rank) <- awaitGrantCharged Nothing (t1 `diffTime` t0) wrote chargeNow bucketHandle len
               t2 <- getMonotonicTime
               traceWith tracer (TraceEgressGrant len (t1 `diffTime` t0) (t2 `diffTime` t1)
                                                  (source == FromFloor) rank)
               return (t2, Just rank)
          -- A write that throws, part of the batch sent or none, is not
          -- counted, and the credit lane does not charge it; a grant's
          -- charge, made as the batch was granted, stands: the connection is
          -- gone with it.
          unmask (void (writeMany tracer timeout sdus))
          return granted

      when empty $ do
        let delta = diffTime end start
        threadDelay (egressInterval - delta)
      batch timeout unmask (maybe NoWrite (\rank -> Wrote rank (end `diffTime` t2)) rank_m)

    -- the writability gate; a timeout there is counted before it kills the mux
    gate :: TimeoutFn m -> m ()
    gate timeout =
      awaitWritable tracer timeout `catch` \e -> do
        case fromException e of
             Just SDUWriteTimeout -> atomically (countGateTimeout counters)
             _                    -> return ()
        throwIO (e :: SomeException)
-- | Pull a `maxSDU`s worth of data out of the `Wanton`. If data remains,
-- requeue the `TranslocationServiceRequest` so other queued demands get
-- service first.
takeSingleWanton :: MonadSTM m
                 => EgressQueue m
                 -> SDUSize
                 -> MiniProtocolNum
                 -> MiniProtocolDir
                 -> Wanton m
                 -> STM m SDU
takeSingleWanton egressQueue (SDUSize sduSize)
                 mpc md wanton = do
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
