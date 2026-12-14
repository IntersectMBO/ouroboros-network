{-# LANGUAGE BangPatterns               #-}
{-# LANGUAGE CPP                        #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DerivingVia                #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiWayIf                 #-}
{-# LANGUAGE NamedFieldPuns             #-}
{-# LANGUAGE NumericUnderscores         #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE RankNTypes                 #-}
{-# LANGUAGE ScopedTypeVariables        #-}
{-# LANGUAGE StandaloneDeriving         #-}
{-# LANGUAGE TypeFamilies               #-}

-- | Types used by the multiplexer.
--
module Network.Mux.Types
  ( MiniProtocolInfo (..)
  , MiniProtocolNum (..)
  , MiniProtocolDirection (..)
  , StartOnDemandOrEagerly (..)
  , MiniProtocolLimits (..)
  , Mode (..)
  , HasInitiator
  , HasResponder
  , Status (..)
  , IngressQueue
  , IngressQueueState (..)
  , newIngressQueue
  , queueIngress
  , takeIngressQueue
  , dropIngressQueue
  , pushBackIngressQueue
  , nullIngressQueue
  , EgressState (..)
  , EgressVar
  , newEgressVar
  , MiniProtocolIx
  , MiniProtocolDir (..)
  , protocolDirEnum
  , MiniProtocolState (..)
  , MiniProtocolStatus (..)
  , Bearer (..)
  , bearerAsChannel
  , SDU (..)
  , SDUHeader (..)
  , SDUSize (..)
  , msTimestamp
  , setTimestamp
  , msNum
  , msDir
  , msLength
  , msHeaderLength
  , RemoteClockModel (..)
  , remoteClockPrecision
  , RuntimeError (..)
  , ReadBuffer
  , BearerTrace (..)
    -- * Egress tiers
  , Tier (..)
  , tierNumber
  , numberTier
  , unrankedNumber
  , Rank (..)
  , tierName
  , numberName
  ) where

import Prelude hiding (read)

import Control.Exception
import Control.Tracer (Tracer)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Internal qualified as BLI
import Data.Functor (void)
import Data.Int
import Data.Ix (Ix (..))
import Data.List qualified as List
import Data.Scientific qualified as F (FPFormat (..), fromFloatDigits)
import Data.Word
import Formatting (formatToString, (%), (%+))
import Formatting qualified as F
import Quiet

import GHC.Generics (Generic)

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad.Class.MonadTime.SI

import Network.Mux.Channel (ByteChannel, Channel (..))
import Network.Mux.ReadBuffer (ReadBuffer)
import Network.Mux.TCPInfo
import Network.Mux.Timeout (TimeoutFn)


newtype RemoteClockModel
  = RemoteClockModel { unRemoteClockModel :: Word32 }
  deriving (Eq, Bounded)

-- | The `DiffTime` represented by a tick in the `RemoteClockModel`
remoteClockPrecision :: DiffTime
remoteClockPrecision = 1e-6

--
-- Mini-protocol numbers
--

-- | The wire format includes the protocol numbers, and it's vital that these
-- are stable. They are not necessarily dense however, as new ones are added
-- and some old ones retired. So we use a dedicated class for this rather than
-- reusing 'Enum'. This also covers unrecognised protocol numbers on the
-- decoding side.
--
newtype MiniProtocolNum = MiniProtocolNum Word16
  deriving (Eq, Ord, Enum, Ix, Show)

-- | Per Miniprotocol limits
newtype MiniProtocolLimits =
     MiniProtocolLimits {
       -- | Limit on the maximum number of bytes that can be queued in the
       -- miniprotocol's ingress queue.  Mux counts SDU headers toward this
       -- limit.
       --
       maximumIngressQueue :: Int
     }
  deriving Show

-- $interface
--
-- To run a node you will also need a bearer and a way to run a server, see
--
-- * @'Ouroboros.Network.Socket'@ module provides a socket based bearer and
--   a server that accepts connections and allows to connect to remote peers.
--
-- * @'Ouroboros.Network.Pipe'@ module provides a pipe based bearer with
--   a function that runs the mux layer on it.
--

-- | Statically configured multiplexer mode.
--
data Mode where
    -- | Only execute initiator protocols.  In this mode the multiplexer will
    -- only run its egress side.
    InitiatorMode          :: Mode
    -- | Only execute responder protocols.  It this mode the multiplexer will
    -- only run its ingress side.
    ResponderMode          :: Mode
    -- | Execute initiator and responder protocols.  In this mode the
    -- multiplexer will run both ingress and egress sides.
    InitiatorResponderMode :: Mode

type family HasInitiator (mode :: Mode) :: Bool where
    HasInitiator InitiatorMode          = True
    HasInitiator ResponderMode          = False
    HasInitiator InitiatorResponderMode = True

type family HasResponder (mode :: Mode) :: Bool where
    HasResponder InitiatorMode          = False
    HasResponder ResponderMode          = True
    HasResponder InitiatorResponderMode = True

-- | A static description of a mini-protocol.
--
data MiniProtocolInfo (mode :: Mode) =
     MiniProtocolInfo {
       miniProtocolNum        :: !MiniProtocolNum,
       -- ^ Unique mini-protocol number.
       miniProtocolDir        :: !(MiniProtocolDirection mode),
       -- ^ Mini-protocol direction.
       miniProtocolLimits     :: !MiniProtocolLimits,
       -- ^ ingress queue limits for the protocol
       miniProtocolCapability :: !(Maybe Int),
       -- ^ capability on which the mini-protocol should run
       miniProtocolStartMode  :: !StartOnDemandOrEagerly
       -- ^ how the mini-protocol is started, see 'StartOnDemandOrEagerly'.
       -- It's a static property of the mini-protocol: every run of it
       -- (see 'Network.Mux.runMiniProtocol') uses this mode.
     }
  deriving Show

data MiniProtocolDirection (mode :: Mode) where
    InitiatorDirectionOnly :: MiniProtocolDirection InitiatorMode
    ResponderDirectionOnly :: MiniProtocolDirection ResponderMode
    InitiatorDirection     :: MiniProtocolDirection InitiatorResponderMode
    ResponderDirection     :: MiniProtocolDirection InitiatorResponderMode

deriving instance Eq (MiniProtocolDirection (mode :: Mode))
deriving instance Ord (MiniProtocolDirection (mode :: Mode))
deriving instance Show (MiniProtocolDirection (mode :: Mode))

-- | Strategy how to start a mini-protocol.
--
-- The strategy must match which side sends the opening message of the
-- mini-protocol, not its direction: a mini-protocol which sends the opening
-- message must be started eagerly, one which receives it can be started on
-- demand.  For example, a protocol in which the server greets the client
-- needs an eager responder.  The two notions are independent in the mux; an
-- application might tie them together (e.g. in @ouroboros-network@
-- initiators are always started eagerly and responders on demand).
--
data StartOnDemandOrEagerly =
    -- | Start a mini-protocol promptly.  Must be used when the initial message
    -- is sent by this side.  Data received for such a mini-protocol while it
    -- is not running, and trailing bytes left when it terminates, are
    -- a protocol error ('Network.Mux.Trace.UnexpectedIngress').
    StartEagerly
    -- | Start a mini-protocol when data is received for the given
    -- mini-protocol.  Must be used only when initial message is sent by the
    -- remote side.  Data received while the mini-protocol is not running is
    -- queued (up to its 'maximumIngressQueue'), and trailing bytes left when
    -- it terminates are kept for its next run.
  | StartOnDemand
    -- | Like `StartOnDemand`, but start a mini-protocol if data is received for
    -- any mini-protocol set to `StartOnDemand`.
  | StartOnDemandAny
  deriving (Eq, Show)

--
-- Mux status
--

data Status
    -- | Initial mux state, mux is ready to accept requests.  It does not
    -- indicate weather mux thread was started or not.
    = Ready

    -- | Mux failed with 'SomeException'
    | Failed SomeException

    -- | Mux is being stopped; mux will not accept any new mini-protocols to
    -- start.  A failing mux is stopping as well, while it cancels its
    -- mini-protocols.
    | Stopping

     -- | Mux stopped.
    | Stopped
    deriving Show

--
-- Mux internal types
--

-- | A mini-protocol's ingress queue: what the demuxer has queued for it and
-- it has not yet taken, as chunks, with their length (SDU headers included,
-- as counted toward 'maximumIngressQueue'), and the bytes read for
-- it since the mux started, SDU headers included, which the mux counters
-- report.
--
-- Short chunks, those which GHC would allocate in blocks shared with other
-- objects, are merged until they make a chunk with blocks of its own
-- ('queueIngress'), so that the queue holds about the heap its bytes need,
-- whatever else shares the heap.
data IngressQueueState = IngressQueueState {
    iqLength           :: {-# UNPACK #-} !Int64,
    -- ^ outstanding length read from the network (includes mux headers); reset
    -- by 'takeIngressQueue' and 'dropIngressQueue'
    iqLargeChunks      :: ![BS.ByteString],
    -- ^ queued chunks, newest first, all queued before 'iqShortChunks'
    iqShortChunks      :: ![BS.ByteString],
    -- ^ short chunks queued since the last move to 'iqLargeChunks', newest
    -- first
    iqShortChunksCount :: {-# UNPACK #-} !Int,
    -- ^ the length of 'iqShortChunks'
    iqShortChunksBytes :: {-# UNPACK #-} !Int,
    -- ^ the bytes in 'iqShortChunks'
    iqReceived         :: {-# UNPACK #-} !Word64
    -- ^ overall received bytes from the network (includes mux headers).
  }

type IngressQueue m = StrictTVar m IngressQueueState

-- | An empty queue, nothing read.
newIngressQueue :: MonadSTM m => m (IngressQueue m)
newIngressQueue = newTVarIO (IngressQueueState 0 [] [] 0 0 0)

-- | Chunks shorter than this are short.  GHC allocates a pinned byte array
-- of this size or more as a large object, in blocks of its own (its large
-- object threshold is 8/10 of a 4 KiB block, header included), so a chunk
-- this long keeps alive no memory but its own, up to the rounding to whole
-- blocks.  A shorter one shares a block with other objects, and keeps the
-- whole block alive while it is queued.
shortChunkSize :: Int
shortChunkSize = 3_300

-- | How many short chunks are merged at once.  Short chunks are copied only
-- when there are this many of them (or before a long chunk), which bounds the
-- small objects a queue holds; the merged chunk is queued as a long one if it
-- has 'shortChunkSize' bytes or more, otherwise it stays among the short
-- chunks.
shortChunksMergeCount :: Int
shortChunksMergeCount = 16

-- | Queue the chunks of an SDU's payload.  A short chunk joins the short
-- chunks queued since the last move to 'iqLargeChunks'.  They are merged into
-- one chunk ('BS.concat') each time there are @shortChunksMergeCount@ (16) of
-- them, and if they add up to @shortChunkSize@ (3,300) bytes or more the
-- merged chunk moves
-- to 'iqLargeChunks'.  Fewer short chunks are not copied, whatever their size,
-- since copying and freeing them fragments the heap.  A longer chunk is queued
-- as it is, after the short chunks before it are merged and moved.  It does not
-- change 'iqLength' or 'iqReceived'.
--
-- Merging is what changes the memory layout: 'BS.concat' copies the chunks
-- into a new buffer, so the buffers they were in, which the bearer allocated
-- next to other SDUs' payloads, are no longer referenced and their blocks can
-- be freed.  GHC never moves pinned byte arrays, so moving a chunk from one
-- list to another, as is done with a single short chunk or a long one, keeps
-- it, and the block it shares, where it is.
--
-- A payload of a single chunk, e.g. from the socket bearer, which copies each
-- payload into a buffer of its own, is queued
-- without a loop, so that, inlined, the queue's new state and the demuxer's
-- update of 'iqLength' and 'iqReceived' make one record.
--
queueIngress :: BL.ByteString -> IngressQueueState -> IngressQueueState
{-# INLINE queueIngress #-}
queueIngress blob = \q -> case blob of
    (BLI.Chunk c BLI.Empty) -> queueChunk q c
    _                       -> BL.foldlChunks queueChunk q blob
  where
    -- | Queue one chunk of an SDU's payload (see 'queueIngress').
    --
    queueChunk :: IngressQueueState -> BS.ByteString -> IngressQueueState
    {-# INLINE queueChunk #-}
    queueChunk q c
      | BS.length c < shortChunkSize
      -- short chunk
      = let shortChunks' = c : iqShortChunks q
            n'           = iqShortChunksCount q + 1
            bytes'       = iqShortChunksBytes q + BS.length c
            q'           = q { iqShortChunks      = shortChunks',
                               iqShortChunksCount = n',
                               iqShortChunksBytes = bytes' }
        in if | n' < shortChunksMergeCount
              -> q'
              | bytes' >= shortChunkSize
              -> moveShortChunks q'
              | otherwise
              -> mergeShortChunks q'

      | [] <- iqShortChunks q
      -- long chunk, no short chunks
      = q { iqLargeChunks = c : iqLargeChunks q }

      | otherwise
      -- long chunk after short chunks; merge and move them first.  Moving
      -- them uncopied would let a peer repeat up to 15 short chunks before
      -- each long one, each pinning a whole block; merged, they leave at most
      -- one small object per long chunk.
      = let q' = moveShortChunks q
        in q' { iqLargeChunks = c : iqLargeChunks q' }

    -- | Merge the short chunks into one, which stays among the short chunks.
    --
    mergeShortChunks :: IngressQueueState -> IngressQueueState
    {-# INLINE mergeShortChunks #-}
    mergeShortChunks q =
      let -- 'BS.concat' copies the short chunks into one new buffer, which
          -- frees the buffers they were in (see 'queueIngress')
          !merged = BS.concat (reverse (iqShortChunks q))
      in q { iqShortChunks      = [merged],
             iqShortChunksCount = 1 }

    -- | move the short chunks into new contiguous buffer and move it to
    -- 'iqLargeChunks'.
    --
    moveShortChunks :: IngressQueueState -> IngressQueueState
    {-# INLINE moveShortChunks #-}
    moveShortChunks q = case iqShortChunks q of
      []  -> q
      -- a single chunk is moved as it is, with no copy, so its memory layout
      -- does not change
      [c] -> q { iqLargeChunks      = c : iqLargeChunks q,
                 iqShortChunks      = [],
                 iqShortChunksCount = 0,
                 iqShortChunksBytes = 0 }
      cs  -> let -- copy small payloads into a single buffer: 'BS.concat'
                 -- makes a copy, which changes the chunks' memory layout and
                 -- frees the buffers they were in (see 'queueIngress')
                 !merged = BS.concat (reverse cs)
             in q { iqLargeChunks      = merged : iqLargeChunks q,
                    iqShortChunks      = [],
                    iqShortChunksCount = 0,
                    iqShortChunksBytes = 0 }

-- | Take all queued bytes, with no copy, and empty the queue.  The bytes read
-- stay counted.
--
takeIngressQueue :: IngressQueueState -> (BL.ByteString, IngressQueueState)
takeIngressQueue q@IngressQueueState {iqLargeChunks, iqShortChunks} =
    (  iqLargeChunks `prependChunks`
      (iqShortChunks `prependChunks` BL.empty)
    , dropIngressQueue q
    )
  where
    -- Put chunks, newest first, in front of the given bytes, so that they
    -- come out oldest first: one pass, and no list is built.
    prependChunks :: [BS.ByteString] -> BL.ByteString -> BL.ByteString
    prependChunks chunks bytes = List.foldl' (flip BLI.chunk) bytes chunks

-- | Empty the queue.  The bytes read stay counted.
--
dropIngressQueue :: IngressQueueState -> IngressQueueState
dropIngressQueue q = q { iqLength           = 0,
                         iqLargeChunks      = [],
                         iqShortChunks      = [],
                         iqShortChunksCount = 0,
                         iqShortChunksBytes = 0 }

-- | Put bytes back at the front of the queue: the bytes a mini-protocol read
-- and did not use.
--
pushBackIngressQueue :: BL.ByteString -> IngressQueueState -> IngressQueueState
pushBackIngressQueue trailing q =
    q { iqLength      = BL.length trailing + iqLength q
      , iqLargeChunks = iqLargeChunks q ++ reverse (BL.toChunks trailing)
      }

-- | Check that `IngressQueue` is empty
nullIngressQueue :: MonadSTM m => IngressQueue m -> STM m Bool
nullIngressQueue iq = ((== 0) . iqLength) <$> readTVar iq

-- | A mini-protocol's standing with the muxers: the batches a muxer has taken
-- some of its bytes into and not yet written, so the protocol is not done
-- until this is zero, and the bytes written for it since the mux started,
-- SDU headers included, which the mux counters report; both change in the
-- write that releases a batch.
data EgressState = EgressState {
    esHeld :: {-# UNPACK #-} !Int,
    esSent :: {-# UNPACK #-} !Word64
  }
  deriving (Eq, Show)

type EgressVar m = StrictTVar m EgressState

-- | Nothing held, nothing written.
newEgressVar :: MonadSTM m => m (EgressVar m)
newEgressVar = newTVarIO (EgressState 0 0)

-- | The index of a protocol in a MuxApplication, used for array indices
newtype MiniProtocolIx = MiniProtocolIx Int
  deriving (Eq, Ord, Num, Enum, Ix, Show)

data MiniProtocolDir = InitiatorDir | ResponderDir
  deriving (Eq, Ord, Ix, Enum, Bounded, Show)

protocolDirEnum :: MiniProtocolDirection mode -> MiniProtocolDir
protocolDirEnum InitiatorDirectionOnly = InitiatorDir
protocolDirEnum ResponderDirectionOnly = ResponderDir
protocolDirEnum InitiatorDirection     = InitiatorDir
protocolDirEnum ResponderDirection     = ResponderDir

data MiniProtocolState mode m = MiniProtocolState {
       miniProtocolInfo         :: MiniProtocolInfo mode,
       miniProtocolIngressQueue :: IngressQueue m,
       miniProtocolEgressVar    :: EgressVar m,
       miniProtocolStatusVar    :: StrictTVar m MiniProtocolStatus
     }

data MiniProtocolStatus = StatusIdle
                        | StatusStartOnDemand
                        | StatusRunning
                        | StatusStartOnDemandAny
                        | StatusKilled
                        -- ^ The thread was killed from outside, by an
                        -- asynchronous exception the job pool does not
                        -- report: not running, and not to be started again
                        -- on this mux, the peer's side of the protocol being
                        -- wherever the kill left it.
  deriving (Eq, Show)

data SDUHeader = SDUHeader {
      mhTimestamp :: !RemoteClockModel
    , mhNum       :: !MiniProtocolNum
    , mhDir       :: !MiniProtocolDir
    , mhLength    :: !Word16
    }


data SDU = SDU {
      msHeader :: !SDUHeader
    , msBlob   :: !BL.ByteString
    }

msTimestamp :: SDU -> RemoteClockModel
msTimestamp = mhTimestamp . msHeader

setTimestamp :: SDU -> RemoteClockModel -> SDU
setTimestamp sdu@SDU { msHeader } mhTimestamp =
    sdu { msHeader = msHeader { mhTimestamp } }

msNum :: SDU -> MiniProtocolNum
msNum = mhNum . msHeader

msDir :: SDU -> MiniProtocolDir
msDir = mhDir . msHeader

msLength :: SDU -> Word16
msLength = mhLength . msHeader

-- | Size of a MuxHeader in Bytes
msHeaderLength :: Int64
msHeaderLength = 8

-- | Low level access to underlying socket or pipe.  There are three smart
-- constructors:
--
-- * 'Network.Socket.socketAsBearer'
-- * 'Network.Pipe.pipeAsBearer'
-- * @Test.Mux.queuesAsBearer@
--
data Bearer m = Bearer {
    -- | Timestamp and send SDU.
      write          :: Tracer m BearerTrace -> TimeoutFn m -> SDU -> m Time
    -- | Timestamp and send many SDUs.
    , writeMany      :: Tracer m BearerTrace -> TimeoutFn m -> [SDU] -> m Time
    -- | Read a SDU
    , read           :: Tracer m BearerTrace -> TimeoutFn m -> m (SDU, Time)
    -- | Return a suitable SDU payload size.
    , sduSize        :: SDUSize
    -- | Return a suitable batch size
    , batchSize      :: Int
    -- | Name of the bearer
    , name           :: String
    -- | Egress poll interval
    , egressInterval :: DiffTime
    -- | Block until the bearer is writable: for a socket, until the kernel
    -- reports room, which is not room for a whole batch, so the write may
    -- still block. The egress scheduler gates token grants on this, so
    -- tokens go only to bearers that could put bytes on the wire as they
    -- passed it; another lane of the same bearer may fill the socket by a
    -- batch in between. Bearers without back-pressure return immediately,
    -- and so does the socket bearer on Windows, where it does not wait.
    -- A socket that does not become writable within one SDU timeout fails
    -- with 'SDUWriteTimeout': one timeout for a batch of any size, where
    -- the write itself has one per SDU, so a peer that drains less than
    -- about half the TCP_NOTSENT_LOWAT mark in that time, the kernel's
    -- POLLOUT threshold, loses the connection.
    , awaitWritable  :: Tracer m BearerTrace -> TimeoutFn m -> m ()
    }

-- | The tiers scheduled egress ranks bearers in, lowest first: local roots
-- head the cascade, partners follow; the residual tier is a big-ledger
-- pool's relay with credit, then any other peer with credit; at zero credit
-- a peer is at rest. The one place their numbering is written down.
data Tier = LocalRootTier | PartnerTier | PoolTier | StrangerTier | RestTier
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | A tier's place in the queue.
tierNumber :: Tier -> Word8
tierNumber = fromIntegral . fromEnum

-- | The tier at a place in the queue, if any.
numberTier :: Word8 -> Maybe Tier
numberTier n
  | n <= tierNumber maxBound = Just (toEnum (fromIntegral n))
  | otherwise                = Nothing

-- | Where a bearer without a rank queues: after every tier.
unrankedNumber :: Word8
unrankedNumber = maxBound

-- | A bearer's tier as the budget's bucket ranks it: lower is served first.
newtype Rank = Rank Word8
  deriving (Eq, Ord, Show)

tierName :: Tier -> String
tierName LocalRootTier = "localRoot"
tierName PartnerTier   = "partner"
tierName PoolTier      = "pool"
tierName StrangerTier  = "stranger"
tierName RestTier      = "rest"

-- | The name of a place in the queue: its tier's, "unranked", or the number.
numberName :: Word8 -> String
numberName n = case numberTier n of
  Just t                        -> tierName t
  Nothing | n == unrankedNumber -> "unranked"
          | otherwise           -> "tier" ++ show n

newtype SDUSize = SDUSize { getSDUSize :: Word16 }
  deriving Generic
  deriving Show via Quiet SDUSize
  deriving (Eq, Ord, Enum)
  deriving (Num, Real, Integral)

-- | A channel which wraps each message as an 'SDU' using giving
-- 'MiniProtocolNum' and 'MiniProtocolDir'.
--
bearerAsChannel
  :: forall m. Functor m
  => Tracer m BearerTrace
  -> Bearer m
  -> MiniProtocolNum
  -> MiniProtocolDir
  -> ByteChannel m
bearerAsChannel tracer bearer ptclNum ptclDir =
      Channel {
        send = \blob -> void $ write bearer tracer noTimeout (wrap blob),
        recv = Just . msBlob . fst <$> read bearer tracer noTimeout
      }
    where
      -- wrap a 'ByteString' as 'SDU'
      wrap :: BL.ByteString -> SDU
      wrap blob = SDU {
            -- it will be filled when the 'SDU' is send by the 'bearer'
            msHeader = SDUHeader {
                mhTimestamp = RemoteClockModel 0,
                mhNum       = ptclNum,
                mhDir       = ptclDir,
                mhLength    = fromIntegral $ BL.length blob
              },
            msBlob = blob
          }

      noTimeout :: TimeoutFn m
      noTimeout _ r = Just <$> r

--
-- Errors
--

data RuntimeError =
    ProtocolAlreadyRunning       !MiniProtocolNum !MiniProtocolDir !MiniProtocolStatus
  | UnknownProtocolInternalError !MiniProtocolNum !MiniProtocolDir
  | BlockedOnCompletionVar       !MiniProtocolNum
  deriving Show

instance Exception RuntimeError


-- | Low-level bearer trace tags (these are not traced by the tracer which is
-- passed to Mux).
--
data BearerTrace =
      TraceRecvHeaderStart
    | TraceRecvHeaderEnd SDUHeader
    | TraceRecvDeltaQObservation SDUHeader Time
    | TraceRecvDeltaQSample Double Int Int Double Double Double Double String
    | TraceEmitDeltaQ
    | TraceRecvRaw Int
    | TraceRecvStart Int
    | TraceRecvEnd Int
    | TraceSendStart SDUHeader
    | TraceSendEnd
    | TraceSDUReadTimeoutException
    | TraceSDUWriteTimeoutException
    | TraceTCPInfo StructTCPInfo Word16
    | TraceEgressGrant Int DiffTime DiffTime Bool Rank
      -- ^ bytes, waited for writability, waited for tokens, from the floor,
      -- the rank granted at

instance Show BearerTrace where
    show TraceRecvHeaderStart = "Bearer Receive Header Start"
    show (TraceRecvHeaderEnd SDUHeader { mhTimestamp, mhNum, mhDir, mhLength }) =
      formatToString
        ("Bearer Receive Header End: ts:" %+ F.hexPrefix 8 %+ F.parenthesised F.shown %+ F.shown %+ "length" %+ F.int)
        (unRemoteClockModel mhTimestamp) mhNum mhDir mhLength
    show (TraceRecvDeltaQObservation SDUHeader { mhTimestamp, mhLength } ts) =
      formatToString ("Bearer DeltaQ observation: remote ts" %+ F.int %+ "local ts" %+ F.shown %+ "length" %+ F.int)
        (unRemoteClockModel mhTimestamp) ts mhLength
    show (TraceRecvDeltaQSample d sp so dqs dqvm dqvs estR sdud) =
      let scifmt :: forall r. F.Format r (Double -> r)
          scifmt = F.fromFloatDigits `F.mapf` F.scifmt F.Exponent (Just 3) in
      formatToString
        ("Bearer DeltaQ Sample: duration" %+ scifmt %+ "packets" %+ F.int %+ "sumBytes" %+ F.int %+ "DeltaQ_S" %+ scifmt %+ "DeltaQ_VMean" %+ scifmt %+ "DeltaQ_VVar" %+ scifmt %+ "DeltaQ_estR" %+ scifmt %+ "sizeDist" %+ F.string)
        d sp so dqs dqvm dqvs estR sdud
    show TraceEmitDeltaQ = "emit DeltaQ"
    show (TraceRecvRaw len) =
      formatToString
        ("Bearer Receive Raw: length" %+ F.int)
        len
    show (TraceRecvStart len) =
      formatToString
        ("Bearer Receive Start: length" %+ F.int)
        len
    show (TraceRecvEnd len) =
      formatToString
        ("Bearer Receive End: length" %+ F.int)
        len
    show (TraceSendStart SDUHeader { mhTimestamp, mhNum, mhDir, mhLength }) =
      formatToString
        ("Bearer Send Start: ts:" %+ F.hexPrefix 8 %+ F.parenthesised F.shown %+ F.shown %+ "length" %+ F.int)
        (unRemoteClockModel mhTimestamp) mhNum mhDir mhLength
    show TraceSendEnd = "Bearer Send End"
    show TraceSDUReadTimeoutException = "Timed out reading SDU"
    show TraceSDUWriteTimeoutException = "Timed out writing SDU"
    show (TraceEgressGrant len tw tt fromFloor (Rank rank)) =
      formatToString
        ("Egress grant: bytes" %+ F.int %+ "waited writable" %+ F.shown %+ "waited tokens" %+ F.shown
         %+ "rank" %+ F.int % F.string)
        len tw tt rank (if fromFloor then " from the floor" else "")
#ifdef linux_HOST_OS
    show (TraceTCPInfo StructTCPInfo
            { tcpi_snd_mss, tcpi_rcv_mss, tcpi_lost, tcpi_retrans
            , tcpi_rtt, tcpi_rttvar, tcpi_snd_cwnd }
            len)
      =
      formatToString
        (    "TCPInfo rtt" %+ F.int
          %+ "rttvar" %+ F.int
          %+ "cwnd" %+ F.int
          %+ "smss" %+ F.int
          %+ "rmss" %+ F.int
          %+ "lost" %+ F.int
          %+ "retrans" %+ F.int
          %+ "len" %+ F.int
        )
        (fromIntegral tcpi_rtt :: Word)
        (fromIntegral tcpi_rttvar :: Word)
        (fromIntegral tcpi_snd_cwnd :: Word)
        (fromIntegral tcpi_snd_mss :: Word)
        (fromIntegral tcpi_rcv_mss :: Word)
        (fromIntegral tcpi_lost :: Word)
        (fromIntegral tcpi_retrans :: Word)
        len
#else
    show (TraceTCPInfo _ len) = formatToString ("TCPInfo len" %+ F.int) len
#endif
