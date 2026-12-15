{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}

-- | Production progress-adapter checks using staged CBOR and ordinary mux runners.
module Test.Ouroboros.Network.Driver.Progress (tests) where

import Control.Concurrent.Class.MonadSTM
import Control.Concurrent.Class.MonadSTM.Strict qualified as Strict
import Control.DeepSeq (NFData (rnf))
import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad (forM, replicateM, unless, void, when)
import Control.Monad.Class.MonadAsync (cancel, concurrently, link, withAsync)
import Control.Monad.Class.MonadTime.SI (DiffTime, Time, getMonotonicTime)
import Control.Monad.Class.MonadTimer.SI (threadDelay)
import Control.Tracer (Tracer, mkTracer, nullTracer)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Word (Word32)

import Codec.CBOR.Decoding qualified as CBOR
import Codec.CBOR.Encoding qualified as CBOR
import Codec.CBOR.Read qualified as CBOR
import Codec.CBOR.Write qualified as CBOR

import Network.TypedProtocol.Codec
import Network.TypedProtocol.Core
import Network.TypedProtocol.Driver (Driver (..), runPipelinedPeerWithDriver)
import Network.TypedProtocol.Peer
import Network.TypedProtocol.ReqResp.Type

import Ouroboros.Network.Channel
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.Driver.Progress
import Ouroboros.Network.Driver.Progress.CBOR
import Ouroboros.Network.Driver.Simple (DecoderFailure)
import Ouroboros.Network.Mux (MiniProtocolCb (..))
import Ouroboros.Network.Protocol.Codec.Utils qualified as Utils
import Ouroboros.Network.SizeInBytes (SizeInBytes (..))

import Network.Mux qualified as Mux
import Network.Mux.Bearer.Queues (QueueChannel (..), queueChannelAsBearer)
import Network.Mux.Timeout (TimeoutFn, withTimeoutSerial)
import Network.Mux.Types (Bearer (..))

import Test.Ouroboros.Network.Orphans ()

import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests = testGroup "Progress adapter"
    [ testProperty "complete elements precede the tail and retain their scope"
        prop_fragmented
    , testProperty "coalesced replies retain separate scopes and original byte spans"
        prop_coalesced
    , testProperty "strict byte input preserves fragmented messages and buffered reply times"
        prop_strictByteInput
    , testProperty "the driver preserves read times across trailing replies"
        prop_trailingReadTimes
    , testProperty "input a decoder read ahead may span reads and exceed one chunk"
        prop_lookaheadTrailing
    , testProperty "blocked sends are timestamped only after send returns"
        prop_blockedSend
    , testProperty "a malformed tail aborts the original scope after useful progress"
        prop_malformedTail
    , testProperty "generated fragmentation and empty chunks preserve elements and messages"
        prop_fragmentation
    , testProperty "message, protocol, element, count and input bounds precede callbacks"
        prop_progressLimits
    , testProperty "an oversized reply fails with its tighter bound's failure however it is split"
        prop_oversizedSplits
    , testProperty "a reply that outgrows its scope's bound fails before the next read"
        prop_outgrownReply
    , testProperty "a failed scope acquisition surfaces unchanged and aborts nothing"
        prop_scopeFailure
    , testProperty "invalid and unobserved ranges cannot reach the consumer"
        prop_invalidRanges
    , testProperty "callback exceptions abort once while retaining accepted prefixes"
        prop_callbackFailures
    , testProperty "async interruption cleans up every receive boundary once"
        prop_asyncBoundaries
    , testProperty "the existing fatal timeout aborts a stalled response"
        prop_fatalTimeout
    , testProperty "a retained reporter cannot revive a completed scope"
        prop_lateReporter
    , testProperty "cancelling a blocked send produces no completion observation"
        prop_cancelledSend
    , testProperty "no-element contexts retain final messages and terminal accounting"
        prop_noElementProgress
    , testProperty "input and await hooks bracket fragmented decoding"
        prop_inputBoundaries
    , testProperty "empty reads and EOF never acquire input-publication protection"
        prop_emptyPublication
    , testProperty "shared byte-span annotations slice the element and retain the full input origin"
        prop_byteSpanAnnotations
    , testProperty "the input-chunk bound is positive and below maxChunkBound"
        prop_chunkBounds
    , testProperty "bounds near and beyond the Word32 range compare without wrapping"
        prop_fixedWidthBounds
    , testProperty "staged decoding reports each element's exact span once it is complete"
        prop_elementSpans
    ]

-- Each IO property must finish within five seconds.
timeLimit :: Int
timeLimit = 5000000 -- microseconds

newtype Batch = Batch [Word]
  deriving (Eq, Show)

instance NFData Batch where
    rnf (Batch values) = rnf values

type BatchProtocol = ReqResp () Batch

-- A consumer's view of an element: its span and its index in the reply.
type Observer = Word -> Word -> Word32 -> IO ()

progressStart :: ProgressEvent -> Word
progressStart = spanStart . progressByteSpan

progressEnd :: ProgressEvent -> Word
progressEnd = spanEnd . progressByteSpan

-- A codec given the reporter its decoder reports to.
type BatchCodec =
       ElementReporter IO
    -> Codec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString

-- The codec a protocol would use: one codec for both directions, built with
-- 'mkProgressCodecCborLazyBS'. The envelope is a framing stage, and each
-- element a stage which reports its span.
batchCodec :: BatchCodec
batchCodec = mkProgressCodecCborLazyBS encodeBatchMsg decodeBatchMsg
  where
    encodeBatchMsg :: Message BatchProtocol st st'
                   -> CBOR.Encoding
    encodeBatchMsg = \case
      MsgReq ()              -> CBOR.encodeListLen 1 <> CBOR.encodeWord 0
      MsgResp (Batch values) -> encodeBatch values
      MsgDone                -> CBOR.encodeListLen 1 <> CBOR.encodeWord 2

    decodeBatchMsg :: ActiveState st
                   => StateToken (st :: BatchProtocol)
                   -> ProgressDecoder IO (SomeMessage st)
    decodeBatchMsg = \case
      SingBusy -> do
        count <- liftDecoder Silent $ do
          outer <- CBOR.decodeListLen
          tag <- CBOR.decodeWord
          unless (outer == 2 && tag == 1) $ fail "invalid batch envelope"
          count <- CBOR.decodeListLen
          unless (count > 0 && count <= 8) $ fail "invalid fixture batch count"
          pure count
        values <- replicateM count (liftDecoder Emit CBOR.decodeWord)
        pure $ SomeMessage $ MsgResp $ Batch values

      SingIdle -> liftDecoder Silent $ do
        _ <- CBOR.decodeListLenOf 1
        tag <- CBOR.decodeWord
        case tag of
          0 -> pure $ SomeMessage $ MsgReq ()
          2 -> pure $ SomeMessage MsgDone
          _ -> fail "invalid idle message"

      tok@SingDone -> notActiveState tok


-- 'batchCodec' with its reporter wrapped by the given action, once per
-- decoded message.
withReporter :: (ElementReporter IO -> IO (ElementReporter IO)) -> BatchCodec
withReporter wrap reporter = (batchCodec reporter)
    { decode = \tok -> do
        reporter' <- wrap reporter
        decode (batchCodec reporter') tok
    }

encodeReply :: [Word] -> BL.ByteString
encodeReply = CBOR.toLazyByteString . encodeBatch

encodeBatch :: [Word] -> CBOR.Encoding
encodeBatch values =
    CBOR.encodeListLen 2 <> CBOR.encodeWord 1 <>
    CBOR.encodeListLen (fromIntegral $ length values) <> foldMap CBOR.encodeWord values

-- A real pipelined receiver installs each immutable scope immediately before
-- ReceiverAwait. Collected final messages use the ordinary typed-message path.
twoRequests :: (String -> IO ())
            -> Peer BatchProtocol AsClient (Pipelined Z Batch) StIdle IO [Batch]
twoRequests install =
    YieldPipelined ReflClientAgency (MsgReq ()) (receiver "A") $
    YieldPipelined ReflClientAgency (MsgReq ()) (receiver "B") $
    Collect Nothing $ \first ->
    Collect Nothing $ \second ->
    Yield ReflClientAgency MsgDone $
    Done ReflNobodyAgency [first, second]
  where
    receiver :: String -> Receiver BatchProtocol AsClient StBusy StIdle IO Batch
    receiver name = ReceiverEffect $ do
      install name
      pure $ ReceiverAwait ReflServerAgency $ \(MsgResp response) -> ReceiverDone response

runFixture :: IO Observer -> (String -> IO ()) -> Channel IO BL.ByteString -> IO [Batch]
runFixture getObserver install channel = withTimeoutSerial $ \timeoutFn -> do
    let getScope = do
          observer <- getObserver
          pure quietScope { receiveProgress = \event -> observer
            (progressStart event) (progressEnd event) (progressIndex event) }
    driver <- fixtureDriver timeoutFn getScope nullTracer (const $ pure ()) channel
    (result, trailing) <- runPipelinedPeerWithDriver driver (PeerPipelined $ twoRequests install)
    unless (maybe True BL.null trailing) $ fail "unexpected final trailing input"
    pure result

prop_fragmented :: Property
prop_fragmented = once $ within timeLimit $ ioProperty $ do
    input <- newTQueueIO
    events <- newTVarIO []
    installed <- newTVarIO (\_ _ _ -> pure ())
    sawPartial <- newEmptyTMVarIO
    firstElement <- newEmptyTMVarIO
    recvCount <- newTVarIO (0 :: Int)
    let record scope _ pos index = do
          atomically $ modifyTVar events (++ [(scope, pos, index)])
          -- Deliberately replace mutable context during an in-flight decode.
          -- The second element must still use the originally captured scope.
          if scope == "A" && index == 0
            then atomically $ do
              writeTVar installed (record "replacement")
              void $ tryPutTMVar firstElement ()
            else pure ()
        install name = atomically $ writeTVar installed (record name)
        channel = Channel
          { send = const $ pure ()
          , recv = do
              atomically $ do
                n <- readTVar recvCount
                writeTVar recvCount (n + 1)
                if n == 1 then void $ tryPutTMVar sawPartial () else pure ()
              atomically $ Just <$> readTQueue input
          }
        producer = do
          -- Header plus the first byte of an incomplete CBOR word.
          atomically $ writeTQueue input $ BL.pack [0x82, 0x01, 0x82, 0x18]
          atomically $ readTMVar sawPartial
          before <- atomically $ readTVar events
          atomically $ writeTQueue input $ BL.singleton 0x18
          -- The tail is withheld until the complete-element callback occurs.
          atomically $ readTMVar firstElement
          atomically $ writeTQueue input $
            BL.pack [0x18, 0x19] <> encodeReply [3]
          pure before
    -- Use the same structured concurrency implementation as the real runner.
    (before, replies) <- concurrently producer $
      runFixture (atomically $ readTVar installed) install channel
    observed <- atomically $ readTVar events
    pure $ counterexample (show (before, observed, replies)) $ conjoin
      [ before === []
      , observed === [("A", 5, 0), ("A", 7, 1), ("B", 4, 0)]
      , replies === [Batch [24, 25], Batch [3]]
      ]

prop_coalesced :: Property
prop_coalesced = once $ within timeLimit $ ioProperty $ do
    -- Encode 1 with a longer valid CBOR representation, so its element ends at
    -- byte 5 rather than 4. Both replies arrive through one channel read.
    let first = BL.pack [0x82, 0x01, 0x81, 0x18, 0x01]
        second = encodeReply [7, 8]
    events <- newTVarIO []
    installed <- newTVarIO (\_ _ _ -> pure ())
    readCount <- newTVarIO (0 :: Int)
    let install scope = atomically $ writeTVar installed $ \_ pos index ->
          atomically $ modifyTVar events (++ [(scope, pos, index)])
        channel = Channel
          { send = const $ pure ()
          , recv = atomically $ do
              n <- readTVar readCount
              writeTVar readCount (n + 1)
              pure $ if n == 0 then Just (first <> second) else Nothing
          }
    replies <- runFixture (atomically $ readTVar installed) install channel
    observed <- atomically $ readTVar events
    count <- atomically $ readTVar readCount
    pure $ counterexample (show (observed, replies, count)) $ conjoin
      [ count === 1
      , observed === [("A", 5, 0), ("B", 4, 0), ("B", 5, 1)]
      , replies === [Batch [1], Batch [7, 8]]
      ]

-- Exercise another byte representation through the same staged CBOR codec.
-- Conversion belongs to the fixture: the driver only sees strict input and
-- must return strict trailing bytes without changing messages or read times.
prop_strictByteInput :: Property
prop_strictByteInput = once $ within timeLimit $ ioProperty $ withTimeoutSerial $ \timeoutFn -> do
    let first = BL.pack [0x82, 0x01, 0x81, 0x18, 0x01]
        second = encodeReply [7, 8]
        wire = BL.toStrict (first <> second)
    raw <- fixedInputChannel [BS.empty, BS.take 2 wire, BS.empty, BS.drop 2 wire]
    inputReads <- newTVarIO (0 :: Int)
    sends <- newTVarIO []
    events <- newTVarIO []
    receipts <- newTVarIO []
    installed <- newTVarIO quietScope
    let install name = do
          when (name == "B") $ threadDelay 0.01
          atomically $ writeTVar installed quietScope
            { receiveProgress = \event -> atomically $ modifyTVar events (++
                [(name, progressIndex event, progressObservedAt event)])
            , receiveComplete = \receipt buffered -> atomically $ modifyTVar receipts (++
                [(name, receipt, buffered)])
            }
        codec reporter = Codec
          { encode = BL.toStrict . encode (batchCodec reporter)
          , decode = \tok ->
              isoDecodeStep BL.toStrict BL.fromStrict
                <$> decode (batchCodec reporter) tok
          }
        channel = raw
          { send = \bytes -> atomically $ modifyTVar sends (++ [bytes])
          , recv = do
              atomically $ modifyTVar inputReads (+ 1)
              recv raw
          }
    (driver :: Driver BatchProtocol AsClient (Maybe BS.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn codec
           (ProtocolSizeLimits (const 1024) (fromIntegral . BS.length))
           (ProtocolTimeLimits $ const $ Just 2)
           4096 (const $ atomically $ readTVar installed) (\_ _ -> pure ()) channel
    (replies, trailing) <- runPipelinedPeerWithDriver driver $ PeerPipelined $ twoRequests install
    observed <- atomically $ readTVar events
    terminal <- atomically $ readTVar receipts
    readCount <- atomically $ readTVar inputReads
    sent <- atomically $ readTVar sends
    pure $ counterexample (show (replies, observed, terminal, sent, readCount)) $
      case (observed, terminal) of
        ([("A", 0, a), ("B", 0, b), ("B", 1, c)],
         [("A", ra, True), ("B", rb, False)]) -> conjoin
          [ replies === [Batch [1], Batch [7, 8]]
          , a === b, b === c, a === receiptObservedAt ra, a === receiptObservedAt rb
          , map receiptBytes [ra, rb] === [5, 5]
          , readCount === 4
          , sent === map BS.pack [[0x81, 0], [0x81, 0], [0x81, 2]]
          , property $ maybe True BS.null trailing
          ]
        _ -> property False

-- Rewrite each element's span before it reaches the driver's reporter.
rewritingCodec :: (ByteSpan -> ByteSpan) -> BatchCodec
rewritingCodec rewrite = withReporter $ \reporter ->
    pure (UnsafeElementReporter (reportElement reporter . rewrite))

quietScope :: ReceiveScope IO
quietScope = ReceiveScope
    { receiveLimits = ProgressLimits 512 8
    , receiveInputStarting = pure ()
    , receiveAwaitInput = pure ()
    , receiveProgress = const $ pure ()
    , receiveComplete = \_ _ -> pure ()
    , receiveAbort = const $ pure ()
    }

fixtureDriver :: TimeoutFn IO -> IO (ReceiveScope IO)
              -> Tracer IO (TraceSendRecv BatchProtocol)
              -> (Time -> IO ()) -> Channel IO BL.ByteString
              -> IO (Driver BatchProtocol pr (Maybe BL.ByteString) IO)
fixtureDriver timeoutFn getScope tracer sent =
    progressDriverWithLimits tracer timeoutFn batchCodec
      (ProtocolSizeLimits (const 1024) (fromIntegral . BL.length))
      (ProtocolTimeLimits $ const $ Just 2) 4096 (const getScope) (const sent)

-- Exercise the existing mux protocol runner and MiniProtocolCb signature.
withMuxPair :: Tracer IO Mux.ChannelTrace
            -> (Bearer IO -> Bearer IO)
            -> (Mux.Mux Mux.InitiatorMode IO -> Mux.Mux Mux.ResponderMode IO -> IO a)
            -> IO a
withMuxPair tracer adapt action = do
    a <- Strict.newTBQueueIO 10
    b <- Strict.newTBQueueIO 10
    let bearerA = adapt $ queueChannelAsBearer (Mux.SDUSize 1260) (QueueChannel a b)
        bearerB = queueChannelAsBearer (Mux.SDUSize 1260) (QueueChannel b a)
        clientInfo = Mux.MiniProtocolInfo {
            Mux.miniProtocolNum        = Mux.MiniProtocolNum 2,
            Mux.miniProtocolDir        = Mux.InitiatorDirectionOnly,
            Mux.miniProtocolLimits     = (Mux.MiniProtocolLimits 1048576),
            Mux.miniProtocolCapability = Nothing,
            Mux.miniProtocolStartMode  = Mux.StartEagerly
          }
        serverInfo = Mux.MiniProtocolInfo {
            Mux.miniProtocolNum        = Mux.MiniProtocolNum 2,
            Mux.miniProtocolDir        = Mux.ResponderDirectionOnly,
            Mux.miniProtocolLimits     = Mux.MiniProtocolLimits 1048576,
            Mux.miniProtocolCapability = Nothing,
            Mux.miniProtocolStartMode  = Mux.StartEagerly
          }
    client <- Mux.new (Mux.TracersI nullTracer tracer nullTracer) Nothing [clientInfo]
    server <- Mux.new Mux.nullTracers Nothing [serverInfo]
    withAsync (Mux.run client bearerA) $ \ca ->
      withAsync (Mux.run server bearerB) $ \sa -> do
        link ca
        link sa
        action client server

awaitResult :: Show e => STM IO (Either e a) -> IO a
awaitResult done = atomically done >>= either (fail . show) pure

receiveBytes :: Int64 -> Channel IO BL.ByteString -> IO ()
receiveBytes n channel
    | n <= 0 = pure ()
    | otherwise = recv channel >>= \case
        Nothing -> fail "unexpected EOF"
        Just bytes -> receiveBytes (n - BL.length bytes) channel

prop_trailingReadTimes :: Property
prop_trailingReadTimes = once $ within timeLimit $ ioProperty $ do
    installed <- newTVarIO quietScope
    events <- newTVarIO []
    terminals <- newTVarIO []
    readCount <- newTVarIO (0 :: Int)
    buffered <- newTVarIO []
    hooks <- newTVarIO []
    let first = BL.pack [0x82, 0x01, 0x81, 0x18, 0x01]
        second = encodeReply [7, 8]
        install name = do
          when (name == "B") $ threadDelay 0.02
          atomically $ writeTVar installed quietScope
            { receiveInputStarting = atomically $ modifyTVar hooks (++ [(name, "input-starting")])
            , receiveAwaitInput = atomically $ modifyTVar hooks (++ [(name, "await")])
            , receiveProgress = \event -> atomically $ modifyTVar events (++
                [(name, progressEnd event, progressIndex event, progressObservedAt event)])
            , receiveComplete = \receipt remaining -> do
                decodedAt <- getMonotonicTime
                atomically $ do
                  modifyTVar terminals (++ [(name, receiptObservedAt receipt, decodedAt)])
                  modifyTVar buffered (++ [(name, remaining)])
            , receiveAbort = const $ fail "valid mux fixture unexpectedly aborted"
            }
        tracer = mkTracer $ \case
          TraceRecvMsg _ -> threadDelay 0.01
          _ -> pure ()
        callback = MiniProtocolCb $ \() channel -> withTimeoutSerial $ \timeoutFn -> do
          let counted = channel {recv = do
                atomically $ modifyTVar readCount (+ 1)
                recv channel}
          driver <- fixtureDriver timeoutFn (atomically $ readTVar installed) tracer
            (const $ pure ()) counted
          runPipelinedPeerWithDriver driver $ PeerPipelined $ twoRequests install
    replies <- withMuxPair nullTracer id $ \client server -> do
      sr <- Mux.runMiniProtocol
              server
              (Mux.MiniProtocolNum 2)
              Mux.ResponderDirectionOnly
              $ \channel -> do
                receiveBytes 4 channel
                send channel (first <> second)
                receiveBytes 2 channel
                pure ((), Nothing)
      cr <- Mux.runMiniProtocol
              client
              (Mux.MiniProtocolNum 2)
              Mux.InitiatorDirectionOnly
              (runMiniProtocolCb callback ())
      result <- awaitResult cr
      awaitResult sr
      pure result
    observed <- atomically $ readTVar events
    completedAt <- atomically $ readTVar terminals
    totalReads <- atomically $ readTVar readCount
    remaining <- atomically $ readTVar buffered
    called <- atomically $ readTVar hooks
    pure $ counterexample (show (observed, completedAt, totalReads, called, replies)) $
      case (observed, completedAt) of
        ([("A", 5, 0, a), ("B", 4, 0, b), ("B", 5, 1, c)], [("A", ta, da), ("B", tb, db)]) -> conjoin
          [ a === b, b === c, a === ta, ta === tb
          , totalReads === 1
          , remaining === [("A", True), ("B", False)]
          , property (a <= da && da < db)
          , replies === [Batch [1], Batch [7, 8]]
            -- A protects its start and its read. B starts from the five bytes
            -- A left over, observed by A's read: it protects its start and
            -- decodes them without waiting for input.
          , called === [ ("A", "input-starting"), ("A", "await"), ("A", "input-starting")
                       , ("B", "input-starting") ]
          ]
        _ -> property False

-- A decoder may read past its message's end before it finishes. The input it
-- leaves over then spans several reads and can exceed one chunk, although
-- every read fits the chunk bound. The next reply starts from all of it, with
-- the observations of both reads.
prop_lookaheadTrailing :: Property
prop_lookaheadTrailing = once $ within timeLimit $ ioProperty $ withTimeoutSerial $ \timeoutFn -> do
    let -- Eight bytes: the four of the first reply and four of the second,
        -- which hold its first element.
        (firstRead, secondRead) =
          BL.splitAt 8 (encodeReply [1] <> encodeReply [2, 24, 25, 26])
    raw <- fixedInputChannel [firstRead, secondRead]
    readCount <- newTVarIO (0 :: Int)
    reported <- newTVarIO []
    receipts <- newTVarIO []
    installed <- newTVarIO quietScope
    let -- Delay the second read, so that it is observed after the first.
        channel = raw { recv = do
          n <- atomically $ stateTVar readCount (\c -> (c, c + 1))
          when (n == 1) $ threadDelay 0.001
          recv raw }
        install name = atomically $ writeTVar installed quietScope
          { receiveProgress = \event ->
              atomically $ modifyTVar reported (++ [(name, progressObservedAt event)])
          , receiveComplete = \receipt _buffered ->
              atomically $ modifyTVar receipts (++ [(name, receiptObservedAt receipt)]) }
        codec reporter = (batchCodec reporter)
          { decode = \tok -> decode (batchCodec reporter) tok >>= readAhead }
    (driver :: Driver BatchProtocol AsClient (Maybe BL.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn codec
           (ProtocolSizeLimits (const 1024) (fromIntegral . BL.length))
           (ProtocolTimeLimits $ const $ Just 2)
           (fromIntegral (BL.length firstRead))
           (const $ atomically $ readTVar installed) (\_ _ -> pure ()) channel
    (replies, trailing) <- runPipelinedPeerWithDriver driver $
      PeerPipelined $ twoRequests install
    observed <- readTVarIO reported
    terminal <- readTVarIO receipts
    pure $ counterexample (show (replies, observed, terminal)) $ conjoin
      [ replies === [Batch [1], Batch [2, 24, 25, 26]]
      , property $ maybe True BL.null trailing
      , case (observed, terminal) of
          -- The first reply ends in the first read, although its decoder read
          -- ahead. The second starts from the ten bytes the first left over:
          -- its first element is in the first read, the others in the second.
          ([("A", a), ("B", b0), ("B", b1), ("B", b2), ("B", b3)], [("A", ra), ("B", rb)]) ->
            conjoin [ ra === a, b0 === a, property (a < b1), b1 === b2, b2 === b3, b3 === rb ]
          _ -> property False ]
  where
    -- Once done with input left over, read once more before returning both.
    readAhead :: DecodeStep BL.ByteString failure IO a
              -> IO (DecodeStep BL.ByteString failure IO a)
    readAhead (DecodePartial more) = pure $ DecodePartial $ \input ->
      more input >>= readAhead
    readAhead (DecodeDone message (Just rest)) | not (BL.null rest) =
      pure $ DecodePartial $ \input ->
        pure $ DecodeDone message (Just (rest <> maybe BL.empty id input))
    readAhead step = pure step

prop_blockedSend :: Property
prop_blockedSend = once $ within timeLimit $ ioProperty $ do
    gate <- newEmptyTMVarIO
    attemptedSecond <- newEmptyTMVarIO
    returnedFirst <- newEmptyTMVarIO
    firstTime <- newEmptyTMVarIO
    secondTime <- newEmptyTMVarIO
    calls <- newTVarIO (0 :: Int)
    -- Twice muxChannel's 0x3ffff-byte soft egress limit, so the
    -- second send stays blocked while the bearer write gate is closed.
    let values = replicate (2 * 0x3ffff) 1
        payload = encodeReply values
        final = encodeReply [2]
        tracer = mkTracer $ \case
          Mux.TraceChannelSendStart {} -> atomically $ do
            n <- readTVar calls
            writeTVar calls (n + 1)
            if n == 1 then putTMVar attemptedSecond () else pure ()
          _ -> pure ()
        sent ts = atomically $ do
          first <- isEmptyTMVar firstTime
          if first then putTMVar firstTime ts else putTMVar secondTime ts
        adapt bearer = bearer
          { write = \t tf sdu -> atomically (readTMVar gate) >> write bearer t tf sdu
          , writeMany = \t tf sdus -> atomically (readTMVar gate) >> writeMany bearer t tf sdus
          }
    (before, releasedAt, returnedAt) <- withMuxPair tracer adapt $ \client server -> do
      sr <- Mux.runMiniProtocol server (Mux.MiniProtocolNum 2) Mux.ResponderDirectionOnly
            $ \channel -> do
              receiveBytes (BL.length payload + BL.length final) channel
              pure ((), Nothing)
      cr <- Mux.runMiniProtocol client (Mux.MiniProtocolNum 2) Mux.InitiatorDirectionOnly
            $ \raw -> withTimeoutSerial $ \timeoutFn -> do
              (driver :: Driver BatchProtocol AsServer (Maybe BL.ByteString) IO)
                <- fixtureDriver timeoutFn (pure quietScope) nullTracer sent raw
              sendMessage driver ReflServerAgency (MsgResp (Batch values))
              atomically $ putTMVar returnedFirst ()
              sendMessage driver ReflServerAgency (MsgResp (Batch [2]))
              ts <- getMonotonicTime
              pure (ts, Nothing)
      atomically $ readTMVar returnedFirst >> readTMVar attemptedSecond
      before <- atomically $ tryReadTMVar secondTime
      releasedAt <- getMonotonicTime
      atomically $ putTMVar gate ()
      returnedAt <- awaitResult cr
      awaitResult sr
      pure (before, releasedAt, returnedAt)
    a <- atomically $ readTMVar firstTime
    b <- atomically $ readTMVar secondTime
    pure $ counterexample (show (before, a, b, releasedAt, returnedAt)) $ conjoin
      [ before === Nothing
      , property (a < releasedAt && releasedAt <= b && b <= returnedAt)
      ]

prop_malformedTail :: Property
prop_malformedTail = once $ within timeLimit $ ioProperty $ do
    progress <- newTVarIO []
    terminals <- newTVarIO []
    aborted <- newTVarIO []
    installed <- newTVarIO quietScope
    input <- newTVarIO $ Just $ BL.pack [0x82, 0x01, 0x82, 0x01, 0xff]
    let scope name = quietScope
          { receiveProgress = \event -> atomically $ do
              modifyTVar progress (++ [(name, progressIndex event)])
              writeTVar installed (scope "replacement")
          , receiveComplete = \_ _buffered -> atomically $ modifyTVar terminals (++ [name])
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (++ [name])
          }
        channel = Channel
          { send = const $ pure ()
          , recv = atomically $ do
              bytes <- readTVar input
              writeTVar input Nothing
              pure bytes
          }
    result <- try $ withTimeoutSerial $ \timeoutFn -> do
      driver <- fixtureDriver timeoutFn (atomically $ readTVar installed)
        nullTracer (const $ pure ()) channel
      void $ runPipelinedPeerWithDriver driver $ PeerPipelined $
        twoRequests $ \name -> atomically $ writeTVar installed (scope name)
    p <- atomically $ readTVar progress
    t <- atomically $ readTVar terminals
    a <- atomically $ readTVar aborted
    pure $ counterexample (show (result :: Either DecoderFailure (), p, t, a)) $ conjoin
      [ p === [("A", 0)]
      , t === []
      , a === ["A"]
      , property $ case result of Left _ -> True; Right _ -> False
      ]

receiveOne :: BatchCodec
           -> ReceiveScope IO -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString -> IO Batch
receiveOne codec scope = receiveWith codec (pure scope)

-- Receive one reply with a fresh driver, acquiring its scope with the given action.
receiveWith :: BatchCodec
            -> IO (ReceiveScope IO) -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString
            -> IO Batch
receiveWith codec getScope messageLimit inputLimit fatal channel = withTimeoutSerial $ \timeoutFn -> do
    (driver :: Driver BatchProtocol AsClient (Maybe BL.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn codec
           (ProtocolSizeLimits (const messageLimit) (fromIntegral . BL.length))
           (ProtocolTimeLimits $ const fatal)
           (fromIntegral inputLimit) (const getScope) (\_ _ -> pure ()) channel
    (message, _) <- recvMessage driver @StBusy ReflServerAgency (initialDState driver)
    case message of
      SomeMessage (MsgResp batch) -> pure batch

-- The driver refuses a zero chunk bound and one of 'maxChunkBound' or more,
-- before it reads, and accepts the largest bound below it.
prop_chunkBounds :: Property
prop_chunkBounds = once $ within timeLimit $ ioProperty $ do
    rejected <- mapM (\bound -> reply bound >>= \result -> pure $
                       counterexample (show bound) $
                       fmap (const ()) result
                         === Left (Just InvalidProgressChunkBound))
                     [0, maxChunkBound, maxBound]
    accepted <- reply (maxChunkBound - 1)
    pure $ conjoin $ (fmap (const ()) accepted === Right ()) : rejected
  where
    reply :: SizeInBytes -> IO (Either (Maybe ProgressFailure) Batch)
    reply bound = do
      channel <- fixedInputChannel [encodeReply [1]]
      either (Left . fromException) Right
        <$> try (receiveWith batchCodec (pure quietScope) 1024
                   (fromIntegral bound) (Just 1) channel)

-- Split the input at the given lengths; a zero length makes an empty read.
splitAtCuts :: [Int] -> BL.ByteString -> [BL.ByteString]
splitAtCuts [] bytes = [bytes]
splitAtCuts (n : ns) bytes = let (a, b) = BL.splitAt (fromIntegral n) bytes
                             in a : splitAtCuts ns b

prop_fragmentation :: Property
prop_fragmentation =
    forAll (listOf (chooseInt (0, 8))) $ \cuts -> within timeLimit $ ioProperty $ do
    let wire = encodeReply [24, 25] <> encodeReply [1]
    channel <- fixedInputChannel (BL.empty : splitAtCuts cuts wire)
    installed <- newTVarIO (\_ _ _ -> pure ())
    events <- newTVarIO []
    let install name = atomically $ writeTVar installed $ \_ end index ->
          atomically $ modifyTVar events (++ [(name, end, index)])
    replies <- runFixture (atomically $ readTVar installed) install channel
    observed <- atomically $ readTVar events
    pure $ counterexample (show (cuts, replies, observed)) $ conjoin
      [ replies === [Batch [24, 25], Batch [1]]
      , observed === [("A", 5, 0), ("A", 7, 1), ("B", 4, 0)] ]

-- What a receive left behind: its result, the indices of the elements its
-- scope accepted, and how often each of its other callbacks ran.
data Outcome = Outcome
  { outcomeResult    :: Either SomeException Batch
  , outcomeAccepted  :: [Word32]
  , outcomeStarts    :: Int -- ^ 'receiveInputStarting'
  , outcomeAborts    :: Int
  , outcomeTerminals :: Int
  } deriving Show

receiveOutcome :: BatchCodec
               -> ProgressLimits -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString
               -> IO Outcome
receiveOutcome codec limits protocolLimit inputLimit fatal channel = do
    progress <- newTVarIO []
    starts <- newTVarIO (0 :: Int)
    aborted <- newTVarIO (0 :: Int)
    completed <- newTVarIO (0 :: Int)
    let scope = quietScope
          { receiveLimits = limits
          , receiveInputStarting = atomically $ modifyTVar starts (+ 1)
          , receiveProgress = \event -> atomically $ modifyTVar progress (++ [progressIndex event])
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1)
          , receiveComplete = \_ _buffered -> atomically $ modifyTVar completed (+ 1) }
    result <- try $ receiveOne codec scope protocolLimit inputLimit fatal channel
    Outcome result <$> readTVarIO progress <*> readTVarIO starts
                   <*> readTVarIO aborted <*> readTVarIO completed

-- The receive failed as expected after accepting these elements, aborted once
-- and never completed.
failedReceive :: (SomeException -> Property) -> [Word32] -> Outcome -> Property
failedReceive expected accepted outcome = counterexample (show outcome) $ conjoin
    [ either expected (const $ property False) (outcomeResult outcome)
    , outcomeAccepted outcome === accepted
    , outcomeAborts outcome === 1
    , outcomeTerminals outcome === 0 ]

failsWith :: ProgressFailure -> SomeException -> Property
failsWith expected err = fromException err === Just expected

exceedsSizeLimit :: SomeException -> Property
exceedsSizeLimit err = counterexample (show err) $ case fromException err of
    Just ExceededSizeLimit {} -> True
    _                         -> False

-- One physical read also contains the following reply. Limits must apply to
-- this message's consumption rather than indiscriminately charging that tail.
-- The receive's start takes publication protection, and so does the read
-- unless it fails the chunk bound.
checkReceiveFailure
    :: BatchCodec
    -> ProgressLimits -> Word -> Int -> (SomeException -> Property) -> [Word32] -> IO Property
checkReceiveFailure codec limits protocolLimit inputLimit expected accepted = do
    channel <- fixedInputChannel [wire]
    outcome <- receiveOutcome codec limits protocolLimit inputLimit (Just 1) channel
    pure $ conjoin
      [ failedReceive expected accepted outcome
      , outcomeStarts outcome === if BL.length wire > fromIntegral inputLimit then 1 else 2 ]
  where
    wire = encodeReply [24, 25] <> encodeReply [3]

prop_progressLimits :: Property
prop_progressLimits = once $ within timeLimit $ ioProperty $ conjoin <$> sequence
    [ -- An element ending beyond the limit is rejected before it is
      -- published.
      checkReceiveFailure batchCodec (ProgressLimits 512 8) 4 4096
        exceedsSizeLimit []
    , checkReceiveFailure batchCodec (ProgressLimits 512 8) 6 4096
        exceedsSizeLimit [0]
    , checkReceiveFailure batchCodec (ProgressLimits 1 8) 1024 4096
        (failsWith $ ProgressElementLimit 2 1) []
    , checkReceiveFailure batchCodec (ProgressLimits 512 1) 1024 4096
        (failsWith $ ProgressCountLimit 1) [0]
      -- A zero count admits no element, even from a codec which emits.
    , checkReceiveFailure batchCodec (ProgressLimits 512 0) 1024 4096
        (failsWith $ ProgressCountLimit 0) []
    , checkReceiveFailure batchCodec (ProgressLimits 512 8) 1024 2
        (failsWith $ ProgressInputLimit 11 2) [] ]

-- An oversized reply fails with 'ExceededSizeLimit', whatever the reads. Both
-- limits admit the first element and stop the second.
prop_oversizedSplits :: Property
prop_oversizedSplits =
    forAll (listOf (chooseInt (0, 8))) $ \cuts -> within timeLimit $ ioProperty $
      conjoin <$> sequence
        [ failsAs cuts (ProgressLimits 512 8) 5 exceedsSizeLimit
        , failsAs cuts (ProgressLimits 512 8) 6 exceedsSizeLimit ]
  where
    failsAs cuts limits protocolLimit expected = do
      channel <- fixedInputChannel $
        splitAtCuts cuts (encodeReply [24, 25] <> encodeReply [3])
      outcome <- receiveOutcome batchCodec limits protocolLimit 4096 (Just 1) channel
      pure $ counterexample (show (cuts, limits, protocolLimit)) $
        failedReceive expected [0] outcome

-- A partial reply which already exceeds its size limit fails as soon as its
-- decoder asks for more input, rather than waiting for it.
prop_outgrownReply :: Property
prop_outgrownReply = once $ within timeLimit $ ioProperty $ do
    readCount <- newTVarIO (0 :: Int)
    let stalled = Channel
          { send = const $ pure ()
          , recv = do
              n <- atomically $ stateTVar readCount (\c -> (c, c + 1))
              if n == 0
                then pure $ Just $ BL.pack [0x82, 0x01, 0x82]
                else threadDelay 3600 >> pure Nothing
          }
    -- No time limit: only the size limit can end this receive.
    waiting <- receiveOutcome batchCodec (ProgressLimits 512 8) 2 4096 Nothing stalled
    reads' <- readTVarIO readCount
    -- One-byte reads within a one-byte chunk bound: the second read
    -- outgrows the limit before a third could start publication.
    oneByte <- fixedInputChannel $ map BL.singleton $ BL.unpack $ encodeReply [24, 25]
    fragmented' <- receiveOutcome batchCodec (ProgressLimits 512 8) 1 1 (Just 1) oneByte
    pure $ conjoin
      [ failedReceive exceedsSizeLimit [] waiting
      , reads' === 1
      , failedReceive exceedsSizeLimit [] fragmented'
        -- The receive's start and both reads.
      , outcomeStarts fragmented' === 3 ]

-- A failing scope provider has undone its own acquisition. Its exception
-- surfaces unchanged, before any read, and no scope is aborted.
prop_scopeFailure :: Property
prop_scopeFailure = once $ within timeLimit $ ioProperty $ do
    readCount <- newTVarIO (0 :: Int)
    let failure = userError "no scope for this reply"
        channel = Channel
          { send = const $ pure ()
          , recv = do
              atomically $ modifyTVar readCount (+ 1)
              pure $ Just $ encodeReply [1]
          }
    result <- try $ receiveWith batchCodec (throwIO failure) 1024 4096 (Just 1) channel
    reads' <- readTVarIO readCount
    pure $ conjoin [ fmap (const ()) result === Left failure, reads' === 0 ]

prop_invalidRanges :: Property
prop_invalidRanges = once $ within timeLimit $ ioProperty $ fmap conjoin . sequence $
    [ checkReceiveFailure (rewritingCodec (const (ByteSpan 3 99)))
        (ProgressLimits 512 8) 1024 4096 (failsWith $ ProgressBeyondInput 99 11) []
      -- The second element, 25, starts at byte 5.
    , checkReceiveFailure (rewritingCodec (\byteSpan ->
          if spanStart byteSpan == 5 then ByteSpan 0 1 else byteSpan))
        (ProgressLimits 512 8) 1024 4096 (failsWith $ InvalidProgressRange 0 1) [0]
    , checkReceiveFailure (rewritingCodec (const (ByteSpan 3 3)))
        (ProgressLimits 512 8) 1024 4096 (failsWith $ InvalidProgressRange 3 3) []
    ] ++
    -- An endpoint just past the Word32 range needs a wider 'Word'. It
    -- exceeds the limit even when the protocol's is larger: a receive is
    -- limited to what 'SizeInBytes' can count.
    [ endpoint
    | maxBound > maxWord32
    , protocolLimit <- [maxWord32, maxBound]
    , let endpoint = checkOversizedEndpoint protocolLimit ]
  where
    end :: Word
    end = maxWord32 + 2

    checkOversizedEndpoint protocolLimit =
      checkReceiveFailure (rewritingCodec (const (ByteSpan 3 end)))
        (ProgressLimits maxBound maxBound) protocolLimit 4096 exceedsSizeLimit []

prop_callbackFailures :: Property
prop_callbackFailures = once $ within timeLimit $ ioProperty $ conjoin <$> forM ["start", "input-start", "progress", "terminal"] (\phase -> do
    values <- newTVarIO []
    aborted <- newTVarIO (0 :: Int)
    starts <- newTVarIO (0 :: Int)
    let reject at = when (phase == at) (throwIO $ userError "consumer rejected input")
        -- The first input start is the receive's, the second the read's.
        startPhase = do
          n <- atomically $ stateTVar starts (\c -> (c, c + 1))
          pure $ if n == 0 then "start" else "input-start"
        scope = quietScope
          { receiveInputStarting = startPhase >>= reject
          , receiveProgress = \event -> do
              when (progressIndex event == 1) (reject "progress")
              atomically $ modifyTVar values (++ [progressIndex event])
          , receiveComplete = \_ _ -> reject "terminal"
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
    channel <- fixedInputChannel [encodeReply [1, 2]]
    result <- try $ receiveOne batchCodec scope 1024 4096 (Just 1) channel
    accepted <- atomically $ readTVar values
    aborts <- atomically $ readTVar aborted
    pure $ counterexample (show (phase, result :: Either SomeException Batch, accepted, aborts)) $ conjoin
      [ aborts === 1
      , accepted === case phase of "progress" -> [0]; "terminal" -> [0, 1]; _ -> []
      , property $ case result of Left _ -> True; Right _ -> False ])

prop_asyncBoundaries :: Property
prop_asyncBoundaries = once $ within timeLimit $ ioProperty $ conjoin <$> forM ["start", "input-start", "await", "progress", "terminal"] (\phase -> do
    entered <- newEmptyTMVarIO
    blocked <- newEmptyTMVarIO
    values <- newTVarIO []
    aborted <- newTVarIO (0 :: Int)
    completed <- newTVarIO (0 :: Int)
    starts <- newTVarIO (0 :: Int)
    let pause at = when (phase == at) $ do
          atomically $ putTMVar entered ()
          atomically $ readTMVar blocked
        -- The first input start is the receive's, the second the read's.
        startPhase = do
          n <- atomically $ stateTVar starts (\c -> (c, c + 1))
          pure $ if n == 0 then "start" else "input-start"
        scope = quietScope
          { receiveInputStarting = startPhase >>= pause
          , receiveAwaitInput = pause "await"
          , receiveProgress = \event -> do
              atomically $ modifyTVar values (++ [progressIndex event])
              pause "progress"
          , receiveComplete = \_ _buffered -> pause "terminal" >> atomically (modifyTVar completed (+ 1))
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
    channel <- fixedInputChannel [encodeReply [1, 2]]
    withAsync (receiveOne batchCodec scope 1024 4096 (Just 1) channel) $ \receiver -> do
      atomically $ readTMVar entered
      cancel receiver
    accepted <- atomically $ readTVar values
    aborts <- atomically $ readTVar aborted
    terminals <- atomically $ readTVar completed
    pure $ counterexample (show (phase, accepted, aborts, terminals)) $ conjoin
      [ aborts === 1, terminals === 0
      , accepted === case phase of "progress" -> [0]; "terminal" -> [0, 1]; _ -> [] ])

prop_fatalTimeout :: Property
prop_fatalTimeout = once $ within timeLimit $ ioProperty $ do
    aborted <- newTVarIO (0 :: Int)
    blocked <- newEmptyTMVarIO
    let scope = quietScope { receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
        channel = Channel { send = const $ pure ()
                          , recv = atomically $ readTMVar blocked }
    result <- try $ receiveOne batchCodec scope 1024 4096 (Just 0.02) channel
    aborts <- atomically $ readTVar aborted
    pure $ counterexample (show (result :: Either SomeException Batch, aborts)) $ conjoin
      [ aborts === 1, property $ case result of
          Left err -> case fromException err of Just ExceededTimeLimit{} -> True; _ -> False
          Right _ -> False ]

prop_lateReporter :: Property
prop_lateReporter = once $ within timeLimit $ ioProperty $ do
    saved <- newTVarIO Nothing
    values <- newTVarIO []
    let codec = withReporter $ \reporter -> do
          atomically $ writeTVar saved (Just reporter)
          pure reporter
        scope = quietScope { receiveProgress = \event -> atomically $ modifyTVar values (++ [progressIndex event]) }
    channel <- fixedInputChannel [encodeReply [1]]
    _ <- receiveOne codec scope 1024 4096 (Just 1) channel
    Just reporter <- atomically $ readTVar saved
    result <- try $ reportElement reporter (ByteSpan 4 5)
    accepted <- atomically $ readTVar values
    pure $ counterexample (show (result :: Either ProgressFailure (), accepted)) $
      conjoin [result === Left ProgressScopeClosed, accepted === [0]]

prop_cancelledSend :: Property
prop_cancelledSend = once $ within timeLimit $ ioProperty $ do
    entered <- newEmptyTMVarIO
    blocked <- newEmptyTMVarIO
    observations <- newTVarIO []
    let channel = Channel { send = \_ -> atomically (putTMVar entered ()) >> atomically (readTMVar blocked)
                          , recv = pure Nothing }
    withTimeoutSerial $ \timeoutFn -> do
      (driver :: Driver BatchProtocol AsClient (Maybe BL.ByteString) IO)
        <- fixtureDriver timeoutFn (pure quietScope) nullTracer
             (\at -> atomically $ modifyTVar observations (++ [at])) channel
      withAsync (sendMessage driver ReflClientAgency (MsgReq ())) $ \sender -> do
        atomically $ readTMVar entered
        cancel sender
    observed <- atomically $ readTVar observations
    pure $ observed === []

prop_noElementProgress :: Property
prop_noElementProgress = once $ within timeLimit $ ioProperty $ do
    receipts <- newTVarIO []
    let codec = withReporter (\_ -> pure noElementReporter)
        scope = quietScope
          { receiveLimits = ProgressLimits 0 0
          , receiveProgress = const $ fail "no-element context received progress"
          , receiveComplete = \receipt _buffered -> atomically $ modifyTVar receipts (++ [receiptBytes receipt]) }
    channel <- fixedInputChannel [encodeReply [1, 2] <> encodeReply [3]]
    batch <- receiveOne codec scope 1024 4096 (Just 1) channel
    observed <- atomically $ readTVar receipts
    pure $ conjoin [observed === [5], batch === Batch [1, 2]]

prop_inputBoundaries :: Property
prop_inputBoundaries = once $ within timeLimit $ ioProperty $ do
    events <- newTVarIO []
    elementTimes <- newTVarIO []
    terminalTimes <- newTVarIO []
    startTimes <- newTVarIO []
    protected <- newTVarIO False
    let note event = atomically $ modifyTVar events (++ [event])
        -- Decoding runs between an input start and the next await, under the
        -- publication protection the start took.
        notePublished event = do
          active <- atomically $ readTVar protected
          unless active $ fail (event ++ " had no publication protection")
          note event
        scope = quietScope
          { receiveAwaitInput = note "await" >> atomically (writeTVar protected False)
          , receiveInputStarting = do
              note "publish"
              now <- getMonotonicTime
              atomically $ writeTVar protected True >> modifyTVar startTimes (++ [now])
          , receiveProgress = \event -> do
              notePublished ("tx" ++ show (progressIndex event))
              atomically $ modifyTVar elementTimes (++ [progressObservedAt event])
          , receiveComplete = \receipt _buffered -> do
              notePublished "done"
              atomically $ modifyTVar terminalTimes (++ [receiptObservedAt receipt]) }
    -- The first element is in the first nonempty read, the last in the
    -- second, and the middle one spans both.
    raw <- fixedInputChannel [ BL.empty, BL.pack [0x82, 0x01, 0x83, 0x01, 0x18]
                             , BL.empty, BL.pack [0x18, 0x18, 0x19] ]
    let channel = raw { recv = do
          active <- atomically $ readTVar protected
          when active (fail "blocking read retained publication protection")
          recv raw }
    _ <- receiveOne batchCodec scope 1024 4096 (Just 1) channel
    observed <- atomically $ readTVar events
    elementsAt <- atomically $ readTVar elementTimes
    terminals <- atomically $ readTVar terminalTimes
    starts <- atomically $ readTVar startTimes
    -- The receive's start takes protection too. Each empty read publishes
    -- nothing and is followed by another await.
    pure $ counterexample (show (observed, elementsAt, terminals, starts)) $ conjoin
      [ observed === [ "publish", "await", "await", "publish", "tx0"
                     , "await", "await", "publish", "tx1", "tx2", "done" ]
        -- Each read takes protection before its timestamp.
      , property $ case (starts, elementsAt, terminals) of
          ([_, firstRead, secondRead], [first, second, third], [terminal]) ->
            firstRead <= first && first <= secondRead && secondRead <= second
              && second == third && third == terminal
          _ -> False ]

prop_emptyPublication :: Property
prop_emptyPublication = once $ within timeLimit $ ioProperty $ do
    hooks <- newTVarIO []
    let note hook = atomically $ modifyTVar hooks (++ [hook])
        scope = quietScope
          { receiveInputStarting = note "input-starting"
          , receiveAwaitInput = note "await"
          , receiveAbort = \_ -> note "abort" }
    channel <- fixedInputChannel [BL.empty, BL.empty]
    result <- try $ receiveOne batchCodec scope 1024 4096 (Just 1) channel
    called <- atomically $ readTVar hooks
    -- Only the receive's start takes protection. An await precedes each read,
    -- the two empty ones and the EOF, which fails the receive.
    pure $ counterexample (show (result :: Either SomeException Batch, called)) $ conjoin
      [ called === ["input-starting", "await", "await", "await", "abort"]
      , property $ case result of Left _ -> True; Right _ -> False ]

prop_byteSpanAnnotations :: Property
prop_byteSpanAnnotations = once $
    let bytes = BL.pack [0x82, 0x01, 0x81, 0x18, 0x01]
        annotated = Utils.WithByteSpan (id, 3, 5)
        Utils.WithBytes original decoded = Utils.runWithByteSpan bytes annotated
    in conjoin [original === BL.pack [0x18, 0x01], decoded === bytes]

-- The largest message a receive can count, as a native 'Word'.
maxWord32 :: Word
maxWord32 = fromIntegral (maxBound :: Word32)

-- Always check the native Word maximum. On wider platforms, also check a
-- protocol limit just above the Word32 range. Narrowing it to Word32 would
-- wrap it to 5 and reject this seven-byte reply.
prop_fixedWidthBounds :: Property
prop_fixedWidthBounds = once $ within timeLimit $ ioProperty $ conjoin <$> mapM receiveWithin protocolLimits
  where
    protocolLimits = maxBound : [2 ^ (32 :: Int) + 5 | maxBound > maxWord32]

    receiveWithin :: Word -> IO Property
    receiveWithin protocolLimit = do
      values <- newTVarIO []
      receipts <- newTVarIO []
      let scope = quietScope
            { receiveLimits = ProgressLimits maxBound maxBound
            , receiveProgress = \event -> atomically $ modifyTVar values (++ [progressIndex event])
            , receiveComplete = \receipt _buffered -> atomically $ modifyTVar receipts (++ [receiptBytes receipt]) }
      channel <- fixedInputChannel [encodeReply [24, 25] <> encodeReply [3]]
      result <- try $ receiveOne batchCodec scope protocolLimit 11 (Just 1) channel
      accepted <- atomically $ readTVar values
      terminal <- atomically $ readTVar receipts
      pure $ counterexample (show protocolLimit) $ conjoin
        [ either (Left . show) Right (result :: Either SomeException Batch) === Right (Batch [24, 25])
        , accepted === [0, 1], terminal === [7] ]

-- | A batch reply and the reads it arrives in, as a channel may deliver it.
data ChunkedReply = ChunkedReply
  { chunkedValues :: [Word]
  , chunkedReads  :: [Int]
    -- ^ The size of each read, 0 for an empty one. They add up to the length
    -- of the encoded reply.
  }
  deriving Show

-- | The encoded reply, cut into its reads.
chunkedBytes :: ChunkedReply -> [BL.ByteString]
chunkedBytes ChunkedReply { chunkedValues, chunkedReads } =
    go chunkedReads (encodeReply chunkedValues)
  where
    go []             _     = []
    go (size : sizes) bytes = let (chunk, rest) = BL.splitAt (fromIntegral size) bytes
                              in  chunk : go sizes rest

instance Arbitrary ChunkedReply where
    arbitrary = do
      values <- listOf genCborWord
      reads' <- genReads (replyLength values)
      pure (ChunkedReply values reads')
      where
        -- Mostly reads shorter than an element, so that elements are split
        -- across reads, with some longer and some empty ones.
        genReads :: Int -> Gen [Int]
        genReads 0         = pure []
        genReads remaining = do
          size <- frequency [ (1, pure 0)
                            , (6, choose (1, 4))
                            , (2, choose (5, 16))
                            , (1, choose (17, 64)) ]
          let size' = min size remaining
          (size' :) <$> genReads (remaining - size')

    -- Shrink the values, keeping the reads where they fit, or merge two
    -- adjacent reads.
    shrink ChunkedReply { chunkedValues, chunkedReads } =
         [ ChunkedReply values' (fitReads (replyLength values') chunkedReads)
         | values' <- shrinkList shrink chunkedValues ]
      ++ [ ChunkedReply chunkedValues reads'
         | reads' <- mergeAdjacent chunkedReads ]
      where
        fitReads :: Int -> [Int] -> [Int]
        fitReads remaining []             = [remaining | remaining > 0]
        fitReads 0         _              = []
        fitReads remaining (size : sizes) =
          let size' = min size remaining
          in  size' : fitReads (remaining - size') sizes

        mergeAdjacent :: [Int] -> [[Int]]
        mergeAdjacent (x : y : rest) =
          (x + y : rest) : map (x :) (mergeAdjacent (y : rest))
        mergeAdjacent _ = []

-- | Words of every CBOR width, 1, 2, 3, 5 and 9 bytes, and the values where the
-- width changes.
genCborWord :: Gen Word
genCborWord = frequency
    [ (5, oneof [ choose (0, 23), choose (24, 0xff), choose (0x100, 0xffff)
                , choose (0x10000, 0xffffffff), choose (0x100000000, maxBound) ])
    , (1, elements [ 23, 24, 0xff, 0x100, 0xffff, 0x10000
                   , 0xffffffff, 0x100000000, maxBound ])
    ]

replyLength :: [Word] -> Int
replyLength = fromIntegral . BL.length . encodeReply

-- Decode a generated reply, fed in its reads, with a codec built by
-- 'mkProgressCodecCborLazyBS'. The decoder must report one span per element,
-- in order, covering exactly that element's encoding, and must report it while
-- the read that completes the element is being decoded.
prop_elementSpans :: Property
prop_elementSpans = property $ within timeLimit . elementSpans
  where
    elementSpans :: ChunkedReply -> Property
    elementSpans reply@ChunkedReply { chunkedValues = values } =
        tabulate "element widths" (map (show . byteLength) encoded) $
        cover 50 (any splitAcrossReads expected) "an element split across reads" $
        cover 10 (0 `elem` chunkedReads reply) "an empty read" $
        ioProperty $ do
          -- Bytes supplied before the read being decoded, and including it.
          supplied <- newIORef (0, 0)
          reported <- newIORef []
          let reporter = UnsafeElementReporter $ \byteSpan -> do
                during <- readIORef supplied
                modifyIORef' reported ((byteSpan, during) :)
          result <- decode (unboundedCodec reporter) SingBusy
                    >>= feed supplied chunks
          spans <- reverse <$> readIORef reported
          pure $ counterexample (show (chunks, spans)) $ conjoin
            [ result === Right (values, True)
            , map fst spans === expected
            , map (slice message . fst) spans === encoded
              -- Reported as soon as the element is complete, not later.
            , conjoin [ counterexample (show (byteSpan, during)) $
                          before < spanEnd byteSpan && spanEnd byteSpan <= after
                      | (byteSpan, during@(before, after)) <- spans ]
            ]
      where
        message  = encodeReply values
        encoded  = map (CBOR.toLazyByteString . CBOR.encodeWord) values
        envelope = byteLength message - sum (map byteLength encoded)
        offsets  = scanl (+) envelope (map byteLength encoded)
        expected = zipWith ByteSpan offsets (drop 1 offsets)
        chunks   = chunkedBytes reply

        -- Where one read ends and the next begins.
        boundaries :: [Word]
        boundaries = scanl1 (+) (map fromIntegral (chunkedReads reply))

        splitAcrossReads :: ByteSpan -> Bool
        splitAcrossReads ByteSpan { spanStart, spanEnd } =
          any (\boundary -> spanStart < boundary && boundary < spanEnd) boundaries

        byteLength :: BL.ByteString -> Word
        byteLength = fromIntegral . BL.length

        slice :: BL.ByteString -> ByteSpan -> BL.ByteString
        slice bytes ByteSpan { spanStart, spanEnd } =
          BL.take (fromIntegral (spanEnd - spanStart)) (BL.drop (fromIntegral spanStart) bytes)

        -- Feed the reads in order, recording the bytes supplied around each, and
        -- return the decoded values and whether nothing was left over.
        feed :: IORef (Word, Word)
             -> [BL.ByteString]
             -> DecodeStep BL.ByteString CBOR.DeserialiseFailure IO
                  (SomeMessage (StBusy :: BatchProtocol))
             -> IO (Either String ([Word], Bool))
        feed supplied (chunk : rest) (DecodePartial k) = do
          (_, after) <- readIORef supplied
          writeIORef supplied (after, after + byteLength chunk)
          k (Just chunk) >>= feed supplied rest
        feed _ [] DecodePartial {} = pure $ Left "the decoder wants more input"
        feed _ _ (DecodeDone (SomeMessage (MsgResp (Batch decoded))) trailing) =
          pure $ Right (decoded, maybe True BL.null trailing)
        feed _ _ (DecodeFail failure) = pure $ Left (show failure)



-- A reply codec without the fixture's bound on the batch length. It only
    -- decodes replies.
    unboundedCodec :: BatchCodec
    unboundedCodec = mkProgressCodecCborLazyBS (const mempty) decodeReply
      where
        decodeReply :: ActiveState st
                    => StateToken (st :: BatchProtocol)
                    -> ProgressDecoder IO (SomeMessage st)
        decodeReply = \case
          SingBusy -> do
            count <- liftDecoder Silent $ do
              _ <- CBOR.decodeListLenOf 2
              _ <- CBOR.decodeWord
              CBOR.decodeListLen
            SomeMessage . MsgResp . Batch
              <$> replicateM count (liftDecoder Emit CBOR.decodeWord)
          SingIdle -> fail "not a reply"
          tok@SingDone -> notActiveState tok
