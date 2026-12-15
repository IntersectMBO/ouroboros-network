{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}

-- | Production progress-adapter checks using CBOR and ordinary mux runners.
module Test.Ouroboros.Network.Driver.Progress (tests) where

import Control.Concurrent.Class.MonadSTM
import Control.Concurrent.Class.MonadSTM.Strict qualified as Strict
import Control.DeepSeq (NFData (rnf))
import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad (forM, replicateM, unless, void, when)
import Control.Monad.Class.MonadAsync (cancel, link, withAsync)
import Control.Monad.Class.MonadTime.SI (DiffTime, Time, getMonotonicTime)
import Control.Monad.Class.MonadTimer.SI (threadDelay)
import Control.Tracer (Tracer, mkTracer, nullTracer)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.Word (Word32)

import Codec.CBOR.Decoding qualified as CBOR
import Codec.CBOR.Encoding qualified as CBOR
import Codec.CBOR.Read qualified as CBOR
import Codec.CBOR.Write qualified as CBOR

import Network.TypedProtocol.Codec
import Network.TypedProtocol.Codec.CBOR (mkCodecCborLazyBS)
import Network.TypedProtocol.Core
import Network.TypedProtocol.Driver (Driver (..), runPipelinedPeerWithDriver)
import Network.TypedProtocol.Peer
import Network.TypedProtocol.ReqResp.Type

import Ouroboros.Network.Channel
import Ouroboros.Network.Driver.Limits
import Ouroboros.Network.Driver.Progress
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
    [ testProperty "a receive keeps the scope it acquired, whatever is installed later"
        prop_capturedScope
    , testProperty "coalesced replies retain separate scopes and receipts"
        prop_coalesced
    , testProperty "strict byte input preserves fragmented messages and buffered reply times"
        prop_strictByteInput
    , testProperty "the driver preserves read times across trailing replies"
        prop_trailingReadTimes
    , testProperty "input a decoder read ahead may span reads and exceed one chunk"
        prop_lookaheadTrailing
    , testProperty "blocked sends are timestamped only after send returns"
        prop_blockedSend
    , testProperty "a malformed tail aborts the original scope"
        prop_malformedTail
    , testProperty "generated fragmentation and empty chunks preserve messages and receipts"
        prop_fragmentation
    , testProperty "protocol and input-chunk bounds fail the receive"
        prop_receiveBounds
    , testProperty "an oversized reply exceeds the size limit however it is split"
        prop_oversizedSplits
    , testProperty "a reply that outgrows its size limit fails before the next read"
        prop_outgrownReply
    , testProperty "a failed scope acquisition surfaces unchanged and aborts nothing"
        prop_scopeFailure
    , testProperty "callback exceptions abort the receive once"
        prop_callbackFailures
    , testProperty "async interruption cleans up every receive boundary once"
        prop_asyncBoundaries
    , testProperty "the existing fatal timeout aborts a stalled response"
        prop_fatalTimeout
    , testProperty "cancelling a blocked send produces no completion observation"
        prop_cancelledSend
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
    ]

-- Each IO property must finish within five seconds.
timeLimit :: Int
timeLimit = 5000000 -- microseconds

newtype Batch = Batch [Word]
  deriving (Eq, Show)

instance NFData Batch where
    rnf (Batch values) = rnf values

type BatchProtocol = ReqResp () Batch

-- The codec a protocol would use: one codec for both directions, built with
-- 'mkCodecCborLazyBS'.
batchCodec :: Codec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
batchCodec = mkCodecCborLazyBS encodeBatchMsg decodeBatchMsg
  where
    encodeBatchMsg :: Message BatchProtocol st st'
                   -> CBOR.Encoding
    encodeBatchMsg = \case
      MsgReq ()              -> CBOR.encodeListLen 1 <> CBOR.encodeWord 0
      MsgResp (Batch values) -> encodeBatch values
      MsgDone                -> CBOR.encodeListLen 1 <> CBOR.encodeWord 2

    decodeBatchMsg :: ActiveState st
                   => StateToken (st :: BatchProtocol)
                   -> CBOR.Decoder s (SomeMessage st)
    decodeBatchMsg = \case
      SingBusy -> do
        outer <- CBOR.decodeListLen
        tag <- CBOR.decodeWord
        unless (outer == 2 && tag == 1) $ fail "invalid batch envelope"
        count <- CBOR.decodeListLen
        unless (count > 0 && count <= 8) $ fail "invalid fixture batch count"
        SomeMessage . MsgResp . Batch <$> replicateM count CBOR.decodeWord

      SingIdle -> do
        _ <- CBOR.decodeListLenOf 1
        tag <- CBOR.decodeWord
        case tag of
          0 -> pure $ SomeMessage $ MsgReq ()
          2 -> pure $ SomeMessage MsgDone
          _ -> fail "invalid idle message"

      tok@SingDone -> notActiveState tok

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
    YieldPipelined ReflClientAgency (MsgReq ()) (replyReceiver install "A") $
    YieldPipelined ReflClientAgency (MsgReq ()) (replyReceiver install "B") $
    Collect Nothing $ \first ->
    Collect Nothing $ \second ->
    Yield ReflClientAgency MsgDone $
    Done ReflNobodyAgency [first, second]

-- 'twoRequests' with a third request.
threeRequests :: (String -> IO ())
              -> Peer BatchProtocol AsClient (Pipelined Z Batch) StIdle IO [Batch]
threeRequests install =
    YieldPipelined ReflClientAgency (MsgReq ()) (replyReceiver install "A") $
    YieldPipelined ReflClientAgency (MsgReq ()) (replyReceiver install "B") $
    YieldPipelined ReflClientAgency (MsgReq ()) (replyReceiver install "C") $
    Collect Nothing $ \first ->
    Collect Nothing $ \second ->
    Collect Nothing $ \third ->
    Yield ReflClientAgency MsgDone $
    Done ReflNobodyAgency [first, second, third]

-- Install the named scope, then receive the reply.
replyReceiver :: (String -> IO ())
              -> String
              -> Receiver BatchProtocol AsClient StBusy StIdle IO Batch
replyReceiver install name = ReceiverEffect $ do
    install name
    pure $ ReceiverAwait ReflServerAgency $ \(MsgResp response) -> ReceiverDone response

runFixture :: IO (ReceiveScope IO) -> (String -> IO ()) -> Channel IO BL.ByteString -> IO [Batch]
runFixture getScope install channel = withTimeoutSerial $ \timeoutFn -> do
    driver <- fixtureDriver timeoutFn getScope nullTracer (const $ pure ()) channel
    (result, trailing) <- runPipelinedPeerWithDriver driver (PeerPipelined $ twoRequests install)
    unless (maybe True BL.null trailing) $ fail "unexpected final trailing input"
    pure result

-- A receive keeps the scope it acquired: installing another one while its
-- reply is in flight changes nothing for it.
prop_capturedScope :: Property
prop_capturedScope = once $ within timeLimit $ ioProperty $ do
    completions <- newTVarIO []
    installed <- newTVarIO quietScope
    let scope name = quietScope
          { -- Install another scope whenever this receive waits for input.
            receiveAwaitInput = atomically $ writeTVar installed (scope "replacement")
          , receiveComplete = \_ _buffered ->
              atomically $ modifyTVar completions (++ [name])
          }
        install name = atomically $ writeTVar installed (scope name)
    -- The first reply arrives in two reads, so its receive waits after it
    -- acquired its scope. The second reply arrives with the first one's end.
    channel <- fixedInputChannel [ BL.pack [0x82, 0x01, 0x82, 0x18]
                                 , BL.pack [0x18, 0x18, 0x19] <> encodeReply [3] ]
    replies <- runFixture (atomically $ readTVar installed) install channel
    completed <- atomically $ readTVar completions
    pure $ counterexample (show (completed, replies)) $ conjoin
      [ completed === ["A", "B"]
      , replies === [Batch [24, 25], Batch [3]]
      ]

prop_coalesced :: Property
prop_coalesced = once $ within timeLimit $ ioProperty $ do
    -- Encode 1 with a longer valid CBOR representation, so the first reply is
    -- five bytes long. Both replies arrive through one channel read.
    let first = BL.pack [0x82, 0x01, 0x81, 0x18, 0x01]
        second = encodeReply [7, 8]
    receipts <- newTVarIO []
    installed <- newTVarIO quietScope
    readCount <- newTVarIO (0 :: Int)
    let install name = atomically $ writeTVar installed quietScope
          { receiveComplete = \receipt buffered -> atomically $ modifyTVar receipts (++
              [(name, receiptBytes receipt, buffered)])
          }
        channel = Channel
          { send = const $ pure ()
          , recv = atomically $ do
              n <- readTVar readCount
              writeTVar readCount (n + 1)
              pure $ if n == 0 then Just (first <> second) else Nothing
          }
    replies <- runFixture (atomically $ readTVar installed) install channel
    observed <- atomically $ readTVar receipts
    count <- atomically $ readTVar readCount
    pure $ counterexample (show (observed, replies, count)) $ conjoin
      [ count === 1
      , observed === [("A", 5, True), ("B", 5, False)]
      , replies === [Batch [1], Batch [7, 8]]
      ]

-- Exercise another byte representation through the same CBOR codec.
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
    receipts <- newTVarIO []
    installed <- newTVarIO quietScope
    let install name = do
          when (name == "B") $ threadDelay 0.01
          atomically $ writeTVar installed quietScope
            { receiveComplete = \receipt buffered -> atomically $ modifyTVar receipts (++
                [(name, receipt, buffered)])
            }
        codec = Codec
          { encode = BL.toStrict . encode batchCodec
          , decode = \tok ->
              isoDecodeStep BL.toStrict BL.fromStrict
                <$> decode batchCodec tok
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
    terminal <- atomically $ readTVar receipts
    readCount <- atomically $ readTVar inputReads
    sent <- atomically $ readTVar sends
    pure $ counterexample (show (replies, terminal, sent, readCount)) $
      case terminal of
        [("A", ra, True), ("B", rb, False)] -> conjoin
          [ replies === [Batch [1], Batch [7, 8]]
            -- B's input was read with A's end, before B's scope was installed.
          , receiptObservedAt ra === receiptObservedAt rb
          , map receiptBytes [ra, rb] === [5, 5]
          , readCount === 4
          , sent === map BS.pack [[0x81, 0], [0x81, 0], [0x81, 2]]
          , property $ maybe True BS.null trailing
          ]
        _ -> property False

quietScope :: ReceiveScope IO
quietScope = ReceiveScope
    { receiveInputStarting = pure ()
    , receiveAwaitInput = pure ()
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
    completedAt <- atomically $ readTVar terminals
    totalReads <- atomically $ readTVar readCount
    remaining <- atomically $ readTVar buffered
    called <- atomically $ readTVar hooks
    pure $ counterexample (show (completedAt, totalReads, called, replies)) $
      case completedAt of
        [("A", ta, da), ("B", tb, db)] -> conjoin
          [ ta === tb
          , totalReads === 1
          , remaining === [("A", True), ("B", False)]
          , property (ta <= da && da < db)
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
-- every read fits the chunk bound. The next replies start from all of it,
-- with the observations of both reads.
prop_lookaheadTrailing :: Property
prop_lookaheadTrailing = once $ within timeLimit $ ioProperty $ withTimeoutSerial $ \timeoutFn -> do
    let -- Eight bytes: the four of the first reply and the four of the second.
        -- The third reply is the second read.
        (firstRead, secondRead) =
          BL.splitAt 8 (encodeReply [1] <> encodeReply [2] <> encodeReply [24, 25])
    raw <- fixedInputChannel [firstRead, secondRead]
    readCount <- newTVarIO (0 :: Int)
    awaits <- newTVarIO []
    receipts <- newTVarIO []
    installed <- newTVarIO quietScope
    let -- Delay the second read, so that it is observed after the first.
        channel = raw { recv = do
          n <- atomically $ stateTVar readCount (\c -> (c, c + 1))
          when (n == 1) $ threadDelay 0.001
          recv raw }
        install name = atomically $ writeTVar installed quietScope
          { receiveAwaitInput = do
              now <- getMonotonicTime
              atomically $ modifyTVar awaits (++ [(name, now)])
          , receiveComplete = \receipt _buffered ->
              atomically $ modifyTVar receipts (++ [(name, receiptObservedAt receipt)]) }
        codec = batchCodec
          { decode = \tok -> decode batchCodec tok >>= readAhead }
    (driver :: Driver BatchProtocol AsClient (Maybe BL.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn codec
           (ProtocolSizeLimits (const 1024) (fromIntegral . BL.length))
           (ProtocolTimeLimits $ const $ Just 2)
           (fromIntegral (BL.length firstRead))
           (const $ atomically $ readTVar installed) (\_ _ -> pure ()) channel
    (replies, trailing) <- runPipelinedPeerWithDriver driver $
      PeerPipelined $ threeRequests install
    waited <- readTVarIO awaits
    terminal <- readTVarIO receipts
    pure $ counterexample (show (replies, waited, terminal)) $ conjoin
      [ replies === [Batch [1], Batch [2], Batch [24, 25]]
      , property $ maybe True BL.null trailing
      , case (waited, terminal) of
          -- The first reply waits before each read: it reads ahead. It and the
          -- second reply end in the first read, and the third in the second,
          -- which starts after that wait.
          (("A", _) : ("A", secondWait) : _, [("A", ra), ("B", rb), ("C", rc)]) ->
            conjoin [ ra === rb, property (rb <= secondWait), property (secondWait < rc) ]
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
    terminals <- newTVarIO []
    aborted <- newTVarIO []
    installed <- newTVarIO quietScope
    input <- newTVarIO $ Just $ BL.pack [0x82, 0x01, 0x82, 0x01, 0xff]
    let scope name = quietScope
          { -- Install another scope once the reply's input arrives.
            receiveInputStarting = atomically $ writeTVar installed (scope "replacement")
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
    t <- atomically $ readTVar terminals
    a <- atomically $ readTVar aborted
    pure $ counterexample (show (result :: Either DecoderFailure (), t, a)) $ conjoin
      [ t === []
      , a === ["A"]
      , property $ case result of Left _ -> True; Right _ -> False
      ]

receiveOne :: ReceiveScope IO -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString -> IO Batch
receiveOne scope = receiveWith (pure scope)

-- Receive one reply with a fresh driver, acquiring its scope with the given action.
receiveWith :: IO (ReceiveScope IO) -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString
            -> IO Batch
receiveWith getScope messageLimit inputLimit fatal channel = withTimeoutSerial $ \timeoutFn -> do
    (driver :: Driver BatchProtocol AsClient (Maybe BL.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn batchCodec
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
        <$> try (receiveWith (pure quietScope) 1024
                   (fromIntegral bound) (Just 1) channel)

-- Where to cut a wire into reads: the length of each read but the last, zero
-- for an empty one. The last read is the rest of the wire.
newtype Cuts = Cuts [Int]
  deriving Show

instance Arbitrary Cuts where
    arbitrary = Cuts <$> listOf (chooseInt (0, 8))
    shrink (Cuts cuts) = Cuts <$> shrinkList shrinkIntegral cuts

-- Split the input at the given lengths; a zero length makes an empty read.
splitAtCuts :: [Int] -> BL.ByteString -> [BL.ByteString]
splitAtCuts [] bytes = [bytes]
splitAtCuts (n : ns) bytes = let (a, b) = BL.splitAt (fromIntegral n) bytes
                             in a : splitAtCuts ns b

prop_fragmentation :: Property
prop_fragmentation = property $ \(Cuts cuts) -> within timeLimit $ ioProperty $ do
    let wire = encodeReply [24, 25] <> encodeReply [1]
    channel <- fixedInputChannel (BL.empty : splitAtCuts cuts wire)
    receipts <- newTVarIO []
    installed <- newTVarIO quietScope
    let install name = atomically $ writeTVar installed quietScope
          { receiveComplete = \receipt _buffered ->
              atomically $ modifyTVar receipts (++ [(name, receiptBytes receipt)]) }
    replies <- runFixture (atomically $ readTVar installed) install channel
    observed <- atomically $ readTVar receipts
    pure $ counterexample (show (replies, observed)) $ conjoin
      [ replies === [Batch [24, 25], Batch [1]]
      , observed === [("A", 7), ("B", 4)] ]

-- What a receive left behind: its result, and how often each of its callbacks
-- ran.
data Outcome = Outcome
  { outcomeResult    :: Either SomeException Batch
  , outcomeStarts    :: Int -- ^ 'receiveInputStarting'
  , outcomeAborts    :: Int
  , outcomeTerminals :: Int
  } deriving Show

receiveOutcome :: Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString -> IO Outcome
receiveOutcome protocolLimit inputLimit fatal channel = do
    starts <- newTVarIO (0 :: Int)
    aborted <- newTVarIO (0 :: Int)
    completed <- newTVarIO (0 :: Int)
    let scope = quietScope
          { receiveInputStarting = atomically $ modifyTVar starts (+ 1)
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1)
          , receiveComplete = \_ _buffered -> atomically $ modifyTVar completed (+ 1) }
    result <- try $ receiveOne scope protocolLimit inputLimit fatal channel
    Outcome result <$> readTVarIO starts <*> readTVarIO aborted <*> readTVarIO completed

-- The receive failed as expected, aborted once and never completed.
failedReceive :: (SomeException -> Property) -> Outcome -> Property
failedReceive expected outcome = counterexample (show outcome) $ conjoin
    [ either expected (const $ property False) (outcomeResult outcome)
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
checkReceiveFailure :: Word -> Int -> (SomeException -> Property) -> IO Property
checkReceiveFailure protocolLimit inputLimit expected = do
    channel <- fixedInputChannel [wire]
    outcome <- receiveOutcome protocolLimit inputLimit (Just 1) channel
    pure $ conjoin
      [ failedReceive expected outcome
      , outcomeStarts outcome === if BL.length wire > fromIntegral inputLimit then 1 else 2 ]
  where
    wire = encodeReply [24, 25] <> encodeReply [3]

prop_receiveBounds :: Property
prop_receiveBounds = once $ within timeLimit $ ioProperty $ conjoin <$> sequence
    [ -- The protocol limit is one byte short of the seven-byte reply.
      checkReceiveFailure 6 4096 exceedsSizeLimit
    , checkReceiveFailure 1024 2 (failsWith $ ProgressInputLimit 11 2) ]

-- An oversized reply fails with 'ExceededSizeLimit', whatever the reads.
prop_oversizedSplits :: Property
prop_oversizedSplits = property $ \(Cuts cuts) -> within timeLimit $ ioProperty $
    conjoin <$> mapM (failsAs cuts) [5, 6]
  where
    failsAs cuts protocolLimit = do
      channel <- fixedInputChannel $
        splitAtCuts cuts (encodeReply [24, 25] <> encodeReply [3])
      outcome <- receiveOutcome protocolLimit 4096 (Just 1) channel
      pure $ counterexample (show protocolLimit) $
        failedReceive exceedsSizeLimit outcome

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
    waiting <- receiveOutcome 2 4096 Nothing stalled
    reads' <- readTVarIO readCount
    -- One-byte reads within a one-byte chunk bound: the second read
    -- outgrows the limit before a third could start publication.
    oneByte <- fixedInputChannel $ map BL.singleton $ BL.unpack $ encodeReply [24, 25]
    fragmented' <- receiveOutcome 1 1 (Just 1) oneByte
    pure $ conjoin
      [ failedReceive exceedsSizeLimit waiting
      , reads' === 1
      , failedReceive exceedsSizeLimit fragmented'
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
    result <- try $ receiveWith (throwIO failure) 1024 4096 (Just 1) channel
    reads' <- readTVarIO readCount
    pure $ conjoin [ fmap (const ()) result === Left failure, reads' === 0 ]

prop_callbackFailures :: Property
prop_callbackFailures = once $ within timeLimit $ ioProperty $ conjoin <$> forM ["start", "input-start", "terminal"] (\phase -> do
    aborted <- newTVarIO (0 :: Int)
    starts <- newTVarIO (0 :: Int)
    let reject at = when (phase == at) (throwIO $ userError "consumer rejected input")
        -- The first input start is the receive's, the second the read's.
        startPhase = do
          n <- atomically $ stateTVar starts (\c -> (c, c + 1))
          pure $ if n == 0 then "start" else "input-start"
        scope = quietScope
          { receiveInputStarting = startPhase >>= reject
          , receiveComplete = \_ _ -> reject "terminal"
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
    channel <- fixedInputChannel [encodeReply [1, 2]]
    result <- try $ receiveOne scope 1024 4096 (Just 1) channel
    aborts <- atomically $ readTVar aborted
    pure $ counterexample (show (phase, result :: Either SomeException Batch, aborts)) $ conjoin
      [ aborts === 1
      , property $ case result of Left _ -> True; Right _ -> False ])

prop_asyncBoundaries :: Property
prop_asyncBoundaries = once $ within timeLimit $ ioProperty $ conjoin <$> forM ["start", "input-start", "await", "terminal"] (\phase -> do
    entered <- newEmptyTMVarIO
    blocked <- newEmptyTMVarIO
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
          , receiveComplete = \_ _buffered -> pause "terminal" >> atomically (modifyTVar completed (+ 1))
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
    channel <- fixedInputChannel [encodeReply [1, 2]]
    withAsync (receiveOne scope 1024 4096 (Just 1) channel) $ \receiver -> do
      atomically $ readTMVar entered
      cancel receiver
    aborts <- atomically $ readTVar aborted
    terminals <- atomically $ readTVar completed
    pure $ counterexample (show (phase, aborts, terminals)) $ conjoin
      [ aborts === 1, terminals === 0 ])

prop_fatalTimeout :: Property
prop_fatalTimeout = once $ within timeLimit $ ioProperty $ do
    aborted <- newTVarIO (0 :: Int)
    blocked <- newEmptyTMVarIO
    let scope = quietScope { receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
        channel = Channel { send = const $ pure ()
                          , recv = atomically $ readTMVar blocked }
    result <- try $ receiveOne scope 1024 4096 (Just 0.02) channel
    aborts <- atomically $ readTVar aborted
    pure $ counterexample (show (result :: Either SomeException Batch, aborts)) $ conjoin
      [ aborts === 1, property $ case result of
          Left err -> case fromException err of Just ExceededTimeLimit{} -> True; _ -> False
          Right _ -> False ]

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

prop_inputBoundaries :: Property
prop_inputBoundaries = once $ within timeLimit $ ioProperty $ do
    events <- newTVarIO []
    terminalTimes <- newTVarIO []
    startTimes <- newTVarIO []
    protected <- newTVarIO False
    let note event = atomically $ modifyTVar events (++ [event])
        scope = quietScope
          { receiveAwaitInput = note "await" >> atomically (writeTVar protected False)
          , receiveInputStarting = do
              note "publish"
              now <- getMonotonicTime
              atomically $ writeTVar protected True >> modifyTVar startTimes (++ [now])
          , receiveComplete = \receipt _buffered -> do
              -- Decoding runs under the protection its input start took.
              active <- atomically $ readTVar protected
              unless active $ fail "completion had no publication protection"
              note "done"
              now <- getMonotonicTime
              atomically $ modifyTVar terminalTimes (++ [(receiptObservedAt receipt, now)]) }
    -- The reply arrives in two nonempty reads, each after an empty one.
    raw <- fixedInputChannel [ BL.empty, BL.pack [0x82, 0x01, 0x83, 0x01, 0x18]
                             , BL.empty, BL.pack [0x18, 0x18, 0x19] ]
    let channel = raw { recv = do
          active <- atomically $ readTVar protected
          when active (fail "blocking read retained publication protection")
          recv raw }
    _ <- receiveOne scope 1024 4096 (Just 1) channel
    observed <- atomically $ readTVar events
    terminals <- atomically $ readTVar terminalTimes
    starts <- atomically $ readTVar startTimes
    -- The receive's start takes protection too. Each empty read publishes
    -- nothing and is followed by another await.
    pure $ counterexample (show (observed, terminals, starts)) $ conjoin
      [ observed === [ "publish", "await", "await", "publish"
                     , "await", "await", "publish", "done" ]
        -- The last read takes protection before its timestamp, which is the
        -- reply's receipt.
      , property $ case (starts, terminals) of
          ([_, _, lastRead], [(receipt, completedAt)]) ->
            lastRead <= receipt && receipt <= completedAt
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
    result <- try $ receiveOne scope 1024 4096 (Just 1) channel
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
      receipts <- newTVarIO []
      let scope = quietScope
            { receiveComplete = \receipt _buffered -> atomically $ modifyTVar receipts (++ [receiptBytes receipt]) }
      channel <- fixedInputChannel [encodeReply [24, 25] <> encodeReply [3]]
      result <- try $ receiveOne scope protocolLimit 11 (Just 1) channel
      terminal <- atomically $ readTVar receipts
      pure $ counterexample (show protocolLimit) $ conjoin
        [ either (Left . show) Right (result :: Either SomeException Batch) === Right (Batch [24, 25])
        , terminal === [7] ]
