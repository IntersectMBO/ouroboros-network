{-# LANGUAGE DataKinds           #-}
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
import Control.Monad (forM, unless, void, when)
import Control.Monad.Class.MonadAsync (cancel, concurrently, link, withAsync)
import Control.Monad.Class.MonadST (stToIO)
import Control.Monad.Class.MonadTime.SI (DiffTime, Time, getMonotonicTime)
import Control.Monad.Class.MonadTimer.SI (threadDelay, timeout)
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
import Network.TypedProtocol.Codec.CBOR (convertCborDecoderLBS)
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
    [ testProperty "complete elements precede the tail and retain their scope" $
        once $ ioProperty $ bounded fragmented
    , testProperty "coalesced replies retain separate scopes and original byte spans" $
        once $ ioProperty $ bounded coalesced
    , testProperty "strict byte input preserves fragmented messages and buffered reply times" $
        once $ ioProperty $ bounded strictByteInput
    , testProperty "the driver preserves and republishes read times across trailing replies" $
        once $ ioProperty $ bounded trailingReadTimes
    , testProperty "input a decoder read ahead may span reads and exceed one chunk" $
        once $ ioProperty $ bounded lookaheadTrailing
    , testProperty "blocked sends are timestamped only after send returns" $
        once $ ioProperty $ bounded blockedSend
    , testProperty "a malformed tail aborts the original scope after useful progress" $
        once $ ioProperty $ bounded malformedTail
    , testProperty "generated fragmentation and empty chunks preserve elements and messages" $
        forAll (listOf (chooseInt (0, 8))) $ \cuts -> ioProperty $ bounded (fragmentation cuts)
    , testProperty "message, protocol, element, count and input bounds precede callbacks" $
        once $ ioProperty $ bounded progressLimits
    , testProperty "an oversized reply fails with its tighter bound's failure however it is split" $
        forAll (listOf (chooseInt (0, 8))) $ \cuts -> ioProperty $ bounded (oversizedSplits cuts)
    , testProperty "a reply that outgrows its scope's bound fails before the next read" $
        once $ ioProperty $ bounded outgrownReply
    , testProperty "a failed scope acquisition surfaces unchanged and aborts nothing" $
        once $ ioProperty $ bounded scopeFailure
    , testProperty "invalid and unobserved ranges cannot reach the consumer" $
        once $ ioProperty $ bounded invalidRanges
    , testProperty "callback exceptions abort once while retaining accepted prefixes" $
        once $ ioProperty $ bounded callbackFailures
    , testProperty "async interruption cleans up every receive boundary once" $
        once $ ioProperty $ bounded asyncBoundaries
    , testProperty "the existing fatal timeout aborts a stalled response" $
        once $ ioProperty $ bounded fatalTimeout
    , testProperty "a retained emitter cannot revive a completed scope" $
        once $ ioProperty $ bounded lateEmitter
    , testProperty "cancelling a blocked send produces no completion observation" $
        once $ ioProperty $ bounded cancelledSend
    , testProperty "no-element contexts retain final messages and terminal accounting" $
        once $ ioProperty $ bounded noElementProgress
    , testProperty "input and await hooks bracket fragmented decoding" $
        once $ ioProperty $ bounded inputBoundaries
    , testProperty "empty reads and EOF never acquire input-publication protection" $
        once $ ioProperty $ bounded emptyPublication
    , testProperty "shared byte-span annotations slice the element and retain the full input origin" $
        once $ property byteSpanAnnotations
    , testProperty "bounds near and beyond the Word32 range compare without wrapping" $
        once $ ioProperty $ bounded fixedWidthBounds
    ]
  where
    bounded action = do
      result <- timeout 5 action
      pure $ case result of
        Nothing -> counterexample "progress probe timed out" False
        Just p  -> p

newtype Batch = Batch [Word]
  deriving (Eq, Show)

instance NFData Batch where
    rnf (Batch values) = rnf values

type BatchProtocol = ReqResp () Batch
-- The codec's view of an element: its span and the value it decoded. The
-- driver only checks the span; values reach the client through the reply.
type Emitter = Word -> Word -> Word -> IO ()

-- A consumer's view of an element: its span and its index in the reply.
type Observer = Word -> Word -> Word32 -> IO ()

progressStart :: ProgressEvent -> Word
progressStart = spanStart . progressByteSpan

progressEnd :: ProgressEvent -> Word
progressEnd = spanEnd . progressByteSpan

-- One codec for both directions: decode receives the emitter bound to the
-- message it decodes, and each monadic continuation closes over it.
-- CBOR's ST decoder handles one syntactic stage at a time. Effects occur
-- between stages, without changing the core DecodeStep or Peer interpreter.
progressCodec :: (ProgressEmitter IO -> IO Emitter)
              -> ProgressCodec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
progressCodec getEmitter = ProgressCodec
    { progressEncode = \case
        MsgReq () -> CBOR.toLazyByteString $ CBOR.encodeListLen 1 <> CBOR.encodeWord 0
        MsgResp (Batch values) -> encodeReply values
        MsgDone -> CBOR.toLazyByteString $ CBOR.encodeListLen 1 <> CBOR.encodeWord 2
    , progressDecode = \emitter -> \case
        SingBusy -> do
          emit <- getEmitter emitter
          header <- stage $ do
            outer <- CBOR.decodeListLen
            tag <- CBOR.decodeWord
            unless (outer == 2 && tag == 1) $ fail "invalid batch envelope"
            count <- CBOR.decodeListLen
            unless (count > 0 && count <= 8) $ fail "invalid fixture batch count"
            pos <- CBOR.peekByteOffset
            pure (count, fromIntegral pos)
          bindStep header $ \(count, pos) trailing -> items emit count pos [] trailing
        SingIdle -> stage $ do
          _ <- CBOR.decodeListLenOf 1
          tag <- CBOR.decodeWord
          case tag of
            0 -> pure $ SomeMessage $ MsgReq ()
            2 -> pure $ SomeMessage MsgDone
            _ -> fail "invalid idle message"
        tok@SingDone -> notActiveState tok
    }
  where
    items :: Emitter -> Int -> Word -> [Word] -> Maybe BL.ByteString
          -> IO (DecodeStep BL.ByteString CBOR.DeserialiseFailure IO
                    (SomeMessage (StBusy :: BatchProtocol)))
    items emit count pos acc trailing = do
      next <- stage (Utils.decodeWithByteSpan CBOR.decodeWord)
      supplied <- supply trailing next
      bindStep supplied $ \(Utils.WithByteSpan (value, start, localEnd)) rest -> do
        -- Each fresh staged decoder has its own byte-offset origin.
        let end = pos + fromIntegral localEnd
        emit (pos + fromIntegral start) end value
        if count == 1
          then pure $ DecodeDone (SomeMessage $ MsgResp $ Batch (reverse (value : acc))) rest
          else items emit (count - 1) end (value : acc) rest

    stage :: (forall s. CBOR.Decoder s a) -> IO (DecodeStep BL.ByteString CBOR.DeserialiseFailure IO a)
    stage decoder = convertCborDecoderLBS decoder stToIO

-- Sequence independently parsed CBOR stages, preserving both lazy chunks and
-- trailing bytes. This is the small missing combinator being tested, rather
-- than a change to the typed-protocols decoder algebra.
bindStep :: DecodeStep bytes failure IO a
         -> (a -> Maybe bytes -> IO (DecodeStep bytes failure IO b))
         -> IO (DecodeStep bytes failure IO b)
bindStep (DecodeDone value trailing) k = k value trailing
bindStep (DecodeFail failure) _ = pure $ DecodeFail failure
bindStep (DecodePartial more) k = pure $ DecodePartial $ \input -> more input >>= (`bindStep` k)

supply :: Maybe bytes -> DecodeStep bytes failure IO a -> IO (DecodeStep bytes failure IO a)
supply Nothing step = pure step
supply (Just input) (DecodePartial more) = more $ Just input
supply (Just _) _ = error "fixture stage unexpectedly completed without input"

encodeReply :: [Word] -> BL.ByteString
encodeReply values = CBOR.toLazyByteString $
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

fragmented :: IO Property
fragmented = do
    input <- newTQueueIO
    events <- newTVarIO []
    installed <- newTVarIO (\_ _ _ -> pure ())
    sawPartial <- newEmptyTMVarIO
    firstElement <- newEmptyTMVarIO
    recvCount <- newTVarIO (0 :: Int)
    let emitter scope _ pos index = do
          atomically $ modifyTVar events (++ [(scope, pos, index)])
          -- Deliberately replace mutable context during an in-flight decode.
          -- The second element must still use the originally captured emitter.
          if scope == "A" && index == 0
            then atomically $ do
              writeTVar installed (emitter "replacement")
              void $ tryPutTMVar firstElement ()
            else pure ()
        install name = atomically $ writeTVar installed (emitter name)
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

coalesced :: IO Property
coalesced = do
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
strictByteInput :: IO Property
strictByteInput = withTimeoutSerial $ \timeoutFn -> do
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
        codec = ProgressCodec
          { progressEncode = BL.toStrict . progressEncode productionCodec
          , progressDecode = \emit tok -> progressDecode productionCodec emit tok >>= strictStep
          }
        channel = raw
          { send = \bytes -> atomically $ modifyTVar sends (++ [bytes])
          , recv = do
              atomically $ modifyTVar inputReads (+ 1)
              recv raw
          }
    (driver :: Driver BatchProtocol AsClient (Maybe BS.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn codec BS.null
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
  where
    strictStep :: DecodeStep BL.ByteString failure IO a
               -> IO (DecodeStep BS.ByteString failure IO a)
    strictStep (DecodePartial more) = pure $ DecodePartial $ \input ->
      more (BL.fromStrict <$> input) >>= strictStep
    strictStep (DecodeDone message rest) = pure $
      DecodeDone message (BL.toStrict <$> rest)
    strictStep (DecodeFail failure) = pure $ DecodeFail failure

productionCodec :: ProgressCodec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
productionCodec = rewritingCodec (const id)

-- Rewrite each element's span, given its value, before it reaches the
-- driver's emitter.
rewritingCodec :: (Word -> ByteSpan -> ByteSpan)
               -> ProgressCodec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
rewritingCodec rewrite = progressCodec $ \emit -> pure $ \start end value ->
    emit (rewrite value (ByteSpan start end))

quietScope :: ReceiveScope IO
quietScope = ReceiveScope
    { receiveLimits = ProgressLimits 1024 512 8
    , receiveStarted = pure ()
    , receiveInputStarting = pure ()
    , receiveInput = const $ pure ()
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
    progressDriverWithLimits tracer timeoutFn productionCodec BL.null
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

trailingReadTimes :: IO Property
trailingReadTimes = do
    installed <- newTVarIO quietScope
    events <- newTVarIO []
    terminals <- newTVarIO []
    readCount <- newTVarIO (0 :: Int)
    buffered <- newTVarIO []
    published <- newTVarIO []
    let first = BL.pack [0x82, 0x01, 0x81, 0x18, 0x01]
        second = encodeReply [7, 8]
        install name = do
          when (name == "B") $ threadDelay 0.02
          atomically $ writeTVar installed quietScope
            { receiveStarted = atomically $ modifyTVar published (++ [(name, Nothing)])
            , receiveInput = \observation ->
                atomically $ modifyTVar published (++ [(name, Just observation)])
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
    inputs <- atomically $ readTVar published
    pure $ counterexample (show (observed, completedAt, totalReads, inputs, replies)) $
      case (observed, completedAt) of
        ([("A", 5, 0, a), ("B", 4, 0, b), ("B", 5, 1, c)], [("A", ta, da), ("B", tb, db)]) -> conjoin
          [ a === b, b === c, a === ta, ta === tb
          , totalReads === 1
          , remaining === [("A", True), ("B", False)]
          , property (a <= da && da < db)
          , replies === [Batch [1], Batch [7, 8]]
            -- B starts from the five bytes A left over, observed by A's read.
          , inputs === [ ("A", Nothing), ("A", Just (InputObservation 10 a))
                       , ("B", Nothing), ("B", Just (InputObservation 5 a)) ]
          ]
        _ -> property False

-- A decoder may read past its message's end before it finishes. The input it
-- leaves over then spans several reads and can exceed one chunk, although
-- every read fits the chunk bound. The next reply starts from all of it, with
-- the observations of both reads.
lookaheadTrailing :: IO Property
lookaheadTrailing = withTimeoutSerial $ \timeoutFn -> do
    let -- Eight bytes: the four of the first reply and four of the second.
        (firstRead, secondRead) =
          BL.splitAt 8 (encodeReply [1] <> encodeReply [24, 25, 26])
    channel <- fixedInputChannel [firstRead, secondRead]
    inputs <- newTVarIO []
    installed <- newTVarIO quietScope
    let install name = atomically $ writeTVar installed quietScope
          { receiveInput = \observation ->
              atomically $ modifyTVar inputs (++ [(name, inputBytes observation)]) }
        codec = productionCodec
          { progressDecode = \emit tok ->
              progressDecode productionCodec emit tok >>= readAhead }
    (driver :: Driver BatchProtocol AsClient (Maybe BL.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn codec BL.null
           (ProtocolSizeLimits (const 1024) (fromIntegral . BL.length))
           (ProtocolTimeLimits $ const $ Just 2)
           (fromIntegral (BL.length firstRead))
           (const $ atomically $ readTVar installed) (\_ _ -> pure ()) channel
    (replies, trailing) <- runPipelinedPeerWithDriver driver $
      PeerPipelined $ twoRequests install
    published <- readTVarIO inputs
    pure $ counterexample (show (replies, published)) $ conjoin
      [ replies === [Batch [1], Batch [24, 25, 26]]
      , property $ maybe True BL.null trailing
        -- The second reply starts from the nine bytes the first left over.
      , published === [("A", 8), ("A", 5), ("B", 4), ("B", 5)] ]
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

blockedSend :: IO Property
blockedSend = do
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

malformedTail :: IO Property
malformedTail = do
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

receiveOne :: ProgressCodec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
           -> ReceiveScope IO -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString -> IO Batch
receiveOne codec scope = receiveWith codec (pure scope)

-- Receive one reply with a fresh driver, acquiring its scope with the given action.
receiveWith :: ProgressCodec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
            -> IO (ReceiveScope IO) -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString
            -> IO Batch
receiveWith codec getScope messageLimit inputLimit fatal channel = withTimeoutSerial $ \timeoutFn -> do
    (driver :: Driver BatchProtocol AsClient (Maybe BL.ByteString) IO)
      <- progressDriverWithLimits nullTracer timeoutFn codec BL.null
           (ProtocolSizeLimits (const messageLimit) (fromIntegral . BL.length))
           (ProtocolTimeLimits $ const fatal)
           (fromIntegral inputLimit) (const getScope) (\_ _ -> pure ()) channel
    (message, _) <- recvMessage driver @StBusy ReflServerAgency (initialDState driver)
    case message of
      SomeMessage (MsgResp batch) -> pure batch

-- Split the input at the given lengths; a zero length makes an empty read.
splitAtCuts :: [Int] -> BL.ByteString -> [BL.ByteString]
splitAtCuts [] bytes = [bytes]
splitAtCuts (n : ns) bytes = let (a, b) = BL.splitAt (fromIntegral n) bytes
                             in a : splitAtCuts ns b

fragmentation :: [Int] -> IO Property
fragmentation cuts = do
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
  , outcomeInputs    :: Int -- ^ 'receiveInput'
  , outcomeAborts    :: Int
  , outcomeTerminals :: Int
  } deriving Show

receiveOutcome :: ProgressCodec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
               -> ProgressLimits -> Word -> Int -> Maybe DiffTime -> Channel IO BL.ByteString
               -> IO Outcome
receiveOutcome codec limits protocolLimit inputLimit fatal channel = do
    progress <- newTVarIO []
    starts <- newTVarIO (0 :: Int)
    inputs <- newTVarIO (0 :: Int)
    aborted <- newTVarIO (0 :: Int)
    completed <- newTVarIO (0 :: Int)
    let scope = quietScope
          { receiveLimits = limits
          , receiveInputStarting = atomically $ modifyTVar starts (+ 1)
          , receiveInput = \_ -> atomically $ modifyTVar inputs (+ 1)
          , receiveProgress = \event -> atomically $ modifyTVar progress (++ [progressIndex event])
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1)
          , receiveComplete = \_ _buffered -> atomically $ modifyTVar completed (+ 1) }
    result <- try $ receiveOne codec scope protocolLimit inputLimit fatal channel
    Outcome result <$> readTVarIO progress <*> readTVarIO starts <*> readTVarIO inputs
                   <*> readTVarIO aborted <*> readTVarIO completed

-- The receive failed as expected after accepting these elements, aborted once
-- and never completed. Every read whose publication started was published.
failedReceive :: (SomeException -> Property) -> [Word32] -> Outcome -> Property
failedReceive expected accepted outcome = counterexample (show outcome) $ conjoin
    [ either expected (const $ property False) (outcomeResult outcome)
    , outcomeAccepted outcome === accepted
    , outcomeAborts outcome === 1
    , outcomeTerminals outcome === 0
    , outcomeStarts outcome === outcomeInputs outcome ]

failsWith :: ProgressFailure -> SomeException -> Property
failsWith expected err = fromException err === Just expected

-- The scope's message bound stopped the reply. How many of its bytes were
-- known by then depends on how it was split into reads.
exceedsScopeBound :: Word -> SomeException -> Property
exceedsScopeBound bound err = counterexample (show err) $ case fromException err of
    Just (ProgressMessageLimit _ limit) -> limit === bound
    _                                   -> property False

exceedsSizeLimit :: SomeException -> Property
exceedsSizeLimit err = counterexample (show err) $ case fromException err of
    Just ExceededSizeLimit {} -> True
    _                         -> False

-- One physical read also contains the following reply. Limits must apply to
-- this message's consumption rather than indiscriminately charging that tail.
-- The read takes publication protection unless it fails the chunk bound.
checkReceiveFailure
    :: ProgressCodec BatchProtocol CBOR.DeserialiseFailure IO BL.ByteString
    -> ProgressLimits -> Word -> Int -> (SomeException -> Property) -> [Word32] -> IO Property
checkReceiveFailure codec limits protocolLimit inputLimit expected accepted = do
    channel <- fixedInputChannel [wire]
    outcome <- receiveOutcome codec limits protocolLimit inputLimit (Just 1) channel
    pure $ conjoin
      [ failedReceive expected accepted outcome
      , outcomeStarts outcome === if BL.length wire > fromIntegral inputLimit then 0 else 1 ]
  where
    wire = encodeReply [24, 25] <> encodeReply [3]

progressLimits :: IO Property
progressLimits = conjoin <$> sequence
    [ checkReceiveFailure productionCodec (ProgressLimits 4 512 8) 1024 4096
        (failsWith $ ProgressMessageLimit 5 4) []
    , checkReceiveFailure productionCodec (ProgressLimits 1024 512 8) 6 4096
        exceedsSizeLimit [0]
    , checkReceiveFailure productionCodec (ProgressLimits 1024 1 8) 1024 4096
        (failsWith $ ProgressElementLimit 2 1) []
    , checkReceiveFailure productionCodec (ProgressLimits 1024 512 1) 1024 4096
        (failsWith $ ProgressCountLimit 1) [0]
      -- A zero count admits no element, even from a codec which emits.
    , checkReceiveFailure productionCodec (ProgressLimits 1024 512 0) 1024 4096
        (failsWith $ ProgressCountLimit 0) []
    , checkReceiveFailure productionCodec (ProgressLimits 1024 512 8) 1024 2
        (failsWith $ ProgressInputLimit 11 2) [] ]

-- An oversized reply fails with the failure of the tighter of the scope's
-- message bound and the protocol limit, whatever the reads. The protocol
-- limit wins a tie. Both bounds admit the first element and stop the second.
oversizedSplits :: [Int] -> IO Property
oversizedSplits cuts = conjoin <$> sequence
    [ failsAs (ProgressLimits 1024 512 8) 5 exceedsSizeLimit
    , failsAs (ProgressLimits 6 512 8) 5 exceedsSizeLimit
    , failsAs (ProgressLimits 5 512 8) 5 exceedsSizeLimit
    , failsAs (ProgressLimits 5 512 8) 6 (exceedsScopeBound 5)
    , failsAs (ProgressLimits 5 512 8) 1024 (exceedsScopeBound 5) ]
  where
    failsAs limits protocolLimit expected = do
      channel <- fixedInputChannel $
        splitAtCuts cuts (encodeReply [24, 25] <> encodeReply [3])
      outcome <- receiveOutcome productionCodec limits protocolLimit 4096 (Just 1) channel
      pure $ counterexample (show (cuts, limits, protocolLimit)) $
        failedReceive expected [0] outcome

-- A partial reply which already exceeds its scope's bound fails as soon as
-- its decoder asks for more input, rather than waiting for it.
outgrownReply :: IO Property
outgrownReply = do
    readCount <- newTVarIO (0 :: Int)
    let stalled = Channel
          { send = const $ pure ()
          , recv = do
              n <- atomically $ stateTVar readCount (\c -> (c, c + 1))
              if n == 0
                then pure $ Just $ BL.pack [0x82, 0x01, 0x82]
                else threadDelay 3600 >> pure Nothing
          }
    -- No time limit: only the scope's bound can end this receive.
    waiting <- receiveOutcome productionCodec (ProgressLimits 2 512 8) 1024 4096 Nothing stalled
    reads' <- readTVarIO readCount
    -- One-byte reads within a one-byte chunk bound: the second read
    -- outgrows the bound before a third could start publication.
    oneByte <- fixedInputChannel $ map BL.singleton $ BL.unpack $ encodeReply [24, 25]
    fragmented' <- receiveOutcome productionCodec (ProgressLimits 1 512 8) 1024 1 (Just 1) oneByte
    pure $ conjoin
      [ failedReceive (failsWith $ ProgressMessageLimit 3 2) [] waiting
      , reads' === 1
      , failedReceive (failsWith $ ProgressMessageLimit 2 1) [] fragmented'
      , outcomeStarts fragmented' === 2 ]

-- A failing scope provider has undone its own acquisition. Its exception
-- surfaces unchanged, before any read, and no scope is aborted.
scopeFailure :: IO Property
scopeFailure = do
    readCount <- newTVarIO (0 :: Int)
    let failure = userError "no scope for this reply"
        channel = Channel
          { send = const $ pure ()
          , recv = do
              atomically $ modifyTVar readCount (+ 1)
              pure $ Just $ encodeReply [1]
          }
    result <- try $ receiveWith productionCodec (throwIO failure) 1024 4096 (Just 1) channel
    reads' <- readTVarIO readCount
    pure $ conjoin [ fmap (const ()) result === Left failure, reads' === 0 ]

invalidRanges :: IO Property
invalidRanges = fmap conjoin . sequence $
    [ checkReceiveFailure (rewritingCodec (\_ _ -> ByteSpan 3 99))
        (ProgressLimits 1024 512 8) 1024 4096 (failsWith $ ProgressBeyondInput 99 11) []
    , checkReceiveFailure (rewritingCodec (\value byteSpan ->
          if value == 25 then ByteSpan 0 1 else byteSpan))
        (ProgressLimits 1024 512 8) 1024 4096 (failsWith $ InvalidProgressRange 0 1) [0]
    , checkReceiveFailure (rewritingCodec (\_ _ -> ByteSpan 3 3))
        (ProgressLimits 1024 512 8) 1024 4096 (failsWith $ InvalidProgressRange 3 3) []
    ] ++
    -- An endpoint just past the Word32 range needs a wider 'Word'.
    [ endpoint
    | maxBound > maxWord32
    , endpoint <- [ checkOversizedEndpoint maxWord32 exceedsSizeLimit
                  , checkOversizedEndpoint maxBound
                      (failsWith $ ProgressMessageLimit end maxWord32) ] ]
  where
    end :: Word
    end = maxWord32 + 2

    checkOversizedEndpoint protocolLimit expected =
      checkReceiveFailure (rewritingCodec (\_ _ -> ByteSpan 3 end))
        (ProgressLimits maxBound maxBound maxBound) protocolLimit 4096 expected []

callbackFailures :: IO Property
callbackFailures = conjoin <$> forM ["start", "input-start", "input", "progress", "terminal"] (\phase -> do
    values <- newTVarIO []
    aborted <- newTVarIO (0 :: Int)
    let reject at = when (phase == at) (throwIO $ userError "consumer rejected input")
        scope = quietScope
          { receiveStarted = reject "start"
          , receiveInputStarting = reject "input-start"
          , receiveInput = const $ reject "input"
          , receiveProgress = \event -> do
              when (progressIndex event == 1) (reject "progress")
              atomically $ modifyTVar values (++ [progressIndex event])
          , receiveComplete = \_ _ -> reject "terminal"
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
    channel <- fixedInputChannel [encodeReply [1, 2]]
    result <- try $ receiveOne productionCodec scope 1024 4096 (Just 1) channel
    accepted <- atomically $ readTVar values
    aborts <- atomically $ readTVar aborted
    pure $ counterexample (show (phase, result :: Either SomeException Batch, accepted, aborts)) $ conjoin
      [ aborts === 1
      , accepted === case phase of "progress" -> [0]; "terminal" -> [0, 1]; _ -> []
      , property $ case result of Left _ -> True; Right _ -> False ])

asyncBoundaries :: IO Property
asyncBoundaries = conjoin <$> forM ["start", "input-start", "input", "await", "progress", "terminal"] (\phase -> do
    entered <- newEmptyTMVarIO
    blocked <- newEmptyTMVarIO
    values <- newTVarIO []
    aborted <- newTVarIO (0 :: Int)
    completed <- newTVarIO (0 :: Int)
    let pause at = when (phase == at) $ do
          atomically $ putTMVar entered ()
          atomically $ readTMVar blocked
        scope = quietScope
          { receiveStarted = pause "start"
          , receiveInputStarting = pause "input-start"
          , receiveInput = const $ pause "input"
          , receiveAwaitInput = pause "await"
          , receiveProgress = \event -> do
              atomically $ modifyTVar values (++ [progressIndex event])
              pause "progress"
          , receiveComplete = \_ _buffered -> pause "terminal" >> atomically (modifyTVar completed (+ 1))
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
    channel <- fixedInputChannel [encodeReply [1, 2]]
    withAsync (receiveOne productionCodec scope 1024 4096 (Just 1) channel) $ \receiver -> do
      atomically $ readTMVar entered
      cancel receiver
    accepted <- atomically $ readTVar values
    aborts <- atomically $ readTVar aborted
    terminals <- atomically $ readTVar completed
    pure $ counterexample (show (phase, accepted, aborts, terminals)) $ conjoin
      [ aborts === 1, terminals === 0
      , accepted === case phase of "progress" -> [0]; "terminal" -> [0, 1]; _ -> [] ])

fatalTimeout :: IO Property
fatalTimeout = do
    aborted <- newTVarIO (0 :: Int)
    blocked <- newEmptyTMVarIO
    let scope = quietScope { receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
        channel = Channel { send = const $ pure ()
                          , recv = atomically $ readTMVar blocked }
    result <- try $ receiveOne productionCodec scope 1024 4096 (Just 0.02) channel
    aborts <- atomically $ readTVar aborted
    pure $ counterexample (show (result :: Either SomeException Batch, aborts)) $ conjoin
      [ aborts === 1, property $ case result of
          Left err -> case fromException err of Just ExceededTimeLimit{} -> True; _ -> False
          Right _ -> False ]

lateEmitter :: IO Property
lateEmitter = do
    saved <- newTVarIO Nothing
    values <- newTVarIO []
    let codec = progressCodec $ \emit -> do
          atomically $ writeTVar saved (Just emit)
          pure $ \start end _value -> emit (ByteSpan start end)
        scope = quietScope { receiveProgress = \event -> atomically $ modifyTVar values (++ [progressIndex event]) }
    channel <- fixedInputChannel [encodeReply [1]]
    _ <- receiveOne codec scope 1024 4096 (Just 1) channel
    Just emit <- atomically $ readTVar saved
    result <- try $ emit (ByteSpan 4 5)
    accepted <- atomically $ readTVar values
    pure $ counterexample (show (result :: Either ProgressFailure (), accepted)) $
      conjoin [result === Left ProgressScopeClosed, accepted === [0]]

cancelledSend :: IO Property
cancelledSend = do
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

noElementProgress :: IO Property
noElementProgress = do
    receipts <- newTVarIO []
    let codec = progressCodec (\_ -> pure $ \_ _ _ -> pure ())
        scope = quietScope
          { receiveLimits = ProgressLimits 1024 0 0
          , receiveProgress = const $ fail "no-element context received progress"
          , receiveComplete = \receipt _buffered -> atomically $ modifyTVar receipts (++ [receiptBytes receipt]) }
    channel <- fixedInputChannel [encodeReply [1, 2] <> encodeReply [3]]
    batch <- receiveOne codec scope 1024 4096 (Just 1) channel
    observed <- atomically $ readTVar receipts
    pure $ conjoin [observed === [5], batch === Batch [1, 2]]

inputBoundaries :: IO Property
inputBoundaries = do
    events <- newTVarIO []
    inputTimes <- newTVarIO []
    terminalTimes <- newTVarIO []
    startTimes <- newTVarIO []
    protected <- newTVarIO False
    let note event = atomically $ modifyTVar events (++ [event])
        scope = quietScope
          { receiveStarted = note "start" >> atomically (writeTVar protected True)
          , receiveAwaitInput = note "await" >> atomically (writeTVar protected False)
          , receiveInputStarting = do
              note "publish"
              now <- getMonotonicTime
              atomically $ writeTVar protected True >> modifyTVar startTimes (++ [now])
          , receiveInput = \observation -> do
              atomically (readTVar protected) >>= \active -> unless active (fail "input had no publication protection")
              note ("input" ++ show (inputBytes observation))
              atomically $ modifyTVar inputTimes (++ [inputObservedAt observation])
          , receiveProgress = \event -> note ("tx" ++ show (progressIndex event))
          , receiveComplete = \receipt _buffered -> do
              note "done"
              atomically $ modifyTVar terminalTimes (++ [receiptObservedAt receipt]) }
    raw <- fixedInputChannel [BL.empty, BL.pack [0x82, 0x01, 0x82, 0x18], BL.empty, BL.pack [0x18, 0x18, 0x19]]
    let channel = raw { recv = do
          active <- atomically $ readTVar protected
          when active (fail "blocking read retained publication protection")
          recv raw }
    _ <- receiveOne productionCodec scope 1024 4096 (Just 1) channel
    observed <- atomically $ readTVar events
    inputs <- atomically $ readTVar inputTimes
    terminals <- atomically $ readTVar terminalTimes
    starts <- atomically $ readTVar startTimes
    pure $ counterexample (show (observed, inputs, terminals, starts)) $ conjoin
      [ observed === ["start", "await", "publish", "input4", "await", "publish", "input3", "tx0", "tx1", "done"]
      , property (length starts == 2 && and (zipWith (<=) starts inputs))
      , property $ case (inputs, terminals) of
          ([first, lastInput], [terminal]) -> first <= lastInput && lastInput == terminal
          _ -> False ]

emptyPublication :: IO Property
emptyPublication = do
    started <- newTVarIO (0 :: Int)
    aborted <- newTVarIO (0 :: Int)
    let scope = quietScope
          { receiveInputStarting = atomically $ modifyTVar started (+ 1)
          , receiveAbort = \_ -> atomically $ modifyTVar aborted (+ 1) }
    channel <- fixedInputChannel [BL.empty, BL.empty]
    result <- try $ receiveOne productionCodec scope 1024 4096 (Just 1) channel
    starts <- atomically $ readTVar started
    aborts <- atomically $ readTVar aborted
    pure $ counterexample (show (result :: Either SomeException Batch, starts, aborts)) $ conjoin
      [ starts === 0, aborts === 1
      , property $ case result of Left _ -> True; Right _ -> False ]

byteSpanAnnotations :: Property
byteSpanAnnotations =
    let bytes = BL.pack [0x82, 0x01, 0x81, 0x18, 0x01]
        annotated = Utils.WithByteSpan (id, 3, 5)
        Utils.WithBytes original decoded = Utils.runWithByteSpan bytes annotated
    in conjoin [original === BL.pack [0x18, 0x01], decoded === bytes]

-- The largest scope bound expressed as a native protocol limit.
maxWord32 :: Word
maxWord32 = fromIntegral (maxBound :: Word32)

-- Always check the native Word maximum. On wider platforms, also check a
-- protocol limit just above the Word32 range. Narrowing it to Word32 would
-- wrap it to 5 and reject this seven-byte reply.
fixedWidthBounds :: IO Property
fixedWidthBounds = conjoin <$> mapM receiveWithin protocolLimits
  where
    protocolLimits = maxBound : [2 ^ (32 :: Int) + 5 | maxBound > maxWord32]

    receiveWithin :: Word -> IO Property
    receiveWithin protocolLimit = do
      values <- newTVarIO []
      receipts <- newTVarIO []
      let scope = quietScope
            { receiveLimits = ProgressLimits (maxBound - 1) maxBound maxBound
            , receiveProgress = \event -> atomically $ modifyTVar values (++ [progressIndex event])
            , receiveComplete = \receipt _buffered -> atomically $ modifyTVar receipts (++ [receiptBytes receipt]) }
      channel <- fixedInputChannel [encodeReply [24, 25] <> encodeReply [3]]
      result <- try $ receiveOne productionCodec scope protocolLimit 11 (Just 1) channel
      accepted <- atomically $ readTVar values
      terminal <- atomically $ readTVar receipts
      pure $ counterexample (show protocolLimit) $ conjoin
        [ either (Left . show) Right (result :: Either SomeException Batch) === Right (Batch [24, 25])
        , accepted === [0, 1], terminal === [7] ]
