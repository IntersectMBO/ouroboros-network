{-# LANGUAGE CPP                #-}
{-# LANGUAGE MagicHash          #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE UnboxedTuples      #-}

-- | What queued ingress data keeps alive: each SDU a bearer delivers owns its
-- bytes.
module Test.Mux.IngressMemory (tests) where

import Test.Tasty

#if !defined(mingw32_HOST_OS)
import Control.Exception (bracket)
import Control.Monad
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadTimer.SI (threadDelay, timeout)
import Control.Tracer (nullTracer)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Lazy qualified as BL
import Data.Word (Word16, Word32, Word8)
import GHC.Exts (Int (..), Ptr (..), getSizeofMutableByteArray#,
           mutableByteArrayContents#)
import GHC.ForeignPtr (ForeignPtr (..), ForeignPtrContents (..))
import GHC.IO (IO (..))
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket (sendAll)
import Test.QuickCheck
import Test.Tasty.QuickCheck (testProperty)

import Network.Mux.Bearer (MakeBearer (..), makeSocketBearer, withReadBufferIO)
import Network.Mux.Codec qualified as Mx
import Network.Mux.Timeout (withTimeoutSerial)
import Network.Mux.Types (MiniProtocolDir (..), MiniProtocolNum (..))
import Network.Mux.Types qualified as Mx
#endif

tests :: TestTree
tests =
  testGroup "Mux.IngressMemory"
#if !defined(mingw32_HOST_OS)
  [ testProperty "socket bearer: each SDU owns its payload" prop_socket_sdu_owns_payload
  ]
#else
  []
#endif

#if !defined(mingw32_HOST_OS)

-- | A payload size: small, around the large-object threshold, or up to a full
-- SDU.
newtype PayloadSize = PayloadSize Int
  deriving Show

instance Arbitrary PayloadSize where
  arbitrary = PayloadSize <$> frequency
    [ (4, choose (1, 200))
    , (3, choose (200, 4_200))
    , (2, choose (4_200, 13_000))
    ]
  shrink (PayloadSize n) = [ PayloadSize n' | n' <- shrink n, n' > 0 ]

-- | How the sender cuts the byte stream into writes, and whether it pauses
-- after a write, so that the reader's @recv@s end at varying places.
newtype Write = Write (Int, Bool)
  deriving Show

instance Arbitrary Write where
  arbitrary = curry Write <$> frequency [ (3, choose (1, 64))
                                        , (3, choose (64, 20_000))
                                        , (1, choose (20_000, 140_000))
                                        ]
                          <*> frequency [ (1, pure True), (4, pure False) ]

-- | Where, if anywhere, the sender cuts an SDU's header, with a pause, so
-- that the bearer most likely reads the header in two parts.
newtype HeaderSplit = HeaderSplit (Maybe Int)
  deriving Show

instance Arbitrary HeaderSplit where
  arbitrary = HeaderSplit <$> frequency [ (3, pure Nothing)
                                        , (1, Just <$> choose (1, 7))
                                        ]
  shrink (HeaderSplit split) =
    [ HeaderSplit split' | split' <- shrink split
                         , all (\k -> 1 <= k && k <= 7) split' ]

-- | Each SDU read through a socket bearer with a read buffer has the header
-- it was sent with, also when the header is split across two reads, and
-- carries its payload in a single chunk which starts and fills a heap buffer
-- of its own: it is not a slice of a buffer holding other bytes read with it.
--
prop_socket_sdu_owns_payload :: NonEmptyList (PayloadSize, HeaderSplit)
                             -> NonEmptyList Write
                             -> Property
prop_socket_sdu_owns_payload (NonEmpty sdusSpec) (NonEmpty writes) =
    classify splitsHeader "a pause splits an SDU header" $
    ioProperty $ withSocketPair $ \sender receiver ->
      withAsync (send sender) $ \_ -> do
        -- A bearer which reads too much gets the end of the stream, as the
        -- sender shuts its side down after its last write; one which hangs
        -- is cut short here, so that the test does not hang either.
        result <- timeout 60 $
          withReadBufferIO $ \buffer -> do
            bearer <- getBearer makeSocketBearer 10 receiver buffer
            withTimeoutSerial $ \timeoutFn ->
              conjoin <$> forM sdus (\sdu -> do
                (sdu', _) <- Mx.read bearer nullTracer timeoutFn
                owned <- traverse ownsItsBuffer (BL.toChunks (Mx.msBlob sdu'))
                return $
                  counterexample ("SDU " ++ show (headerFields (Mx.msHeader sdu))) $
                         headerFields (Mx.msHeader sdu')
                     === headerFields (Mx.msHeader sdu)
                    .&&. Mx.msBlob sdu' === Mx.msBlob sdu
                    .&&. counterexample "payload is not a single chunk"
                           (length owned == 1)
                    .&&. counterexample "payload shares its buffer"
                           (and owned))
        return $ case result of
          Nothing -> counterexample "the bearer did not deliver all SDUs in 60 s"
                                    False
          Just p  -> p
  where
    sdus :: [Mx.SDU]
    sdus = zipWith mkSDU [0..] (map fst sdusSpec)

    bytes :: BS.ByteString
    bytes = BL.toStrict (foldMap Mx.encodeSDU sdus)

    -- Header fields which use all of their bits: a timestamp in all four
    -- bytes, a mini-protocol number of up to 15 bits, both directions.
    mkSDU :: Int -> PayloadSize -> Mx.SDU
    mkSDU i (PayloadSize n) =
      sduFor (fromIntegral (i * 2_654_435_761 + 0x0102_0304))
             (fromIntegral ((i * 4_099) `mod` 0x8000))
             (if even i then InitiatorDir else ResponderDir)
             (BL.replicate (fromIntegral n) (fromIntegral i :: Word8))

    headerLength :: Int
    headerLength = fromIntegral Mx.msHeaderLength

    headerStarts :: [Int]
    headerStarts = take (length sdus)
                 $ scanl (+) 0
                 $ map (fromIntegral . BL.length . Mx.encodeSDU) sdus

    -- The offsets of the chosen header splits, in order.
    splitOffsets :: [Int]
    splitOffsets = [ start + k
                   | (start, HeaderSplit (Just k)) <- zip headerStarts
                                                          (map snd sdusSpec) ]

    -- The pieces the sender writes, each followed by a pause or not.  The
    -- writes cut the stream, and so does each header split, followed by a
    -- pause.  At most 'pauseBudget' pieces are followed by a pause.
    pieces :: [(BS.ByteString, Bool)]
    pieces = go 0 pauseBudget (cycle writes) splitOffsets
      where
        streamLength = BS.length bytes

        go :: Int -> Int -> [Write] -> [Int] -> [(BS.ByteString, Bool)]
        go offset _ _ _ | offset >= streamLength = []
        go _ _ [] _ = error "pieces: writes are cycled"
        go offset budget (Write (n, pause) : ws) splits =
          let writeEnd = min streamLength (offset + n)
              (end, pause0, ws', splits') =
                case dropWhile (<= offset) splits of
                  split : rest | split <= writeEnd ->
                    ( split, True
                    , [ Write (writeEnd - split, pause) | split < writeEnd ] ++ ws
                    , rest )
                  rest -> (writeEnd, pause, ws, rest)
              pause' = pause0 && budget > 0
          in (BS.take (end - offset) (BS.drop offset bytes), pause')
             : go end (if pause' then budget - 1 else budget) ws' splits'

    -- Whether the sender pauses within an SDU header, so that the bearer
    -- most likely reads the header in two parts.
    splitsHeader :: Bool
    splitsHeader =
      or [ start < offset && offset < start + headerLength
         | (offset, (_, True)) <- zip (drop 1 $ scanl (+) 0 $ map (BS.length . fst) pieces)
                                      pieces
         , start <- headerStarts ]

    -- The sender pauses at most this many times, so that its sleeps (1 ms
    -- each, or more) stay far below the bearer's 10 s SDU timeout, however
    -- small its writes are: 13,000 paused 1-byte writes would exceed it.
    pauseBudget :: Int
    pauseBudget = 200

    send :: Socket.Socket -> IO ()
    send sd = do
      forM_ pieces $ \(piece, pause) -> do
        Socket.sendAll sd piece
        when pause $ threadDelay 0.001
      Socket.shutdown sd Socket.ShutdownSend

-- | Whether the chunk is the whole of the pinned buffer it lives in.
ownsItsBuffer :: BS.ByteString -> IO Bool
ownsItsBuffer bs =
    case BSI.toForeignPtr0 bs of
      (ForeignPtr addr (PlainPtr mba), len) -> IO $ \s ->
        case getSizeofMutableByteArray# mba s of
          (# s', size #) ->
            (# s', Ptr addr == Ptr (mutableByteArrayContents# mba)
                   && I# size == len #)
      _ -> return False

-- | An SDU header's fields, to compare and show.
headerFields :: Mx.SDUHeader -> (Word32, MiniProtocolNum, MiniProtocolDir, Word16)
headerFields h = ( Mx.unRemoteClockModel (Mx.mhTimestamp h)
                 , Mx.mhNum h
                 , Mx.mhDir h
                 , Mx.mhLength h
                 )

sduFor :: Word32 -> Word16 -> MiniProtocolDir -> BL.ByteString -> Mx.SDU
sduFor timestamp num dir payload =
    Mx.SDU {
        Mx.msHeader = Mx.SDUHeader {
            Mx.mhTimestamp = Mx.RemoteClockModel timestamp,
            Mx.mhNum       = MiniProtocolNum num,
            Mx.mhDir       = dir,
            Mx.mhLength    = fromIntegral (BL.length payload)
          },
        Mx.msBlob = payload
      }

-- | A connected pair of TCP sockets on the loopback interface.
withSocketPair :: (Socket.Socket -> Socket.Socket -> IO a) -> IO a
withSocketPair k =
    bracket
      (do
        sd <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        ephemAddr : _ <- Socket.getAddrInfo Nothing (Just "127.0.0.1") (Just "0")
        Socket.bind sd (Socket.addrAddress ephemAddr)
        Socket.listen sd 1
        servAddr <- Socket.getSocketName sd
        cd <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        Socket.connect cd servAddr
        (sd', _) <- Socket.accept sd
        Socket.close sd
        return (cd, sd'))
      (\(cd, sd) -> Socket.close cd >> Socket.close sd)
      (uncurry k)

#endif
