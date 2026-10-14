{-# LANGUAGE BangPatterns      #-}
{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Exception (bracket)
import Control.Monad (forM, forM_, forever, replicateM, replicateM_, unless,
           when)
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadTimer.SI
import Control.Tracer
import Data.ByteString.Lazy qualified as BL
import Data.Functor (void)
import Data.Int
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Network.Socket.ByteString.Lazy qualified as Socket (recv)
import Test.Tasty.Bench

import Network.Mux
import Network.Mux.Bearer
import Network.Mux.Codec (decodeSDUHeaderLazy, encodeSDU)
import Network.Mux.Counters (ByteSlots, newByteSlots)
import Network.Mux.Egress
import Network.Mux.Egress.Bucket (awaitGrant, registerBearer, setRank,
           setRankSource)
import Network.Mux.Ingress
import Network.Mux.Timeout (withTimeoutSerial)
import Network.Mux.Types

activeTracer :: Tracer IO a
activeTracer = nullTracer
--activeTracer = show >$< stdoutTracer

sduTimeout :: DiffTime
sduTimeout = 10

numberOfPackets :: Int64
numberOfPackets = 100000

totalPayloadLen :: Int64 -> Int64
totalPayloadLen sndSize = sndSize * numberOfPackets

-- | The ingress queue length once all SDUs of the given payload size are
-- queued: the demuxer counts each SDU's header as well as its payload.
totalQueuedLen :: Int64 -> Int64
totalQueuedLen sndSize = (sndSize + msHeaderLength) * numberOfPackets

-- | Run a client that connects to the specified addr.
-- Signals the message sndSize to the server by writing it
-- in the provided TMVar.
readBenchmark :: StrictTMVar IO Int64 -> Int64 -> Socket.SockAddr -> IO ()
readBenchmark sndSizeV sndSize addr = do
  bracket
    (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
    Socket.close
    (\sd -> do
      atomically $ putTMVar sndSizeV sndSize
      Socket.connect sd addr
      withReadBufferIO (\buffer -> do
        bearer <- getBearer makeSocketBearer sduTimeout sd buffer

        let chan = bearerAsChannel activeTracer bearer (MiniProtocolNum 42) InitiatorDir
        doRead chan 0
       )
    )
 where
   doRead :: ByteChannel IO -> Int64 -> IO ()
   doRead _ cnt | cnt >= totalPayloadLen sndSize = return ()
   doRead  chan !cnt = do
     msg_m <- recv chan
     case msg_m of
          Just msg -> doRead chan (cnt + BL.length msg)
          Nothing  -> error "doRead: nullread"

-- | Like readDemuxerBenchmark but it doesn't empty the ingress queue until
-- all data has been sent.
readDemuxerQueueBenchmark :: StrictTMVar IO Int64 -> Int64 -> Socket.SockAddr -> IO ()
readDemuxerQueueBenchmark sndSizeV sndSize addr = do
  bracket
    (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
    Socket.close
    (\sd -> do
      atomically $ putTMVar sndSizeV sndSize

      Socket.connect sd addr
      withReadBufferIO (\buffer -> do
        bearer <- getBearer makeSocketBearer sduTimeout sd buffer
        ms42 <- mkMiniProtocolState 42
        withAsync (demuxer [ms42] activeTracer bearer) $ \aid -> do
          doRead 0xa5 (totalQueuedLen sndSize) (miniProtocolIngressQueue ms42)
          cancel aid
       )
    )
 where
   doRead :: Word8 -> Int64 -> IngressQueue IO -> IO ()
   doRead tag queuedLen queue = do
     msg <- atomically $ do
       q <- readTVar queue
       if iqLength q == queuedLen
          then
            return (fst (takeIngressQueue q))
          else
            retry
     if BL.all ( == tag) msg
        then return ()
        else error "corrupt stream"

-- Like readBenchmark but uses a demuxer thread. The server's muxer counts the
-- bytes it writes when @counted@, as a mux with node-wide counters does.
readDemuxerBenchmark :: StrictTMVar IO (Int64, Bool) -> Int64 -> Bool -> Socket.SockAddr -> IO ()
readDemuxerBenchmark sndSizeV sndSize counted addr = do
  bracket
    (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
    Socket.close
    (\sd -> do
      atomically $ putTMVar sndSizeV (sndSize, counted)

      Socket.connect sd addr
      withReadBufferIO (\buffer -> do
        bearer <- getBearer makeSocketBearer sduTimeout sd buffer
        ms42 <- mkMiniProtocolState 42
        ms41 <- mkMiniProtocolState 41
        withAsync (demuxer [ms41, ms42] activeTracer bearer) $ \aid -> do
          withAsync (doRead 42 (totalPayloadLen sndSize) (miniProtocolIngressQueue ms42) 0) $ \aid42 -> do
            withAsync (doRead 41 (totalPayloadLen 10) (miniProtocolIngressQueue ms41) 0) $ \aid41 -> do
              _ <- waitBoth aid42 aid41
              cancel aid
              return ()
       )
    )
 where
   doRead :: Word8 -> Int64 -> IngressQueue IO -> Int64 -> IO ()
   doRead _ maxData _ cnt | cnt >= maxData = return ()
   doRead tag maxData queue !cnt = do
     msg <- atomically $ do
       q <- readTVar queue
       if iqLength q == 0
          then retry
          else do
            let (msg, q') = takeIngressQueue q
            writeTVar queue q'
            return msg
     if BL.all ( == tag) msg
        then doRead tag maxData queue (cnt + BL.length msg)
        else error "corrupt stream"

-- | Byte counters for these mini-protocols, a slot per number and direction,
-- as a mux with node-wide counters keeps for its muxer.
mkSlots :: [Word16] -> IO (ByteSlots IO)
mkSlots nums = atomically $ newByteSlots
  [ (MiniProtocolNum n, dir)
  | n <- nums
  , dir <- [InitiatorDir, ResponderDir]
  ]

mkMiniProtocolState :: MonadSTM m => Word16 -> m (MiniProtocolState 'InitiatorMode m)
mkMiniProtocolState num = do
  mpq <- newIngressQueue
  mpv    <- newTVarIO StatusRunning

  let mpi = MiniProtocolInfo (MiniProtocolNum num) InitiatorDirectionOnly
                             (MiniProtocolLimits maxBound) Nothing StartEagerly
  return $ MiniProtocolState mpi mpq mpv

-- | Run a server that accept connections on `ad`.
startServer :: StrictTMVar IO Int64 -> Socket -> IO ()
startServer sndSizeV ad = forever $ do
    (sd, _) <- Socket.accept ad
    withReadBufferIO (\buffer -> do
      bearer <- getBearer makeSocketBearer sduTimeout sd buffer
      sndSize <- atomically $ takeTMVar sndSizeV

      let chan = bearerAsChannel activeTracer bearer (MiniProtocolNum 42) ResponderDir
          payload = BL.replicate sndSize 0xa5
          maxData = totalPayloadLen sndSize
          numberOfSdus = fromIntegral $ maxData `div` sndSize
      replicateM_ numberOfSdus $ do
        send chan payload
     )
-- | Like startServer but it uses the `writeMany` function
-- for vector IO.
startServerMany :: StrictTMVar IO Int64 -> Socket -> IO ()
startServerMany sndSizeV ad = forever $ do
    (sd, _) <- Socket.accept ad
    withReadBufferIO (\buffer -> do
      bearer <- getBearer makeSocketBearer sduTimeout sd buffer
      sndSize <- atomically $ takeTMVar sndSizeV

      let maxData = totalPayloadLen sndSize
          numberOfSdus = fromIntegral $ maxData `div` sndSize
          numberOfCalls = numberOfSdus `div` 10
          runtSdus = numberOfSdus `mod` 10

      withTimeoutSerial $ \timeoutFn -> do
        replicateM_ numberOfCalls $ do
          let sdus = replicate 10 $ wrap $ BL.replicate sndSize 0xa5
          void $ writeMany bearer activeTracer timeoutFn sdus
        when (runtSdus > 0) $ do
          let sdus = replicate runtSdus $ wrap $ BL.replicate sndSize 0xa5
          void $ writeMany bearer activeTracer timeoutFn sdus
     )

-- | Wrap a 'ByteString' as 'SDU'
wrap :: BL.ByteString -> SDU
wrap blob = SDU {
      -- it will be filled when the 'SDU' is send by the 'bearer'
     msHeader = SDUHeader {
         mhTimestamp = RemoteClockModel 0,
         mhNum       = MiniProtocolNum 42,
         mhDir       = ResponderDir,
         mhLength    = fromIntegral $ BL.length blob
        },
      msBlob = blob
   }

-- | An 'SDU' with a payload of the given size.
mkSDU :: Int64 -> SDU
mkSDU size = wrap $ BL.replicate size 0xa5

-- | An encoded 'SDU' header, input for the 'decodeSDUHeaderLazy' benchmarks.
hdrBytes :: Int64 -> BL.ByteString
hdrBytes size = BL.take msHeaderLength $ encodeSDU $ mkSDU size

-- | Decode an 'SDU' header, forcing the result.
decodeHdr :: BL.ByteString -> Word16
decodeHdr = either (const 0) mhLength . decodeSDUHeaderLazy

-- | Run a server that accept connections on `ad`.
-- It will send streams of data over the 41 and 42 miniprotocol.
-- Multiplexing is done with a separate thread running
-- the Egress.muxer function.
startServerEgresss :: DiffTime -> IO (LaneEgress IO) -> StrictTMVar IO (Int64, Bool) -> Socket -> IO ()
startServerEgresss pollInterval mkLane sndSizeV ad = forever $ do
    (sd, _) <- Socket.accept ad
    withReadBufferIO (\buffer -> do
      bearer <- getBearer (makeSocketBearer' pollInterval) sduTimeout sd buffer
      (sndSize, counted) <- atomically $ takeTMVar sndSizeV
      eq <- atomically $ newTBQueue 100
      heldAll <- newTVarIO 0
      wt42 <- newWanton heldAll
      wt41 <- newWanton heldAll
      let w42 = want wt42
          w41 = want wt41

      let maxData = totalPayloadLen sndSize
          numberOfSdus = fromIntegral $ maxData `div` sndSize
          numberOfCalls = numberOfSdus `div` 10 :: Int
          runtSdus = numberOfSdus `mod` 10 :: Int

      -- The muxer's byte counters, or none, as a node that keeps no counters
      -- gives its muxes.
      slots <- mkSlots (if counted then [41, 42] else [])
      laneEgress <- mkLane
      withAsync (muxer eq activeTracer slots Nothing laneEgress bearer) $ \aid -> do

        replicateM_ numberOfCalls $ do
          let payload42s = replicate 10 $ BL.replicate sndSize 42
          let payload41s = replicate 10 $ BL.replicate 10 41
          mapM_ (sendToMux wt42 eq (MiniProtocolNum 42) ResponderDir) payload42s
          mapM_ (sendToMux wt41 eq (MiniProtocolNum 41) ResponderDir) payload41s
        when (runtSdus > 0) $ do
          let payload42s = replicate runtSdus $ BL.replicate sndSize 42
          let payload41s = replicate runtSdus $ BL.replicate 10 41
          mapM_ (sendToMux wt42 eq (MiniProtocolNum 42) ResponderDir) payload42s
          mapM_ (sendToMux wt41 eq (MiniProtocolNum 41) ResponderDir) payload41s

        -- Wait for the egress queue to empty
        atomically $ do
          r42 <- readTVar w42
          r41 <- readTVar w41
          unless (BL.null r42 && BL.null r41) retry

        -- when the client is done they will close the socket
        -- and we will read zero bytes.
        _ <- Socket.recv sd 128

        cancel aid
     )
  where
    sendToMux :: Wanton IO -> EgressQueue IO -> MiniProtocolNum -> MiniProtocolDir
              -> BL.ByteString -> IO ()
    sendToMux wt@Wanton { want = w } eq mc md msg = do
     atomically $ do
      buf <- readTVar w
      if BL.length buf < 0x3ffff
         then do
           let wasEmpty = BL.null buf
           writeTVar w (BL.append buf msg)
           when wasEmpty $
             writeTBQueue eq (TLSRDemand mc md wt)
         else retry

-- | A scheduled lane on its own unlimited budget: every batch takes the fast
-- path, so the difference to 'Unscheduled' is the scheduler's per-batch cost.
scheduledLane :: IO (LaneEgress IO)
scheduledLane = do
    bucket <- newBucket 1e15 (1024 * 1024) Nothing
    -- nothing charges what the benchmark sends
    sink <- newTVarIO (\_ _ _ -> return ())
    Scheduled_ <$> registerBearer bucket <*> pure sink

-- | The tier of a peer as a rule over the local root groups, evaluated in the
-- transaction that queues the bearer, against a stored rank.
rankRule :: StrictTVar IO [(Int, Int, Map Socket.SockAddr ())] -> Socket.SockAddr -> IO Rank
rankRule groupsVar addr = atomically (rankRuleSTM groupsVar addr)

rankRuleSTM :: StrictTVar IO [(Int, Int, Map Socket.SockAddr ())] -> Socket.SockAddr -> STM IO Rank
rankRuleSTM groupsVar addr = do
    groups <- readTVar groupsVar
    return $ if any (\(_, _, m) -> Map.member addr m) groups
                then Rank 0
                else Rank 1

-- | @g@ groups of @n@ distinct addresses each.
localRootGroups :: Int -> Int -> [(Int, Int, Map Socket.SockAddr ())]
localRootGroups g n =
    [ (i, i, Map.fromList [ (rootAddr i j, ()) | j <- [1 .. n] ]) | i <- [1 .. g] ]

rootAddr :: Int -> Int -> Socket.SockAddr
rootAddr i j = Socket.SockAddrInet (fromIntegral (3000 + i)) (fromIntegral (i * 1000 + j))

-- | @bearers@ contending for one budget, each taking @grants `div` bearers@
-- batches of 128 KiB: at 10 GB/s every take joins the queue and sleeps for
-- its tokens; unlimited, the queue only forms under contention.
bucketContention :: Int -> Double -> Maybe Rotation
                 -> Maybe (StrictTVar IO [(Int, Int, Map Socket.SockAddr ())])
                 -- ^ rank the bearers by this rule, half of them members
                 -> Int -> IO ()
bucketContention bearers rate rotation rule grants = do
    bucket <- newBucket rate (2 * batch) rotation
    hs <- replicateM bearers (registerBearer bucket)
    case rule of
         Just groupsVar ->
           forM_ (zip [0 :: Int ..] hs) $ \(i, h) ->
             atomically $ setRankSource h $ \_ -> rankRuleSTM groupsVar $
               if even i then rootAddr 3 (i `mod` 8 + 1) else rootAddr 0 i
         -- the rest tier: dealt a place by a rotation, FIFO without one, and
         -- not counted as credited either way
         Nothing -> forM_ hs $ \h -> atomically $ setRank h (Rank 4)
    as <- forM hs $ \h -> async (replicateM_ (grants `div` bearers) (awaitGrant h batch))
    mapM_ wait as
  where
    batch = 131072

setupServer :: Socket -> IO Socket.SockAddr
setupServer ad = do
  muxAddress:_ <- Socket.getAddrInfo Nothing (Just "127.0.0.1") (Just "0")
  Socket.setSocketOption ad Socket.ReuseAddr 1
  Socket.bind ad (Socket.addrAddress muxAddress)
  addr <- Socket.getSocketName ad
  Socket.listen ad 3

  return addr

-- Main function to run the benchmarks
main :: IO ()
main = do
    bracket
      (do
        ad1 <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        ad2 <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        ad3 <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        ad4 <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        ad5 <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol

        return (ad1, ad2, ad3, ad4, ad5)
      )
      (\(ad1, ad2, ad3, ad4, ad5) -> do
        Socket.close ad1
        Socket.close ad2
        Socket.close ad3
        Socket.close ad4
        Socket.close ad5
      )
      (\(ad1, ad2, ad3, ad4, ad5) -> do
        sndSizeV <- newEmptyTMVarIO
        sndSizeMV <- newEmptyTMVarIO
        sndSizeEV <- newEmptyTMVarIO
        addr <- setupServer ad1
        addrM <- setupServer ad2
        addrE <- setupServer ad3
        addrF <- setupServer ad4
        addrS <- setupServer ad5
        -- the tier decision, stored and as a rule over generated local roots
        rankVar <- newTVarIO (Rank 1)
        ruleVar <- newTVarIO (localRootGroups 3 8)
        rankBenches <- forM [(1, 8), (3, 8), (3, 64), (10, 64)] $ \(g, n) -> do
          groupsVar <- newTVarIO (localRootGroups g n)
          let label = show g ++ " groups of " ++ show n
          return [ bench (label ++ ", member")   $ whnfIO (rankRule groupsVar (rootAddr g n))
                 , bench (label ++ ", stranger") $ whnfIO (rankRule groupsVar (rootAddr 0 0)) ]

        withAsync (startServer sndSizeV ad1) $ \said -> do
          withAsync (startServerMany sndSizeMV ad2) $ \saidM -> do
            withAsync (startServerEgresss 0.001 (pure Unscheduled) sndSizeEV ad3) $ \saidE ->
             withAsync (startServerEgresss 0 (pure Unscheduled) sndSizeEV ad4) $ \saidF ->
             withAsync (startServerEgresss 0 scheduledLane sndSizeEV ad5) $ \saidS -> do
              defaultMain [
                  -- Micro-benchmarks for SDU header encoding, isolated
                  -- from socket IO.
                  bgroup "Codec" [
                    bench "encodeSDU 12288 byte SDU" $ nf encodeSDU (mkSDU 12288)
                  , bench "encodeSDU 10 byte SDU"    $ nf encodeSDU (mkSDU 10)
                    -- mirrors the batching used by writeMany
                  , bench "encodeSDU 10x12288 byte SDUs" $
                      nf (map encodeSDU) (replicate 10 $ mkSDU 12288)
                  , bench "decodeSDUHeaderLazy 12288 byte SDU" $
                      whnf decodeHdr (hdrBytes 12288)
                  , bench "decodeSDUHeaderLazy 10 byte SDU" $
                      whnf decodeHdr (hdrBytes 10)
                  , bench "decodeSDUHeaderLazy 10x12288 byte SDUs" $
                      nf (map decodeHdr) (replicate 10 $ hdrBytes 12288)
                  ]

                , bgroup "Socket" [
                    -- Suggested Max SDU size for Socket bearer
                    bench "Read/Write Benchmark 12288 byte SDUs"  $ nfIO $ readBenchmark sndSizeV 12288 addr
                    -- Payload size for ChainSync's RequestNext
                  , bench "Read/Write Benchmark 914 byte SDUs"  $ nfIO $ readBenchmark sndSizeV 914 addr
                  -- Payload size for ChainSync's RequestNext
                  , bench "Read/Write Benchmark 10 byte SDUs"  $ nfIO $ readBenchmark sndSizeV 10 addr

                    -- Send batches of SDUs at the same time
                  , bench "Read/Write-Many Benchmark 12288 byte SDUs"  $ nfIO $ readBenchmark sndSizeMV 12288 addrM
                  , bench "Read/Write-Many Benchmark 914 byte SDUs"  $ nfIO $ readBenchmark sndSizeMV 914 addrM
                  , bench "Read/Write-Many Benchmark 10 byte SDUs"  $ nfIO $ readBenchmark sndSizeMV 10 addrM

                    -- Use standard muxer and demuxer, 1ms poll
                  , bench "Read/Write Mux Benchmark 800+10 byte SDUs, 1ms Poll"  $ nfIO $ readDemuxerBenchmark sndSizeEV 800 True addrE
                  , bench "Read/Write Mux Benchmark 12288+10 byte SDUs, 1ms Poll"  $ nfIO $ readDemuxerBenchmark sndSizeEV 12288 True addrE

                    -- Use standard muxer and demuxer, 0ms poll
                  , bench "Read/Write Mux Benchmark 800+10 byte SDUs, 0ms Poll"  $ nfIO $ readDemuxerBenchmark sndSizeEV 800 True addrF
                  , bench "Read/Write Mux Benchmark 12288+10 byte SDUs, 0ms Poll"  $ nfIO $ readDemuxerBenchmark sndSizeEV 12288 True addrF

                    -- The same with the muxer counting no bytes, as a node that keeps no counters runs
                  , bench "Read/Write Mux Benchmark 800+10 byte SDUs, 0ms Poll, no counters"  $ nfIO $ readDemuxerBenchmark sndSizeEV 800 False addrF
                  , bench "Read/Write Mux Benchmark 12288+10 byte SDUs, 0ms Poll, no counters"  $ nfIO $ readDemuxerBenchmark sndSizeEV 12288 False addrF

                    -- Use standard demuxer
                  , bench "Read/Write Demuxer Queuing Benchmark 10 byte SDUs"  $ nfIO $ readDemuxerQueueBenchmark sndSizeV 10 addr
                  , bench "Read/Write Demuxer Queuing Benchmark 256 byte SDUs"  $ nfIO $ readDemuxerQueueBenchmark sndSizeV 256 addr
                  , bgroup "Egress" [
                      -- a bearer's tier as it joins the queue: today's stored rank
                      -- against a rule over the local root groups
                      bgroup "rank" $
                        bench "stored" (whnfIO (atomically (readTVar rankVar)))
                        : concat rankBenches
                      -- the slow path: bearers queue for one budget
                    , bgroup "contention" [
                        bench "8 bearers, 10 GB/s"               $ nfIO $ bucketContention 8  10e9 Nothing Nothing 4096
                      , bench "64 bearers, 10 GB/s"              $ nfIO $ bucketContention 64 10e9 Nothing Nothing 4096
                      , bench "64 bearers, 10 GB/s, rank rule"   $ nfIO $ bucketContention 64 10e9 Nothing (Just ruleVar) 4096
                      , bench "8 bearers, unlimited"             $ nfIO $ bucketContention 8  1e15 Nothing Nothing 4096
                      , bench "64 bearers, unlimited"            $ nfIO $ bucketContention 64 1e15 Nothing Nothing 4096
                      , bench "64 bearers, unlimited, rotation"  $ nfIO $ bucketContention 64 1e15 (Just (Rotation 42 599 maxBound)) Nothing 4096
                      , bench "64 bearers, unlimited, rank rule" $ nfIO $ bucketContention 64 1e15 Nothing (Just ruleVar) 4096
                      ]
                      -- the fast path over a socket: the unscheduled twins are the
                      -- 0ms Poll Mux Benchmarks above
                    , bench "Read/Write Mux Benchmark 800+10 byte SDUs, 0ms Poll, scheduled"   $ nfIO $ readDemuxerBenchmark sndSizeEV 800 True addrS
                    , bench "Read/Write Mux Benchmark 12288+10 byte SDUs, 0ms Poll, scheduled" $ nfIO $ readDemuxerBenchmark sndSizeEV 12288 True addrS
                    ]
                  ]
                ]
              cancel said
              cancel saidM
              cancel saidE
              cancel saidF
              cancel saidS
      )
