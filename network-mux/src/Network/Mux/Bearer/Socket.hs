{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.Mux.Bearer.Socket (socketAsBearer) where

import Control.Monad (when)
import Control.Tracer
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BSU
import Data.Int
import Data.Word (Word8)
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr, plusPtr)

import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI hiding (timeout)

import Network.Socket qualified as Socket
#if !defined(mingw32_HOST_OS)
import Control.Concurrent (threadWaitWrite)
import Network.Socket.ByteString qualified as Socket (sendMany)
import Network.Socket.ByteString.Lazy qualified as Socket (recv, sendAll)
import System.Posix.Types (Fd (..))
#else
import System.Win32.Async.Socket.ByteString.Lazy qualified as Win32.Async
#endif

import Network.Mux.Codec qualified as Mx
import Network.Mux.ReadBuffer (readReadBuffer, writeReadBuffer)
import Network.Mux.ReadBuffer qualified as Mx
import Network.Mux.Time qualified as Mx
import Network.Mux.Timeout qualified as Mx
import Network.Mux.Trace qualified as Mx
import Network.Mux.Types (Bearer, BearerTrace)
import Network.Mux.Types qualified as Mx
#if defined(linux_HOST_OS) && defined(MUX_TRACE_TCPINFO)
import Network.Mux.TCPInfo (SocketOption (TCPInfoSocketOption))
#endif

-- | What a read from the socket waits for.
--
data Waiting =
    -- | The next SDU header, which may never come: the peer may close the
    -- connection.
    WaitingOnNextHeader
    -- | The rest of an SDU whose header has started arriving.
  | WaitingWithinSDU
  deriving Eq

-- | Create @'MuxBearer'@ from a socket.
--
-- On Windows 'System.Win32.Async` operations are used to read and write from
-- a socket.  This means that the socket must be associated with the I/O
-- completion port with
-- 'System.Win32.Async.IOManager.associateWithIOCompletionPort'.
--
-- Note: 'IOException's thrown by 'sendAll' and 'recv' are wrapped in
-- 'MuxError'.
--
-- @
--
--                   network
--                      │
--     kernel socket    │  TCP bytes
--     receive queue    ▼
--              ┌──────────────────┐
--              │  recvBuf sd ...  │  refillReadBuffer: one syscall; the kernel
--              └────────┬─────────┘  copies up to rbSize (128 KiB) into rbBuf
--                       │
--                       ▼
--       rbBuf  ┌─────────┬───────┬─────────────┬──────┐
--      (fixed  │ ..oad A │ hdr B │  payload B  │ hd.. │
--       memory)└─────────┴───────┴─────────────┴──────┘
--              ▲                                      ▲
--              └─ bufferView: unsafePackCStringLen ───┘
--                 (rbBuf, len), no copy: the whole read
--                 (read 2 below)
--
--   A read ends wherever the kernel's data ends: inside a payload, inside
--   a header, or between two SDUs.  So does bufferView, a view of rbBuf: it
--   is the part of the current read not yet taken, from the next byte to the
--   end of the read.  Each step takes bytes from its front ('BSU.unsafeDrop')
--   and passes the bufferView of what is left on.  When the bufferView runs
--   empty within an SDU, refillReadBuffer reads again from the interface into
--   rbBuf and returns a bufferView of the whole new read.  For example, with
--   two reads:
--
--   stream         │hdr A│   payload A   │hdr B│  payload B  │hdr C│ ..
--   reads          ├─ read 1 ───┼── read 2 ─────────────────────┤
--
--   SDU A:
--    bufferView    ├────────────┤
--    bufferView'         ├──────┤
--    refill                     ├───────────────────────────────┤
--    bufferView''                        ├──────────────────────┤
--
--   SDU B:
--    bufferView                          ├──────────────────────┤
--    bufferView'                               ├────────────────┤
--    bufferView''                                            ├──┤
--
--   bufferView    what readBuffered starts an SDU with: what is left in
--                 rbVar (SDU B), or a new read if that is empty
--   bufferView'   after decodeHeader
--   refill        the bufferView refillReadBuffer returns, once the
--                 previous one is empty: copyReadBuffer copies the rest
--                 from it
--   bufferView''  after copyReadBuffer: what is left of the read, which
--                 readBuffered stores in rbVar for the next SDU: whole
--                 SDUs and the start of another (SDU A), only part of a
--                 header (SDU B), or nothing
--
--   Read 1 ends within payload A, so bufferView' holds only the start of
--   payload A, and copyReadBuffer copies the rest from read 2.  Read 2 ends
--   within hdr C, so for SDU C decodeHeader copies the header out of read 2
--   and the next read before decoding it.
--
--   readBuffered, once per SDU, run by the demuxer thread:
--
--     bufferView ◄── readReadBuffer rbVar  (or refillReadBuffer, if empty)
--       │
--       ├─ decodeHeader ────────► SDUHeader A: decoded from the bufferView's
--       │                         first 8 bytes into strict fields (copied
--       │                         out first if it holds fewer)
--       ▼
--     bufferView'
--       │
--       ├─ copyReadBuffer n ────► payload A: the next n bytes, from the
--       │  (n = mhLength)         bufferView and, once it is empty, from
--       │                         new reads, copied into a buffer of its
--       │                         own, exactly n bytes
--       ▼
--     bufferView'' ── writeReadBuffer ──► rbVar  (once per SDU)
--       │
--       ▼
--     SDU { header A, payload A } ──► demuxer ──► mini-protocol's ingress queue
-- @
--
socketAsBearer
  :: Mx.SDUSize
  -> Int
  -> Maybe (Mx.ReadBuffer IO)
  -> DiffTime -- ^ SDU timeout
  -> DiffTime -- ^ egress poll interval
  -> Socket.Socket
  -> Bearer IO
socketAsBearer sduSize batchSize readBuffer_m sduTimeout egressInterval sd =
      Mx.Bearer {
        Mx.read           = readSocket,
        Mx.write          = writeSocket,
        Mx.writeMany      = writeSocketMany,
        Mx.sduSize        = sduSize,
        Mx.batchSize      = batchSize,
        Mx.name           = "socket-bearer",
        Mx.egressInterval,
        Mx.awaitWritable  = awaitWritableSocket
      }
    where
      -- Wait for POLLOUT: some room in the send buffer; with TCP_NOTSENT_LOWAT,
      -- unsent bytes below half the mark, the kernel's hysteresis, where the
      -- write itself blocks at the mark. Not room for a whole batch, so the
      -- write can still block. A socket not writable within one sduTimeout,
      -- whatever the batch, fails the bearer with 'SDUWriteTimeout': a peer
      -- must drain about half a mark per timeout or lose the connection; the
      -- write itself has one timeout per SDU. A no-op on Windows.
      awaitWritableSocket :: Tracer IO Mx.BearerTrace -> Mx.TimeoutFn IO -> IO ()
#if defined(mingw32_HOST_OS)
      awaitWritableSocket _ _ = return ()
#else
      awaitWritableSocket tracer timeout = do
          -- NOTE: On Windows, threadWaitWrite has several problems:
          -- * Correctness: threadWaitWrite passes @isSock = 0@ to @fdReady@
          --   even for sockets, causing @fdReady@ to take the wrong code path.
          -- * Efficiency: each call occupies an OS thread blocked in a
          --   foreign call.
          -- * Cancellation: cancelling the bearer does not interrupt the
          --   blocking foreign call, potentially leaving an OS thread blocked
          --   indefinitely.
          r <- timeout sduTimeout $ Socket.withFdSocket sd $ \fd -> threadWaitWrite (Fd fd)
          case r of
               Nothing -> do
                 traceWith tracer Mx.TraceSDUWriteTimeoutException
                 throwIO Mx.SDUWriteTimeout
               Just () -> return ()
#endif

      readSocket :: Tracer IO BearerTrace -> Mx.TimeoutFn IO -> IO (Mx.SDU, Time)
      readSocket tracer timeout =
          case readBuffer_m of
            Nothing         -> readUnbuffered
            Just readBuffer -> readBuffered readBuffer
        where
          --
          -- Buffered implementation
          --

          -- The read buffer holds the bytes read from the socket and not yet
          -- taken (see 'Mx.ReadBuffer').  Each SDU's header is decoded from
          -- it and its payload is copied out of it into a byte array of its
          -- own, so a queued SDU keeps no other SDU's bytes alive through the
          -- read buffer.  Its byte array is pinned, though: GHC places pinned
          -- arrays smaller than about 3.2 KB together in 4 KB blocks, and
          -- frees a block only once all of its arrays are dead, so a queued
          -- SDU can still keep alive the block its array shares with other
          -- allocations.  A larger payload gets blocks of its own: a full
          -- 12,288-byte payload takes four 4 KB blocks.
          readBuffered :: Mx.ReadBuffer IO -> IO (Mx.SDU, Time)
          readBuffered readBuffer = do
              traceWith tracer Mx.TraceRecvHeaderStart
              -- The only 'readReadBuffer' per SDU
              cachedView <- readReadBuffer readBuffer
              bufferView <- if BS.null cachedView
                            then refillReadBuffer WaitingOnNextHeader (fromIntegral Mx.msHeaderLength)
                            else return cachedView
              if BS.length bufferView < fromIntegral Mx.msHeaderLength
                then withSDUTimeout $ decodeHeader bufferView >>= readPayload
                else do
                  -- The whole header is buffered, so decoding it does not
                  -- block.  When the whole payload is buffered too, copying
                  -- it does not block either, and the SDU is read without
                  -- the SDU timeout, which bounds only the wait for the
                  -- socket.
                  decoded@(header, bufferView') <- decodeHeader bufferView
                  case header of
                    Left e -> throwIO e
                    Right Mx.SDUHeader { Mx.mhLength }
                      | BS.length bufferView' >= fromIntegral mhLength
                      -> readPayload decoded
                    Right _
                      -> withSDUTimeout (readPayload decoded)

            where
              -- Copy the payload of the SDU whose header was decoded, and
              -- store what is left of the read in 'Mx.rbVar'.
              readPayload :: (Either Mx.Error Mx.SDUHeader, BS.ByteString)
                          -> IO (Mx.SDU, Time)
              readPayload (header, bufferView') =
                case header of
                  Left  e ->  throwIO e
                  Right msHeader -> do
                    traceWith tracer $ Mx.TraceRecvHeaderEnd msHeader
                    (!blob, bufferView'') <-
                      copyReadBuffer
                        (fromIntegral $ Mx.mhLength msHeader)
                        bufferView'
                    -- The only 'writeReadBuffer' per SDU.
                    writeReadBuffer readBuffer bufferView''

                    !ts <- getMonotonicTime
                    let !sdu' = Mx.SDU { Mx.msHeader,
                                         Mx.msBlob = BL.fromStrict blob }
                    traceWith tracer (Mx.TraceRecvDeltaQObservation msHeader ts)
                    return (sdu', ts)

              -- Decode the next SDU header.  When the view of the read buffer
              -- holds all of it, 'Mx.decodeSDUHeaderStrict' decodes it directly
              -- from the view. The header is evaluated here, before the view
              -- moves on, and every field of 'Mx.SDUHeader' is strict,
              -- so the header keeps no reference to the view.  A header split
              -- across two reads is copied out first.  Returns the view of the
              -- bytes after the header.
              decodeHeader :: BS.ByteString
                           -- ^ a view/slice of `Mx.ReadBuffer`
                           -> IO (Either Mx.Error Mx.SDUHeader, BS.ByteString)
              decodeHeader bufferView = do
                let headerLength = fromIntegral Mx.msHeaderLength
                if BS.length bufferView >= headerLength
                  then do
                    traceWith tracer $ Mx.TraceRecvStart headerLength
                    let !header =
                          case Mx.decodeSDUHeaderStrict bufferView of
                            Right !hdr -> Right hdr
                            Left e     -> Left e
                    traceWith tracer $ Mx.TraceRecvEnd headerLength
                    -- BSU.unsafeDrop is safe, bufferView must have at
                    -- least headerLength bytes.
                    return (header, BSU.unsafeDrop headerLength bufferView)
                  else do
                    (hbuf, bufferView') <- copyReadBuffer headerLength bufferView
                    return (Mx.decodeSDUHeaderStrict hbuf, bufferView')

              -- Copy the next @n@ bytes out of the read buffer into a new
              -- buffer of exactly @n@ bytes, refilling the read buffer from the
              -- socket whenever it runs empty.  This is the only copy a
              -- received byte makes: on POSIX the read buffer is a view of
              -- 'Mx.rbBuf', which the kernel writes into.  The bytes must be
              -- copied, never sliced, and the empty view must not be read after
              -- 'refillReadBuffer' (see "Why the view of 'Mx.rbBuf' is safe" at
              -- 'refillReadBuffer').
              --
              -- It takes the view the read buffer holds, and returns the view
              -- of the bytes after the ones it copied.
              copyReadBuffer :: Int
                             -- ^ number of bytes to copy
                             -> BS.ByteString
                             -- ^ buffered bytes, a slice/view of `ReadBuffer`
                             -> IO (BS.ByteString, BS.ByteString)
              copyReadBuffer n = \bufferView -> do
                  fp <- BSI.mallocByteString n
                  bufferView' <- go 0 fp bufferView
                  let !bytes = BSI.fromForeignPtr fp 0 n
                  return (bytes, bufferView')
                where
                  go :: Int -> ForeignPtr Word8 -> BS.ByteString -> IO BS.ByteString
                  go !offset _  bufferView | offset >= n
                                           = return bufferView
                  go !offset fp bufferView = do
                    let remaining = n - offset
                    traceWith tracer $ Mx.TraceRecvStart remaining
                    if BS.null bufferView
                      then do
                        bufferView' <- refillReadBuffer WaitingWithinSDU remaining
                        go offset fp bufferView'
                      else do
                        let !c = remaining `min` BS.length bufferView
                        -- `unsafeUseAsCString` is safe, since we are just
                        -- copying the contents to `fp` at `offset`
                        BSU.unsafeUseAsCString bufferView $ \src ->
                          withForeignPtr fp $ \dst ->
                            copyBytes (dst `plusPtr` offset) (castPtr src) c
                        traceWith tracer $ Mx.TraceRecvEnd c
                        -- `unsafeDrop` is safe since `c <= BS.length bufferView`
                        go (offset + c) fp (BSU.unsafeDrop c bufferView)

              -- Read at most 'Mx.rbSize' bytes from the socket into the read
              -- buffer, which must be empty.  When not waiting on the next
              -- header, don't let the kernel wake us up until there are at
              -- least @atLeast@ bytes of data.
              --
              -- Why the view of 'Mx.rbBuf' is safe
              --
              -- On POSIX, 'refillReadBuffer' reads into 'Mx.rbBuf' and returns
              -- a 'BS.ByteString' made by 'BSU.unsafePackCStringLen', with no
              -- copy: a view of memory which the next 'refillReadBuffer'
              -- overwrites.  What is left of the view at the end of an SDU is
              -- stored in 'Mx.rbVar' (as the single chunk of a lazy
              -- 'BL.ByteString').  A 'BS.ByteString' is meant to be immutable,
              -- so a view whose bytes change under it breaks referential
              -- transparency.  No one can see them change, because:
              --
              -- * the view never leaves this bearer: it, and the slices of it
              --   ('BSU.unsafeDrop') which 'decodeHeader' and 'copyReadBuffer'
              --   pass on and 'readBuffered' leaves in 'Mx.rbVar', are kept
              --   nowhere else.  No code outside @network-mux@ can read
              --   'Mx.rbVar': "Network.Mux.ReadBuffer" is a hidden module, and
              --   the exposed modules export 'Mx.ReadBuffer' without its
              --   fields.  What the bearer returns holds no reference to
              --   the view: an SDU's payload is copied out of it with
              --   'copyBytes' into a buffer of its own, and its header is
              --   decoded into strict fields before the view moves on
              --   ('decodeHeader'), or copied out first when it is split across
              --   two reads.
              --
              -- * 'refillReadBuffer' overwrites 'Mx.rbBuf' only once the view
              --   is empty: both its callers call it only when the view they
              --   hold is empty, that is when every byte of the previous read
              --   has been copied out or decoded.  'Mx.rbBuf' still holds those
              --   bytes, but the only view left of them has no bytes, so the
              --   overwrite changes nothing anyone can read.  The earlier,
              --   non-empty views are not read again: each step continues with
              --   the view the previous one returned.  'Mx.rbVar' is written
              --   only at the end of an SDU ('readBuffered'), so within an SDU
              --   it may hold a view of bytes a 'refillReadBuffer' has since
              --   overwritten, but it is not read before 'readBuffered'
              --   replaces it with the current view.  So no byte of 'Mx.rbBuf'
              --   is read after it was overwritten.
              --
              -- * a read aborted by an exception within an SDU leaves
              --   'Mx.rbVar' as it was at the start of the SDU, possibly a view
              --   of bytes overwritten since.  The bearer must not be read
              --   again then, which the mux ensures: an exception from
              --   'Mx.read' ends the demuxer.  The stream would be out of sync
              --   anyway, as part of an SDU was taken.
              --
              -- * a bearer is read by one thread, the demuxer, so no other
              --   thread holds a view across a 'refillReadBuffer'.  Each copy
              --   out of the view runs in 'IO', in order, before the next
              --   'refillReadBuffer'.
              --
              -- * 'Mx.rbBuf' outlives the view: it lives for the scope of
              --   'Network.Mux.Bearer.withReadBufferIO', which runs the bearer.
              --
              -- Taking a slice of the view (e.g. 'BS.take') instead of copying
              -- it, calling 'refillReadBuffer' while the view holds bytes,
              -- reading the bearer from two threads, or reading it again after
              -- an exception aborted a read would break this.
              --
              -- The view saves a copy of every byte read: each byte is copied
              -- once, from 'Mx.rbBuf' to the buffer of the SDU it belongs to.
              refillReadBuffer :: Waiting
                               -> Int
                               -> IO BS.ByteString
                               -- ^ a slice/view of `Mx.ReadBuffer`
#if !defined(mingw32_HOST_OS)
              refillReadBuffer waiting atLeast = do
                  let Mx.ReadBuffer { Mx.rbBuf, Mx.rbSize } = readBuffer
                  when (waiting == WaitingWithinSDU) $
                    Socket.setSocketOption sd Socket.RecvLowWater atLeast
                  len <- Socket.recvBuf sd rbBuf rbSize
                           `catch` Mx.handleIOException "recv errored"
                  when (waiting == WaitingWithinSDU) $
                    Socket.setSocketOption sd Socket.RecvLowWater 1
                  traceWith tracer $ Mx.TraceRecvRaw len
                  if len > 0
                     then do
                       -- `unsafePackCStringLen` creates a slice/view of the
                       -- `rbBuf` without a copy, e.g. it is `ByteString`
                       -- over the original memory without a finaliser. See "Why
                       -- the view of 'Mx.rbBuf' is safe" above.
                       BSU.unsafePackCStringLen (castPtr rbBuf, len)
                     else bearerClosed waiting
#else
              refillReadBuffer waiting _l = do
                  buf <- Win32.Async.recv sd (Mx.rbSize readBuffer)
                           `catch` Mx.handleIOException "recv errored"
                  if BL.null buf
                     then bearerClosed waiting
                     else return $! BL.toStrict buf
#endif

          --
          -- Unbuffered implementation
          --

          readUnbuffered :: IO (Mx.SDU, Time)
          readUnbuffered = do
              traceWith tracer Mx.TraceRecvHeaderStart
              h0 <- recvAtMost WaitingOnNextHeader Mx.msHeaderLength
              withSDUTimeout (recvRem h0)

          recvRem :: BL.ByteString -> IO (Mx.SDU, Time)
          recvRem !h0 = do
              hbuf <- recvLen' (Mx.msHeaderLength - BL.length h0) [h0]
              case Mx.decodeSDUHeaderLazy hbuf of
                   Left  e ->  throwIO e
                   Right sduHeader -> do
                       traceWith tracer $ Mx.TraceRecvHeaderEnd sduHeader
                       !blob <- recvLen' (fromIntegral $ Mx.mhLength sduHeader) []

                       !ts <- getMonotonicTime
                       let !sdu = Mx.SDU { Mx.msHeader = sduHeader,
                                           Mx.msBlob   = blob }
                       traceWith tracer (Mx.TraceRecvDeltaQObservation sduHeader ts)
                       return (sdu, ts)

          recvLen' ::  Int64 -> [BL.ByteString] -> IO BL.ByteString
          recvLen' 0 bufs = return $ BL.concat $ reverse bufs
          recvLen' l bufs = do
              buf <- recvAtMost WaitingWithinSDU l
              recvLen' (l - BL.length buf) (buf : bufs)

          -- No read buffer available; read directly from the socket, at most
          -- @l@ bytes, into a buffer of the read's own.
          recvAtMost :: Waiting -> Int64 -> IO BL.ByteString
          recvAtMost waiting l = do
              traceWith tracer $ Mx.TraceRecvStart $ fromIntegral l
              buf <- recvFromSocket waiting l
              traceWith tracer $ Mx.TraceRecvEnd $ fromIntegral $ BL.length buf
              return buf

          recvFromSocket :: Waiting -> Int64 -> IO BL.ByteString
          recvFromSocket waiting l = do
#if defined(mingw32_HOST_OS)
              buf <- Win32.Async.recv sd (fromIntegral l)
#else
              buf <- Socket.recv sd l
#endif
                        `catch` Mx.handleIOException "recv errored"
              if BL.null buf
                  then bearerClosed waiting
                  else return buf

          --
          -- Common Utils
          --

          bearerClosed :: Waiting -> IO a
          bearerClosed waiting = do
              when (waiting == WaitingOnNextHeader) $
                  {- This may not be an error, but could be an orderly shutdown.
                   - We wait 1 seconds to give the mux protocols time to perform
                   - a clean up and exit.
                   -}
                  threadDelay 1
              throwIO $ Mx.BearerClosed (show sd ++
                  " closed when reading data, waiting on next header " ++
                  show (waiting == WaitingOnNextHeader))

          -- Wait for the first part of the header without any timeout, then
          -- optionally wait at most sduTimeout seconds for the complete SDU.
          withSDUTimeout :: IO (Mx.SDU, Time) -> IO (Mx.SDU, Time)
          withSDUTimeout recvSDU = do
              r_m <- timeout sduTimeout recvSDU
              case r_m of
                    Nothing -> do
                        traceWith tracer Mx.TraceSDUReadTimeoutException
                        throwIO Mx.SDUReadTimeout
                    Just r -> return r



      writeSocket :: Tracer IO BearerTrace -> Mx.TimeoutFn IO -> Mx.SDU -> IO Time
      writeSocket tracer timeout sdu = do
          ts <- getMonotonicTime
          let ts32 = Mx.timestampMicrosecondsLow32Bits ts
              sdu' = Mx.setTimestamp sdu (Mx.RemoteClockModel ts32)
              buf  = Mx.encodeSDU sdu'
          traceWith tracer $ Mx.TraceSendStart (Mx.msHeader sdu')
          r <- timeout sduTimeout $
#if defined(mingw32_HOST_OS)
              Win32.Async.sendAll sd buf
#else
              Socket.sendAll sd buf
#endif
              `catch` Mx.handleIOException "sendAll errored"
          case r of
               Nothing -> do
                    traceWith tracer Mx.TraceSDUWriteTimeoutException
                    throwIO Mx.SDUWriteTimeout
               Just _ -> do
                   traceWith tracer Mx.TraceSendEnd
#if defined(linux_HOST_OS) && defined(MUX_TRACE_TCPINFO)
                   -- If it was possible to detect if the TraceTCPInfo was
                   -- enable we wouldn't have to hide the getSockOpt
                   -- syscall in this ifdef. Instead we would only call it if
                   -- we knew that the information would be traced.
                   tcpi <- Socket.getSockOpt sd TCPInfoSocketOption
                   traceWith tracer $ Mx.TraceTCPInfo tcpi (Mx.mhLength $ Mx.msHeader sdu)
#endif
                   return ts

      writeSocketMany :: Tracer IO BearerTrace -> Mx.TimeoutFn IO -> [Mx.SDU] -> IO Time
#if defined(mingw32_HOST_OS)
      writeSocketMany tracer timeout sdus = do
        ts <- getMonotonicTime
        mapM_ (writeSocket tracer timeout) sdus
        return ts
#else
      writeSocketMany tracer timeout sdus = do
          ts <- getMonotonicTime
          let ts32 = Mx.timestampMicrosecondsLow32Bits ts
              buf  = map (Mx.encodeSDU .
                           (\sdu -> Mx.setTimestamp sdu (Mx.RemoteClockModel ts32))) sdus
          r <- timeout (fromIntegral (length sdus) * sduTimeout) $
              Socket.sendMany sd (concatMap BL.toChunks buf)
              `catch` Mx.handleIOException "sendAll errored"
          case r of
               Nothing -> do
                   traceWith tracer Mx.TraceSDUWriteTimeoutException
                   throwIO Mx.SDUWriteTimeout
               Just _ -> do
                   traceWith tracer Mx.TraceSendEnd
#if defined(linux_HOST_OS) && defined(MUX_TRACE_TCPINFO)
                   -- If it was possible to detect if the TraceTCPInfo was
                   -- enable we wouldn't have to hide the getSockOpt
                   -- syscall in this ifdef. Instead we would only call it if
                   -- we knew that the information would be traced.
                   tcpi <- Socket.getSockOpt sd TCPInfoSocketOption
                   traceWith tracer $ Mx.TraceTCPInfo tcpi (sum $ map (Mx.mhLength . Mx.msHeader) sdus)
#endif
                   return ts
#endif
