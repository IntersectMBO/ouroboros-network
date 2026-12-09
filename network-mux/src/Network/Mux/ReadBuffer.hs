{-# LANGUAGE NamedFieldPuns #-}

-- | The read buffer of a mux bearer.
--
-- This module is hidden: "Network.Mux.Types" and "Network.Mux" export
-- 'ReadBuffer' without its constructor and fields, so no code outside
-- @network-mux@ can read the bytes it holds (see 'rbVar').
--
module Network.Mux.ReadBuffer
  ( ReadBuffer (..)
  , readReadBuffer
  , writeReadBuffer
  ) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Word (Word8)
import Foreign.Ptr (Ptr)

import Control.Concurrent.Class.MonadSTM.Strict


-- | ReadBuffer for Mux Bearers
--
-- This is used to read more data than whats currently needed in one syscall.
-- Any extra data read is kept in it until the next read request.
--
-- 'Network.Mux.Bearer.withReadBufferIO' allocates one for the scope of its
-- callback.  Give each bearer its own, and do not use the bearer once the
-- callback has returned.
--
-- A bearer copies each SDU's payload out of the read buffer into a byte
-- array of its own, so a queued SDU keeps no other SDU's bytes alive
-- through the read buffer.  Its byte array is pinned, though: GHC places
-- pinned arrays smaller than about 3.2 KB together in 4 KB blocks, and frees
-- a block only once all of its arrays are dead, so a queued SDU can still
-- keep alive the block its array shares with other allocations.  A larger
-- payload gets blocks of its own: a full 12,288-byte payload takes four 4 KB
-- blocks.
data ReadBuffer m = ReadBuffer {
  -- | The bytes read and not yet taken.  The socket bearer keeps here a view
  -- of 'rbBuf' (except on Windows), made with no copy by
  -- 'Data.ByteString.Unsafe.unsafePackCStringLen', whose bytes change when
  -- the next read into 'rbBuf' overwrites them.  It is safe only because the
  -- view never leaves the bearer, which copies an SDU's payload out of it,
  -- decodes the SDU's header from it into strict fields, and reads into
  -- 'rbBuf' again only once the view is empty; see "Why the view of
  -- 'Mx.rbBuf' is safe" in "Network.Mux.Bearer.Socket".  Nothing else may
  -- read or write this variable, which is why this module is hidden.  Use
  -- 'readReadBuffer' and 'writeReadBuffer'.
    rbVar  :: StrictTVar m BL.ByteString
  -- | Buffer, used by the kernel to write the received data into.
  , rbBuf  :: Ptr Word8
  -- | Size of `rbBuf`.
  , rbSize :: Int
  }


-- | The bytes read and not yet taken.  'rbVar' holds them as a lazy
-- 'BL.ByteString' of at most one chunk, so they are read as that chunk, with
-- no copy.
--
readReadBuffer :: ReadBuffer IO -> IO BS.ByteString
{-# INLINE readReadBuffer #-}
readReadBuffer ReadBuffer { rbVar } =
  BL.toStrict <$> readTVarIO rbVar

-- | Store the bytes read and not yet taken in 'rbVar', as a lazy
-- 'BL.ByteString' of at most one chunk, with no copy.  It is an STM
-- transaction, so 'Network.Mux.Bearer.Socket.socketAsBearer' passes the
-- bytes along its read path instead, and stores them only once per SDU, at
-- its end.
--
writeReadBuffer :: ReadBuffer IO -> BS.ByteString -> IO ()
{-# INLINE writeReadBuffer #-}
writeReadBuffer ReadBuffer { rbVar } bytes =
  atomically $ writeTVar rbVar (BL.fromStrict bytes)
