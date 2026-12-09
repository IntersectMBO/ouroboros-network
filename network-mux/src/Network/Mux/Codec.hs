{-# LANGUAGE NamedFieldPuns #-}

module Network.Mux.Codec where

import Data.Bits
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Bld
import Data.ByteString.Builder.Extra qualified as Bld
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BSU
import Data.Word

import Network.Mux.Trace
import Network.Mux.Types


-- | Encode an 'SDU' as a lazy 'BL.ByteString'.
--
-- The first 'msHeaderLength' bytes encode the 'SDUHeader'.
--
-- >  0                   1                   2                   3
-- >  0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1
-- > +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
-- > |                        transmission time                      |
-- > +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
-- > |d|    mini-protocol number     |             length            |
-- > +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
--
-- All fields are in big endian byte order.
--
-- * transmission time: time when the SDU was sent
-- * @d@: mini-protocol direction (`MiniProtocolDir`):
--
--     * 0 - initiator direction
--     * 1 - responder direction
--
-- * mini-protocol number (`MiniProtocolNum`)
-- * length: length of the payload
--
encodeSDU :: SDU -> BL.ByteString
encodeSDU sdu =
    Bld.toLazyByteStringWith
      (Bld.untrimmedStrategy hdrLength hdrLength)
      (msBlob sdu) hdr
  where
    hdrLength = fromIntegral msHeaderLength

    hdr = Bld.word32BE (unRemoteClockModel (msTimestamp sdu))
       <> Bld.word16BE (putNumAndMode (msNum sdu) (msDir sdu))
       <> Bld.word16BE (fromIntegral (BL.length (msBlob sdu)))

    putNumAndMode :: MiniProtocolNum -> MiniProtocolDir -> Word16
    putNumAndMode (MiniProtocolNum n) InitiatorDir = n
    putNumAndMode (MiniProtocolNum n) ResponderDir = n .|. 0x8000


-- | Decode the first 'msHeaderLength' bytes of a lazy 'BL.ByteString'.
-- The header may span chunks. The payload is left unevaluated.
--
decodeSDUHeaderLazy :: BL.ByteString -> Either Error SDUHeader
decodeSDUHeaderLazy = decodeSDUHeaderStrict . BL.toStrict . BL.take msHeaderLength


-- | Decode an SDU header from the first 'msHeaderLength' bytes of a strict
-- 'BS.ByteString'. Once evaluated, the 'SDUHeader' keeps no reference
-- to the input because all its fields are strict.
--
decodeSDUHeaderStrict :: BS.ByteString -> Either Error SDUHeader
{-# INLINE decodeSDUHeaderStrict #-}
decodeSDUHeaderStrict hdr
    | BS.length hdr < fromIntegral msHeaderLength
    = Left $ SDUDecodeError "not enough bytes"
    | mhLength > 0
    = Right SDUHeader {
          mhTimestamp,
          mhNum,
          mhDir,
          mhLength
        }
    | otherwise
    = Left $ SDUDecodeError "short SDU"
  where
    -- 'BSU.unsafeIndex' is safe: 'hdr' holds at least 'msHeaderLength'
    -- bytes, which is checked before any field is used.
    byte :: Int -> Word32
    byte i = fromIntegral $ BSU.unsafeIndex hdr i

    mhTimestamp = RemoteClockModel $
                      byte 0 `shiftL` 24
                  .|. byte 1 `shiftL` 16
                  .|. byte 2 `shiftL`  8
                  .|. byte 3
    a           = fromIntegral $ byte 4 `shiftL` 8 .|. byte 5 :: Word16
    mhLength    = fromIntegral $ byte 6 `shiftL` 8 .|. byte 7
    mhNum       = MiniProtocolNum $ a .&. 0x7fff
    mhDir       = if a .&. 0x8000 == 0 then InitiatorDir
                                       else ResponderDir
