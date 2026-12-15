{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE PolyKinds           #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Build a progress codec over CBOR: a 'Codec' given the 'ElementReporter'
-- its decoder reports each complete element to.
--
-- A cborg decoder runs in 'Control.Monad.ST.ST', so it cannot report an
-- element while it decodes. A 'ProgressDecoder' therefore decodes a message in
-- decoding steps: each decoding step is one cborg decoder, started on the
-- trailing bytes the previous one left over, and a decoding step that decodes
-- an element reports its span once it is decoded. The decoder tracks each
-- decoding step's offset from the message start, so a reported span is the
-- element's bytes within the message.
--
-- > decodeBatch :: MonadST m => ProgressDecoder m [Word]
-- > decodeBatch = do
-- >     count <- liftDecoder Silent CBOR.decodeListLen
-- >     replicateM count (liftDecoder Emit CBOR.decodeWord)
--
-- The receive scope sees an element before its decoder continues, so it can
-- act on the element before the rest of the message arrives. A failure to
-- accept the element fails the receive.
--
-- Rationale: @docs/progress-driver.md#adapter-and-codec@.
module Ouroboros.Network.Driver.Progress.CBOR
  ( mkProgressCodecCborLazyBS
  , ProgressDecoder
  , Emit (..)
  , liftDecoder
  ) where

import Codec.CBOR.Decoding qualified as CBOR
import Codec.CBOR.Encoding qualified as CBOR
import Codec.CBOR.Read qualified as CBOR
import Codec.CBOR.Write qualified as CBOR
import Control.Monad (ap, (>=>))
import Control.Monad.Class.MonadST (MonadST (..))
import Data.ByteString.Lazy qualified as BL

import Network.TypedProtocol.Codec (Codec, CodecF (Codec), DecodeStep (..),
           SomeMessage)
import Network.TypedProtocol.Codec.CBOR (convertCborDecoderLBS)
import Network.TypedProtocol.Core

import Ouroboros.Network.Driver.Progress (ByteSpan (..), ElementReporter,
           reportElement)

-- | Construct a 'Codec' which reports to the given 'ElementReporter' from a
-- CBOR encoder and a 'ProgressDecoder', as
-- 'Network.TypedProtocol.Codec.CBOR.mkCodecCborLazyBS' constructs a 'Codec'.
mkProgressCodecCborLazyBS
  :: forall ps m. MonadST m
  => (forall (st :: ps) (st' :: ps).
             StateTokenI st
          => ActiveState st
          => Message ps st st' -> CBOR.Encoding)
  -- ^ cbor encoder
  -> (forall (st :: ps).
             ActiveState st
          => StateToken st
          -> ProgressDecoder m (SomeMessage st))
  -- ^ cbor decoder
  -> ElementReporter m
  -> Codec ps CBOR.DeserialiseFailure m BL.ByteString
mkProgressCodecCborLazyBS encodeMsg decodeMsg reporter =
    Codec (CBOR.toLazyByteString . encodeMsg)
          (\tok -> runProgressDecoder (decodeMsg tok) reporter 0 Nothing
                     (\msg _ trailing -> pure (DecodeDone msg trailing)))

-- | A message decoder made of cborg decoding steps, each started on the
-- trailing bytes the previous one left over: 'liftDecoder' 'Silent' for
-- framing and 'liftDecoder' 'Emit' for each element the receive scope should
-- see. A message decoder must run at least one decoding step.
--
-- Each decoding step is given the rest of the decoder as a continuation. A
-- decoding step that needs more input returns its own 'DecodePartial' straight
-- to the driver, so resuming it on the next chunk costs the same however deeply
-- the decoding step is nested in binds, as it is in @replicateM@ or @mapM@.
newtype ProgressDecoder m a = ProgressDecoder {
    runProgressDecoder
      :: forall r.
         ElementReporter m
      -> Word
      -- ^ Offset of the next decoding step's first byte from the message start.
      -> Maybe BL.ByteString
      -- ^ Trailing bytes the previous decoding step left over.
      -> (   a
          -> Word
          -> Maybe BL.ByteString
          -> m (DecodeStep BL.ByteString CBOR.DeserialiseFailure m r)
         )
      -- ^ The rest of the decoder, given the result, the offset where the
      -- next decoding step starts and the trailing bytes.
      -> m (DecodeStep BL.ByteString CBOR.DeserialiseFailure m r)
  }

instance Functor (ProgressDecoder m) where
    fmap f (ProgressDecoder decoder) =
      ProgressDecoder $ \reporter offset trailing k ->
        decoder reporter offset trailing (k . f)

instance Applicative (ProgressDecoder m) where
    pure a = ProgressDecoder $ \_ offset trailing k -> k a offset trailing
    (<*>)  = ap

instance Monad (ProgressDecoder m) where
    ProgressDecoder decoder >>= f =
      ProgressDecoder $ \reporter offset trailing k ->
        decoder reporter offset trailing $ \a offset' trailing' ->
          case f a of
            ProgressDecoder decoder' ->
              decoder' reporter offset' trailing' k

-- | Fail the message at the offset the decoder has reached.
instance Applicative m => MonadFail (ProgressDecoder m) where
    fail msg = ProgressDecoder $ \_ offset _ _ ->
      pure (DecodeFail (CBOR.DeserialiseFailure (fromIntegral offset) msg))

-- | Whether a decoding step decodes an element and emits its 'ByteSpan'.
data Emit
  = Emit
    -- ^ The decoding step decodes one element and reports its 'ByteSpan' to
    -- the receive scope. Its decoder must consume at least one byte.
  | Silent
    -- ^ The decoding step decodes framing, such as an envelope or a list
    -- length, and reports nothing.

-- | Run a cborg decoder as one decoding step, on the trailing bytes the
-- previous decoding step left over. Its byte offsets count from its own first
-- byte, so its span is rebased onto the message start.
liftDecoder :: forall m a. MonadST m
            => Emit
            -- ^ Whether the decoding step decodes an element whose span is
            -- reported.
            -> (forall s. CBOR.Decoder s a)
            -> ProgressDecoder m a
liftDecoder report decoder = ProgressDecoder $ \reporter offset trailing k ->
        convertCborDecoderLBS (CBOR.decodeWithByteSpan decoder) stToIO
    >>= supplyTrailing trailing
    >>= continue reporter offset k
  where
    -- Start a decoding step on the trailing bytes the previous one left over,
    -- if any. A decoding step that finished without input keeps them as its
    -- own trailing bytes.
    supplyTrailing
      :: forall failure x.
         Maybe BL.ByteString
      -> DecodeStep BL.ByteString failure m x
      -> m (DecodeStep BL.ByteString failure m x)
    supplyTrailing Nothing         decode                     = pure decode
    supplyTrailing (Just trailing) (DecodePartial k)          = k (Just trailing)
    supplyTrailing trailing        (DecodeDone a Nothing)     = pure (DecodeDone a trailing)
    supplyTrailing (Just trailing) (DecodeDone a (Just rest)) = pure (DecodeDone a (Just (rest <> trailing)))
    supplyTrailing _               decode@DecodeFail {}       = pure decode

    -- Follow the decoding step until it is done, then report its span and run
    -- the rest of the decoder on the trailing bytes it left over.
    continue
      :: forall r.
         ElementReporter m
      -> Word
      -- ^ Offset of the decoding step's first byte from the message start.
      -> (a -> Word -> Maybe BL.ByteString
            -> m (DecodeStep BL.ByteString CBOR.DeserialiseFailure m r))
      -- ^ The rest of the decoder.
      -> DecodeStep BL.ByteString CBOR.DeserialiseFailure m
           (a, CBOR.ByteOffset, CBOR.ByteOffset)
      -> m (DecodeStep BL.ByteString CBOR.DeserialiseFailure m r)
    continue reporter offset k (DecodePartial f) =
      pure (DecodePartial (f >=> continue reporter offset k))
    continue _ _ _ (DecodeFail failure) =
      pure (DecodeFail failure)
    continue reporter offset k (DecodeDone (a, start, end) rest) = do
      let byteSpan = ByteSpan (offset + fromIntegral start)
                              (offset + fromIntegral end)
      case report of
        Emit   -> reportElement reporter byteSpan
        Silent -> pure ()
      k a (spanEnd byteSpan) rest
