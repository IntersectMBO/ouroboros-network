{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.Mux.Bearer.AttenuatedChannel
  ( AttenuatedChannel (..)
  , Size
  , SuccessOrFailure (..)
  , Attenuation (..)
  , QueueChannel
  , newAttenuatedChannel
  , echoQueueChannel
  , newConnectedAttenuatedChannelPair
  , attenuationChannelAsBearer
    -- * Trace
  , AttenuatedChannelTrace (..)
    -- * Utils
  , resourceVanishedIOError
  ) where

import Prelude hiding (read)

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad (when)
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Tracer (Tracer, traceWith)

import GHC.IO.Exception

import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)

import Network.Mux.Codec
import Network.Mux.Time
import Network.Mux.Timeout
import Network.Mux.Trace
import Network.Mux.Types


-- | Message frames passed through the network.
--
data Message =
      MsgClose
    | MsgBytes BL.ByteString
  deriving Eq


--
-- QueueChannel
--

-- | 'QueueChannel' is the low level bearer used by the simulated snocket.
--
-- Each read / write queues can be closed independently.  Read queue is closed
-- once 'MsgClose' is read from the queue; dually, write queue is closed once
-- 'MsgClose' is written.
--
data QueueChannel m = QueueChannel {
    qcRead  :: StrictTVar m (Maybe (StrictTQueue m Message)),
    qcWrite :: StrictTVar m (Maybe (StrictTQueue m Message))
  }


-- A `QueueChannel` which receives what is written to it.
--
echoQueueChannel :: MonadSTM m => STM m (QueueChannel m)
echoQueueChannel = do
  q <- newTQueue
  v <- newTVar (Just q)
  return QueueChannel {
    qcRead  = v,
    qcWrite = v
  }


--
-- QueueChannel API
--

readQueueChannel :: ( MonadSTM        m
                    , MonadThrow (STM m)
                    )
                 => QueueChannel m -> m Message
readQueueChannel QueueChannel { qcRead } =
    atomically $ do
      a <- readTVar qcRead >>= traverse readTQueue
      case a of
        Nothing           -> throwSTM (resourceVanishedIOError
                                        "AttenuatedChannel.readQueueChannel"
                                         "channel vanished")
        Just msg@MsgClose -> writeTVar qcRead Nothing
                          >> return msg
        Just msg          -> return msg


writeQueueChannel :: MonadSTM m
                  => QueueChannel m -> Message -> m Bool
writeQueueChannel QueueChannel { qcWrite, qcRead } msg =
    atomically $ do
      mq <- readTVar qcWrite
      -- Match SO_LINGER set with 0 interval, by not writing MsgClose
      -- and closing this end without any waiting for any ack. It is
      -- simulating a lost message, so if the receiver does not get the packet,
      -- it will get an error the next time it tries to send a packet, closing
      -- its end.
      case mq of
        Nothing -> do
          writeTVar qcRead Nothing
          return False
        Just q  -> do
          case msg of
            MsgClose -> writeTVar qcWrite Nothing
            _        -> writeTQueue q msg
          return True


newConnectedQueueChannelPair :: ( MonadLabelledSTM m
                                )
                             => STM m ( QueueChannel m
                                      , QueueChannel m )
newConnectedQueueChannelPair = do
    read  <- newTQueue
    write <- newTQueue
    labelTQueue read  "qc-queue-read"
    labelTQueue write "qc-queue-write"
    q  <- QueueChannel <$> newTVar (Just read)
                       <*> newTVar (Just write)
    labelTVar (qcRead q)  "qc-read"
    labelTVar (qcWrite q) "qc-write"
    q' <- QueueChannel <$> newTVar (Just write)
                       <*> newTVar (Just read)
    labelTVar (qcRead q')  "qc-read'"
    labelTVar (qcWrite q') "qc-write'"
    return (q, q')


--
-- AttenuatedChannel
--


-- | An AttenuatedChannel supports:
--
-- - attenuation applied after reading a message from 'QueueChannel';
-- - two-way close handshake with 120s timeout.  Read side is closed as soon as
--   an internal 'MsgClose' is received, write side has to be closed explicitly.
--
data AttenuatedChannel m = AttenuatedChannel {
    acRead  :: m BL.ByteString,
    acWrite :: BL.ByteString -> m (),
    acClose :: m ()
  }



data SuccessOrFailure = Success | Failure IOError

type Size = Int64

-- | Attenuation of a channel.
--
data Attenuation = Attenuation {
    aReadAttenuation  :: Time -> Size -> ( DiffTime,
                                           SuccessOrFailure ),
    aWriteAttenuation :: Maybe Int
  }


-- | Make a 'AttenuatedChannel' from a 'QueueChannel'.
--
newAttenuatedChannel :: forall m.
                        ( MonadDelay      m
                        , MonadTimer      m
                        , MonadThrow      m
                        , MonadThrow (STM m)
                        )
                     => Tracer m AttenuatedChannelTrace
                     -> Attenuation
                     -> QueueChannel m
                     -> STM m (AttenuatedChannel m)
newAttenuatedChannel tr Attenuation { aReadAttenuation,
                                      aWriteAttenuation } qc = do
    writeCounterVar <- newTVar 0
    return AttenuatedChannel { acRead
                             , acWrite = acWrite writeCounterVar
                             , acClose
                             }
  where
    acRead :: m BL.ByteString
    acRead = do
      msg <- readQueueChannel qc
      t <- getMonotonicTime
      case msg of
        -- match the 'Bearer.Snocket' behaviour and throw 'Error'
        -- when null byte is received from the network.
        MsgClose -> do
          case aReadAttenuation t 1 of
            ( d, _       ) -> traceWith tr AttChannRemoteClose
                           >> threadDelay d
                           >> throwIO (BearerClosed "closed when reading data")
        MsgBytes bs ->
          case aReadAttenuation t (BL.length bs) of
            ( d, Success )    -> threadDelay d
                              >> return bs

            ( d, Failure ioe) -> threadDelay d
                              >> throwIO ioe

    acWrite :: StrictTVar m Int
            -> BL.ByteString
            -> m ()
    acWrite writeCounterVar bs = do
      wCount <- atomically $ do
        modifyTVar writeCounterVar succ
        readTVar writeCounterVar
      case aWriteAttenuation of
        Just limit  | wCount >= limit
                   -> throwIO $
                        resourceVanishedIOError
                          "AttenuatedChannel.write"
                          "write limit reached (write attenuation)"
        _          -> return ()

      sent <- writeQueueChannel qc (MsgBytes bs)
      when (not sent) $
        throwIO (resourceVanishedIOError "AttenuatedChannel.write" "")

    -- acClose simulates SO_LINGER TCP option with interval set to 0.
    --
    -- It is assumed that the MsgClose is lost, where in this case
    -- we only close the local end. When the remote end gets
    -- used it will be closed.
    --
    acClose :: m ()
    acClose = do
      -- send 'MsgClose' and close the underlying channel
      sent <- writeQueueChannel qc MsgClose
      traceWith tr (AttChannLocalClose sent)


-- | Create a pair of connected 'AttenuatedChannel's.
--
newConnectedAttenuatedChannelPair
    :: forall m.
       ( MonadDelay       m
       , MonadLabelledSTM m
       , MonadTimer       m
       , MonadThrow       m
       , MonadThrow  (STM m)
       )
    => Tracer m AttenuatedChannelTrace
    -> Tracer m AttenuatedChannelTrace
    -> Attenuation
    -> Attenuation
    -> STM m (AttenuatedChannel m, AttenuatedChannel m)
newConnectedAttenuatedChannelPair tr tr' attenuation attenuation' = do
    (c, c') <- newConnectedQueueChannelPair
    b  <- newAttenuatedChannel tr  attenuation  c
    b' <- newAttenuatedChannel tr' attenuation' c'
    return (b, b')

attenuationChannelAsBearer :: forall m.
                              ( MonadThrow         m
                              , MonadMonotonicTime m
                              )
                           => SDUSize
                           -> DiffTime
                           -> AttenuatedChannel m
                           -> Bearer m
attenuationChannelAsBearer sduSize sduTimeout chan =
    Bearer {
      read           = readMux,
      write          = writeMux,
      writeMany      = writeMuxMany,
      sduSize,
      batchSize      = fromIntegral $ getSDUSize sduSize,
      name           = "attenuation-channel",
      egressInterval = 0,
      awaitWritable  = \_ _ -> return ()
    }
  where
    readMux :: Tracer m BearerTrace -> TimeoutFn m -> m (SDU, Time)
    readMux tracer timeoutFn = do
      traceWith tracer TraceRecvHeaderStart
      mbuf <- timeoutFn sduTimeout $ acRead chan
      case mbuf of
        Nothing -> do
          traceWith tracer TraceSDUReadTimeoutException
          throwIO SDUReadTimeout

        Just buf -> do
          let (hbuf, payload) = BL.splitAt msHeaderLength buf
          case decodeSDUHeaderLazy hbuf of
            Left e -> throwIO e
            Right sduHeader -> do
              traceWith tracer $ TraceRecvHeaderEnd sduHeader
              ts <- getMonotonicTime
              traceWith tracer $ TraceRecvDeltaQObservation sduHeader ts
              return ( SDU { msHeader = sduHeader,
                             msBlob   = payload }
                     , ts
                     )

    writeMux :: Tracer m BearerTrace -> TimeoutFn m -> SDU -> m Time
    writeMux tracer _ sdu = do
      ts <- getMonotonicTime
      let ts32 = timestampMicrosecondsLow32Bits ts
          sdu' = setTimestamp sdu (RemoteClockModel ts32)
          buf  = encodeSDU sdu'
      traceWith tracer $ TraceSendStart (msHeader sdu')
      acWrite chan buf

      traceWith tracer TraceSendEnd
      return ts

    writeMuxMany :: Tracer m BearerTrace -> TimeoutFn m -> [SDU] -> m Time
    writeMuxMany tracer timeoutFn sdus = do
      ts <- getMonotonicTime
      mapM_ (writeMux tracer timeoutFn) sdus
      return ts

--
-- Trace
--

data AttenuatedChannelTrace =
    AttChannLocalClose Bool
  | AttChannRemoteClose
  deriving Show

--
-- Utils
--

resourceVanishedIOError :: String -> String -> IOError
resourceVanishedIOError ioe_location ioe_description = IOError
  { ioe_handle      = Nothing
  , ioe_type        = ResourceVanished
  , ioe_location
  , ioe_description
  , ioe_errno       = Nothing
  , ioe_filename    = Nothing
  }
