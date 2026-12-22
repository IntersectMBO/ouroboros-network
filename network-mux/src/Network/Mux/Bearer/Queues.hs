{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.Mux.Bearer.Queues
  ( QueueChannel (..)
  , queueChannelAsBearer
  ) where

import Data.ByteString.Lazy qualified as BL

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Tracer

import Network.Mux.Codec qualified as Mx
import Network.Mux.Time as Mx
import Network.Mux.Timeout qualified as Mx
import Network.Mux.Trace qualified as Mx
import Network.Mux.Types (Bearer)
import Network.Mux.Types qualified as Mx

data QueueChannel m = QueueChannel {
    readQueue  :: StrictTBQueue m BL.ByteString,
    writeQueue :: StrictTBQueue m BL.ByteString
  }


queueChannelAsBearer
  :: forall m.
     ( MonadSTM   m
     , MonadMonotonicTime m
     , MonadThrow m
     )
  => Mx.SDUSize
  -> QueueChannel m
  -> Bearer m
queueChannelAsBearer sduSize QueueChannel { writeQueue, readQueue } = do
      Mx.Bearer {
        Mx.read           = readMux,
        Mx.write          = writeMux,
        Mx.writeMany      = writeMuxMany,
        Mx.sduSize        = sduSize,
        Mx.batchSize      = 2 * fromIntegral (Mx.getSDUSize sduSize),
        Mx.name           = "queue-channel",
        Mx.egressInterval = 0,
        Mx.awaitWritable  = \_ _ -> atomically $ isFullTBQueue writeQueue >>= check . not
      }
    where
      readMux :: Tracer m Mx.BearerTrace -> Mx.TimeoutFn m -> m (Mx.SDU, Time)
      readMux tracer _ = do
          traceWith tracer Mx.TraceRecvHeaderStart
          buf <- atomically $ readTBQueue readQueue
          let (hbuf, payload) = BL.splitAt Mx.msHeaderLength buf
          case Mx.decodeSDUHeaderLazy hbuf of
              Left e -> throwIO e
              Right sduHeader -> do
                  traceWith tracer $ Mx.TraceRecvHeaderEnd sduHeader
                  ts <- getMonotonicTime
                  traceWith tracer $ Mx.TraceRecvDeltaQObservation sduHeader ts
                  return (Mx.SDU { Mx.msHeader = sduHeader,
                                   Mx.msBlob   = payload }
                         , ts
                         )

      writeMux :: Tracer m Mx.BearerTrace -> Mx.TimeoutFn m -> Mx.SDU -> m Time
      writeMux tracer _ sdu = do
          ts <- getMonotonicTime
          let ts32 = Mx.timestampMicrosecondsLow32Bits ts
              sdu' = Mx.setTimestamp sdu (Mx.RemoteClockModel ts32)
              buf  = Mx.encodeSDU sdu'
          traceWith tracer $ Mx.TraceSendStart (Mx.msHeader sdu')
          atomically $ writeTBQueue writeQueue buf
          traceWith tracer Mx.TraceSendEnd
          return ts

      writeMuxMany :: Tracer m Mx.BearerTrace -> Mx.TimeoutFn m -> [Mx.SDU] -> m Time
      writeMuxMany tracer timeoutFn sdus = do
        ts <- getMonotonicTime
        mapM_ (writeMux tracer timeoutFn) sdus
        return ts

