{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Ouroboros.Network.KeepAlive
  ( KeepAliveInterval (..)
  , keepAliveClient
  , keepAliveClientWithRtt
  , keepAliveServer
  , TraceKeepAliveClient (..)
  , module Registry
  ) where

import Control.Concurrent.Class.MonadSTM qualified as Lazy
import Control.Concurrent.Class.MonadSTM.Strict
import Control.Exception (assert)
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Tracer (Tracer, traceWith)
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)
import System.Random (StdGen, random)

import Ouroboros.Network.ControlMessage (ControlMessage (..), ControlMessageSTM)
import Ouroboros.Network.DeltaQ
import Ouroboros.Network.KeepAlive.Registry as Registry
import Ouroboros.Network.KeepAlive.Types (KeepAliveClientContext (..),
           KeepAliveRttState (..))
import Ouroboros.Network.Protocol.KeepAlive.Client
import Ouroboros.Network.Protocol.KeepAlive.Server
import Ouroboros.Network.Protocol.KeepAlive.Type


newtype KeepAliveInterval = KeepAliveInterval { keepAliveInterval :: DiffTime }

data TraceKeepAliveClient peer =
    AddSample peer DiffTime PeerGSV

instance Show peer => Show (TraceKeepAliveClient peer) where
    show (AddSample peer rtt gsv) = "AddSample " ++ show peer ++ " sample: " ++ show rtt
        ++ " gsv: " ++ show gsv

keepAliveClient
    :: forall m peer.
       ( MonadTimer m
       , Ord peer
       )
    => Tracer m (TraceKeepAliveClient peer)
    -> StdGen
    -> ControlMessageSTM m
    -> peer
    -> StrictTVar m (M.Map peer PeerGSV)
    -- ^ available from `KeepAliveRegistry`
    -> KeepAliveInterval
    -> KeepAliveClient m ()
keepAliveClient tracer inRng controlMessageSTM peer dqCtx keepAliveInterval =
  keepAliveClientWithSample tracer inRng controlMessageSTM peer dqCtx
    (const (pure ())) keepAliveInterval

-- | KeepAlive client which publishes the latest successful raw RTT and its
-- completion time through a connection-scoped context. It takes its peer and
-- its control message from the context: the control message is the
-- connection's until the registration is retired, and 'Terminate' after.
-- GSV smoothing, tracing and probe cadence retain the behavior of
-- 'keepAliveClient'.
-- Rationale: @docs/keepalive-rtt.md#observation@.
keepAliveClientWithRtt
    :: (MonadTimer m, Ord peer)
    => Tracer m (TraceKeepAliveClient peer)
    -> StdGen
    -> KeepAliveClientContext peer m
    -> KeepAliveInterval
    -> KeepAliveClient m ()
keepAliveClientWithRtt tracer rng context =
  keepAliveClientWithSample
    tracer rng
    (keepAliveCntrlMsgSTM context)
    (keepAlivePeer context)
    (keepAliveGsvContext context)
    (publishKeepAliveRtt context)

-- | Publish a sample. The client calls it only while 'keepAliveCntrlMsgSTM'
-- does not return 'Terminate', hence never after retirement;
-- a retired cell stays retired regardless, so its readers stay empty.
publishKeepAliveRtt :: MonadSTM m
                    => KeepAliveClientContext peer m
                    -> KeepAliveRtt
                    -> STM m ()
publishKeepAliveRtt KeepAliveClientContext { keepAliveRttState } sample = do
  state <- readTVar keepAliveRttState
  case state of
    RttActive _ -> writeTVar keepAliveRttState (RttActive (Just sample))
    RttRetired  -> pure ()

keepAliveClientWithSample
    :: forall m peer.
       (MonadTimer m, Ord peer)
    => Tracer m (TraceKeepAliveClient peer)
    -> StdGen
    -> ControlMessageSTM m
    -> peer
    -> StrictTVar m (M.Map peer PeerGSV)
    -> (KeepAliveRtt -> STM m ())
    -- ^ Publish a sample, in the transaction which updates its GSV.
    -> KeepAliveInterval
    -> KeepAliveClient m ()
keepAliveClientWithSample tracer inRng controlMessageSTM peer dqCtx publish
                          KeepAliveInterval { keepAliveInterval } =
    let (cookie, rng) = random inRng in
    KeepAliveClient $ do
      startTime <- getMonotonicTime
      return $ SendMsgKeepAlive (Cookie cookie) (go rng startTime)
  where
    payloadSize = 2

    decisionSTM :: Lazy.TVar m Bool
                -> STM  m ControlMessage
    decisionSTM delayVar = do
       controlMessage <- controlMessageSTM
       case controlMessage of
            Terminate -> return Terminate

            -- Continue
            _  -> do
              done <- Lazy.readTVar delayVar
              if done
                 then return Continue
                 else retry

    updateGsv :: PeerGSV -> STM m PeerGSV
    updateGsv sample = do
      m <- readTVar dqCtx
      assert (peer `M.member` m) $ do
        let (gsv', m') = M.updateLookupWithKey
                (\_ a -> if sampleTime a == Time 0 -- Ignore the initial dummy value
                            then Just sample
                            else Just $ sample <> a
                ) peer m
        writeTVar dqCtx m'
        return $ fromJust gsv'

    -- A sample counts only until the control message says 'Terminate'.
    go :: StdGen -> Time -> m (KeepAliveClientSt m ())
    go rng startTime = do
      endTime <- getMonotonicTime
      let rtt = diffTime endTime startTime
          sample = fromSample startTime endTime payloadSize
      res <- atomically $ do
        controlMessage <- controlMessageSTM
        case controlMessage of
          Terminate -> pure Nothing
          _         -> do
            publish (KeepAliveRtt rtt endTime)
            Just <$> updateGsv sample
      case res of
        Nothing  ->
          pure (SendMsgDone (pure ()))
        Just gsv -> do
          traceWith tracer $ AddSample peer rtt gsv
          delayVar <- registerDelay keepAliveInterval
          decision <- atomically (decisionSTM delayVar)
          now <- getMonotonicTime
          case decision of
            -- 'decisionSTM' above cannot return 'Quiesce'
            Quiesce   -> error "keepAliveClient: impossible happened"
            Continue  ->
                let (cookie, rng') = random rng in
                pure (SendMsgKeepAlive (Cookie cookie) $ go rng' now)
            Terminate -> pure (SendMsgDone (pure ()))


keepAliveServer
  :: forall m.  Applicative m
  => KeepAliveServer m ()
keepAliveServer = server
  where
    server :: KeepAliveServer m ()
    server =
      KeepAliveServer {
        recvMsgKeepAlive = pure server,
        recvMsgDone      = pure ()
      }
