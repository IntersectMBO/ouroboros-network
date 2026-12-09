{-# LANGUAGE CPP                 #-}
{-# LANGUAGE ConstraintKinds     #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE PolyKinds           #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}

#if __GLASGOW_HASKELL__ >= 908
{-# OPTIONS_GHC -Wno-x-partial #-}
#endif

module Test.Ouroboros.Network.Server.IO (tests) where

import Control.Monad (forM_)
import Control.Monad.Class.MonadThrow
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import System.Random (mkStdGen)

import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck

import Network.Mux qualified as Mx
import Network.Mux.Bearer qualified as Mux
import Network.Socket qualified as Socket

import Ouroboros.Network.IOManager
import Ouroboros.Network.Snocket (socketSnocket)
import Ouroboros.Network.Socket (configureSocket)

import Test.Ouroboros.Network.ConnectionManager.Experiments
import Test.Ouroboros.Network.ConnectionManager.Timeouts
import Test.Ouroboros.Network.Orphans ()

tests :: TestTree
tests =
  testGroup "Ouroboros.Network"
  [ testGroup "Server"
    [ testProperty "unidirectional IO" prop_unidirectional_IO
    , testProperty "bidirectional IO"  prop_bidirectional_IO
    , testProperty "bidirectional IO, scheduled egress" prop_bidirectional_IO_scheduled
    ]
  ]


--
-- Experiments \/ Demos & Properties
--

prop_unidirectional_IO
  :: Fixed Int
  -> ClientAndServerData Int
  -> Property
prop_unidirectional_IO (Fixed rnd) clientAndServerData =
    ioProperty $ do
      withIOManager $ \iomgr ->
        bracket
          (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
          Socket.close
          $ \socket -> do
              associateWithIOManager iomgr (Right socket)
              addr <- head <$> Socket.getAddrInfo Nothing (Just "127.0.0.1") (Just "0")
              Socket.bind socket (Socket.addrAddress addr)
              Socket.listen socket maxBound
              unidirectionalExperiment
                (mkStdGen rnd)
                ioTimeouts
                (socketSnocket iomgr)
                Mux.makeSocketBearer
                (`configureSocket` Nothing)
                socket
                clientAndServerData



prop_bidirectional_IO
    :: Fixed Int
    -> ClientAndServerData Int
    -> ClientAndServerData Int
    -> Property
prop_bidirectional_IO (Fixed rnd) data0 data1 =
    ioProperty $ do
      withIOManager $ \iomgr ->
        bracket
          ((,)
            <$> Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
            <*> Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
          (\(socket0,socket1) -> Socket.close socket0
                              >> Socket.close socket1)
          $ \(socket0, socket1) -> do
            associateWithIOManager iomgr (Right socket0)
            associateWithIOManager iomgr (Right socket1)
            -- TODO: use ephemeral ports
            let hints = Socket.defaultHints { Socket.addrFlags = [Socket.AI_ADDRCONFIG, Socket.AI_PASSIVE] }

            addr0 : _ <- Socket.getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
            configureSocket socket0 (Just $ Socket.addrAddress addr0)
            Socket.bind socket0 (Socket.addrAddress addr0)
            addr0' <- Socket.getSocketName socket0
            Socket.listen socket0 10

            addr1 : _ <- Socket.getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
            configureSocket socket1 (Just $ Socket.addrAddress addr1)
            Socket.bind socket1 (Socket.addrAddress addr1)
            addr1' <- Socket.getSocketName socket1
            Socket.listen socket1 10

            bidirectionalExperiment
              True
              (mkStdGen rnd)
              ioTimeouts
              (socketSnocket iomgr)
              Mux.makeSocketBearer
              Nothing
              (`configureSocket` Nothing)
              socket0
              socket1
              addr0'
              addr1'
              data0
              data1

-- | The bidirectional experiment through the connection handler with scheduled
-- egress: a 950 Mb/s budget, far above the default, with a 15% slice, the
-- direction split but for the warm protocol's requests, which ride the
-- slice, and TCP_NOTSENT_LOWAT at one batch -- on real sockets. The budget
-- is far above what the experiment moves, so the outcome must be the
-- unscheduled one; what is exercised is the three lanes, the write lock
-- and the gate on every connection the handler creates.
prop_bidirectional_IO_scheduled
  :: Fixed Int
  -> ClientAndServerData Int
  -> ClientAndServerData Int
  -> Property
prop_bidirectional_IO_scheduled (Fixed rnd) data0 data1 =
    ioProperty $ do
      withIOManager $ \iomgr -> do
        budget <- Mx.newBucket (950e6 / 8) (2 * 131072)
                    (Just Mx.Rotation { Mx.roSeed = fromIntegral rnd, Mx.roPeriod = 599
                                      , Mx.roTurnsFrom = 4 })
        slice  <- Mx.newBucket (950e6 / 8 * 0.15) (2 * 131072) Nothing
        -- the warm protocol's requests, the direction the split sends direct,
        -- ride the slice instead
        let laneOf num dir
              | num == Mx.MiniProtocolNum 2, Mx.directionSplit num dir == Mx.Direct = Mx.Slice
              | otherwise = Mx.directionSplit num dir
            policy = Mx.EgressPolicy { Mx.egressBudget = budget
                                     , Mx.egressSlice  = Just slice
                                     , Mx.egressLaneOf = laneOf }
        bracket
          ((,)
            <$> Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
            <*> Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
          (\(socket0, socket1) -> Socket.close socket0 >> Socket.close socket1)
          $ \(socket0, socket1) -> do
            associateWithIOManager iomgr (Right socket0)
            associateWithIOManager iomgr (Right socket1)
            let hints = Socket.defaultHints { Socket.addrFlags = [Socket.AI_ADDRCONFIG, Socket.AI_PASSIVE] }
            addr0 : _ <- Socket.getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
            configureSocket socket0 (Just $ Socket.addrAddress addr0)
            Socket.bind socket0 (Socket.addrAddress addr0)
            addr0' <- Socket.getSocketName socket0
            Socket.listen socket0 10

            addr1 : _ <- Socket.getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
            configureSocket socket1 (Just $ Socket.addrAddress addr1)
            Socket.bind socket1 (Socket.addrAddress addr1)
            addr1' <- Socket.getSocketName socket1
            Socket.listen socket1 10

            -- every bearer the handler makes reads TCP_NOTSENT_LOWAT back
            lowats <- newIORef []
            let lowat = 131072
                inner = Mux.makeSocketBearerWith 0 (Just lowat)
                makeBearer = Mux.MakeBearer $ \t fd rb -> do
                  b <- Mux.getBearer inner t fd rb
                  forM_ Mux.tcpNotSentLowWat $ \opt -> do
                    v <- Socket.getSocketOption fd opt
                    atomicModifyIORef' lowats (\vs -> (v : vs, ()))
                  return b
                rounds d = maximum (map length [ hotInitiatorRequests d
                                               , warmInitiatorRequests d
                                               , establishedInitiatorRequests d ])
                connects = rounds data0 + rounds data1 > 0
            p <- bidirectionalExperiment
              True
              (mkStdGen rnd)
              ioTimeouts
              (socketSnocket iomgr)
              makeBearer
              -- every connection ranks alike
              (Just (policy, \_ _ _ -> return (\_ -> return (Mx.Rank 0), \_ _ _ -> return (), return ())))
              (`configureSocket` Nothing)
              socket0
              socket1
              addr0'
              addr1'
              data0
              data1
            vs <- readIORef lowats
            return $ p .&&. counterexample ("TCP_NOTSENT_LOWAT read back: " ++ show vs)
                              (  (null Mux.tcpNotSentLowWat || not connects || not (null vs))
                              .&&. all (== lowat) vs )
