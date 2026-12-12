{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE DeriveFunctor              #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE DerivingVia                #-}
{-# LANGUAGE DisambiguateRecordFields   #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE NamedFieldPuns             #-}
{-# LANGUAGE ScopedTypeVariables        #-}
{-# LANGUAGE TypeApplications           #-}
{-# LANGUAGE UnicodeSyntax              #-}

-- 'TestAddress' 'Arbitrary' instance.
{-# OPTIONS_GHC -Wno-orphans                   #-}
-- 'ScheduleEntry' have partial fields.
{-# OPTIONS_GHC -Wno-partial-fields            #-}
{-# OPTIONS_GHC -Wno-incomplete-record-updates #-}
{-# OPTIONS_GHC -Wno-name-shadowing            #-}

module Test.Ouroboros.Network.ConnectionManager (tests) where

import Prelude hiding (read)

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Exception (assert)
import Control.Monad (forever, unless, when, (>=>))
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadSay (say)
import Control.Monad.Class.MonadTest (exploreRaces)
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim
import Control.Tracer (Tracer (..), contramap, mkTracer, nullTracer)

import GHC.Generics
import GHC.IO.Exception
import GHC.Stack (HasCallStack)

import Data.ByteString.Lazy (ByteString)
import Data.Foldable (forM_, traverse_)
import Data.Functor (void, ($>))
import Data.List (intercalate, isInfixOf, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Monoid (All (..))
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text.Lazy qualified as Text
import Data.Void (Void)
import Quiet
import System.Random qualified as Random
import Text.Pretty.Simple (defaultOutputOptionsNoColor, pShowOpt)

import Network.Mux qualified as Mux
import Network.Mux.Bearer
import Network.Mux.Types qualified as Mx

import Test.QuickCheck hiding (shrinkMap)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

import Ouroboros.Network.ConnectionHandler qualified as CH
import Ouroboros.Network.ConnectionId (ConnectionId (..))
import Ouroboros.Network.ConnectionManager.Core qualified as CM
import Ouroboros.Network.ConnectionManager.State qualified as CM
import Ouroboros.Network.ConnectionManager.Types
import Ouroboros.Network.Context (ResponderContext)
import Ouroboros.Network.ControlMessage (ControlMessage (..))
import Ouroboros.Network.DiffusionMode
import Ouroboros.Network.InboundGovernor qualified as IG
import Ouroboros.Network.InboundGovernor.InformationChannel
           (newInformationChannel)
import Ouroboros.Network.InboundGovernor.InformationChannel qualified as InfoChannel
import Ouroboros.Network.MuxMode
import Ouroboros.Network.Protocol.Handshake.Codec (timeLimitsHandshake)
import Ouroboros.Network.Server qualified as Server
import Ouroboros.Network.Server.RateLimiting
import Ouroboros.Network.Snocket (Accept (..), Accepted (..),
           AddressFamily (TestFamily), Snocket (..), TestAddress (..))
import Ouroboros.Network.Snocket qualified as Snocket
import Ouroboros.Network.Util (PrettyShow (..))

import Simulation.Network.Snocket qualified as SimSnocket

import Test.Ouroboros.Network.ConnectionManager.Experiments
           (withBidirectionalConnectionManager)
import Test.Ouroboros.Network.ConnectionManager.Timeouts (simTimeouts)

import Test.Ouroboros.Network.ConnectionManager.Utils
           (abstractStateIsFinalTransition, verifyAbstractTransition)
import Test.Ouroboros.Network.Utils
           (WithName (..), dynamicTracer, nightlyTest, sayTracer)




tests :: TestTree
tests =
  testGroup "Ouroboros.Network.ConnectionManager"
  [ -- generators, shrinkers properties
    -- TODO: replace these tests with 'Test.Ouroboros.Network.Server' simulation.
    testProperty "overwritten"                    unit_overwritten
  , testProperty "timeoutExpired"                 unit_timeoutExpired
  , testProperty "reservation trace failure clears the slot"
      (unit_outboundReservationRollback ReservationTrace)
  , testProperty "socket open failure clears the slot"
      (unit_outboundReservationRollback SocketOpen)
  , testProperty "socket configuration failure closes the socket and clears the slot"
      (unit_outboundReservationRollback SocketConfiguration)
  , testProperty "inbound caller disconnects if the handler exits without a result"
      (unit_handshakeCompletion Inbound False)
  , testProperty "outbound caller disconnects if the handler exits without a result"
      (unit_handshakeCompletion Outbound False)
  , testProperty "inbound caller observes a published query"
      (unit_handshakeCompletion Inbound True)
  , testProperty "outbound caller observes a published query"
      (unit_handshakeCompletion Outbound True)
  , testProperty "outbound release after pruning another connection reaches inbound idle"
      (unit_outboundRelease PruneOther)
  , testProperty "outbound release prunes the released connection when selected"
      (unit_outboundRelease PruneSelf)
  , testProperty "outbound release within the inbound limit reaches inbound idle"
      (unit_outboundRelease SpareCapacity)
  , quiescentAdmissionTests
  , quiescentShutdownTests
  ]


-- | Address type.  '0' indicates local address, the 'Arbitrary' generator only
-- returns (strictly) positive addresses.
--
type Addr = TestAddress Int


instance Arbitrary Addr where
    arbitrary =
      TestAddress <$>
        -- from one side we want a small address pool (this makes a greater
        -- chance of reusing a connection), but we also want to allow
        -- variability
        frequency [ (90, elements [1..3])
                  , (10, suchThat arbitrary (\a -> a > 3 && a < 5) )
                  ]
    shrink (TestAddress addr) =
          TestAddress . getPositive
      <$> shrink (Positive addr)

newtype ArbDataFlow = ArbDataFlow { getDataFlowType :: DataFlow }
  deriving stock Generic
  deriving Show via Quiet ArbDataFlow

instance Arbitrary ArbDataFlow where
    arbitrary = ArbDataFlow <$>
                  elements [ Unidirectional
                           , Duplex
                           ]
    shrink (ArbDataFlow Duplex)         = [ArbDataFlow Unidirectional]
    shrink (ArbDataFlow Unidirectional) = []


newtype Idx = Idx Int
  deriving (Eq, Ord, Show, Enum, Num)

-- | Schedule entry.  Both inbound and outbound mark the time while the
-- connection is used by either inbound / outbound side.  For inbound entries we
-- also include a schedule of remote promotions demotions.
--
-- In the test designed in this module we are not running server and inbound
-- protocol governor, we are testing the connection manager in isolation.  This
-- means that we cannot just generate two outbound schedules and run them on
-- two different nodes that connect to each other.  This scenario will be
-- covered in another test.
--
-- In a 'ScheduleMap' (list of schedule entries), a 'ScheduleInbound' should only
-- start when there is no overlapping 'ScheduleOutbound'.  Connection manager
-- behaviour is not specified in this case (it would accept the second
-- connection overwriting the state of the one that was already accepted), but
-- it would never happen in a real system (forbidden by TCP rules).
--
data ScheduleEntry extra =
    -- | Outbound connection which successful handshake negotiation.
    -- @
    --    seStart seConnDealy seHandshakeDelay seActiveDelay
    -- ───┼───────•───────────•────────────────┼────▶
    --                                              τ
    -- @
    -- or outbound connection where handshake timed out.
    -- @
    --    seStart seConnDealy                 seActiveDelay
    -- ───┼───────•───────────────────────────┼───▶
    --                                            τ
    -- @
    -- or outbound connections where connect fails:
    -- @
    --    seStart seConnDealy (failure)
    -- ───┼───────┼──────────────────────────────▶
    --                                           τ
    -- @
    --
    -- 'seStart' is a delay from when last connection was scheduler;
    -- 'seHandshakeDelay' and 'seActiveDelay' is a delay from 'seStart'
    --
    ScheduleOutbound {
        seIdx            :: Idx,
        seStart          :: DiffTime,
        seConnDelay      :: Either DiffTime DiffTime,
        -- ^ 'connect' delay, 'Left' indicate a connection error after given
        -- delay.
        --
        -- TODO: use 'Left' with non-positive delay as an error in
        -- 'openToConnect'.
        --
        seHandshakeDelay :: DiffTime,
        seActiveDelay    :: Either DiffTime DiffTime,
        seDataFlow       :: DataFlow,
        -- ^ delay since 'seStart' or 'seHandshakeDelay'.
        seExtra          :: extra
      }
    -- | Inbound connection which finished handshake negotiation.
    -- @
    --    seStart seHandshakeDelay  remotePromoteToWarm  remoteDemoteToCold  seActiveDelay
    -- ───┼───────•─────────────────•────────────────────•────────⋯⋯─────────┼───▶
    --                                                                           τ
    -- @
  | ScheduleInbound {
        seIdx               :: Idx,
        seStart             :: DiffTime,
        seHandshakeDelay    :: DiffTime,
        seActiveDelay       :: Either DiffTime DiffTime,
        seDataFlow          :: DataFlow,
        seRemoteTransitions :: [(DiffTime, DiffTime)],
        -- ^ (delay, length)
        seExtra             :: extra
      }
  deriving (Eq, Functor, Show)


isScheduleOutbound :: ScheduleEntry extra -> Bool
isScheduleOutbound ScheduleOutbound {} = True
isScheduleOutbound ScheduleInbound  {} = False

isScheduleInbound :: ScheduleEntry extra -> Bool
isScheduleInbound = not . isScheduleOutbound


-- | Provides 'QuickCheck' instance for a list of 'ScheduleEntry'-ies.  This
-- newtype models connection schedule between two fixed endpoints of a network.
--
newtype Schedule extra = Schedule { getSchedule :: [ScheduleEntry extra] }
  deriving (Eq, Show, Functor)


--
-- Fix and refine random @[ScheduleEntry any]@.
--

-- | Internal state of the 'fixupSchedule' function.
--
data State = State {
      -- | Time when last connection started.
      time           :: !Time

    , dataFlow       :: !(Maybe DataFlow)

    , handshakeUntil :: !(Maybe Time)

      -- | Time when outbound connection started, when it will terminate and
      -- a boolean value which indicates if it errors or not.
    , outboundActive :: !IsActive

      -- | Time when inbound connection started and when it will terminate.
    , inboundActive  :: !IsActive
    }
  deriving Show

data IsActive = NotActive
              | IsActive { iaStartTime :: !Time
                         , iaEndTime   :: !Time
                         , iaError     :: !Bool
                         }
 deriving (Show, Eq)

-- @5s@ @TIME_WAIT@ timeout
testTimeWaitTimeout :: DiffTime
testTimeWaitTimeout = 5

testOutboundIdleTimeout :: DiffTime
testOutboundIdleTimeout = 5


data ScheduleInfo = ScheduleInfo {
    siExists         :: !Bool,
    siReused         :: !Bool,
    siForbidden      :: !Bool,
    siOverwrite      :: !Bool,
    siBlockHandshake :: !(Maybe Bool)
    -- ^ Only for outbound connections that are reused ('siReused' is 'True').
    -- Some of these connections will block on handshake that was already
    -- started by an inbound connection.  For 'siReused` which where already
    -- negotiated this is 'False'.
  }
  deriving (Show, Eq)

type RefinedScheduleEntry       = ScheduleEntry ScheduleInfo


-- | Connection schedule for multiple nodes.  Each map entry represents outbound
-- and inbound connection to / from that node (star network topology).
--
newtype ScheduleMap' addr extra =
        ScheduleMap { getScheduleMap :: Map addr (Schedule extra) }
  deriving (Eq, Functor)

instance (Show addr, Show extra)
      => Show (ScheduleMap' addr extra) where
    show (ScheduleMap schedule) =
      concat [ "ScheduleMap ( "
             , Text.unpack (pShowOpt defaultOutputOptionsNoColor schedule)
             , "\n  )"
             ]

instance Ord addr => Semigroup (ScheduleMap' addr extra) where
    ScheduleMap a <> ScheduleMap b = ScheduleMap (Map.unionWith f a b)
      where
        f (Schedule s) (Schedule s') = Schedule (s' ++ s)

instance Ord addr => Monoid (ScheduleMap' addr extra) where
    mempty = ScheduleMap Map.empty


type RefinedScheduleMap   addr  = ScheduleMap'  addr ScheduleInfo


-- | Compute a linear schedule from 'RefinedScheduleMap'.
--
schedule :: RefinedScheduleMap addr
         -> [(Time, addr, RefinedScheduleEntry)]
schedule =
      sortOn (\(t, _, _) -> t)
    . concatMap (\(a, as) -> map (\(t, e) -> (t, a, e)) as)
    . Map.assocs
    . fmap (go (Time 0) . getSchedule)
    . getScheduleMap
  where
    go :: Time -> [RefinedScheduleEntry] -> [(Time, RefinedScheduleEntry)]
    go _t []       = []
    go  t (a : as) =
      let t' = seStart a `addTime` t
      in (t', a) : go t' as



-- | Linearised schedule of inbound connections.
--
inboundSchedule :: RefinedScheduleMap addr
                -> [(Time, addr, RefinedScheduleEntry)]
inboundSchedule =
      filter (isScheduleInbound . (\(_, _, a) -> a))
    . schedule


--
-- Snocket implementation based on a fixed schedule.
--


data ConnState = UnconnectedState
               | ConnectedState
               | AcceptedState
               | ListeningState
               | ClosedState
  deriving (Eq, Show)

data Bound = Bound | NotBound

data FDState = FDState {
    fdLocalAddress    :: Addr,
    fdRemoteAddress   :: Maybe Addr,
    fdConnectionState :: ConnState,
    fdBound           :: Bound,
    fdScheduleEntry   :: Maybe RefinedScheduleEntry
  }

newtype FD m = FD { fdState :: StrictTVar m FDState }

makeFDBearer :: MonadDelay m
             => MakeBearer m (FD m)
makeFDBearer = MakeBearer $ \_ _ _ ->
      return Mx.Bearer {
          Mx.write          = \_ _ _ -> getMonotonicTime,
          Mx.writeMany      = \_ _ _ -> getMonotonicTime,
          Mx.read           = \_ _ -> forever (threadDelay 3600),
          Mx.sduSize        = Mx.SDUSize 1500,
          Mx.batchSize      = 1500,
          Mx.name           = "FD",
          Mx.egressInterval = 0
        }

-- | We only keep exceptions here which should not be handled by the test
-- runtime, i.e. for 'connect' and 'accept' we use 'IOException's.
--
data SnocketError =
      InvalidArgumentError
    | BindError
    | ListenError
  deriving Show

instance Exception SnocketError


-- | Test runtime error.  If triggered it indicates a bug in the test
-- environment.
--
data TestRunTimeError
    = PopScheduleOutboundError
    | NegativeDelayError
    | EventTimingError String
    | MismatchedScheduleEntry (Addr, Idx) (Addr, Idx)
  deriving Show

instance Exception TestRunTimeError


-- | Test failure.
data TestError
  -- | Unexpected timeout.
  = TimeoutError String
  | UnsupportedStateError String AbstractState
  deriving Show

instance Exception TestError


-- | A pure snocket.  Reading always blocks forever, writing is immediate.
--
-- This very roughly captures socket semantics, but it's good enough for the
-- the testing we do here.  In particular this does not rule out situations
-- which the kernel would forbid, e.g. the two connections with the same
-- four-tuples.
--
-- Note: we don't track all the connection in the system, but rather rely on
-- the event schedule.  If the execution environment (test runtime) is in sync
-- with the snocket, it will pass the right 'ScheduleEntry' to the test
-- runtime, both for outbound ('connect' call) and inbound ('accept' call).
-- The limiting factor of this strategy is that the execution environment must
-- execute events in a correct order.  We try to avoid events scheduled in the
-- same time slot with a fine grane delays generated by the generators (see
-- 'precision'), as we cannot guarantee that events in the same time slot will
-- be executed in the right order (especially in the presence of concurrency).
--
mkSnocket :: forall m.
             ( MonadDelay m
             , MonadMask  m
             , MonadSTM   m
             , MonadThrow (STM m)
             )
          => RefinedScheduleMap Addr
          -- ^ we need the schedule to know how much time 'connect' will take
          -- and weather it errors or not.
          -> m (Snocket m (FD m) Addr)
mkSnocket scheduleMap = do
    -- We keep track of outbound connections which will call 'connect' in
    -- a mutable TVar.
    let inboundSchedule :: Map Addr [RefinedScheduleEntry]
        inboundSchedule =
              filter (   isScheduleOutbound
                      /\ not . siExists . seExtra
                      /\ not . siReused . seExtra
                     )

            . getSchedule
          <$> getScheduleMap scheduleMap
    v <- newTVarIO inboundSchedule
    return $ Snocket {
        getLocalAddr,
        getRemoteAddr,
        addrFamily,
        open,
        openToConnect,
        connect = connect v,
        listen,
        accept,
        bind,
        close
      }
  where
    pop :: StrictTVar m (Map Addr [RefinedScheduleEntry])
        -> Addr
        -> STM m RefinedScheduleEntry
    pop v addr = do
      m <- readTVar v
      case Map.lookup addr m of
        Nothing -> error "mkSnocket.pop: unknown address"
        Just [] -> throwSTM PopScheduleOutboundError
        Just (x : xs) -> writeTVar v (Map.insert addr xs m)
                      $> x

    getLocalAddr (FD v) =
      fdLocalAddress <$> readTVarIO v

    getRemoteAddr (FD v) = do
      mbRemote <- fdRemoteAddress <$> readTVarIO v
      case mbRemote of
        Nothing   -> throwIO InvalidArgumentError
        Just addr -> pure addr

    addrFamily _ = TestFamily

    open _ =
      FD <$>
        newTVarIO FDState {
            fdLocalAddress    = TestAddress 0,
            fdRemoteAddress   = Nothing,
            fdConnectionState = UnconnectedState,
            fdBound           = NotBound,
            fdScheduleEntry   = Nothing
          }

    openToConnect _ =
      FD <$>
        newTVarIO FDState {
            fdLocalAddress    = TestAddress 0,
            fdRemoteAddress   = Nothing,
            fdConnectionState = UnconnectedState,
            fdBound           = NotBound,
            fdScheduleEntry   = Nothing
          }

    connect v (FD fd) remoteAddr = do
        se <- atomically $ do
          fds@FDState { fdConnectionState } <- readTVar fd
          se <- pop v remoteAddr
          case fdConnectionState of
            UnconnectedState ->
              writeTVar fd fds { fdRemoteAddress   = Just remoteAddr,
                                 fdConnectionState = ConnectedState,
                                 fdScheduleEntry   = Just se
                               }
            _ -> throwSTM (ioe (concat
                            [ "unexpected state: "
                            , show fdConnectionState
                            , " "
                            , show (remoteAddr, seIdx se)
                            ]))
          return se
        case se of
          ScheduleOutbound {} ->
            case seConnDelay se of
              Left d  -> threadDelay d
                        >> throwIO (ioe (show (remoteAddr, seIdx se)))
              Right d -> threadDelay d
          ScheduleInbound {} ->
            pure ()
      where
        ioe :: String -> IOException
        ioe ioe_description =
              IOError { ioe_handle   = Nothing
                      , ioe_type        = OtherError
                      , ioe_location    = "connect"
                      , ioe_description
                      , ioe_errno       = Nothing
                      , ioe_filename    = Nothing
                      }


    bind (FD fd) localAddr =
      atomically $ do
        fds@FDState { fdBound } <- readTVar fd
        case fdBound of
          NotBound -> writeTVar fd fds { fdLocalAddress = localAddr
                                       , fdBound = Bound
                                       }
          Bound -> throwIO BindError

    accept :: FD m -> m (Accept m (FD m) Addr)
    accept (FD fd) = pure $ Accept $ go (inboundSchedule scheduleMap)
      where
        go :: [(Time, Addr, RefinedScheduleEntry)]
           -> m (Accepted (FD m) Addr, Accept m (FD m) Addr)
        go [] = pure (AcceptFailure (toException ioe), Accept $ go [])
          where
            ioe = IOError { ioe_handle      = Nothing
                          , ioe_type        = OtherError
                          , ioe_location    = "accept"
                          , ioe_description = ""
                          , ioe_errno       = Nothing
                          , ioe_filename    = Nothing
                          }


        go ((blockUntil, remoteAddr, se) : as) = do
          t <- getMonotonicTime
          threadDelay (blockUntil `diffTime` t)
          fd' <- atomically $ do
            FDState { fdLocalAddress = localAddr } <- readTVar fd
            newTVar FDState {
                        fdLocalAddress    = localAddr,
                        fdRemoteAddress   = Just remoteAddr,
                        fdConnectionState = AcceptedState,
                        fdBound           = Bound,
                        fdScheduleEntry   = Just se
                      }
          pure (Accepted (FD fd') remoteAddr, Accept $ go as)

    listen (FD fd) = atomically $ do
      fds@FDState{ fdConnectionState } <- readTVar fd
      case fdConnectionState of
        UnconnectedState ->
          writeTVar fd (fds { fdConnectionState = ListeningState })
        _ -> throwIO ListenError

    close (FD fd) =
      uninterruptibleMask_
        $ atomically
        $ modifyTVar fd (\fds -> fds { fdConnectionState = ClosedState })


--
-- ConnectionHandler
--

-- | Connection handle. Gives access to 'RefinedScheduleEntry' and thread id in
-- which the handler is running which allows to asynchronously kill the thread.
--
data Handle m = Handle { hScheduleEntry :: RefinedScheduleEntry
                       , hThreadId      :: ThreadId m
                       }

type Version = ()
type VersionData = DataFlow

-- | A connection handler.  It will block for 'seHandshakeDelay' before
-- notifying handshake negotiation and then block until the connection is closed.
--
-- We pass 'ScheduleEntry's for outbound and inbound connections via a mutable
-- variable which contains a map of lists of connections.  We pop from each list
-- when we connected, but we also need to pop when we tried to include
-- a connection and connection manager thrown 'ConnectionManagerError'.
--
mkConnectionHandler :: forall m handlerTrace.
                       ( MonadDelay       m
                       , MonadLabelledSTM m
                       , MonadCatch       m
                       , MonadThread      m
                       , MonadFail        m
                       )
                    => Snocket m (FD m) Addr
                    -> ConnectionHandler Mx.InitiatorResponderMode
                                         handlerTrace (FD m)
                                         Addr (Handle m)
                                         Void Version VersionData
                                         m
mkConnectionHandler snocket =
    ConnectionHandler $
      WithInitiatorResponderMode
        handler
        handler
  where
    handler :: ConnectionHandlerFn handlerTrace (FD m) Addr (Handle m) Void Version VersionData m
    handler _ fd promise _ ConnectionId { remoteAddress } _ _  =
      MaskedAction $ \unmask ->
        do threadId <- myThreadId
           let addr = getTestAddress remoteAddress
           Just se <- atomically $ fdScheduleEntry <$> readTVar (fdState fd)
           labelThisThread ("handler-" ++ prettyShow addr ++ "-" ++ show (seIdx se))
           unmask (threadDelay (seHandshakeDelay se))
           atomically (writePromise promise
                        (Right (HandshakeConnectionResult
                                 Handle { hScheduleEntry = se
                                        , hThreadId = threadId
                                        }
                                 ((), seDataFlow se)
                               )))

           -- The connection manager throws async exception to kill the
           -- connection handler thread and is closing file descriptor using
           -- 'onException' handler, like we do here.  The
           -- `MuxConnectionHandler` is starting multiplexer at this point.
           unmask $ case seActiveDelay se of
             Left d  -> threadDelay d
                     >> throwIO (ioe (show addr ++ "-" ++ show (seIdx se)))
             Right _ -> forever (threadDelay 3600)

        `onException` close snocket fd

    ioe ioe_location =
      IOError { ioe_handle      = Nothing
              , ioe_type        = OtherError
              , ioe_location    = "connection-handler: " ++ ioe_location
              , ioe_description = "application error"
              , ioe_errno       = Nothing
              , ioe_filename    = Nothing
              }


--
-- Consistent type aliases for observed traces.
--

type TestConnectionState m       = CM.ConnectionState Addr (Handle m) Void Version m
type TestConnectionManagerTrace  = CM.Trace Addr ()
type TestTransitionTrace m       = TransitionTrace CM.ConnStateId (TestConnectionState m)
type TestAbstractTransitionTrace = AbstractTransitionTrace CM.ConnStateId

newtype SkewedBool = SkewedBool Bool
  deriving Show

instance Arbitrary SkewedBool where
    arbitrary =
      frequency [ (3, pure (SkewedBool True))
                , (1, pure (SkewedBool False))
                ]


    shrink (SkewedBool True)  = [SkewedBool False]
    shrink (SkewedBool False) = []

-- | Connection manager simulation
--
--  The purpose of this simulation is to put the connection manager state
--  machine in all possible states and check that it will only execute allowed
--  transitions and that each connection is removed by shutdown.
--
-- Possible extensions:
--
-- * test that resources are eventually closed;
-- * we can statically compute which transitions we will observe
-- * include handshake failures
--
-- This test does not cover 'TimeoutExpired' transition.  For that we would need
-- to extend the 'seRemoteTransitions' type and track if we can call
-- 'unregisterInboundConnection' while the inbound connection is not used but
-- the connection is used by the outbound side (so that
-- 'unregisterInboundConnection' will trigger 'TimeoutExpired` transition rather
-- than terminate the connection).
--
-- This test also does not cover connection pruning as we only generate a small
-- number of peers.  But we do test connection handler thread either throwing an
-- exception or being killed by an asynchronous asynchronous exception.
--
prop_valid_transitions
    :: Fixed Int
    -> SkewedBool
    -- ^ bind to local address or not
    -> RefinedScheduleMap Addr
    -- ^ A list of addresses to which we connect or which connect to us.  We use
    -- 'Blind' since we show the arguments using `counterexample` in a nicer
    -- way.
    -> Property
prop_valid_transitions (Fixed rnd) (SkewedBool bindToLocalAddress) scheduleMap =
    let tr = runSimTrace experiment in
    -- `selectTraceEventsDynamic`, can throw 'Failure', hence we run
    -- `traceResults` first.
    counterexample ("\nSimulation Trace\n" ++ (intercalate "\n" . map show $ traceEvents tr)) $
      case traceResult True tr of
        Left failure ->
          counterexample (displayException failure) False
        Right _ ->
          let cmTrace :: [TestAbstractTransitionTrace]
              cmTrace = selectTraceEventsDynamic tr

          in counterexample ("\nTransition Trace\n" ++ (intercalate "\n" . map show $ cmTrace))
               $ conjoin [ verifyTrace cmTrace
                         , verifyFinalTransitions cmTrace
                         ]
  where
    myAddress :: Maybe Addr
    myAddress = if bindToLocalAddress
                  then Just (TestAddress 0)
                  else Nothing

    verifyTrace :: [TestAbstractTransitionTrace] -> Property
    verifyTrace = conjoin
                . fmap (verifyTransitionProp . ttTransition)
      where
        verifyTransitionProp :: AbstractTransition -> Property
        verifyTransitionProp tr = counterexample ("\nUnexpected transition: " ++ show tr) (verifyAbstractTransition tr)

    verifyFinalTransitions :: [TestAbstractTransitionTrace] -> Property
    verifyFinalTransitions cmTrace = conjoin
      [ counterexample "No connection transitions were traced" (not (Map.null lastTransitions))
      , conjoin
          [ counterexample ("\nUnexpected final transition for " ++ show connStateId ++ ": " ++ show tr)
                           (abstractStateIsFinalTransition tr)
          | (connStateId, tr) <- Map.toList lastTransitions
          ]
      ]
      where
        lastTransitions = Map.fromList
          [ (ttPeerAddr event, ttTransition event) | event <- cmTrace ]


    experiment :: forall s. IOSim s Int
    experiment = do
        labelThisThread "th-main"
        snocket <- mkSnocket scheduleMap
        connStateIdSupply <- atomically $ CM.newConnStateIdSupply Proxy
        let tracer :: Tracer (IOSim s) TestConnectionManagerTrace
            tracer = sayTracer
                    {--
                      - <> Tracer (\msg -> do
                      -             t <- getMonotonicTime
                      -             Debug.traceShowM (t, msg))
                      --}
            -- The above is a useful trick for getting simulation logs in
            -- a ghci session.

            trTracer :: Tracer (IOSim s) (TestTransitionTrace (IOSim s))
            trTracer =
              fmap CM.abstractState `contramap`
                   dynamicTracer
                <> sayTracer
                {--
                  - <> Tracer (\msg -> do
                  -             t <- getMonotonicTime
                  -             Debug.traceShowM (t, msg))
                  --}

        inbgovInfoChannel <- newInformationChannel
        let connectionHandler = mkConnectionHandler snocket
        CM.with
          CM.Arguments {
            tracer,
            trTracer,
            ipv4Address = myAddress,
            ipv6Address = Nothing,
            addressType = \_ -> Just IPv4Address,
            snocket = snocket,
            makeBearer = makeFDBearer,
            withBuffer = \f -> f Nothing,
            configureSocket = \_ _ -> return (),
            connectionDataFlow = id,
            prunePolicy = simplePrunePolicy,
            stdGen = Random.mkStdGen rnd,
            connectionsLimits = AcceptedConnectionsLimit {
                acceptedConnectionsHardLimit = maxBound,
                acceptedConnectionsSoftLimit = maxBound,
                acceptedConnectionsDelay     = 0
              },
            timeWaitTimeout = testTimeWaitTimeout,
            outboundIdleTimeout = testOutboundIdleTimeout,
            updateVersionData = \a _ -> a,
            connStateIdSupply,
            classifyHandlerError = \_ -> HandshakeFailure }
          (InResponderMode inbgovInfoChannel)
          connectionHandler
          $ \(connectionManager
                :: ConnectionManager Mx.InitiatorResponderMode (FD (IOSim s))
                                     Addr (Handle m) Void (IOSim s)) -> do
            fd <- open snocket TestFamily
            traverse_ (bind snocket fd) myAddress

            let go :: HasCallStack
                   => [Async (IOSim s) ()]
                   -> Accept (IOSim s) (FD (IOSim s)) Addr
                   -> [(Time, Addr, RefinedScheduleEntry)]
                   -> IOSim s [Async (IOSim s) ()]
                go threads _acceptOne [] = pure threads
                go threads (Accept acceptOne) ((time, addr, conn) : conns') =
                  case conn of
                    ScheduleOutbound {} -> do
                      time' <- getMonotonicTime
                      let delay = time `diffTime` time'
                      when (delay < 0) (throwIO NegativeDelayError)
                      threadDelay delay
                      thread <-
                        asyncWithUnmask $ \unmask -> unmask $ do
                          labelThisThread ("th-outbound-"
                                           ++ prettyShow (getTestAddress addr))
                          r <-
                            (Right <$>
                                -- 1s is the longest delay for `connect` call,
                                -- another 5s is the longest delay for
                                -- handshake negotiation.
                                timeout (1 + 5 + testTimeWaitTimeout)
                                  (acquireOutboundConnection
                                    connectionManager InitiatorAndResponderDiffusionMode addr Outbound))
                            `catches`
                              [ Handler $ \(e :: IOException) -> return (Left (toException e))
                              , Handler $ \(e :: SomeConnectionManagerError) ->
                                              case e of
                                                SomeConnectionManagerError (ForbiddenConnection {}) ->
                                                  return $ Left (toException e)
                                                SomeConnectionManagerError (ConnectionExists {}) ->
                                                  return $ Left (toException e)
                                                _ -> throwIO e
                              ]
                          case r of
                            Left _  -> pure ()

                            Right Nothing ->
                              throwIO (TimeoutError "requestOutboundConnection")

                            Right (Just (Disconnected {})) -> pure ()

                            Right (Just (Connected connId _ _)) -> do
                              threadDelay (either id id (seActiveDelay conn))
                              -- if this outbound connection is not
                              -- executed within inbound connection,
                              -- we need to manually
                              -- 'unregisterInboundConnection'.  We
                              -- need to do that concurrently, since
                              -- 'unregisterOutboundConnection' can
                              -- block.
                              case seActiveDelay conn of
                                Left  _ -> pure ()
                                Right _ -> do
                                  when ( not (siReused (seExtra conn))
                                         && seDataFlow conn == Duplex ) $
                                    -- we need to perform the @TimeoutExpired@
                                    -- transition, in order for
                                    -- 'unregisterOutboundConnection' to be
                                    -- successful.
                                    void $
                                      releaseInboundConnection
                                        connectionManager connId

                                  res <-
                                      releaseOutboundConnection
                                        connectionManager connId
                                  case res of
                                    UnsupportedState st ->
                                      throwIO (UnsupportedStateError
                                                "unregisterOutboundConnection"
                                                st)
                                    OperationSuccess     _ -> pure ()
                                    TerminatedConnection _ -> pure ()


                      go (thread : threads) (Accept acceptOne) conns'

                    ScheduleInbound {} -> do
                      r <- acceptOne
                      time' <- getMonotonicTime
                      when (time /= time')
                           (throwIO (EventTimingError
                                      (concat [ show time'
                                              , " ≠ "
                                              , show time
                                              ])))
                      case r of
                        (Accepted fd' addr', acceptNext) -> do
                          thread <-
                            async $ do
                              localAddress <- getLocalAddr snocket fd'
                              let connId = ConnectionId { localAddress,
                                                          remoteAddress = addr' }
                              labelThisThread ("th-inbound-"
                                                ++ prettyShow (getTestAddress addr))
                              Just conn' <-
                                fdScheduleEntry
                                  <$> readTVarIO (fdState fd')
                              when (addr /= addr' && seIdx conn /= seIdx conn') $
                                throwIO (MismatchedScheduleEntry (addr, seIdx conn)
                                                                 (addr', seIdx conn'))
                              _ <-
                                includeInboundConnection
                                  connectionManager maxBound fd' connId
                              t <- getMonotonicTime

                              let activeDelay = either id id (seActiveDelay conn)
                              r <-
                                -- we race: if 'seActiveDelay' is 'Left' the
                                -- thread that does remote transitions will be
                                -- interrupted.
                                race
                                  (forM_ (seRemoteTransitions conn) $ \(x, y) -> do
                                    threadDelay x
                                    _ <-
                                      promotedToWarmRemote
                                        connectionManager connId
                                    threadDelay y
                                    _ <-
                                      demotedToColdRemote
                                        connectionManager connId
                                    return ()
                                  )
                                  (threadDelay activeDelay)
                              let waitUntil = activeDelay
                                              `addTime` t
                              t' <- getMonotonicTime
                              unless (t' <= waitUntil)
                                   (throwIO (EventTimingError
                                              (concat
                                                [ show t'
                                                , " ≰ "
                                                , show waitUntil
                                                ])))
                              assert (t' <= waitUntil) $
                                threadDelay (waitUntil `diffTime` t')

                              case r of
                                Right  _ ->
                                  return ()
                                Left _ ->
                                  -- TODO: should we run 'unregisterInboundConnection' depending on 'seActiveDelay'
                                  void $
                                    releaseInboundConnection
                                      connectionManager connId
                          go (thread : threads) acceptNext conns'
                        (AcceptFailure err, _acceptNext) ->
                          throwIO err

            -- run poor man's server which just reads the control channel,
            -- otherwise it would block if there are more than 10 connections.
            forever (atomically (InfoChannel.readMessage inbgovInfoChannel) $> ())
              `race_`
              (do a <- accept snocket fd
                  threads <- go [] a (schedule scheduleMap)
                  -- awaits until all 'Promise's are resolved (or throw an exception)
                  traverse_ (waitCatch >=> checkException) threads
              )

            -- we need to wait at least `testTimeWaitTimeout` to let all the
            -- outstanding threads to terminate
            threadDelay (testTimeWaitTimeout + 1)
            atomically $ numberOfConnections connectionManager

    checkException :: Either SomeException a -> IOSim s ()
    checkException Right {}   = pure ()
    checkException (Left err) = do
      case fromException err :: Maybe SomeConnectionManagerError of
        Nothing -> throwIO err
        -- 'ConnectionExists', 'ImpossibleConnection' and 'ConnectionFailure'
        -- are excluded by the of generator.  On any of these exception the test
        -- will fail.
        Just (SomeConnectionManagerError e@ImpossibleConnection {}) -> throwIO e
        Just (SomeConnectionManagerError e@ImpossibleState {})      -> throwIO e
        -- the test environment can Nequests outbound connection when there is
        -- one in 'PreTerminatingState'
        Just (SomeConnectionManagerError  (ForbiddenOperation _
                                            (OutboundIdleSt _) _))
                                         -> pure ()
        Just (SomeConnectionManagerError e@ForbiddenOperation {})   -> throwIO e
        Just (SomeConnectionManagerError e@UnknownPeer {})          -> throwIO e

        -- If 'ForbiddenConnection' is thrown we let the test continue.
        Just (SomeConnectionManagerError ForbiddenConnection {})       -> pure ()
        Just (SomeConnectionManagerError ConnectionExists {})          -> pure ()
        Just (SomeConnectionManagerError ConnectionTerminating {})     -> pure ()
        Just (SomeConnectionManagerError ConnectionTerminated {})      -> pure ()
        Just (SomeConnectionManagerError InboundConnectionNotFound {}) -> pure ()


-- | This includes the @Overwritten@ transition.
--
unit_overwritten :: Property
unit_overwritten =
    prop_valid_transitions
      (Fixed 42)
      (SkewedBool True)
      (ScheduleMap $ Map.fromList
        [ ( TestAddress 1
          , Schedule
            [ ScheduleOutbound {
                seIdx = Idx 0,
                seStart = 0,
                seConnDelay = Left 0.1,
                seHandshakeDelay = 0,
                seDataFlow = Duplex,
                seActiveDelay = Left 0,
                seExtra =
                  ScheduleInfo {
                    siExists = False,
                    siReused = False,
                    siForbidden = False,
                    siOverwrite = False,
                    siBlockHandshake = Nothing
                  }
              }
            , ScheduleInbound {
                seIdx = Idx 1,
                seStart = 0,
                seHandshakeDelay = 1,
                seDataFlow = Duplex,
                seActiveDelay = Right 1,
                seRemoteTransitions = [],
                seExtra =
                  ScheduleInfo {
                    siExists = False,
                    siReused = False,
                    siForbidden = False,
                    siOverwrite = True,
                    siBlockHandshake = Nothing
                  }
              }
            ]
          )
        ]
      )


-- | This includes @TimeExpired@ followed by @DemotedToCold^{Duplex}_{Remote}@.
-- Unfortunately, there's no way to simulate @TimeExpired@ followed by
-- @PromotedToWarm^{Duplex}_{Remote}@.
--
unit_timeoutExpired :: Property
unit_timeoutExpired =
    prop_valid_transitions
      (Fixed 42)
      (SkewedBool True)
      (ScheduleMap $ Map.fromList
        [ ( TestAddress 1
          , Schedule
            [ ScheduleInbound {
                seIdx = Idx 0,
                seStart = 0,
                seHandshakeDelay = 0,
                seDataFlow = Duplex,
                seActiveDelay = Right 5,
                seRemoteTransitions = [],
                seExtra =
                  ScheduleInfo {
                    siExists = False,
                    siReused = False,
                    siForbidden = False,
                    siOverwrite = True,
                    siBlockHandshake = Nothing
                  }
              }
            , ScheduleOutbound {
                seIdx = Idx 1,
                seStart = 1,
                seConnDelay = Right 0,
                seHandshakeDelay = 0,
                seDataFlow = Duplex,
                seActiveDelay = Right 10,
                seExtra =
                  ScheduleInfo {
                    siExists = False,
                    siReused = True,
                    siForbidden = False,
                    siOverwrite = False,
                    siBlockHandshake = Nothing
                  }
              }
            ]
          )
        ])



data OutboundFailure = ReservationTrace | SocketOpen | SocketConfiguration
  deriving (Eq)

unit_outboundReservationRollback :: OutboundFailure -> Property
unit_outboundReservationRollback failure =
    runSimOrThrow experiment ===
      ((True, True), (True, True), expectedOpens, expectedCloses)
  where
    expectedOpens = if failure == ReservationTrace then 0 else 2
    expectedCloses = if failure == SocketConfiguration then 2 else 0

    experiment :: forall s. IOSim s ((Bool, Bool), (Bool, Bool), Int, Int)
    experiment = do
      baseSnocket <- mkSnocket mempty
      opens <- newTVarIO (0 :: Int)
      closes <- newTVarIO (0 :: Int)
      let injected = IOError Nothing ResourceExhausted
                       "outbound acquisition" "injected failure" Nothing Nothing
          faultSnocket = baseSnocket {
              openToConnect = \addr -> do
                atomically $ modifyTVar opens (+1)
                when (failure == SocketOpen) (throwIO injected)
                openToConnect baseSnocket addr,
              close = \fd -> do
                atomically $ modifyTVar closes (+1)
                close baseSnocket fd
            }
          reservationTracer = mkTracer $ \event -> case event of
            CM.TrMutableConnStateId {} | failure == ReservationTrace -> throwIO injected
            _ -> pure ()
      connStateIdSupply <- atomically $ CM.newConnStateIdSupply Proxy
      info <- newInformationChannel
      CM.with
        CM.Arguments {
          tracer = reservationTracer,
          trTracer = nullTracer,
          ipv4Address = Nothing,
          ipv6Address = Nothing,
          addressType = \_ -> Just IPv4Address,
          snocket = faultSnocket,
          makeBearer = makeFDBearer,
          withBuffer = \f -> f Nothing,
          configureSocket = \_ _ -> throwIO injected,
          connectionDataFlow = id,
          prunePolicy = simplePrunePolicy,
          stdGen = Random.mkStdGen 0,
          connectionsLimits = AcceptedConnectionsLimit maxBound maxBound 0,
          timeWaitTimeout = testTimeWaitTimeout,
          outboundIdleTimeout = testOutboundIdleTimeout,
          updateVersionData = \a _ -> a,
          connStateIdSupply,
          classifyHandlerError = \_ -> HandshakeFailure
        }
        (InResponderMode info)
        (mkConnectionHandler faultSnocket)
        $ \cm -> do
          let peer = TestAddress 1
              attempt = do
                outcome <- try (acquireOutboundConnection cm
                  InitiatorAndResponderDiffusionMode peer Outbound)
                states <- atomically $ readState cm
                pure (either (== injected) (const False) outcome,
                      Map.null (CM.getConnMap states))
          first <- attempt
          second <- attempt
          openCount <- atomically $ readTVar opens
          closeCount <- atomically $ readTVar closes
          pure (first, second, openCount, closeCount)


data HandshakeOutcome = Terminated | Query
  deriving (Eq, Show)

-- Exercise the actual caller path with a handler that either fails before
-- publication or publishes a query and returns.
unit_handshakeCompletion :: Provenance -> Bool -> Property
unit_handshakeCompletion provenance publishQuery =
    runSimOrThrow experiment ===
      (Just (if publishQuery then Query else Terminated), True, Just 1)
  where
    experiment :: forall s. IOSim s (Maybe HandshakeOutcome, Bool, Maybe Int)
    experiment = do
      baseSnocket <- mkSnocket mempty
      closes <- newTVarIO (0 :: Int)
      let snocket = baseSnocket {
              connect = \_ _ -> pure (),
              close = \fd -> do
                close baseSnocket fd
                atomically $ modifyTVar closes (+1)
            }
          handler :: ConnectionHandlerFn () (FD (IOSim s)) Addr
                         (Handle (IOSim s)) Void Version VersionData (IOSim s)
          handler _ _ writer _ _ _ _ =
            MaskedAction $ \_ ->
              if publishQuery
                then atomically $ writePromise writer (Right HandshakeConnectionQuery)
                else throwIO (userError "handler failed before publishing")
      connStateIdSupply <- atomically $ CM.newConnStateIdSupply Proxy
      info <- newInformationChannel
      let connId = ConnectionId (TestAddress 0) (TestAddress 1)
          tracer = nullTracer
      CM.with
        CM.Arguments {
          tracer,
          trTracer = nullTracer,
          ipv4Address = Nothing,
          ipv6Address = Nothing,
          addressType = const (Just IPv4Address),
          snocket,
          makeBearer = makeFDBearer,
          withBuffer = \f -> f Nothing,
          configureSocket = \_ _ -> pure (),
          connectionDataFlow = id,
          prunePolicy = simplePrunePolicy,
          stdGen = Random.mkStdGen 0,
          connectionsLimits = AcceptedConnectionsLimit maxBound maxBound 0,
          timeWaitTimeout = testTimeWaitTimeout,
          outboundIdleTimeout = testOutboundIdleTimeout,
          updateVersionData = const,
          connStateIdSupply,
          classifyHandlerError = \_ -> HandshakeFailure
        }
        (InResponderMode info)
        (ConnectionHandler (WithInitiatorResponderMode handler handler))
        $ \cm -> do
          result <- timeout 1 $ case provenance of
            Inbound -> do
              fd <- open snocket TestFamily
              includeInboundConnection cm maxBound fd connId
            Outbound ->
              acquireOutboundConnection cm InitiatorAndResponderDiffusionMode
                (remoteAddress connId) Outbound
          -- A query result can arrive before the handler finishes cleanup.
          closeCount <- timeout 1 $ atomically $ do
            count <- readTVar closes
            check (count > 0)
            pure count
          states <- atomically $ readState cm
          let outcome = case result of
                Just (Disconnected actual ConnectionInTerminatedState)
                  | actual == connId -> Just Terminated
                Just (Disconnected actual ConnectionDisconnectedByHandshakeQuery)
                  | actual == connId -> Just Query
                _ -> Nothing
          pure (outcome, Map.null (CM.getConnMap states), closeCount)


data OutboundReleaseCase = PruneOther | PruneSelf | SpareCapacity

-- Use the public operations to fill the inbound slots before releasing a
-- ticking outbound connection that would otherwise take one more slot.
unit_outboundRelease :: OutboundReleaseCase -> Property
unit_outboundRelease releaseCase = once $
    case traceResult False trace of
      Left failure -> counterexample (displayException failure) False
      Right (actualOutbound, actualInbound, before, result, after) ->
        conjoin
          [ actualOutbound === outboundId
          , actualInbound === inboundId
          , counterexample "state before release" (CM.getConnMap before === initialMap)
          , counterexample (show result) $ case result of
              OperationSuccess st -> st === ticking
              _                   -> property False
          , counterexample "state after release" (fmap CM.getConnMap after === Just expectedMap)
          , counterexample "pruning events" (prunes === expectedPrunes)
          , counterexample "release transition traces" (length releaseTraces === expectedReleaseTraces)
          ]
  where
    trace = runSimTrace experiment

    local = TestAddress 0
    outbound = TestAddress 1
    inbound = TestAddress 2
    outboundId = ConnectionId local outbound
    inboundId = ConnectionId local inbound
    (limit, victim) = case releaseCase of
      PruneOther    -> (1, Just inboundId)
      PruneSelf     -> (1, Just outboundId)
      SpareCapacity -> (2, Nothing)

    ticking = OutboundDupSt Ticking
    idle = InboundIdleSt Duplex
    entry = Map.singleton (CM.LocalAddr local)
    initialMap = Map.fromList [(outbound, entry ticking), (inbound, entry idle)]
    bothIdle = Map.fromList [(outbound, entry idle), (inbound, entry idle)]
    expectedMap = maybe bothIdle (\key -> Map.delete (remoteAddress key) bothIdle) victim

    expectedPrunes = case victim of
      Nothing  -> []
      Just key -> [(Set.singleton key, 1, Set.fromList [outboundId, inboundId])]
    prunes =
      [ (selected, count, candidates)
      | CM.TrPruneConnections selected count candidates <-
          selectTraceEventsDynamic trace :: [TestConnectionManagerTrace]
      ]

    expectedReleaseTraces = case releaseCase of
      PruneSelf -> 0
      _         -> 1
    releaseTraces =
      [ transition
      | TransitionTrace _ transition <-
          selectTraceEventsDynamic trace :: [TestAbstractTransitionTrace]
      , transition == mkAbsTransition ticking idle
      ]

    experiment
      :: forall s.
         IOSim s ( ConnectionId Addr
                 , ConnectionId Addr
                 , CM.ConnMap Addr AbstractState
                 , OperationResult AbstractState
                 , Maybe (CM.ConnMap Addr AbstractState)
                 )
    experiment = do
      baseSnocket <- mkSnocket mempty
      connStateIdSupply <- atomically $ CM.newConnStateIdSupply Proxy
      info <- newInformationChannel
      let snocket = baseSnocket { connect = \_ _ -> pure () }
          handler :: ConnectionHandlerFn () (FD (IOSim s)) Addr
                         () Void Version VersionData (IOSim s)
          handler _ _ writer _ _ _ _ =
            MaskedAction $ \unmask -> do
              atomically $ writePromise writer
                (Right (HandshakeConnectionResult () ((), Duplex)))
              unmask (atomically retry)
      CM.with
        CM.Arguments {
          tracer = dynamicTracer,
          trTracer = fmap CM.abstractState `contramap` dynamicTracer,
          ipv4Address = Nothing,
          ipv6Address = Nothing,
          addressType = const (Just IPv4Address),
          snocket,
          makeBearer = makeFDBearer,
          withBuffer = \f -> f Nothing,
          configureSocket = \_ _ -> pure (),
          connectionDataFlow = id,
          prunePolicy = \_ _ _ -> maybe Set.empty Set.singleton victim,
          stdGen = Random.mkStdGen 0,
          connectionsLimits = AcceptedConnectionsLimit limit limit 0,
          timeWaitTimeout = testTimeWaitTimeout,
          outboundIdleTimeout = testOutboundIdleTimeout,
          updateVersionData = const,
          connStateIdSupply,
          classifyHandlerError = const HandshakeFailure
        }
        (InResponderMode info)
        (ConnectionHandler (WithInitiatorResponderMode handler handler))
        $ \cm -> do
          Connected actualOutbound _ _ <- acquireOutboundConnection cm
            InitiatorAndResponderDiffusionMode outbound Outbound
          fd <- open snocket TestFamily
          Connected actualInbound _ _ <- includeInboundConnection cm limit fd inboundId
          before <- atomically $ readState cm
          result <- releaseOutboundConnection cm outboundId
          -- Wait for victim cleanup independently of the survivor's state.
          after <- timeout 10 $ atomically $ do
            states <- readState cm
            check (maybe True (\key -> Map.notMember (remoteAddress key) (CM.getConnMap states)) victim)
            pure states
          pure (actualOutbound, actualInbound, before, result, after)


--
-- Admission during shutdown
--

quiescentAdmissionTests :: TestTree
quiescentAdmissionTests =
  testGroup "QuiescentAdmission"
  [ testProperty "default schedule: include before shutdown" prop_lateAdmission
  , nightlyTest $ testProperty "IOSimPOR: no unreleased accepted connection" prop_default_IOSimPOR
  , testProperty "delayed Server worker: join precedes CM shutdown" (once (prop_admissionWorkerJoinsBeforeShutdown Return))
  , testProperty "action exception joins admission" (once (prop_admissionWorkerJoinsBeforeShutdown ActionError))
  , testProperty "IG-first joins admission" (once (prop_admissionWorkerJoinsBeforeShutdown IGFirst))
  , testProperty "accept exception joins admission" (once (prop_admissionWorkerJoinsBeforeShutdown AcceptError))
  , testProperty "external cancellation joins admission" (once (prop_admissionWorkerJoinsBeforeShutdown ExternalCancellation))
  , testProperty "direct API: include after Server.with returns forks an unjoined handler" prop_direct
  ]

data AdmissionEvent = EvInclude | EvShutdown | EvReturned | EvTransition String | EvResult String
  deriving (Eq, Show)

lateInclude :: [(Time, AdmissionEvent)] -> Bool
lateInclude evs = EvInclude `elem` dropWhile (/= EvReturned) (map snd evs)

lateAdmissionSim :: forall s. IOSim s [(Time, AdmissionEvent)]
lateAdmissionSim =
  SimSnocket.withSnocket nullTracer SimSnocket.noAttenuation Map.empty $ \snock _ -> do
    events <- newTVarIO []
    let record e = getMonotonicTime >>= \t -> atomically (modifyTVar events ((t, e) :))
        cmTracer = mkTracer $ \(WithName _ ev) -> case ev of
          CM.TrShutdown             -> record EvShutdown
          CM.TrIncludeConnection {} -> record EvInclude
          _                         -> pure ()
        addr0 = TestAddress (0 :: Int)
        addr1 = TestAddress 1
    bracket (Snocket.open snock Snocket.TestFamily) (Snocket.close snock) $ \listening -> do
      Snocket.bind snock listening addr0
      Snocket.listen snock listening
      connStateIdSupply <- atomically $ CM.newConnStateIdSupply (Proxy @(IOSim s))
      bracket (Snocket.open snock Snocket.TestFamily) (Snocket.close snock) $ \client -> do
        Snocket.bind snock client addr1
        withBidirectionalConnectionManager
          "server" simTimeouts nullTracer nullTracer cmTracer nullTracer Mux.nullTracers nullTracer
          (Random.mkStdGen 0) snock SimSnocket.makeFDBearer connStateIdSupply (\_ -> pure ())
          listening Nothing ([] :: [Int]) (pure (\_ -> pure [])) timeLimitsHandshake
          (AcceptedConnectionsLimit maxBound maxBound 0)
          (\_ _ _ -> Snocket.connect snock client addr0)
        record EvReturned
    -- After the Server scope and the test's own sockets are closed, give a
    -- still-pending admission worker a bounded chance to run its include.
    _ <- timeout 20 $ atomically $
      readTVar events >>= check . elem EvInclude . map snd
    threadDelay 1
    reverse <$> readTVarIO events

explore :: ExplorationOptions -> ExplorationOptions
explore o = o { explorationScheduleBound = 20000, explorationBranching = 20 }

-- | Same POR bounds as the baseline, now requiring strict shutdown.
prop_default_IOSimPOR :: Property
prop_default_IOSimPOR =
  exploreSimTrace explore (exploreRaces >> lateAdmissionSim) $ \_ tr ->
    case traceResult True tr of
      Left err  -> counterexample (show err) False
      Right evs -> counterexample (show evs) (not (lateInclude evs))

prop_lateAdmission :: Property
prop_lateAdmission =
  case traceResult True (runSimTrace lateAdmissionSim) of
    Left err  -> counterexample (show err) False
    Right evs -> counterexample (show evs) (EvInclude `elem` map snd evs .&&. not (lateInclude evs))

-- | The CM finally has run and Server.with has returned; the include then
-- forks a handler (a fresh Unnegotiated Inbound connection) that runs until
-- its own handshake timeout and returns Disconnected.
prop_direct :: Property
prop_direct =
  case traceResult False (runSimTrace directSim) of
    Left err  -> counterexample (show err) False
    Right evs -> counterexample (unlines (map show evs)) $
      let after = dropWhile ((/= EvReturned) . snd) evs
      in    EvShutdown `elem` map snd (takeWhile ((/= EvReturned) . snd) evs)
       .&&. lateInclude evs
       .&&. any (isForked . snd) after
       .&&. any ((== EvResult "Disconnected") . snd) after
  where
    isForked (EvTransition t) = "UnknownConnectionSt -> UnnegotiatedSt Inbound" `isInfixOf` t
    isForked _                = False

    directSim :: forall s. IOSim s [(Time, AdmissionEvent)]
    directSim =
      SimSnocket.withSnocket nullTracer SimSnocket.noAttenuation Map.empty $ \snock _ -> do
        events <- newTVarIO []
        let record e = getMonotonicTime >>= \t -> atomically (modifyTVar events ((t, e) :))
            cmTracer = mkTracer $ \(WithName _ ev) -> case ev of
              CM.TrShutdown             -> record EvShutdown
              CM.TrIncludeConnection {} -> record EvInclude
              _                         -> pure ()
            trTracer = mkTracer $ \(WithName _ tr) -> record (EvTransition (show tr))
            addr0 = TestAddress (0 :: Int)
            addr2 = TestAddress 2
            addr3 = TestAddress 3
        bracket (Snocket.open snock Snocket.TestFamily) (Snocket.close snock) $ \listening -> do
          Snocket.bind snock listening addr0
          Snocket.listen snock listening
          connStateIdSupply <- atomically $ CM.newConnStateIdSupply (Proxy @(IOSim s))
          cm <- withBidirectionalConnectionManager
              "server" simTimeouts nullTracer trTracer cmTracer nullTracer Mux.nullTracers nullTracer
              (Random.mkStdGen 0) snock SimSnocket.makeFDBearer connStateIdSupply (\_ -> pure ())
              listening Nothing ([] :: [Int]) (pure (\_ -> pure [])) timeLimitsHandshake
              (AcceptedConnectionsLimit maxBound maxBound 0)
              (\connectionManager _ _ -> pure connectionManager)
          record EvReturned
          bracket (Snocket.open snock Snocket.TestFamily) (Snocket.close snock) $ \lst2 -> do
            Snocket.bind snock lst2 addr2
            Snocket.listen snock lst2
            bracket (Snocket.open snock Snocket.TestFamily) (Snocket.close snock) $ \client -> do
              Snocket.bind snock client addr3
              withAsync (Snocket.connect snock client addr2) $ \_ -> do
               (accepted, _) <- Snocket.accept snock lst2 >>= runAccept
               case accepted of
                 AcceptFailure err -> record (EvResult ("accept failure: " ++ show err))
                 Accepted fd remote -> do
                   r <- try @_ @SomeException
                          (includeInboundConnection cm maxBound fd
                             (ConnectionId { localAddress = addr2, remoteAddress = remote }))
                   record (EvResult (either show resultName r))
               threadDelay 1
               reverse <$> readTVarIO events
      where
        resultName Connected {}    = "Connected"
        resultName Disconnected {} = "Disconnected"


data ExitMode = Return | ActionError | IGFirst | AcceptError | ExternalCancellation
  deriving (Eq, Show)

-- | A single trace through the actual Server accept/admission and production
-- handshake handler. Pause admission after map publication, then let teardown
-- stop the listener. It must join admission without cancelling it; only then
-- may CM shutdown run. This complements the first-step POR schedules above.
prop_admissionWorkerJoinsBeforeShutdown :: ExitMode -> Property
prop_admissionWorkerJoinsBeforeShutdown exitMode = case traceResult True (runSimTrace (timeout 60 workerSim)) of
  Left err -> counterexample (show err) False
  Right r  -> r === Just (True, True, True, True, True)
  where
    workerSim :: forall s. IOSim s (Bool, Bool, Bool, Bool, Bool)
    workerSim = SimSnocket.withSnocket nullTracer SimSnocket.noAttenuation Map.empty $ \snock _ -> do
      worker <- newEmptyTMVarIO
      entered <- newEmptyTMVarIO
      release <- newEmptyTMVarIO
      listenerStopped <- newEmptyTMVarIO
      shutdown <- newTVarIO False
      paused <- newTVarIO False
      births <- newTVarIO (0 :: Int)
      let local = TestAddress (0 :: Int)
          remote = TestAddress 1
          cmTracer = mkTracer $ \(WithName _ ev) -> case ev of
            CM.TrIncludeConnection {} -> myThreadId >>= atomically . putTMVar worker
            CM.TrShutdown -> atomically $ writeTVar shutdown True
            CM.TrConnectionManagerCounters {} -> do
              tid <- myThreadId
              mw <- atomically $ tryReadTMVar worker
              first <- atomically $ do
                seen <- readTVar paused
                if mw == Just tid && not seen
                  then writeTVar paused True >> pure True
                  else pure False
              when first $ do
                masking <- getMaskingState
                atomically $ putTMVar entered (masking == Unmasked)
                atomically $ takeTMVar release
            _ -> pure ()
          transitions = mkTracer $ \(WithName _ (TransitionTrace _ tr)) -> case toState tr of
            UnnegotiatedSt Inbound -> atomically $ modifyTVar births (+1)
            _ -> pure ()
          transport = snock { Snocket.close = \fd -> do
            void $ atomically $ tryPutTMVar listenerStopped ()
            Snocket.close snock fd,
            Snocket.accept = \fd -> do
              first <- Snocket.accept snock fd
              pure $ Accept $ do
                (accepted, next) <- runAccept first
                let failed = Accept $ do
                      _ <- atomically $ readTMVar entered
                      pure (AcceptFailure (toException (userError "accept failure")), next)
                pure (accepted, if exitMode == AcceptError then failed else next)
            }
      bracket (Snocket.open snock Snocket.TestFamily) (Snocket.close snock) $ \listening -> do
        Snocket.bind snock listening local
        Snocket.listen snock listening
        supply <- atomically $ CM.newConnStateIdSupply (Proxy @(IOSim s))
        bracket (Snocket.open snock Snocket.TestFamily) (Snocket.close snock) $ \client -> do
          Snocket.bind snock client remote
          let server = withBidirectionalConnectionManager
                "server" simTimeouts nullTracer transitions cmTracer nullTracer Mux.nullTracers nullTracer
                (Random.mkStdGen 0) transport SimSnocket.makeFDBearer supply (\_ -> pure ())
                listening Nothing ([] :: [Int]) (pure (\_ -> pure [])) timeLimitsHandshake
                (AcceptedConnectionsLimit maxBound maxBound 0)
                (\_ _ ig -> do
                  Snocket.connect snock client local
                  original <- atomically $ readTMVar entered
                  case exitMode of
                    Return -> pure original
                    ActionError -> throwIO (userError "action failure")
                    IGFirst -> cancel ig >> atomically retry
                    _ -> atomically retry)
          withAsync server $ \scope ->
           withAsync (when (exitMode == ExternalCancellation) $
             atomically (readTMVar entered) >> cancel scope) $ \canceller -> do
            originalMask <- atomically $ readTMVar entered
            atomically $ takeTMVar listenerStopped
            threadDelay 1
            waiting <- isNothing <$> atomically (pollSTM scope)
            beforeCM <- not <$> readTVarIO shutdown
            atomically $ putTMVar release ()
            result <- waitCatch scope
            wait canceller
            let expectedExit = either (const (exitMode /= Return)) (const (exitMode == Return)) result
            n <- readTVarIO births
            stopped <- readTVarIO shutdown
            pure (waiting, beforeCM, originalMask, n == 1 && stopped, expectedExit)


--
-- Handler completion during shutdown
--

-- The transport and handshake are simulated. The server and connection
-- manager run their real admission, cleanup, and shutdown code.

-- A synchronous failure in the supplied withBuffer acquisition, after Connected.
data BufferFailure = BufferFailure deriving (Eq, Show)
instance Exception BufferFailure

data ShutdownEvent = AdmissionObserved | BufferFailed | Cleanup | SocketClosed
        | CleanupCounters | Shutdown | CMReturned | HandlerJoined | PublicationRolledBack
  deriving (Eq, Show)

data Report = Report {
    shutdownWaited :: Bool,
    admitted :: Bool,
    cleanupMasked :: Bool,
    emptyBeforeReturn :: Bool,
    closeCount :: Int,
    resultBeforeReturn :: String,
    resultAfterReturn :: String,
    resultAfterRelease :: String,
    events :: [ShutdownEvent]
  } deriving (Eq, Show)

resultName :: Maybe (Either SomeException ()) -> String
resultName Nothing = "pending"
resultName (Just (Right ())) = "normal"
resultName (Just (Left err))
  | Just BufferFailure <- fromException err = "BufferFailure"
  | otherwise = show err

-- | Direct-CM admission is explicitly joined. The full Server case uses its
-- own accept/admission worker and observes IG receiving the connection. Only
-- CM allocates handlers, mutates the map, cleans up and shuts down.
data Progress = Recover | BlockCleanup | Unpublished | FullQueue | Rollback deriving Eq

shutdownSim :: forall s. Bool -> Bool -> Progress -> IOSim s Report
shutdownSim useServer pauseCleanup progress = do
  let releaseCleanup = progress /= BlockCleanup
      failBeforePublication = progress == Unpublished
      queuePressure = progress == FullQueue
  publishGate <- newEmptyTMVarIO
  allHandlers <- newTVarIO ([] :: [Async (IOSim s) ()])
  acceptedCount <- newTVarIO (0 :: Int)
  notifiedCount <- newTVarIO (0 :: Int)
  logVar <- newTVarIO []
  closes <- newTVarIO (0 :: Int)
  handlerVar <- newEmptyTMVarIO
  failGate <- newEmptyTMVarIO
  tailEntered <- newEmptyTMVarIO
  tailRelease <- newEmptyTMVarIO
  shutdownEntered <- newEmptyTMVarIO
  stoppedGate <- newEmptyTMVarIO
  governor <- newEmptyTMVarIO
  announced <- newEmptyTMVarIO
  mux <- Mux.new Mux.nullTracers Nothing []
  controls <- traverse newTVarIO (pure Continue)
  let fixture = CH.Handle mux (pure []) controls Duplex
      record e = atomically $ modifyTVar logVar (++ [e])
      local = TestAddress 0
      remote = TestAddress 1
      key = ConnectionId local remote
      acceptOne = Accept $ do
        n <- atomically $ do
          n <- readTVar acceptedCount
          check (n < if queuePressure then 101 else 1)
          writeTVar acceptedCount (n+1)
          pure (n+1)
        let peer = TestAddress n
        pure (Accepted peer peer, acceptOne)
      transport :: Snocket (IOSim s) Addr Addr
      transport = Snocket {
        getLocalAddr = const (pure local), getRemoteAddr = pure,
        addrFamily = const TestFamily,
        open = const (fail "unexpected open"),
        openToConnect = const (fail "unexpected outbound open"),
        connect = \_ _ -> fail "unexpected connect",
        bind = \_ _ -> fail "unexpected bind",
        listen = const (fail "unexpected listen"),
        accept = const (pure acceptOne),
        close = \socket -> do
          when (socket == remote) $ do
            atomically $ modifyTVar closes (+1)
            record SocketClosed
      }
      -- Match the source's successful promise -> withBuffer ordering. The
      -- handshake and handle are fixtures; no real mux or buffer is allocated.
      handler :: ConnectionHandler Mx.InitiatorResponderMode () Addr Addr (CH.Handle Mx.InitiatorResponderMode () (ResponderContext Addr) DataFlow ByteString (IOSim s) () ()) Void () DataFlow (IOSim s)
      handler = ConnectionHandler (WithInitiatorResponderMode body body)
        where
          body _ _ writer _ _ _ withBuffer = MaskedAction $ \unmask -> do
            when queuePressure $ atomically $ readTMVar publishGate
            when failBeforePublication $ throwIO BufferFailure
            atomically $ writePromise writer (Right (HandshakeConnectionResult fixture ((), Duplex)))
            unmask $ atomically $ takeTMVar failGate
            withBuffer $ \_ -> fail "buffer callback must not run"
      cmTracer = mkTracer $ \event -> case event of
        CM.TrShutdown -> say "CM shutdown" >> record Shutdown >> atomically (putTMVar shutdownEntered ())
        CM.TrConnectionCleanup _ -> record Cleanup
        CM.TrConnectionManagerCounters _ -> do
          -- Admission also traces counters: pause only the physical handler.
          tid <- myThreadId
          mh <- atomically $ tryReadTMVar handlerVar
          case mh of
            Just h | asyncThreadId h == tid -> do
              masking <- getMaskingState
              record CleanupCounters
              atomically $ putTMVar tailEntered (masking == MaskedUninterruptible)
              when pauseCleanup $ atomically $ takeTMVar tailRelease
            _ -> pure ()
        _ -> pure ()
      transitions = mkTracer $ \(TransitionTrace _ tr) -> case toState tr of
        Known (CM.UnnegotiatedState Inbound _ h) -> do
          atomically $ do
            modifyTVar allHandlers (h :)
            void $ tryPutTMVar handlerVar h
          -- This source callback is after fork/registration and before map
          -- publication. Its exception makes modifyTMVar restore the old map.
          when (progress == Rollback) $ throwIO BufferFailure
        _ -> pure ()
  supply <- atomically $ CM.newConnStateIdSupply Proxy
  rawInfo <- newInformationChannel
  let info = rawInfo {
        InfoChannel.writeMessage = \message -> do
          InfoChannel.writeMessage rawInfo message
          modifyTVar notifiedCount (+1),
        InfoChannel.readMessages = do
          -- Let the governor's final drain finish before publication. After
          -- publication starts, require a full queue before Server drains it.
          publishing <- not . isNothing <$> tryReadTMVar publishGate
          when (queuePressure && publishing) $
            readTVar notifiedCount >>= check . (>= 100)
          InfoChannel.readMessages rawInfo
      }
  let withCM selectedHandler = CM.with CM.Arguments {
        CM.tracer = cmTracer, CM.trTracer = transitions,
        CM.ipv4Address = Nothing, CM.ipv6Address = Nothing,
        CM.addressType = const (Just IPv4Address), CM.snocket = transport,
        CM.makeBearer = MakeBearer $ \_ _ _ -> fail "unexpected bearer",
        CM.withBuffer = \_ -> record BufferFailed >> throwIO BufferFailure,
        CM.configureSocket = \_ _ -> fail "unexpected configuration",
        CM.connectionDataFlow = id, CM.prunePolicy = \_ _ _ -> Set.empty,
        CM.stdGen = Random.mkStdGen 0,
        CM.connectionsLimits = AcceptedConnectionsLimit 200 200 0,
        CM.timeWaitTimeout = 1, CM.outboundIdleTimeout = 1,
        CM.updateVersionData = \a _ -> a, CM.connStateIdSupply = supply,
        CM.classifyHandlerError = const HandshakeFailure
      } (InResponderMode info) selectedHandler
      withOwner callback
        | useServer = Server.with Server.Arguments {
            Server.sockets = local :| [], Server.snocket = transport,
            Server.tracer = mkTracer $ \e -> case e of
              Server.TrServerStopped -> say "Server stopped" >> atomically (putTMVar stoppedGate ())
              _ -> pure (),
            Server.connectionLimits = AcceptedConnectionsLimit 200 200 0,
            Server.inboundGovernorArgs = IG.Arguments {
              IG.transitionTracer = nullTracer, IG.tracer = mkTracer $ \e -> case e of
                IG.TrNewConnection {} -> atomically $ putTMVar announced ()
                _ -> pure (),
              IG.debugTracer = nullTracer, IG.connectionDataFlow = id,
              IG.infoChannel = info, IG.idleTimeout = Nothing,
              IG.withConnectionManager = withCM,
              IG.mkConnectionHandler = const handler
            }
          } (\ig _ cm -> atomically (putTMVar governor ig) >> callback cm)
        | otherwise = withCM handler callback
      owner = withOwner $ \cm -> if progress == Rollback then do
        r <- withAsync (includeInboundConnection cm 10 remote key) waitCatch
        h <- atomically $ readTMVar handlerVar
        empty <- atomically $ Map.null . CM.getConnMap <$> readState cm
        pending <- isNothing <$> atomically (pollSTM h)
        let failed = case r of
              Left err -> fromException err == Just BufferFailure
              Right _ -> False
        record PublicationRolledBack
        pure (failed && empty && pending, False, empty, 0, "pending")
       else if queuePressure then atomically retry
       else if failBeforePublication then do
        h <- atomically $ readTMVar handlerVar
        result <- waitCatch h
        empty <- atomically $ Map.null . CM.getConnMap <$> readState cm
        pure (False, False, empty, 1, resultName (Just result))
       else do
        connected <- if useServer
          then atomically (takeTMVar announced) >> threadDelay 1 >> pure True
          else do
            r <- withAsync (includeInboundConnection cm 10 remote key) wait
            pure $ case r of
              Connected actual _ _ -> actual == key
              _ -> False
        record AdmissionObserved
        state <- atomically $ CM.getConnMap <$> readState cm
        let expected = Map.singleton remote (Map.singleton (CM.LocalAddr local) (InboundIdleSt Duplex))
        h <- atomically $ readTMVar handlerVar
        pending <- isNothing <$> atomically (pollSTM h)
        atomically $ putTMVar failGate ()
        masked <- atomically $ takeTMVar tailEntered
        -- Same observation delay in both cases. No join/cancel forces the control
        -- to finish: its tracer returns immediately, so its Async can complete.
        threadDelay 1
        empty <- atomically $ Map.null . CM.getConnMap <$> readState cm
        nclose <- readTVarIO closes
        before <- resultName <$> atomically (pollSTM h)
        pure (connected && state == expected && pending, masked, empty, nclose, before)
  (waited, (ok, masked, empty, nclose, before)) <- withAsync owner $ \scope -> do
    -- Ensure admissions publish only after the consumer has exited.
    when queuePressure $ do
      atomically $ readTVar allHandlers >>= check . (== 101) . length
      atomically (readTMVar governor) >>= cancel
      atomically $ takeTMVar stoppedGate
      atomically $ putTMVar publishGate ()
    atomically $ takeTMVar shutdownEntered
    -- A separate observer releases the callback only after checking that CM
    -- cannot return while the map is empty and its historical result is absent.
    threadDelay 1
    pendingScope <- isNothing <$> atomically (pollSTM scope)
    when (pauseCleanup && releaseCleanup) $ atomically $ putTMVar tailRelease ()
    report <- if queuePressure
      then do
        outcome <- waitCatch scope
        count <- readTVarIO notifiedCount
        handlers <- readTVarIO allHandlers
        (notifications, results) <- atomically $
          (,) <$> InfoChannel.readMessages rawInfo <*> traverse pollSTM handlers
        let governorCancelled = case outcome of
              Left err -> fromException err == Just AsyncCancelled
              Right _  -> False
        unless (governorCancelled && count == 101 && null notifications
                && all (not . isNothing) results) $
          fail ("Incomplete shutdown after governor exit: " ++ show (outcome, count, length notifications))
        pure (True, False, True, 0, "pending")
      else wait scope
    pure (pendingScope == pauseCleanup, report)
  record CMReturned
  h <- atomically $ readTMVar handlerVar
  after <- resultName <$> atomically (pollSTM h)
  final <- resultName . Just <$> waitCatch h
  record HandlerJoined
  evs <- readTVarIO logVar
  actualMask <- if progress == Rollback then atomically (readTMVar tailEntered) else pure masked
  actualCloses <- readTVarIO closes
  pure (Report (waited && actualCloses == 1) ok
        (if progress == Rollback then actualMask else masked) empty nclose before after final evs)

-- Strict IOSim shutdown rejects any remaining physical thread.
prop_replay :: Bool -> Bool -> Property
prop_replay server paused =
  let observed = traceResult True (runSimTrace (timeout 10 (shutdownSim server paused Recover)))
      readiness = if paused then "pending" else "BufferFailure"
      expected = Report True True True True 1 readiness "BufferFailure" "BufferFailure"
        [AdmissionObserved, BufferFailed, Cleanup, SocketClosed,
         CleanupCounters, Shutdown, CMReturned, HandlerJoined]
  in counterexample (show observed) $ case observed of
       Right r -> r === Just expected
       Left _  -> property False

quiescentShutdownTests :: TestTree
quiescentShutdownTests = testGroup "QuiescentShutdown"
  [ testProperty "paused cleanup: CM waits for historical result" (once (prop_replay False True))
  , testProperty "no-pause control: completed result" (once (prop_replay False False))
  , testProperty "Server self-purge: empty map still waits" (once (prop_replay True True))
  , testProperty "Server self-purge control: completed result" (once (prop_replay True False))
  , testProperty "permanently blocked cleanup prevents CM return" (once (prop_blocked False))
  , testProperty "permanently blocked cleanup prevents Server return" (once (prop_blocked True))
  , testProperty "admission joins after handler exits without publishing" (once prop_unpublished)
  , testProperty "admissions join with a full queue after IG exits" (once prop_queue)
  , testProperty "pre-publication rollback retains physical handler" (once prop_rollback)
  ]

-- These are failed progress scenarios, not quiescent shutdown results. IOSim
-- detects the permanently closed gates; a wall-clock watchdog is not recovery.
prop_blocked :: Bool -> Property
prop_blocked server =
  let tr = runSimTrace (shutdownSim server True BlockCleanup)
  in case traceResult False tr of
       Left err -> counterexample (show err) $
         "Deadlock" `isInfixOf` show err .&&.
         ("CM shutdown" `elem` selectTraceEventsSay' tr)
       Right r -> counterexample (show r) False

prop_unpublished :: Property
prop_unpublished =
  case traceResult True (runSimTrace (timeout 10 (shutdownSim True False Unpublished))) of
    Right (Just report) -> counterexample (show report) $
      emptyBeforeReturn report
      && resultBeforeReturn report == "BufferFailure"
      && resultAfterReturn report == "BufferFailure"
    observed -> counterexample (show observed) False

prop_queue :: Property
prop_queue =
  case traceResult True (runSimTrace (timeout 10 (shutdownSim True False FullQueue))) of
    Right (Just _) -> property True
    observed -> counterexample (show observed) False

prop_rollback :: Property
prop_rollback =
  let tr = runSimTrace (shutdownSim False False Rollback)
      expected = Report True True True True 0 "pending" "AsyncCancelled" "AsyncCancelled"
        [PublicationRolledBack, Shutdown, Cleanup, SocketClosed,
         CleanupCounters, CMReturned, HandlerJoined]
  in case traceResult True tr of
       Left err -> counterexample (show err) False
       Right r -> r === expected


--
-- Utils
--

(/\) :: (a -> Bool) -> (a -> Bool) -> (a -> Bool)
(/\) f g = getAll . ((All . f) <> (All . g))

infixr 3 /\
