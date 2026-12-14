-- | KeepAlive types whose internals only "Ouroboros.Network.KeepAlive" and
-- "Ouroboros.Network.KeepAlive.Registry" may see. Not exposed: the public
-- modules export 'KeepAliveClientContext' and 'KeepAliveRttReader' abstractly.
module Ouroboros.Network.KeepAlive.Types
  ( KeepAliveRtt (..)
  , KeepAliveRttState (..)
  , KeepAliveRttReader (..)
  , KeepAliveClientContext (..)
  ) where

import Data.Map (Map)

import Control.Concurrent.Class.MonadSTM.Strict
import Control.Monad.Class.MonadTime.SI

import Ouroboros.Network.ControlMessage (ControlMessageSTM)
import Ouroboros.Network.DeltaQ

-- | The latest successfully completed KeepAlive exchange, before smoothing or
-- consumer-specific headroom. Published as one observation, independently of
-- tracing. Rationale: @docs/keepalive-rtt.md#observation@.
data KeepAliveRtt = KeepAliveRtt {
       rttDuration    :: !DiffTime,
       -- ^ Raw elapsed seconds between starting the probe and its successful
       -- response continuation. This includes local channel/driver overhead.
       rttCompletedAt :: !Time
       -- ^ Monotonic time observed on entering the successful continuation.
     }
  deriving (Eq, Show)

-- | Internal lifetime state. Retirement is permanent, including for a producer
-- context retained after its bracket has ended: from then on the context's
-- 'keepAliveCntrlMsgSTM' returns 'Terminate'.
data KeepAliveRttState = RttActive !(Maybe KeepAliveRtt) | RttRetired

-- | Read-only handle pinned to one KeepAlive registration. It never follows a
-- replacement registration at the same peer key. Reads return 'Nothing' before
-- the first success and after retirement.
-- Rationale: @docs/keepalive-rtt.md#connection-lifetime@.
newtype KeepAliveRttReader m =
    KeepAliveRttReader (StrictTVar m KeepAliveRttState)

-- | Producer context allocated by 'bracketKeepAliveClientWithRtt'. Its RTT cell
-- shares that registration's lifetime; the GSV map retains its existing
-- BlockFetch coordination semantics.
data KeepAliveClientContext peer m = KeepAliveClientContext {
       keepAlivePeer        :: !peer,
       -- ^ The peer this registration was made for.
       keepAliveGsvContext  :: !(StrictTVar m (Map peer PeerGSV)),
       -- ^ Existing shared GSV state used by the KeepAlive client.
       keepAliveCntrlMsgSTM :: !(ControlMessageSTM m),
       -- ^ The connection's control message until the registration is
       -- retired, and 'Terminate' after. The client accepts samples only until
       -- it returns 'Terminate', so a client which outlives its registration
       -- publishes nothing and ends.
       keepAliveRttState    :: !(StrictTVar m KeepAliveRttState)
       -- ^ Private observation/lifetime cell; consumers receive only a reader.
     }
