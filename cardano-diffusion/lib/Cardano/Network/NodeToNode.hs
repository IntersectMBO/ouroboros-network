{-# LANGUAGE CPP                   #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE NumericUnderscores    #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE TypeApplications      #-}
{-# LANGUAGE TypeFamilies          #-}

-- | This is the starting point for a module that will bring together the
-- overall node to node protocol, as a collection of mini-protocols.
--
module Cardano.Network.NodeToNode
  ( nodeToNodeProtocols
  , NodeToNodeProtocols (..)
  , NodeToNodeProtocolsWithExpandedCtx
  , NodeToNodeProtocolsWithMinimalCtx
  , MiniProtocolParameters (..)
  , chainSyncProtocolLimits
  , blockFetchProtocolLimits
  , txSubmissionProtocolLimits
  , keepAliveProtocolLimits
  , peerSharingProtocolLimits
  , perasCertDiffusionProtocolLimits
  , perasVoteDiffusionProtocolLimits
  , maxCertSize
  , maxVoteSize
  , mkDefaultMiniProtocolParameters
  , NodeTxSubmissionConfig (..)
  , mkNodeTxDecisionPolicy
  , TxOutboundVersion (..)
  , txOutboundVersion
  , txSubmissionConfigForVersion
  , txSubmissionMaxUnacknowledgedTxIdsV1
  , NodeToNodeVersion (..)
  , NodeToNodeVersionData (..)
  , NetworkConnectTracers (..)
  , nullNetworkConnectTracers
  , connectTo
  , AcceptedConnectionsLimit (..)
  , ntnDataFlow
  , addSafetyMargin
    -- * P2P Governor
  , PeerAdvertise (..)
  , PeerSelectionTargets (..)
    -- * Subscription Workers
    -- ** Versions
  , Versions (..)
  , DiffusionMode (..)
  , simpleSingletonVersions
  , foldMapVersions
  , combineVersions
    -- *** Codecs
  , nodeToNodeHandshakeCodec
  , nodeToNodeVersionCodec
  , nodeToNodeVersionDataCodec
    -- * Re-exports
  , ExpandedInitiatorContext (..)
  , MinimalInitiatorContext (..)
  , ResponderContext (..)
  , ConnectionId (..)
  , ControlMessage (..)
  , ControlMessageSTM
  , RemoteAddress
  , RemoteConnectionId
  , IsBigLedgerPeer (..)
  , NumTxIdsToAck (..)
  , TxSubmissionConfig (..)
  , TxSubmissionLogicVersion (..)
  , defaultTxSubmissionConfigV1
  , defaultTxSubmissionConfigV2
  , ProtocolLimitFailure
  , Handshake
  , Socket
    -- ** Exceptions
  , ExceptionInHandler (..)
    -- ** Traces
  , AcceptConnectionsPolicyTrace (..)
  , TraceSendRecv (..)
    -- * For Consensus ThreadNet Tests
  , chainSyncMiniProtocolNum
  , blockFetchMiniProtocolNum
  , txSubmissionMiniProtocolNum
  , keepAliveMiniProtocolNum
  , peerSharingMiniProtocolNum
  , perasCertDiffusionMiniProtocolNum
  , perasVoteDiffusionMiniProtocolNum
  ) where

import Control.DeepSeq (NFData)
import Control.Exception (SomeException)

import Data.ByteString.Lazy qualified as BL
import Data.Foldable (traverse_)
import Data.Set (Set)
import Data.Word

import Network.Mux qualified as Mx
#if !defined(wasm32_HOST_ARCH)
import Network.Socket (Socket, StructLinger (..))
#else
import Network.Socket (Socket)
#endif
import Network.Socket qualified as Socket

import Cardano.Base.FeatureFlags (CardanoFeatureFlag (..))

import Cardano.Network.NodeToNode.Version
import Cardano.Network.PeerSelection.PeerTrustable (PeerTrustable)
import Cardano.Network.Protocol.Handshake.Codec

import Ouroboros.Network.ConnectionManager.Types (DataFlow (..),
           ExceptionInHandler (..))
import Ouroboros.Network.Context
import Ouroboros.Network.ControlMessage (ControlMessage (..))
import Ouroboros.Network.Driver (TraceSendRecv (..))
import Ouroboros.Network.Driver.Limits (ProtocolLimitFailure (..))
import Ouroboros.Network.Mux
import Ouroboros.Network.PeerSelection.Governor.Types
           (PeerSelectionTargets (..))
import Ouroboros.Network.PeerSelection.PeerAdvertise (PeerAdvertise (..))
import Ouroboros.Network.PeerSelection.PeerSharing (PeerSharing (..))
import Ouroboros.Network.Protocol.Handshake.Type
import Ouroboros.Network.Protocol.Handshake.Version hiding (Accept)
import Ouroboros.Network.Protocol.Limits (smallByteLimit)
import Ouroboros.Network.Protocol.ObjectDiffusion.Type
           (NumObjectsUnacknowledged)
import Ouroboros.Network.Protocol.TxSubmission2.Type (NumTxIdsToAck (..),
           NumTxIdsToReq (..))
import Ouroboros.Network.Server.RateLimiting
import Ouroboros.Network.SizeInBytes
import Ouroboros.Network.Snocket
import Ouroboros.Network.Socket
import Ouroboros.Network.TxSubmission.Inbound.V1 (defaultTxSubmissionConfigV1)
import Ouroboros.Network.TxSubmission.Inbound.V2.Policy
           (TxSubmissionConfig (..), defaultTxSubmissionConfigV2, max_TX_SIZE)
import Ouroboros.Network.TxSubmission.Inbound.V2.Policy qualified as V2
import Ouroboros.Network.TxSubmission.Inbound.V2.Types
           (TxSubmissionLogicVersion (..))
import Ouroboros.Network.TxSubmission.Outbound (TxOutboundVersion (..))


data NodeToNodeProtocols appType initiatorCtx responderCtx bytes m a b = NodeToNodeProtocols {
    -- | chain-sync mini-protocol
    --
    chainSyncProtocol          :: RunMiniProtocol appType initiatorCtx responderCtx bytes m a b,

    -- | block-fetch mini-protocol
    --
    blockFetchProtocol         :: RunMiniProtocol appType initiatorCtx responderCtx bytes m a b,

    -- | tx-submission mini-protocol
    --
    txSubmissionProtocol       :: RunMiniProtocol appType initiatorCtx responderCtx bytes m a b,

    -- | Peras certificate diffusion mini-protocol
    --
    perasCertDiffusionProtocol :: RunMiniProtocol appType initiatorCtx responderCtx bytes m a b,

    -- | Peras vote diffusion mini-protocol
    --
    perasVoteDiffusionProtocol :: RunMiniProtocol appType initiatorCtx responderCtx bytes m a b,

    -- | keep-alive mini-protocol
    --
    keepAliveProtocol          :: RunMiniProtocol appType initiatorCtx responderCtx bytes m a b,

    -- | peer sharing mini-protocol
    --
    peerSharingProtocol        :: RunMiniProtocol appType initiatorCtx responderCtx bytes m a b
}

type NodeToNodeProtocolsWithExpandedCtx appType ntnAddr bytes m a b =
    NodeToNodeProtocols appType (ExpandedInitiatorContext ntnAddr PeerTrustable m) (ResponderContext ntnAddr) bytes m a b
type NodeToNodeProtocolsWithMinimalCtx  appType ntnAddr bytes m a b =
    NodeToNodeProtocols appType (MinimalInitiatorContext ntnAddr)  (ResponderContext ntnAddr) bytes m a b


-- | Configuration values needed to instrument mini-protocol limits.  This node
-- wide configuration.  Per connection values for some protocols (e.g.
-- tx-submission) will depend on both configuration and negotiated version.
--
data MiniProtocolParameters = MiniProtocolParameters {
      chainSyncPipeliningHighMark                :: !Word16,
      -- ^ high threshold for pipelining (we will never exceed that many
      -- messages pipelined).

      chainSyncPipeliningLowMark                 :: !Word16,
      -- ^ low threshold: if we hit the 'chainSyncPipeliningHighMark' we will
      -- listen for responses until there are at most
      -- 'chainSyncPipeliningLowMark' pipelined message
      --
      -- Must be smaller than 'chainSyncPipeliningHighMark'.
      --
      -- Note: 'chainSyncPipeliningLowMark' and 'chainSyncPipeliningLowMark'
      -- are passed to 'pipelineDecisionLowHighMark'.

      blockFetchPipeliningMax                    :: !Word16,
      -- ^ maximal number of pipelined messages in 'block-fetch' mini-protocol.
      --
      -- Keep this below 800 for a typical request size to a peer with the
      -- default 72088 bytes responder ingress mux queue limit (see
      -- `blockFetchProtocolLimits`).

      txSubmissionLogicVersion                   :: !TxSubmissionLogicVersion,
      -- ^ tx-submission logic version used by the node.  It also selects the
      -- connections' `TxSubmissionConfig`, see `txSubmissionConfigForVersion`.

      nodeTxSubmissionConfig                     :: !NodeTxSubmissionConfig,
      -- ^ the node's tx-submission settings, e.g. from its configuration.
      -- A connection's `TxSubmissionConfig` is
      -- `txSubmissionConfigForVersion` of its negotiated `NodeToNodeVersion`;
      -- the node's `TxDecisionPolicy` is computed by `mkNodeTxDecisionPolicy`.

      perasCertDiffusionMaxObjectsUnacknowledged :: !NumObjectsUnacknowledged,
      -- ^ Maximum number of PerasCerts in the outbound peer's outstanding FIFO.
      --
      -- This indirectly limits the number of pipelined requests from the inbound peer:
      -- the inbound peer can only request @n@ new IDs if the execution of preceding
      -- requests would result in at least @n@ empty seats in the FIFO.
      --
      -- In the worst case:
      --
      --   * The inbound peer requests IDs and objects one by one.
      --   * The inbound peer is aware of @perasCertDiffusionMaxObjectsUnacknowledged@ IDs for objects
      --     it hasn't requested yet (i.e., the FIFO is full).
      --
      -- Then, the inbound peer can pipeline at most @perasCertDiffusionMaxObjectsUnacknowledged@
      -- requests for one object each (with a known ID), and up to
      -- @perasCertDiffusionMaxObjectsUnacknowledged@ requests for one new ID each.
      --
      -- So, the theoretical maximum pipeline size is
      -- @2 * perasCertDiffusionMaxObjectsUnacknowledged@, but in practice the pipeline size will
      -- be much smaller, as the inbound peer typically batches requests.

      perasVoteDiffusionMaxObjectsUnacknowledged :: !NumObjectsUnacknowledged
      -- ^ Maximum number of PerasVotes in the outbound peer's outstanding FIFO.
      -- See comment on 'perasCertDiffusionMaxObjectsUnacknowledged' for more details to
      -- understand why this indirectly limits the number of pipelined requests.
    }


-- | The node's tx-submission settings, e.g. from its configuration, before
-- they are applied to a connection's negotiated `NodeToNodeVersion` (see
-- `txSubmissionConfigForVersion`).  They are not validated:
-- `mkNodeTxDecisionPolicy` checks them.
--
-- NOTE: the values are only used by `TxSubmissionLogicV2` from
-- `NodeToNodeV_16`; with `TxSubmissionLogicV1`, or before `NodeToNodeV_16`,
-- `defaultTxSubmissionConfigV1` is used instead.
--
data NodeTxSubmissionConfig =
    NodeTxSubmissionConfig {
      maxNumUnacknowledgedTxIds :: !NumTxIdsToAck,
      -- ^ Maximum number of unacknowledged txids.
      --
      -- When pipelining separate messages to request each body, acknowledge
      -- its txid and request a new txid, keep this at or below 1,242 to fit
      -- a full window in the peer's default 72,088-byte initiator ingress
      -- queue (see 'txSubmissionProtocolLimits').

      maxNumTxIdsToRequest      :: !NumTxIdsToReq
      -- ^ maximum number of txids an inbound client can request at a time.
    }
  deriving (Eq, Show)


-- | The default `MiniProtocolParameters` with the node's tx-submission
-- settings, e.g. from its configuration.
--
mkDefaultMiniProtocolParameters :: TxSubmissionLogicVersion
                                -> NodeTxSubmissionConfig
                                -> MiniProtocolParameters
mkDefaultMiniProtocolParameters txSubmissionLogicVersion nodeTxSubmissionConfig = MiniProtocolParameters {
      chainSyncPipeliningLowMark      = 200
    , chainSyncPipeliningHighMark     = 300
    , blockFetchPipeliningMax         = 100
    , txSubmissionLogicVersion
    , nodeTxSubmissionConfig
    -- | TODO: this value is still being discussed.
    -- See https://github.com/tweag/cardano-peras/issues/97 for reference.
    , perasCertDiffusionMaxObjectsUnacknowledged = 10
    -- | TODO: this value is still being discussed.
    -- See https://github.com/tweag/cardano-peras/issues/97 for reference.
    , perasVoteDiffusionMaxObjectsUnacknowledged = 50
  }

-- | Make an 'OuroborosApplication' for the bundle of mini-protocols that
-- make up the overall node-to-node protocol.
--
-- This function specifies the wire format protocol numbers.
--
-- The application specific protocol numbers start from 2.  The
-- @'MiniProtocolNum' 0@ is reserved for the 'Handshake' protocol, while
-- @'MiniProtocolNum' 1@ is reserved for DeltaQ messages.
-- 'Handshake' protocol is not included in 'NodeToNodeProtocols' as it runs
-- before mux is started but it reusing 'MuxBearer' to send and receive
-- messages.  Only when the handshake protocol succeeds, we will know which
-- protocols to run / multiplex.
--
-- These are chosen to not overlap with the node to client protocol numbers (and
-- the handshake protocol number).  This is not essential for correctness, but
-- is helpful to allow a single shared implementation of tools that can analyse
-- both protocols, e.g.  wireshark plugins.
--
nodeToNodeProtocols
  :: Set CardanoFeatureFlag
  -> MiniProtocolParameters
  -> NodeToNodeProtocols muxMode initiatorCtx responderCtx bytes m a b
  -> NodeToNodeVersion
  -- ^ negotiated version number
  -> NodeToNodeVersionData
  -- ^ negotiated version data
  -> OuroborosBundle muxMode initiatorCtx responderCtx bytes m a b
nodeToNodeProtocols _featureFlags miniProtocolParameters protocols
                    version NodeToNodeVersionData { peerSharing, perasSupport }
                    =
    TemperatureBundle
      -- Hot protocols: 'chain-sync', 'block-fetch' and 'tx-submission'.
      (WithHot $
        case protocols of
          NodeToNodeProtocols { chainSyncProtocol,
                                blockFetchProtocol,
                                txSubmissionProtocol,
                                perasCertDiffusionProtocol,
                                perasVoteDiffusionProtocol
                              } ->
            [ MiniProtocol {
                miniProtocolNum    = chainSyncMiniProtocolNum,
                miniProtocolStart  = StartOnDemand,
                miniProtocolLimits = chainSyncProtocolLimits version miniProtocolParameters,
                miniProtocolRun    = chainSyncProtocol
              }
            , MiniProtocol {
                miniProtocolNum    = blockFetchMiniProtocolNum,
                miniProtocolStart  = StartOnDemand,
                miniProtocolLimits = blockFetchProtocolLimits version miniProtocolParameters,
                miniProtocolRun    = blockFetchProtocol
              }
            , MiniProtocol {
                miniProtocolNum    = txSubmissionMiniProtocolNum,
                miniProtocolStart  = StartOnDemand,
                miniProtocolLimits = txSubmissionProtocolLimits version miniProtocolParameters,
                miniProtocolRun    = txSubmissionProtocol
              }
            ]
              <> case perasSupport of
                   PerasSupported   -> perasMiniProtocols
                   PerasUnsupported -> mempty
           where
             perasMiniProtocols =
               [ MiniProtocol {
                   miniProtocolNum    = perasCertDiffusionMiniProtocolNum,
                   miniProtocolStart  = StartOnDemand,
                   miniProtocolLimits = perasCertDiffusionProtocolLimits version miniProtocolParameters,
                   miniProtocolRun    = perasCertDiffusionProtocol
                 }
               , MiniProtocol {
                   miniProtocolNum    = perasVoteDiffusionMiniProtocolNum,
                   miniProtocolStart  = StartOnDemand,
                   miniProtocolLimits = perasVoteDiffusionProtocolLimits version miniProtocolParameters,
                   miniProtocolRun    = perasVoteDiffusionProtocol
                 }
               ])

      -- Warm protocols: reserved for 'tip-sample'.
      (WithWarm [])

      -- Established protocols: 'keep-alive'.
      (WithEstablished $
        case protocols of
          NodeToNodeProtocols { keepAliveProtocol,
                                peerSharingProtocol } ->
              MiniProtocol {
                miniProtocolNum    = keepAliveMiniProtocolNum,
                miniProtocolStart  = StartOnDemandAny,
                miniProtocolLimits = keepAliveProtocolLimits version miniProtocolParameters,
                miniProtocolRun    = keepAliveProtocol
              }
            : case peerSharing of
                PeerSharingEnabled ->
                  [ MiniProtocol {
                      miniProtocolNum    = peerSharingMiniProtocolNum,
                      miniProtocolStart  = StartOnDemand,
                      miniProtocolLimits = peerSharingProtocolLimits version miniProtocolParameters,
                      miniProtocolRun    = peerSharingProtocol
                    }
                  ]
                PeerSharingDisabled ->
                  []
      )

addSafetyMargin :: Int -> Int
addSafetyMargin x = x + x `div` 10

-- | Select `TxOutboundVersion` based on `NodeToNodeVersion`.
--
txOutboundVersion :: NodeToNodeVersion -> TxOutboundVersion
txOutboundVersion v | v < NodeToNodeV_16 = TxOutboundV_1
                    | otherwise          = TxOutboundV_2

-- | Maximum number of unacknowledged txids before `NodeToNodeV_16`
-- (`TxOutboundV_1`).  It is a protocol parameter shared by both sides: the
-- outbound side terminates the connection if the inbound side exceeds it,
-- thus it must not be changed.
--
txSubmissionMaxUnacknowledgedTxIdsV1 :: NumTxIdsToAck
txSubmissionMaxUnacknowledgedTxIdsV1 = 10

-- | `TxSubmissionConfig` of a connection, for its negotiated
-- `NodeToNodeVersion`, used by both its inbound and outbound sides:
--
-- * with `TxSubmissionLogicV1`, or before `NodeToNodeV_16`:
--   `defaultTxSubmissionConfigV1` (whose window is the protocol parameter
--   `txSubmissionMaxUnacknowledgedTxIdsV1`);
-- * otherwise the node's settings (`nodeTxSubmissionConfig`).
--
txSubmissionConfigForVersion :: NodeToNodeVersion
                             -> MiniProtocolParameters
                             -> TxSubmissionConfig
txSubmissionConfigForVersion
  version
  MiniProtocolParameters {
    txSubmissionLogicVersion,
    nodeTxSubmissionConfig =
      NodeTxSubmissionConfig {
        maxNumUnacknowledgedTxIds,
        maxNumTxIdsToRequest
    }
  }
  =
    case (txOutboundVersion version, txSubmissionLogicVersion) of
      (_, TxSubmissionLogicV1) -> defaultTxSubmissionConfigV1
      (TxOutboundV_1, _)       -> defaultTxSubmissionConfigV1
      (TxOutboundV_2, _)       -> TxSubmissionConfig {
                                    maxNumUnacknowledgedTxIds,
                                    maxNumTxIdsToRequest
                                  }

-- | Compute the node's `TxDecisionPolicy` from its tx-submission settings,
-- and check that it is sane for the `TxSubmissionConfig` of every
-- `NodeToNodeVersion`, i.e. for every connection whatever version it
-- negotiates (see `mkDefaultMiniProtocolParameters`).  The node should report
-- a `Left` and halt.
--
-- The connections' configs can differ from the node's settings, e.g. before
-- `NodeToNodeV_16` the window is the protocol parameter
-- `txSubmissionMaxUnacknowledgedTxIdsV1`, and the size limit of a body batch
-- depends on the window (see `V2.saneTxDecisionPolicy`).
--
mkNodeTxDecisionPolicy :: MiniProtocolParameters
                       -> Either V2.TxConfigurationError V2.TxDecisionPolicy
mkNodeTxDecisionPolicy params = do
    -- the node's settings, as used from `NodeToNodeV_16`
    policy <- V2.mkTxDecisionPolicy $
                txSubmissionConfigForVersion
                  maxBound
                  params
    policy <$ traverse_ (V2.saneTxDecisionPolicy policy
                          . (`txSubmissionConfigForVersion` params))
                        [minBound .. maxBound]

chainSyncProtocolLimits
  , blockFetchProtocolLimits
  , txSubmissionProtocolLimits
  , keepAliveProtocolLimits
  , peerSharingProtocolLimits
  , perasCertDiffusionProtocolLimits
  , perasVoteDiffusionProtocolLimits
  :: NodeToNodeVersion -> MiniProtocolParameters -> DirectionalLimits

chainSyncProtocolLimits _v MiniProtocolParameters { chainSyncPipeliningHighMark } =
  DirectionalLimits {
    initiatorLimits = MiniProtocolLimits {
        -- The largest message over ChainSync is @MsgRollForward@ which mainly
        -- consists of a BlockHeader.
        -- TODO: 1400 comes from maxBlockHeaderSize in genesis, but should come
        -- from consensus rather than being hard coded.
        maximumIngressQueue = addSafetyMargin $
          fromIntegral chainSyncPipeliningHighMark * 1400
      },
    responderLimits = MiniProtocolLimits {
        -- The largest `chain-sync` message is `MsgFindIntersect`, other messages
        -- are much smaller, although they can be pipelined, it's hard to reach
        -- `smallByteLimit`, e.g. one needs to pipeline over 36k
        -- `MsgRequestNext` messages to reach `smallByteLimit`.
        maximumIngressQueue = addSafetyMargin $ fromIntegral smallByteLimit
      }
  }

blockFetchProtocolLimits _v MiniProtocolParameters { blockFetchPipeliningMax } =
  DirectionalLimits {
    initiatorLimits = MiniProtocolLimits {
        -- block-fetch client can pipeline at most 'blockFetchPipeliningMax'
        -- blocks.  This is currently hard coded in
        -- 'Ouroboros.Network.BlockFetch.blockFetchLogic' (where
        -- @maxInFlightReqsPerPeer = 100@ is specified).  In the future the
        -- block fetch client will count bytes rather than blocks.  By far the
        -- largest (and the only pipelined message) in 'block-fetch' protocol
        -- is 'MsgBlock'.  Current block size limit is 88kiB and
        -- `blockFetchPipeliningMax` below is set to `100`.  This means that
        -- overall queue limit must be:
        --
        --   ```
        --   100 * 88kiB = 8.8MiB
        --   ```
        --
        -- In the byron era this limit was set to `10 * 2MiB`, we keep the more
        -- relaxed limit here.
        --
        maximumIngressQueue = addSafetyMargin $
          (10 * 2_097_154 :: Int)
          `max`
          (fromIntegral blockFetchPipeliningMax * 90_112)
      },
    responderLimits = MiniProtocolLimits {
        maximumIngressQueue =
          addSafetyMargin $
            -- 65_535B + safety margin = 72_088B
            fromIntegral smallByteLimit
            `max`
            -- pipelined MsgRequestRange: `100 * 90B = 9kB < 64kB`
            (fromIntegral blockFetchPipeliningMax * 90)
      }
  }

txSubmissionProtocolLimits v params =
  DirectionalLimits {
    -- tx-submission outbound limits
    initiatorLimits = MiniProtocolLimits {
        -- A singleton 'MsgRequestTxs' adds 4 bytes to the encoded txid.
        -- Separate 'MsgRequestTxIds' messages to acknowledge one txid and
        -- request one new txid take 5 bytes each. The three messages use
        -- 58 bytes at the 44-byte bound V2.max_TXID_SIZE (1,242 fit).
        maximumIngressQueue = addSafetyMargin $ fromIntegral smallByteLimit
      },
    -- tx-submission inbound limits
    responderLimits = MiniProtocolLimits {
        -- tx-submission server can pipeline both 'MsgRequestTxIds' and
        -- 'MsgRequestTx'. This means that there can be many
        -- 'MsgReplyTxIds', 'MsgReplyTxs' messages in an inbound queue (their
        -- sizes are strictly greater than the corresponding request
        -- messages).
        --
        -- Each 'MsgRequestTx' can contain at max @maxTxIdsToRequest = 3@
        -- (defined in -- 'Ouroboros.Network.TxSubmission.Inbound.txSubmissionInbound')
        --
        -- With 'TxSubmissionLogicV1', each 'MsgRequestTx' requests at most
        -- @maxNumTxsToRequest@ txs, by default @2@
        -- ('Ouroboros.Network.TxSubmission.Inbound.V1.defaultMaxNumTxsToRequest'),
        -- and never more than
        -- 'Ouroboros.Network.TxSubmission.Inbound.V1.maxSaneNumTxsToRequest'.
        --
        -- The 'txSubmissionInBound' server can at most put `100`
        -- unacknowledged transactions.  It also pipelines both 'MsgRequestTx`
        -- and `MsgRequestTx` in turn. This means that the inbound queue can
        -- have at most `100` `MsgRequestTxIds` and `MsgRequestTx` which will
        -- contain a single `TxId` / `Tx`.
        --
        -- The upper bound of size of a single transaction is 64k, while the
        -- size of `TxId` is `34` bytes (`type TxId = Hash Tx`).
        --
        -- Ingress side of `txSubmissinInbound`
        --
        -- - 'MsgReplyTxs' carrying a single `TxId`:
        -- ```
        --    1  -- encodeListLen 2
        --  + 1  -- encodeWord 1
        --  + 1  -- encodeListLenIndef
        --  + 1  -- encodeListLen 2
        --  + 34 -- encode 'TxId'
        --  + 5  -- encodeWord32 (size of tx)
        --  + 1  -- encodeBreak
        --  = 44
        -- ```
        -- - 'MsgReplyTx' carrying a single 'Tx':
        -- ```
        --    1      -- encodeListLen 2
        --  + 1      -- encodeWord 3
        --  + 1      -- encodeListLenIndef
        --  + 65_536 -- 64kiB transaction
        --  + 1      -- encodeBreak
        --  = 65_540
        -- ```
        --
        -- The maximum number of unacknowledged txids is given by
        -- `txSubmissionConfigForVersion`.  For the default value of '10' the
        -- upper bound is
        -- `10 * (44 + 65_540) = 655_840`, we add 10% as a safety margin.
        --
        maximumIngressQueue = addSafetyMargin $
            fromIntegral maxUnacknowledgedTxIds * (44 + fromIntegral @SizeInBytes @Int max_TX_SIZE)
      }
  }
  where
    maxUnacknowledgedTxIds =
      V2.maxNumUnacknowledgedTxIds
        (txSubmissionConfigForVersion v params)

keepAliveProtocolLimits _v _ =
  symmetricLimits MiniProtocolLimits {
      -- One small outstanding message.
      maximumIngressQueue = addSafetyMargin 1280
    }

peerSharingProtocolLimits _v _ =
  DirectionalLimits {
    initiatorLimits = MiniProtocolLimits {
        -- This protocol does not need to be pipelined and a peer can only ask
        -- for a maximum of 255 peers each time. Hence a reply can have up to
        -- 255 IP (IPv4 or IPv6) addresses so 255 * 16 = 4080. TCP has an initial
        -- window size of 4 and a TCP segment is 1440, which gives us 4 * 1440 =
        -- 5760 bytes to fit into a single RTT. So setting the maximum ingress
        -- queue to be a single RTT should be enough to cover for CBOR overhead.
        maximumIngressQueue = 4 * 1440
      },
    responderLimits = MiniProtocolLimits {
        -- The server receives `MsgShareRequest` (at most 4 bytes) or `MsgDone`,
        -- one TCP segment is enough.
        maximumIngressQueue = addSafetyMargin 1440
      }
  }

-- | Diffusion budget for a CBOR-encoded Peras certificate, excluding the
-- Object Diffusion message envelope. This allows 10% above consensus's current
-- @dijkstraPerasMaxCertSize@ forging budget of 40,000 bytes. Revisit this budget
-- when that limit or the encoding changes; it is not a cryptographic maximum.
--
-- TODO: Import @dijkstraPerasMaxCertSize@ from cardano-base once
-- https://github.com/IntersectMBO/cardano-base/pull/701 is merged.
maxCertSize :: SizeInBytes
maxCertSize = 44_000

-- | Conservative diffusion budget for a CBOR-encoded Peras vote, excluding the
-- Object Diffusion message envelope. This retains the provisional 1 kB budget;
-- it is not a maximum derived from the cryptographic scheme.
maxVoteSize :: SizeInBytes
maxVoteSize = 1_000

perasCertDiffusionProtocolLimits _v MiniProtocolParameters { perasCertDiffusionMaxObjectsUnacknowledged } =
  symmetricLimits MiniProtocolLimits {
      -- The reasoning here is very similar to the responder side of
      -- 'txSubmissionProtocolLimits'.
      --
      -- The 10% margin also covers ID replies, CBOR framing and control
      -- messages, which are small compared to the object size budget.
      --
      -- The same limit is enough for the responder, which receives only
      -- pipelined requests: per cert id ≤ 9 B (`MsgRequestObjectIds`)
      -- + 4 B (`MsgRequestObjects`) + 9 B (`PerasRoundNo`), i.e. 22 B < 20 KB.
      maximumIngressQueue = addSafetyMargin $
        fromIntegral perasCertDiffusionMaxObjectsUnacknowledged
          * fromIntegral maxCertSize
    }

perasVoteDiffusionProtocolLimits _v MiniProtocolParameters { perasVoteDiffusionMaxObjectsUnacknowledged } =
  symmetricLimits MiniProtocolLimits {
      -- As for certificates, the margin covers ID replies and CBOR framing.
      --
      -- The same limit is enough for the responder, which receives only
      -- pipelined requests: per object id ≤ 9 B (`MsgRequestObjectIds`)
      -- + 4 B (`MsgRequestObjects`) + 13 B (`PerasVoteId`), i.e. 26 B < 1 KB.
      maximumIngressQueue = addSafetyMargin $
        fromIntegral perasVoteDiffusionMaxObjectsUnacknowledged
          * fromIntegral maxVoteSize
    }

chainSyncMiniProtocolNum :: MiniProtocolNum
chainSyncMiniProtocolNum = MiniProtocolNum 2

blockFetchMiniProtocolNum :: MiniProtocolNum
blockFetchMiniProtocolNum = MiniProtocolNum 3

txSubmissionMiniProtocolNum :: MiniProtocolNum
txSubmissionMiniProtocolNum = MiniProtocolNum 4

keepAliveMiniProtocolNum :: MiniProtocolNum
keepAliveMiniProtocolNum = MiniProtocolNum 8

peerSharingMiniProtocolNum :: MiniProtocolNum
peerSharingMiniProtocolNum = MiniProtocolNum 10

perasCertDiffusionMiniProtocolNum :: MiniProtocolNum
perasCertDiffusionMiniProtocolNum = MiniProtocolNum 16

perasVoteDiffusionMiniProtocolNum :: MiniProtocolNum
perasVoteDiffusionMiniProtocolNum = MiniProtocolNum 17

-- | A specialised version of @'Ouroboros.Network.Socket.connectToNode'@.
--
connectTo
  :: ( NFData a
     , NFData b
     )
  => Snocket IO Socket.Socket Socket.SockAddr
  -> NetworkConnectTracers IO Socket.SockAddr NodeToNodeVersion
  -> Versions NodeToNodeVersion
              NodeToNodeVersionData
              (OuroborosApplicationWithMinimalCtx
                 Mx.InitiatorMode Socket.SockAddr BL.ByteString IO a b)
  -> Maybe Socket.SockAddr
  -> Socket.SockAddr
  -> IO (Either SomeException (Either a b))
#if !defined(wasm32_HOST_ARCH)
connectTo sn tr versions local remote =
    connectToNode sn makeSocketBearer
                  ConnectToArgs {
                    ctaHandshakeCodec      = nodeToNodeHandshakeCodec,
                    ctaHandshakeTimeLimits = timeLimitsHandshake,
                    ctaVersionDataCodec    = nodeToNodeVersionDataCodec,
                    ctaConnectTracers      = tr,
                    ctaHandshakeCallbacks  = HandshakeCallbacks acceptableVersion queryVersion
                  }
                  configureOutboundSocket
                  versions
                  (const Unidirectional)
                  local
                  remote
  where
    configureOutboundSocket :: Socket -> IO ()
    configureOutboundSocket sock = do
        Socket.setSocketOption sock Socket.NoDelay 1
        Socket.setSockOpt sock Socket.Linger
                              (StructLinger { sl_onoff  = 1,
                                              sl_linger = 0 })
#else
connectTo _ _ = error "connecTo not supported in wasm"
#endif

-- | Node-To-Node protocol connections which negotiated
-- `InitiatorAndResponderDiffusionMode` are `Duplex`.
--
ntnDataFlow :: NodeToNodeVersionData -> DataFlow
ntnDataFlow NodeToNodeVersionData { diffusionMode } =
  case diffusionMode of
    InitiatorAndResponderDiffusionMode -> Duplex
    InitiatorOnlyDiffusionMode         -> Unidirectional
