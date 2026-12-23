{-# LANGUAGE CPP                   #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE NumericUnderscores    #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE ScopedTypeVariables   #-}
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
import Network.Mux.Types (msHeaderLength)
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
import Ouroboros.Network.SizeInBytes (SizeInBytes)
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
      -- A peer using the default 'chainSyncProtocolLimits' can queue 7,214
      -- separately framed MsgRequestNext messages.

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
      -- A peer using the default 'blockFetchProtocolLimits' can queue at
      -- least 800 separately framed 90-byte range requests.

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
  deriving (Eq, Show)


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
      -- When the body request, txid acknowledgement and request for a new
      -- txid are framed separately, each window entry takes 82 bytes. The
      -- initiator ingress queue covers a full window of such entries, but
      -- never fewer than 1,243 (101,926 bytes, see
      -- 'txSubmissionProtocolLimits').  Our outbound rejects larger windows,
      -- so a peer's inbound cannot overrun it.

      maxNumTxIdsToRequest      :: !NumTxIdsToReq
      -- ^ maximum number of txids an inbound client can request at a time.
    }
  deriving (Eq, Show)


-- | The default `MiniProtocolParameters` with the node's tx-submission
-- settings, e.g. from its configuration.
--
-- Ouroboros-Consensus is using `mkDefaultMiniProtocolParameters` in
-- `Ouroboros.Consensus.Node.mkNodeKernelArgs`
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

-- | Add 10% to a byte count, up to the largest representable queue limit.
addSafetyMargin :: Int -> Int
addSafetyMargin = ingressLimitWithMargin . toInteger

-- A configured pipeline can exceed the range of Int on 32-bit platforms.
-- Apply the margin before converting to the mux queue limit.
ingressLimitWithMargin :: Integer -> Int
ingressLimitWithMargin bytes =
    fromInteger $ min (toInteger (maxBound :: Int)) (bytes + bytes `div` 10)

-- Budget each encoded message as a separate send. The node-to-node socket
-- bearer splits a send into SDUs with at most 12,288 payload bytes each.
-- A peer using smaller fragments spends more of its ingress allowance.
framedSize :: Integer -> Integer
framedSize payload =
    payload + (payload `divRoundUp` 12_288) * toInteger msHeaderLength

divRoundUp :: Integer -> Integer -> Integer
divRoundUp n d = (n + d - 1) `div` d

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
        maximumIngressQueue = ingressLimitWithMargin $
          toInteger chainSyncPipeliningHighMark * framedSize 1400
      },
    responderLimits = MiniProtocolLimits {
        -- Allow one full MsgFindIntersect. A separately framed MsgRequestNext
        -- takes 10 bytes, so this also covers the default window of 300.
        maximumIngressQueue = ingressLimitWithMargin $ framedSize (toInteger smallByteLimit)
      }
  }

blockFetchProtocolLimits _v MiniProtocolParameters { blockFetchPipeliningMax } =
  DirectionalLimits {
    initiatorLimits = MiniProtocolLimits {
        -- Allow the configured window of 88 KiB blocks and retain the Byron
        -- allowance for ten 2 MiB blocks. Each may be a singleton batch.
        maximumIngressQueue = ingressLimitWithMargin $
          max (10 * blockInBatch 2_097_154)
              (toInteger blockFetchPipeliningMax * blockInBatch 90_112)
      },
    responderLimits = MiniProtocolLimits {
        maximumIngressQueue = ingressLimitWithMargin $
          rangeRequestCount * framedSize rangeSize
      }
  }
  where
    rangeSize = 90
    -- Round the payload floor up to whole MsgRequestRange messages before
    -- comparing it with the configured pipeline depth.
    rangeRequestCount = max (toInteger smallByteLimit `divRoundUp` rangeSize)
                            (toInteger blockFetchPipeliningMax)

    -- MsgStartBatch, MsgBlock and MsgBatchDone can be sent separately.
    blockInBatch size = framedSize 2 + framedSize size + framedSize 2

txSubmissionProtocolLimits v params =
  DirectionalLimits {
    -- tx-submission outbound limits
    initiatorLimits = MiniProtocolLimits {
        -- The peer's inbound can pipeline a body request, an acknowledgement
        -- and a replacement request for every entry of our unacknowledged
        -- window, which our outbound bounds by the connection's
        -- 'maxNumUnacknowledgedTxIds' (see 'txSubmissionConfigForVersion').
        -- The three requests for one txid take 58 payload bytes per window
        -- entry and 82 bytes when framed separately.
        maximumIngressQueue =
          let requestPayloadSizes =
                [ 4 + 44 -- MsgRequestTxs for one body, with a four-byte envelope around the txid
                         -- (44 bytes over-approximates the 38-byte Byron 'GenTxId').
                , 5      -- MsgRequestTxIds acknowledging one ID and requesting none.
                , 5      -- MsgRequestTxIds acknowledging none and requesting a replacement.
                ]
              requestPayloadBytesPerTxId = sum requestPayloadSizes
              framedRequestBytesPerTxId  = sum (map framedSize requestPayloadSizes)
              -- Round the payload floor up to whole txid window entries, and
              -- cover a full window of separately pipelined requests.
              requestWindowTxIdCount =
                max (toInteger smallByteLimit `divRoundUp` requestPayloadBytesPerTxId)
                    (toInteger maxUnacknowledgedTxIds)
          in
          ingressLimitWithMargin $
            requestWindowTxIdCount * framedRequestBytesPerTxId
      },
    -- tx-submission inbound limits
    responderLimits = MiniProtocolLimits {
        -- The server can pipeline both 'MsgRequestTxIds' and 'MsgRequestTxs'.
        -- Budget a separately framed singleton reply of each kind per entry
        -- in the window selected by 'txSubmissionConfigForVersion'.
        --
        -- With 'TxSubmissionLogicV1', each 'MsgRequestTxs' requests at most
        -- @maxNumTxsToRequest@ bodies, by default @2@
        -- ('Ouroboros.Network.TxSubmission.Inbound.V1.defaultMaxNumTxsToRequest'),
        -- and never more than
        -- 'Ouroboros.Network.TxSubmission.Inbound.V1.maxSaneNumTxsToRequest'.
        --
        -- The upper bound of size of a single transaction is 64k.  On the
        -- wire a `TxId` is the hard-fork combinator's `[era, txid]`: 36 bytes
        -- for Shelley-based eras and 38 bytes for Byron.
        --
        -- - 'MsgReplyTxIds' carrying a single `TxId`, the largest reply per
        --   txid:
        -- ```
        --    1  -- encodeListLen 2
        --  + 1  -- encodeWord 1
        --  + 1  -- encodeListLenIndef
        --  + 1  -- encodeListLen 2
        --  + 38 -- encode 'TxId'
        --  + 5  -- encodeWord32 (size of tx)
        --  + 1  -- encodeBreak
        --  = 48
        -- ```
        -- - 'MsgReplyTxs' carrying a single 'Tx':
        -- ```
        --    1      -- encodeListLen 2
        --  + 1      -- encodeWord 3
        --  + 1      -- encodeListLenIndef
        --  + 65_536 -- 64kiB transaction
        --  + 1      -- encodeBreak
        --  = 65_540
        -- ```
        --
        -- The inbound decides how many txids each 'MsgRequestTxIds' asks for,
        -- so the window may arrive as one reply or as many.  We take the
        -- upper bound over all splits: every txid arrives in its own
        -- singleton reply.  A reply carrying @n >= 1@ txids takes @4 + 44n@
        -- payload bytes, at most @56n@ bytes framed, so any other split (e.g.
        -- 6 + 4 txids: 464 bytes instead of 560 for a window of 10) is
        -- smaller.  This also covers replies with fewer txids than requested,
        -- since a request's txids count against the window until its reply
        -- arrives.  It relies on every txid request asking for at least one
        -- txid: the empty reply to a pipelined @req = 0@ request is not
        -- covered, and neither the V1 nor the V2 inbound sends one.
        --
        -- The singleton ID reply takes one SDU and a maximum-size body reply takes six.
        maximumIngressQueue =
          let idReplyBytes   = 48
              bodyReplyBytes = toInteger max_TX_SIZE
              framedReplyBytesPerRequestedTx = framedSize idReplyBytes + framedSize bodyReplyBytes
          in
          ingressLimitWithMargin $
            toInteger maxUnacknowledgedTxIds * framedReplyBytesPerRequestedTx
      }
  }
  where
    maxUnacknowledgedTxIds =
      V2.maxNumUnacknowledgedTxIds
        (txSubmissionConfigForVersion v params)

keepAliveProtocolLimits _v _ =
  symmetricLimits MiniProtocolLimits {
      -- One small outstanding message.
      maximumIngressQueue = ingressLimitWithMargin $ framedSize 1280
    }

peerSharingProtocolLimits _v _ =
  DirectionalLimits {
    initiatorLimits = MiniProtocolLimits {
        -- Budget four 1,440-byte TCP segments for a reply in one RTT. One mux
        -- SDU can span all four segments, so a nonempty reply pays the 8-byte
        -- mux header and 4 bytes of CBOR framing once. At 25 bytes per
        -- maximum-size IPv6 address with its port, the full budget fits
        -- (4 * 1440 - 12) `div` 25 = 229 such addresses.
        maximumIngressQueue = 4 * 1440
      },
    responderLimits = MiniProtocolLimits {
        -- A framed MsgShareRequest or MsgDone fits in one TCP segment.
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
  -- Allow 9 bytes for a PerasRoundNo and 'maxCertSize' for a certificate.
  perasDiffusionLimits perasCertDiffusionMaxObjectsUnacknowledged 9 (toInteger maxCertSize)

perasVoteDiffusionProtocolLimits _v MiniProtocolParameters { perasVoteDiffusionMaxObjectsUnacknowledged } =
  -- Allow 13 bytes for a PerasVoteId and 'maxVoteSize' for a vote.
  perasDiffusionLimits perasVoteDiffusionMaxObjectsUnacknowledged 13 (toInteger maxVoteSize)

-- Each outstanding object can produce a singleton MsgReplyObjectIds and a
-- singleton MsgReplyObjects, each with a four-byte CBOR envelope. This also
-- covers the corresponding MsgRequestObjectIds and MsgRequestObjects.
-- Object sizes are budgeted by 'maxCertSize' and 'maxVoteSize'.
perasDiffusionLimits :: NumObjectsUnacknowledged
                     -> Integer -- ^ Encoded object ID size.
                     -> Integer -- ^ Encoded object size.
                     -> DirectionalLimits
perasDiffusionLimits window idSize objectSize =
  symmetricLimits MiniProtocolLimits {
      maximumIngressQueue = ingressLimitWithMargin $
        toInteger window * (framedSize (4 + idSize) + framedSize (4 + objectSize))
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
