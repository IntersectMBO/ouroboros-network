# Revision history for cardano-diffusion

<!-- scriv-insert-here -->

<a id='changelog-2.0.0.0'></a>
## 2.0.0.0 -- 2026-12-11

### Breaking

- Added `NodeToNodeV_17`.  Peras support (the `perasSupport` field of
  `NodeToNodeVersionData` and the Peras mini-protocols) moved from
  `NodeToNodeV_16` to the experimental `NodeToNodeV_17`.  `NodeToNodeV_16` is
  now the version which introduces tx-submission outbound version 2
  (`TxOutboundV_2`).  Since its version data no longer carries `perasSupport`,
  `NodeToNodeV_16` is not compatible with `NodeToNodeV_16` of previous
  releases.
  - The CDDL specification `node-to-node-version-data-v16.cddl` was renamed to
    `node-to-node-version-data-v17.cddl`; in `handshake-node-to-node-v14.cddl`
    versions 14 to 16 use `node-to-node-version-data-v14.cddl`.
- `MiniProtocolParameters`: the `txDecisionPolicy` field was replaced by
  `txSubmissionLogicVersion :: TxSubmissionLogicVersion` and
  `nodeTxSubmissionConfig :: NodeTxSubmissionConfig`, the node's
  tx-submission settings (e.g. from its configuration).  A connection's
  `TxSubmissionConfig` is `txSubmissionConfigForVersion` of its negotiated
  `NodeToNodeVersion`: with `TxSubmissionLogicV1`, or before
  `NodeToNodeV_16`, it is `defaultTxSubmissionConfigV1` (window
  `txSubmissionMaxUnacknowledgedTxIdsV1 = 10`); otherwise the node's
  settings.  The node's `TxDecisionPolicy` is computed and validated with
  `mkNodeTxDecisionPolicy`.
- `defaultMiniProtocolParameters` was replaced by
  `mkDefaultMiniProtocolParameters`, which takes the node's
  `TxSubmissionLogicVersion` and `NodeTxSubmissionConfig`
  (e.g. `defaultNodeTxSubmissionConfig`).  The same change applies to
  the re-export from `Cardano.Network.Diffusion.Configuration`, which also
  re-exports `NodeTxSubmissionConfig` and exports
  `defaultNodeTxSubmissionConfig`.
- `Cardano.Network.Diffusion.Configuration.defaultBlockFetchConfiguration` was
  renamed to `mkDefaultBlockFetchConfiguration` and takes the
  `MiniProtocolParameters`: `bfcMaxRequestsInflight` is their
  `blockFetchPipeliningMax`.
- `chainSyncProtocolLimits`, `blockFetchProtocolLimits`,
  `txSubmissionProtocolLimits`, `keepAliveProtocolLimits`,
  `peerSharingProtocolLimits`, `perasCertDiffusionProtocolLimits` and
  `perasVoteDiffusionProtocolLimits` take the negotiated `NodeToNodeVersion`.
  `txSubmissionProtocolLimits` sizes the ingress queue with the window of
  the connection's `TxSubmissionConfig`.
- `cardano-diffusion:cardano-diffusion-tests-lib`:
  - `Test.Cardano.Network.Diffusion.Testnet.Simulation`: `SimArgs` has a new
    `saTxOutboundVersion` field, `NodeArgs` has a new `naTxSubmissionConfig`
    field (nodes can use different configurations with `TxOutboundV_2`), and
    `mainnetSimArgs` takes a `TxOutboundVersion`.
  - `Test.Cardano.Network.Diffusion.Testnet.MiniProtocols`: `AppArgs` has new
    `aaTxSubmissionConfig` and `aaTxOutboundVersion` fields.

- `Cardano.Network.NodeToClient.connectToWithMux`'s callback takes the
  completion actions of the started mini-protocols as a new last argument;
  see ouroboros-network's `connectToNodeWithMux`.

- Added `NodeToClientV_24` for the `QueryStakePoolState` and `QueryLeiosCommittee` queries.

### Non-Breaking

- Added `minPerasVersion` to `Cardano.Network.NodeToNode.Version`.
- Added `mkNodeTxDecisionPolicy` to `Cardano.Network.NodeToNode`: it computes
  the node's `TxDecisionPolicy` from its `MiniProtocolParameters` and checks
  that it is sane for the `TxSubmissionConfig` of every `NodeToNodeVersion`.
- `Cardano.Network.NodeToNode` exports `NodeTxSubmissionConfig`,
  `txSubmissionConfigForVersion` and `txSubmissionMaxUnacknowledgedTxIdsV1`,
  and re-exports `TxSubmissionConfig`,
  `TxSubmissionLogicVersion`, `defaultTxSubmissionConfigV1` and
  `defaultTxSubmissionConfigV2`.
- `cardano-diffusion:orphan-instances`: the JSON instances of
  `NodeToNodeVersion` support `NodeToNodeV_17`.

### Patch

- Share Peras object size budgets with consensus. Allow certificates up to 44 kB to accommodate consensus's current 40 kB forging limit with a 10% margin.
- Update the Object Diffusion CDDL specification and conformance tests for `MsgServerIdle` and `MsgAwaitReply`.

- `cardano-diffusion:cardano-diffusion-tests-lib`: the testnet simulation's
  tx-submission responder tells the inbound V2 server whether its peer is a
  local root, read from the node kernel's public peer-selection state as the
  node does.

<a id='changelog-1.4.1.0'></a>
## 1.4.1.0 -- 2026-12-01

### Patch

- Include mux SDU headers in node-to-node mini-protocol ingress limits.
  The default queues still accommodate 800 singleton Block Fetch range
  requests. The TxSubmission initiator queue covers separately pipelined
  requests for a window of 1,242 unacknowledged IDs, or of
  `maxUnacknowledgedTxIds` if that is larger.
  The default ChainSync responder can queue 7,214 separately framed
  `MsgRequestNext` messages. Peer Sharing counts mux headers within its
  existing TCP byte budgets.

<a id='changelog-1.4.0.0'></a>
## 1.4.0.0 -- 2026-11-24

### Breaking

- `CardanoConfiguration` and `CardanoTracers`, the re-exported `Configuration`
  and `Tracers` of `Ouroboros.Network.Diffusion`, gain `dcMuxCountersInterval`
  and `dtMuxCountersTracer`; see ouroboros-network's changelog.
- `DiffusionTestTrace` gains `DiffusionMuxCountersTrace`, what the testnet
  simulation's nodes trace of their mux counters every interval
  `diffusionSimulationWithCounters` gives; the other runners keep no
  counters. A property checks what diffusion traces of them: a snapshot
  every interval, a second at least,
  from the node joining the network, or none at an interval of zero, counts
  that never go down, no protocol error anywhere, and chain-sync bytes
  counted as each chain-sync initiator and responder starts.
- The mini-protocol limits of `Cardano.Network.NodeToNode`
  (`chainSyncProtocolLimits`, `blockFetchProtocolLimits`,
  `txSubmissionProtocolLimits`, `keepAliveProtocolLimits`,
  `peerSharingProtocolLimits`, `perasCertDiffusionProtocolLimits` and
  `perasVoteDiffusionProtocolLimits`) return `DirectionalLimits`: separate
  ingress limits for the initiator and the responder side of
  a mini-protocol.

### Non-Breaking

- The side of a node-to-node mini-protocol which receives only small
  requests has a much smaller ingress queue: the chain-sync, block-fetch and
  peer-sharing responders, and the tx-submission initiator (the outbound
  side).  The other side keeps its previous limit; keep-alive and the Peras
  certificate and vote diffusion protocols have the same limit in both
  directions.

<a id='changelog-1.3.0.1'></a>
## 1.3.0.1 -- 2026-10-21

### Patch

- The governor applies a changed advertise flag of an existing local root to
  its known peers, so revoking it stops the peer being shared.

- Integrate changes in framework

<a id='changelog-1.3.0.0'></a>
## 1.3.0.0 -- 2026-10-01

### Breaking

- Removed `NodeToClientV_16` - `NodeToClientV_22`.

- `simpleChurnModePeerSelectionPolicy` builds its hot demotion policy with
  `mkHotDemotionPolicy` from the mode-dependent score, so the traced scores
  are the ones the demotion ranked by.

- `cardano-diffusion:cardano-diffusion-tests-lib`:
  `Test.Cardano.Network.Diffusion.Testnet.Simulation.diffusionSimulationM`
  requires `MonadCatch (STM m)` instead of `MonadThrow (STM m)`.

### Non-Breaking

- `cardano-diffusion:ping` - don't require a DNS resolver (and thus access to
  `/etc/resolv.conf`) if all addresses parsed as IP port number pairs.

- Change cabal assert flag from `manual: False` to `manual: True`

### Patch

- Propagate the addition of matchedBlock to BlockFetchConsensusInterface

<a id='changelog-1.1.1.0'></a>
## 1.1.1.0 -- 2026-08-05

### Non-Breaking

- `cardano-diffusion:ping` - export `HashType` from `Cardano.Network.Ping`.

<a id='changelog-1.1.0.0'></a>
## 1.1.0.0 -- 2026-07-28

### Breaking

- Added `NodeToNodeV_16` and updated `NodeToNodeVersionData` with a new `PerasSupport` field that is used only for `NodeToNodeV_16` version and later. This field indicates whether the node supports Peras protocols, and is negotiated during the version handshake.
  - CDDL specification for `NodeToNodeVersionData` has been updated in a backward-compatible way.

- `Cardano.Network.NodeToNode`: Added support for certificate and vote diffusion mini-protocols for Ouroboros Peras.
  - New fields in `NodeToNodeProtocols`.
  - Protocol limits `perasCertDiffusionProtocolLimits`/`perasCertVoteProtocolLimits`.
  - Mini-protocol numbers `perasCertDiffusionMiniProtocolNum`/`perasVoteDiffusionMiniProtocolNum`.

- `cardano-ping` has been deprecated and it is recommended to switch to
  `cardano-diffusion:ping` library.  The API has changed.  The logger is
  instantiated by the top level `pingClients` function.  It supports
  connecting to multiple nodes at once and supports SRV records. Note that
  `pingClient` is now an internal, not-exported function. The new API suports
  querying tip over node-to-node and node-to-client protocols.  An
  optparse-applicative parser for `PingOpts` is provided.
  - minimal node-to-node version support is raised from `NodeToNodeV_7` to `NodeToNodeV_14`.
  - minimal node-to-client version support is raised from `NodeToClientV_9` to `NodeToClientV_16`.
  - `pingOptsJson` is now a `LogFormat` rather than a `Bool`.
  - logger is now an internal funcionality, no need to initialise it on the user side.

- Added `nodeTo{Client,Node}VersionDataCodec` to
  `Cardano.Network.NodeTo{Client,Node}` modules.
- Removed `nodeTo{Client,Node}CodecCBORTerm`, use the above binding instead.

- `ChurnMode` is now a newtype wrapper around `FetchMode`.

- Rename `getBlockHash` to `getImmutableBlockPoint` to better reflect that it queries the immutable DB and returns a `Point`.
- Change the return type of `getBlockHash` (renamed to `getImmutableBlockPoint`) from `Maybe (Point RawBlockHash)` to `Either GetImmutableBlockPointError (Point RawBlockHash)`, replacing an opaque `Nothing` with structured error information.

- Upgraded to `contra-tracer ^>=0.2.1`. The `Tracer` data constructor is no
  longer exported; use `mkTracer` instead.
- Capped `QuickCheck < 2.18`.

- Bumped `trace-dispatcher` to `^>=2.13`.

### Non-Breaking

- `Cardano.Network.OrphanInstances`: Added support for `NodeToNodeV_16`.

- Using tracers defined in `Test.Ouroboros.Network.Utils` rather than providing ones own.
- Added number of transitions in the tx-submission sim-net test.
- Replaced `classify` with `label` in `sim-net` tests which provides nicer output.
- Provide `DiffSimResult` type alias for diffusion simulation result type.
- Using `PrettyShow` in tests.

- Re-exported `Ouroboros.Network.Diffusion.Topology` from `Cardano.Network.Diffusion.Topology`.

- `ToJSON` instance of `CardanoLocalRootConfig` was changed, instead of
  a generic `extraFlags` field we use `peerTrustable` field name for the
 `PeerTrustable` flag.

- Improved haddocks of `NodeToNodeVersion` and `NodeToClientVersion`.

- Add test for testing V2 tx-submission when faced with option to download TXs in different
  orders from different peers.

- When a node is started and syncing begins using bootstrap peers, only two outbound active connections
  should be established to reduce the load on bootstray relays. Prior to this change, until the first
  churn cycle 15 minutes into operation, a full set of active peers would be connected to.

- Minor tweaks to tracing irregularities

- Rename the peer-selection target signal helper from `selectEnvTargets` to `selectGovTargets`.

- Update test suite for tx-submission v2 without a central decision thread.

- Exported `PraosFetchMode` from `Cardano.Network.LedgerPeerConsensusInterface`
- Added `PrettyShow` instances for
    - `NodeToNodeVersion`
    - `NodeToNodeVersionData`
    - `NodeToClientVersion`
    - `NodeToClientVersionData`

- Added `pingOptsParser` to `cardano-diffusion:ping`.
- Added `cardano-diffusion:cardano-ping` command.

- Removed the `QuickCheck < 2.18` upper bound, allowing QuickCheck 2.18+.
- Added `cardano-base:testlib >=0.1.5.0` dependency.

- Added `pingClient` to `cardano-diffusion:ping`
- `cardano-diffusion:ping` now exports also
  - `Stage`
  - `ResolvedSRVOrFilePath`
  - `PingClientException`

- `cardano-diffusion:ping` changes
  - added `pingClients'` to `cardano-diffusion:ping`,
  - exported `IP` and `mkAddress` constructors of the `Address` type.

- Revert aeson lower bound

- Internal adaptations to `ouroboros-network` changes regarding `TTL` newtype wrapper.

- cardano-diffusion:ping - more concise formatting of `NodeToNodeVersionData`
- cardano-diffusion:ping - quiet mode: don't show rtt information
- cardano-diffusion:ping - `--short-hash` option added

<a id='changelog-1.0.0.0'></a>
## 1.0.0.0 -- 2026-03-06

### Breaking

- Adapted to removal of `ChurnCounters` and `dtTraceChurnCounters` in
  `ouroboros-network`.

- `Ouroboros.Network.Diffusion.Tracers` changed in `ouroboros-network` package,
  see it's changelog for details.

- Change the type of `LedgerPeersConsensusInterface.getBlockHash` to accept a `Point` instead of only a `SlotNo`.

- Integration with `typed-protocols-1.2.0.0`, `NFData` constraints are required in public API (e.g. `NodeTo{Node,Client}.connectTo`, etc.).

- Replace `SomeHashableBlock` with the `RawBlockHash` type in `LedgerPeerConsensusInterface`

- Added trace-dispatcher LogFormatting and MetaTrace instances
  for Churn's TraceChurnMode tracer

- Removed ToJSON UseBootstrapPeers oprhan instance from OrphanInstances module

- Removed ExtraTrace from Monitor module, and moved its data constructors
  to ToExtraTrace data instance of SupportsPeerSelectionState instance for
  ExtraPeers type. Similarly, ExtraPeerSelectionSetsWithSizes was moved to
  the instance as well.
- removed cardanoPeerSelectionStateToCounters
- Adjusted various types to integrate the changes related to the introduction
  of SupportsPeerSelectionState class
  - CardanoTracers, CardanoTraceLocalRootPeers, CardanoPeerSelectionCounters,
  - peerChurnGovernor, cardanoPeerSelectionGovernorArgs

- Removed orphan ToJSON ExtraTrace instance

### Non-Breaking

- Update dependencies.

- Exported `PublicRootPeers (..)` from `Cardano.Network.PeerSelection` module.

- Added property that verifies target changes stay within acceptable bounds.
- Updated `diffusionSimulation` to run with either the Cardano churn and Ouroboros churn.

- Fix an incomplete case match warning.

- Integrate TVar to collect duplicate tx's in the mempool writer

- Added SupportsPeerSelectionState instance for ExtraPeers

### Non-breaking

- Added ToJSON UseBootstraPeers instance to Bootstrap module

<a id='changelog-0.1.0.0'></a>
## 0.1.0.0 -- 2026-01-20

### Breaking

- Initial release of the `cardano-diffusion` package, which is based on
  `ouroboros-network:cardano-diffusion` with the following modifications:
  - Removed `Cardano.Network.Types` module. `LedgerStateJudgement` is available
    from the `cardano-diffusion:api` package in
    `Cardano.Network.LedgerStateJudgement` module. `NumberOfBigLedgerPeers` is
    available from `cardano-diffusion` in `Cardano.Network.PeerSelection` module.
  - Added `Cardano.Network.PeerSelection` module, which exports most of the
    Cardano-related `PeerSelection` APIs - you can simplify your imports with it.
    It might be a good idea to import this module qualified.

- `Cardano.Network.FetchMode` exports `ConsensusMode` and
  `LedgerStateJudgement` as these are arguments of `mkReadFetchMode`.

- `Cardano.Network.Types` module was removed.  `LedgerStateJudgement` is
   available from the `cardano-diffusion:api` package in
   `Cardano.Network.LedgerStateJudgement` module. `NumberOfBigLedgerPeers` is
   available from `cardano-diffusion` in `Cardano.Network.PeerSelection` module.

- `Cardano.Network.PeerSelection.PeerSelectionActions.requestPublicRootPeers`
   was renamed as `requestPublicRootPeersImpl` to avoid a name clash with
   `PeerSelectionActions{requestPublicRootPeers}`.

- `Cardano.Network.LedgerPeerConsensusInterface` re-exports `FetchMode`,
  `LedgerStateJudgement` and `OutboundConnectionsState` since these types are
  appear in `LedgerPeerConsensusInterface` record.

- `Cardano.Network.PeerSelection.Churn` exports `PeerChurnArgs` for the
   completeness sake.

- `diffusionSimulation`: removed tracer argument, no longer polymorphic in
  monad - using `IOSim` only.  `diffusionSimulationM` is available but not
  exported.

cardano-diffusion:
- added `getBlockHash` to `LedgerPeersConsensusInterface`

- Moved `timeLimitsChainSync` from `Ouroboros.Network.Protocol.ChainSync.Codec` to `Cardano.Network.Protocol.ChainSync.Codec.TimeLimits`.
- Added parameter `PeerTrustable` to `timeLimitsChainSync`.
- Changed timeout behavior: No timeout when peer is trusted and ChainSync state is `StNext StMustReply`.

### Non-Breaking

- Testing improvements in net-sim.

- fixed false positive in `prop_diffusion_target_active_below` testnet test
- improved approach in general to target-chasing tests in diffusion testnet
  and PeerSelection mock environment tests.

- Adapted tests to changes in the `Ouroboros.Network.TxSubmission.Mempool.Simple` API

- Patched so that it compiles to wasm

- Added export list to `Cardano.Network.PeerSelection.PublicRootPeers`, also
  re-exported `Ouroboros.Network.PeerSelection.PublicRootPeers` module.
- Fixed a false positive test failure in peer selection test: `prop_governor_target_established_above`

cardano-diffusion:
- moved `jobVerifyPeerSnapshot` from ouroboros-network

- Enforce a minimum churn of established peers based on churned active peers.
- Enforce a minimum churn of known peers based on churned established peers.

- Added a property test to verify that the node never connects to peers behind a firewall.
- Added a round-trip property test to verify that topology file decoding and encoding are correct.

- Update dependencies.

- Fixed `prop_governor_target_established_local` tests by accounting for ongoing promotions.

- Ensure timeout to enter sensitive state when bootstrap peers
  are enabled is always respected.
- Added test for timeout

- Added property tests to validate the timeout behavior of the `timeLimitsChainSync` function.

* Update test-lib for new args for TracePromoteColdFailed and TracePromoteColdBigLedgerPeerFailed.

- Compatibility with both `QuickCheck` < 2.15 and >= 2.16
<!-- scriv-end-here -->
