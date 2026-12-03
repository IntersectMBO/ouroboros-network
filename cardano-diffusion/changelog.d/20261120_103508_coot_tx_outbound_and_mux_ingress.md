<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

### Breaking

- The mini-protocol limits of `Cardano.Network.NodeToNode`
  (`chainSyncProtocolLimits`, `blockFetchProtocolLimits`,
  `txSubmissionProtocolLimits`, `keepAliveProtocolLimits`,
  `peerSharingProtocolLimits`, `perasCertDiffusionProtocolLimits` and
  `perasVoteDiffusionProtocolLimits`) return `DirectionalLimits`: separate
  ingress limits for the initiator and the responder side of
  a mini-protocol.
- `Cardano.Network.NodeToClient.connectToWithMux`'s callback takes the
  completion actions of the started mini-protocols as a new last argument;
  see ouroboros-network's `connectToNodeWithMux`.

### Non-Breaking

- The side of a node-to-node mini-protocol which receives only small
  requests has a much smaller ingress queue: the chain-sync, block-fetch and
  peer-sharing responders, and the tx-submission initiator (the outbound
  side).  The other side keeps its previous limit; keep-alive and the Peras
  certificate and vote diffusion protocols have the same limit in both
  directions.

<!--
### Patch

- A bullet item for the Patch category.

-->
