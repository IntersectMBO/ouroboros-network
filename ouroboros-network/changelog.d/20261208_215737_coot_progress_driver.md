<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

### Breaking

- `KeepAliveRegistry` has a new field, `rttRegistry`, which holds the raw RTT
  readers of live KeepAlive registrations. Code which builds a
  `KeepAliveRegistry` with its constructor must add it; use
  `newKeepAliveRegistry`.

### Non-Breaking

- Added `keepAliveClientWithRtt` and `bracketKeepAliveClientWithRtt` to
  `Ouroboros.Network.KeepAlive`: a KeepAlive client which also publishes the
  latest raw RTT of its connection. Consumers read it with
  `lookupKeepAliveRtt` and `readKeepAliveRtt`. The bracket takes the
  connection's `ConnectionId` and control message.

### Patch

- `ouroboros-network:tests-lib`: the diffusion test node keys its BlockFetch,
  KeepAlive and candidate-chain registries by `ConnectionId`.
