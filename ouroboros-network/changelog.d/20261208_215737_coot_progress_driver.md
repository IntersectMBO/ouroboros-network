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

- Added `driverWithLimitsAndObservations` and `DriverObservation` to
  `Ouroboros.Network.Driver.Limits`: a `driverWithLimits` which also reports
  the start, input waits, chunks, end and failure of each receive, the events
  its codec's decoder reports, and the return of each send, to an observation
  tracer. It takes its codec as a function of the callback for those events.
- Added `Ouroboros.Network.Driver.Progress`: `progressDriverWithLimits` is a
  `driverWithLimits` which reports each receive's reads, its decoded elements
  with their byte spans, and its message's receipt to a `ReceiveScope`, under
  the protocol's size limit and per-scope element, element-count and
  input-chunk bounds.
  Its codec is a `Codec` given an `ElementReporter`;
  `Ouroboros.Network.Driver.Progress.CBOR` builds one from CBOR decoders with
  `mkProgressCodecCborLazyBS`.
- Added `keepAliveClientWithRtt` and `bracketKeepAliveClientWithRtt` to
  `Ouroboros.Network.KeepAlive`: a KeepAlive client which also publishes the
  latest raw RTT of its connection. Consumers read it with
  `lookupKeepAliveRtt` and `readKeepAliveRtt`. The bracket takes the
  connection's `ExpandedInitiatorContext`, and the client ends once its
  registration is retired.
- `keepAliveClient` no longer updates or traces the GSV for a response which
  arrives after its control message returned `Terminate`.
- `WithByteSpan` in `Ouroboros.Network.Protocol.Codec.Utils` derives `Eq` and
  `Show`.

### Patch

- `ouroboros-network:tests-lib`: the diffusion test node keys its BlockFetch,
  KeepAlive and candidate-chain registries by `ConnectionId`.
