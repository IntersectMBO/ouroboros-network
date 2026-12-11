# ouroboros-network changelog

<!-- scriv-insert-here -->

<a id='changelog-3.0.0.0'></a>
## 3.0.0.0 -- 2026-12-11

### Breaking

- Remove the disablePipelinedTxIdRequests field from TxDecisionPolicy

- `PeerTxLocalState` loses `peerLastTxIdReplyWasEmpty`: the empty-reply
  backoff it fed cannot fire since a txid request needs an ack while
  txids sit unacked.

- Parameterize `byteLimitsObjectDiffusion` by the encoded ID-list and object-list message size limits.
- Add `MsgServerIdle` to Object Diffusion so an idle server can return agency to the client, allowing graceful protocol termination.
- Add `MsgAwaitReply` and distinguish the blocking states before and after it, making server idleness explicit to the client. Update the Object Diffusion client and server APIs and codec accordingly.

- Added `TxSubmissionConfig` to
  `Ouroboros.Network.TxSubmission.Inbound.V2.Policy`: tx-submission options
  shared by the inbound and outbound sides (`maxNumUnacknowledgedTxIds` and
  `maxNumTxIdsToRequest`).  `TxDecisionPolicy` no longer has the
  `maxNumTxIdsToRequest` and `maxUnacknowledgedTxIds` fields; use
  `maxNumTxIdsToRequest` and `maxNumUnacknowledgedTxIds` (a `NumTxIdsToAck`)
  of `TxSubmissionConfig` instead.
- Added the `txsSizePerBatch` field to `TxDecisionPolicy`: a hard limit on the
  total advertised size of the txs requested in a single `MsgRequestTxs`,
  except for the first tx, which is requested even if it is larger.
  `mkTxDecisionPolicy` sets it about 2% below the size limit of
  `MsgReplyTxs`; `saneTxDecisionPolicy` checks that it is positive and that
  the reply to the largest batch (including the
  `const_MAX_TX_SIZE_DISCREPANCY` tolerance of each tx) fits within the
  `MsgReplyTxs` size limit.
- `defaultTxDecisionPolicy` is replaced by `mkTxDecisionPolicy`, which takes
  a `TxSubmissionConfig`, computes `txsSizeInflightPerPeer` from its
  `maxNumTxIdsToRequest` (the value is unchanged for
  `defaultTxSubmissionConfigV2`), and returns
  `Either TxConfigurationError TxDecisionPolicy`: the node should report
  a `TxConfigurationError` and halt.
- `saneTxDecisionPolicy` also checks a `TxSubmissionConfig`, and returns
  `Either TxConfigurationError ()` instead of a `Bool`.  Added
  `TxConfigurationError` to
  `Ouroboros.Network.TxSubmission.Inbound.V2.Policy` (re-exported by
  `Ouroboros.Network.TxSubmission.Inbound.V2`); it names the first violated
  bound and carries the offending values.
- `Ouroboros.Network.TxSubmission.Inbound.V2.Registry.withPeer`, and
  `nextPeerAction` and `nextPeerActionPipelined` in
  `Ouroboros.Network.TxSubmission.Inbound.V2.State`, take a
  `TxSubmissionConfig`.
- `txSubmissionOutbound` takes a `TxSubmissionConfig` instead of the maximum
  number of unacknowledged txids, and a `TxOutboundVersion` instead of a
  `version` argument.  With `TxOutboundV_1` a request that would exceed
  `maxNumUnacknowledgedTxIds` unacknowledged txids is a protocol error
  (`ProtocolErrorRequestedTooManyTxids`), as before.  With `TxOutboundV_2` it
  replies with only as many txids as fit, which may be none for a non-blocking
  request.
- `Ouroboros.Network.TxSubmission.Inbound.V1.txSubmissionInbound` takes a
  `TxSubmissionConfig` and a `NumTxsToReq` instead of the maximum number of
  unacknowledged txids, and no longer takes a `version` argument.  The numbers
  of txids and txs it requests at once are no longer hard-coded: they are
  `maxNumTxIdsToRequest` and the `NumTxsToReq` argument.  The latter is
  clamped to the range checked by the new `saneMaxNumTxsToRequest`: at least
  1, and at most `maxSaneNumTxsToRequest` (38), so that an honest reply fits
  within the `MsgReplyTxs` size limit (see also `clampMaxNumTxsToRequest`).
  `defaultTxSubmissionConfigV1` (10 unacknowledged txids, 3 txids per request)
  and `defaultMaxNumTxsToRequest` (2 txs per request) keep the previous values.
- Added `ProtocolErrorTxSizeTooLarge` to `TxSubmissionProtocolError` in
  `Ouroboros.Network.TxSubmission.Inbound.V2.Types`: the V2 inbound
  disconnects from a peer which advertises a tx larger than `max_TX_SIZE`,
  on every node-to-node version, including those before `NodeToNodeV_16`.
- `ouroboros-network:ouroboros-network-tests-lib`: `Impairment` in
  `Test.Ouroboros.Network.TxSubmission.Impaired` has new
  `impairSplitAcknowledgements` and `impairOversizedTxIds` fields.

- Removed `retainedExpiredKeys`, `retainedDeleteKeys` and
  `retainedRestrictKeys`, the last two unused; `retainedExpireUpTo` is the
  bounded form.
- `sweepSharedState` no longer takes the peers' references, and returns
  the keys it doomed beside the state: a lookup entry lives with its
  residence and goes with it.  A key a peer still queues may therefore
  die and its txid be interned again under a new key by another peer's
  advertisement, and the queue's walk skips the dead key: a child
  submitted ahead of such a parent is rejected and comes back from another
  peer, a case reachable across a rollback that revalidates the parent
  inside its retention and re-fetch only, accepted so that the sweep reads
  no peer's references.  An active entry claimable
  for a grace (`doomGrace`, two sweep intervals) with nobody attempting or
  submitting it is doomed by a sweep (`TxDoom` on `TxEntry`), and the
  counters thread's next tick reviews it: every live peer's advertised set
  read one peer per transaction, then `reviewDoomed` drops the doomed
  entries no peer holds and spares the rest.  An advertisement or a claim
  of a doomed entry clears the doom, so advertising an existing entry
  writes nothing shared unless the entry is under review.
  `PeerTxInFlight` loses `pifAcksPending`, which nothing read.
- `handleSubmittedTxs` and the peer API's `applySubmittedTxs` take the
  accepted txids with their keys: a tx accepted under a key whose
  residence ended while the submission ran is retained afresh under a new
  key.
- `PeerTxRegistry` holds each peer's counters and in-flight cells
  (`PeerCells`); `registerPeerCells` takes both.

- `RetainedTxs` keys its deadlines on `RetainTime`, a newtype over `Word64`
  nanoseconds of monotonic time, instead of `Time`: `retainedSingleton`,
  `retainedFromList`, `retainedToList`, `retainedLookup`,
  `retainedInsertMax`, `retainedExpireUpTo` and `retainedDueBy` take or
  return `RetainTime`.  It is only compared, never computed with: make a
  deadline with `retainDeadline` (rounds up) and the current time with
  `retainNow` (rounds down), so an entry never expires before its deadline;
  a negative time is due at once, a time past the range at its end.
  `retainTimeSeconds` reads one as seconds, for traces.
- In the `TraceSharedTxState` JSON, the `sharedRetainedTxs` deadlines are
  numbers, in seconds, where they were strings.

- `PeerTxRegistry` is a record keyed by `PeerRegistration`, the peer's
  address and a registration number, so a release removes its own entry
  when an address is registered twice; `retirePeerCounters` takes the
  registration.

- `SharedTxStateCounts` no longer derives `Data`: the counts' names are
  listed by hand rather than derived.

- Inbound tx-submission (V2) polls its peers for txids in two tiers.
  Local roots, tx sources (peers that delivered `txSourceCount` novel
  accepted txs inside `txSourceWindow`, among those asked for off a slow
  tier of their own) and
  `txFastPeers` inbound peers drawn at random every `txTierRotation` are
  polled as before; every other peer waits `txSlowCadence`, jittered by
  `txSlowJitter`, between txid requests, blocking ones included, and parks
  meanwhile on a counter that moves when an entry becomes claimable, not
  on the shared generation, unless it holds a body it could not submit;
  acknowledgements that free a buffered body go out meanwhile, in a
  request for no txids.
  Promotion is upward only.  `TxDecisionPolicy` carries the six knobs,
  bounded by `saneTxDecisionPolicy` (a `TxConfigurationError` per bound,
  among them a source window over an hour, `maxSourceWindow`, a slow
  wait, the cadence jittered up, over a minute, `maxSlowWait`, within
  which the governor's demotion of a hot peer must find a blocking
  request to end the protocol at, a source count over a hundred,
  `maxSourceCount`, and a rotation period under the sweep interval,
  `minTierRotation`, at which the rotation is served);
  `txCountersThreadV2` takes the `TxSubmissionConfig` and throws the
  error at start on a policy and config that fail it; the counters gain
  `txIdSlowReqsSent`, the requests for txids sent on the slow tier, and
  `txIdAckOnlySent`, the requests for acknowledgements alone; the shared
  state's trace gains the gauge
  `txSubmission.sharedState.claimable`.
- `PeerTxLocalState` gains `peerTier`, `peerTxIdRequests` (the outstanding
  txid requests as their replies are counted and credited, each a
  `TxIdRequest`: for txids on the fast tier, on the slow tier carrying
  the wait the request drew, as a source's, or for acknowledgements
  alone), `peerCreditedTxIds` (the keys brought off a slow tier of its
  own, whose accepts make the peer a source), `peerSlowGate` (set a wait
  past a slow-tier request and the request's own wait past its reply
  where later, so requests are a cadence and a round trip apart whatever
  the send took), `peerNovelAt` (one entry per
  accepting submission inside the source window) and `peerJitterSeed`; `SharedTxState` gains
  `sharedClaimable`, a counter that moves whenever an entry becomes
  claimable (the count of claimable entries is `claimableTxCount`); the
  registry mirrors it and `sharedGeneration` in variables of its own
  (`registryMirrors`, a `CounterMirrors`) so a parked peer wakes when the
  counter it parks on moves and not on every write of the shared state;
  `PeerTxAPI` gains `apiJitterSeed`;
  `PeerTxRegistry` gains `peerTiers`, `registrySalt`, `registryRng` and
  `registryMirrors`, and `newPeerTxRegistry` takes the coin's generator;
  a peer's tier entry is two cells, its place (`pteState`) and its source
  deadline (`pteSource`, written when it moved against the peer's own
  copy, `peerSourceUntil`, and read by the census alone), so that a
  decision's write of the deadline
  restarts neither a placement nor the root refresh, which read every
  place in one transaction, and `tierCensus` reads the deadlines one peer
  per transaction;
  `PeerTier`, `TierStanding`, `PeerTierState` and `PeerTierEntry` are new;
  `withTier` takes the policy and runs in the decision's transaction;
  `newPeerTxRegistry` takes whether a peer is a local root, which a join
  asks for the joining peer and the counters thread `txCountersThreadV2`,
  which runs the coin's rotation too, asks once a sweep for every peer in
  the order (`refreshTierRoots`), placing the order again on a change,
  each in a transaction of its own, so that no decision reads the
  governor's state.
- `PublicPeerSelectionState` is a record with `localRootAddrs` beside
  `availableToShare`, both strict and with a `NoThunks` instance, so the
  responder can ask whether a peer is a local root: one whose connection
  comes from its listening address, as an initiator-and-responder node's
  does.
- `ouroboros-network:ouroboros-network-tests-lib`: the test node's
  `NodeArguments` gain `aTxSubmissionConfig`, its `newNodeKernel` takes
  the seed of the registry's coin and the registry asks the node's public
  state for the local roots; `PeerAddr` has a `NoThunks` instance;
  `Test.Ouroboros.Network.TxSubmission.SizedBytes` exports `messageSize`,
  `isReplyTxs` and `isRequestTxs`.

- Inbound tx-submission (V2) tells the slow tier's txids apart and
  counts the peers on each tier: the counters gain `txIdsReceivedSlow`
  (the ids carried by replies to requests sent on the slow tier) and
  the counters thread emits a `TraceTxTiers` census, the peers served
  fast by standing, by the coin, as tx sources, and the slow ones, as
  four gauges `txSubmission.tiers.{fastByRoot,fastByCoin,fastBySource,slow}`,
  as of the emission: a source's standing lapses a window after the
  accepts that made it one, with or without a decision in between.

- The inbound tx-submission (V2) fast tier is the first `txFastPeers` of
  the inbound peers in a salted order, the salt drawn afresh every
  `txTierRotation`, as the peer-sharing responder orders its answer: a
  peer leaving a fast slot hands it to the next in the order at once, and
  an arrival takes its place.  A peer enters the order once its server's
  initial delay has passed, before its first decision, so a peer not
  polling yet holds no fast slot: the server calls the peer API's
  `joinTiers` once.  `withPeer`, `rotateTiers` and `txCountersThreadV2`
  require `Hashable peeraddr`; `registerPeerTier` only makes the entry,
  `joinTier` and `leaveTier` move a peer in and out of the order.

- The inbound tx-submission (V2) counters gain five reply-size counts,
  `txIdReplies0`, `txIdReplies1`, `txIdReplies2to4`, `txIdReplies5to9`
  and `txIdReplies10`, a partition of the replies to requests for txids by
  the number a reply carried, published as metrics; a reply to a request
  for acknowledgements alone, empty by construction, bumps none.

- The inbound tx-submission (V2) registry resolves a decision in the
  transaction that makes it: `runNextPeerAction` and
  `runNextPeerActionPipelined` return a `ResolvedPeerAction`, the action
  with the txids and sizes to request or the bodies to submit, and
  `resolveTxRequest` and `resolveBufferedTxs` are gone from `PeerTxAPI`.
  Before, the keys were resolved in a later read, and a key whose tx
  another peer had submitted meanwhile and whose retention had expired
  failed the resolution and the peer.
- `PeerDoNothing` names the counter to park on, a `ParkCounter` (the wake
  counter or the claimable counter), and `ResolvedDoNothing` carries that
  counter's value as the deciding transaction read it; the pure layer
  reads neither counter for a park.  `awaitSharedChange` of `PeerTxAPI`
  becomes `awaitPark`, which takes the counter, the value to wait past and
  the tier the decision was served on: the park ends too when the peer's
  coin or root flag no longer gives that tier, so a slow peer promoted
  while gated takes its fast slot at once instead of sleeping out a slow
  wait of it, at the shortest rotation the policy accepts the whole slot.

- The inbound tx-submission (V2) server parks straight after a decision
  with nothing to do.  It used to decide once more when the peer had
  just come from a request or a submission, in case the idle peer could
  claim what the busy one could not; nothing in a decision reads that
  phase, so the second decision could only repeat the first.
  `PeerTxLocalState` loses `peerPhase`, and `PeerPhase` is gone.

- A park of the inbound tx-submission (V2) server keeps its timer across
  wakes while the park's deadline is unchanged, as it is for a gate a
  wake left as it was, and cancels the timer when the deadline changes
  or the park ends.  Every wake used to register the delay again, and a
  registered delay could not be cancelled, so each claimable bump left
  one dead timer per parked slow peer until its gate passed.
  `Ouroboros.Network.RegisteredDelay` is built on the timer library's
  `registerDelayCancellable` and gains `cancel`; a non-positive delay is
  fired at birth.

- A slow peer whose gate holds, with no body buffered and no advertised
  key with a live entry, parks on its gate's timer alone (`NoCounter`): a
  park on the claimable counter would wake it for every entry becoming
  claimable or lease released, for a decision that could act on nothing,
  since the keys it holds stay dead until it acknowledges them, after the
  gate.  `ResolvedDoNothing` carries a zero for such a park, and
  `awaitMirrorChange` takes the mirror as a `Maybe`, none for a park on
  the delay alone.

- `connectToNodeWithMux` and `connectToNodeWithMux'` start the negotiated
  mini-protocols before they start the mux, and pass their completion actions
  (`[MiniProtocolCompletion mode m (Either a b)]`) to the callback as a new
  last argument.  `simpleMuxCallback` is replaced by `registerMiniProtocols`
  and `waitForFirstMiniProtocol`.  `Server.Simple.with` no longer requires
  `NFData b`.

### Non-Breaking

- V2 tx-submission pipelines a txid request only when it both acks and
  requests, so a peer whose txids are all unacked and unresolved is not
  polled with `ack=0, req=N` messages.  Stricter than V1, which pipelines
  such a poll after a body request while the window has room.

- Add a `NoThunks` instance for `PerasSupport`.

- Added `TxOutboundVersion` (`TxOutboundV_1`, `TxOutboundV_2`) to
  `Ouroboros.Network.TxSubmission.Outbound`.
- Added `defaultTxSubmissionConfigV1` and `defaultMaxNumTxsToRequest` to
  `Ouroboros.Network.TxSubmission.Inbound.V1`, and
  `defaultTxSubmissionConfigV2` to
  `Ouroboros.Network.TxSubmission.Inbound.V2.Policy` (re-exported by
  `Ouroboros.Network.TxSubmission.Inbound.V2`).
- Added `max_TXID_SIZE` to `Ouroboros.Network.TxSubmission.Inbound.V2.Policy`.
  `saneTxDecisionPolicy` checks that a `MsgRequestTxs` with
  `maxNumUnacknowledgedTxIds` txids of size `max_TXID_SIZE` fits within the
  `StIdle` size limit (at most 1489 unacknowledged txids).
- `TxSubmissionConfig` is re-exported by
  `Ouroboros.Network.TxSubmission.Inbound.V1`,
  `Ouroboros.Network.TxSubmission.Inbound.V2` and
  `Ouroboros.Network.TxSubmission.Outbound`.
- `ouroboros-network:protocols`: added `NumTxsToReq` to
  `Ouroboros.Network.Protocol.TxSubmission2.Type`.
- `ouroboros-network:ouroboros-network-tests-lib`:
  - `Test.Ouroboros.Network.TxSubmission.Types` exports the
    `ArbTxSubmissionConfig` and `ArbTxOutboundVersion` generators and
    re-exports `TxSubmissionConfig`.
  - `Test.Ouroboros.Network.TxSubmission.Impaired` exports
    `splitAcknowledgements`, `impairmentSplitAcknowledgements` and
    `oversizedTxIds`.

- Fixed the V2 tx-submission sweep stalling under load. One sweep expired
  every retained transaction past its deadline in a single STM transaction;
  once that transaction ran longer than the gap between peers' writes it
  never committed, nothing expired, and each retry had more to do. The
  counters thread spun in it and stopped emitting counters. Each sweep now
  does at most 1000 units of work, a tick's doom review counted against
  the same budget: it expires up to half of them, earliest first, examines
  the rest as entries of the tx table from where the last sweep stopped,
  and while expired entries remain, or entries are abandoned faster than
  a tick's walk reaches them, goes on in further transactions of that
  size, 10 ms apart. A sweep reads nothing but the state, and never drops
  an entry a peer still advertises; acknowledging txids the node already
  has writes nothing shared, as before.
- A body arriving after its key's residence ended counts as late only, not
  as omitted too; a submission completing after another peer retained the
  tx and that retention expired retains it afresh under a new key, never
  under the dead one, unless the txid is interned again meanwhile: active
  under another key, that entry is retained as after a mempool hit, since
  the mempool holds the tx now; retained again, its retention is extended;
  every write of the shared state advances `sharedRevision`.
- Added `retainedExpireUpTo`, which expires at most a given number of
  entries (none for a limit of zero or less), `retainedDueBy`,
  `sweepSharedStateUpTo`, the bounded sweep, which takes and returns a
  `SweepCursor` and reports whether expired entries remain, whatever its
  limit allowed, and
  `expireSharedStateUpTo`, expiry alone, with which the counters thread
  drains a backlog; `sweepInterval`, `sweepBatch` and `drainPause` are the
  thread's constants.
- `TraceSharedTxState` carries `sharedRevision`, whose growth between two
  traces is the rate of writes to the shared state.

- The retention queue compares machine words instead of `Integer`
  picoseconds; the comparisons were a fifth of the sweep's time under load.

- The V2 counters snapshot reads in small transactions: the retired
  accumulator with the list of live cells, then each cell on its own. One
  transaction over every peer's cell was restarted by each peer's write.
  Retiring a peer still moves its counts in the transaction that
  unregisters it, so every peer is counted exactly once.
- Exported `snapshotCountersWith`, which takes the transaction runner, and
  `retirePeerCounters` from `Ouroboros.Network.TxSubmission.Inbound.V2.Registry`.

- The V2 shared tx state's counts are metrics as well as a trace:
  `TraceSharedTxState` now carries `txSubmission.sharedState.revision`,
  `txSubmission.sharedState.generation` and one gauge per count of
  `sharedTxStateCounts` (`activeTxCount`, `retainedTxCount`,
  `internedTxCount`, `leasedTxCount`, `claimableTxCount`,
  `totalAttemptCount`, `submittingTxCount`, `doomedTxCount`), emitted
  when the state changed, at the counters thread's cadence and whatever
  the trace's severity, so the rate of writes to the shared state and its
  sizes can be watched without the Debug trace.

- `defaultTxSubmissionConfigV2` requests up to 10 txids per message, the
  unacknowledged window, instead of 6, so a peer hands over what
  accumulated between two requests in one exchange; `mkTxDecisionPolicy`
  sizes the per-peer in-flight limit from it, ten maximal txs.

- The inbound tx-submission (V2) server rejects a `MsgReplyTxs` that
  carries a txid twice as `ProtocolErrorTxNotRequested`, traced like the
  other body errors.  The second copy answered no pending key and passed
  for a late body, which cancelled the omission of a key the peer had left
  out of the same reply.
- `ouroboros-network:ouroboros-network-tests-lib`: `Impairment` gains
  `impairDuplicateBody`, which sends the first body of each non-empty
  reply twice; the generator draws it among the other impairments.

- A peer's score, which delays its claims, takes a batch's accepted txs
  off the score the peer had and adds the batch's rejections after: a
  batch mixing invalid bodies with valid ones penalises the peer, where
  before up to seven invalid beside three valid netted to nothing at the
  default decrement.

- `ouroboros-network:ouroboros-network-tests-lib`:
  `Test.Ouroboros.Network.TxSubmission.Types` exports
  `blockingTxIdRequest`, the continuation of a server state that is a
  blocking txid request, for a test that answers it by hand.

- tx-submission V2: a peer that advertises a stuck entry may bump its
  inflight cap, a bump doubles the cap, and a bumped entry is claimed
  without the lease's `interTxSpace`.

### Patch

- Document that mini-protocols running at the same time with the same
  `ConnectionId` run on the same connection, so a connection's mini-protocols
  can use its `ConnectionId` as the key for the state they share.

<a id='changelog-2.1.1.0'></a>
## 2.1.1.0 -- 2026-12-01

### Non-Breaking

- `byteLimitsPeerSharing` allows 5752 bytes per message, 8 bytes less than
  before, so that a message and the header of the mux SDU carrying it fit in
  four 1440-byte TCP segments: network-mux counts SDU headers toward ingress
  limits.

<a id='changelog-2.1.0.0'></a>
## 2.1.0.0 -- 2026-11-24

### Breaking

- `makeConnectionHandler` takes the node-wide `Mx.Counters` every mux it
  creates is counted in, or `Nothing`.
- `Diffusion.Configuration` has `dcMuxCountersInterval`: every interval, a
  second at least, diffusion traces the mux counters it keeps, a node-to-node
  set and, with a local address, a node-to-client set, on the new
  `dtMuxCountersTracer` of `Diffusion.Tracers`; zero keeps none. The default
  is `Ouroboros.Network.Diffusion.Configuration.defaultMuxCountersInterval`.
- `Test.Ouroboros.Network.Diffusion.Node`'s `Arguments` gain
  `aMuxCountersInterval`, the interval the test node's diffusion traces its
  mux counters at; zero keeps none.
- Added `DirectionalLimits` to `Ouroboros.Network.Mux`: the ingress limits of
  a mini-protocol for each direction (`initiatorLimits`, `responderLimits`).
  `miniProtocolLimits` of `MiniProtocol` is now a `DirectionalLimits`, so
  that the side which receives only small messages (e.g. a block-fetch
  responder) can have a much smaller ingress queue than the other side.
  `symmetricLimits` gives the same limits to both directions.

### Non-Breaking

- `Network.Mux.Tracing` renders `Mx.CountersTrace`, with metrics `mux.egress.*`,
  `mux.ingress.*`, `mux.peerClosed`, `mux.otherErrors` and
  `mux.miniProtocols.*`, and the same under `localMux.*`; the bytes as `.bytes` and
  `.bytes.<num>.<initiator|responder>` under egress and ingress.

- `txSubmissionOutbound`: each entry of the unacknowledged txids can be
  requested only once.  A request for a `txid` is served from its first
  entry which was not requested yet, so a `txid` announced again (its tx left
  the mempool and was added again) can be requested again.  Requesting
  a `txid` all of whose entries were already requested is a protocol error
  (`ProtocolErrorDuplicateTxIds`).
- `mkMiniProtocolInfos` and `toMiniProtocolInfos` set the start mode of each
  `MiniProtocolInfo`: initiators are started eagerly, responders according to
  `miniProtocolStart`.
- `Ouroboros.Network.Server.Simple` and `connectToNode` start responders
  according to `miniProtocolStart` (on demand for `NodeToNode` and
  `NodeToClient` protocols), rather than eagerly.
- The `ToJSON` instance of `MiniProtocolInfo` includes
  `miniProtocolStartMode`.

<a id='changelog-2.0.0.0'></a>
## 2.0.0.0 -- 2026-10-21

### Breaking

- Added a negotiated data flow callback to 'Server.Simple.with'
- 'mkMiniProtocolInfo' and 'toMiniProtocolInfos' now take Provenance
  and DataFlow parameters to filter supported set of miniprotocols
- connectToNode, connectToNode', connectToNodeWithMux, connectToNodeWithMux',
  connectToNodeSocket now take a negotiated data flow callback like Simple.with
- `Ouroboros.Network.InboundGovernor.Trace`: added `TrStaleMuxFinished`.

### Non-Breaking

- Added `isRelayAccessAddress` and `relayAccessPointDomain` to
  `Ouroboros.Network.PeerSelection.RelayAccessPoint`.

- The renderers of `ChannelTrace` follow network-mux in moving a message's
  length from the start of its send to the end: the `length` field leaves
  `Mux.TraceChannelSendStart` and appears on `Mux.TraceChannelSendEnd`, in the
  machine-readable rendering and in the JSON instance alike.

### Patch

- The local root peers provider applies a reconfiguration at once, instead of
  only with the next DNS answer: its groups, targets and IP addresses are
  published before its domain names are resolved, a kept domain name with the
  addresses it already had, and a configuration without domain names is
  applied at all.
- `TraceLocalRootReconfigured` is traced once a reconfiguration is applied,
  against the configuration applied before it, so a change undone before it is
  applied is not traced; `TraceLocalRootDomains` marks every restart.

- The governor applies a changed advertise flag of an existing local root to
  its known peers, so revoking it stops the peer being shared.

- Fixed a small memory leak in keepAliveServer

- Avoid a peer selection governor assertion when a peer sharing request fails
  after its peer has disconnected. Apply the peer sharing retry delay only to
  peers which are still established when the request completes.

- The inbound governor now traces `TrUnexpectedlyFalseAssertion` when a
  responder of a registered connection starts or terminates while the
  governor no longer tracks that connection's responders. The trace identifies
  the connection and mini-protocol; previously this condition was not traced.
- Removed the unused internal `InboundGovernorLoop` constructor from
  `IGAssertionLocation` in `Ouroboros.Network.InboundGovernor`.

- The inbound governor checks `MuxFinished` without blocking. If the event
  belongs to an earlier connection with the same `ConnectionId`, and the
  currently registered mux has not stopped, the event is ignored and traced
  as `TrStaleMuxFinished`. Previously this could stall the entire inbound
  governor until the replacement mux stopped, potentially waiting indefinitely,
  and then unregister the replacement connection.

<a id='changelog-1.3.0.0'></a>
## 1.3.0.0 -- 2026-10-01

### Breaking

- Adapt to JobPools with and without completion queues
- Change cabal assert flag from `manual: False` to `manual: True`

- Removed `LocalStateQuery_V1 :: LocalStateQueryVersion`.
- Removed `LedgerPeerSnapshotV2 :: LedgerPeerSnapshot`

- `TxSubmissionCounters` is parameterised over its duration type and is now
  a synonym for `TxSubmissionCountersOf Word64`. Peers accumulate into
  `TxSubmissionCountersAcc` (`TxSubmissionCountersOf DiffTime`), which
  `emittedCounters` converts for tracing. Modules declaring instances for
  `TxSubmissionCounters` need `FlexibleInstances`.
- The duration fields lost their unit suffix: `txIdBlockingWait`,
  `txPipelineWait` and `txSubmissionWait`. The traced JSON keys and metric
  names are unchanged.
- `PeerTxAPI` no longer has an `addCounters` field; the counters for each
  protocol event are updated by the transaction that applies it.
  `runNextPeerAction`, `applyReceivedTxIds` and `applySubmittedTxs` take the
  duration they account for.
- `TxSubmissionCountersVar` and `newTxSubmissionCountersVar` use
  `TxSubmissionCountersAcc`.

- Add `matchedBlock` type variable to `BlockFetchConsensusInterface`, so
  Consensus can pass annotations through the BlockFetch dataflow to itself.

- `policyPickHotPeersToDemote` is a `HotDemotionPolicy`: it also returns the
  scores it ranked the peers by, `Nothing` for a peer without one, so the
  decision can be traced. `Ouroboros.Network.Diffusion.Policies` exports
  `mkHotDemotionPolicy` and `deadlineHotScores` to build one from a score.
- `TraceDemoteHotPeers` and `TraceDemoteHotBigLedgerPeers` carry those scores.

- Added `Ouroboros.Network.Hashable` which includes `Salt` newtype wrapper.
  `defaultBlockFetchConfiguration` and `BlockFetchConfiguration` are using now
  the `Salt` wrapper.

- Added `policyPeerShareFailureRetryTime` to `PeerSelectionPolicy`
  to back off on peer share requests from a peer who is failing them

- `Ouroboros.Network.InboundGovernor.with`, `Ouroboros.Network.Server.with`
  and `Ouroboros.Network.Diffusion.runM` require `MonadCatch (STM m)` instead
  of `MonadThrow (STM m)`.
- `ouroboros-network:framework-tests-lib`: `ConnectionManagerMonad` requires
  `MonadCatch (STM m)` instead of `MonadThrow (STM m)`.
- `ouroboros-network:ouroboros-network-tests-lib`:
  `Test.Ouroboros.Network.Diffusion.Node.run` requires `MonadCatch (STM m)`
  instead of `MonadThrow (STM m)`.
- `Ouroboros.Network.InboundGovernor.State`: removed the `csCompletionMap`
  field of `ConnectionState`, and `updateMiniProtocol`.  The inbound governor
  no longer keeps the completion actions of responders.

### Non-Breaking

- Fixed the tx-submission duration counters truncating each sample to whole
  milliseconds, which reported 0 for every wait shorter than a millisecond.

- New gauges `peerSelection.churn.{hot,bigLedger}.{demotedTopScore,
  retainedBottomScore,retainedMedianScore,retainedTopScore,zeroScorers,
  scoreSum,eligiblePeers,retainedGiniPermille,topDSharePermille}`, set on
  every demotion decision; an undefined statistic reads -1.
- `Ouroboros.Network.OrphanInstances` exports `demotionScoresToJSON`.
- Warm to hot promotion quarters the random key of non-tepid peers, so a
  tepid peer (demoted from hot) wins a pairwise draw with probability 1/8.
  About 30% of churn-demoted peers used to be promoted straight back.

- `ouroboros-network:framework-tests-lib`: added
  `bidirectionalExperimentWith`, a variant of `bidirectionalExperiment` which
  takes inbound governor and mux tracers.

### Patch

- Fixed a race in the inbound governor: if the remote side had already sent
  data when a new connection was announced, a responder could start before
  the inbound governor registered the connection.  The inbound governor then
  stopped tracking the connection: its responders were never restarted and
  its remote state was never updated.  Responders are now started in the same
  `STM` transaction which registers the connection.
- The inbound governor takes the outcome of a terminated responder from the
  mux trace which reported it, instead of waiting on the responder's
  completion action.  An error of a responder is now traced
  (`TrResponderErrored`) also if its connection was already released.
- The inbound governor traces `TrResponderTerminated` when a responder
  terminates cleanly after its connection was released (so it is not
  restarted); previously this was not traced.

<a id='changelog-1.2.0.0'></a>
## 1.2.0.0 -- 2026-07-28

### Breaking

- `VersionDataCodec` and `cborTermVersionDataCodec` moved to
  `ouroboros-network:api` package (`Ouroboros.Network.CodecCBORTerm` module).
- `VersionDataCodec`: removed the `bytes` polymorphic variable, since it was
  always instantiated to `CBOR.Term`.
- `CodecCBORTerm` module provides now `VersionedCodecCBORTerm` a versioned
  version of `CodecCBORTerm`, and a pattern synonym `VersionDataCodec` as used
  in the rest of the codebase.  The `cborTermVersionDataCodec` was renamed as
  `mkVersionedCodecCBORTerm`.  Also added its inverse `unVersionCodecCBORTerm`.

- Added `nodeTo{Client,Node}VersionDataCodec` to `DMQ.NodeTo{Client,Node}`
  modules.
- Removed `nodeTo{Client,Node}CodecCBORTerm`, use the above binding instead.

- Introduced `PrettyShow` typeclass. `Ouroboro.Network.Diffusion.run` requires
  `PrettyShow addr` constraint.
- Removed `debugTracerG` from `ouroboros-network:tests-lib`

- `Ouroboros.Network.Socket` API is now parametrised by a monad `m`, except for
  `connectToNodeSocket` which is kept in `IO`

- Added export list to `Ouroboros.Network.Diffusion.Topology`.  No longer exporting:
  * `rootConfigToRelayAccessPoint`
  * `localRootsToRelayAccessPoint`

- Added `TraceForgottenPeers` to `TracePeerSelection`

- Removed `ouroboros-network:framework-tracing`.  All  instances are moved to
  `ouroboros-network:tracing`.  The latter package exposes now only two modules:
  * `Network.Mux.Tracing`
  * `Ouroboros.Network.Tracing`
  which expose all instances.

- Removed `AcquireConnectionError` trace from `PeerSelectionActionsTrace`, a more
  detailed trace is provided by `TrConnectError` by `ConnectionManager.Tracer`

- Renamed `FetchModeGenesis` as `GenesisFetchMode`.

- Add getTxParent to test suit's Tx type

- `submitTxToMempool` returns the `TxMempoolResult`

- Added `Interfaces.diNtcConfigureSocketFile`.  It recieves the file path of
  the local socket.
- Added `DiffusionTracer` constructors: `ConfiguredLocalSocket` (fired
  after the local socket's permissions are tightened),
  `InsecureLocalSocketDirectory` (warning when the parent directory of the
  local socket has group or other write permission) and
  `InsecureLocalSocketPermissions` (warning when the socket is readable or
  writable by `other`).
- `mkInterfaces`'s tracer type is now specialised to `LocalAddress`
  (`Tracer IO (DiffusionTracer ntnAddr LocalAddress)`).

- Upgraded to `contra-tracer ^>=0.2.1`. The `Tracer` data constructor is no
  longer exported; use `mkTracer` instead. `Diffusion.Types.nullTracers` and
  `Socket.nullNetworkConnectTracers` now require `Monad m` rather than
  `Applicative m`.
- Capped `QuickCheck < 2.18`.

- Split `FetchClientRegistry` into two parts
  - `FetchClientRegistry` - block-fetch related
  - `KeepAliveRegistry` - keep-alive related
  Added `newKeepAliveRegistry` to create `KeepAliveRegistry`, it should be
  called along side `newFetchClientRegistry` whenever `block-fetch` is used.
- `FetchClientRegistry` record fields where renamed, the `fcr` prefix was
  dropped,  `KeepAliveRegistry` field names were kept without the prefix too.

- Add HasRawTxId type class
- Remove central decision from tx-submission v2

- Bumped `trace-dispatcher` to `^>=2.13`.

- `Ouroboros.Network.TxSubmission.Inbound.V2.Registry.awaitSharedChange` is now
  an STM action, but it requires to pass a registered delay.

- Provide & use `TTL` newtype wrapper.  It is used by:
  - `requestPublicRootPeers` and `publicRootPeersProvider`
  - `localRootPeersProvider`
  Note, we don't use `TTL` in `ledgerPeersThread`, since these are not coming
  from `DNS`; `DiffTime` is used instead which is not limited by the `TTL`
  invariants.

### Non-Breaking

- Added `Ouroboros.Network.PerasSupport` module containing the `PerasSupport` flag type used in `NodeToNodeVersionData` starting from `NodeToNodeV_16`.
- Added ObjectDiffusion mini-protocol for Ouroboros Peras.

- Using tracers defined in `Test.Ouroboros.Network.Utils` rather than providing ones own.
- Fixed `prop_timeouts_enforced` in `ouroboros-network:framework-sim-tests`.
- Improved thread labels.
- Improved error location for the arbitrary `AbsIOError` generator.

- Added `Test.Ouroboros.Network.Data.Signal.ppEvents`

- `ToJSON` instance of `LocalRootConfig` was updated to include `behindFirewall` fieldj
- `ToJSON` instance of `LocalRootConfig` was updated to avoid a generic field name `extraFlags`

- Fixed `MetaTrace (Simple.AnyMessage ps)` instance.

- Added `ouroboros-network:exe:demo-tx-submission`.

- Fix test suits mempool writer's counting of valid and invalid txs

- Minor tweaks to tracing irregularities

- Trace a warning at start-up if the local-socket permissions are too broad
  (e.g. `other` has read or write access to it).  We leave it to the user to
  control file permissions created by the running process, e.g. by `umask`.
- Trace a warning at start-up if the parent directory of the local-socket
  path has `group` or `other` write permission, since a `0600` socket
  inside such a directory remains vulnerable to manipulation by another
  local user with write access to that directory.

- Improved haddocs, added type signatures, code style improvements
- Fixed a typo in `network-spec` (issue [#5346](https://github.com/IntersectMBO/ouroboros-network/issues/5346))

- Added `NoExtraConfig` to `Ouroboros.Network.Diffusion.Types` (previously defined in `dmq-node`).
- Added `NoExtraAPI` to `Ouroboros.Network.Diffusion.Types` (previously defined in `dmq-node`).
- Added `NoExtraChurnArgs` to `Ouroboros.Network.Diffusion.Types` (previously defined in `dmq-node`).
- Added `JSONField NoExtraFlags` instance (ouroboros-network:orphaned-instances).
- Added `ToJSON NoExtraFlags` instance (ouroboros-network:orphaned-instances).
- Added `ToJSON NoExtraDebugState` instance (ouroboros-network:orphaned-instances).
- Exported `Ouroboros.Network.KeepAlive.Registry` module from `Ouroboros.Network.KeepAlive`

- Removed the `QuickCheck < 2.18` upper bound, allowing QuickCheck 2.18+.
- Added `cardano-base:testlib >=0.1.5.0` dependency.

- Efficient handling of the common case in setCurrentTime. Used by the governor.

- Make the testcase prop_socket_send_recv less flakey

- Revert aeson lower bound

- Added `Ouroboros.Network.RegisteredDelay` to `ouroboros-network:framework`

- `fixupTTL` maps DNS.TTL 0 to `minTTL`, later `fixupTTL` is removed by the `TTL` newtype wrapper.

- Cleanup some racy conditions

### Patch

- Fix TxSubmissionProtocolError Eq instance

- Tracing instances cleanup

- Fixed tracing severity queries for `InsecureLocalSocket`.

<a id='changelog-1.1.0.0'></a>
## 1.1.0.0 -- 2026-03-12

### Breaking

- Add missing orphan instance for 'TxSubmissionLogicVersion'

### Non-Breaking

- Fix to peer selection's above target other: failed to demote an established peer

- Cleaned up tracing namespaces

<a id='changelog-1.0.0.0'></a>
## 1.0.0.0 -- 2026-03-06

### Breaking

- Removed `dtTraceChurnCounters` from `Ouroboros.Network.Diffusion.Tracers`, it
  duplicated information already available in `dtTracePeerSelectionTracer`.  As
  a consequence, `ChurnCounters` is removed as well as `pcaChurnTracer` record
 field from `PeerChurnArgs`.

- Unified two traces into one.  The following two records fields of
  `Ouroboros.Network.Diffusion.Tracers` were removed:
  - `dtDebugPeerSelectionInitiatorTracer`
  - `dtDebugPeerSelectionInitiatorResponderTracer`
  The were replaced with a single field `dtDebugPeerSelectionTracer` which
  combines both traces.

- Removed previous targets from `TraceTargetsChanged`.

- Trace only current peer selection targets, the previous targets are easily
  available in the log. The `ToJSON` instance for `PeerSelectionTargets` has
  been changed, it now inlines the current targets in the event object, and
  thus there's no `"kind":"PeerSelectionTargets"` any more, only
  `"kind":"TargetsChanged"`.

- Integration with `typed-protocols-1.2.0.0`, `NFData` constraints are required in public API (e.g. `connectToNode`, `connectToNodeWithMux`, `Server.with`, `Server.Simple.with`, etc.).

- Added NFData constraint to `StandardHash`.

- Remove `Arbitrary` instance for `BlockNo` from the `Ouroboros.Network.Mock.ChainGenerators` module. The instance is now provided by the `Test.Cardano.Slotting.Arbitrary` module of the `cardano-slotting` library.

- Replace the existential type `SomeHashableBlock`, which hides the `blk` type varialbe, with `RawBlockHash`, which is simply a wrapper of a raw block hash, represented as `ShortByteString`.
- Remove the `blk` type variable from the `LedgerPeerSnapshotWithBlock` type.
- Remove the `Proxy blk` argument from the `decodeLedgerPeerSnapshot` function. The hash in the snapshot is now a concrete type.

- Added trace-dispatcher LogFormatting and MetaTrace instances
  for tx-submission decision logic and counters:
  - TraceTxLogic
  - TxSubmissionCounters

- Added trace-dispatcher LogFormatting and MetaTrace instances
  for tx-submission inbound and outbound tracers:
  - TraceTxSubmissionInbound
  - TraceTxSubmissionOutbound

- Removed extraCounters type variable from various places in the library,
  replacing its uses with 'ViewExtraPeers extraPeers'
- Removed daPeerSelectionStateToExtraCounters field from Diffusion
  Arguments record. This functionality was subsumed by the new
  SupportsPeerSelectionState class.
- Added SupportsPeerSelectionState constraint to required places.

- Fix spelling of LedgerRelayAccessPointV1's getter

- `LedgerPeersKind` is a type data, `SingLedgerPeersKind` it's singleton,
  `SomeLedgerPeersKind` universally quantified wrapper. Low level api is using
  `SingLedgerPeersKind`, higher level API (including diffusion) is using
  `SomeLedgerPeersKind`.

### Non-Breaking

- Update dependencies.

- Fixed some issues in the implementation of the simple mempool.

- Fixed a bug in ouroboros churn (used by `dmq-node`), IntersectMBO/ouroboros-network#5290.

- Add `Eq` instance for `SomeLedgerPeerSnapshot`

- Support `Win32-network ^>=0.1`.

- Moved `LogFormatting` and `MetaTrace` instances from `cardano-node` to `ouroboros-network`.
- Added `framework-tracing` and `tracing` sub-libraries to `ouroboros-network.cabal` to support these instances with correct dependencies.
- `framework-tracing` contains instances for lower-level components (e.g. `network-mux`) and depends only on `framework`.
- `tracing` contains instances for higher-level components (e.g. PeerSelection) and depends on `ouroboros-network`.
- Generalized `DebugPeerSelection` and `PeerSelectionCounters` tracing instances to use generic types, removing dependencies on `cardano-diffusion` and `ouroboros-consensus`.

- Add support for ghc-9.14.
- Fix an incomplete case match warning.

- tx-submission: Ensure all eligible downloaded tx's will be submitted to the mempool
- tx-submission: Enforce that no transaction is enqueued to the mempool more than once by the same peer
- tx-submission: Improve testcase generation and inflight test
- tx-submission: Remove global size limit for inflight tx's

- Added a variant of `signalProperty` that takes a property-producing function
  instead of a boolean predicate.

- Introduced SupportsPeerSelectionState class which enhances
  ouroboros-network as a reusable diffusion library.
- The class collects the types of the extra peers and extra tracing.
  It also provides a method to retrieve a view with counters of those
  extra peers as well as exposes the PublicExtraPeersAPI type. The latter
  motivates the removal of extraPeersAPI from PeerSelectionActions record.

- Added types for running ouroboros-network without any extra peer types:
  - NoExtraPeers, NoExtraDebugState, NoExtraState, NoExtraFlags
- Added SupportsPeerSelectionState instance for NoExtraPeers.
- Added some convenience type aliases for running diffusion using NoExtraPeers:
  - OuroborosTracePeerSelection, OuroborosDebugPeerSelection,
    OuroborosPeerSelectionCounters

- Added ToJSON instance for SizeInBytes

<a id='changelog-0.24.0.0'></a>
## 0.24.0.0 -- 2026-01-20

### Breaking

- All `ouroboros-*` were incorporated into `ouroboros-network`, at the same
  time all **Cardano** specific components were pulled into `cardano-diffusion`:

  * `ouroboros-network-protocols`                         -> `ouroboros-network:protocols`
  * `ouroboros-network-protocols:testlib`                 -> `ouroboros-network:protocols-tests-lib`
  * `ouroboros-network-protocols:test`                    -> `ouroboros-network:protocols-tests`
  * `ouroboros-network-protocols:bench`                   -> `ouroboros-network:protocols-bench`
  * `ouroboros-network-framework`                         -> `ouroboros-network:framework`
  * `ouroboros-network-framework:testlib`                 -> `ouroboros-network:framework-tests-lib`
  * `ouroboros-network-framework:sim-tests`               -> `ouroboros-network:framework-sim-tests`
  * `ouroboros-network-framework:io-tests`                -> `ouroboros-network:framework-io-tests`
  * `ouroboros-network-framework:demo-connection-manager` -> `ouroboros-network:demo-connection-manager`
  * `ouroboros-network-framework:demo-ping-pong`          -> `ouroboros-network:demo-ping-pong`
  * `ouroboros-network-mock`                              -> `ouroboros-network:mock`
  * `ouroboros-network:testlib`                           -> `ouroboros-network:ouroboros-network-tests-lib`
  * `ouroboros-network:sim-tests`                         -> `ouroboros-network:ouroboros-network-sim-tests`
  * `ouroboros-network:io-tests`                          -> `ouroboros-network:ouroboros-network-io-tests`
  * `ouroboros-network-testing`                           -> `ouroboros-network:tests-lib`
  * `ouroboros-network-testing:test`                      -> `ouroboros-network:tests-lib`
  * `ouroboros-network-api`                               -> `ouroboros-network:api`
  * `ouroboros-network-api:test`                          -> `ouroboros-network:api-tests`
  * `ouroboros-network-api:bench-anchored-fragment`       -> `ouroboros-network:api-bench`

- The following modules were moved to a different namespace:
  * `ouroboros-network:api` - moved `NodeTo{Node,Client}` modules under `Cardano` namespace
  * `ouroboros-network:api-tests` - moved `NodeTo{Client,Node}.Version` tests
  * `ouroboros-network:api-tests` - moved Test.Cardano.Network.Version
  * `ouroboros-network:mock` - moved its last module to protocols-tests-lib

- Introduced `cardano-diffusion` package.  It contains all `Cardano.Network`
  namespace.

- Added exports to `Ouroboros.Network.PeerSelection`, quite likely you can
  simplify your imports.  If you need Cardano-specific peer selection, try
  importing from `Cardano.Network.PeerSelection` from `cardano-diffusion`
  package.  It re-exports almost all of `Ouroboros.Network.PeerSelection`.

- `PeerChurnArgs{getLedgerStateCtx}` was renamed to
  `PeerChurnArgs{getLedgerPeersAPI}`, to avoid a name clash with
  `PeerSelectionActions{getLedgerStateCtx}`.

- `LocalRootConfig{extraFlags}` was renamed to
  `LocalRootConfig{extraLocalRootFlags}` to avoid a name clash with
  `LocalRootPeersGroup{extraFlags}` field in the `Ouroboros.Network.Topology`
  module.

- `Ouroboros.Network.PeerSelection.PeerSelectionActions.requestPublicRootPeers`
   was renamed as `requestPublicRootPeersImpl` to avoid a name clash with
   `PeerSelectionActions{requestPublicRootPeers}`.

- `linger` function's arm callback now returns a `Maybe Bool`
- `keyedLinger'`s arm callback now returns a `Maybe (Set b)`
- `keyedLinger'`'s arm callback now returns a `Maybe (Set b, DiffTime))`
- The above changes allow those functions to reset signal state on `Nothing`

- `Ouroboros.Network.Server.Simple.with` now requires tracers as argument,
  these should not be nullTracers in production code, although
  `Network.Mux.Trace.ChannelTrace` and `Network.Mux.Trace.BearerTrace` should
  be off by default as they can be extensive, the `Network.Mux.Trace.Trace` can
  be on by default, while `Ouroboros.Network.Server.Simple.ServerTrace` must be
  on as it traces important exception.

- Ouroboros.Network.TxSubmission.Mempool.Simple API changes:
  - `Mempool` is parametrised over `txid` and `tx` types
  - `new` takes `tx -> txid` getter function

ouroboros-network:api:
- Added `LedgerBigPeerSnapshotV23` and `LedgerAllPeerSnapshotV23` constructors to `LedgerPeerSnapshot` type
  to identify network magic and tip block hash when snapshot was recorded
- removed compareLedgerPeerSnapshotApproximate

- Changed the type of `localRoots` to `LocalRoots`.
- Modified `AcquireOutboundConnection` to include an additional parameter: `Provenance`.
- `acquireOutboundConnectionImpl` only creates a new connection if `Provenance` permits it.
- `jobPromoteColdPeer` only creates a new connection if no inbound connection is found and provenance is set to `Outbound`.

- Changed ToJSON for DiffusionMode to agree with the topology file syntax. ReadJSON was already correct.

- Moved `timeLimitsChainSync` from `Ouroboros.Network.Protocol.ChainSync.Codec` to `Cardano.Network.Protocol.ChainSync.Codec.TimeLimits`.
- Added type variable `extraFlag` to `HandleWithExpandedCtx`.
- Added type variable `extraFlag` to `ConnectionManagerWithExpandedCtx`.
- Added type variable `extraFlag` to `ExpandedInitiatorContext`.
- Added type variable `extraFlag` to `OuroborosBundleWithExpandedCtx`.
- Added type variable `extraFlag` to `MiniProtocolWithExpandedCtx`.
- Added type variable `extraFlag` to `RunMiniProtocolWithExpandedCtx`.
- Added type variable `extraFlag` to `Applications`.
- Added type variable `extraFlag` to `NodeToNodeHandle`.
- Added type variable `extraFlag` to `NodeToNodeConnectionManager`.
- Added type variable `extraFlag` to `NodeToNodePeerConnectionHandle`.
- Added type variable `extraFlag` to `PeerStateActions`.
- Added type variable `extraFlag` to `ApplicationHandle`.
- Added type variable `extraFlag` to `PeerConnectionHandle`.
- Added type variable `extraFlag` to `PeerStateActionsArguments`.
- Added parameter `extraFlags` to `PeerSelection.Governor.ActivePeers.belowTarget`.
- Added parameter `extraFlags` to `PeerSelection.Governor.ActivePeers.jobPromoteWarmPeer`.
- Added parameter `extraFlags` to `PeerSelection.Governor.EstablishedPeers.belowTarget`.
- Added parameter `extraFlags` to `PeerSelection.Governor.EstablishedPeers.jobPromoteColdPeer`.
- Added parameter `extraFlags` to `PeerStateActions.establishPeerConnection`.
- Added parameter `extraFlags` to `PeerStateActions.activatePeerConnection`.

- `TxSubmissionMempoolWriter` added tx validation error type parameter,
  `mempoolAddTxs` returns a list of accepted `txids` and a list of rejected
  `txids` with errors.
- `Ouroboros.Network.TxSubmission.Mempool.Simple.getMempoolWriter` changes:
  - supplies the current time to the validation function,
  - removed `ctx` parameter,
  - validation happens in an `STM` transaction, which allows acquiring and
    updating validation `ctx`.

- Change the type of `unwrapCBORinCBOR` and `fromSerialised` to allow inner decoders that may fail.

### Non-Breaking

- Added latch function to `Signal`
- bugfix missed promotion/demotion opportunities in:
  - `ActivePeers.aboveTargetBigLedgerPeers`
  - `ActivePeers.aboveTargetOther`
  - `EstablishedPeers.aboveTargetOther`
  - `EstablishedPeers.aboveTargetBigLedgerPeers`
  - `EstablishedPeers.belowTargetLocal`
  - `EstablishedPeers.belowTargetOther`
  - `ActivePeers.belowTargetLocal`

- `PublicPeerSelectionState`: added `Show` instance.
- `showSignalValue`: cleaner counterexample output.
- `Test.Ouroboros.Network.Utils.dynamicTracer`: added, using  `IOSim`'s `traceM` API.

- The `FromJSON RelayAccessPoints` instance has changed: `0.0.0.0` and `::`
  addresses are forbidden in topology file, they are not valid destination
  addresses and can lead to confusing situations.

- Added `NoThunks` instance for `NodeToNodeVersion`.

- Patched so that it compiles to wasm

- framework: improved handling of `ECONNABORTED` in the simple server.

ouroboros-network:api:
- Added {To,From}JSON instances to `Point` and `Block`
- added {encode,decode}LedgerPeerSnapshotPoint
- added {encode,decode}StakePools

ouroboros-network:
- Removed cardano-slotting dependency
- moved `jobVerifyPeerSnapshot` to cardano-diffusion

- Enforce a minimum churn of established peers based on churned active peers.
- Enforce a minimum churn of known peers based on churned established peers.

- Added `LocalRoots` type in `Ouroboros.Network.PeerSelection.State.LocalRootPeers` with the following fields:
  - `rootConfig` of type `RootConfig`
  - `provenance` of type `Provenance`
- Added `localProvenance` field to `LocalRootConfig`.
- Added a new constructor `InboundConnectionNotFound` for `ConnectionManagerError`.
- Renamed `Test.Ouroboros.Network.Orphans` to `Test.Ouroboros.Network.OrphanInstances`.
- Moved the following instances from `Test.Ouroboros.Network.PeerSelection.LocalRootPeers` to `Test.Ouroboros.Network.OrphanInstances`:
  - `Arbitrary WarmValency`
  - `Arbitrary HotValency`
- Removed duplicated code from `Test.Ouroboros.Network.PeerSelection.Instances` and `Test.Ouroboros.Network.PeerSelection.RelayAccessPoint`, and moved it to `Test.Ouroboros.Network.OrphanInstances`:
  - `genIPv4`
  - `genIPv6`
  - `Arbitrary SlotNo`
  - `Arbitrary PeerAdvertise`
  - `Arbitrary PeerSharing`
  - `Arbitrary AfterSlot`
  - `Arbitrary UseLedgerPeers`
  - `Arbitrary PortNumber`
  - `Arbitrary RelayAccessPoint`
  - `Arbitrary LedgerRelayAccessPoint`
  - `Arbitrary (LocalRootConfig extraFlags)`

- Add support for nothunks == 0.3.*.

- Update dependencies.

- Make dissecting of mux segments in wireshark more robust

- Added keyedTimeout', which allows to reset the timeouts
  when an arbitrary condition is met

- Added field `eicExtraFlags` to `ExpandedInitiatorContext`.
- Added field `defaultExtraFlags` to `PeerSelectionGovernorArgs`.

* Limit the number of failures to 5 before a peer that isn't a localroot, bootstrap peer or public root peer is forgotten.
* Decrease the time blockfetch waits for chainsync to exit in case of an error
* Increase the timeout for chainsync in state StMustReply to between 601 and 911 seconds.

- Compatibility with both `QuickCheck` < 2.15 and >= 2.16

- Improved `Message TxSubmission` ToJSON instance
- Improved `Message KeepAlived` ToJSON instance
- `Ouroboros.Network.TxSubmission.Mempool.Simple` re-export `TxSubmissionMempool{Reader,Writer}` data types.
- `Ouroboros.Network.TxSubmission.Mempool.Simple` is assigning stable `idx`s to `tx`s.
<!-- scriv-end-here -->

## 0.23.0.0 -- 2025-09-10

### Breaking changes

* `Ouroboros.Network.NodeTo{Client,Node}` modules moved to
  `ouroboros-network:cardano-diffusion` (as `Cardano.Network.NodeTo{Node,Client}`)
* Adapt to simplified type of `headerForgeUTCTime` in `BlockFetchConsensusInterface`.
* Type of `defaultSyncTargets` changed.
* Type of `defaultPeerSharing` changed.
* Adapted to changes of `BlockFetchConsensusInterface`.
* `Ouroboros.Network.TxSubmission.Inbound` moved to `Ouroboros.Network.TxSubmission.Inbound.V1`
* `Ouroboros.Network.TxSubmission.Inbound.V1.txSubmissionInbound` takes extra argument: `TxSubmissionInitDelay` (previously configurable through `cabal` flags).
* Removed the `txsubmission-delay` cabal flag.
* `ProtocolErrorRequestedTooManyTxids` includes number of unacked txids.
* Renamed `PeerChurnArgs` field: `getOriginalPeerSelectionTargets` -> `pcaPeerSelectionTargets`
* Renamed `genesisPeerTargets` -> `genesisPeerSelectionTargets` in the following types:
  * `Cardano.Network.Diffusion.Types.CardanoNodeArguments`
  * `Cardano.Network.Diffusion.Types.ExtraPeerSelectionActions`
  * `Cardano.Network.PeerSelection.Churn.ExtraArguments`
  * `Cardano.Network.PeerSelection.Governor.PeerSelectionActions.ExtraPeerSelectionActions`
* Added `localRootPeersGroupToJSON`, `localRootPeersGroupsToJSON`,
`networkToplogogyToJSON` to `Ouroboros.Network.OrphanInstances`
* Removed `ToJSON` and `FromJSON` instances for `NetworkTopology extraConfig
  extraFlags` from `Ouroboros.Network.OrphanInstances`.
* Added `ToJSON` and `FromJSON` instances for `NetworkTopology
  UseBootstrapPeers PeerTrustable` to `Cardano.Network.OrphanInstances`
* Added `localRootPeersGroupFromJSON`, `localRootPeersGroupsFromJSON`,
  `networkTopologyFromJSON` to `Ouroboros.Network.OrphanInstances`

### Non-breaking changes

* Added `IsBlockProducer` type in `Ouroboros.Network.Diffusion.Configuration`.
* Added `Ouroboros.Network.TxSubmission.Inbound.V2`.

## 0.22.1.0 -- 28.07.2025

### Non-breaking changes

- Added `pchPromotedHotVar` to `PeerConnectionHandle` to track when a peer has been promoted to hot
- Added tag `PeerHotDuration` to `PeerSelectionActionsTrace` to indicate how long a remote
  peer has been in hot mode until it was either demoted or closed.

## 0.22.0.0 -- 28.06.2025

### Breaking changes

- Removed `TraceLedgerPeersResult` and `TraceLedgerPeersFailure`
- Changed `TraceLedgerPeersDomains` to accept `[RelayAccessPoint]`
- Removed `TraceLocalRootResult` and changed some other constructors to
  accept `RelayAccessPoint` in lieu of `DomainAccessPoint`, which was removed
- Removed `TracePublicRootResult` and `TracePublicRootFailure`
- Changed signature of `resolveLedgerPeers`, `localRootPeersProvider`, `publicRootPeersProvider`,
  `withPeerSelectionActions` to accept random seed for DNS SRV lookup.
- `TraceChurnMode` removed from `TracePeerSelection`
- `ChurnMode` moved to new `cardano-diffusion` sublibrary
- Created `cardano-diffusion` sublibrary with all cardano specific
  implementation details.
- Removed `Cardano.Network.ExtraArguments` module as it is no longer needed
- Created `Cardano.Network.Diffusion` with its own run function. This function
  initializes the cardano diffusion with all its specific parameters and
  provides a cleaner API that makes explicit what locally configured values it
  depends on.
- Created Cardano `LocalConfiguration` data type
- Simplified `Arguments` / `Applications` / `Interfaces data` type. No longer
  receives a lot of type parameters as some of their fields were moved to
  `DiffusionArguments`
- Removed `readFetchMode` from `Churn.ExtraArguments` and moved it to `LedgerPeersConsensusInterface`.
- Renamed `Arguments` to `DiffusionConfiguration`
- Renamed `Applications` to `DiffusionApplications`
- `runM` function now receives `ExtraParameters` as an argument
- Configurable Mux Egress Poll Interval
- New data type `LedgerRelayAccessPoint`, similar to `RelayAccessPoint` but using unqualified srv domain names (according to CIP#155).
- CBOR encoding of `LedgerRelayAccessPoint` changed (compared to `RelayAccessPoint`).
- JSON encoding of `LedgerRelayAccessPoint` changed (compared to `RelayAccessPoint`), `LedgerRelayAccessPointV1` newtype wrapper is provided.
- CBOR encoding of `RelayAccessPont` changed.
- JSON encoding of `RelayAccessPont` changed.

### Non-breaking changes

* Tracing of DNS results is now directly performed by `dnsLookupWithTTL`,
  which is captured by the new `DNSTrace` type. Results are tagged with
  the new `DNSLookupResult` type. The type of peer that traces are tagged with
  are captured by the `DNSPeersKind` type, which also distinguishes the type
  of ledger peer.
* Added `dispatchLookupWithTTL`
* Fixed CBOR encoding of the `LedgerPeerSnapshot`.

## 0.21.3.0 -- 2025-07-17

### Breaking changes

### Non-breaking changes

* Lower the time to cache DNS errors to at most 15min.

## 0.21.2.0 -- 2025-06-02

### Breaking changes

### Non-breaking changes

* Bugfix retrieve ledger peers from snapshot when `useLedgerPeers: 0`
  in the topology file
* Explicitly provide the following peer selection sync target defaults:
  targetNumberOfRootPeers, targetNumberOfKnownPeers, targetNumberOfEstablishedPeers,
  targetNumberOfActivePeers
* Update peer selection deadline default targets to match agreed upon
  values which the node has been released with in the configuration files
* minor churn bugfixes and improvements

## 0.21.1.0 -- 2025-05-26

### Non-breaking changes

* Lowered default established targets:
  - ledger peers:     30 (deadline mode)
  - big ledger peers: 40 (syncing mode)

## 0.21.0.0 -- 2025-05-13

### Breaking changes

* added `diWithBuffer` to `Interfaces` record which integrates
  support for mux buffered socket bearers
* added `daEgressPollInterval` to diffusion `Arguments` record
  which specifies the cork duration of mux egress queue at the
  application layer. This provides a configurable latency/efficiency
  tradeoff.

### Non-breaking changes

## 0.20.1.0 -- 2025-03-13

* Fixed type signature of `sigUsr1Handler` on `Windows`.

## 0.20.0.0 -- 2025-02-25

### Breaking changes

* Use `miniProtocolStart` for setting start strategy.
  KeepAlive is started with `StartOnDemandAny`, other miniprotocols are
  started with `StartOnDemand`.
- Created `Ouroboros.Cardano.Diffusion.Configuration` and moved all Cardano
  specific configuration values to here.
- Created `Ouroboros.Cardano.Diffusion.Handlers` which holds the
  `sigUSR1Handler` for the Cardano node.
- Created `Ouroboros.Cardano.Diffusion.Policies` that hold the `ChurnMode`
  peer policy used by Cardano node.
- Created `Ouroboros.Cardano.Network.ExtraArguments` that has the
  `ExtraArguments` data type to be plugged as an extension point in the
  Diffusion Stack when instantiating Cardano node.
- Created `Ouroboros.Cardano.Network.LedgerPeersConsensusInterface` that has
  the `LedgerPeersConsensusInterface` data type to be plugged as an extension
  point in the Diffusion Stack when instantiating Cardano node.
- Created `Ouroboros.Cardano.Network.PeerSelection.Churn.ExtraArguments` that has
  the `Churn.ExtraArguments` data type to be plugged as an extension point in
  the Churn governor when instantiating Cardano node.
- Created `Ouroboros.Cardano.Network.PeerSelection.Governor.Monitor` that
  holds all monitoring actions related and used by Cardano Node
  (`targetPeers`, `localRoots`, `monitorLedgerStateJudgement`,
   `monitorBootstrapPeersFlag`, `waitForSystemToQuiesce`).
- Created `Ouroboros.Cardano.Network.PeerSelection.Governor.PeerSelectionActions`
  that has the `ExtraPeerSelectionActions` data type to be plugged as an
  extension point in the Diffusion Stack when instantiating Cardano node.
- Created `Ouroboros.Cardano.Network.PeerSelection.Governor.PeerSelectionState`
  that has the `ExtraState` and `DebugPeerSelectionState` data types to be
  plugged as an extension point in the Diffusion Stack when instantiating
  Cardano node.
- Created `Ouroboros.Cardano.Network.PeerSelection.Governor.Types`
  that has the `ExtraPeerSelectionSetsWithSizes` data type and
  `cardanoPeerSelectionGovernorArgs` function to be plugged as an extension
  point in the Diffusion Stack when instantiating Cardano node.
- Created `Ouroboros.Cardano.Network.PublicRootPeers` that has the
  `ExtraPeers` data type, and `cardanoPublicRootPeersAPI` function function to
  be plugged as an extension point in the Diffusion Stack when instantiating
  Cardano node.
- Created `Ouroboros.Cardano.Network.Types` that has the
  `ChurnMode` data type definition and the `CardanoPublicRootPeers` type alias to
  be plugged as an extension point in the Diffusion Stack when instantiating
  Cardano node.
- Created `Ouroboros.Cardano.PeerSelection.Churn` that has the
  `peerChurnGovernor` (and subsequent auxiliary functions) that is used by
  Cardano Node.
- Created `Ouroboros.Cardano.PeerSelection.PeerSelectionActions`  that has the
  `requestPublicRootPeers` function used to fetch `CardanoPublicRootPeers` and
  is used by Cardano Node.
- In `Ouroboros.Network.Diffusion` changes to `ExtraTracers`,
  `ArgumentsExtra`, `Applications` `ApplicationsExtra` were made to include
  all required extension point type variables. `run` function now is 100%
  polymorphic and independent of Cardano specifics.
- Moved most common Diffusion data types definitions (e.g. `ArgumentsExtra`,
  `ApplicationsExtra`, `NodeToNodeConnectionManager`, etc.) to
  `Ouroboros.Network.Diffusion.Common`. These data types were also changed to
  include the necessary extension points to make them general and polymorphic
  regarding Cardano specific details.
  - `Applications` now has `extraAPI` type parameter used by `laLedgerPeersCtx`
  - `TracersExtra` now has `extraState`, `extraDebugState`, `extraFlags`,
    `extraPeers`, `extraCounters` type parameters
  - `ArgumentsExtra` now has `extraArgs`, `extraState`, `extraDebugState`,
    `extraActions`, `extraFlags`, `extraPeers`, `extraAPI`, `extraChurnArgs`,
    `extraCounters` type parameters.
    - This data type also now includes:
      - `daPeerSelectionGovernorArgs` to enable users to provide their own
        churn governor.
      - `daPeerSelectionStateToExtraCounters` to enable users to provider
      their own `extraCounters` counter function.
      - `daToExtraPeers` to enable users to provide how to construct
      their own `extraPeers` from a DNS lookup result.
      - `daRequestPublicRootPeers` to enable users to provide how to fetch
      their own public root peers. Note that if no custom function is required
      a default one is provided.
      - `daPeerChurnGovernor` to enable users to provide their own churn
      governor. Note that if no custom function is required a default one is
      provided.
      - `daExtraActions` field to enable users to provide their own
        `extraActions`
      - `daExtraChurnArgs` field to enable users to provide their own
        `extraChurnArgs`
      - `daExtraArgs` field to enable users to provide their own `extraArgs`
  - `Interfaces` now has `extraState`, `extraFlags`, `extraPeers`, `extraAPI`
    type parameters.
    - This data type also now includes:
      - `diInstallSigUSR1Handler` field to enable users to provide their own
        SIG USR1 signal handler.
- `Ouroboros.Network.Diffusion.P2P` `runM` and `run` is now fully polymorphic over
  Cardano specific details. It uses default implementations for
  `requestPublicRootPeers` if none is provided
- `Ouroboros.Network.Diffusion.Policies` now only contains a simple peer
  selection policy used by a default churn governor implementation that does
  not depend on Cardano specifics.
- `Ouroboros.Network.PeerSelection.Churn` `PeerChurnArgs` now has `extraArgs`,
  `extraDebugState`, `extraFlags`, `extraPeers`, `extraAPI`, `extraCounters`
  type parameters.
  - This data type also now includes:
    - `getOriginalPeerTargets` which returns the local configured
      `PeerSelectionTargets`
  - `peerChurnGovernor` is now polymorphic and simpler since it does not
  depend on Cardano specifics. This function is should be used as the default
  one if no custom churn governor is provided.
- `Ouroboros.Network.PeerSelection.Governor` `peerSelectionGovernor` is now
  fully polymorphic and does not depend on Cardano specifics. It relies on
  `PeerSelectionGovernorArgs`'s `ExtraGuardedDecisions` data type to insert
  the extra monitoring actions that an user might configure.
- `Ouroboros.Network.PeerSelection.Governor.{Monitor, ActivePeers, BigLedgerPeers, EstablishedPeers, KnownPeers, RootPeers}`
  monitoring actions functions were made fully polymorphic.
- `Ouroboros.Network.PeerSelection.Governor.Types` `PeerSelectionActions` now
  has `extraState`, `extraActions`, `extraFlags`, `extraPeers`, `extraAPI`,
  `extraCounters`.
  - This data type also now includes:
    - `readLocalRootPeersFromFile` for reading the original set of locally
      configured root peers.
    - `extraPeersAPI` field for accessing the `PublicExtraPeersAPI` data type.
    - `extraStateToExtraCounters` to compute `extraCounters` from `PeerSelectionState`
    - `updateOutboundConnectionsState` was *removed* and moved elsewhere since
    it was a Cardano specific function.
    - `extraActions` field to enable users to provide their own
      `extraActions`.
- `Ouroboros.Network.PeerSelection.Governor.Types` `PeerSelectionInterfaces` now
  has `extraState`, `extraFlags`, `extraPeers`, `extraCounters`.
- Created `PeerSelectionGovernorArgs` which contains `ExtraGuardedDecisions`
  in `Ouroboros.Network.PeerSelection.Governor.Types` to enable users to
  extend the peer selection governor monitoring actions and a few other bits
  like when to abort the governor.
- `Ouroboros.Network.PeerSelection.Governor.Types` `PeerSelectionState` now
  has `extraState`, `extraFlags`, `extraPeers`.
- `Ouroboros.Network.PeerSelection.Governor.Types` `DebugPeerSelectionState` now
  has `extraState`, `extraFlags`, `extraPeers`.
- `Ouroboros.Network.PeerSelection.Governor.Types` `PeerSelectionView` now
  has `extraViews`.
- `Ouroboros.Network.PeerSelection.LedgerPeers` `ledgerPeersThread`,
  `withLedgerPeers` and `WithLedgerPeersArgs` have too been refactored to
  accommodate the required extra type parameters.
- Removed `LedgerStateJudgement` from `LedgerPeers` data type in
  `Ouroboros.Network.PeerSelection.LedgerPeers.Common`
- `withPeerSelectionActions` no longer receives `PeerSelectionActionsArgs` as
  this data type was redundant. Instead a callback that creates
  `PeerSelectionActions` is passed and used.

  In the same module (`Ouroboros.Network.PeerSelection.PeerSelectionActions`)
  a default, polymorphic implementation for `requestPublicRootPeers` is
  provided.
- `PublicRootPeers` data type in `Ouroboros.Network.PeerSelection.PublicRootPeers`
  no longer uses Cardano specific notions such as bootstrap peers. It now
  abstracts over them using the `extraPeers` type parameter. All the functions
  were refactored to accommodate this change. Now each function receives a
  callback that is applied to the `extraPeers` field. To make this more
  ergonomic the `PublicExtraPeersAPI` data type was created in
  `Ouroboros.Network.PeerSelection.Types`, which is a record of all
  `PublicRootPeers` manipulation functions.
- Removed `paDNSSemaphore` from `PeerActionsDNS`, this is now passed to
  `WithLedgerPeersArgs`.
- `TraceLocalRootPeers` now has `extraFlags` type parameters.
- `localRootPeersProvider` now receives `PeerActionsDNS` instead of the
  `toPeerAddr` callback.
- `LocalRootConfig` now has `extraFlags` type parameter and field
  (`PeerTrustable` was abstracted out, since this was a bootstrap peers
  Cardano specific type.).
- `LocalRootPeers` now has `extraFlags` type parameter.
- `daForkPolicy` field added to `Ouroboros.Network.P2P.ArgumentsExtra`.

### Non-breaking changes

- Renamed `Test.Ouroboros.Network.Testnet.*` to `Test.Ouroboros.Network.Diffusion.*`
- Refactored tests to compile with library changes and made necessary changes
  to work with the now polymorphic diffusion code.
- Renamed `Test.Ouroboros.Network.{BlockFetch, KeepAlive, TxSubmission}` to
  `Test.Ouroboros.Network.MiniProtocols.{BlockFetch, KeepAlive, TxSubmission}`.
- Created `Test.Ouroboros.Network.PeerSelection.Cardano.Instances` and moved
  Cardano specific types and type-class instances to here.
- Created `Test.Ouroboros.Network.PeerSelection.Cardano.LocalRootPeers` and moved
  Cardano local root peers specific tests to here
- Moved `Test.Ouroboros.Network.PeerSelection.MockEnvironment` to
  `Test.Ouroboros.Network.PeerSelection.Cardano.MockEnvironment`
- Moved `Test.Ouroboros.Network.PeerSelection.PublicRootPeers` to
  `Test.Ouroboros.Network.PeerSelection.Cardano.PublicRootPeers`

## 0.19.0.2 -- 2025-02-03

### Non-breaking changes

* UnknownMiniProtocol error should not crash the node

## 0.19.0.1 -- 2025-01-15

### Non-breaking changes

- Removed `UnsupportedOperation` from rethrow policy.

## 0.19.0.0 -- 2025-01-02

### Breaking changes

* APIs removed from `Ouroboros.Network.{NodeToClient,NodeToNode}` modules:
  * NetworkServerTracers
  * NetworkMutableState APIs
  * withServer
  * ErrorPolicies
  * WithAddr
  * SuspendDecision
* APIs removed from `Ouroboros.Network.NodeToNode` module:
  * IPSubscriptionTarget
  * NetworkIPSubscription
  * NetworkSubscriptionTracers
  * SubscriptionParams
  * DnsSubscriptionTarget
  * DnsSubscriptioinParams
  * NetworkDNSSubscriptionTracers
  * dnsSubscriptionWorker
* Added `AcquireConnectionError` to `PeerSelectionActionsTrace`
* Removed deprecated `ReconnectDelay` type alias.
* Adapted to `network-mux` changes in https://github.com/IntersectMBO/ouroboros-network/pull/4999
* Adapted to `network-mux` changes in https://github.com/IntersectMBO/ouroboros-network/pull/4997
* Use `LocalRootConfig` instead of a tuple.
* Extended `LocalRootConfig` with `diffusionMode :: DiffusionMode` field.
* Added `diConnStateSupply` record field to `Ouroboros.Network.Diffusion.P2P.Interfaces`.

### Non-breaking changes

* Added the `mapTraceFetchClientState` function

## 0.18.0.0 -- 2024-10-17

### Breaking changes

* Introduced `daReadLedgerPeerSnapshot` to `P2P.ArgumentsExtra` which holds
  a `Maybe LedgerPeerSnapshot` from a node's configuration. If present, it
  may be used to pick big ledger peers by the peer selection governor when
  bootstrapping a node in Genesis consensus mode, or in general when
  LedgerStateJudgement = TooOld, subject to conditions in
  `LedgerPeers.ledgerPeersThread`.
* Diffusion run function in P2P mode has new parameters:
    * `daPeerTargets` - replaces daPeerSelectionTargets. `Configuration`
        module provides an API. Used by peer selection & churn governors. Given
        required arguments, it returns the correct target basis to use for churn
        and peer selection governors.
    * `daConsensusMode` - flag indicating whether diffusion should run in Praos
      or Genesis mode, which influences what `PeerSelectionTargets` both
      governors should use. Genesis may use two different sets of targets
      depending on ledger state, while Praos uses only one set. Either set
      once active is appropriately churned.
* Added `daMinBigLedgerPeersForTrustedState` to `ArgumentsExtra` when starting diffusion.
  It is used by `outboundConnectionsState` when signaling trust state when syncing in
  Genesis mode. Default value is provided by the Configuration module.
* Using `typed-protocols-0.3.0.0`.
* `Ouroboros.Network.NodeToClient.connectTo` takes
  `OuroborosApplicationWithMinimalCtx` which is using `Void` type for responder
  protocols.  It anyway only accepts `InitiatorMode`, and thus no responder
  protocols can be specified, nonetheless this might require changing type
  signature of the applications passed to it.  `connectTo` returns now either
  an error or the result of the first terminated mini-protocol.
* `Ouroboros.Network.NodeToNode.connectTo` returns either an error or the
  result of the first terminated mini-protocol.
* Adjusted for changes in `ouroboros-network-framework` (PR #4990)
* Renamed `blockForgeUTCTime` to `headerForgeUTCTime` in `FetchClientPolicy`.

### Non-Breaking changes

* Implemented provision of big ledger peers from the snapshot by `ledgerPeersThread`
* Added property test checking if `ledgerPeersThread` is providing big ledger peers
  from the snapshot when appropriate conditions are met
* Added property tests checking if `LedgerPeerSnapshot` CBOR encoding is valid,
  and decode/encode = id, as well as some property tests for calculating big ledger
  peers
* Implemented separate configurable peer selection targets for Praos and
  Genesis consensus modes. Genesis mode may use more big ledger peers when
  a node is syncing up.
* Implemented verification of big ledger peer snapshot when syncing reaches
  the point at which the snapshot was taken. An error is raised when there's
  a mismatch detected.
* Added `defaultDeadlineChurnInterval` and `defaultBulkChurnInterval` to Configuration
  module. Previously these were hard coded in node.
* Updated tests for `network-mux` changes.
* Dropped all node-to-client versions < `NodeToClientV_16`.

## 0.17.1.2 -- 2024-10-11

### Breaking changes

### Non-breaking changes

* bump for version bounds

## 0.17.1.1 -- 2024-08-27

### Breaking changes

### Non-breaking changes

* bump for bad ref in chap for 0.17.1.0

## 0.17.1.0 -- 2024-08-22

### Breaking changes

### Non-breaking changes

* Bump o-n-api lower bound to 0.9 for new node to client query support
* Added initial delay before requesting transactions in TxSubmission protocol

## 0.17.0.0 -- 2024-08-07

### Breaking changes

* moved `accBigPoolStake` and `reRelativeStake` to ouroboros-networking-api
  in order to expose functionality of creating snapshots of big ledger peers,
  eg. for Genesis consensus mode.

### Non-Breaking changes

* Refactored signature of `LedgerPeers.ledgerPeersThread` for concision
  and use of previously created records for shunting related values around.
- Refactored Testnet suite according to changed Signal API.
- Fixed block fetch client assertion failure
* Make it build with ghc-9.10

## 0.16.1.1 -- 2024-06-28

### Breaking changes

### Non-Breaking changes

- Increase the target number of active peers during bulk sync to account for hot
  trusted localroot peers.

## 0.16.1.0 -- 2024-06-07

### Breaking changes

### Non-Breaking changes

* Don't include peers that are failing in peershare responses.
- Bump io-sim and io-classes
- Refactor testnet

## 0.16.0.0 -- 2024-05-07

### Breaking changes

* Added `daUpdateOutboundConnectionsState :: OutboundConnectionsState -> STM m ()`
  to `Diffusion.Common.Applications`. This callback is to be provided by
  consensus and is propagated all the way to the peer selection governor.

## 0.15.0.0 -- 2024-05-07

### Breaking changes

* Added `dtTraceChurnCounters` to `Ouroboros.Network.Diffusion.P2P.TracersExtra`.
* Added `PeerSelectionView` and `PeerSelectionCounters` (now a pattern synonym)
  which provides sets or sizes of active / established / known sets, and added
  `PeerSelectionCountersHWC` which provides sizes of hot / warm / cold sets.
  The counters cover more groups including: all peers, big ledger peers,
  bootstrap peers, local roots and shared peers.
* `emptyPeerSelectionState` doesn't take targets of local roots.
* Added `AssociationMode` and `LedgerStateJudgement` to `DebugPeerSelectionState`.
  Both should be exposed through `EKG` counters by the node.
* Removed `TraceKnownInboundConnection` and replaced it with
  `TracePickInboundPeers` message in the peer selection tracer.
* Adapted to changes in `ouroboros-network-framework`, in particular the
  outbound governor is using `PublicInboundGovernorState` to implemented light
  peer sharing.

### Non-Breaking changes

* Improved Churn governor by synchronizing according to the counters instead
  of relying on `threadDelay`.
* Added `TraceChurnAction` and `TraceChurnTimeout` trace points of `TracePeerSelection`.
* Added `HasCallStack` to functions which call `pickPeers`.
* Update the bigledger retry state in case of an exception
* Reset public root retry state when transition between `LedgerStateJudgements`.
* Reduce public root retry timer.
* Don't classify a config file with publicRoot/bootstrapPeers IP addresses only
  as a DNS error.
* Renamed `fuzzRnd` to `stdGen` in `PeerSelectionState`
* split `stdGen` in `PeerSelection.Governor.wakeupAction`

## 0.14.0.0 -- 2024-04-04

### Breaking changes

* `newPeerSharingAPI` requires `PublicPeerSelectionState` variable to be passed to it.
* `Diffusion.Arguments` requires `PublicPeerSelectionState`; the integration
  code should make sure both `newPeerSharingAPI` and diffusion receives the
  same mutable variable.
* `TracePeerShareRequest` also includes the number of requests peers.

## 0.13.1.0 -- 2024-03-20

### Non-Breaking changes

* Honour policyPeerShareActivationDelay timeout when peersharing
* Increase timeout to 120s for 'any Cold async demotion' test

## 0.13.0.0 -- 2024-03-14

### Breaking changes

* Added `PeerSharingAPI` with all the things necessary to run peer sharing.

### Non-Breaking changes

* Fix `LedgerStateJudgement` redundant tracing
* Refactored `computePeerSharingPeers` and moved it to
  `Ouroboros.Network.Peersharing`
* Fix 'any Cold async demotion' test
* Let light peer sharing depend on the configured peer sharing flag
* Split churning of non-active peers into an established step and a known step.
* When peer sharing ask for more peers than needed, but only add as many unique
  peers as desired.

## 0.12.0.0 -- 2024-02-21

### Breaking changes

* Moved `LedgerConsensusInterface` type to `ouroboros-network-api`.
* Preserved `PeerAdvertise` information when connecting to peers.
* Added `daReadUseBootstrapPeers` to `ArgumentsExtra`.

* Added `PeerTrustable` to Local Root Peers

* Added new trace constructors for `TracePeerSelection`
* Updated type of constructor in `TraceLedgerPeers`
* Updated type of constructor in `TraceLocalRootPeers`
* Added `TraceDebugState` message to `TracePeerSelection` for tracing
  peer selection upon getting a USR1 sig.
* Changed withPeerSelectionActions and withLedgerPeers signatures

* Removed `computePeers` callback in `daApplicationInitiatorAndResponderMode`.
* Changed `peerSharingServer` to require `PeerSharingAPI`.

### Non-breaking changes

* Limit the rate at which one can discover peers through peersharing.
* Created `PublicRootPeers` and adds `BootstrapPeers` and big ledger peers to
  `PublicRootPeers` abstraction.

* Adjusted `PeerSelectionActions` `requestPublicRootPeers` function to
  provide either only ledger peers or bootstrap peers according to the
  current ledger state. The same for `requestBigLedgerPeers`.

* Added `readLedgerStateJudgement` to `PeerSelectionActions`
* Added `ledgerStateJudgement` to `PeerSelectionState`
* Added `bootstrapPeersFlag` to `PeerSelectionState`
* Added `hasOnlyBootstrapPeers` to `PeerSelectionState`

* Simplified `KnownPeerInfo` by removing `IsLedgerPeer`, `PeerTrustable` and
  `IsBootstrapPeer`

* Preserved `PeerAdvertise` information when connecting to peers.

* Added new monitoring tasks to monitor the bootstrap peers flag, the ledger
  state judgement value and act accordingly (`monitorBootstrapPeersFlag`,
  `monitorLedgerStateJudgement` and `waitForOnlyBootstrapPeers`) .

* Updated other monitoring tasks to consider a possible sensitive state that
  involves the bootstrap peers flag and the ledger state judgement value.

* Improved tracing when peersharing
* set knownSuccessfulConnection for incoming peers
* Don't use minPeerShareTime with GuardedSkip

* `PeerSharingController` is now private and `requestPeers` is exported

* Fix hot demotion by having blockfetch give chainsync a chance to exit
  cleanly before killing it.

* Disable mean reward for new peers

* Fix `targetPeers` monitoring action to use the correct set of local peers
  when in sensitive mode.

* Forget non-established bootstrap peers when transitioning from
  `TooOld` state to `YoungEnough`

* Implemented Churn for bootstrap peers

* Coalesced various diffusion configuration parameters in a new Configuration module which were scattered around previously

## 0.11.0.0 -- 2024-01-22

### Breaking changes

* Renamed `ReconnectDelay` to `RepromoteDelay` - the delay is used after
  demotion to `cold` as well as `warm` state.  A `ReconnectDelay` type alias is
  still provided but deprecated.

* Changed pipelining parameters in `MiniProtocolParameters` from `Word32` to
  `Word16` to match the types elsewhere.

### Non-breaking changes

* The internal `Guarded` type changed.  It is provided with pattern synonyms
  which hide both `Min` and `FirstToFinish`.
* Adds 'unit_reconnect' testnet test
* When churning split restoring known peers and established peers targets into
  two separate steps.
* Fix `KnownPeers.insert` function semantic bug where it could easily misused,
  overwriting values.
* Made (light) peer sharing results advertisable unless already known
* Peer sharing is now delayed for 5minutes for newly established peers.
* `policyPeerShareRetryTime` to 900s

## 0.10.2.2 -- 2023-12-15

### Non-breaking changes

* Use `checked-strict-vars-0.2.0.0`.
* ghc-9.8 support.


## 0.10.2.1 -- 2023-12-14

This release is based directly on top of `ouroboros-network-0.10.1.0`.

### Non-breaking changes

* Fixed a bug in `outbound-governor`: PR #4748.  In rare cases the Outbound
  Governor could lose track of a connection, and thus not being able to
  reconnect to a remote peer.

## 0.10.2.0 -- 2023-12-14

Deprecated release.

### Non-breaking changes

* Fixed a bug in `outbound-governor`: PR #4748.  In rare cases the Outbound
  Governor could lose track of a connection, and thus not being able to
  reconnect to a remote peer.

## 0.10.1.0 -- 2023-11-29

### Non-breaking changes

* Fix random selection of peers to peer share with.
* Fix asynchronous demotions to `Cold` (`CoolingToCold`) not being noticed, hence
  making peers stay in the `inProgressDemotedToCold` set forever.
* Fixed bug where peers with `DoNotAdvertisePeer` flag were being shared
* Fixed peer sharing pool of peers to be shared being confused with the pool
  of peers to request to.

## 0.10.0.1 -- 2023-11-16

### Non-breaking changes

* Use `io-sim-1.3.0.0`.

## 0.10.0.0 -- 2023-11-02

### Breaking changes

* Make chainsync idle timeout configurable.

### Non-breaking changes

* Updated types to accommodate `PeerSharing` data type changes.
* Fixed PeerSharing IPv6 enc/decoding
* Introduce NodeToNodeVersion 13
* Updated types to accommodate `PeerSharing` data type changes:
  * `PeerSharingPrivate` got removed and hence, handshake is now symmetric,
  fixing issue [#4642](https://github.com/intersectmbo/ouroboros-network/issues/4642)
  * This implies that newer peer sharing node versions will see older
  version's `PeerSharingPrivate` as `PeerSharingEnabled`. So older version
  node's should not rely on `PeerSharingPrivate` semantics from newer version
  honest nodes.

* Changed encoding of IPv6 addresses sent over `PeerSharing` mini-protocol.

## 0.9.2.0 -- 2023-10-26

### Breaking changes

* Refactors `PeerSelection.RootPeersDNS` module, enabling more sharing between
  modules and providing just better module organisation overall.
    * Tweaks exports and imports
    * Shares semaphores with `withPeerSelectionActions` and `ledgerPeersThread`

### Non-breaking changes

* Updated KeepAlive client to collect a rtt sample for the first packet.
* Less aggressive churning of established and known peers.
* Added peer sharing to wireshark dissector.
* Added ledger peers to diffusion simulation
* Fixed diffusion tests.
* `demo-chain-sync`: added option parser, added new options.
* Lifted `chainGenerator` to be `Infinite`.
* Strengthened precondition in `pickPeers` to check that the peers to be picked
  from are a subset of the `PeerSelectionState` used to analyze them.
  - This is non-breaking because it reflects the current reality of how peers
    are chosen from `PeerSelectionState`.
* Restructured `txSubmissionOutbound` to prevent an impossible case and
  eliminate the associated error.

* Increase keyed timeout on a testnet test that was failing.

* Adds new constructor to `PeerStatus`: `PeerCooling`. This is in order to
  fix a possible race where a node would be asynchronously demoted to cold
  state, put into the cold set and wrongly forgotten, while its connection
  was not yet cleaned up. This could lead to the peer being added to the known
  set and promoted leading to a `TrConnectionExists` trace in the logs, which
  is disallowed. With this being said, `PeerCold` status is now an
  intermediate status that means the peer is cold but its connection still
  lingers. This extra information warns the governor not to move the peer to
  the cold set just yet.

  Yes it can mean that the governor could promote the peer to hot, however it
  will promptly fail since no mux will be running anyway.

## 0.9.1.0 -- 2023-08-22

### Breaking changes

* Removes `updatePeerSharing` from `KnownPeers` module API

### Non-breaking changes

* Disable light peer sharing if peer sharing is not enabled.
* Do not use light peer sharing in `node-to-client` case (which leads to a memory leak).
* Split `test` component into `io-tests` and `sim-tests`.


## 0.9.0.0 -- 2023-08-09

### Breaking changes

* The counters logged by `PeerSelectionCounters` for local root peers are now
  the number of warm and hot peers per group (before the first one was the
  target of the given group).

* Introduced big ledger peers to the outbound governor.  The breaking changes include:
  - Added new targets to `PeerSelectionTargets` data type

  - Added `requestBigLedgerPeers` to `PeerSelectionActions`.

  - `establishPeerConnection` and `ativatePeerConnection` receive an
    `IsLedgerPeer` argument (which is then passed to mini-protocols via
    `ExtendedInitiatorContext`.

  - The `PeerSelectionState` contains new fields to support big ledger peers.

  - Modified `PickPolicy` type, it is now parametrised by monad `m` rather than
    by an `stm` monad.  With this change the type alias can be used in
   `pickPeers` type signature.

  - `TraceLedgerPeers` renamed some constructors:
      - `PickedPeer  -> PickedLedgerPeer`
      - `PickedPeers -> PickedLedgerPeers`;
    added new ones:
      - `PickedBigLedgerPeer`
      - `PickedBigLedgerPeers`;
    and `FetchingNewLedgerState` constructor has a new field: number of big
    ledger peers.

* Propagated changes from `ouroboros-network-framework` related to the
  introduction of initiator and responder contexts to `RunMiniProtocol` data
  type. These changes include breaking changes to the following APIs:

  - `Ouroboros.Network.Diffusion` is using: `OuroborosBundleWithExpandedCtx`
    for node-to-node applications, `OuroborosApplicationWithMinimalCtx` for
    node-to-client responders.
  - `Ouroboros.Network.NodeToNode` exports `MinimalInitiatorContext` and
    `ExpandedInitiatorContext` data types.
  - `Ouroboros.Network.NodeToClient` exports `MinimalInitiatorContext` and
    `ResponderContext` data types.
  - `Ouroboros.Network.NodeToNode.NodeToNodeProtocols`,
    `Ouroboros.Network.NodeToNode.nodeToNodeProtocols`,
    `Ouroboros.Network.NodeToNode.versionedNodeToClientProtocols`,
    `Ouroboros.Network.NodeToNode.withServer`  were modified.
  - `Ouroboros.Network.NodeToClient.NodeToClientProtocols`,
    `Ouroboros.Network.NodeToClient.nodeToClientProtocols`,
    `Ouroboros.Network.NodeToClient.versionedNodeToClientProtocols`,
    `Ouroboros.Network.NodeToClient.withServer`,
    `Ouroboros.Network.NodeToClient.ipSubscriptionWorker`,
    `Ouroboros.Network.NodeToClient.dnsSubscriptionWorker` were modified.

### Non-breaking changes

* Fixed a small memory leak in `PeerMetrics` (#4633).

* The counters logged by `PeerSelectionCounters` for local root peers are now
  the number of warm and hot peers per group (before the first one was the
  target of the given group).
* Added `getNumberOfPeers` destructor of `NumberOfPeers`.
* Added `NotEnoughBigLedgerPeers` and `NotEnoughLedgerPeers` constructors of
  `TraceLedgerPeers`; Renamed `FallingBackToBootstrapPeers` as
  `FallingBackToPublicRootPeers`.

## 0.8.2.0

### Breaking changes

* light peer sharing
  * Added `TraceKnownInboundConnection` constructor to `TracePeerSelection`
  * Added `readNewInboundConnection` field to `PeerSelectionActions` record.
* The constructor `FetchDeclineChainNoIntersection` was renamed to
  `FetchDeclineChainIntersectionTooDeep` (#4541)
* Include Warm Valency for Local Root Peers
* `TraceLedgerPeers` renamed some constructors:
    - `PickedPeer  -> PickedLedgerPeer`
    - `PickedPeers -> PickedLedgerPeers`;
  added new ones:
    - `PickedBigLedgerPeer`
    - `PickedBigLedgerPeers`;
  and `FetchingNewLedgerState` constructor has a new field: number of big
  ledger peers.

### Non-breaking changes

* Support for decoding Handshake Query Reply in wireshark dissector.
* Support for decoding CBOR payload in wireshark dissector.
* Limit concurrency used by dns resolution.  We only resolve up to 8 dns names
  concurrently for public / ledger peers and up to 2 for local root peers.
  This will affect how quickly node connects to ledger peers when it starts.
* Improved memory footprint of peer metrics (#4620)

## 0.8.1.1

### Non-breaking changes

* Initialise local root peers results `TVar` (#4584).

## 0.8.1.0

### Non-breaking changes

* Do not wrap `ExitCode` in `DiffusionError` wrapper.

## 0.8.0.1

### Non-breaking changes

* Export `Ouroboros.Network.Diffusion.Failiure` constructors.

## 0.8.0.0

### Breaking changes

* Changed how DNS for local root peers works
  - Change TraceLocalRootPeersTrace to include TraceLocalRootDNSMap constructor;
  - Change TraceLocalRootGroups constructor type;
  - Change localRootPeersProvider type signature;
  - Updated tests to reflect the above changes.

## 0.7.0.1

### Non-breaking changes

* Updated to use `ouroboros-network-api-0.5.0.0`.

## 0.7.0.0

### Breaking changes

* Added `DiffusionError` constructor of `Ouroboros.Network.Diffusion.Failure` which kind is now `Type`.

### Non-breaking changes

* Compatible with `ouroboros-network-framework-0.6.0.0` and
  `ouroboros-network-api-0.4.0.0`

## 0.6.0.0

### Breaking changes

* Use `io-classes-1.1`.

### Non-breaking changes

* `ghc-9.4` and `ghc-9.6` compatibility.

## 0.5.0.0 -- 2023-04-19

### Breaking

- Integration of latest `cardano-ledger` and `cardano-base`.

- Add Peer Sharing feature:

  Peer Sharing is a new miniprotocol where nodes can share peer addresses, in order to
  discover new peers. It is only used if enabled. It should be disabled by default. Please
  read this design plan to understand the rationale and how Peer Sharing works with more
  detail:
  https://github.com/intersectmbo/ouroboros-network/wiki/Peer-Sharing-Implementation-Plan

  This new feature includes the following changes:

  - Peer Sharing - MiniProtocol
  - Refactor KnownPeers and EstablishedPeers
  - Refactor old "gossip" Peer Selection mechanism.
  - Changes to Handshake
    - Add new NodeToNode version
    - Add PeerSharing to RunNodeArgs and NodeToNodeVersionData
    - Add versionData (agreedOptions) to ConnectionHandler
    - Add versionData to PeerConnectionHandle
    - New CDDL tests

### Non-breaking

- Fix interop problems between NonP2P and P2P nodes (PR #4465)
- Refactors requestPublicRootPeers to include PeerAdvertise
  - Public Roots Peer Advertise value is now used
- Implement ChainDB to fix header-body split in Diffusion Tests
- Fix DNS issue #4491

## 0.4.0.1 -- 2023-02-24

### Non-breaking

* Fixed bugs in peer state actions & testing framework (PR #4385)

## 0.4.0.0 -- 2023-01-25

* Packages where reorganised:
   * `ouroboros-network-api`: a common api for `network` & `consensus` packages
   * `ouroboros-network-mock`: a mock chain which is used for testing purposes
   * `ouroboros-network-protocols`: implementation & tests of all mini-protocols.
      It contains two public libraries:
         * `ouroboros-network-protocols`
         * `ouroboros-network-protocols:testlib`
* Moved the `ipv6` cabal flag to `ouroboros-network-framework` package.
* Build with `ghc-9.2`.

## 0.3.0.2

### Non-breaking changes

- Fix interop problems between NonP2P and P2P nodes (PR #4465)

## 0.3.0.0 -- YYYY-MM-DD

*

## 0.2.0.0 -- YYYY-MM-DD

*

## 0.1.0.0 -- 2018-09-20

* Initial experiments and prototyping
