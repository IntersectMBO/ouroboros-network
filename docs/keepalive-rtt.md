# Cached KeepAlive RTT observations

## Observation

`KeepAliveRtt` contains the raw elapsed time of the latest successful KeepAlive
exchange and its monotonic completion time. The client observes completion on
entering the successful response continuation, after the protocol has checked
the response cookie. This includes local driver/channel overhead; it does not
claim a timestamp at the physical socket boundary.

`keepAliveClientWithRtt` publishes both fields together, in the same STM
transaction as the existing GSV update and before optional tracing. Consumers
read functional state, including when tracing is disabled or slow. GSV smoothing
and its send-based `sampleTime` retain their previous meaning. The new raw
observation neither changes the GSV estimator nor interprets it as a percentile.

Network publishes measurements. Consumers choose freshness thresholds,
fallbacks, headroom, caps and any subsequent smoothing.

## Connection lifetime

`bracketKeepAliveClientWithRtt` allocates a new observation cell alongside the
existing GSV registration. `lookupKeepAliveRtt` returns an opaque read-only
`KeepAliveRttReader` for that cell. A missing registration returns `Nothing`;
`readKeepAliveRtt` returns `Nothing` until the first successful exchange. Neither
operation waits for a new measurement.

Capture the reader in the consumer's connection context, then retain it across
requests and fetch-session restarts on that live registration. Do not look up
the peer key afresh for every RTT read: that would lose the lifetime binding.

When KeepAlive exits, cleanup permanently retires the cell and removes its
registry entry before waiting for any BlockFetch cleanup. Existing readers then
return `Nothing`. A replacement registration at the same key gets a fresh cell.

The control message alone decides how long the client runs, and the
registration follows the client: cleanup runs only once the client has ended.
The client accepts a sample only while its control message is not `Terminate`,
checked in the transaction that publishes the raw RTT and updates the GSV. Once
it says `Terminate`, a response publishes nothing, leaves the GSV alone, emits
no `AddSample` trace, and the client ends without waiting for the next probe
interval.

The client's control message, `keepAliveCntrlMsgSTM`, is the connection's until
the registration is retired, and `Terminate` after. Run the client inside its
bracket, where retirement cannot precede the client's end. A client which
outlives its bracket, such as a response continuation kept beyond it, then
publishes nothing and ends on its next response, rather than updating the GSV
of a later registration at the same key.

Scope follows the KeepAlive registration associated with the connection. A fetch
restart alone does not remove its sample. Restarting KeepAlive itself creates
a fresh registration and conservatively returns to absence, even if the
transport remains live.

## Compatibility and integration

The existing `keepAliveClient` and `bracketKeepAliveClient` signatures remain
available. The old client keeps producing GSV estimates without publishing raw
observations; like the new one, it accepts samples only until its control
message says `Terminate`. Applications that need raw measurements pair
`bracketKeepAliveClientWithRtt` with `keepAliveClientWithRtt`: the bracket takes
the connection's `ExpandedInitiatorContext` and passes the registration's
opaque `KeepAliveClientContext` to the client.

The bracket takes the peer key, `eicConnectionId`, and the control message,
`eicControlMessage`, from that one record, so both belong to the same
connection; registries used with it are therefore keyed by `ConnectionId`. The
producer context contains the registered peer (`keepAlivePeer`), the shared GSV
map (`keepAliveGsvContext`), the control message (`keepAliveCntrlMsgSTM`) and a
private observation cell. The client takes all of them from the context, so it
cannot publish one registration's RTT while updating and tracing another
peer's GSV. `publishKeepAliveRtt` never changes a retired cell, so retired
readers stay empty.
The registry's new `rttRegistry` contains read-only handles and is independent of
the hot BlockFetch-client set. Warm peers can therefore acquire RTT measurements.

KeepAlive tests cover publication timing, absence, raw versus smoothed data,
reader reacquisition, reconnect, responses after retirement and after
`Terminate`, cancellation, unanswered probes and legacy behavior. The existing
BlockFetch lifecycle check includes the new registry in its final leak
assertion. Consumers own their own freshness policy and deadline calculations.
