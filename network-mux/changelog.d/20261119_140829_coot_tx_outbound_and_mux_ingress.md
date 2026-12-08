<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

### Breaking

- `Network.Mux.Codec` replaces `decodeSDU` with `decodeSDUHeaderLazy` and
  `decodeSDUHeaderStrict`. Both return an `SDUHeader` for the caller to pair
  with the payload.
- `Network.Mux.Types` exports `ReadBuffer` without its constructor and
  fields.  The socket bearer keeps in it a view of its receive buffer, which
  the next read from the socket overwrites, so only a bearer may read it.
  Get a `ReadBuffer` from `withReadBufferIO`.

### Non-Breaking

- While the mux is stopping, the completion action `runMiniProtocol` returns
  waits until the mux has stopped or failed, unless the mini-protocol
  completes first.  It used to return `Shutdown Nothing Stopping` at once,
  which dropped the failure of a mux which then failed, e.g. after
  a mini-protocol was killed, and was not the result later reads returned.
- When a mini-protocol, the muxer or the demuxer fails, the mux cancels its
  mini-protocols before its status is `Failed`, as it already did when
  a mini-protocol was killed.  A mini-protocol which completed in between
  changed the result of its completion action from `Shutdown (Just e)
  (Failed e)` to its own.  The mux is `Stopping` until they are cancelled,
  so `runMiniProtocol` then throws `Shutdown Nothing Stopping`.
- `run` marks the mux `Failed` with any exception which ends it while the
  mux is still `Ready` or `Stopping`, e.g. one a tracer throws, and traces
  `TraceState Dead`.  It used to do so only for asynchronous exceptions:
  after any other, `stopped` and the completion actions `runMiniProtocol`
  returns blocked forever.  A mux which has stopped or failed keeps its
  status.  When the thread which runs `run` was killed after that, the
  status used to become `Failed` with the asynchronous exception, which
  changed the result of the completion actions, and of `stopped`, after
  they had returned the mux's own.

<!--
### Patch

- A bullet item for the Patch category.

-->
