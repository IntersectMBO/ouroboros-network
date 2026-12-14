# Bounded incremental receive observations

## Adapter and codec

`Ouroboros.Network.Driver.Progress.progressDriverWithLimits` is an opt-in factory
around `driverWithLimitsAndObservations`, the `driverWithLimits` of
`Ouroboros.Network.Driver.Limits` with an observation tracer. Existing drivers
and runners keep their behavior. Protocol states, element values and transport
input are generic. There is no Leios import, new mux runner or typed-protocols
core modification.

The caller supplies a `ProgressCodec`, an empty-chunk predicate, protocol size
and fatal time limits, a physical input-chunk bound, a state-specific receive
scope acquisition action, a send-completion hook and the ordinary channel.
The factory allocates its observer's state and returns a driver for the
existing peer interpreter. Its state is the ordinary trailing input, which
goes back to the mux runner unchanged, while the observer keeps the read
observations of those bytes for the next receive. Build one driver for each
run of a mini-protocol.

Pass `BL.null` for lazy bytestrings or `BS.null` for strict bytestrings. The
adapter uses the predicate to skip empty reads. Its `dataSize` function must
count encoded bytes and be additive under concatenation for read bounds and
trailing-input accounting. The predicate must agree with `dataSize`: it holds
exactly when `dataSize` is 0. A chunk it accepts is dropped before the decoder
sees it, and a chunk it rejects is published as input, so an empty chunk it
missed would be published as a zero-byte input. It is a separate parameter
because it is cheaper than `dataSize`, which for lazy bytestrings walks every
chunk. An identity codec used directly with `driverWithLimitsAndObservations`
can pass `const False` for emptiness and `const 0` for `dataSize`: there an
empty chunk only reaches the decoder.

The emitter takes a `ByteSpan`: an element's start and end offsets, in bytes,
from the start of the message. A CBOR codec can be built with
`Ouroboros.Network.Driver.Progress.CBOR.mkProgressCodecCborLazyBS`, from an
encoder and a `ProgressDecoder`: a monadic decoder made of cborg decoding
steps, with `liftDecoder Silent` for framing and `liftDecoder Emit` for each
element. It runs each decoding step on the trailing bytes the previous one left
over, rebases each element's span from the decoding step's own origin onto the
message's, and reports it before the next decoding step starts. A codec written
by hand must do the same.

A pipelined receiver installs its immutable request context in `ReceiverEffect`
before `ReceiverAwait`. The factory acquires that context once for each receive
and passes the emitter bound to it to `progressDecode`. The decoder must
genuinely parse complete elements incrementally and call that emitter with
their half-open encoded-byte ranges. Monadic CBOR decoding in decoding steps
already supports this; wrapping an unchanged whole-vector decoder cannot
manufacture element progress.

A `ProgressCodec` serves both directions. `progressEncode` is an ordinary
encoder, so sending needs no emitter: the driver writes the encoded message,
observes its completion and traces it as `driverWithLimits` does.
`progressDecode` takes the emitter of the message it decodes, next to its state
token, and each decoder continuation closes over it. An emitter retained past
its message fails with `ProgressScopeClosed` rather than reaching a later reply.

The codec still returns the ordinary final typed message. That
message retains its normal invariants, including any final element vector;
the terminal handler does remaining accounting rather than ingesting the same
elements again. Protocol-specific framing, declared counts, hashes, sizes and
request membership must be checked by the codec and its consumer. The generic
adapter checks resource bounds and reported ranges; it trusts the codec to
report actual parsed boundaries.

## Receive context and FIFO replies

Here the immutable context is the `ReceiveScope`: a record of fixed limits and
callback closures selected for one message. In a request/response client those
closures must capture the original request identity and its immutable validation
descriptors. They may read/update shared acquisition, cancellation and storage
state. Immutable binding does not mean that all state accessed by a callback
is frozen.

The pipelined receiver already knows which request's reply comes next. It
installs that request's scope in `ReceiverEffect` before its `ReceiverAwait`.
When the driver begins the corresponding `recvMessage`, it calls the supplied
scope-acquisition action once and retains the returned record throughout that
decode. The driver does not select a request from a queue or infer request
identity from the protocol state token.

For example, with requests A then B awaiting FIFO replies, A's decoder retains
A's original descriptors, progress handler, terminal handler and abort handler.
Replacing the installed scope with B's or logically reassigning A's work cannot
redirect those callbacks. Only when A's wire reply ends does the receiver move
to the next response and capture B's scope. Cancel acknowledgments/control
replies need their own appropriate scope, including zero-element limits.

The generic interface also permits non-FIFO protocols and server-side receives:
the caller always owns the choice of scope for the message about to be decoded.
The FIFO rule belongs to the client's request/response contract.

## Observation boundaries

The send hook runs after the ordinary channel write returns, with a monotonic
time observed at that boundary. It includes channel backpressure. It receives
the original typed message so the caller can correlate the attempt registered
before sending. A blocked or interrupted write has no successful completion
observation. There is no ordering requirement relative to optional tracing.

A pipelined client sends from one thread and receives in another, so the send
hook is not ordered with the receive callbacks, not even with those of the
reply to the same request. While a send is blocked by mux egress backpressure,
its reply's scope can be acquired and wait for input; if the sending thread is
delayed after the write, even the reply's terminal callback can run first. A
consumer must not rely on the send hook to arm a deadline before its reply
arrives, to bound latency from below, or to advance a FIFO of attempts.

`receiveStarted` begins the pinned response before any retained input is
reported. After a new nonempty channel read passes its chunk bound,
`receiveInputStarting` runs before taking its timestamp or updating private
input bookkeeping. `receiveInput` publishes the original read observation before
decoding. A consumer with soft deadlines can atomically protect this bounded
publication interval, including a suspension between timestamp capture and its
publication. Empty chunks and EOF never invoke `receiveInputStarting`.

`receiveAwaitInput` runs when available input has been exhausted, before waiting
for another read. It must release any local publication/validation protection;
a stalled network read remains subject to the original deadline. The next
nonempty read starts another bounded publication step. These callbacks must not
renew deadlines or leave a protection pending while awaiting network input.

`receiveComplete` reports the terminal receipt and whether nonempty input remains
for the next message, before returning to the typed receiver. A FIFO consumer
must publish that retained-input fact before terminal settlement can activate
the successor's timer. The successor's start callback atomically replaces the
buffer protection with its own publication step. If it needs more input, its
await callback releases that protection. The input ledger retains every
original observation; buffered messages are never restamped. Protection belongs
to the original receive/session and must be cleared on abort or close. Known
late input remains late even if later replies are buffered. Validation tokens,
soft deadlines and the atomic coordination of these facts remain consumer-owned.

Each `ProgressEvent` has its zero-based element index, encoded range, value and
the read observation of its final required byte. `MessageReceipt` similarly
contains the original terminal byte count and time. A second message decoded
from an earlier read retains that read's time even if its decoder, tracer or
consumer runs later. These are local channel observations, not physical socket
timestamps or fresh transport reads at each decoding step.

## Bounds and input ownership

Each scope supplies `ProgressLimits`: maximum consumed message bytes, encoded
element bytes and element count. The tighter of the message bound and the
existing protocol-state byte limit applies. Before invoking a progress
consumer, the adapter checks:

- The range is nonempty and does not overlap an earlier element.
- Its endpoint is within already supplied input and the message limit.
- Its encoded length and index fit the element and count bounds.

These checks apply even when the final physical read also contains the next
reply. Charging the entire read to the current message would reject legitimate
coalescing; relying solely on the old driver's final check would publish an
oversized element too early. Replies without element events still receive a
checked terminal byte bound. Set the element count to zero for such contexts.

A reply longer than the applicable bound fails as soon as that is known: when
an element ends beyond it, when the decoder has taken more bytes than the bound
and still asks for input, or when the decoded message is longer. A partial
reply which already exceeds the bound therefore fails without waiting for more
input. The failure is the tighter bound's: `ExceededSizeLimit`, as with
`driverWithLimits`, when the protocol limit is tighter or equal, and
`ProgressMessageLimit` when the scope's bound is tighter. The adapter checks
before the driver's own size checks, so which failure a reply gets depends
only on the bounds, never on how the reply was split into reads.

Physical reads have an explicit chunk bound matching the caller's ingress
capacity. It must be positive and below 1 GiB (`maxChunkBound`); real chunks
are likely under 1 MiB. Message/element/chunk bounds and the sizes the adapter
reports use `SizeInBytes`, element counts use `Word32`, and byte offsets, such
as a `ByteSpan`'s, use `Word`. The protocol limit is a native `Word`, compared
with the scope's bound before any narrowing. As a reply that outgrows its bound
fails before the next read, a read adds to at most that bound, so decoder input
is at most the bound plus one physical chunk. A decoder can read past its
message's end, so a receive can start with more input than that, left over from
the previous reply and spanning several reads; it obeys the same bound for that
reply. Either way it stays at most the message bound plus one chunk. Cumulative
and cursor arithmetic use `Word`, like `ProtocolSizeLimits`. On a 32-bit
platform the scope's message bound is capped at `maxBound` less the chunk
bound, over 3 GiB, so that sum fits in `Word` there too; on 64-bit the cap is
never the tighter bound. Subtractions follow a check that they cannot
underflow, and narrowing to `SizeInBytes` occurs after checking the
corresponding bound; a failure reports a size beyond `maxBound` as `maxBound`.
A read longer than the chunk bound fails before any input or progress callback.
The adapter has no arbitrary-precision counters.

Each retained metadata span contains a positive byte count and one timestamp.
Span prefixes are dropped as checked endpoints advance. The last endpoint time
is retained for a terminal coincident with the final element. The number of
spans is bounded by the represented nonempty input bytes; empty reads cannot
grow the ledger. The driver skips an empty read and
reads again without yielding, so the channel must block for input rather than
return empty input repeatedly. Mux channels block until bytes arrive, and the
socket channel reports an empty read as EOF. Completed scopes clear their
temporary state.

`driverWithLimitsAndObservations` runs `driverWithLimits` unchanged, with its
decoding, byte-limit, timeout and tracing loops, over a channel whose reads it
reports to an observation tracer. It also reports the start, end and failure
of each receive and the return of each send, synchronously and masked. The
adapter is such an observer. It acquires each receive's scope at its start and
binds the decoder's emitter to it. A decorator on the decoder stops a reply
that outgrows its bound and records the message's endpoint as its terminal
receipt. The observer keeps the observations of the following reply's bytes
for the next receive. Consumers must account for their own retained decoded
values and storage handoffs.

## Receive lifetime

The driver installs its failure handler under `mask` before it reports the
start of a receive. The adapter acquires the scope while handling that report
and registers it for abort cleanup. Masking prevents asynchronous cancellation
in the handoff between `getScope` returning and that registration. This
follows the usual bracket pattern: acquire while masked with cleanup in place,
then use `restore` for interruptible receive work. Masking postpones
asynchronous exceptions; synchronous failures still propagate, and blocking
interruptible operations can still be canceled. The adapter allocates its
bookkeeping and evaluates the protocol limit before acquiring the scope, so
nothing that can fail or be interrupted lies between the successful scope
return and its registration.

The **scope provider** (the supplied `getScope` action) owns any partial
acquisition before it successfully returns. If it claims a receive token and
then fails before returning the scope, it must undo that claim itself. The
adapter has not received a scope and cannot invoke its abort callback: the
provider's exception propagates unchanged. A provider that only reads an
existing scope has nothing extra to undo. On a successful return,
abort-cleanup ownership transfers to the adapter, which registers the scope
before running its callbacks or decoding. All callbacks
are synchronous, masked and bounded. They
must not wait on storage or create unbounded queues/threads. Request validation
and the transfer of accepted values into reserved storage capacity are
consumer responsibilities.

Decode, size, time, consumer and asynchronous failures abort the original scope
once. The driver aborts only the reply being received. Requests whose replies
never started belong to the consumer: when the mini-protocol stops, for example
because a pipelined client is torn down with requests outstanding, the consumer
must clean them up itself. Accepted earlier elements remain consumer-owned. A completion callback
which throws is an unsuccessful receive and also invokes abort cleanup, so
terminal acceptance and storage ownership must be updated atomically by the
consumer. An abort callback must perform bounded cleanup; if it throws, that
exception propagates and cleanup is not invoked again. Both success and failure
permanently close the emitter; retaining it cannot retarget a later response.

The old fatal message timeout remains distinct from a consumer's soft checkpoint
deadline. Scope acquisition and start/terminal callbacks must themselves remain
bounded; the existing decoder guard is not a general callback watchdog.

## Validation and consumer integration

The framework driver tests exercise CBOR decoding in decoding steps, ordinary
mux runners, fragmentation, coalescing, lazy and strict bytestring input,
pre-callback limits, callback failures, fatal timeouts and cancellation.
Protocol-specific codec validation and storage ownership remain consumer
integration responsibilities.
