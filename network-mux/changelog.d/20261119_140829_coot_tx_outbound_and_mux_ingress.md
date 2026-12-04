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

<!--
### Non-Breaking

- A bullet item for the Non-Breaking category.

-->

<!--
### Patch

- A bullet item for the Patch category.

-->
