<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

### Breaking

- `connectToNodeWithMux` and `connectToNodeWithMux'` start the negotiated
  mini-protocols before they start the mux, and pass their completion actions
  (`[MiniProtocolCompletion mode m (Either a b)]`) to the callback as a new
  last argument.  `simpleMuxCallback` is replaced by `registerMiniProtocols`
  and `waitForFirstMiniProtocol`.  `Server.Simple.with` no longer requires
  `NFData b`.

<!--
### Non-Breaking

- A bullet item for the Non-Breaking category.

-->

<!--
### Patch

- A bullet item for the Patch category.

-->
