<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

<!--
### Breaking

- A bullet item for the Breaking category.

-->

### Non-Breaking

- `byteLimitsPeerSharing` allows 5752 bytes per message, 8 bytes less than
  before, so that a message and the header of the mux SDU carrying it fit in
  four 1440-byte TCP segments: network-mux counts SDU headers toward ingress
  limits.

<!--
### Patch

- A bullet item for the Patch category.

-->
