<!--
A new scriv changelog fragment.

Uncomment the section that is right (remove the HTML comment wrapper).
For top level release notes, leave all the headers commented out.
-->

<!--
### Breaking

- A bullet item for the Breaking category.

-->

<!--
### Non-Breaking

- A bullet item for the Non-Breaking category.

-->

### Patch

- `cardano-diffusion:cardano-diffusion-tests-lib`: the testnet node's KeepAlive
  initiator runs `keepAliveClientWithRtt` under
  `bracketKeepAliveClientWithRtt`, and its ChainSync, BlockFetch and KeepAlive
  clients register under the peer's `ConnectionId` rather than its address.
