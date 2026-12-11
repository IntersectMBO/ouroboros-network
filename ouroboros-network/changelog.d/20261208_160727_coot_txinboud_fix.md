### Breaking

- `PeerTxLocalState` has a new field, `peerParkedTxIds`, and
  `PeerTxInFlight` a new field, `pifRetracted`.

### Non-Breaking

- The tx-submission inbound, V1 and V2, fetches a tx that the outbound
  announced again while an earlier occurrence of its txid was still
  unacknowledged: the tx left the outbound's mempool and was added back.
  The outbound serves a requested txid from its oldest unacknowledged
  occurrence, the dead one, so the inbound used to receive nothing and
  never request the tx again.  It now holds such a txid back (V1:
  deferred, V2: parked) until the earlier occurrences are acknowledged,
  and requests it then.  In V2 an omission of a parked txid's body costs
  the peer nothing, and the review of doomed entries spares the keys a
  peer omitted while their occurrence is still unacknowledged, so that a
  re-announcement finds the same key.
- `heldDoomed` is exported for tests.
