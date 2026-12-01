### Patch

- Include mux SDU headers in node-to-node mini-protocol ingress limits.
  The default queues still accommodate 800 singleton Block Fetch range
  requests and a TxSubmission request window of 1,242 unacknowledged IDs.
  The default ChainSync responder can queue 7,214 separately framed
  `MsgRequestNext` messages. Peer Sharing counts mux headers within its
  existing TCP byte budgets.
