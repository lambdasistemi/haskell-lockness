# Data

## SignedTransaction (`Lockness.Submit`)

- The CBOR bytes of a signed transaction, as the caller holds them. Never re-encoded.

## SubmitResult (`Lockness.Submit`)

- `Submitted` with the transaction id (`Lockness.Seam.Objects.TxId`): the service accepted the transaction, and the id it named is the blake2b-256 hash of the submitted body.
- `Rejected` with bytes: the node's validation verdict, the body of the answer as received.
- `NotKnown` with a reason in words: anything else. Never a refusal.

## Submitter (`Lockness.Submit`)

- One field: the function from a signed transaction to a result, in IO. It never throws for a failure of the service; a synchronous exception of its transport is `NotKnown`.

## RequestBody (`Lockness.Koios.Transport`)

- No body, a JSON value, or CBOR bytes. Replaces the optional JSON body of a request; a recording matches a request on it.

## Config (`Lockness.Koios.Config`)

- Gains `configTokenFile :: Maybe FilePath`, `Nothing` in `defaultConfig`: the file the bearer token is read from.
