# Koios recordings (preprod)

Each `*.json` file beside this one is one recorded Koios answer: the request
(call, method, path, query, body), the status, headers and body of the
answer, the time it was recorded and the SHA-256 of the body.

Provenance: these files are ported unchanged from the recordings of
lambdasistemi/singular at `7d2baa053`
(`offchain/test/fixtures/koios/preprod/`), licence Apache-2.0 on both sides,
recorded from the Koios preprod service on 2026-10-04 and 2026-10-29 (the
`recorded_at` field of each file). The recordings that serve the second half
of the Koios backend are ported the same way: `cli_protocol_params`,
`account_info` (three stake addresses), `asset_info` (two assets) and one
`tx_info`.

Recorded here, not ported: `asset_utxos-8ac9562f-both-names.json`, the
`asset_utxos` answer for the two assets of policy `8ac9562f…` that the policy
query reads; recorded on 2026-12-09 from `https://preprod.koios.rest/api/v1`
with the same request shape as the ported `asset_utxos` recording.

Recorded here, not ported: `submittx-757a9cdb6673659e.json`, the answer of the Koios preprod service to the submission of a transaction that is already on chain (the transaction `c8c5be03…` of the inclusion recording, whose CBOR is the `tx_cbor` recording of it), POSTed to `https://preprod.koios.rest/api/v1/submittx` with `content-type: application/cbor` on 2026-12-14. The node refuses it (its inputs are spent): status 400 and the body of the submission service's validation failure, `TxCmdTxSubmitValidationError`. This changes nothing on chain and needs no key. The request body is the CBOR of the transaction, stored as `{"cbor": <hexadecimal>}` where the other recordings store `{"json": …}`; `sha256` is that of the answer body. A submission that is accepted cannot be recorded without spending: the accepted answers (status 202, the transaction id as a JSON string) are written in the documented form of the service around the real preprod transaction in `test/Lockness/Koios/SubmitSpec.hs`, and no file here claims to be one.

`expected/` holds the expected Lockness objects of each case in plain JSON.
`expected.sh` regenerates it from the recordings with `jq` alone: nothing in
it runs the code under test. Output bytes are not stored there: the test
slices each output from the recorded `tx_cbor` answer of its creating
transaction, with its own CBOR reader.

Limit: when `koios-lockness` exists, these pairs move to a place both
repositories read.
