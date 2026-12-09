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
`account_info` (three stake addresses), `asset_info` (two assets), `asset_txs`
(two assets) and one `tx_info`.

Recorded here, not ported: seven `tx_cbor` answers, one per transaction that
created an output spent or referenced by the five transactions of the
`asset_txs` recording of asset `8ac9562f…bb41081f…` (`00541f9c…`, `2d7c011c…`,
`2ec051f0…`, `5b62a47f…`, `cf20e5bc…`, `dde66980…`, `801a215b…`), recorded on
2026-12-09 from `https://preprod.koios.rest/api/v1` with the request shape of
the ported `tx_cbor` recordings.

Also recorded here, not ported: `asset_utxos-8ac9562f-both-names.json`, the
`asset_utxos` answer for the two assets of policy `8ac9562f…` that the policy
query reads; recorded on 2026-12-09 from `https://preprod.koios.rest/api/v1`
with the same request shape as the ported `asset_utxos` recording.

`expected/` holds the expected Lockness objects of each case in plain JSON.
`expected.sh` regenerates it from the recordings with `jq` alone: nothing in
it runs the code under test. Output bytes are not stored there: the test
slices each output from the recorded `tx_cbor` answer of its creating
transaction, with its own CBOR reader.

Limit: when `koios-lockness` exists, these pairs move to a place both
repositories read.
