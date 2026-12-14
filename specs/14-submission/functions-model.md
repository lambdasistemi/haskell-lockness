# Functions

| Module | Function | Arguments → result |
|---|---|---|
| `Lockness.Submit` | `submitTx` (field of `Submitter`) | `signed :: SignedTransaction` → `IO SubmitResult` |
| `Lockness.Koios.Wire` | `submitTxRequest` | `transaction :: ByteString` → `HttpRequest` (post to `/submittx`, CBOR body) |
| `Lockness.Koios.Submit` | `koiosSubmitterVia` | `transport :: Transport`, `config :: Config` → `IO (Either Text Submitter)`; refused with the reason the reads give |
| `Lockness.Koios.Submit` | `classifySubmission` | `transaction :: ByteString`, `answer :: Either Text HttpResponse` → `SubmitResult`; pure |
| `Lockness.Koios.Submitter` | `koiosSubmitter` | `config :: Config` → `IO (Either Text Submitter)`; over the live transport |
