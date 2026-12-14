# Tasks

## Slice: submission

- [x] submit-interface: the `Lockness.Submit` module with the record, the signed transaction and the three results, documented.
- [x] cbor-request-body: the request body type with a CBOR case, sent with its content type; no redirect followed.
- [x] koios-submitter: the Koios submitter over a transport and over the live transport, refusing a bad configuration as the reads do.
- [x] classify-every-answer: every row of the rejection table classified as the spec states, over recorded or written answers, including singular#415, #836 and #873.
- [x] refusal-recording: the preprod refusal recorded by resubmitting a transaction already on chain, with its provenance.
- [x] inclusion-after-submission: the id of an accepted submission finds the transaction through the inclusion read, over recordings.
- [x] redirect-not-followed: a loopback stand-in shows a redirected submission is sent once and is not known.
- [x] dependency-closure-check: the closure check in the build gate, shown red on a forbidden package and on an empty closure.
- [x] submission-docs: README section, changelog entry, Haddock of every export.
- [x] provider-token: the optional token file of the Koios configuration, sent as the bearer header by reads and submission, with its refusals.
