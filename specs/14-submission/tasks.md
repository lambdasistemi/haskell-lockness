# Tasks

## Slice: submission

- [ ] submit-interface: the `Lockness.Submit` module with the record, the signed transaction and the three results, documented.
- [ ] cbor-request-body: the request body type with a CBOR case, sent with its content type; no redirect followed.
- [ ] koios-submitter: the Koios submitter over a transport and over the live transport, refusing a bad configuration as the reads do.
- [ ] classify-every-answer: every row of the rejection table classified as the spec states, over recorded or written answers, including singular#415, #836 and #873.
- [ ] refusal-recording: the preprod refusal recorded by resubmitting a transaction already on chain, with its provenance.
- [ ] inclusion-after-submission: the id of an accepted submission finds the transaction through the inclusion read, over recordings.
- [ ] redirect-not-followed: a loopback stand-in shows a redirected submission is sent once and is not known.
- [ ] dependency-closure-check: the closure check in the build gate, shown red on a forbidden package and on an empty closure.
- [ ] submission-docs: README section, changelog entry, Haddock of every export.
