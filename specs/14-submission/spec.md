# Submission beside the read seam

Issue: https://github.com/lambdasistemi/haskell-lockness/issues/14

## User stories

- As the author of a program that writes to the chain (the shared wallet, Singular, cardano-keri, the tip board), I hand a signed transaction's CBOR bytes to one submitter value and learn one of three things: it was accepted, with its transaction id; the ledger refused it, with the node's rejection as given; or the outcome is not known, with the reason.
- As that author, I never read a refusal when no ledger judged the transaction: a connection error, an outage, a redirect or an unreadable answer is "not known", so I go on to check inclusion instead of abandoning a transaction that may land.
- As that author, after an accepted submission I find the transaction through the existing inclusion read, using the id the submitter returned.
- As a maintainer, I see in CI that the package's dependency closure contains no node, ouroboros or ledger package, so the submitter costs consumers nothing heavier than the reads already do.

## Requirements

- `submit-interface-beside-the-seam`: the submission interface is its own module of the main library, outside the seam's data format and operations. It is one record with one function: signed transaction bytes in, a result out. It names no Koios, node or ledger type.
- `three-outcomes-by-type`: the result has exactly three constructors: accepted (transaction id), refused by the ledger (the node's rejection as given, as received bytes), not known (a reason in words).
- `not-known-is-never-a-refusal`: the result is a refusal only when the answer is the node's validation verdict on the transaction. Everything else is not known: no answer (connection error, timeout, an exception of the transport), a redirect, a rate limit, a server failure, an answer at 400 that is not a validation verdict (the relay could not reach its node, singular#415 and #836; a body that does not decode, singular#873), and any other status.
- `accepted-id-is-the-submitted-transaction`: the result is accepted only when the answer names, as a transaction id, the blake2b-256 hash of the body of the submitted transaction. An answer that names another id, or no readable id, is not known.
- `sent-at-most-once-per-answer`: the submission is issued once. A redirect is not followed: it is the answer, and not known. Nothing is retried.
- `koios-implements-it`: the Koios backend implements the interface with the transport, configuration and HTTP client its reads use. The constructor refuses a configuration the reads refuse, with the same reason.
- `inclusion-sees-the-accepted-id`: the id of an accepted submission, given to the existing inclusion read, finds the transaction.
- `token-sent-by-reads-and-submission`: the Koios configuration has an optional token file. When it is set, the token is read once, when a provider or a submitter is constructed, and every request of both carries `Authorization: Bearer <token>`; when it is not set, no request carries an Authorization header. A token file that cannot be read, or whose content after stripping surrounding white space is empty or holds a character outside visible ASCII, makes the constructor refuse with a reason that names the file and never the token. No redirect is followed, so the token never reaches a host other than the configured one (singular#820).
- `no-node-in-the-closure`: the planned dependency closure of the package has no package of the node, ouroboros or ledger families; a check in the CI build gate fails when one appears.

## Rejection behaviour

| Answer of the service | Result |
|---|---|
| none: connection, DNS, TLS, timeout, transport exception | not known |
| 2xx naming the id of the submitted body | accepted |
| 2xx naming another id, or no readable id | not known |
| 3xx | not known, not followed |
| 400 whose body is the submission service's validation failure | refused, body as received |
| 400 with any other body (connection error of the relay, undecodable) | not known |
| 429, 5xx, any other status | not known |

## Observable success

- Unit tests over recorded Koios answers give each row of the table above its result, including the cases of singular#415, #836 and #873 as not known.
- A recorded exchange shows a submitted transaction found by the inclusion read with the id the submitter returned.
- A loopback exchange shows a read and a submission carrying the bearer header when a token file is configured, and no Authorization header without one; a missing or malformed token file is refused, naming the file.
- The build gate's closure check is green, and red on a closure that holds a forbidden package.

## Limits

- An accepted answer cannot be recorded without spending on a public network. The accepted answers in the tests are written in the submission service's documented form (a JSON string of the id, status 202) around a real preprod transaction; the refused answer is recorded from preprod by resubmitting a transaction already on chain, which changes nothing on chain.
- The refusal is carried as the node's answer as given; decoding it into a typed ledger rejection is not done here.
- The token tests use a loopback stand-in: a recording from the live service needs a real token, which was not used.
- No retry and no inclusion polling: the caller decides what to do with "not known".
