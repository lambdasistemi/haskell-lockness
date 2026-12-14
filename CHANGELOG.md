# Changelog

## Unreleased

- Koios backend: a provider that reads every operation of the format but
  history from Koios in process and answers with the Lockness objects, output
  and transaction bytes cut from the creating transaction as received. It
  declares layer zero. Outputs (every query of the format), transactions, tip,
  served network and inclusion; protocol parameters checked against the
  ledger's bounds; the network time from a pinned era history that is checked
  against Koios's genesis; script registration; mint records; and the first
  link of a lineage. History answers not-covered (issue 11): Koios's listing
  cannot be shown to name every transaction of a block that touches the
  asset. Recorded Koios answers with the expected objects are part of the
  tests.
- Documentation check: every export of the library, its Koios sublibrary and
  the private implementation, record selectors and constructors included, has
  Haddock, enforced by a new hosted job (`nix run .#haddock`).
- Typed interface: the capability profile a provider declares becomes a type,
  a session is typed by it, and code that requires a snapshot or evidence says
  so in its type; opening refuses, naming every missing capability, before any
  operation request reaches the provider. One function per operation of the
  format, with the rules of a read (session, entry count and order, declared
  evidence, scope).
- Seam data format: a Haskell type and a CBOR codec for every object of the
  Lockness seam data format version one, ledger bytes kept as received, and a
  test suite that decodes the pinned Lockness example corpus.
- Build setup: Nix flake, package skeleton with an empty `Lockness.Seam`
  root module, a smoke test suite, and continuous integration.
- Submission: `Lockness.Submit`, one record with one function from a signed
  transaction's CBOR bytes to accepted (with the transaction id), refused (the
  node's validation verdict as received) or not known (with the reason), and
  its Koios implementation `Lockness.Koios.Submitter`. A refusal is only the
  submission service's validation verdict; a connection error of the relay, a
  redirect, a rate limit, a server failure and an answer that does not decode
  are not known, and an accepted answer is believed only when it names the hash
  of the submitted body. The live transport now follows no redirect and sends a
  CBOR body with its content type. A new build gate check fails when the
  planned dependency closure holds a node, ouroboros or ledger package. The
  Koios configuration gains an optional token file: its token is read once when
  a provider or a submitter is built and sent as `Authorization: Bearer` by
  every read and every submission, and an unreadable, empty or non-ASCII file
  is refused with a reason that names the file and never the token. A
  submission is never resent by the HTTP client.
