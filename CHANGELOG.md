# Changelog

## Unreleased

- Walking a unique token: `walkUniqueToken` rebuilds the history of a token that exists once on the chain from any provider of the seam. It walks back from the output holding the token, through the one spent input that held it, to the newest checkpoint the caller gave that is still on the chain (named as the intersection) or to the mint (no intersection, said so), and answers the steps newer than the intersection, oldest first, each with the transaction as received and the outputs that held the token, their bytes cut from the creating transactions. It starts from the live output, a named output or a transaction that spent the token (a burn included). Refusals are named: several or no live output, a start without the token, several inputs or several outputs of one transaction holding it, a transaction with no origin, a transaction not supplied, material that does not decode, a refusal of the reader. The creators of a step's spent inputs are read in one request, none twice; a provider that walks lineage is asked before a request for a creator not yet read or supplied, from the output being expanded and with every checkpoint as the frontier, what it supplied is kept until used, and the answer is the same. `Lockness.Seam.Body` reads a transaction's spent inputs (collateral inputs when invalid), outputs, held assets and mint with CBOR only, every value and mint decoded as the shape the format declares; the Koios backend cuts bodies with it. Recorded Koios answers for the registry state token of the preprod deployment (a mint and four moves) are part of the tests.
- The seam without sessions, at version two of the Lockness data format: every
  request names its network, a read of the chain state names the chain point
  it stands at or asks at the tip, and its answer states the network and the
  point it was bound to. The acquisition, the session, the session id, the
  session-ended refusal, the session scope and the release are gone; reading
  starts with `withProvider`, which asks the capability profile once and
  refuses, naming every missing capability, before any read. The provider is a
  record of thirteen functions, the profile and the held points among them,
  that a ledger provider can build in process. A named point is a value only a
  provider that reads at named points admits. A read at a point the provider
  does not hold is refused by name; an answer bound to another point than the
  one named, or carrying evidence of an undeclared kind or a witness without a
  point, is refused; a provider that reads at no named point answers every
  read, the profile query and the archive reads included, at the unnamed tip,
  and a served network that is not the network of its answer is refused. Transactions and lineage answer found or not found. The
  Koios backend reads at the tip, refuses a named point without asking Koios
  and answers the layer-zero profile.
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
  the reader is typed by it, and code that requires reads at named points or
  evidence says so in its type; the profile comparison refuses, naming every
  missing capability, before any read reaches the provider. One function per
  operation of the format, with the rules of a read (answer binding, entry
  count and order, declared evidence).
- Seam data format: a Haskell type and a CBOR codec for every object of the
  Lockness seam data format (version one, now version two), ledger bytes kept as received, and a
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
