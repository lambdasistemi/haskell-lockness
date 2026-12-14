# haskell-lockness

As a Haskell application developer, read the Cardano chain at a selected point through one typed interface, whatever ledger provider serves it, and receive every answer with its evidence, ready for your own verification.

This library is the [Lockness](https://github.com/lambdasistemi/lockness) chain-reading seam in Haskell: exactly the interface Singular and cardano-keri consume. Lockness defines the seam: the operations an application may ask (outputs by address, asset, transaction input or reference script, mint records, history, inclusion, protocol parameters, network time, transactions and lineage by id, tip, the capability profile and the held points) and the data format of their answers and evidence. The seam has no sessions: every read names its network, and a read of the chain state names the chain point it stands at, or asks at the tip, and its answer states the point it was bound to. This library encodes and decodes that format and exposes the operations as a Haskell interface. It reaches every provider the same way, by consuming the Lockness data format the provider serves.

## User stories

- An application reads outputs, history and protocol state without knowing the provider's wire format, and without opening anything: each read names the chain point it stands at, or asks at the tip, and each answer states the point it was bound to.
- An application asks a provider which points it holds, with the time since each cursor last moved and when it will next move, and what the provider can do (its capability profile), as ordinary queries.
- An application whose read names a point the provider does not hold gets that refusal by name and retries at another point.
- An application that requires evidence of a kind, or reads at a named point, learns before any read, through a typed refusal naming every missing capability, that the chosen provider cannot give it.
- The author of a Lockness ledger provider builds a provider value in process from their own database and chain follower, and the same reading code consumes it and the Koios backend.
- A consumer of a token that exists once on the chain, a registry state token for example, rebuilds its history from any provider by walking back from the output that holds it, to the newest of its checkpoints that is still on the chain or to the mint, and receives refusals by name.
- An application switches from the Koios provider to a Lockness ledger provider without changing its reading code; its answers then carry evidence it can verify.

## Providers

| Provider | Reads at a named chain point | Evidence | Status |
|---|---|---|---|
| [koios-lockness](https://github.com/lambdasistemi/koios-lockness), layer zero over Koios | no: every read stands at the tip | none | planned first provider; until the Lockness transport exists, this library reaches Koios in process with the same objects |
| Lockness ledger provider | yes | per Lockness proof kinds | follows the Lockness design |

## Consumers

[Singular](https://github.com/lambdasistemi/singular) and [cardano-keri](https://github.com/lambdasistemi/cardano-keri) read the chain only through this library.

## Data format

The library encodes and decodes every object of the Lockness seam data format, version two (`contracts/seam/v2/seam.cddl` of Lockness, pinned at commit `f459e1839e731ad49f5f3efb6d986c6ded976847`): the capability profile, the evidence an answer may carry, the input and the answer of every operation, the protocol parameters and the four provider refusals. Version two has no sessions: every request carries its network, the requests that read the chain state carry the point they read at (a named point or the tip), and their answers carry the network and the point they were bound to.

- `Lockness.Seam.Objects` has one Haskell type for each rule family.
- `Lockness.Seam.Codec` decodes any valid CBOR of the format and returns the object together with the bytes it was decoded from, so that re-emitting a decoded object gives back exactly those bytes. Its encoder writes the deterministic form the format README describes: shortest integers, definite lengths, map keys in canonical order.
- Ledger bytes (outputs, transaction bodies, witness sets, auxiliary data, proofs) are kept as the received bytes and never re-encoded.
- Records are closed maps: a key the format does not name, or a key given twice, is rejected. The decoder also makes the checks the format README lists as beyond the CDDL and one object can decide: an evidence kind listed once in a profile, a profile that binds no points lists none, and unit intervals (the expansion rate, the treasury growth rate and the voting thresholds) whose numerator is not above their denominator. That an `inclusion` or `transactions` answer has one entry per requested id, that an answer is bound to the point its request named, and that a witness is of a declared kind need the request or the profile, and are checked where they are known, by the reader.
- No type classifies an answer as verified or not: the library carries answers with their evidence to the consumer.

The test suite reads the Lockness example corpus from the directory named by `LOCKNESS_SEAM_CORPUS` (the dev shell and `nix run .#unit-tests` set it to the pinned revision): every valid example decodes under its rule and re-emits its bytes, every invalid example is rejected, every listed output is a slice of its transaction body, and every valid example rewritten into other valid CBOR forms (longer integers, indefinite lengths, chunked strings, reordered maps) still decodes and re-emits its input.

## Operations and capability profile

A provider declares what it can do in the answer to the capability profile query: whether it reads at named chain points, which evidence kinds it serves, and whether it walks a lineage. The declaration is data; the library turns it into a type, and nothing consults which provider it came from. A provider that reads at no named point serves no evidence kind. Whether a provider covers a request is not part of the profile: that is the run-time `not-covered` refusal.

`Lockness.Seam.Capability` has the profile as a type, `Lockness.Seam.Provider` the provider as a record (one function per operation of the format, thirteen in all, the profile and the held points among them; no routes, no transport, no state between two calls), and `Lockness.Seam.Reader` the typed consumer. A provider is a plain value: a ledger provider builds it in process from its own database and chain follower, a backend builds it over its own transport.

```haskell
withProvider
    (andEvidence SAddressMembership needSnapshot)   -- what this code requires
    (Network 42)
    provider
    $ \reader -> do                                  -- written for any profile that meets it
        answer <- outputs reader (atPoint point) query -- compiles: reads at named points were required
        held <- points reader                          -- the points the provider holds
        pure (fmap (witnessOfKind SAddressMembership . answerWitness) answer, held)
```

- A named point is a value only a provider that reads at named points admits (`atPoint`); the tip is admitted by every provider (`atTip`). Code that names a point needs reads at named points; code that reads evidence of a kind needs that kind. Code written for any provider, or that did not require it, does not compile, and the message names the kind. A witness holds only evidence of declared kinds, and none at all for a profile that declares none.
- `withProvider` takes the requirement (nothing, reads at named points, evidence kinds, also from data with `someRequirement`) and the network, asks the provider for its capability profile once, and compares the declaration with the requirement. A declaration that falls short gives `MissingCapabilities`, naming every missing capability, before any other request reaches the provider. The provider's refusal of the profile query passes through as the format defines it, and a declaration that contradicts itself is refused too. Nothing is opened and nothing is released: the reader keeps no state.
- The reader has one function per operation: `outputs`, `protocolParameters`, `networkTime`, `scriptRegistered`, `mintRecord`, `history`, `inclusion` (state reads, each taking where to stand), `transactions`, `lineage` (archive reads, which name no point and answer found or not found per id, never a proof of absence), `tip`, `servedNetwork` and `points` (the points the provider holds, each with the seconds since its cursor last moved or jumped and its next move). Each answers or refuses. A read at a point the provider does not hold is refused `unavailable-point` by name. A read is refused, never answered, when the answer is for another network or bound to another point than the one named (another block of the same slot included), when a provider that reads at no named point answers any read, the profile query and the archive reads included, at a point, or holds points, when a `served-network` answer names another network than its own, when an `inclusion` or `transactions` answer has not one entry per requested id, when a found `transactions` body does not hash to the id requested at its position, when a witness is on an answer bound to no named point, or when a witness holds evidence of a kind the profile does not declare. The answers and their evidence are carried untouched; no type classifies an answer as verified.

## Walking a unique token

As a consumer of a token that exists once on the chain (a registry state token, for example), rebuild its history from any provider of the seam, without carrying a walk of your own and without reading an asset history.

A unique token moves only when the output holding it is spent, so walking back through the input that held it cannot miss a transaction of its path; a listing of the transactions that touched an asset cannot promise that. `walkUniqueToken` (module `Lockness.Seam.UniqueToken`, re-exported by `Lockness.Seam`) takes a reader of any profile, the asset, where to start and the checkpoints the caller already holds (output references of the token, newest first), and answers either a `WalkAnswer` or a `WalkRefusal`.

```haskell
answer <- walkUniqueToken reader asset FromLiveOutput checkpoints
case answer of
    Right (WalkAnswer (Intersection checkpoint) steps) -> ... -- only the steps after `checkpoint`
    Right (WalkAnswer NoIntersection steps) -> ...            -- the first step is the mint
    Left refusal -> ...                                       -- named, never a partial walk
```

- Start. `FromLiveOutput` reads the one output that holds the token at the tip, with an outputs query by asset. `FromOutput ref` names an output that holds the token. `FromTransaction txid` names a transaction that spent the token; when it burned it, its step has no created output.
- Step. From the current output, the walk reads the transaction that created it, finds among that transaction's spent inputs (its collateral inputs when its validity flag is false, and then its mint has no effect: only its collateral and its collateral return take effect) the one input whose output holds the token, and goes on from that output. A step with no such input must mint a positive quantity of the token, and there the walk ends.
- Stop. The walk stops at the first checkpoint it meets, which is the newest one still on the chain, and names it as the `Intersection`. A checkpoint that is not on the path, a rolled-back one for instance, is passed. When the start is an output that is a checkpoint the answer has no steps and its creator is not read. When no checkpoint is met the walk reaches the mint and says `NoIntersection`; it is never silent. The walk stores nothing: the checkpoints are the caller's, and it does not check that one lies deeper than the rollback window.
- Steps. The answer lists the transactions after the intersection, oldest first. Each step has the transaction as received, the output it spent that held the token (absent at the mint) and the output it created that holds the token (absent for a burn), each with its reference and its bytes cut from the creating transaction, never written again. The output a step created is the output the next step spent, by full reference.
- Refusals, each naming its cause: `SeveralLiveOutputs` (all of them), `NoLiveOutput`, `StartWithoutToken`, `SeveralInputsHoldToken` and `SeveralOutputsHoldToken` (the transaction and every holder, checked at every transaction the walk reads), `TokenWithoutOrigin` (a transaction that neither spends the token nor mints it; a mint of other assets or a burn is no origin), `TransactionNotSupplied`, `UndecodableTransaction` (a transaction that does not decode in a field the walk reads, or that has no output at the index referenced) and `ReaderRefused` (a refusal of the reader, passed through).
- Reads. The walk uses the reader and nothing else: outputs by asset, transactions by id and lineage. The creators of a transaction's spent inputs that are not read yet are read in one request per step, and a transaction already read is not read again. The reader checks that each body is the transaction asked for; the walk then decodes every transaction it reads in every field its rules name, whether or not a step needs the field to decide (its spent inputs, the value of each output it creates and, when it is valid, its mint), and refuses one that does not decode, naming it. A body that hashes to its id and is cut short is refused that way.
- Native lineage. When the provider declares that it walks lineage, the walk asks it, before it requests a creator it has neither read nor been supplied, for the lineage of the output whose transaction it is expanding, with the transactions of all the checkpoints as the frontier. A refusal of that read is a refusal of the walk. A transaction it returns is used only as the transaction whose id is the hash of its body, and is kept until the walk needs it; any other is ignored. The answer is the same as with a provider that does not walk lineage.
- Bytes. `Lockness.Seam.Body` reads a transaction as a provider supplies it (`spentInputs`, `outputsOf`, `holdsAsset`, `mintedOf`), with the CBOR of the Shelley to Conway eras and no ledger package: inputs as an array or a set, outputs as arrays or maps, definite or indefinite lengths. A value and a mint are read as the shape the format declares, in all of it: a coin that is an unsigned integer, a map of policies (28 bytes) to a map of names (at most 32 bytes) to a positive 64-bit quantity in an output and a non-zero int64 in a mint; any other shape anywhere is a refusal of the transaction (`UndecodableTransaction`), never the absence of the asset. The Koios backend cuts bodies with the same module.
- Limits. Transactions on the walk are read at the provider's tip, and separate reads may see different tips. A provider that does not supply a transaction makes the walk refuse; that is not a proof that the transaction does not exist. The recorded tests walk the registry state token of the preprod deployment through the Koios backend; no recorded transaction is invalid, and no recorded provider walks lineage, so those two cases are tested on written bodies and a written provider.

## The Koios backend

The public sublibrary `koios` (`haskell-lockness:koios`) has two modules. `Lockness.Koios` exports the provider constructor `koiosProvider` and its configuration `Config` (network, base URL, page size and ceiling, the pinned era history of the network, `PinnedNetworkTime`, and an optional token file); `Lockness.Koios.Submitter` exports the submitter constructor `koiosSubmitter` (see Submission). The token file, when set, is read once when a provider or a submitter is built, and its token is sent as `Authorization: Bearer` by every request of the reads and of the submission; a file that cannot be read, is empty after the white space around the token is stripped, or holds a character that is not visible ASCII is refused with a reason that names the file and never the token. No redirect is followed, so the token is never sent to a host other than the configured one. Until the Lockness transport exists, this is how the library reaches Koios: in process, with exactly the Lockness objects that `koios-lockness` will serve. The seam library does not depend on it, and no module outside `koios/` names Koios.

- Layer zero. The provider declares, as the answer to its capability profile query, that it reads at no named point, that no evidence kind is served and that no lineage is walked; its points query answers no point. Every state read stands at the tip and its answer says so (`at` is the tip) along with the network. A state read at a named point is refused as `unavailable-point`, a request for a network other than the configured one, or a `served-network` read whose genesis names another network than the configured one, as `wrong-network`, and a Koios failure (no connection, a timeout, a refused or failing request, an answer that does not decode, a genesis whose network magic is not one unsigned integer stated alike by every row, a page that is cut off or whose total changes) as `unavailable` with its reason. No answer carries a witness. Four answers are made without a request to Koios: the refusal of a named point, the refusal of a request for another network than the configured one, the profile and the points queries. The `wrong-network` refusal of a `served-network` read comes after Koios's genesis was read, and a Koios failure after the request that failed.
- Covered operations: twelve of the thirteen of the format. `outputs` (every query of the format, any-of and all-of included), `transactions`, `tip`, `served-network`, `inclusion`, `profile` and `points`; and `protocol-parameters`, `network-time`, `script-registered`, `mint-record` and `lineage`, described below. `history` is not served: it answers `not-covered` (see below). A request Koios cannot cover answers `not-covered` by name: an address query on a Byron address, and `network-time` when no era history is pinned. A transaction Koios does not return is answered not found at its position in a `transactions` answer, and a `lineage` request whose creating transaction Koios does not return is answered not found: neither claims that the transaction does not exist.
- Bytes are the received bytes. An output is served as it appears inside the creating transaction's CBOR: the backend fetches the transaction (`tx_cbor`) and cuts the output, or the body, the witness set and the auxiliary data, out of it; Koios's JSON only says which transaction and index to cut. An output reported by two sub-queries of an any-of is reported once, in ascending order of its reference; unspent outputs only.
- Checked before served. A transaction is used only if the blake2b-256 hash of its body is the id it was asked for under; a transaction that is not valid (its validity flag is false) creates only its collateral return, served at the index after its regular outputs; every answer is encoded and decoded through the codec of the format before it is returned, so a value the format does not admit is `unavailable`; every failure of the transport or of decoding, an exception included, is `unavailable` with its reason.
- Protocol parameters. The answer is the Conway parameters of Koios's `cli_protocol_params`. Each value is checked against the bound of the ledger's CDDL before it is stored (sizes, coins, int64 cost coefficients, execution units, major protocol version up to 12, ratios of 64-bit integers, unit intervals not above one); a value outside its bound, a fraction where a whole number is, or a missing parameter makes the answer `unavailable` naming the parameter, never a partial map.
- Network time. Koios has no answer for it. The configuration pins the system start and the era summaries, together with the network they were taken from; the answer is that pin, with no witness and no evidence, and the library claims no more. The constructor refuses a pin that is not an era history (it must start at the origin, follow without a gap, end each era where its slots, slot length and epoch size put it, and end in an active era; eras of no length are allowed only before it) and a pin of another network than the provider's. At every read Koios's genesis is compared with the pin (network magic, system start, slot length and epoch size of the current era) and any difference is `unavailable` naming it. What the pin does not establish is that its earlier eras are the chain's.
- Script registration. A script is registered when the reward account of its stake credential on the network of the provider has the status `registered` in `account_info`; an address Koios never saw is not registered.
- Mint record. The latest minting transaction and the current supply come from `asset_info`, the inputs that transaction spent from `tx_info`; an asset Koios has no row for has no record (`null`). The supply is the one Koios states.
- History is not served. The listing of an asset that Koios gives (`asset_txs`) cannot be shown to name every transaction of a block that touches the asset, and a block with one missing must never be answered. The backend therefore answers `history` with `not-covered` and asks Koios nothing. Tracked in [issue 11](https://github.com/lambdasistemi/haskell-lockness/issues/11).
- Lineage. The provider declares that it does not walk a lineage, so the answer is at most the first link: the transaction that created the requested output, with no claim of completeness; empty when that transaction is in the frontier of the request, and then Koios is not asked.
- The constructor refuses a configuration that cannot work (a page size or ceiling that is not positive, a base URL that is not one) with its reason.
- No named point. Koios cannot serve a consistent snapshot: reads stand at whatever tip Koios has, separate reads may see different tips, and the pages of one listing are read one after another.
- The backend issues each request once, with a 20 second timeout, and does not retry. The HTTP client underneath may resend a request once on a fresh connection when a pooled connection is closed after the request was sent and before any response; every read is an idempotent query, so a resend is harmless. The exact row total is asked for on paged calls.

The tests never reach Koios. A transport that serves recordings of the preprod service (`test/fixtures/koios/preprod`, with the Lockness object each query must produce) replaces the HTTP one. Limit: when `koios-lockness` exists, these pairs move to a place both repositories read.

## Status

The data format at version two, the operations as a typed interface without sessions, the walk of the history of a unique token and the Koios backend (every operation of the format but `history`) are implemented. `history` answers `not-covered` from Koios, see [issue 11](https://github.com/lambdasistemi/haskell-lockness/issues/11). The [constitution](.specify/memory/constitution.md) is in place. The seam is being defined in [Lockness issue 43](https://github.com/lambdasistemi/lockness/issues/43).

## Build

```
nix develop            # shell with cabal, fourmolu, hlint, cabal-fmt, just
just build             # cabal build all -O0
just unit              # unit tests; narrow with: just unit "pattern"
just format            # fourmolu, cabal-fmt, nixfmt
just ci                # the six commands the CI jobs run
```

CI runs `nix flake check` (which includes the dependency closure check, see Submission), `nix run .#unit-tests`, `nix run .#lint`, `nix run .#cabal-check`, `nix run .#haddock` (every export of the library and its Koios sublibrary has Haddock) and `nix develop -c cabal build all -O0`.

## Submission

As the author of a program that writes to the chain, hand a signed transaction's CBOR bytes to one submitter and learn one of three things: it was accepted, with its transaction id; the ledger refused it, with the node's rejection as given; or the outcome is not known, with the reason. After an accepted submission, find the transaction with the existing `inclusion` read and the id the submitter returned.

`Lockness.Submit` is the interface, beside the read seam and outside its data format and operations: `Submitter` is one record with one function, `submitTx :: SignedTransaction -> IO SubmitResult`. It names no Koios, node or ledger type. The Koios backend implements it in `Lockness.Koios.Submitter` (`koiosSubmitter`, over the live service, and the same configuration, HTTP client and 20 second timeout as the reads; the constructor refuses a configuration the reads refuse, with the same reason).

```haskell
submitter <- either (fail . show) pure =<< koiosSubmitter config
result <- submitTx submitter (SignedTransaction signedBytes)
case result of
    Submitted txId -> ...   -- the service named the id of the body submitted
    Rejected verdict -> ... -- the node's validation verdict, as received
    NotKnown reason -> ...  -- ask `inclusion`; the transaction may still land
```

| Answer of the service | Result |
|---|---|
| none: connection, DNS, TLS, timeout, an exception of the transport | not known |
| 2xx naming the id of the submitted body | accepted |
| 2xx naming another id, or no readable id | not known |
| 3xx | not known, not followed |
| 400 whose body is the submission service's validation failure | refused, body as received |
| 400 with any other body (the relay could not reach its node; a body that does not decode) | not known |
| 429, 5xx, any other status | not known |

- A refusal is the node's verdict and nothing else. Koios's `submittx` is the submission service `cardano-submit-api`: at status 400 its body is `{"tag":"TxSubmitFail","contents":{"tag":<command error>,...}}`, and only the command error `TxCmdTxSubmitValidationError` is a verdict on the transaction. `TxCmdTxSubmitConnectionError` (the relay cannot reach its node, [singular#415](https://github.com/lambdasistemi/singular/issues/415) and [#836](https://github.com/lambdasistemi/singular/issues/836)) and an answer that does not decode ([#873](https://github.com/lambdasistemi/singular/issues/873)) are not known: the answer is not a verdict, so the caller cannot tell whether a ledger judged the transaction, and goes on to check inclusion instead of abandoning it.
- An accepted answer names the id as a JSON string (the bare hexadecimal text is read too) and is believed only when that id is the blake2b-256 hash of the body of the submitted transaction, cut out of the bytes as given; another id, or none, is not known.
- The submission is sent once and never retried. The live transport follows no redirect, for any request: a 3xx is the answer, and not known, because a followed redirect sends the submission again ([singular#819](https://github.com/lambdasistemi/singular/issues/819)). The live transport sends a submission through an HTTP client that never resends: where a read may be resent once on a fresh connection when a pooled connection is closed before any response, a submission whose pooled connection closes before an answer is not known, and the service has received it at most once (the request may never have been delivered).
- The bytes are sent as given, with `content-type: application/cbor`, and never re-encoded. The refusal is carried as the node's answer; decoding it into a typed ledger rejection is not done here.
- The tests never reach Koios. The rows of the table are tests over recorded or written answers. One answer is recorded from the preprod service: the refusal of a transaction already on chain, resubmitted (`test/fixtures/koios/preprod/submittx-*.json`). An accepted answer cannot be recorded without spending: the accepted answers are written in the documented form of the service (status 202, a JSON string of the id) around a real preprod transaction, and their test names say so. A loopback listener in the tests shows that a redirected submission is sent once and is not known, and that a CBOR body is sent with its content type. The id of an accepted answer, given to the `inclusion` read over the recordings, finds the transaction.
- No node in the closure. The package's planned dependency closure has no package of the node, ouroboros or ledger families (`cardano-ledger-*`, `cardano-node*`, `cardano-api*`, `ouroboros-*`, `cardano-protocol-tpraos`, `cardano-submit-api`, `plutus-*`). `nix run .#dependency-closure` reads the plan and fails on one of them, on an empty plan, and on a plan that misses a package the libraries use (`cborg`, `aeson`, `http-client`, `crypton`), so it cannot pass without reading the plan; `nix run .#dependency-closure-controls` runs it over plans made from the real one that it must refuse. Both run under `nix flake check`.

## License

Apache License 2.0. See [LICENSE](LICENSE).
