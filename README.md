# haskell-lockness

As a Haskell application developer, read the Cardano chain at a selected point through one typed interface, whatever ledger provider serves it, and receive every answer with its evidence, ready for your own verification.

This library is the [Lockness](https://github.com/lambdasistemi/lockness) chain-reading seam in Haskell: exactly the interface Singular and cardano-keri consume. Lockness defines the seam: the operations an application may ask (open a session at a chain point, outputs by address, asset, transaction input or reference script, mint records, history, inclusion, protocol parameters, network time, tip) and the data format of their answers and evidence. This library encodes and decodes that format and exposes the operations as a Haskell interface. It reaches every provider the same way, by consuming the Lockness data format the provider serves.

## User stories

- An application opens a session on a provider and reads outputs, history and protocol state without knowing the provider's wire format.
- An application that requires a snapshot at one chain point, or evidence, learns at session opening, through a typed refusal, that the chosen provider cannot give it.
- An application switches from the Koios provider to a Lockness ledger provider without changing its reading code; its answers then carry evidence it can verify.

## Providers

| Provider | Snapshot at a chain point | Evidence | Status |
|---|---|---|---|
| [koios-lockness](https://github.com/lambdasistemi/koios-lockness), layer zero over Koios | no: sessions are unbound | none | planned first provider; until the Lockness transport exists, this library reaches Koios in process with the same objects |
| Lockness ledger provider | yes | per Lockness proof kinds | follows the Lockness design |

## Consumers

[Singular](https://github.com/lambdasistemi/singular) and [cardano-keri](https://github.com/lambdasistemi/cardano-keri) read the chain only through this library.

## Data format

The library encodes and decodes every object of the Lockness seam data format, version one (`contracts/seam/v1/seam.cddl` of Lockness, pinned at commit `105fca23168283c2da40859d7c69094e524c946a`): the session with its binding and capability profile, the evidence an answer may carry, the input and the answer of every operation, the protocol parameters and the five provider refusals.

- `Lockness.Seam.Objects` has one Haskell type for each rule family.
- `Lockness.Seam.Codec` decodes any valid CBOR of the format and returns the object together with the bytes it was decoded from, so that re-emitting a decoded object gives back exactly those bytes. Its encoder writes the deterministic form the format README describes: shortest integers, definite lengths, map keys in canonical order.
- Ledger bytes (outputs, transaction bodies, witness sets, auxiliary data, proofs) are kept as the received bytes and never re-encoded.
- Records are closed maps: a key the format does not name, or a key given twice, is rejected. The decoder also makes the checks the format README lists as beyond the CDDL and one object can decide: an evidence kind listed once in a profile, a session binding that agrees with its profile, and unit intervals (the expansion rate, the treasury growth rate and the voting thresholds) whose numerator is not above their denominator. That an `inclusion` or `transactions` answer has one entry per requested id needs the request, and is checked where the request is known.
- No type classifies an answer as verified or not: the library carries answers with their evidence to the consumer.

The test suite reads the Lockness example corpus from the directory named by `LOCKNESS_SEAM_CORPUS` (the dev shell and `nix run .#unit-tests` set it to the pinned revision): every valid example decodes under its rule and re-emits its bytes, every invalid example is rejected, every listed output is a slice of its transaction body, and every valid example rewritten into other valid CBOR forms (longer integers, indefinite lengths, chunked strings, reordered maps) still decodes and re-emits its input.

## Operations and capability profile

A provider declares what it can do in the session it answers an acquisition with: whether the session is bound to a chain point (a snapshot), which evidence kinds it serves, and whether it walks a lineage. The declaration is data; the library turns it into a type, and nothing consults which provider it came from. A provider that binds no point serves no evidence kind. Whether a provider covers a request is not part of the profile: that is the run-time `not-covered` refusal.

`Lockness.Seam.Capability` has the profile as a type, `Lockness.Seam.Provider` the provider as a record (an acquisition, then one function per operation, then a release; no routes, no transport), and `Lockness.Seam.Session` the session.

```haskell
openSession
    (andEvidence SAddressMembership needSnapshot)   -- what this code requires
    provider
    Acquisition{acquireNetwork = Network 42, acquireAt = AtLatest}
    $ \seam -> do                                    -- written for any profile that meets it
        let point = boundPoint seam                  -- compiles: a snapshot was required
        answer <- outputs seam request
        pure (fmap (witnessOfKind SAddressMembership . answerWitness) answer)
```

- Code that reads the bound point needs a snapshot; code that reads evidence of a kind needs that kind. Code written for any provider, or that did not require it, does not compile, and the message names the kind. A witness holds only evidence of declared kinds, and none at all for a profile that declares none.
- `openSession` takes the requirement (nothing, a snapshot, evidence kinds, also from data with `someRequirement`), asks the provider to acquire, and compares the declaration with the requirement. A declaration that falls short gives `MissingCapabilities`, naming every missing capability, before any operation request reaches the provider; the session is released. The provider's refusals at acquisition (`unavailable-point`, `wrong-network`, `unavailable`) pass through as the format defines them. A session that is not bound where an acquisition at a named point asked, or whose declaration contradicts itself, is refused too.
- The session has one function per operation: `outputs`, `protocolParameters`, `tip`, `networkTime`, `servedNetwork`, `scriptRegistered`, `mintRecord`, `history`, `inclusion`, `transactions`, `lineage`. Each answers or refuses. A read is refused, never answered, when the provider answers for another session, when an `inclusion` or `transactions` answer has not one entry per requested id, when a `transactions` body does not hash to the id requested at its position, or when its witness holds evidence of a kind the profile does not declare. The answers and their evidence are carried untouched; no type classifies an answer as verified.
- The scope of `openSession` is the life of the session. Reads that do not overlap an interrupted end of the scope are ordered with it: a read that has started completes before the session is released, and every read after it answers the refusal of the format for a session that is over (the point echoed for a bound session, the session id for an unbound one) without reaching the provider. The session is released once, however the scope ends. The limit: an interrupt delivered to the thread that ends a scope while it waits for admitted reads releases the exchange at once, and a read admitted before the end may then reach the released exchange.

## The Koios backend

The public sublibrary `koios` (`haskell-lockness:koios`) has one module, `Lockness.Koios`, that exports the provider constructor `koiosProvider` and its configuration `Config` (network, base URL, page size and ceiling, and the pinned era history of the network, `PinnedNetworkTime`). Until the Lockness transport exists, this is how the library reaches Koios: in process, with exactly the Lockness objects that `koios-lockness` will serve. The seam library does not depend on it, and no module outside `koios/` names Koios.

- Layer zero. The provider declares that sessions are not bound to a chain point, that no evidence kind is served and that no lineage is walked. A named point is refused as `unavailable-point`, a network other than the configured one as `wrong-network`, and a Koios failure (no connection, a timeout, a refused or failing request, an answer that does not decode, a page that is cut off or whose total changes) as `unavailable` with its reason. No answer carries a witness. None of these refusals but the last asks Koios anything.
- Covered operations: all eleven of the format. `outputs` (every query of the format, any-of and all-of included), `transactions`, `tip`, `served-network` and `inclusion`; and `protocol-parameters`, `network-time`, `script-registered`, `mint-record`, `history` and `lineage`, described below. A request Koios cannot cover answers `not-covered` by name: an address query on a Byron address, a `transactions` request naming an id Koios does not return, a `lineage` request whose creating transaction Koios does not return, and `network-time` when no era history is pinned.
- Bytes are the received bytes. An output is served as it appears inside the creating transaction's CBOR: the backend fetches the transaction (`tx_cbor`) and cuts the output, or the body, the witness set and the auxiliary data, out of it; Koios's JSON only says which transaction and index to cut. An output reported by two sub-queries of an any-of is reported once, in ascending order of its reference; unspent outputs only.
- Checked before served. A transaction is used only if the blake2b-256 hash of its body is the id it was asked for under; a transaction that is not valid (its validity flag is false) creates only its collateral return, served at the index after its regular outputs; every answer is encoded and decoded through the codec of the format before it is returned, so a value the format does not admit is `unavailable`; every failure of the transport or of decoding, an exception included, is `unavailable` with its reason.
- Protocol parameters. The answer is the Conway parameters of Koios's `cli_protocol_params`. Each value is checked against the bound of the ledger's CDDL before it is stored (sizes, coins, int64 cost coefficients, execution units, major protocol version up to 12, ratios of 64-bit integers, unit intervals not above one); a value outside its bound, a fraction where a whole number is, or a missing parameter makes the answer `unavailable` naming the parameter, never a partial map.
- Network time. Koios has no answer for it. The configuration pins the system start and the era summaries, together with the network they were taken from; the answer is that pin, with no witness and no evidence, and the library claims no more. The constructor refuses a pin that is not an era history (it must start at the origin, follow without a gap, end each era where its slots, slot length and epoch size put it, and end in an active era; eras of no length are allowed only before it) and a pin of another network than the provider's. At every read Koios's genesis is compared with the pin (network magic, system start, slot length and epoch size of the current era) and any difference is `unavailable` naming it. What the pin does not establish is that its earlier eras are the chain's.
- Script registration. A script is registered when the reward account of its stake credential on the network of the session has the status `registered` in `account_info`; an address Koios never saw is not registered.
- Mint record. The latest minting transaction and the current supply come from `asset_info`, the inputs that transaction spent from `tx_info`; an asset Koios has no row for has no record (`null`). The supply is the one Koios states.
- History. The listing of the asset (`asset_txs`) is read to its announced end and grouped by block height; a block is answered only whole, over the heights asked for (both bounds included), with its chain point, its transactions as received (each accepted by the hash of its body) and every spent and referenced output as the bytes of the creating transaction'"'"'s output. A transaction comes after the creator of any output it spends or references in the same block. The read is `unavailable` if the listing goes down in height or names a transaction twice, if a transaction disagrees with the listing on its height or block, if a creator is not returned, or if a transaction of a block that the listing does not name touches the asset (found when it is fetched as a creator). The collateral inputs stand for the spent outputs of an invalid transaction. Limit: a block missing a transaction that nothing in the block spends or references is not detectable here.
- Lineage. The provider declares that it does not walk a lineage, so the answer is at most the first link: the transaction that created the requested output, with no claim of completeness; empty when that transaction is in the frontier of the request, and then Koios is not asked.
- The constructor refuses a configuration that cannot work (a page size or ceiling that is not positive, a base URL that is not one) with its reason.
- No snapshot. Koios cannot serve a consistent snapshot: separate reads of one session may see different tips, and the pages of one listing are read one after another.
- The backend issues each request once, with a 20 second timeout, and does not retry. The HTTP client underneath may resend a request once on a fresh connection when a pooled connection is closed after the request was sent and before any response; every read is an idempotent query, so a resend is harmless. The exact row total is asked for on paged calls.

The tests never reach Koios. A transport that serves recordings of the preprod service (`test/fixtures/koios/preprod`, with the Lockness object each query must produce) replaces the HTTP one. Limit: when `koios-lockness` exists, these pairs move to a place both repositories read.

## Status

The data format, the operations as a typed interface and the Koios backend (every operation of the format) are implemented. The [constitution](.specify/memory/constitution.md) is in place. The seam is being defined in [Lockness issue 43](https://github.com/lambdasistemi/lockness/issues/43).

## Build

```
nix develop            # shell with cabal, fourmolu, hlint, cabal-fmt, just
just build             # cabal build all -O0
just unit              # unit tests; narrow with: just unit "pattern"
just format            # fourmolu, cabal-fmt, nixfmt
just ci                # the five commands the CI jobs run
```

CI runs `nix flake check`, `nix run .#unit-tests`, `nix run .#lint`, `nix run .#cabal-check` and `nix develop -c cabal build all -O0`.

## License

Apache License 2.0. See [LICENSE](LICENSE).
