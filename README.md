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

## Status

The data format is implemented. The operations as a typed interface and the Koios backend are not yet. The [constitution](.specify/memory/constitution.md) is in place. The seam is being defined in [Lockness issue 43](https://github.com/lambdasistemi/lockness/issues/43).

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
