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

## Status

Bootstrap: the [constitution](.specify/memory/constitution.md) is in place; no code yet. The seam is being defined in [Lockness issue 43](https://github.com/lambdasistemi/lockness/issues/43).

## License

Apache License 2.0. See [LICENSE](LICENSE).
