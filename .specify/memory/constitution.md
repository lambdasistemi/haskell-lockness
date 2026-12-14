# haskell-lockness constitution

## Purpose

This repository is the Lockness chain-reading seam in Haskell: exactly the interface Singular and cardano-keri consume. It is a data provider for Haskell applications: it encodes and decodes the Lockness data format, exposes the seam's operations as a typed Haskell interface, and reaches every ledger provider by consuming the Lockness data format that provider serves. Singular and cardano-keri read the chain only through it.

The seam itself, its operations and its data format, is defined in [Lockness](https://github.com/lambdasistemi/lockness) ([issue 43](https://github.com/lambdasistemi/lockness/issues/43)). This repository implements that definition; it does not own it.

## Core principles

1. **Documentation, specifications, vision and acceptance outrank implementation.** Code is regenerable from a good record; the record is not regenerable from code. Every change ships its documentation in the same diff. Acceptance is written in user-visible terms before code. When scope is cut, implementation is cut, never the record.

2. **Lockness is the authority.** Every operation, every encoded object and every refusal corresponds to a definition in Lockness. A need the Lockness definition does not cover goes to Lockness first, as an issue with evidence; it is never invented here. A divergence between this code and Lockness is a defect in this code until Lockness changes.

3. **Encoding is exact.** Decoding then encoding any object reproduces the original bytes. Bytes the format carries as received (outputs, datums, witnesses, proofs, signed messages) are never re-encoded. Every decoder ships with examples it must reject, and the Lockness example corpus is part of the test suite.

4. **A data provider, not a verifier.** The library carries every answer with its evidence, untouched, to the consumer. It never classifies an answer as verified, never upgrades an unverified answer, and never drops or alters evidence. Verification and the trust policy belong to the consumer.

5. **Capabilities are types.** A provider declares its capability profile: whether it answers a read at a named chain point, and which evidence kinds it serves. A reader is typed by that profile. Code written for any provider cannot assume a named point or evidence; a consumer that requires either gets a typed refusal when the reader is made, before any read. Data-dependent availability (the points a provider holds, coverage) is a run-time answer or an explicit refusal.

6. **One way to every provider.** Every provider serves the Lockness data format, and this library consumes it the same way from each; it has no provider-specific code. A provider's capabilities come only from the profile it declares, never from knowing which provider it is. The first provider, [koios-lockness](https://github.com/lambdasistemi/koios-lockness), is layer zero: it refuses a named chain point, answers every read at the tip, and its answers carry no evidence. Every answer states the chain point it was read at.

   Until Lockness defines the transport, this library may skip the wire and reach Koios in process. That path is an exception with three conditions: it produces exactly the Lockness objects `koios-lockness` serves, checked against the same example corpus; it declares the same layer-zero profile; and it is retired once the transport exists, when Koios is reached only through `koios-lockness`.

7. **Application independence.** The library knows ledger objects, not applications. Registry, checkpoint or any other application meaning lives in the consuming application, never here.

8. **No transport in the interface.** The typed interface names operations and data, never routes or endpoints. The transport to providers is the one Lockness defines, and stays out of the typed interface.

## Development

- Haskell with Nix flakes; GHC 9.12.3; `just` recipes; fourmolu and hlint enforced in CI; every package passes `cabal check`.
- Every change lands through an issue-backed pull request. Merge with a merge commit; every commit is signed.
- Every CI check is a required status check. `just ci` runs locally what hosted CI runs.
- Design, model correspondence, tests, CI and release are reported separately.

## Governance

This constitution changes only through a reviewed pull request that states the reason. A change to the seam's operations or data format is made in Lockness first and followed here; never the reverse.
