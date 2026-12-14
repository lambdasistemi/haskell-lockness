# Modules

| Module | Component | Change | Responsibility | Depends on |
|---|---|---|---|---|
| `Lockness.Submit` | main library | new | the submitter record, the signed transaction and the result (data model: Submitter, SignedTransaction, SubmitResult) | `Lockness.Seam.Objects` (transaction id) |
| `Lockness.Koios.Transport` | koios-core | changed | the request body: none, JSON or CBOR bytes (data model: RequestBody) | — |
| `Lockness.Koios.Http` | koios-core | changed | sends a CBOR body with its content type; follows no redirect | Transport |
| `Lockness.Koios.Wire` | koios-core | changed | the submission request | Transport |
| `Lockness.Koios.Submit` | koios-core | new | the Koios submitter over a transport and the classification of its answer | Submit, Transport, Wire, Config, Cbor |
| `Lockness.Koios.Submitter` | koios (public) | new | the Koios submitter over the live transport | Koios.Submit, Http |
| `nix/checks.nix` `dependency-closure` | flake | new | fails on a node, ouroboros or ledger package in the planned closure | the project's plan |

Dependency direction: the main library knows no Koios; the public Koios sublibrary re-exports; tests reach the classification through koios-core.

Functions: see functions-model.md.
