# Plan

## Strategy

- The interface lives in the main library as a new module; it depends on the seam's objects only for the transaction id type.
- The Koios submitter is a new module of the private Koios implementation, re-exported by a new module of the public Koios sublibrary, so the seam's own modules and the Koios provider stay untouched.
- The transport's request body becomes one of: none, JSON, or CBOR bytes; the CBOR body is sent with content type `application/cbor`. The live transport stops following redirects for every request: a request is issued once, as the backend's documentation already states.
- Classification is a pure function of the submitted bytes and the transport's answer, so every row of the rejection table is a unit test over a recorded or written answer.
- The closure check is a script in `nix/checks.nix` (app and check, like the others): it reads the project's planned closure and fails on a forbidden package family; it also fails when the closure it read is empty or misses a package the library certainly uses, so it cannot pass vacuously. It runs in the hosted Build Gate through `nix flake check`.

## Constraints

- No new dependency of the libraries beyond what they already use; a test dependency only if a loopback stand-in for the redirect test needs one.
- No Singular, cardano-node-clients or node package, at any level.
- Merges with the paused seam-without-sessions branch: no edit to `src/Lockness/Seam*`, `koios/Lockness/Koios.hs` or `koios/core/Lockness/Koios/Provider.hs`. README and changelog additions placed where that branch does not edit.

## Live boundary

- The live transport is exercised only by a loopback stand-in (redirect not followed, CBOR content type sent). The service is never reached by the tests.
- One recording is made from the preprod Koios service: resubmission of a transaction already on chain (its refusal). No key, no spending.

## Slices

1. `submission` — the whole ticket in one bisect-safe slice: interface, transport body and redirect rule, Koios submitter, classification tests, inclusion test, closure check, documentation.
