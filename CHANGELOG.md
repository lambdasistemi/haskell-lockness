# Changelog

## Unreleased

- Seam data format: a Haskell type and a CBOR codec for every object of the
  Lockness seam data format version one, ledger bytes kept as received, and a
  test suite that decodes the pinned Lockness example corpus.
- Build setup: Nix flake, package skeleton with an empty `Lockness.Seam`
  root module, a smoke test suite, and continuous integration.
