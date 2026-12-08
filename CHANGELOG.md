# Changelog

## Unreleased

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
