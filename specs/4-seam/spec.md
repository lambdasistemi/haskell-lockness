# The seam in Haskell

Issue: https://github.com/lambdasistemi/haskell-lockness/issues/4

## User stories

- As an application developer, I decode and encode every Lockness seam object (answers, evidence, session binding, capability profile) and get back exactly the bytes I was given.
- As an application developer, I open a session on a provider and read through the seam's operations without knowing the provider's wire format.
- As an application developer that requires a snapshot at one chain point, or evidence, I get a typed refusal when I open the session on a provider whose profile does not declare it, before any read.
- As an application developer, I open a session on Koios and receive the same Lockness objects koios-lockness serves: sessions unbound, a named chain point refused, no witness on any answer.

## Acceptance criteria

- [ ] The library builds in hosted CI through Nix checks, with fourmolu, hlint and `cabal check` enforced and a job that builds inside the development shell.
- [ ] Every seam object of the Lockness CDDL has a Haskell type and a codec. Every example of the Lockness example corpus decodes and re-encodes to the same bytes; every negative example is rejected. The corpus is read from a pinned Lockness revision in the test suite.
- [ ] Ledger bytes the format carries as received (outputs, datums, scripts, transactions, witnesses) are kept as the received bytes and never re-encoded. An output carries its bytes exactly as they appear inside the creating transaction; the Koios backend slices them from the transaction CBOR.
- [ ] The operations of lambdasistemi/lockness#43 are a typed interface. A session is typed by the capability profile its provider declares (point binding and evidence kinds). Code written against any provider cannot assume a snapshot or evidence. Requiring either from a provider that does not declare it is a typed refusal at session opening, before any read.
- [ ] A Koios backend reached in process: it declares the layer-zero profile, refuses a named chain point, opens unbound sessions only, attaches no witness, and produces exactly the Lockness objects. Koios appears only where the provider is constructed; no other read path knows Koios.
- [ ] README states the operations, the capability profile and the Koios backend's limits.

## Design references

- lambdasistemi/lockness#43, sections "The operations", "Capabilities", "Koios is the first provider, at layer zero", "Who implements it" and "Version one".
- The Lockness CDDL data format and example corpus: lambdasistemi/lockness#46 (lambdasistemi/lockness#12, widened by #43).
- The ledger-provider interface and Koios provider of lambdasistemi/singular, revision 7d2baa05: `Singular.Registry.LedgerProvider` and `Singular.Provider.Koios.*`.

## Limits

- No transport: the Lockness transport is not defined yet (lambdasistemi/lockness#14). The in-process Koios backend is retired once koios-lockness is reachable through it.
- No verification: answers carry their evidence untouched; classifying them is the consumer's.
- Questions about "ever" (lambdasistemi/lockness#44) are not served.
- Submission is outside the seam.
- Recorded Koios responses paired with the Lockness objects they must produce live in this repository's test fixtures, not in the Lockness corpus, which stays provider-neutral. When koios-lockness is built, the pairs move to a place both repositories read.
