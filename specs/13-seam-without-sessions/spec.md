# The seam without sessions

Issue: https://github.com/lambdasistemi/haskell-lockness/issues/13

## User stories

- As an application developer, I read the chain without opening a session: each read names the chain point it is bound to, or asks at the tip, and each answer states the point it was bound to.
- As an application developer, I ask a provider which points it holds, with the time since each point's cursor last moved or jumped and when it is expected to jump, and what it can do (its capability profile), as ordinary queries.
- As an application developer, a read at a point the provider does not hold is refused by name, and I retry at another point.
- As an application developer that requires evidence of a kind, or reads at a named point, I get a typed refusal naming every missing capability before any read reaches the provider.
- As the author of a Lockness ledger provider, I build a provider value in process from my own database and chain follower, serving outputs at an address with their proof and transactions by id for the lineage walk; the same reading code consumes it and the Koios backend.

## Acceptance criteria

- [ ] The codec follows the Lockness seam format at its pinned revision: every valid example of the corpus decodes under its rule and re-emits its bytes, every invalid example is rejected, every valid example rewritten into other valid CBOR forms still decodes and re-emits its input.
- [ ] No session remains in the library: no acquisition, session record, session id, session-ended refusal, session scope or release.
- [ ] Every operation of the typed interface whose request the format binds to a point takes the point it reads at, or asks at the tip; every answer carries the point it was bound to, as the format states it.
- [ ] A points-held query lists the points a provider holds, each with the time since its cursor last moved or jumped and its expected jump.
- [ ] A capability-profile query returns the provider's profile. Code that reads evidence of a kind, or names a point, compiles only against a profile that declares it; a consumer that requires a capability gets a typed refusal naming every missing capability before any read reaches the provider.
- [ ] A read at a point not held is refused by name. A read whose answer is bound to another point than the one named, or that carries evidence of a kind the profile does not declare, is refused, never answered.
- [ ] The provider interface is a record of functions over the Lockness objects, with no transport, that a provider can construct in process; outputs by address with proof and transactions by id are reachable through it.
- [ ] The Koios backend asks at the tip; a named point is refused by name; each answer states the point it was bound to as the format admits, or the read is refused by name; its profile query answers the layer-zero profile.
- [ ] README and Haddock describe the interface without sessions.

## Design references

- lambdasistemi/lockness#43, section "Version one", and the Lockness design change that removes sessions from the seam (format, corpus, Lean model).
- The Lockness seam format and example corpus, `contracts/seam/v1`, at the revision pinned in `flake.nix`.

## Limits

- No transport: the Lockness transport is not defined yet (lambdasistemi/lockness#14).
- No verification: answers carry their evidence untouched; classifying them is the consumer's.
- Questions about "ever" (lambdasistemi/lockness#44) are not served.
- Koios cannot name points: its reads stand at whatever tip Koios has, and separate reads may see different tips.
- History from Koios still answers `not-covered` (#11); the recorded Koios pairs are still not shared with koios-lockness (#10).
