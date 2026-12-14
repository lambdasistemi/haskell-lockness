# Rebuild the history of a unique token

Issue: https://github.com/lambdasistemi/haskell-lockness/issues/16

## Outcome

One function rebuilds the history of a unique token from any provider of the seam. Given the token (policy id and asset name) and the checkpoints the caller already knows, it walks back from the output that holds the token, transaction by transaction, to the newest checkpoint still on the chain, or to the token's mint. A consumer of a unique token, such as a registry replay, calls this function instead of carrying its own walk or reading an asset history.

A unique token moves only when the output holding it is spent. Walking back through the input that held it is therefore complete by construction: no transaction on the token's path can be missed. An asset listing cannot promise that.

## User stories

1. As a consumer that keeps checkpoints of a token, I call the walk with my checkpoints (newest first) and receive only the transactions newer than the newest checkpoint still on the chain, oldest first, with the name of that checkpoint.
2. As a consumer whose newest checkpoint was rolled back, I receive the walk to the next checkpoint, named as the intersection. The rolled-back checkpoint is simply passed.
3. As a consumer with no checkpoint on the token's path, I receive the walk to the token's mint and an answer that says no intersection was found. It is never silent.
4. As a consumer of a token that was burned, or that wants to walk from a known place, I start the walk from an output or a transaction I name instead of the token's live output.
5. As a consumer, I receive a refusal that names its cause when the token is not unique on its path, or when the provider cannot supply a transaction the walk needs. A partial walk is never returned as a complete one.
6. As a consumer of a provider that walks lineage itself, I call the same function and get the same answer.

## Behaviour

- **Start.** By default, the token's one live output, read at the tip with an outputs query by asset. Alternatively the caller names an output that holds the token, or a transaction that spent the token (a burn, for example).
- **Step.** From the current output, the walk reads the transaction that created it. Among that transaction's spent inputs, it finds the one input whose output holds the token. For an invalid transaction, the spent inputs are its collateral inputs. That output becomes the current output.
- **Mint.** When no spent input holds the token, the transaction must mint it. The walk ends there, at the mint.
- **Stop.** The caller gives checkpoints as output references of the token, newest first. The walk stops at the first checkpoint it meets, which is the newest one still on the chain. The answer names that checkpoint as the intersection, and returns only the transactions newer than it, oldest first, with their material as received. When no checkpoint is met, the walk reaches the mint, and the answer says no intersection was found. The caller keeps its checkpoints; the walk stores nothing.
- **Each step of the answer** carries the transaction's material as received from the provider, plus two outputs with their references: the one that held the token and that it spent (absent at the mint), and the one it created that holds the token (absent for a transaction that burned it).
- **Refusals, each naming its cause:**
  - more than one live output holds the token;
  - no live output holds it, at a start from the live output;
  - a named start output does not hold the token;
  - more than one spent input of one transaction holds it;
  - a transaction neither spends the token nor mints it;
  - a transaction the provider does not supply;
  - a transaction whose material does not decode, or that has no output at the referenced index;
  - a refusal of the reader, passed through.
- **Batching.** The transactions that created a transaction's spent inputs are read in one request per step. A transaction already read is not read again.
- **Native lineage.** When the provider declares that it walks lineage, the walk asks it for the lineage of the current output, with the checkpoints' transactions as the frontier. It uses the answer as transactions already read, and checks every link exactly as it checks a link it read itself. The answer is the same as with a provider that does not walk lineage.
- **Seam reads only.** The walk uses the typed reader's operations: outputs by asset, transactions by id and lineage. It contains no code specific to any provider.

## Acceptance

1. Over recorded Koios exchanges of a real preprod unique token with several moves:
   - the walk from its live output, with no checkpoints, reaches its mint and reports no intersection;
   - the same walk with a checkpoint on the path returns only the newer steps and names the checkpoint;
   - with the newest checkpoint rolled back (not on the walked path), the walk stops at the next checkpoint and names it;
   - with no checkpoint on the path, the answer reports no intersection.
2. Each refusal of the list above is shown, over recordings or over answers written from them.
3. A provider that walks lineage natively gives the same answer as one that does not.
4. Live preprod, read only: a real registry state token is walked back, and the result is compared with the current replay of the same registry by its consumer.

## Limits

- The checkpoints are the caller's. The walk does not check that one of them lies deeper than the rollback window.
- A provider that does not supply a transaction makes the walk refuse. That is not a proof that the transaction does not exist.
- Transactions on the walk are read at the provider's tip. Separate reads may see different tips.
