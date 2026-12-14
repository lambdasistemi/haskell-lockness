#!/usr/bin/env bash
# Regenerates ../expected/*.json from the recordings in preprod/ with jq alone.
# Nothing here runs the code under test: the expected objects are read from
# the recorded Koios answers. Output bytes are not stored; the test slices
# them from the recorded tx_cbor answers with its own CBOR reader.
set -euo pipefail
cd "$(dirname "$0")"
out=expected
mkdir -p "$out"

rows() { # recorded answer files -> sorted unique "txid#index" list
  for f in "$@"; do jq -r '.answer.body|fromjson|.[]|"\(.tx_hash)#\(.tx_index)"' "$f"; done | LC_ALL=C sort -u | jq -R . | jq -s '{inputs: .}'
}
set_op() { # union|intersection over expected files
  local op=$1; shift
  if [ "$op" = union ]; then
    jq -s '{inputs: (map(.inputs)|add|unique)}' "$@"
  else
    jq -s '{inputs: (map(.inputs)|reduce .[1:][] as $x (.[0]; map(select(. as $i | $x|index($i)))))}' "$@"
  fi
}

rows asset_utxos-a865974aeb1133aa.json > $out/outputs-asset-bb41.json
rows asset_utxos-8ac9562f-both-names.json > $out/outputs-policy-8ac9.json
rows address_utxos-483fac8a00d83751.json address_utxos-c2461a723c0e560a.json address_utxos-d1a703ab61694ddd.json > $out/outputs-address-483f.json
rows address_utxos-70fd67964212e547.json > $out/outputs-address-70fd.json
rows address_utxos-1f47a30565d40cfa.json > $out/outputs-address-empty.json
rows utxo_info-35b3f0091af3b9e1.json > $out/outputs-input-9c82.json
rows utxo_info-bbe8b003768f1478.json > $out/outputs-input-e8f6.json
rows reference_script_utxos-c05d383ca9427b01.json > $out/outputs-ref-c05d.json
rows reference_script_utxos-a93d3446ade990e9.json > $out/outputs-ref-a93d.json
rows reference_script_utxos-54330425eed5b2ba.json > $out/outputs-ref-empty.json
set_op union $out/outputs-input-9c82.json $out/outputs-ref-c05d.json > $out/outputs-anyof-input-ref.json
set_op intersection $out/outputs-asset-bb41.json $out/outputs-policy-8ac9.json > $out/outputs-allof-asset-policy.json
set_op union $out/outputs-asset-bb41.json $out/outputs-policy-8ac9.json > $out/outputs-anyof-asset-policy.json
set_op intersection $out/outputs-input-e8f6.json $out/outputs-ref-a93d.json > $out/outputs-allof-input-ref.json
set_op intersection $out/outputs-input-9c82.json $out/outputs-ref-a93d.json > $out/outputs-allof-disjoint.json
set_op union $out/outputs-address-empty.json $out/outputs-input-9c82.json > $out/outputs-anyof-empty-input.json
set_op intersection $out/outputs-address-empty.json $out/outputs-input-9c82.json > $out/outputs-allof-empty-input.json

jq '.answer.body|fromjson|.[0]|{slot: .abs_slot, "block-hash": .hash, height: .block_height, "block-time": .block_time}' tip-052ca95a1ac23fa7.json > $out/tip.json
jq '.answer.body|fromjson|.[0]|{network: (.networkmagic|tonumber)}' genesis-72ec24fb6b0249b8.json > $out/served-network.json
# inclusion of c8c5... (included) and 0000... (not found), in that order
jq -n \
  --slurpfile st tx_status-1b1c9387e86e9b43.json \
  --slurpfile cb tx_cbor-1cb0297beea6b634.json \
  '($st[0].answer.body|fromjson) as $s | ($cb[0].answer.body|fromjson|.[0]) as $c |
   [ {included: {slot: $c.absolute_slot, "block-hash": $c.block_hash, confirmations: $s[0].num_confirmations}}, "not-found" ]' > $out/inclusion.json

# Protocol parameters: the format's names over the node's JSON of cli_protocol_params.
# The ratios are typed from the decimal each recorded value shows (jq would turn
# 0.0000721 into a binary fraction); the spec checks every typed ratio against the
# recorded decimal.
jq '.answer.body|fromjson| {
  "min-fee-a": .txFeePerByte,
  "min-fee-b": .txFeeFixed,
  "max-block-body-size": .maxBlockBodySize,
  "max-tx-size": .maxTxSize,
  "max-block-header-size": .maxBlockHeaderSize,
  "key-deposit": .stakeAddressDeposit,
  "pool-deposit": .stakePoolDeposit,
  "max-epoch": .poolRetireMaxEpoch,
  "n-opt": .stakePoolTargetNum,
  "pool-pledge-influence": {numerator: 3, denominator: 10},
  "expansion-rate": {numerator: 3, denominator: 1000},
  "treasury-growth-rate": {numerator: 1, denominator: 5},
  "min-pool-cost": .minPoolCost,
  "coins-per-utxo-byte": .utxoCostPerByte,
  "cost-models": {"plutus-v1": .costModels.PlutusV1, "plutus-v2": .costModels.PlutusV2, "plutus-v3": .costModels.PlutusV3},
  "execution-prices": {mem: {numerator: 577, denominator: 10000}, steps: {numerator: 721, denominator: 10000000}},
  "max-tx-ex-units": {mem: .maxTxExecutionUnits.memory, steps: .maxTxExecutionUnits.steps},
  "max-block-ex-units": {mem: .maxBlockExecutionUnits.memory, steps: .maxBlockExecutionUnits.steps},
  "max-value-size": .maxValueSize,
  "collateral-percentage": .collateralPercentage,
  "max-collateral-inputs": .maxCollateralInputs,
  "pool-voting-thresholds": {
    "motion-no-confidence": {numerator: 51, denominator: 100},
    "committee-normal": {numerator: 51, denominator: 100},
    "committee-no-confidence": {numerator: 51, denominator: 100},
    "hard-fork-initiation": {numerator: 51, denominator: 100},
    "security-relevant-parameter": {numerator: 51, denominator: 100}},
  "drep-voting-thresholds": {
    "motion-no-confidence": {numerator: 67, denominator: 100},
    "committee-normal": {numerator: 67, denominator: 100},
    "committee-no-confidence": {numerator: 3, denominator: 5},
    "update-constitution": {numerator: 3, denominator: 4},
    "hard-fork-initiation": {numerator: 3, denominator: 5},
    "pp-network-group": {numerator: 67, denominator: 100},
    "pp-economic-group": {numerator: 67, denominator: 100},
    "pp-technical-group": {numerator: 67, denominator: 100},
    "pp-governance-group": {numerator: 3, denominator: 4},
    "treasury-withdrawal": {numerator: 67, denominator: 100}},
  "min-committee-size": .committeeMinSize,
  "committee-term-limit": .committeeMaxTermLength,
  "gov-action-validity-period": .govActionLifetime,
  "gov-action-deposit": .govActionDeposit,
  "drep-deposit": .dRepDeposit,
  "drep-inactivity-period": .dRepActivity,
  "min-fee-ref-script-cost-per-byte": {numerator: .minFeeRefScriptCostPerByte, denominator: 1},
  "protocol-version": {major: .protocolVersion.major, minor: .protocolVersion.minor}
}' cli_protocol_params-b777448425778d13.json > $out/protocol-parameters.json

# Script registration: whether the recorded account status is "registered";
# no row at all is not registered.
for f in account_info-36dfec0628fd2438.json account_info-92126d2baecfd2ef.json account_info-6cd611bf56e10292.json; do
  jq '{"stake-address": .request.body.json._stake_addresses[0],
       registered: ((.answer.body|fromjson|first?|.status?) == "registered")}' "$f"
done | jq -s . > $out/script-registered.json

# Mint record of the asset of asset_info-dadb...: its minting transaction and
# supply from asset_info, the inputs of that transaction from tx_info.
jq -n --slurpfile a asset_info-dadb6aeb4ee15277.json --slurpfile t tx_info-50d55eadd1bb0028.json \
  '($a[0].answer.body|fromjson|.[0]) as $asset | ($t[0].answer.body|fromjson|.[0]) as $tx |
   {"mint-tx": $asset.minting_tx_hash,
    spent: ($tx.inputs|map("\(.tx_hash)#\(.tx_index)")),
    supply: ($asset.total_supply|tonumber)}' > $out/mint-record.json


# The path of the registry state token (policy 8ac9..., name bb41...), oldest
# transaction first: for each, the output it spent and the output it created
# that hold the token, read from the recorded tx_info answers (the mint spends
# none). The walk is tested against this; the test never derives it.
for f in tx_info-6222eea4cbfc7b7a.json tx_info-03933597c0fd71f2.json tx_info-c978a48652debfcf.json tx_info-33279a6d1268819b.json tx_info-c8c5be03023b828c.json; do
  jq '.answer.body|fromjson|.[0] as $t
      | def holds: (.asset_list // []) | any(.policy_id == "8ac9562f5fb6be9b9b913ae2ad2cc1d9e038f7f7039256f1ac9f7a62" and .asset_name == "bb41081f54d9c2cad883dbefe690affb0db49cff800e7574822fd1f57d76e778");
        def ref: "\(.tx_hash)#\(.tx_index)";
        {tx: $t.tx_hash,
         spent: ([$t.inputs[] | select(holds) | ref] | first // null),
         created: ([$t.outputs[] | select(holds) | ref] | first // null)}' "$f"
done | jq -s . > $out/unique-token-walk.json
