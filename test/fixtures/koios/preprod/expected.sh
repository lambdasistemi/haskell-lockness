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
