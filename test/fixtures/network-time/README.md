# Pinned era history (preprod)

`preprod.json` is the configuration the network-time tests pin: the system
start and the era summaries in the shape of the Lockness format
(`network-time-answer`, `value`): times in milliseconds relative to the
system start, slot lengths in milliseconds.

Provenance: the era history of the public preprod network as captured in
lambdasistemi/singular at `7d2baa053`
(`offchain/data/network/preprod/era-history.cbor`, 386 bytes, with its
`time-manifest.json`: system start 1654041600000, horizon slot 135734400).
The bounds were read from the CBOR by hand (picoseconds divided to
milliseconds) and checked: each era's end time equals its start time plus
its slots times its slot length, and its end epoch equals its start epoch
plus its slots over its epoch size.

Limit: a test fixture. It is not a statement of what the chain will do past
the horizon of the capture.
