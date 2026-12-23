# Shared vectors, version 6

Version 6 of the shared vectors (`shared/vectors`) renames the two vector files that run under the gas schedule, `jlvm`
and `zk_jlvm`, for schedule 4 (`jlvm.md` §7, "Schedules"). Schedule 4 raises seven of schedule 3's rates and adds two
charges, the search of each map a path is looked up in and the segments of a `missing` or `missing_some` key. No
operation's value or refusal changes. The previous version of each file is the file on `main` at f754419e (#324).

Status: complete. Both files carry their new names and content, and the guest was proved again for `zk_jlvm_v6.json`
(program key `0x00d201e7…`, below).

This note says what changes from the previous version, file by file. The repository has no changelog, so this note is
the record. `vectors-v5.md` records version 5.

## What a version is

The rule is the one in `vectors-v2.md`. A file whose rows changed takes the next version's name, and its schema's
`"version"` literal is the same number. A file whose bytes did not change keeps its name and version. Both renamed
files go from 5 to 6.

## The files

| File | Version 6 | What changes |
|---|---|---|
| `jlvm_v5.json` → `jlvm_v6.json` | renamed | `"schedule"` 3 → 4. `cases` 3577 → 3615: 39 rows added and 1 removed (below), and 3563 of the 3576 rows in both changed: 3520 in `gasUsed` alone, 20 also in `gasLimit`, and 23 in `gasLimit` and `outcome` too (an `OutOfGas`'s `available`). 13 did not change. `aliases` (4) and `decodings` (37) are unchanged. |
| `jlvm_parse_refusals_v3.tsv` | unchanged | The parser refuses none of the 39 new rows, so its 77 rows stay as they were. |
| `zk_jlvm_v5.json` → `zk_jlvm_v6.json` | renamed, proved again | The same 10 calls. Every statement's `schedule` is 4, nine `gasUsed` and one gas limit moved, and the proof is new (below). |
| `bloom_v1.json`, `canonical_encoding_v4.json`, `diagnostics_v1.json`, `kes_v2.json`, `merkle_v3.json`, `poseidon_v1.json`, `refusals_v3.json`, `sigma_dilf4s_v2.json`, `sigma_refusals_v3.json`, `sigma_v1.json`, `signing_v3.json`, `trie_v4.json`, `versioned_trie_v3.json`, `vrf_v3.json`, `zk_v3.json` | unchanged | No row changed. |

Two schemas change, in their literals alone: `jlvm-vectors.cddl` (`"version"` 6, `"schedule"` 4) and
`zk-jlvm-vectors.cddl` (`"version"` 6).

## `jlvm_v6.json`: the rows in both versions

Of the 3576 rows in both versions:

- **3563 use more gas**, and none less; 3520 of them differ in nothing else. Every one has the same value, or the same
  refusal, as before. A read of the data pays 53 a byte where it paid 49, so every row that charges its data moves.
- **23 of those are `OutOfGas`** and record the limit as `available`. Their limits moved with the gas, so that each
  still runs out where its name says, and `available` with them. No other outcome changes.
- **20 more have another gas limit**, each with its outcome unchanged: 16 are set exactly at what they use,
  `metakit gas oog: sigma_verify dlog at 90004` is set just above what its refusal uses, and the three `dilf4s lookups:`
  rows of 4,100 absent keys of 4,096 characters go from 2^27 to 2^28. Those keys' segments cost 36.5 million gas, 129
  counts a key, which 2^27 no longer leaves; the rows test the result bound, so they need a limit that reaches it.
- **13 are unchanged**: they use no gas, or use the whole of a limit that did not move.

## `jlvm_v6.json`: 1 replaced row

`dilf4s spread: out of gas while its elements are sized, 210 gas into its run` is now `dilf4s spread: out of gas while
its elements are sized, 309 gas into its run`: the same program, whose charges before that point rose.

## `jlvm_v6.json`: 39 added rows

The replaced row, and 38 rows for the new charges (`jlvm.md` §7, "Map searches" and "Paths parsed at run time").

| Row | Outcome | Gas |
|---|---|---|
| `dilf4s path search: one gas short, missing is OutOfGas at its last key's last search` | `OutOfGas`, the whole limit | 7089 |
| `dilf4s path search: one gas short, missing_some is OutOfGas at its last key's last search` | `OutOfGas`, the whole limit | 9038 |
| `dilf4s path search: one gas short, a key the element binds is OutOfGas at the data's search for it` | `OutOfGas`, the whole limit | 9434 |
| `dilf4s path search: one gas short, a computed path is OutOfGas at its last map` | `OutOfGas`, the whole limit | 6098 |
| `dilf4s spread: out of gas while its elements are sized, 309 gas into its run` | `OutOfGas`, the whole limit | 5741 |
| `dilf4s path search: each map of a path pays by its levels: 3, 1000 and 1 entries` | a value | 900770 |
| `dilf4s path search: a first key the data lacks ends the walk: one search` | a value | 900549 |
| `dilf4s path search: a later key that is absent ends the walk: two searches` | a value | 900736 |
| `dilf4s path search: one gas short of the first map's search is OutOfGas at it` | `OutOfGas`, the whole limit | 900521 |
| `dilf4s path search: one gas short of the second map's search is OutOfGas at it` | `OutOfGas`, the whole limit | 900708 |
| `dilf4s path search: one gas short of the third map's search is OutOfGas at it` | `OutOfGas`, the whole limit | 900742 |
| `dilf4s path search: an array's elements pay no search, however many` | a value | 315790 |
| `dilf4s path search: a map in an array pays its search, the array none` | a value | 88386 |
| `dilf4s path search: a scalar pays no search` | a value | 3200 |
| `dilf4s path search: the empty path pays no search` | a value | 94262 |
| `dilf4s path search: a computed path pays each map it is looked up in` | a value | 902923 |
| `dilf4s path search: an integer segment into a map of 1000 entries pays its levels` | a value | 899577 |
| `dilf4s path search: the least 64-bit integer segment, 20 characters, pays no block` | a value | 11721 |
| `dilf4s path search: a binding's path pays the bound value's maps, not the data's` | a value | 899233 |
| `dilf4s path search: a binding's name alone pays no search` | a value | 898315 |
| `dilf4s path search: a key of 127 units pays no block` | a value | 119684 |
| `dilf4s path search: a key of 128 units pays one block at each level` | a value | 120022 |
| `dilf4s path search: a key of 256 units pays two blocks at each level` | a value | 153714 |
| `dilf4s path search: 63 characters outside the BMP are 126 units: no block` | a value | 152309 |
| `dilf4s path search: 64 characters outside the BMP are 128 units: one block at each level` | a value | 153430 |
| `dilf4s path search: 127 characters of 3 UTF-8 bytes are 127 units: no block` | a value | 185978 |
| `dilf4s path search: a key the element binds pays the data's search too` | a value | 93796 |
| `dilf4s path search: a key only the data binds pays the data's search once` | a value | 94519 |
| `dilf4s path search: a computed path in a callback pays as the written one does` | a value | 95304 |
| `dilf4s path search: missing pays each key's searches as var does` | a value | 985883 |
| `dilf4s path search: missing_some pays each key's searches as var does` | a value | 987139 |
| `dilf4s path search: missing of a key that is not text is Type, before any search` | `Type` `Expected` `text`, actual `int`, op `missing` | 983319 |
| `dilf4s path search: missing_some of a minimum that is not an integer is Type, before any search` | `Type` `Expected` `int`, actual `text`, op `missing_some` | 985221 |
| `dilf4s path search: a missing key down arrays pays its segments and no search` | a value | 319424 |
| `dilf4s path search: a missing key's segment of 64 units counts 3` | a value | 19601 |
| `dilf4s path search: an empty missing key pays no segment` | a value | 6722 |
| `dilf4s path search: a missing key in a callback pays its segments besides the frame's charge` | a value | 13287 |
| `dilf4s path search: one gas short of missing's second key's segments is OutOfGas at them` | `OutOfGas`, the whole limit | 6943 |
| `dilf4s path search: one gas short of the search after missing's second key's segments is OutOfGas at it` | `OutOfGas`, the whole limit | 6994 |

## `zk_jlvm_v6.json`: the guest

The same 10 calls, each with the same result or refusal as in version 5. In every statement `schedule` goes from 3 to 4,
and `gasUsed` moves in all but the one refused before any gas is used:

| Call | `gasUsed`, version 5 | Version 6 |
|---|---|---|
| `contract multisig_wallet: 2 of 3 owners sign` | 390106 | 395883 |
| `contract multisig_wallet: an unrecoverable signature is an error` | 349556 | 353239 |
| `contract erc721: mint with too little gas` | 455573 | 455961 |
| `contract threshold_treasury: 2 of 3 sign` | 327278 | 331806 |
| `contract vesting: release at 1333` | 166063 | 169313 |
| `metakit HexOpsSuite: hex_to_int rejects a non-string argument (integer 5)` | 8255 | 8259 |
| `metakit JsonLogicSpec: division by zero should throw error for integer division` | 7901 | 7905 |
| `dilf4s sigma_verify: a 64-byte key (metakit's encoding) is InvalidPoint, its proof and message bytes` | 115455 | 115459 |
| `dilf4s gas limit: 2^53 is Limit, with no gas used` | 0 | 0 |
| `dilf4s input charges: a program that does not compile uses its input charges` | 15857 | 15861 |

`contract erc721: mint with too little gas` runs out of gas, so it uses its whole limit, and its gas limit moves with
it, from 455573 to 455961. No other gas limit changes.

The guest links the evaluator, so schedule 4 moves its ELF and its key. It was proved again on cavendish's CPU for
`contract multisig_wallet: 2 of 3 owners sign` (6,497,254 cycles), under:
- `programVKey` `0x00d201e7e2290eaab31ea32801e4afef6e7acf04184702808bcdac5a4a10b24f`;
- `elfSha256` `f2a0a81be34c6d887eb2a18517a8fc41834e9d88fa7c3df0666cd86fcff3c090`.
