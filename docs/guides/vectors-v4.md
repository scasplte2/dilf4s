# Shared vectors, version 4

Version 4 of the shared vectors (`shared/vectors`) renames every vector file whose rows gas schedule 3 changes
(`jlvm.md` §7). Version 3 is each file as #289 (c5f314ed) put it on `main`.

Status: in progress. `jlvm_v4.json` is regenerated under schedule 3 and both changed files carry their version 4 names.
`zk_jlvm_v4.json` still holds its version 3 content (schedule 2 gas and the old proof) until the guest is proved again,
so its statement tests fail until then; its counts below are pending that re-prove.

This note says what changes from version 3, file by file. The repository has no changelog, so this note is the record.
`vectors-v3.md` records version 3.

## What a version is

The rule is the one in `vectors-v2.md`. A file whose rows changed takes the next version's name, and its schema's
`"version"` literal is the same number. A file whose bytes did not change keeps its name and version. Each file counts
its own versions, and versions are independent of schedules: version 4 of `jlvm` runs under schedule 3, as version 3
ran under schedule 2.

## The files

| File | Version 4 | What changes |
|---|---|---|
| `jlvm_v3.json` → `jlvm_v4.json` | renamed | `"schedule": 3`. The gas of each row whose evaluation charges a walk (`==`, `!=`, `===`, `!==`, `in`, `unique`, `intersect`) or `merkle_verify`'s claim on a value with payload (`jlvm.md` §2), and of each row that succeeds with a result whose encoding is longer than its node count (the result charge is `resultNode` per node and `resultByte` per byte). Rows that give each switched operation a value with payload, so that a wrong node count in any implementation changes `gasUsed`, are not yet added. `cases`: 3563, as in version 3, none added or removed; 552 rows changed, each only in gas, and every one lower. |
| `jlvm_parse_refusals_v3.tsv` | unchanged | It holds each case the parser refuses, by name and kind, with no gas. No row changed, so it keeps its name. |
| `zk_jlvm_v3.json` → `zk_jlvm_v4.json` | renamed; content pending the re-prove | The same 8 calls. Every statement's `schedule` is 3 and its `gasUsed` is the schedule 3 gas. The guest evaluates under the latest schedule, so its ELF moves: `elfSha256` and `programVKey` are new, and the proved call's proof is made again under the new key. |
| every other file | unchanged | Schedule 3 changes no other file's rows. |

## Gas schedule 3

Schedule 3 replaces schedule 2 (`jlvm.md` §7, "Changing a rate", rule 5). It changes these charges, and no other:

| Charge | Schedule 2 | Schedule 3 |
|---|---|---|
| `==`, `!=`, `===`, `!==` | 12 per unit of weight | 11 per node and 1 per unit of weight |
| `in` | 18 per unit of weight, plus 1 per element | 17 per node and 1 per unit of weight, plus 1 per element |
| `unique`, `intersect` | their per-element rates, plus 24 per unit of weight | their per-element rates, plus 20 per node and 4 per unit of weight |
| `merkle_verify` | 13 per unit of weight | its claim at 5 per node and 8 per unit of weight; its other arguments at 13 per unit of weight |
| The result | `resultByte` 27 per byte | `resultNode` 25 per node and `resultByte` 2 per byte |

In each, the two rates sum to schedule 2's, so a value without payload, whose node count is its weight, pays as it did,
and no charge rises. Of `jlvm_v4.json`'s 3563 rows, 552 changed, and in each `gasUsed` fell. No row's outcome kind
changed: no row out of gas at a fixed limit now completes. Three pairs of boundary rows set their `gasLimit` from the
cost they pin, so their limits fall with it and each pair's out-of-gas row reports the new `available`: `contract
uniswap_v2: swap with exactly the gas it uses` (654034 to 651236), `dilf4s gas boundary: var lookup: at its cost`
(2808 to 2783) and `dilf4s gas boundary: a 100-character text, its result charged last: at its cost` (24176 to 21651),
each with its `one short` row one below.
