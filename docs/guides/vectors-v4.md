# Shared vectors, version 4

Version 4 of the shared vectors (`shared/vectors`) renames every vector file whose rows gas schedule 3 changes
(`jlvm.md` §7). Version 3 is each file as #289 (c5f314ed) put it on `main`.

Status: in progress. The files below are regenerated under schedule 3 and keep their version 3 names until one rename
sweep, at the end of the work, moves every changed file to version 4 together. Counts are to be filled from the
regenerated files.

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
| `jlvm_v3.json` → `jlvm_v4.json` | to be renamed | `"schedule": 3`. The gas of each row whose evaluation charges a walk (`==`, `!=`, `===`, `!==`, `in`, `unique`, `intersect`) or `merkle_verify`'s claim on a value with payload (`jlvm.md` §2), and of each row that succeeds with a result whose encoding is longer than its node count (the result charge is `resultNode` per node and `resultByte` per byte). New rows give each switched operation a value with payload, so that a wrong node count in any implementation changes `gasUsed`. `cases`: to be filled from the regenerated files. |
| `jlvm_parse_refusals_v3.tsv` | renamed only if its rows change | It holds each case the parser refuses, by name and kind, with no gas. It changes only if `jlvm`'s new rows add a case the parser refuses. |
| `zk_jlvm_v3.json` → `zk_jlvm_v4.json` | to be renamed | The same 8 calls. Every statement's `schedule` is 3 and its `gasUsed` is the schedule 3 gas. The guest evaluates under the latest schedule, so its ELF moves: `elfSha256` and `programVKey` are new, and the proved call's proof is made again under the new key. |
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
and no charge rises. The row counts, the rows whose gas changed, and any row whose outcome changed (one out of gas at a
fixed limit that now completes) are to be filled from the regenerated files.
