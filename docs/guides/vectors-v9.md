# Shared vectors, version 9

Version 9 of the shared vectors (`shared/vectors`) changes `jlvm` and `zk_jlvm` for gas schedule 6 (`jlvm.md` §7,
"Schedules"): schedule 5 with the charges of `groth16_verify`, `bn254_add`, `bn254_mul` and `bn254_pairing` lowered. No
program, input or outcome changes.

The previous version is the file on `main` at 8d01139f (#341).

This note says what changes from the previous version, file by file. The repository has no changelog, so this note is
the record. `vectors-v8.md` records version 8.

## What a version is

The rule is the one in `vectors-v2.md`. A file whose rows changed takes the next version's name, and its schema's
`"version"` literal is the same number. A file whose bytes did not change keeps its name and version.

## The files

| File | Now | What changes |
|---|---|---|
| `jlvm_v8.json` | `jlvm_v9.json` | `"schedule"` 5 to 6, and the `gasUsed` of 142 of the 3764 `cases` (below). `aliases` and `decodings` stay |
| `zk_jlvm_v8.json` | `zk_jlvm_v9.json` | the same 10 calls and outcomes, each statement's `schedule` 6, proved again (below) |
| every other file | unchanged | |

`jlvm-vectors.cddl` changes its literals (`"version"` 9, `"schedule"` 6), and `zk-jlvm-vectors.cddl` its `"version"` to 9.

## What an SDK changes

Four rates, and the schedule's number:

| Operation | Schedule 5 | Schedule 6 |
|---|---|---|
| `groth16_verify` | 480,000, and 1 per unit of weight | 240,000, and 1 per unit of weight |
| `bn254_add` | 700 | 600 |
| `bn254_mul` | 14,500 | 9,700 |
| `bn254_pairing` | 135,000, and 470 per unit of weight | 56,000, and 170 per unit of weight |

## `jlvm_v9.json`: 142 rows with another gas

Every row that calls one of the four operations, and no other. Each keeps its name, program, data, bindings, limit and
outcome, and pays less by its call's lowering:

| Operation | Rows | Less gas |
|---|---|---|
| `groth16_verify` | 39 | 240,000 |
| `bn254_mul` | 34 | 4,800 |
| `bn254_add` | 32 | 100 |
| `bn254_pairing` | 37 | 79,000, and 300 per unit of weight |
