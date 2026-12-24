# JLVM differential fuzzing

Three implementations run every JLVM contract: Scala (the reference and primary node backend), Rust (the second node
backend and the SP1 guest) and TypeScript. If two node backends disagree on a call's outcome, error or gas, consensus
splits. This harness generates cases from a seed, runs each one on all three, and compares the records exactly. When
two records differ it shrinks the case, keeping the same mismatch, and writes it out.

```
tools/difffuzz/run.sh --seed 42 --cases 20000
```

This builds the Rust runner (release) and the TypeScript packages, compiles the Scala driver, and runs it from the
repository root. It needs `cargo`, `npm`, `sbt` and Java 21. The run prints its seed and a coverage table. It exits 0
when no case mismatched. Otherwise it exits 1 and leaves the shrunk cases in `target/difffuzz/findings.jsonl`.

The Lean model of `formal/` can run beside them, so that random programs tie the model, about which theorems are proved,
to the implementations ("The Lean model", below):

```
DIFFFUZZ_MODEL=with tools/difffuzz/run.sh --seed 42 --cases 20000   # all four
DIFFFUZZ_MODEL=only tools/difffuzz/run.sh --seed 42 --cases 20000   # the model and Scala: no cargo or npm
```

## What is compared

Each runner turns a case into one record. A record holds what the vectors pin (`docs/specs/jlvm.md` section 3,
`conformance.md`), and two fields that are just as normative:

| Field | What it is |
|---|---|
| `program` | The canonical CBOR of the program the text parsed to, or the form decoded to: its identity (jlvm.md section 1). It is absent when parsing failed. |
| `outcome` | `jlvm-vectors.cddl`'s `jlvm-outcome`: a value's canonical CBOR, or the whole error as `jlvm-errors.cddl` types it: its kind, its `op` for `Type`, `Arity`, `Arithmetic`, `Domain` and `Crypto`, its typed reason, a `Crypto` error's `cause` whole, and an `OutOfGas` error's `available`, which is the limit (section 3). |
| `gasUsed` | The gas used. Out of gas, this is the whole limit. |

Messages and `OutOfGas.required` are informative, so they are never compared. The summary's tables count, for each
operation at the root, the values, `false`s, its own refusals and other errors; and for each cryptographic operation,
`true`, `false`, other values, and `Crypto` refusals with and without a cause.

A runner that crashes, hangs (no record within 60 s), or writes a line that is not exactly a record is a fault of the
case it was on. Its other cases still run. A record is read strictly: a null, an unknown, repeated or missing field, or a
value in another type or spelling is refused, inside an error as at the top, and so is a record with no newline after
it. A runner that fails once it has answered everything (it exits with a failure, does not exit, or writes more) fails
the run, which names it on a `FAILED` line.

A runner that goes wrong before it is stopped is at fault whatever stopped it, and one that answers every case without
reading them all fails the run.

When `--minutes` runs out, a runner still at work is stopped. The cases it had not answered are then left out of the
coverage tables, but what the other runners answered is judged as ever. Such a case says nothing of that runner, which may
have been slow or hung on it, so each is written to `late.jsonl`, for `--replay`. A run that had no case, or that compared
none with one of its runners, fails. Both pull request jobs keep `late.jsonl` as an artifact, whether they pass or fail, and
the nightly one keeps every file.

For a case derived from another at that case's exact cost, the reference is also checked against its own rule (jlvm.md
section 7). At the cost, the outcome is unchanged. One gas below it, the outcome is `OutOfGas` and the gas used is
the whole limit.

## Runners

| Language | Runner | How it is run |
|---|---|---|
| Scala | `lang/scala/jlvm/src/test/scala/xyz/kd5ujc/jlvm/difffuzz/Runner.scala` (`Evaluate.record`) | in the driver's process, with the pure BN254 engine the vectors use (`Jlvm.reference`; gnark's own `Backend` refusal is in no record, `conformance.md` section 6); `Runner` is the same function as a main reading a file or standard input |
| Rust | `lang/rust/difffuzz` (`dilf4s-difffuzz`), on `dilf4s-jlvm` and `dilf4s-core` only | a child process, release build |
| TypeScript | `lang/ts/packages/jlvm/difffuzz/runner.ts`, on the built packages (not part of the published package) | `node --experimental-strip-types`, two child processes |
| Lean (the model) | `formal/DiffRunner.lean` (`difffuzz`), over `evaluateInputs`, the function the theorems are about | child processes, only with `--lean` |

Every runner reads JSON lines and writes one record line per case, in order. It flushes after each record, so the
driver streams to it. A case line is a `jlvm_v7.json` input case with every text written as the hex of its UTF-8, so
no transport parser reads the program before the JLVM's own parser does:

```
{"name": "...", "program": "<hex of the surface text>" | "form": "<hex of canonical CBOR>", "data": "<hex>",
 "dataCbor": "<hex of canonical CBOR>", "env": [["<hex name>", "<hex text>"], ...],
 "built": [["<hex name>", <built-value>], ...], "gasLimit": 123}
```

A case with `form` gives the evaluation the program's canonical CBOR instead of its text, as a vector row's
`programCbor` does, and one with `dataCbor` the data's (the text is then kept, as the row keeps it, but not read).
A name bound twice, in `env`, in `built` or across them, is no case: the vector format's bindings are one map of names, and
every runner refuses the line. Each binding is read first, in the order the case lists them: a case taken from the vectors lists them in code-point
order of their names, the order `JlvmVectors.run` reads them in. The first that fails is the outcome, with no gas. The
program and the data are then given to one evaluation as they are, which charges and reads them in `jlvm.md` section
7's order: a program or data that does not read is that evaluation's refusal, with the gas its charges took. The
runner records the refusal whole, or the program read and its evaluation.

Records are compared whole, every field of the error included. A `JsonSyntax` or `InvalidNumber` offset counts UTF-16
code units in Scala and TypeScript and UTF-8 bytes in Rust (`docs/specs/conformance.md` section 3). The driver
therefore counts the reference's offset again in each runner's unit, over the text the refusal read
(`Evaluate.measured`), before it compares. The counts agree after ASCII text.

## The Lean model

The model writes the record every runner writes, over `evaluateInputs`, and it is compared as they are: the program's
identity, the value or the whole error, typed reason included, and the gas. It counts a `JsonSyntax` offset in UTF-16
units, as Scala does.

**Known differences.** On three inputs the model refuses for another reason than Scala, Rust and TypeScript
(`docs/guides/parity.md`): `poseidon` of one empty array, a Merkle verifier of more than four arguments, and a trie mode's
width past 32 bits. Each is a case of `KnownDifference`. The driver finds the refused call's evaluated arguments (`Trace`),
works out from them the exact error each side gives, by the specification's rules written out in the driver and never by the
operations' own code, and excuses the case only when both errors are those, whole. It excuses the outcome alone, never the
program or the gas, and the summary counts each. The arguments themselves are found by the reference's own steps, so on
these calls alone a wrong argument could pass. When an implementation or the model changes, take the case out.

**Costly cases.** The model holds values as linked lists and caches no weight, so it runs no case past 2^24 gas, the default
limit. It runs a case with a higher limit at 2^24. If the case ends within that, the higher limit changes nothing, and its
record is compared whole. If it runs out there, it costs more than 2^24 gas under any higher valid limit, up to
2^53 - 1, and the model writes that in place of an outcome and gas:

```
{"name": "...", "program": "<hex>", "overCap": 16777216}
```

The program is then compared, and the gas every other runner reports must be over 2^24, or the case is a mismatch. The
summary counts these cases apart. 31 of the 3,630 vector cases are such. A limit past 2^53 - 1 is no valid one: every runner
refuses it with no gas used, and that record is compared whole.

**Cases it is not given.** `Exclusion` keeps from it a program or data given as over 2^16 bytes of canonical CBOR, which its
decoder takes too long to read, and the summary counts them by source. The rule looks at the case's own bytes, never at what
a runner makes of it. No vector case is that long. Any other case it does not answer in 60 s is a fault, as for every runner.

It answers most cases in under a millisecond, and a pairing in about 200.

## The generator

It is written in Scala, beside the reference. Three reasons:

- It can ask the reference, in process, what a case costs. That is how it places gas limits at the exact cost and one
  below it.
- It takes the closed list of operations from the generated `JlvmOp`, through a total match, so a new operation does
  not compile until the generator covers it.
- It writes findings in the shape that `OpCoverageCases` turns into vector rows.

Case `i` of seed `s` is a pure function of `(s, i)`, through SplitMix64, so a run is reproduced by `--seed s` and one
case by `--seed s --case i`. The sources, by weight in parts of 1,110:

- **grammar** (300): programs rooted at each operation alike, built from its argument lists and kinds
  (`Grammar.sig`). Arguments are nested expressions, reads that hit, miss and partly hit (`a.b.5`, `a.b.c` under an
  array, `a..b`, computed paths of text and of exact segments, integers past 64 bits), and bound names, some of them
  bound to null. Values are placed inline, quoted, in the data or in a host binding, and carry edge values:
  - integers around 2^31, 2^53, 2^63, 2^64, 2^4096 and far beyond (`8e9999`);
  - decimals at the scale and digit limits (`1e-9999`, 10,000 digits), and spellings such as `1E+2`, `-0` and `0.10`;
  - astral characters, combining marks, the `White_Space` set and its look-alikes, and text around the preview's 32
    code points;
  - hex around the byte-string form;
  - empty and nested arrays and maps, with nesting close to the depth bound;
  - repeated member names, refused escapes and lone surrogates, now and then.
- **rules** (100): programs at the naming rules and at an array's ends (`Grammar.ruled`), which the programs above seldom
  reach. `get` of an array of up to five elements takes an index at, inside and past each end, or a wide one, among them
  those that a cut to 32 or 64 bits would bring back inside. Callbacks in callbacks read the data, both elements, both
  indices and the accumulator. Plain paths meet a name in scope (`BindingShadow`) or just miss one. Computed texts
  start with `$`. The aliases `===` and `!==` are called at every argument count.
- **crypto** (140): each cryptographic operation on vector rows' arguments: `signing_v3`, `sigma_v1`, `zk_v3`,
  `vrf_v3` and `poseidon_v1`, the `jlvm_v7` cases' own, and Ethereum signatures for `ecrecover`. They are used as they are (true, or a
  value), with a byte flipped, cut or added anywhere (false, or a refusal), with another row's argument (false), with
  an argument of another kind, or reordered.
- **corpus** (275) and **vector** (50): the `jlvm_v7.json` cases, mutated or not. A mutation swaps an operation for
  another of its arity group, an alias or a removed name, perturbs or respells a literal, drops, duplicates or swaps
  arguments, or changes the data. Cases with built bindings or raised limits are drawn rarely.
- **form** (152): canonical forms, edited at the value level (an unknown operation, a wrong version, a malformed path,
  a spread of a non-variadic operation, an extra or missing key) or at the byte level (a flipped bit, a cut, a
  non-minimal or indefinite head, a tag); random trees in `jlvm.cddl`'s vocabulary; and forms written as bytes around
  the bounds (operations nested around 127 and the CBOR depth of 256, a literal nested past it, more arguments than
  `Program.MaxSize`), some with a node refused for its shape inside, so the order of the refusals is exercised. All
  are read by `decode`.
- **deep** (20) and **text** (60): nesting around the 127-operation bound, and edits of the text itself (whitespace,
  a BOM, cuts, duplicated spans).
- **weight** (10) and **bulk** (3): the result bound (2^24). A host binding of shared copies weighing about 2^23,
  joined with itself, lands a few copies either side of the bound without building anything large. Doubling text,
  bytes, arrays and maps to the bound builds about 2^24 bytes, so it is rare.

A fifth of all cases take a limit at their exact cost or one below it. A few take a small or random limit instead.

## Shrinking

A mismatch is reduced by delta debugging, and each step is checked on every runner:

- **Program:** each node of the program's tree is replaced by one of its children or by something trivial, chunks of
  arrays and members of maps are removed, and long text and numbers are shortened.
- **Inputs:** the data and each binding are reduced the same way, and the gas limit is removed.
- **Text and bytes:** the program text or the form's bytes lose chunks, when the tree cannot be read or reprinting it
  loses the mismatch.

A candidate is kept only when it is strictly smaller and has the same signature, which is every `(language, field)`
pair that differs from the reference. So shrinking never wanders onto another bug. The `shrunk` entry holds the replies that
had the signature: a fault that does not happen again is saved as the case and the replies it was found with. A finding
gets at most `--shrink-budget` candidates (3,000), none once `--minutes` has run out, and at most two cases per signature
are shrunk in a run (`--per-signature`).

Planted bugs show what this finds. Each was found within a few thousand cases, and each shrank to one operation:

| Bug | Signature | Shrunk to |
|---|---|---|
| TypeScript `trim` charging 2 per unit of weight instead of 1 | `ts:gas` | `{"trim": ""}` |
| TypeScript `upper` refusing as `lower` | `ts:outcome` | `{"upper": null}` |
| The same `trim` bug, at a limit one gas past Scala's cost | `ts:outcome` (`ts:available ts:outcome` when `available` was a field of its own) | `{"==": [{"var": ""}, {"trim": "a"}]}`, limit 289 |
| Rust `trim` keeping U+3000 | `rust:outcome` | `{"trim": "\u3000"}` |

## Options

| Option | Meaning |
|---|---|
| `--seed n` | the seed (default: from the clock, printed) |
| `--cases n` | how many cases (default 10,000) |
| `--minutes m` | stop after `m` minutes, whatever the count |
| `--case i` | only case `i` of the seed, printed with every runner's record (with the run's other generator options) |
| `--source name` | only one source: `grammar`, `rules`, `crypto`, `corpus`, `vector`, `deep`, `bulk`, `weight`, `text`, `form` |
| `--replay file` | run the cases of a file: `findings.jsonl` (its `shrunk` rows), `late.jsonl`, JSON lines of case rows, or a file with `cases` |
| `--vectors` | every `jlvm_v7.json` case, each record also checked against its row |
| `--dump file` | write every case, its reference record and message (for inspecting coverage) |
| `--out dir` | where findings, the late cases, the summary and the runners' standard error go (default `target/difffuzz`) |
| `--batch n`, `--ts-workers n`, `--rust-workers n`, `--lean-workers n` | throughput |
| `--shrink-budget n`, `--per-signature n` | shrinking |
| `--rust path\|none`, `--ts path\|none`, `--node path` | the runners |
| `--lean path\|none` | the Lean model's runner (default `none`; `DIFFFUZZ_MODEL` sets it) |

## A finding

1. Decide from `docs/specs/jlvm.md` which implementation is wrong. Scala settles a dispute unless the spec says
   otherwise. A `lean:` signature alone can also mean that the model is wrong, or that all three implementations are.
2. Fix it, then add the shrunk case to `OpCoverageCases`, in a list of its own added to `run`'s cases.
3. Regenerate: `tools/sbt "jlvm/Test/runMain xyz.kd5ujc.jlvm.OpCoverageCases"`, then
   `tools/sbt "jlvm/Test/runMain xyz.kd5ujc.jlvm.JlvmVectorGen"`. All three languages then check the case on every build.
4. If the fix touches the Rust JLVM, the SP1 guest's key moves (`lang/rust/zk/README.md`).

`--replay target/difffuzz/findings.jsonl` reruns the findings. A replay writes what still mismatches to
`replayed-findings.jsonl` beside them, never over the file it reads.

## CI

- **Pull requests** that touch a JLVM, the vectors or the harness run the `difffuzz` job in `.github/workflows/ci.yml`.
  It runs after the Scala, Rust and TypeScript jobs, on what they built: the Scala job's classpath bundle (`bundle.sh`),
  the Rust job's release binary and the TypeScript job's `dist`. The Lean model runs beside them, its runner built in the
  job: every vector case, then up to 60,000 cases of a fixed seed, as many as eight minutes allow.
- **Pull requests** that touch the model or the vectors also run the `difffuzz` job in `.github/workflows/lean.yml`: the
  model against Scala alone, on every vector case, then on up to 20,000 seeded ones, as many as two minutes allow.
- **Nightly**, `.github/workflows/difffuzz-nightly.yml` runs a seed taken from the date for about 45 minutes. It uploads
  the findings and the summary, and fails when anything mismatched. GitHub runs scheduled workflows only from the
  default branch.
