# Gas measurements

`calibrate.sh` measures the standard corpus on Scala and Rust. `dedup.sh` measures one large host-input shape per
process so other maximum-size shapes do not occupy its heap. Run from any directory on a quiet Linux machine with
Java 21, sbt, Cargo, Python and `taskset`. `CPU` selects one permitted CPU (default 0 for `calibrate.sh`, the last
CPU for `job.sh`).

```sh
tools/gas/dedup.sh .gas/short-max short 1864135 permuted 101 3
```

Arguments are output directory, value kind, count, order, rounds and processes per backend. Kinds are `int`,
`short` (eight-digit text), and `prefix` (1024 shared characters plus eight digits). Orders are `ascending`,
`descending`, `permuted` (multiplication by 104729 modulo count; count must be coprime to it), and
`repeated` (the first 32 values repeated in order; `a2` supplies their exact first occurrences).
Largest individual arrays within the canonical weight cap have 16777215 integers, 1864135 short texts or 16241
prefix texts. Host data exposes the same array as `a0` and `a1`; each input array fits the value cap independently.
These are deliberately above the default evaluation gas budget: measurement uses the harness's maximum gas limit.

Parsing and constructing input are outside the timed section. The baseline is one `a0` lookup; intersection also
includes its second lookup. For `repeated` unique, the baseline looks up `a2` instead. Checks assert that `unique`
returns the exact first occurrences and `intersect` returns true. Java uses a fixed 4 GiB heap, pre-touch and Serial GC
(`HEAP` overrides the size, which every output then names). Some maximum shapes exceed that heap: record such a failure
as a capacity limit, never a timing result.

## Raw rounds

Both harnesses print protocol `gross 2`: each occurrence of the anchor, the case and the reference in a round times
its program once and then its baseline twice, and prints all three gross batches (nanoseconds per evaluation), each
with the work deferred past it and the JVM's collections inside it, and then the collections over the whole round
(`gross 1`, read for earlier runs, lacks that count).

The system allocator defers work: glibc keeps freed small blocks in fastbins and consolidates them only when a later
request needs it, so a case that frees millions of small keys left that work to whichever batch next asked for a large
block (a baseline or the anchor), and nets came out negative. The Rust harness therefore settles after every batch,
one 4 KiB allocation that forces the consolidation, and times it on its own; `ratios.py` charges it to the batch that
left the work. The settle cannot stop every allocator effect (glibc can also return memory to the system and take it
back later), so agreement is checked as well. The JVM leaves deferred work to its collector, which runs in whichever
batch triggers it, possibly after the batch that left the garbage; it prints the collections per batch and per round.

Two baselines that disagree by more than 5% of their unit's cost show that a batch carried work not its own, and so
does a collection anywhere but in the case's own program batches, including between batches: the round is rejected
and counted, never used to set a price, and a case with such rounds in more than 5% of any process's rounds is
flagged `baseline` or `collections` and unconverged. Longer batches alone do not fix deferred work, they only dilute
it.

## Analysis

Keep raw TSV rounds, check logs, GC logs and `summary.tsv`. `ratios.py` reports rejected rounds by reason
(migration, probe, baseline, collection), confidence intervals, process spread, settle share and insufficient process
counts. It refuses a file whose cases or rounds differ from those its header declares. A
one-process exploratory result is not a completed calibration. Nonpositive or nonfinite timings, and a nonpositive
cost in an accepted round, fail analysis explicitly: preserve the failed run and investigate its baseline and
measurement conditions before collecting a replacement. Do not drop those rounds to produce a price. Compare sorted,
reversed and permuted inputs, and separately assess duplicate-heavy inputs before setting prices.

## Campaigns on GitHub-hosted runners

`.github/workflows/gas-calibration.yml` runs a campaign when a branch named `calibration/<name>` is pushed, and never
otherwise. `plan.py` expands that branch's `campaign.json` into independent jobs: `measure` groups (backends × kinds ×
counts × orders × operations, `jobs` runner VMs each, `processes` processes of `rounds` rounds, JVM `heap` GiB) and
`capacity` groups (one JVM check per operation and heap). One job builds the bundle (`bundle.sh`: classpath, Rust
harness, exported cases, commit), so every job times the same binaries; each measuring job runs `job.sh` and uploads
its directory (a measuring job fails when its check, every process, its analysis or `campaign.py --confirm` fails; a
capacity job's failed check is its result); the summary job runs `campaign.py` over all of them and the plan, so a job without an artifact is
listed as missing rather than left out. `campaign.py` prices a process only when its job vouches for it: a planned
process that exited 0 after an exact check, with the job's backend, rounds, case and checked charges, the full JVM
configuration for its heap, and protocol `gross 2` (`--gross-1` admits files of the earlier protocol, flagged).

Hosted runners are shared virtual machines of varying CPU models, not a quiet machine. Their results hold only as
ratios to the anchor measured in the same process, interleaved round by round, over many independent jobs.
`job.sh` records each job's CPU model and the time stolen from its pinned CPU, and `campaign.py` reports every shape
per CPU model and for all together: the highest process with its interval, the median process with a bootstrap
interval over processes, spread within and between jobs, rejections and flags. Delete a `calibration/*` branch once
its artifacts are downloaded.
