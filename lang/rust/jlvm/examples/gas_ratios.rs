//! The Rust half of the gas calibration (`lang/scala/benchmarks/.../GasRatios.scala`, `docs/specs/jlvm.md` section 7): the same
//! cases (from `GasRatios export <file>`) and the same rounds, printed in the same raw form for `tools/gas/ratios.py`.
//!
//! A round is `probe, s1, s2, reference, s2, s1, probe`, with `(s1, s2)` either (anchor, case) or (case, anchor) at
//! random: a palindrome, so drift linear across the round cancels in every ratio. Each occurrence of a unit (anchor,
//! case or reference) times its program once and its baseline twice, and prints all three gross batches; `ratios.py`
//! takes the net and requires the two baselines to agree. The probe is a fixed xorshift64 chain, the core's speed
//! during the round. After sizing a case and before its first round, [`CLEAN_BATCHES`] batches of each unit's baseline
//! alone, each row after a probe, are its clean baselines: work that both baselines of an occurrence carry in most
//! rounds cannot move them.
//!
//! The system allocator defers work: glibc keeps freed small blocks in fastbins and consolidates them only when a later
//! request needs it, so a case that frees millions of small keys hands tens of milliseconds to whichever batch next
//! asks for a large block. Every batch is therefore followed by a settle, one large allocation that forces that work,
//! timed on its own and printed: the analysis adds it to the batch that left the work, never to the next one.
//!
//! `cargo run --release -p dilf4s-jlvm --example gas_ratios -- <cases file> [rounds | check] [substrings, |-separated]`

#![allow(
    clippy::arithmetic_side_effects,
    clippy::as_conversions,
    clippy::cast_precision_loss,
    clippy::indexing_slicing,
    clippy::panic,
    clippy::print_stdout,
    clippy::float_arithmetic,
    clippy::many_single_char_names,
    reason = "a benchmark harness: timing arithmetic on measured floats, and it fails by panicking"
)]

extern crate alloc;

use alloc::collections::BTreeMap;
use core::num::ParseIntError;
use std::time::Instant;

use dilf4s_core::{CanonicalError, Preview};
use dilf4s_jlvm::{
    Compiled, Config, CryptoFailure, GasLimit, GasSchedule, Jlvm, JlvmError, Native, Op, Value, parse, parse_value,
};

/// Each batch of a unit takes at least this many nanoseconds (`GasRatios.Target`).
const TARGET: f64 = 2.5e5;
/// Iterations of the probe (`GasRatios.ProbeSteps`).
const PROBE_STEPS: u32 = 1 << 17;
/// The settle's request: past glibc's thread cache (1032 bytes) and its small bins (1024), below its mmap threshold
/// (128 KiB), so the allocator serves it from the large bins, which first consolidates every fastbin.
const SETTLE_BYTES: usize = 4096;
/// The raw format `ratios.py` reads (`GasRatios.Protocol`).
const PROTOCOL: &str = "gross 3";
/// Clean baseline batches of each unit before a case's first round (`GasRatios.CleanBatches`).
const CLEAN_BATCHES: usize = 15;
/// Untimed probes before a case's clean rows, so their probes run at the speed the rounds' do (`GasRatios.ProbeWarmup`).
const PROBE_WARMUP: usize = 1024;

/// How a deduplication case's values are generated (`DedupInputs.Kind`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kind {
    Int,
    Short,
    Prefix,
}

/// The order of a deduplication case's values (`DedupInputs.Order`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Order {
    Ascending,
    Descending,
    Permuted,
    Repeated,
}

/// What a deduplication case's program must evaluate to, from its operation: `unique` the first occurrences (its
/// baseline's value), `intersect` true.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Expectation {
    FirstOccurrences,
    Holds,
}

/// Why a case's input is refused.
#[derive(Debug)]
#[allow(dead_code, reason = "the payloads are read through Debug, when the harness panics with them")]
enum InputError {
    Surface(JlvmError),
    RecipeFields(usize),
    Count(ParseIntError),
    CountRange(usize),
    NonBijective(usize),
    Kind(Preview),
    Order(Preview),
    Canonical(CanonicalError),
}

/// Why a case line is refused.
#[derive(Debug)]
#[allow(dead_code, reason = "the payloads are read through Debug, when the harness panics with them")]
enum CaseError {
    FieldCount(usize),
    Adjust(ParseIntError),
    Program(JlvmError),
    Baseline(JlvmError),
    Data(InputError),
    DedupGroup(Preview),
}

/// Why a run is refused.
#[derive(Debug)]
#[allow(dead_code, reason = "the payloads are read through Debug, when the harness panics with them")]
enum UsageError {
    MissingCases,
    Rounds(ParseIntError),
    ZeroRounds,
    Read(std::io::Error),
    // boxed: a JLVM error holding a typed decode failure is large
    Case(usize, Box<CaseError>),
    MissingUnits,
    UnexpectedDedup(Box<Mismatch>),
    Native(CryptoFailure),
}

/// A deduplication case whose program did not evaluate to its exact expected outcome.
#[derive(Debug)]
#[allow(dead_code, reason = "the payloads are read through Debug, when the harness panics with them")]
struct Mismatch {
    case: String,
    expected: Result<Value, JlvmError>,
    actual: Result<Value, JlvmError>,
}

/// What a run does: check every case's charge and outcome, or measure rounds.
enum Mode {
    Check,
    Measure(usize),
}

struct Case {
    name: String,
    group: String,
    adjust: u64,
    program: Compiled,
    baseline: Compiled,
    data: Value,
    dedup: Option<Expectation>,
}

fn compile(text: &str) -> Result<Compiled, JlvmError> {
    parse(text).and_then(Compiled::new)
}

fn case(line: &str) -> Result<Case, CaseError> {
    let f: Vec<&str> = line.split('\t').collect();
    let [name, group, adjust, program, baseline, data] = f.as_slice() else {
        return Err(CaseError::FieldCount(f.len()));
    };
    let recipe = data.strip_prefix("dedup:");
    let dedup = recipe
        .map(|_| match Op::from_wire(group) {
            Some(Op::Unique) => Ok(Expectation::FirstOccurrences),
            Some(Op::Intersect) => Ok(Expectation::Holds),
            _ => Err(CaseError::DedupGroup(Preview::of(group))),
        })
        .transpose()?;
    Ok(Case {
        name: (*name).to_owned(),
        group: (*group).to_owned(),
        adjust: adjust.parse().map_err(CaseError::Adjust)?,
        program: compile(program).map_err(CaseError::Program)?,
        baseline: compile(baseline).map_err(CaseError::Baseline)?,
        data: recipe
            .map_or_else(|| parse_value(data).map_err(InputError::Surface), dedup_input)
            .map_err(CaseError::Data)?,
        dedup,
    })
}

fn kind(text: &str) -> Result<Kind, InputError> {
    match text {
        "int" => Ok(Kind::Int),
        "short" => Ok(Kind::Short),
        "prefix" => Ok(Kind::Prefix),
        other => Err(InputError::Kind(Preview::of(other))),
    }
}

fn order(text: &str) -> Result<Order, InputError> {
    match text {
        "ascending" => Ok(Order::Ascending),
        "descending" => Ok(Order::Descending),
        "permuted" => Ok(Order::Permuted),
        "repeated" => Ok(Order::Repeated),
        other => Err(InputError::Order(Preview::of(other))),
    }
}

fn index(i: usize, n: usize, order: Order) -> usize {
    match order {
        Order::Ascending => i,
        Order::Descending => n - 1 - i,
        Order::Repeated => i % 32,
        // i < n <= 2^24 and 104729 < 2^17: the product fits a 64-bit host's usize, and the remainder is below n
        Order::Permuted => i * 104_729 % n,
    }
}

/// `kind:count:order` (after `dedup:`), as `DedupInputs.read`: the array as `a0` and `a1`, and for `repeated` its first
/// 32 values as `a2`.
fn dedup_input(recipe: &str) -> Result<Value, InputError> {
    let parts: Vec<_> = recipe.split(':').collect();
    let [kind_text, count, order_text] = parts.as_slice() else { return Err(InputError::RecipeFields(parts.len())) };
    let n: usize = count.parse().map_err(InputError::Count)?;
    if n == 0 || n > (1 << 24) {
        return Err(InputError::CountRange(n));
    }
    if n.is_multiple_of(104_729) {
        return Err(InputError::NonBijective(n));
    }
    let (k, o) = (kind(kind_text)?, order(order_text)?);
    let prefix = if k == Kind::Prefix { "k".repeat(1024) } else { String::new() };
    let values: Vec<Value> = (0..n)
        .map(|i| {
            let v = index(i, n, o);
            if k == Kind::Int { Value::int(v) } else { Value::text(format!("{prefix}{v:08}")) }
        })
        .collect();
    let expected = Value::array(values.iter().take(32).cloned().collect()).map_err(InputError::Canonical)?;
    let array = Value::array(values).map_err(InputError::Canonical)?;
    let fields = [(String::from("a0"), array.clone()), (String::from("a1"), array)]
        .into_iter()
        .chain((o == Order::Repeated).then_some((String::from("a2"), expected)));
    Value::map(fields).map_err(InputError::Canonical)
}

fn xorshift(steps: u32, seed: u64) -> u64 {
    (0..steps).fold(seed, |x, _| {
        let a = x ^ (x << 13);
        let b = a ^ (a >> 7);
        b ^ (b << 17)
    })
}

struct Bench {
    jlvm: Jlvm<Native>,
    env: BTreeMap<String, Value>,
    config: Config,
}

/// A case with its batch sizes: its program timed over `n` evaluations, its baseline over `n_base`.
struct Timed<'c> {
    c: &'c Case,
    n: u64,
    n_base: u64,
}

/// One timed batch: nanoseconds per evaluation, and the settle after it (nanoseconds in all).
#[derive(Clone, Copy)]
struct Batch {
    per_eval: f64,
    settle: f64,
}

/// One occurrence of a unit: its program, then its baseline twice.
struct Occurrence {
    program: Batch,
    baseline1: Batch,
    baseline2: Batch,
}

impl Batch {
    /// `per_eval settle collections`, as `ratios.py` reads it; Rust has no collector, so 0.
    fn columns(self) -> String {
        format!("{:.1}\t{:.1}\t0", self.per_eval, self.settle)
    }
}

impl Occurrence {
    /// The program's columns, then each baseline's.
    fn columns(&self) -> String {
        [self.program, self.baseline1, self.baseline2].map(Batch::columns).join("\t")
    }
}

/// Forces the allocator's deferred consolidation, so it is paid here and timed, not by the next batch.
fn settle() -> f64 {
    let start = Instant::now();
    let block: Vec<u8> = Vec::with_capacity(core::hint::black_box(SETTLE_BYTES));
    core::hint::black_box(&block);
    drop(block);
    start.elapsed().as_nanos() as f64
}

impl Bench {
    fn gas(&self, c: &Case, p: &Compiled) -> u64 {
        self.jlvm.evaluate_compiled(p, &c.data, &self.env, &self.config).gas_used.value()
    }

    fn charged(&self, c: &Case) -> u64 {
        self.gas(c, &c.program) - self.gas(c, &c.baseline) + c.adjust
    }

    /// A batch of `n`, then its settle.
    fn batch(&self, c: &Case, p: &Compiled, n: u64) -> Batch {
        let start = Instant::now();
        let sink = (0..n).fold(0u64, |s, _| s.wrapping_add(self.gas(c, p)));
        let ns = start.elapsed().as_nanos() as f64;
        core::hint::black_box(sink);
        Batch { per_eval: ns / n as f64, settle: settle() }
    }

    fn probe() -> f64 {
        let start = Instant::now();
        core::hint::black_box(xorshift(core::hint::black_box(PROBE_STEPS), 0x9e37_79b9_7f4a_7c15));
        start.elapsed().as_nanos() as f64
    }

    /// The batch size that takes at least `target` nanoseconds, doubling from 1, judged by the fastest of three
    /// batches at each size (`tries`, as `GasRatios.size`): one interrupted batch cannot stop the doubling early. The
    /// warm-up only needs the work done, once per size.
    fn size(&self, c: &Case, p: &Compiled, target: f64, tries: usize) -> u64 {
        let mut n = 1u64;
        while (0..tries).map(|_| self.batch(c, p, n).per_eval).fold(f64::INFINITY, f64::min) * (n as f64) < target
            && n < (1 << 24)
        {
            n *= 2;
        }
        n
    }

    fn timed<'c>(&self, c: &'c Case) -> Timed<'c> {
        Timed { c, n: self.size(c, &c.program, TARGET, 3), n_base: self.size(c, &c.baseline, TARGET, 3) }
    }

    /// A `B` row's columns: the probe, then one clean batch of each unit's baseline alone, anchor, case and reference,
    /// then the row's collections (`GasRatios.clean`): Rust has none, so 0.
    fn clean(&self, units: [&Timed<'_>; 3]) -> String {
        let p = Self::probe();
        let batches = units.map(|t| self.batch(t.c, &t.c.baseline, t.n_base).columns()).join("\t");
        format!("{p:.1}\t{batches}\t0")
    }

    fn occurrence(&self, t: &Timed<'_>) -> Occurrence {
        Occurrence {
            program: self.batch(t.c, &t.c.program, t.n),
            baseline1: self.batch(t.c, &t.c.baseline, t.n_base),
            baseline2: self.batch(t.c, &t.c.baseline, t.n_base),
        }
    }

    /// One round: the probes, then the occurrences anchor1, anchor2, case1, case2, reference, then the round's
    /// collections (`GasRatios.round`): Rust has none, so 0.
    fn round(&self, a: &Timed<'_>, x: &Timed<'_>, r: &Timed<'_>, anchor_first: bool) -> String {
        let (s1, s2) = if anchor_first { (a, x) } else { (x, a) };
        let p1 = Self::probe();
        let u1 = self.occurrence(s1);
        let u2 = self.occurrence(s2);
        let rf = self.occurrence(r);
        let v2 = self.occurrence(s2);
        let v1 = self.occurrence(s1);
        let p2 = Self::probe();
        let (anchor, case) = if anchor_first { ([u1, v1], [u2, v2]) } else { ([u2, v2], [u1, v1]) };
        let units: Vec<String> = anchor.iter().chain(case.iter()).chain([&rf]).map(Occurrence::columns).collect();
        format!("{p1:.1}\t{p2:.1}\t{}\t0", units.join("\t"))
    }
}

fn check(b: &Bench, cases: &[Case]) -> Result<(), UsageError> {
    for c in cases {
        let o = b.jlvm.evaluate_compiled(&c.program, &c.data, &b.env, &b.config);
        if let Some(expectation) = c.dedup {
            let expected = match expectation {
                Expectation::FirstOccurrences => {
                    b.jlvm.evaluate_compiled(&c.baseline, &c.data, &b.env, &b.config).result
                }
                Expectation::Holds => Ok(Value::Bool(true)),
            };
            if o.result != expected {
                return Err(UsageError::UnexpectedDedup(Box::new(Mismatch {
                    case: c.name.clone(),
                    expected,
                    actual: o.result,
                })));
            }
        }
        let result = o.result.as_ref().map_or_else(
            |e| format!("error {}", e.kind()),
            |v| String::from(if *v == Value::Bool(false) { "false" } else { "ok" }),
        );
        println!("{}\t{}\t{result}", c.name, b.charged(c));
    }
    Ok(())
}

fn measure(b: &Bench, cases: &[Case], rounds: usize, filter: &str) -> Result<(), UsageError> {
    let [anchor, reference, rest @ ..] = cases else { return Err(UsageError::MissingUnits) };
    let chosen: Vec<(usize, &Case)> = rest
        .iter()
        .enumerate()
        .map(|(i, c)| (i + 2, c))
        .filter(|(_, c)| filter.split('|').any(|f| c.name.contains(f)))
        .collect();
    println!("# backend Rust; {} cases; {rounds} rounds; probe {PROBE_STEPS} steps", chosen.len());
    println!(
        "# protocol {PROTOCOL}; target {TARGET:.0} ns; {CLEAN_BATCHES} clean baselines per unit after {PROBE_WARMUP} probes before each case's rounds; program, baseline, baseline per occurrence; settle {SETTLE_BYTES}-byte allocation after every batch"
    );
    println!("# anchor {}; reference {}", b.charged(anchor), b.charged(reference));
    for c in [anchor, reference].into_iter().chain(chosen.iter().map(|(_, c)| *c)) {
        b.size(c, &c.program, 5e7, 1);
        b.size(c, &c.baseline, 5e7, 1);
    }
    let a = b.timed(anchor);
    let r = b.timed(reference);
    println!("U\tanchor\t{}\t{}", a.n, a.n_base);
    println!("U\treference\t{}\t{}", r.n, r.n_base);
    let mut state: u64 = 0x2545_f491_4f6c_dd1d;
    for (i, c) in chosen {
        // the charge evaluates the case outside any batch: before sizing, whose batches settle what it leaves
        let charged = b.charged(c);
        let x = b.timed(c);
        println!("C\t{i}\t{}\t{}\t{charged}\t{}\t{}", c.name, c.group, x.n, x.n_base);
        // after the case's sizing, so every unit's baseline runs warm, and before any round it judges
        for _ in 0..PROBE_WARMUP {
            Bench::probe();
        }
        for k in 0..CLEAN_BATCHES {
            println!("B\t{i}\t{k}\t{}", b.clean([&a, &x, &r]));
        }
        for k in 0..rounds {
            state = xorshift(1, state);
            let anchor_first = (state >> 33) & 1 == 1;
            let row = b.round(&a, &x, &r, anchor_first);
            println!("G\t{i}\t{k}\t{}\t{row}", if anchor_first { "AXA" } else { "XAX" });
        }
    }
    Ok(())
}

fn run(args: &[String]) -> Result<(), UsageError> {
    let path = args.get(1).ok_or(UsageError::MissingCases)?;
    let mode = match args.get(2).map(String::as_str) {
        Some("check") => Mode::Check,
        Some(r) => match r.parse().map_err(UsageError::Rounds)? {
            0 => return Err(UsageError::ZeroRounds),
            n => Mode::Measure(n),
        },
        None => Mode::Measure(101),
    };
    let filter = args.get(3).cloned().unwrap_or_default();
    let text = std::fs::read_to_string(path).map_err(UsageError::Read)?;
    let cases: Vec<Case> = text
        .lines()
        .filter(|l| !l.is_empty())
        .enumerate()
        .map(|(i, l)| case(l).map_err(|e| UsageError::Case(i + 1, Box::new(e))))
        .collect::<Result<_, _>>()?;
    let b = Bench {
        jlvm: Jlvm::new(Native::new().map_err(UsageError::Native)?),
        env: BTreeMap::new(),
        config: Config { limit: GasLimit::MAX, schedule: GasSchedule::V1 },
    };
    // what each case is charged, and what its program evaluates to: a case that fails early times no operation
    match mode {
        Mode::Check => check(&b, &cases),
        Mode::Measure(rounds) => measure(&b, &cases, rounds, &filter),
    }
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    if let Err(e) = run(&args) {
        panic!("usage: gas_ratios <cases file> [rounds | check] [substrings]: {e:?}");
    }
}
