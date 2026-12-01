#!/usr/bin/env python3
"""Statistics for the JLVM gas calibration (docs/specs/jlvm.md section 7, "Calibration").

Reads the raw rounds that GasRatios (JVM) and gas_ratios (Rust) print, one file per process, named
`<backend>-<n>.tsv` (backend `jvm` or `rust`), and prints one row per case.

Raw format (protocol `gross 1`): the header declares the cases and rounds, `U` rows give the anchor's and the
reference's batch sizes, `C` rows a case's, and each `G` row one round: its two probes, then the occurrences anchor1,
anchor2, case1, case2 and reference in that order. An occurrence is three gross batches, its program and then its
baseline twice, each as nanoseconds per evaluation, the settle after it (nanoseconds in all: the allocator's deferred
work, which the Rust harness forces and times after every batch; the JVM has none and prints 0) and the collections
that ran inside it (the JVM's; Rust 0). Every declared case must have exactly its declared rounds, numbered in order.

- an occurrence's cost per evaluation is program + settle / n less the mean of its baselines, each + settle / n_base:
  deferred work is charged to the batch that left it, never to the next one;
- a round is rejected when its two probes differ by more than 10% (the thread migrated or the clock moved inside it);
- rounds are clustered by probe time into two clusters (performance and efficiency cores), when the clusters' centres
  differ by more than 10%; within each cluster, rounds whose probe is more than 3 MADs from its median are rejected;
- a round is rejected when, in any of its occurrences, the two baselines differ by more than 5% of that unit's median
  program time in the process, over the rounds its probes keep (a batch carried work that is not its own; program
  time, unlike a net, cannot be moved by the baselines it judges), and when a collection ran anywhere but in the case's
  own program batches (the serial collector runs in whichever batch triggers it, after the batch that left the
  garbage). Both are checked in every round, whatever its probes: a case where either happens in more than 5% of any
  process's rounds is flagged `baseline` or `collections` and unconverged;
- each rejected round is counted once, under its first reason in the order migration, probe, baseline, collection;
- the case's ratio to the anchor in a round is mean(case) / mean(anchor) over the palindrome, and the same against
  the reference (sha256 of 1024 bytes); a nonpositive or nonfinite cost or ratio in an accepted round fails the
  analysis;
- rounds rejected by their probes alone (baselines agreeing, no foreign collection) are kept aside: when at least 3 of
  them agree (within 5%) above the accepted ratio, they are a minority mode (a slower core too rare to cluster), and
  the case is priced from the highest such group and left unconverged. A round whose own timings are suspect never
  sets a price;
- per process and cluster, the median ratio and a bootstrap 95% interval of it; the case's ratio in a process is the
  HIGHER of its clusters', so no op is priced from the faster core type alone. A cluster of fewer than 15 rounds
  still counts towards that, but has no interval, which leaves the case unconverged;
- across processes, the HIGHEST (a process's heap and code layout moves allocation-heavy operations by up to tens of
  percent, and a node runs in whichever layout it gets), the second-highest, how many processes lie within 5% of the
  highest, and the spread (max - min) / median. The JVM runs in one configuration (GasRatios.Reference), which every
  JVM file must name alike, and which the table names; every file must name the same protocol;
- the cross-check: median(case/reference) x median(reference/anchor) against median(case/anchor).

A case is converged when its interval half-width is at most 5% (the widest over processes) and the cross-check agrees
within 5%; processes that disagree by more than 5% are flagged `spread`, and priced from the highest. A case with no
accepted round in a process is flagged `no-accepted` there; a case no backend prices is `unpriced`, never compared
with its charge. Both backends must name each case alike. Gas is ratio x the anchor's own charge; the schedule's
charge is beside it.

usage: ratios.py <dir with jvm-*.tsv and rust-*.tsv> [regex] | ratios.py --selftest
"""
import enum
import glob
import math
import random
import re
import statistics
import sys
from collections import defaultdict
from dataclasses import dataclass, field

class Protocol(enum.Enum):
    """The raw format: gross 1 lacks the round's own collection count, so collections between batches are unknown."""
    GROSS_1 = 'gross 1'
    GROSS_2 = 'gross 2'


PROTOCOL = Protocol.GROSS_2
MIN_ROUNDS = 15
MIGRATION = 0.10
BASELINE = 0.05
SHARE = 0.05
OCCURRENCES = ('anchor1', 'anchor2', 'case1', 'case2', 'reference')
BATCHES = ('program', 'baseline1', 'baseline2')
G_FIELDS = {Protocol.GROSS_1: 4 + 2 + len(OCCURRENCES) * len(BATCHES) * 3,
            Protocol.GROSS_2: 4 + 2 + len(OCCURRENCES) * len(BATCHES) * 3 + 1}


class Unit(enum.Enum):
    ANCHOR = 'anchor'
    CASE = 'case'
    REFERENCE = 'reference'


class Rejection(enum.Enum):
    """Why a round is not accepted, in precedence order: each round is counted once, under its first reason."""
    MIGRATION = 'migration'
    PROBE = 'probe'
    BASELINE = 'baseline'
    COLLECTION = 'collection'


class Cluster(enum.Enum):
    FAST = 'fast'
    SLOW = 'slow'
    REJECTED = 'rejected'  # a coherent mode among rounds rejected by their probes alone


class Flag(enum.Enum):
    PROCESSES = 'procs'
    UNCONVERGED = 'unconverged'
    SPREAD = 'spread'
    BASELINE = 'baseline'
    COLLECTIONS = 'collections'
    NO_ACCEPTED = 'no-accepted'


class Engine(enum.Enum):
    """The backend a raw file names in its `# backend` header."""
    JVM = 'JVM'
    RUST = 'Rust'


class Order(enum.Enum):
    """A round's order: anchor first (AXA) or case first (XAX)."""
    ANCHOR_FIRST = 'AXA'
    CASE_FIRST = 'XAX'


class Declaration(enum.Enum):
    """A raw row or header that may appear once per file."""
    CASE = 'case'
    UNIT = 'unit'
    CONFIGURATION = 'configuration'
    PROTOCOL = 'protocol'
    BACKEND = 'backend'
    ANCHOR = 'anchor'


class AnalysisError(Exception):
    """A raw file the analysis refuses: it is preserved and investigated, never dropped to produce a price."""


@dataclass
class InvalidTiming(AnalysisError):
    path: str
    line: int
    columns: tuple


@dataclass
class MalformedRow(AnalysisError):
    path: str
    line: int
    fields: int


@dataclass
class MalformedHeader(AnalysisError):
    """A header line that does not parse, or (line 0) a required header that is missing."""
    path: str
    line: int


@dataclass
class Duplicate(AnalysisError):
    path: str
    line: int
    declaration: Declaration


@dataclass
class UnknownProtocol(AnalysisError):
    path: str
    protocol: object  # the first 32 characters of the protocol named, or None


@dataclass
class MissingUnit(AnalysisError):
    path: str
    unit: Unit


@dataclass
class UnknownCase(AnalysisError):
    path: str
    line: int
    index: str


@dataclass
class CaseCoverage(AnalysisError):
    """The header declares `declared` cases; the file has `found` C rows."""
    path: str
    declared: int
    found: int


@dataclass
class RoundCoverage(AnalysisError):
    """A case's G rows are not exactly rounds 0 .. declared - 1 in order: `unexpected` is the first round id out of
    place (its first 32 characters), or None when rounds are missing at the end."""
    path: str
    index: str
    declared: int
    found: int
    unexpected: object


@dataclass
class NonpositiveCost(AnalysisError):
    path: str
    line: int
    occurrences: tuple


@dataclass
class NonfiniteCost(AnalysisError):
    """Finite gross timings whose costs or ratios overflow."""
    path: str
    line: int


@dataclass
class MixedConfigurations(AnalysisError):
    configurations: frozenset


@dataclass
class MixedProtocols(AnalysisError):
    protocols: frozenset


@dataclass
class EngineMismatch(AnalysisError):
    """A raw file whose header names another backend than its file name."""
    path: str
    engine: Engine


@dataclass
class CaseSets(AnalysisError):
    """Process files, or backends, that measured different sets of case indices."""
    sets: frozenset


@dataclass
class MixedCases(AnalysisError):
    """Processes that name one case index differently (name, group, charge) or charge their anchors differently."""
    index: int
    cases: frozenset


@dataclass(frozen=True)
class Batch:
    per_eval: float
    settle: float
    collections: int


@dataclass(frozen=True)
class Occurrence:
    program: Batch
    baseline1: Batch
    baseline2: Batch

    def costs(self, n, n_base):
        """(net per evaluation, first baseline, second baseline, the program's settle per evaluation)."""
        b1 = self.baseline1.per_eval + self.baseline1.settle / n_base
        b2 = self.baseline2.per_eval + self.baseline2.settle / n_base
        settle = self.program.settle / n
        return self.program.per_eval + settle - (b1 + b2) / 2, b1, b2, settle

    def batches(self):
        return self.program, self.baseline1, self.baseline2


@dataclass(frozen=True)
class Round:
    line: int
    probe1: float
    probe2: float
    occurrences: tuple  # Occurrence per OCCURRENCES
    total: object  # collections over the whole round (protocol gross 2), or None

    def in_batches(self):
        return sum(b.collections for o in self.occurrences for b in o.batches())

    def foreign_collections(self):
        """Collections anywhere but in the case's own program batches, including between batches when known."""
        between = 0 if self.total is None else self.total - self.in_batches()
        return between + sum(b.collections for k, o in enumerate(self.occurrences) for j, b in enumerate(o.batches())
                             if not (k in (2, 3) and j == 0))

    def collections(self):
        """Collections in the anchor's, the case's and the reference's batches."""
        return tuple(sum(b.collections for k in ks for b in self.occurrences[k].batches()) for ks in ((0, 1), (2, 3), (4,)))


@dataclass
class Raw:
    path: str
    engine: Engine
    protocol: Protocol
    anchor: int  # the anchor's charge
    reference: int  # the reference's charge
    configuration: object  # the JVM configuration named, or None
    rounds_declared: int
    sizes: dict  # Unit -> (n, n_base)
    meta: dict = field(default_factory=dict)  # case index -> dict(name, group, charged, n, n_base)
    rounds: dict = field(default_factory=lambda: defaultdict(list))  # case index -> [Round]


def median(xs):
    return statistics.median(xs)


def mad(xs):
    m = median(xs)
    return median([abs(x - m) for x in xs])


def bootstrap_ci(xs, n=400, seed=1):
    rnd = random.Random(seed)
    k = len(xs)
    meds = sorted(median([xs[rnd.randrange(k)] for _ in range(k)]) for _ in range(n))
    return meds[int(0.025 * n)], meds[int(0.975 * n) - 1]


def highest_mode(xs, band=1.05, support=3):
    """The median of the highest group of at least `support` values within a factor `band` of one another, or None."""
    s = sorted(xs, reverse=True)
    for i, top in enumerate(s):
        group = [x for x in s[i:] if x * band >= top]
        if len(group) >= support:
            return median(group)
    return None


def two_means(xs):
    """1-D k-means with k = 2 on log probe times: the split point, or None for one cluster."""
    s = sorted(xs)
    lo, hi = s[len(s) // 10], s[(9 * len(s)) // 10]
    if hi <= lo * 1.10:
        return None
    for _ in range(50):
        cut = (lo + hi) / 2
        a = [x for x in s if x <= cut]
        b = [x for x in s if x > cut]
        if not a or not b:
            return None
        nlo, nhi = statistics.fmean(a), statistics.fmean(b)
        if (nlo, nhi) == (lo, hi):
            break
        lo, hi = nlo, nhi
    return (lo + hi) / 2 if hi > lo * 1.10 else None


def number(path, line, column, text):
    """A decimal of at most 32 characters (no exponent or name: `inf` and `nan` are refused as values, below)."""
    if len(text) > 32:
        raise InvalidTiming(path, line, (column,))
    try:
        return float(text)
    except ValueError as error:
        raise InvalidTiming(path, line, (column,)) from error


def integer(path, line, fields, text, low=1):
    """A whole number (ASCII digits) of at least `low`, or a refusal of its row."""
    if not re.fullmatch(r'-?[0-9]{1,19}', text) or int(text) < low:
        raise MalformedRow(path, line, fields)
    return int(text)


def parse_round(path, line_number, f, protocol):
    if len(f) != G_FIELDS[protocol] or f[3] not in {o.value for o in Order}:
        raise MalformedRow(path, line_number, len(f))
    values = f[4:]
    invalid = []
    p1, p2 = number(path, line_number, 'probe1', values[0]), number(path, line_number, 'probe2', values[1])
    for name, v in (('probe1', p1), ('probe2', p2)):
        if not math.isfinite(v) or v <= 0:
            invalid.append(name)
    occurrences = []
    for i, occurrence in enumerate(OCCURRENCES):
        batches = []
        for j, batch in enumerate(BATCHES):
            k = 2 + 9 * i + 3 * j
            name = f'{occurrence}.{batch}'
            per_eval = number(path, line_number, name, values[k])
            settle = number(path, line_number, f'{name}.settle', values[k + 1])
            collections = int(values[k + 2]) if re.fullmatch(r'[0-9]{1,9}', values[k + 2]) else -1
            if not math.isfinite(per_eval) or per_eval <= 0:
                invalid.append(name)
            if not math.isfinite(settle) or settle < 0:
                invalid.append(f'{name}.settle')
            if collections < 0:
                invalid.append(f'{name}.collections')
            batches.append(Batch(per_eval, settle, collections))
        occurrences.append(Occurrence(*batches))
    total = None
    if protocol == Protocol.GROSS_2:
        total = int(values[-1]) if re.fullmatch(r'[0-9]{1,9}', values[-1]) else -1
        if total < sum(b.collections for o in occurrences for b in o.batches()):
            invalid.append('round.collections')
    if invalid:
        raise InvalidTiming(path, line_number, tuple(invalid))
    return Round(line_number, p1, p2, tuple(occurrences), total)


def load(path):
    protocol, anchor, reference, configuration, declared, engine, sizes, meta = None, None, None, None, None, None, {}, {}
    rounds = defaultdict(list)
    for line_number, line in enumerate(open(path), start=1):
        text = line.rstrip('\n')
        f = text.split('\t')
        if text.startswith('# backend '):
            m = re.match(r'# backend (JVM|Rust)\b[^;]*; ([0-9]{1,9}) cases; ([0-9]{1,9}) rounds;', text)
            if not m:
                raise MalformedHeader(path, line_number)
            if declared is not None:
                raise Duplicate(path, line_number, Declaration.BACKEND)
            engine, declared = Engine(m.group(1)), (int(m.group(2)), int(m.group(3)))
        elif text.startswith('# configuration '):
            if configuration is not None:
                raise Duplicate(path, line_number, Declaration.CONFIGURATION)
            configuration = text[len('# configuration '):].strip()
        elif text.startswith('# protocol '):
            if protocol is not None:
                raise Duplicate(path, line_number, Declaration.PROTOCOL)
            named = text[len('# protocol '):].split(';')[0].strip()
            if named not in {p.value for p in Protocol}:
                raise UnknownProtocol(path, named[:32])
            protocol = Protocol(named)
        elif text.startswith('# anchor'):
            m = re.fullmatch(r'# anchor ([0-9]{1,19}); reference ([0-9]{1,19})', text)
            if not m or int(m.group(1)) < 1 or int(m.group(2)) < 1:
                raise MalformedHeader(path, line_number)
            if anchor is not None:
                raise Duplicate(path, line_number, Declaration.ANCHOR)
            anchor, reference = int(m.group(1)), int(m.group(2))
        elif text.startswith('#'):
            continue
        elif protocol is None:
            raise UnknownProtocol(path, None)
        elif f[0] == 'U':
            if len(f) != 4 or f[1] not in ('anchor', 'reference'):
                raise MalformedRow(path, line_number, len(f))
            if Unit(f[1]) in sizes:
                raise Duplicate(path, line_number, Declaration.UNIT)
            sizes[Unit(f[1])] = (integer(path, line_number, len(f), f[2]), integer(path, line_number, len(f), f[3]))
        elif f[0] == 'C':
            if len(f) != 7 or not re.fullmatch(r'[0-9]{1,9}', f[1]):
                raise MalformedRow(path, line_number, len(f))
            if f[1] in meta:
                raise Duplicate(path, line_number, Declaration.CASE)
            meta[f[1]] = dict(name=f[2], group=f[3], charged=integer(path, line_number, len(f), f[4], low=-2**63),
                              n=integer(path, line_number, len(f), f[5]), n_base=integer(path, line_number, len(f), f[6]))
        elif f[0] == 'G':
            if len(f) < 3:
                raise MalformedRow(path, line_number, len(f))
            if f[1] not in meta:
                raise UnknownCase(path, line_number, f[1][:32])
            if declared is None:
                raise MalformedHeader(path, 0)
            n = len(rounds[f[1]])
            if f[2] != str(n) or n >= declared[1]:
                raise RoundCoverage(path, f[1], declared[1], n, f[2][:32])
            rounds[f[1]].append(parse_round(path, line_number, f, protocol))
        else:
            raise MalformedRow(path, line_number, len(f))
    if protocol is None:
        raise UnknownProtocol(path, None)
    if declared is None or anchor is None:
        raise MalformedHeader(path, 0)
    if len(meta) != declared[0]:
        raise CaseCoverage(path, declared[0], len(meta))
    for idx in meta:
        if len(rounds[idx]) != declared[1] or declared[1] < 1:
            raise RoundCoverage(path, idx, declared[1], len(rounds[idx]), None)
    for unit in (Unit.ANCHOR, Unit.REFERENCE):
        if unit not in sizes and meta:
            raise MissingUnit(path, unit)
    return Raw(path, engine, protocol, anchor, reference, configuration, declared[1], sizes, meta, rounds)


def configuration(path):
    """The configuration a JVM process names in its header, or None."""
    for line in open(path):
        if line.startswith('# configuration '):
            return line[len('# configuration '):].strip()
        if not line.startswith('#'):
            return None
    return None


def configurations(paths):
    """The one configuration every JVM file names, refusing mixed or unnamed ones."""
    configs = {configuration(p) for p in paths}
    if len(configs) != 1 or None in configs:
        raise MixedConfigurations(frozenset(configs))
    return next(iter(configs))


def unpriced(raw, idx, rejected, baseline, foreign, flags):
    rs = raw.rounds[idx]
    return dict(meta=raw.meta[idx], rejected=rejected, rounds_total=len(rs), collections=(0, 0, 0),
                baseline_share=baseline / len(rs) if rs else 0.0, collection_share=foreign / len(rs) if rs else 0.0,
                ratio=None, top_half=float('inf'), half=float('inf'), cross=float('inf'), clusters={}, rounds={}, accepted=0,
                x_ns=float('nan'), a_ns=float('nan'), settle=float('nan'), flags=flags)


def process(path):
    """Per case: its ratio and diagnostics in this process (ratio None when it has no price here)."""
    raw = load(path)
    an, anb = raw.sizes.get(Unit.ANCHOR, (1, 1))
    rn, rnb = raw.sizes.get(Unit.REFERENCE, (1, 1))

    def sized(idx):
        m = raw.meta[idx]
        return ((an, anb), (an, anb), (m['n'], m['n_base']), (m['n'], m['n_base']), (rn, rnb))

    costs = {idx: [[o.costs(*s) for o, s in zip(r.occurrences, sized(idx))] for r in rs] for idx, rs in raw.rounds.items()}
    for idx, rs in raw.rounds.items():
        for r, c in zip(rs, costs[idx]):
            if not all(math.isfinite(v) for x in c for v in x):
                raise NonfiniteCost(path, r.line)

    def clean(r, k, sizes):
        """The occurrence's cost against its lower baseline: work a batch did not own only ever adds time, so the
        suspect baseline cannot inflate it."""
        net, b1, b2, _ = r.occurrences[k].costs(*sizes)
        return net + (b1 + b2) / 2 - min(b1, b2)

    probes = [(r.probe1 + r.probe2) / 2 for rs in raw.rounds.values() for r in rs
              if abs(r.probe1 - r.probe2) <= MIGRATION * (r.probe1 + r.probe2) / 2]
    cut = two_means(probes) if len(probes) > 2 * MIN_ROUNDS else None
    clusters = {}
    for name, sel in ((Cluster.FAST, lambda p: cut is None or p <= cut), (Cluster.SLOW, lambda p: cut is not None and p > cut)):
        ps = [p for p in probes if sel(p)]
        if ps:
            clusters[name] = (sel, median(ps), mad(ps))

    def by_probe(r):
        """(the round's rejection by its probes, or None, and its cluster)."""
        p = (r.probe1 + r.probe2) / 2
        if abs(r.probe1 - r.probe2) > MIGRATION * p:
            return Rejection.MIGRATION, None
        placed = [(name, m, d) for name, (sel, m, d) in clusters.items() if sel(p)]
        if not placed or abs(p - placed[0][1]) > 3 * 1.4826 * max(placed[0][2], 1e-9):
            return Rejection.PROBE, None
        return None, placed[0][0]

    probed = {idx: [by_probe(r) for r in rs] for idx, rs in raw.rounds.items()}
    # each unit's median program time over the rounds its probes accept: the scale its baselines must agree within,
    # which no round its probes reject can move (nor the baselines it judges, as a net could be moved)
    accepted = [r for idx, rs in raw.rounds.items() for r, (why, _) in zip(rs, probed[idx]) if why is None] or \
               [r for rs in raw.rounds.values() for r in rs]
    anchor_scale = median([clean(r, k, (an, anb)) for r in accepted for k in (0, 1)]) if accepted else 1.0
    reference_scale = median([clean(r, 4, (rn, rnb)) for r in accepted]) if accepted else 1.0

    def lower(r, k, sizes):
        _, b1, b2, _ = r.occurrences[k].costs(*sizes)
        return min(b1, b2)

    # each unit's usual baseline, so that both baselines carrying the same extra work are caught as well
    anchor_level = median([lower(r, k, (an, anb)) for r in accepted for k in (0, 1)]) if accepted else 0.0
    reference_level = median([lower(r, 4, (rn, rnb)) for r in accepted]) if accepted else 0.0
    out = {}
    for idx in raw.meta:
        rs = raw.rounds.get(idx, [])
        rejected = {reason: 0 for reason in Rejection}
        size = (raw.meta[idx]['n'], raw.meta[idx]['n_base'])
        eligible = [r for r, (why, _) in zip(rs, probed[idx]) if why is None] or rs
        case_scale = median([clean(r, k, size) for r in eligible for k in (2, 3)]) if eligible else 1.0
        case_level = median([lower(r, k, size) for r in eligible for k in (2, 3)]) if eligible else 0.0
        scales = (anchor_scale, anchor_scale, case_scale, case_scale, reference_scale)
        levels = (anchor_level, anchor_level, case_level, case_level, reference_level)
        by = defaultdict(list)
        outliers = []  # ratios of rounds rejected by their probes alone: a stable minority mode must not vanish with them
        collections = [0, 0, 0]  # anchor, case, reference batches of accepted rounds
        baseline_disagreements = foreign_collections = 0
        for r, c, (reason, cluster) in zip(rs, costs[idx], probed[idx]):
            nets = [x[0] for x in c]
            # a disagreement may move the net by at most 5% of the unit's clean cost, and of this occurrence's own (a cost
            # not above zero has no room)
            # and both may exceed the unit's usual baseline by no more than that
            disagree = any(max(abs(b1 - b2), min(b1, b2) - level) > BASELINE * max(min(s, net + (b1 + b2) / 2 - min(b1, b2)), 0.0)
                           for (net, b1, b2, _), s, level in zip(c, scales, levels))
            foreign = r.foreign_collections() > 0
            baseline_disagreements += disagree
            foreign_collections += foreign
            if reason is None and disagree:
                reason = Rejection.BASELINE
            if reason is None and foreign:
                reason = Rejection.COLLECTION
            a, x, ref = (nets[0] + nets[1]) / 2, (nets[2] + nets[3]) / 2, nets[4]
            if reason is not None:
                rejected[reason] += 1
                # only a round rejected by its probe alone, with every cost positive, may join a slower mode
                if reason == Rejection.PROBE and not disagree and not foreign and all(v > 0 for v in nets) and \
                        math.isfinite(x / a) and x / a > 0 and math.isfinite(x / a * raw.anchor):
                    outliers.append(x / a)
                continue
            nonpositive = tuple(name for name, v in zip(OCCURRENCES, nets) if v <= 0)
            if nonpositive:
                raise NonpositiveCost(path, r.line, nonpositive)
            settle = (c[2][3] + c[3][3]) / 2
            sample = (x / a, x / ref, ref / a, x, a, settle / x)
            if not all(math.isfinite(v) for v in sample) or not all(v > 0 for v in sample[:5]) or \
                    not math.isfinite(sample[0] * raw.anchor):
                raise NonfiniteCost(path, r.line)
            by[cluster].append(sample)
            collections = [t + u for t, u in zip(collections, r.collections())]
        per = {}
        for name, v in by.items():
            # a cluster with too few rounds still counts towards the highest ratio, but leaves the case unconverged
            ratios = [t[0] for t in v]
            m = median(ratios)
            lo, hi = bootstrap_ci(ratios) if len(v) >= MIN_ROUNDS else (float('-inf'), float('inf'))
            cross = median([t[1] for t in v]) * median([t[2] for t in v])
            # the farther endpoint: an asymmetric interval converges only when both its sides are within the bound
            per[name] = dict(ratio=m, half=max(hi - m, m - lo) / abs(m), cross=abs(cross - m) / abs(m), n=len(v),
                             x_ns=median([t[3] for t in v]), a_ns=median([t[4] for t in v]),
                             settle=median([t[5] for t in v]))
        if not per:
            out[idx] = unpriced(raw, idx, rejected, baseline_disagreements, foreign_collections, [])
            continue
        # rejected rounds that agree with one another and sit above the accepted ratio are a mode of their own: the
        # case is priced from them and left unconverged; the highest coherent group, so cheaper ones cannot mask it
        mode = highest_mode(outliers)
        if mode is not None and mode > 1.05 * max(c['ratio'] for c in per.values()):
            per[Cluster.REJECTED] = dict(ratio=mode, half=float('inf'), cross=0.0, n=len(outliers),
                                         x_ns=float('nan'), a_ns=float('nan'), settle=float('nan'))
        top = max(per.values(), key=lambda c: c['ratio'])
        accepted = [c for k, c in per.items() if k != Cluster.REJECTED]
        # the widest interval and cross-check of any cluster: an undersampled cluster makes the whole case unconverged
        out[idx] = dict(meta=raw.meta[idx], rejected=rejected, rounds_total=len(rs), collections=tuple(collections),
                        baseline_share=baseline_disagreements / len(rs), collection_share=foreign_collections / len(rs),
                        ratio=top['ratio'], top_half=top['half'], half=max(c['half'] for c in per.values()),
                        cross=max(c['cross'] for c in per.values()),
                        clusters={k: v['ratio'] for k, v in per.items()}, rounds={k: v['n'] for k, v in per.items()},
                        accepted=sum(c['n'] for c in accepted), x_ns=top['x_ns'], a_ns=top['a_ns'],
                        settle=max(c['settle'] for c in accepted), flags=[])
    return raw.anchor, out, raw.protocol


def backend(paths):
    """Per case, the processes' results combined: the highest ratio, spread, flags."""
    runs = [process(p) for p in paths]
    protocols = {r[2] for r in runs}
    if len(protocols) != 1:
        raise MixedProtocols(frozenset(protocols))
    if len({r[0] for r in runs}) != 1:
        raise MixedCases(0, frozenset(('anchor', r[0]) for r in runs))
    if len({frozenset(r[1]) for r in runs}) != 1:
        raise CaseSets(frozenset(frozenset(r[1]) for r in runs))
    results = {}
    for idx in sorted(runs[0][1], key=int):
        per = [r[1][idx] for r in runs if idx in r[1]]
        identities = {(p['meta']['name'], p['meta']['group'], p['meta']['charged']) for p in per}
        if len(identities) != 1:
            raise MixedCases(int(idx), frozenset(identities))
        priced = [p for p in per if p['ratio'] is not None]
        flags = []
        if len(priced) < 3:
            flags.append(Flag.PROCESSES)
        if len(priced) < len(per):
            flags.append(Flag.NO_ACCEPTED)
        if any(p['baseline_share'] > SHARE for p in per):
            flags.append(Flag.BASELINE)
        if any(p['collection_share'] > SHARE for p in per):
            flags.append(Flag.COLLECTIONS)
        rejected = {reason: sum(p['rejected'][reason] for p in per) for reason in Rejection}
        collections = tuple(sum(p['collections'][k] for p in per) for k in range(3))
        common = dict(meta=per[0]['meta'], procs=len(per), priced=len(priced), rejected=rejected, collections=collections,
                      accepted=sum(p['accepted'] for p in per))
        if not priced:
            results[idx] = dict(common, ratio=None, flags=flags)
            continue
        ratios = [p['ratio'] for p in priced]
        m = median(ratios)
        top = max(priced, key=lambda p: p['ratio'])
        half = max(p['half'] for p in per)
        cross = max(p['cross'] for p in priced)
        spread = (max(ratios) - min(ratios)) / abs(m) if len(ratios) > 1 else None
        if half > 0.05 or cross > 0.05 or {Flag.BASELINE, Flag.COLLECTIONS, Flag.NO_ACCEPTED} & set(flags):
            flags.append(Flag.UNCONVERGED)
        if spread is not None and spread > 0.05:
            flags.append(Flag.SPREAD)
        results[idx] = dict(common, ratio=max(ratios), second=sorted(ratios)[-2] if len(ratios) > 1 else max(ratios),
                            near=sum(1 for x in ratios if x >= 0.95 * max(ratios)), spread=spread, half=half,
                            top_half=top['top_half'], cross=cross, clusters=top['clusters'], rounds=top['rounds'],
                            ratios=ratios, settle=top['settle'], x_us=median([p['x_ns'] for p in priced]) / 1000,
                            a_us=median([p['a_ns'] for p in priced]) / 1000, flags=flags)
    return runs[0][0], results, runs[0][2]


def analyse(d):
    results = defaultdict(dict)
    anchors, configs, protocols = {}, {}, set()
    for be in ('jvm', 'rust'):
        paths = sorted(glob.glob(f'{d}/{be}-*.tsv'))
        if not paths:
            continue
        for p in paths:
            engine = load(p).engine
            if engine != {'jvm': Engine.JVM, 'rust': Engine.RUST}[be]:
                raise EngineMismatch(p, engine)
        if be == 'jvm':
            configs[be] = configurations(paths)
        anchors[be], per_case, protocol = backend(paths)
        protocols.add(protocol)
        for idx, r in per_case.items():
            results[idx][be] = r
    if len(protocols) > 1:
        raise MixedProtocols(frozenset(protocols))
    if len(anchors) > 1 and len({frozenset(i for i, e in results.items() if be in e) for be in anchors}) != 1:
        raise CaseSets(frozenset(frozenset(i for i, e in results.items() if be in e) for be in anchors))
    for idx, e in results.items():
        identities = {(r['meta']['name'], r['meta']['group'], r['meta']['charged']) for r in e.values()}
        if len(identities) != 1:
            raise MixedCases(int(idx), frozenset(identities))
    return anchors, configs, results


def main(d, filt=''):
    anchors, configs, results = analyse(d)
    cols = ['name', 'group', 'charged']
    for be in ('jvm', 'rust'):
        cols += [f'{be}_gas', f'{be}_ci%', f'{be}_agree%', f'{be}_cross%', f'{be}_clusters', f'{be}_rej/acc', f'{be}_us',
                 f'{be}_2nd', f'{be}_near', f'{be}_rej_m/p/b/c', f'{be}_settle%', f'{be}_gc_a/x/r']
    cols += ['worst', 'worst/charged', 'flags']
    print('# anchors ' + ', '.join(f'{k} {v}' for k, v in anchors.items()))
    for be, config in configs.items():
        print(f'# configuration {be} {config}')
    print('\t'.join(cols))
    for idx in sorted(results, key=int):
        e = results[idx]
        meta = next(iter(e.values()))['meta']
        if filt and not re.search(filt, meta['name']):
            continue
        row = [meta['name'], meta['group'], str(meta['charged'])]
        worst, flags = None, []
        for be in ('jvm', 'rust'):
            x = e.get(be)
            if not x:
                row += ['-'] * 12
                continue
            flags += [f'{be}:{f.value}' + (f'={x["priced"]}' if f == Flag.PROCESSES else '') for f in x['flags']]
            rej = '/'.join(str(x['rejected'][r]) for r in Rejection)
            gc = '/'.join(str(c) for c in x['collections'])
            if x['ratio'] is None:
                row += ['-'] * 5 + [f"{sum(x['rejected'].values())}/{x['accepted']}"] + ['-'] * 2 + \
                       [f"0/{x['procs']}", rej, '-', gc]
                continue
            g = x['ratio'] * anchors[be]
            worst = g if worst is None else max(worst, g)
            cl = '/'.join(f"{k.value}:{v * anchors[be]:.0f}({x['rounds'][k]})" for k, v in sorted(x['clusters'].items(), key=lambda kv: kv[0].value))
            row += [f'{g:.0f}', f"{100 * x['half']:.1f}", '-' if x['spread'] is None else f"{100 * x['spread']:.1f}",
                    f"{100 * x['cross']:.1f}", cl,
                    f"{sum(x['rejected'].values())}/{x['accepted']}", f"{x['x_us']:.3f}",
                    f"{x['second'] * anchors[be]:.0f}", f"{x['near']}/{x['procs']}", rej, f"{100 * x['settle']:.1f}", gc]
        c = meta['charged']
        if worst is None:
            row += ['-', '-']
            flags.append('unpriced')
        else:
            r = worst / c if c > 0 else float('inf')
            row += [f'{worst:.0f}', f'{r:.2f}']
            if r > 1.0:
                flags.append('UNDER')
            if r < 0.5:
                flags.append('over2x')
        row.append(','.join(flags))
        print('\t'.join(row))


def g_row(index, k, probe, occurrences, between=0, protocol=PROTOCOL):
    """A raw `G` row: occurrences are five (program, baseline1, baseline2) triples of (per_eval, settle, collections);
    in protocol gross 2 the round's collections follow, those in its batches plus `between`."""
    cols = ['G', str(index), str(k), 'AXA', str(probe), str(probe)]
    total = between
    for o in occurrences:
        for per_eval, settle, collections in o:
            cols += [str(per_eval), str(settle), str(collections)]
            total += int(collections) if str(collections).isdigit() else 0
    if protocol == Protocol.GROSS_2:
        cols.append(str(total))
    return '\t'.join(cols) + '\n'


def header(rounds, cases=1, protocol=PROTOCOL):
    return (f'# backend JVM selftest; {cases} cases; {rounds} rounds; probe 1 steps\n# protocol {protocol.value}; selftest\n'
            f'# anchor 6000; reference 1000\nU\tanchor\t4\t512\nU\treference\t64\t512\n')


def selftest():
    """Exact round classification, settle accounting and refusals on synthetic raw files."""
    import tempfile
    rnd = random.Random(7)

    def occurrence(cost, base=300.0, settle=0.0, base1=None, gc=(0, 0, 0), base_settle=0.0):
        return ((cost + base, settle, gc[0]), (base if base1 is None else base1, base_settle, gc[1]), (base, base_settle, gc[2]))

    def write(path, rows, sizes=(1, 512)):
        with open(path, 'w') as f:
            f.write(header(len(rows)) + f'C\t2\tcase\tg\t6000\t{sizes[0]}\t{sizes[1]}\n' + ''.join(rows))

    def shaped(shape, case_settle=0.0, first_baseline=None, anchor_gc=None, base_settle=0.0, between=None):
        rows = []
        for k, (probe, ratio) in enumerate(shape):
            p = probe * (1 + rnd.uniform(-0.01, 0.01))
            a = 30000 * (1 + rnd.uniform(-0.01, 0.01))
            x = a * ratio - case_settle
            first = None if first_baseline is None else first_baseline(k)
            gc = (0, 0, 0) if anchor_gc is None else anchor_gc(k)
            occ = [occurrence(a, gc=gc), occurrence(a), occurrence(x, settle=case_settle, base1=first, base_settle=base_settle),
                   occurrence(x, settle=case_settle, base1=first, base_settle=base_settle), occurrence(a / 6)]
            rows.append(g_row(2, k, p, occ, between=0 if between is None else between(k)))
        return rows

    def counts(migration=0, probe=0, baseline=0, collection=0):
        return {Rejection.MIGRATION: migration, Rejection.PROBE: probe, Rejection.BASELINE: baseline,
                Rejection.COLLECTION: collection}

    # the net charges each batch its own settle over its own evaluations, exactly
    o = Occurrence(Batch(1000.0, 512.0, 0), Batch(100.0, 2048.0, 0), Batch(110.0, 1024.0, 0))
    assert o.costs(4, 1024) == (1021.5, 102.0, 111.0, 128.0), o.costs(4, 1024)

    with tempfile.TemporaryDirectory() as d:
        path = f'{d}/jvm-1.tsv'
        # rare slow modes that MAD rejects must price the case and leave it unconverged:
        # 100 fast rounds at ratio 1 and 5 slow ones at ratio 3; then 8 more rounds at ratio 1 on a third probe speed
        fast = [(180000, 1)] * 100
        for name, shape in (('5 slow', fast + [(360000, 3)] * 5),
                            ('5 slow, 8 cheap outliers', fast + [(240000, 1)] * 8 + [(360000, 3)] * 5)):
            write(path, shaped(shape))
            c = process(path)[1]['2']
            assert c['ratio'] > 2.5, f'{name}: priced from the slow mode, got {c["ratio"]}'
            assert c['half'] == float('inf'), f'{name}: unconverged'
            assert c['rejected'] == counts(probe=5), f'{name}: exact rejections {c["rejected"]}'
        # the settle is charged to the program that left the work: ratio 2 whether the case pays it in its own batch
        # or in its settle (a batch of one evaluation); a baseline's settle is spread over its own 512 evaluations
        write(path, shaped([(180000, 2)] * 40, case_settle=20000.0, base_settle=512 * 50.0))
        c = process(path)[1]['2']
        assert abs(c['ratio'] - 2) < 0.05, f'settle charged to the case: ratio {c["ratio"]}'
        assert abs(c['settle'] - 20000 / (60000 - 50)) < 0.02, f'settle share of the case: {c["settle"]}'
        assert c['rejected'] == counts(), f'no rejections: {c["rejected"]}'
        # work left to the first baseline makes the baselines disagree: every such round is rejected and counted, and
        # the case is flagged, never priced from the contaminated rounds
        write(path, shaped([(180000, 2)] * 40, first_baseline=lambda k: 70000.0 if k % 4 == 0 else None))
        c = process(path)[1]['2']
        assert c['rejected'] == counts(baseline=10), f'baseline rejections: {c["rejected"]}'
        assert c['accepted'] == 30 and abs(c['ratio'] - 2) < 0.05, f'accepted rounds: {c["accepted"]}, {c["ratio"]}'
        assert c['baseline_share'] == 0.25, f'baseline share {c["baseline_share"]}'
        _, per_case, _ = backend([path])
        assert per_case['2']['flags'] == [Flag.PROCESSES, Flag.BASELINE, Flag.UNCONVERGED], per_case['2']['flags']
        # baseline-rejected rounds never set a price, however coherent: 15 accepted at 2, 3 contaminated at 6
        rows = shaped([(180000, 2)] * 15 + [(180000, 6)] * 3, first_baseline=lambda k: 70000.0 if k >= 15 else None)
        write(path, rows)
        c = process(path)[1]['2']
        assert abs(c['ratio'] - 2) < 0.05 and Cluster.REJECTED not in c['clusters'], f'priced {c["ratio"]} {c["clusters"]}'
        assert c['rejected'] == counts(baseline=3), c['rejected']
        # a baseline disagreement is judged against the clean cost, which the suspect baseline cannot inflate: a
        # 30 ns disagreement on a 1000 ns program over a 980 ns baseline moves its 20 ns net by far more than 5%
        rows = []
        for k in range(21):
            ref = ((1000.0, 0.0, 0), (1010.0 if k % 3 == 0 else 980.0, 0.0, 0), (980.0, 0.0, 0))
            rows.append(g_row(2, k, 180000, [occurrence(30000.0)] * 2 + [occurrence(60000.0)] * 2 + [ref]))
        write(path, rows)
        c = process(path)[1]['2']
        assert c['rejected'] == counts(baseline=7) and c['accepted'] == 14, (c['rejected'], c['accepted'])
        # and against each occurrence's own clean cost: 11 reference occurrences cleanly at 620 ns put the process scale
        # at 620, but the 10 at 20 ns may still disagree by 1 ns at most (and their 980 ns baselines sit 700 ns above
        # the usual 280), so all 10 are rejected
        rows = []
        for k in range(21):
            cheap = k >= 11
            ref = ((1000.0, 0.0, 0), (1010.0 if cheap and k % 2 == 0 else 980.0, 0.0, 0), (980.0, 0.0, 0)) if cheap else \
                ((900.0, 0.0, 0), (280.0, 0.0, 0), (280.0, 0.0, 0))
            rows.append(g_row(2, k, 180000, [occurrence(30000.0)] * 2 + [occurrence(60000.0)] * 2 + [ref]))
        write(path, rows)
        c = process(path)[1]['2']
        assert c['rejected'] == counts(baseline=10) and c['accepted'] == 11, (c['rejected'], c['accepted'])
        # both anchor baselines carrying the same 20000 ns: they agree with each other, but not with the usual baseline
        rows = []
        for k in range(20):
            anchor = occurrence(30000.0, base=20300.0) if k % 4 == 0 else occurrence(30000.0)
            rows.append(g_row(2, k, 180000, [anchor, occurrence(30000.0)] + [occurrence(30000.0)] * 2 + [occurrence(5000.0)]))
        write(path, rows)
        c = process(path)[1]['2']
        assert c['rejected'] == counts(baseline=5) and abs(c['ratio'] - 1) < 1e-9, (c['rejected'], c['ratio'])
        # a round whose probes migrated never sets a price, however coherent: 15 accepted at 2, 3 migrated at 6
        rows = shaped([(180000, 2)] * 15 + [(180000, 6)] * 3)
        def migrated(row):
            f = row.split('\t')
            f[4] = str(float(f[5]) * 1.5)
            return '\t'.join(f)
        rows = [r if k < 15 else migrated(r) for k, r in enumerate(rows)]
        write(path, rows)
        c = process(path)[1]['2']
        assert abs(c['ratio'] - 2) < 0.05 and Cluster.REJECTED not in c['clusters'], f'priced {c["ratio"]} {c["clusters"]}'
        assert c['rejected'] == counts(migration=3), c['rejected']
        # a collection between batches rejects its round too (protocol gross 2 counts the whole round)
        write(path, shaped([(180000, 2)] * 20, between=lambda k: 1 if k < 2 else 0))
        c = process(path)[1]['2']
        assert c['rejected'] == counts(collection=2) and c['collection_share'] == 0.1, (c['rejected'], c['collection_share'])
        # a protocol gross 1 file (no round count) is read, its collections between batches unknown
        with open(path, 'w') as f:
            f.write(header(20, protocol=Protocol.GROSS_1) + 'C\t2\tcase\tg\t6000\t1\t512\n' + ''.join(
                g_row(2, k, 180000, [occurrence(30000.0)] * 2 + [occurrence(60000.0)] * 2 + [occurrence(5000.0)],
                      protocol=Protocol.GROSS_1) for k in range(20)))
        c = process(path)[1]['2']
        assert abs(c['ratio'] - 2) < 1e-9 and c['accepted'] == 20, (c['ratio'], c['accepted'])
        # a collection outside the case's program batches rejects its round (here in the anchor's program)
        write(path, shaped([(180000, 2)] * 40, anchor_gc=lambda k: (1, 0, 0) if k % 10 == 0 else (0, 0, 0)))
        c = process(path)[1]['2']
        assert c['rejected'] == counts(collection=4) and c['collection_share'] == 0.1, (c['rejected'], c['collection_share'])
        _, per_case, _ = backend([path])
        assert per_case['2']['flags'] == [Flag.PROCESSES, Flag.COLLECTIONS, Flag.UNCONVERGED], per_case['2']['flags']
        # when every round's first baseline carries the work, no round is accepted: flagged, no price, not dropped
        write(path, shaped([(180000, 2)] * 20, first_baseline=lambda k: 70000.0))
        c = process(path)[1]['2']
        assert c['ratio'] is None and c['rejected'] == counts(baseline=20), f'all rejected: {c}'
        _, per_case, _ = backend([path])
        assert per_case['2']['flags'] == [Flag.PROCESSES, Flag.NO_ACCEPTED, Flag.BASELINE], per_case['2']['flags']
        assert per_case['2']['ratio'] is None, 'no price without an accepted round'
        # rejected rounds cannot move the scale baselines are judged on: 9 migrated rounds with a tenfold case program
        # leave the 4 rounds whose case baselines differ by 4000 ns (over 5% of the kept rounds' 60300) rejected
        rows = shaped([(180000, 2)] * 8 + [(180000, 20)] * 9, first_baseline=lambda k: 4300.0 if 4 <= k < 8 else None)
        rows = [r if k < 8 else migrated(r) for k, r in enumerate(rows)]
        write(path, rows)
        c = process(path)[1]['2']
        assert c['rejected'] == counts(migration=9, baseline=4) and abs(c['ratio'] - 2) < 0.05, (c['rejected'], c['ratio'])
        # processes that name a case differently are never pooled
        write(path, shaped([(180000, 2)] * 3))
        other = f'{d}/jvm-3.tsv'
        with open(other, 'w') as f:
            f.write(header(3) + 'C\t2\tcase\tg\t6001\t1\t512\n' + ''.join(shaped([(180000, 2)] * 3)))
        try:
            backend([path, other])
        except MixedCases as error:
            assert error == MixedCases(2, frozenset({('case', 'g', 6000), ('case', 'g', 6001)})), repr(error)
        else:
            raise AssertionError('expected mixed cases')

        def refused(body, expected, head=None, rounds=1, cases=1):
            with open(path, 'w') as f:
                f.write((header(rounds, cases) if head is None else head) + body)
            try:
                process(path)
            except AnalysisError as error:
                assert error == expected, f'{error!r} != {expected!r}'
                return error
            raise AssertionError(f'expected {expected!r}')

        case = 'C\t2\tcase\tg\t6000\t1\t512\n'
        good = [occurrence(30000.0)] * 5
        for i, occurrence_name in enumerate(OCCURRENCES):
            for j, batch in enumerate(BATCHES):
                for invalid in ('0', '-1', 'nan', 'inf', '-inf'):
                    occ = [list(map(list, o)) for o in good]
                    occ[i][j][0] = invalid
                    refused(case + g_row(2, 0, 100, occ), InvalidTiming(path, 7, (f'{occurrence_name}.{batch}',)))
                occ = [list(map(list, o)) for o in good]
                occ[i][j][1] = '-1'
                refused(case + g_row(2, 0, 100, occ), InvalidTiming(path, 7, (f'{occurrence_name}.{batch}.settle',)))
                occ[i][j][1] = '0'
                occ[i][j][2] = 'x'
                refused(case + g_row(2, 0, 100, occ), InvalidTiming(path, 7, (f'{occurrence_name}.{batch}.collections',)))
        occ = [list(map(list, o)) for o in good]
        occ[2][0][0] = 'x'
        error = refused(case + g_row(2, 0, 100, occ), InvalidTiming(path, 7, ('case1.program',)))
        assert isinstance(error.__cause__, ValueError), f'the conversion is retained: {error.__cause__!r}'
        for invalid in ('0', 'nan'):
            row = g_row(2, 0, 100, good).split('\t')
            row[4] = invalid
            refused(case + '\t'.join(row), InvalidTiming(path, 7, ('probe1',)))
        refused(case + g_row(2, 0, 100, good).rstrip('\n') + '\t1\n', MalformedRow(path, 7, G_FIELDS[PROTOCOL] + 1))
        refused(case + g_row(2, 0, 100, good, protocol=Protocol.GROSS_1), MalformedRow(path, 7, G_FIELDS[Protocol.GROSS_1]))
        refused(case + g_row(2, 0, 100, good).rstrip('\n')[:-1] + '\u00b2\n',
                InvalidTiming(path, 7, ('round.collections',)))
        occ = [list(map(list, o)) for o in good]
        occ[0][0][2] = 2
        refused(case + g_row(2, 0, 100, occ, between=-1), InvalidTiming(path, 7, ('round.collections',)))
        refused(case + case + g_row(2, 0, 100, good), Duplicate(path, 7, Declaration.CASE))
        refused('C\tfoo\tcase\tg\t6000\t1\t512\n', MalformedRow(path, 6, 7))
        refused(case + g_row(2, 0, 100, good), Duplicate(path, 6, Declaration.UNIT), head=header(1) + 'U\tanchor\t4\t512\n')
        refused(case + g_row(2, 0, 100, good), Duplicate(path, 3, Declaration.PROTOCOL),
                head=header(1).replace('# anchor', f'# protocol {PROTOCOL.value}\n# anchor'))
        refused(case + g_row(3, 0, 100, good), UnknownCase(path, 7, '3'))
        refused(case.replace('6000', 'x') + g_row(2, 0, 100, good), MalformedRow(path, 6, 7))
        refused(case.replace('\t512', '\t0') + g_row(2, 0, 100, good), MalformedRow(path, 6, 7))
        refused('', UnknownProtocol(path, 'gross 0'), head=header(1).replace(PROTOCOL.value, 'gross 0'))
        refused(case + g_row(2, 0, 100, good), UnknownProtocol(path, None), head=header(1).replace(f'# protocol {PROTOCOL.value}; selftest\n', ''))
        refused(case + g_row(2, 0, 100, good), MissingUnit(path, Unit.REFERENCE), head=header(1).replace('U\treference\t64\t512\n', ''))
        refused(case + g_row(2, 0, 100, good), MalformedHeader(path, 3), head=header(1).replace('# anchor 6000', '# anchor x'))
        refused(case + g_row(2, 0, 100, good), MalformedHeader(path, 3), head=header(1).replace('# anchor 6000', '# anchor 0'))
        refused(case + g_row(2, 0, 100, good), MalformedHeader(path, 1), head=header(1).replace('1 rounds', 'some rounds'))
        refused(case + g_row(2, 0, 100, good), MalformedHeader(path, 0), head=header(1).replace('# anchor 6000; reference 1000\n', ''))
        # every declared case with exactly its declared rounds, in order: a case without rounds, a repeated round, a
        # missing one and an extra one are each refused, never priced from what is there
        refused(case, RoundCoverage(path, '2', 1, 0, None))
        refused(case + 'C\t3\tcase3\tg\t6000\t1\t512\n' + g_row(2, 0, 100, good), RoundCoverage(path, '3', 1, 0, None), cases=2)
        refused(case + g_row(2, 0, 100, good) * 3, RoundCoverage(path, '2', 3, 1, '0'), rounds=3)
        refused(case + g_row(2, 0, 100, good), RoundCoverage(path, '2', 2, 1, None), rounds=2)
        refused(case + g_row(2, 0, 100, good) + g_row(2, 1, 100, good), RoundCoverage(path, '2', 1, 1, '1'))
        refused(case, RoundCoverage(path, '2', 0, 0, None), rounds=0)
        refused(case + g_row(2, 0, 100, good), CaseCoverage(path, 2, 1), cases=2)
        # baselines that agree with each other but exceed the program: an accepted round costing nothing fails
        cheap = [occurrence(30000.0)] * 4 + [((100.0, 0.0, 0), (300.0, 0.0, 0), (300.0, 0.0, 0))]
        refused(case + ''.join(g_row(2, k, 100, cheap) for k in range(3)), NonpositiveCost(path, 7, ('reference',)), rounds=3)
        refused(case + ''.join(g_row(2, k, 100, [occurrence(30000.0)] * 2 + [occurrence(-100.0)] * 2 + [occurrence(5000.0)])
                               for k in range(3)), NonpositiveCost(path, 7, ('case1', 'case2')), rounds=3)
        huge = [occurrence(30000.0)] * 2 + [occurrence(1e308, settle=1e308)] * 2 + [occurrence(5000.0)]
        refused(case + g_row(2, 0, 100, huge), NonfiniteCost(path, 7))
        refused(case + g_row(2, 0, 100, good).replace('\tAXA\t', '\tAXB\t'), MalformedRow(path, 7, G_FIELDS[PROTOCOL]))
        occ = [list(map(list, o)) for o in good]
        occ[0][0][0] = '1' * 33
        refused(case + g_row(2, 0, 100, occ), InvalidTiming(path, 7, ('anchor1.program',)))
        refused(case + g_row(2, 0, 100, good), MalformedHeader(path, 1), head=header(1).replace('JVM selftest', 'selftest'))
        negative = [occurrence(30000.0)] * 4 + [occurrence(5000.0)]
        rows = ''.join(g_row(2, k, 100, negative) for k in range(5))
        rows += g_row(2, 5, 100, [occurrence(30000.0)] * 4 + [((250.0, 0.0, 0), (300.0, 0.0, 0), (300.0, 0.0, 0))])
        refused(case + rows, NonpositiveCost(path, 12, ('reference',)), rounds=6)
        # JVM files must name one configuration
        with open(f'{d}/jvm-2.tsv', 'w') as f:
            f.write('# configuration -Xms12g\n')
        with open(path, 'w') as f:
            f.write('# configuration -Xms4g\n')
        try:
            configurations([path, f'{d}/jvm-2.tsv'])
        except MixedConfigurations as error:
            assert error == MixedConfigurations(frozenset({'-Xms4g', '-Xms12g'})), repr(error)
        else:
            raise AssertionError('expected mixed configurations')
    print('selftest ok')


if __name__ == '__main__':
    if sys.argv[1:] == ['--selftest']:
        selftest()
    else:
        try:
            main(sys.argv[1], sys.argv[2] if len(sys.argv) > 2 else '')
        except AnalysisError as error:
            sys.exit(f'refused: {error!r}')
