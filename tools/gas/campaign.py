#!/usr/bin/env python3
"""A calibration campaign's results across runner jobs (`gas-calibration.yml`): one directory per job, as job.sh
leaves it.

Prints five tables. `missing jobs`: planned jobs (from the plan, when given) without a directory, and directories
without a complete record, each with what is missing. `refused processes`: complete process files ratios.py refuses,
with the refusal; they are kept out of the measurements, which are flagged `refused`, and investigated. `jobs`: each
job's machine (CPU model, C library), check and process statuses, and the most CPU time stolen from its pinned CPU
during any process. `capacity`: whether each shape evaluated in each JVM heap, with its collections, recorded as a
capacity result and never as a timing. `measure`: per shape, backend, heap and C library (whose allocator the Rust
harness times), for all CPU models together and for each alone, ratios.py over every complete process: the highest
process's gas and its 95% interval, the median over jobs of each job's median process with a bootstrap 95% interval
over jobs (processes on one VM are not independent samples), the spread across processes, within jobs (the median
over jobs with two or more processes) and between jobs (the spread of the job medians), the widest per-process
interval and cross-check, rejected rounds (migration/probe/baseline/collection), and ratios.py's flags.

Every priced process must be protocol `gross 3`, whose clean baselines, recorded before a case's first round, set each
unit's baseline level independently of the rounds judged against it. `--gross-2` admits files of the earlier protocol
that learns that level from the rounds themselves, and `--gross-1` those of the one before, which also lacks the
round's collection count (collections between batches); their rows are flagged `gross-2` and `gross-1`.

`--confirm <job directory>` applies the same confirmation to one job and exits 1 unless every planned process is
priced (job.sh's last step).

usage: campaign.py [--gross-1] [--gross-2] <directory of job directories> [campaign.json]
       | campaign.py --confirm <job directory>
       | campaign.py --selftest
"""
import enum
import glob
import json
import math
import os
import re
import sys
import tempfile
from collections import defaultdict
from dataclasses import dataclass

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # its sibling modules, also under python -I
import plan  # noqa: E402
import ratios  # noqa: E402


class Status(enum.Enum):
    """A command's outcome, from its exit status: the JVM exits 3 on an exhausted heap (ExitOnOutOfMemoryError);
    timeout(1) exits 124; 137 is a SIGKILL, from timeout's kill after its grace or from the kernel's out-of-memory
    killer alike."""
    OK = 'ok'
    HEAP_EXHAUSTED = 'heap-exhausted'
    TIMEOUT = 'timeout'
    KILLED = 'killed'
    FAILED = 'failed'

    @staticmethod
    def of(code):
        return {0: Status.OK, 3: Status.HEAP_EXHAUSTED, 124: Status.TIMEOUT, 137: Status.KILLED}.get(code, Status.FAILED)


class Unconfirmed(enum.Enum):
    """Why a process file is not priced although ratios.py reads it."""
    CHECK_FAILED = 'check-failed'
    NO_STATUS = 'no-status'
    EXIT = 'exit'
    UNPLANNED = 'unplanned'
    STEAL = 'steal'
    PROTOCOL = 'protocol'
    BACKEND = 'backend'
    ROUNDS = 'rounds'
    CASES = 'cases'
    CHARGE = 'charge'
    NAME = 'name'  # a process number not written canonically (`jvm-01.tsv`): an alias, never a process of its own


class Command(enum.Enum):
    """A status.tsv row: the backend's check, the exact-outcome validation of its rows, or a measuring process."""
    CHECK = 'check'
    EXACT = 'check-exact'
    PROCESS = 'process'


@dataclass(frozen=True)
class Label:
    command: Command
    process: int  # the process number, 0 for the check rows

    def render(self, backend):
        return {Command.CHECK: f'{backend.value}-check', Command.EXACT: 'check-exact',
                Command.PROCESS: f'{backend.value}-{self.process}'}[self.command]


CHECK, EXACT = Label(Command.CHECK, 0), Label(Command.EXACT, 0)


def label(job_name, backend, line, text):
    """A status.tsv label for this backend, typed, or a refusal of the record."""
    if text == Command.EXACT.value:
        return EXACT
    m = re.fullmatch(r'(jvm|rust)-(check|[1-9][0-9]{0,2})', text)
    if not m or m.group(1) != backend.value:
        raise MalformedRecord(job_name, 'status.tsv', line)
    return CHECK if m.group(2) == 'check' else Label(Command.PROCESS, int(m.group(2)))


class CampaignError(Exception):
    """A job directory the analysis cannot read."""


@dataclass
class MissingRecord(CampaignError):
    job: str
    record: str


@dataclass
class MalformedRecord(CampaignError):
    job: str
    record: str
    line: int


@dataclass
class HeapMismatch(ratios.AnalysisError):
    """A JVM process file whose configuration names another heap than its job's."""
    path: str
    heap: int
    configuration: str


@dataclass
class NotConfirmed(ratios.AnalysisError):
    """A process file its job does not vouch for: a failed check, a missing or nonzero exit, or other rounds or cases
    than the job planned."""
    path: str
    reason: Unconfirmed


@dataclass(frozen=True)
class Shape:
    """A job's input shape, parsed from its job.json."""
    kind: plan.Kind
    count: int
    order: plan.Order
    op: plan.Operation

    def render(self):
        return f'{self.kind.value}-{self.count}-{self.order.value}-{self.op.value}'

    def case(self):
        """The name of the case `shape.py` writes for this shape."""
        return f'dedup/{self.render()}'


@dataclass(frozen=True)
class Job:
    path: str
    id: str
    mode: plan.Mode
    backend: plan.Backend
    shape: Shape
    heap: int
    rounds: int
    processes: int
    cpu: str
    libc: str
    statuses: dict  # Label -> (exit status, seconds)
    steal: float  # the largest share of the pinned CPU's time stolen during a process, or NaN
    snapshots: frozenset  # processes with both /proc/stat snapshots of the pinned CPU


def read(job_dir, name):
    path = os.path.join(job_dir, name)
    if not os.path.exists(path):
        raise MissingRecord(os.path.basename(job_dir), name)
    with open(path) as f:
        return f.read()


def statuses(job_dir, backend):
    out = {}
    name = os.path.basename(job_dir)
    lines = read(job_dir, 'status.tsv').splitlines()
    if lines[:1] != ['label\tstatus\tseconds']:
        raise MalformedRecord(name, 'status.tsv', 1)
    for n, line in enumerate(lines[1:], start=2):
        f = line.split('\t')
        if len(f) != 3 or not re.fullmatch(r'-?[0-9]{1,9}', f[1]) or not re.fullmatch(r'[0-9]{1,9}(\.[0-9]{1,9})?', f[2]):
            raise MalformedRecord(name, 'status.tsv', n)
        key = label(name, backend, n, f[0])
        if key in out:
            raise MalformedRecord(name, 'status.tsv', n)
        out[key] = (int(f[1]), float(f[2]))
    return out


def steal(job_dir, cpu_label):
    """The largest stolen share of the pinned CPU over any process (before-i to after-i)."""
    rows = {}
    name = os.path.basename(job_dir)
    lines = read(job_dir, 'stat.tsv').splitlines()
    if lines[:1] != ['label\tcpu\tuser\tnice\tsystem\tidle\tiowait\tirq\tsoftirq\tsteal']:
        raise MalformedRecord(name, 'stat.tsv', 1)
    for n, line in enumerate(lines[1:], start=2):
        f = line.split('\t')
        snapshot = re.fullmatch(r'(before|after)-([1-9][0-9]{0,2})', f[0])
        if len(f) != 10 or not snapshot or not all(re.fullmatch(r'[0-9]{1,19}', x) for x in f[2:]):
            raise MalformedRecord(name, 'stat.tsv', n)
        key = (snapshot.group(1) == 'after', int(snapshot.group(2)), f[1])
        if key in rows:
            raise MalformedRecord(name, 'stat.tsv', n)
        rows[key] = [int(x) for x in f[2:]]
    shares = []
    for (after_phase, process, cpu), before in rows.items():
        after = rows.get((True, process, cpu)) if not after_phase and cpu == cpu_label else None
        if after:
            delta = [b - a for a, b in zip(before, after)]
            total = sum(delta)
            if total > 0:
                shares.append(delta[7] / total)
    return (max(shares) if shares else float('nan'),
            frozenset(p for (after_phase, p, cpu) in rows if after_phase and cpu == cpu_label and (False, p, cpu) in rows))


PLANNED = ('mode', 'backend', 'kind', 'count', 'order', 'op', 'rounds', 'processes', 'heap')


def job(job_dir, planned=None):
    """A job directory's record; with a plan, its job.json must match its planned entry exactly."""
    name = os.path.basename(job_dir)
    try:
        spec = json.loads(read(job_dir, 'job.json'))
        if not isinstance(spec, dict):
            raise MalformedRecord(name, 'job.json', 1)
        if planned is not None and (spec.get('id') not in planned or
                                    any(spec.get(k) != planned[spec['id']][k] for k in PLANNED)):
            raise MalformedRecord(name, 'job.json', 1)
        mode, backend = plan.Mode(spec['mode']), plan.Backend(spec['backend'])
        count = spec['count']
        if not isinstance(count, int) or isinstance(count, bool) or count < 1:
            raise MalformedRecord(name, 'job.json', 1)
        shape = Shape(plan.Kind(spec['kind']), count, plan.Order(spec['order']), plan.Operation(spec['op']))
        heap, job_id, rounds, processes = int(spec['heap']), str(spec['id']), int(spec['rounds']), int(spec['processes'])
    except (KeyError, ValueError, TypeError, AttributeError) as error:
        raise MalformedRecord(name, 'job.json', 1) from error
    pinned = re.search(r' cpu=(\d+)', read(job_dir, 'environment.txt'))
    if not pinned:
        raise MalformedRecord(name, 'environment.txt', 2)
    return Job(job_dir, job_id, mode, backend, shape, heap, rounds, processes, read(job_dir, 'cpu-model').strip(),
               read(job_dir, 'libc').strip(), statuses(job_dir, backend), *steal(job_dir, f'cpu{pinned.group(1)}'))


def collections(gc_log):
    """(full collections, their total pause in ms, young collections) in a -Xlog:gc file."""
    full = young = 0
    pause = 0.0
    if os.path.exists(gc_log):
        for line in open(gc_log):
            m = re.search(r'Pause (Full|Young).* ([\d.]+)ms$', line.rstrip())
            if m and m.group(1) == 'Full':
                full += 1
                pause += float(m.group(2))
            elif m:
                young += 1
    return full, pause, young


def median_interval(xs, confidence=0.95):
    """A distribution-free interval for the median of independent samples (here, job medians): the order statistics
    (x_k, x_n+1-k) with the largest k whose binomial coverage is at least `confidence`, with that coverage; None when
    even (min, max) covers less, as for fewer than 6 samples."""
    n = len(xs)
    best = None
    for k in range(1, n // 2 + 1):
        coverage = 1 - 2 * sum(math.comb(n, i) for i in range(k)) / 2 ** n
        if coverage >= confidence:
            best = (xs[k - 1], xs[n - k], coverage)
    return best


def table(name, header, rows):
    print(f'## {name}')
    print('\t'.join(header))
    for r in rows:
        print('\t'.join(str(x) for x in r))
    print()


ENGINES = {plan.Backend.JVM: ratios.Engine.JVM, plan.Backend.RUST: ratios.Engine.RUST}


def check_rows(j):
    """The check's exact rows, (name, charge) per case in order, from `<backend>-check.log`, or None unless the check
    exited 0 with exactly one `ok` row per case of `cases.tsv`, in its order."""
    log, cases = os.path.join(j.path, f'{j.backend.value}-check.log'), os.path.join(j.path, 'cases.tsv')
    if j.statuses.get(CHECK, (1, 0))[0] != 0 or not os.path.exists(log) or not os.path.exists(cases):
        return None
    names = [line.split('\t', 1)[0] for line in open(cases).read().splitlines()]
    rows = [line.split('\t') for line in open(log).read().splitlines()]
    if len(rows) != len(names) or any(len(f) != 3 or f[0] != n or f[2] != 'ok' or not re.fullmatch(r'-?[0-9]{1,19}', f[1])
                                      for f, n in zip(rows, names)):
        return None
    return [(f[0], int(f[1])) for f in rows]


def reference_label(heap):
    """The configuration a JVM process at this heap names (GasRatios.Reference.Verified.label)."""
    return f'-Xms{heap}g -Xmx{heap}g -XX:+UseSerialGC -XX:+AlwaysPreTouch; Java 21; collectors Copy, MarkSweepCompact; 1 CPU'


def refusal(j, path, protocols=(ratios.PROTOCOL,)):
    """Why a process file is not priced, or None: the job does not vouch for it (its check, its exit, a planned
    process, its backend, rounds, single case and checked charge), its JVM header names another heap, or ratios.py
    refuses it."""
    digits = os.path.basename(path)[len(j.backend.value) + 1:-len('.tsv')]
    number = int(digits)
    if digits != str(number):
        return NotConfirmed(path, Unconfirmed.NAME)
    process = Label(Command.PROCESS, number)
    checked = check_rows(j)
    if j.statuses.get(EXACT, (1, 0))[0] != 0 or checked is None:
        return NotConfirmed(path, Unconfirmed.CHECK_FAILED)
    if not 1 <= number <= j.processes:
        return NotConfirmed(path, Unconfirmed.UNPLANNED)
    if process not in j.statuses:
        return NotConfirmed(path, Unconfirmed.NO_STATUS)
    if j.statuses[process][0] != 0:
        return NotConfirmed(path, Unconfirmed.EXIT)
    if number not in j.snapshots:
        return NotConfirmed(path, Unconfirmed.STEAL)
    try:
        raw = ratios.load(path)
        ratios.process(path)
    except ratios.AnalysisError as error:
        return error
    if raw.protocol not in protocols:
        return NotConfirmed(path, Unconfirmed.PROTOCOL)
    if raw.engine != ENGINES[j.backend]:
        return NotConfirmed(path, Unconfirmed.BACKEND)
    if raw.rounds_declared != j.rounds:
        return NotConfirmed(path, Unconfirmed.ROUNDS)
    expected = j.shape.case()
    if list(raw.meta) != ['2'] or raw.meta['2']['name'] != expected or raw.meta['2']['group'] != j.shape.op.value:
        return NotConfirmed(path, Unconfirmed.CASES)
    # the anchor, the reference and the case, each charged in the raw file exactly as its job's check charged it
    if [c for _, c in checked] != [raw.anchor, raw.reference, raw.meta['2']['charged']] or checked[2][0] != expected:
        return NotConfirmed(path, Unconfirmed.CHARGE)
    if j.backend == plan.Backend.JVM and raw.configuration != reference_label(j.heap):
        return HeapMismatch(path, j.heap, (raw.configuration or '')[:64])
    return None


def missing_processes(j):
    """Planned processes with neither a complete file nor an incomplete one."""
    return [f'{j.backend.value}-{i}' for i in range(1, j.processes + 1)
            if not any(os.path.exists(os.path.join(j.path, f'{j.backend.value}-{i}.{ext}')) for ext in ('tsv', 'incomplete'))]


def process_files(j):
    return [p for p in sorted(glob.glob(os.path.join(j.path, f'{j.backend.value}-*.tsv')))
            if re.fullmatch(rf'{j.backend.value}-[0-9]+\.tsv', os.path.basename(p))]


def measure_rows(jobs, refused, protocols):
    """One row per shape, backend, heap, C library and protocol of the priced files (an earlier one only when admitted),
    for all CPU models and for each; `protocols` maps each priced file to its protocol."""
    rows = []
    for protocol in ratios.Protocol:
        rows += protocol_rows(jobs, dict(refused) | {p: None for p, q in protocols.items() if q != protocol}, protocol)
    return rows


def protocol_rows(jobs, excluded, protocol):
    groups = defaultdict(list)
    for j in jobs:
        if j.mode == plan.Mode.MEASURE:
            groups[(j.shape, j.backend, j.heap, j.libc)].append(j)
    rows = []
    for (shape, backend, heap, libc), js in sorted(groups.items(),
                                                   key=lambda kv: (kv[0][0].render(), kv[0][1].value, kv[0][2], kv[0][3])):
        models = sorted({j.cpu for j in js})
        for model in (['all'] if len(models) > 1 else []) + models:
            chosen = [j for j in js if model in ('all', j.cpu)]
            # this protocol's files and every refused one; priced, only this protocol's that were not refused. A row
            # counts the jobs of its own cohort, and a group whose files are all of another protocol has no row here
            every = [(j, p) for j in chosen for p in process_files(j) if excluded.get(p, ...) is not None]
            files = [(j, p) for j, p in every if p not in excluded]
            other = any(excluded.get(p, ...) is None for j in chosen for p in process_files(j))
            if not files and (protocol != ratios.PROTOCOL or other):
                continue
            cohort = {j.id for j, _ in every}
            if protocol == ratios.PROTOCOL:
                cohort |= {j.id for j in chosen if not process_files(j)}
            chosen = [j for j in chosen if j.id in cohort] if cohort else chosen
            planned = sum(1 for j in chosen for key in j.statuses if key.command == Command.PROCESS)
            failed_checks = sum(1 for j in chosen if j.statuses.get(EXACT, (1, 0))[0] != 0)
            base = [shape.render(), backend.value, heap, libc, model, len({j.id for j in chosen}),
                    f'{len(files)}/{len(every) - len(files)}/{planned}', failed_checks]
            if not files:
                rows.append(base + ['-'] * 11 + ['refused' if every else 'unmeasured', '-'])
                continue
            with tempfile.TemporaryDirectory() as d:
                paths = []
                for k, (_, p) in enumerate(files, start=1):
                    paths.append(os.path.join(d, f'{backend.value}-{k}.tsv'))
                    os.symlink(os.path.abspath(p), paths[-1])
                if backend == plan.Backend.JVM:
                    ratios.configurations(paths)
                anchor, per_case, protocol = ratios.backend(paths)
                processes = [ratios.process(p)[1]['2'] for p in paths]
            x = per_case['2']
            charged = x['meta']['charged']
            rej = '/'.join(str(x['rejected'][r]) for r in ratios.Rejection)
            priced_jobs = {j.id for (j, _), p in zip(files, processes) if p['ratio'] is not None}
            flags = ','.join([ratios.flag_label(f, x) for f in x['flags']] + (['refused'] if len(every) > len(files) else [])
                             + (['single-job'] if len(priced_jobs) < 2 else [])
                             + ([ratios.LEGACY[protocol].value] if protocol in ratios.LEGACY else []))
            # the processes priced, never merely complete: a cohort whose every file has no accepted round prices none
            priced = [(j, p) for (j, _), p in zip(files, processes) if p['ratio'] is not None]
            base[6] = f'{len(priced)}/{len(every) - len(files)}/{planned}'
            if x['ratio'] is None:
                rows.append(base + ['-'] * 10 + [rej, flags, charged])
                continue
            gas = [p['ratio'] * anchor for _, p in priced]
            by_job = defaultdict(list)
            for j, p in priced:
                by_job[j.id].append(p['ratio'] * anchor)
            job_medians = sorted(ratios.median(v) for v in by_job.values())
            med = ratios.median(job_medians)
            interval = median_interval(job_medians)
            within = [(max(v) - min(v)) / ratios.median(v) for v in by_job.values() if len(v) > 1]
            between = (max(job_medians) - min(job_medians)) / med if len(job_medians) > 1 else float('nan')
            steals = [j.steal for j in chosen if not math.isnan(j.steal)]
            rows.append(base + [
                f"{max(gas):.0f}", f"{100 * x['top_half']:.1f}", f'{med:.0f}',
                f'{interval[0]:.0f}..{interval[1]:.0f} ({100 * interval[2]:.1f}%)' if interval else
                f'none; range {job_medians[0]:.0f}..{job_medians[-1]:.0f}',
                f"{100 * (max(gas) - min(gas)) / ratios.median(gas):.1f}" if len(gas) > 1 else '-',
                f'{100 * ratios.median(within):.1f}' if within else '-', f'{100 * between:.1f}',
                f"{100 * x['half']:.1f}/{100 * x['cross']:.1f}", f"{max(gas) / charged if charged > 0 else math.inf:.2f}",
                f'{100 * max(steals):.2f}' if steals else '-', rej, flags, charged])
    return rows


def capacity_rows(jobs):
    """Every JVM check of a capacity job, and every JVM check or process of a measuring job that exhausted its heap."""
    rows = []
    for j in jobs:
        if j.backend != plan.Backend.JVM:
            continue
        for key, (code, seconds) in j.statuses.items():
            # a capacity job's result is its check; any JVM command that exhausted its heap is a capacity result too
            if key == EXACT or not ((j.mode == plan.Mode.CAPACITY and key == CHECK) or Status.of(code) == Status.HEAP_EXHAUSTED):
                continue
            exact = key != CHECK or (j.statuses.get(EXACT, (1, 0))[0] == 0 and check_rows(j) is not None)
            name = key.render(j.backend)
            full, pause, young = collections(os.path.join(j.path, f'{name}.gc'))
            rows.append([j.shape.render(), j.heap, j.mode.value, name, j.cpu, j.libc, Status.of(code).value, code,
                         'exact' if code == 0 and exact else 'no result', f'{seconds:.0f}', young, full, f'{pause / 1000:.1f}'])
    return sorted(rows)


def main(root, campaign=None, admitted=()):
    planned = None
    if campaign:
        with open(campaign) as f:
            planned = {p['id']: p for p in plan.matrix(json.load(f))}
    jobs, unread = [], []
    for d in sorted(glob.glob(os.path.join(root, '*'))):
        if os.path.isdir(d):
            try:
                jobs.append(job(d, planned))
            except CampaignError as error:
                unread.append([os.path.basename(d), repr(error)])
    duplicates = {j.id for j in jobs if sum(k.id == j.id for k in jobs) > 1}
    unread += [[j.id, 'duplicate job'] for j in jobs if j.id in duplicates]
    jobs = [j for j in jobs if j.id not in duplicates]
    seen = {j.id for j in jobs}
    missing = [[i, 'no artifact'] for i in (planned or {}) if i not in seen]
    absent = [[j.id, f'no output for {p}'] for j in jobs if j.mode == plan.Mode.MEASURE and
              j.statuses.get(EXACT, (1, 0))[0] == 0 for p in missing_processes(j)]
    table('missing jobs', ['job', 'missing'], missing + unread + absent)
    accepted = (ratios.PROTOCOL,) + tuple(admitted)
    refused = {p: e for j in jobs for p in process_files(j) if (e := refusal(j, p, accepted)) is not None}
    protocols = {p: ratios.load(p).protocol for j in jobs for p in process_files(j) if p not in refused}
    table('refused processes', ['file', 'refusal'], [[os.path.relpath(p, root), repr(e)] for p, e in refused.items()])
    table('jobs', ['id', 'cpu', 'libc', 'statuses', 'max steal %'],
          [[j.id, j.cpu, j.libc, ' '.join(f'{k.render(j.backend)}:{Status.of(v[0]).value}/{v[1]:.0f}s'
                                          for k, v in j.statuses.items()),
            f'{100 * j.steal:.2f}' if not math.isnan(j.steal) else '-'] for j in jobs])
    table('capacity', ['shape', 'heap GiB', 'job', 'command', 'cpu', 'libc', 'status', 'exit', 'outcome', 'seconds',
                       'young GCs', 'full GCs', 'full GC s'], capacity_rows(jobs))
    table('measure', ['shape', 'backend', 'heap', 'libc', 'cpu', 'jobs', 'procs priced/refused/run', 'failed checks',
                      'gas (highest)', 'highest ci%', 'median gas (jobs)', 'median ci >=95% (jobs, coverage)', 'spread%',
                      'within-job%', 'between-job%', 'widest ci%/cross%', 'highest/charged', 'max steal%',
                      'rej m/p/b/c', 'flags', 'charged'],
          measure_rows(jobs, refused, protocols))


class Unpriced(enum.Enum):
    """Why a planned process of a confirmed job has no price."""
    NO_FILE = 'no-file'
    NO_ACCEPTED_ROUND = 'no-accepted-round'


def confirm(job_dir):
    """One job's confirmation: 0 when every planned process has a complete, vouched-for file with a price, else 1,
    with each process that does not and why."""
    j = job(job_dir)
    problems = []
    for i in range(1, j.processes + 1):
        path = os.path.join(j.path, f'{j.backend.value}-{i}.tsv')
        if not os.path.exists(path):
            problems.append((path, Unpriced.NO_FILE))
        elif (e := refusal(j, path)) is not None:
            problems.append((path, e))
        elif ratios.process(path)[1]['2']['ratio'] is None:
            problems.append((path, Unpriced.NO_ACCEPTED_ROUND))
    for where, what in problems:
        print(f'{where}\t{what!r}')
    return 1 if problems or j.processes < 1 else 0


def selftest():
    """Exact confirmation, refusal and capacity outcomes on synthetic job directories."""
    import contextlib
    import io
    import shutil
    spec = dict(mode='measure', backend='jvm', kind='int', count=5, order='permuted', op='unique', rounds=20, processes=1,
                heap=4, job=1, runner='ubuntu-latest', id='001-measure-jvm-int-5-permuted-unique-h4-j1')
    case = 'dedup/int-5-permuted-unique'
    rnd_rows = [ratios.g_row(2, k, 180000, [((60300.0, 0.0, 0), (300.0, 0.0, 0), (300.0, 0.0, 0))] * 2 +
                             [((120300.0, 0.0, 0), (300.0, 0.0, 0), (300.0, 0.0, 0))] * 2 +
                             [((5300.0, 0.0, 0), (300.0, 0.0, 0), (300.0, 0.0, 0))]) for k in range(20)]

    good_text = (ratios.header(20).replace('# protocol', f'# configuration {reference_label(4)}\n# protocol')
                 + f'C\t2\t{case}\tunique\t6000\t1\t512\n' + ratios.clean_rows(2) + ''.join(rnd_rows))

    def write(d, spec=spec, statuses=(('jvm-check', 0), ('check-exact', 0), ('jvm-1', 0)), check=(6000, 1000, 6000),
              anchor=6000, extra=()):
        os.makedirs(d)
        files = {
            'job.json': json.dumps(spec), 'environment.txt': 'job x cpu=0\n', 'cpu-model': 'model\n', 'libc': 'glibc 2.39\n',
            'status.tsv': 'label\tstatus\tseconds\n' + ''.join(f'{k}\t{v}\t1.0\n' for k, v in statuses),
            'stat.tsv': 'label\tcpu\tuser\tnice\tsystem\tidle\tiowait\tirq\tsoftirq\tsteal\n'
                        'before-1\tcpu0\t1\t0\t1\t10\t0\t0\t0\t0\nafter-1\tcpu0\t2\t0\t2\t20\t0\t0\t0\t1\n',
            'cases.tsv': f'anchor\tx\nreference\tx\n{case}\tx\n',
            'jvm-check.log': ''.join(f'{n}\t{c}\tok\n' for n, c in zip(('anchor', 'reference', case), check)),
            'jvm-1.tsv': good_text.replace('# anchor 6000', f'# anchor {anchor}'),
        }
        files.update(extra)
        for name, text in files.items():
            with open(os.path.join(d, name), 'w') as f:
                f.write(text)
        return d

    root = tempfile.mkdtemp()
    try:
        good = job(write(os.path.join(root, 'good')), {spec['id']: spec})
        assert refusal(good, os.path.join(good.path, 'jvm-1.tsv')) is None
        with contextlib.redirect_stdout(io.StringIO()):
            assert confirm(good.path) == 0, 'a vouched-for job confirms'
            assert confirm(write(os.path.join(root, 'late'), statuses=(('jvm-check', 0), ('check-exact', 0), ('jvm-1', 1)))) == 1
            # a planned second process without a complete file: the job is not confirmed
            assert confirm(write(os.path.join(root, 'half'), spec=dict(spec, processes=2),
                                 statuses=(('jvm-check', 0), ('check-exact', 0), ('jvm-1', 0), ('jvm-2', 124)))) == 1
        cases = [
            (dict(statuses=(('jvm-check', 3), ('check-exact', 1), ('jvm-1', 0))), Unconfirmed.CHECK_FAILED),
            (dict(statuses=(('jvm-check', 0), ('check-exact', 0), ('jvm-1', 1))), Unconfirmed.EXIT),
            (dict(statuses=(('jvm-check', 0), ('check-exact', 0))), Unconfirmed.NO_STATUS),
            (dict(statuses=(('jvm-check', 0), ('check-exact', 0), ('jvm-1', 0)), extra={'jvm-check.log': ''}),
             Unconfirmed.CHECK_FAILED),
            (dict(anchor=600000), Unconfirmed.CHARGE),
            (dict(check=(6000, 1000, 6001)), Unconfirmed.CHARGE),
            (dict(spec=dict(spec, processes=0)), Unconfirmed.UNPLANNED),
            (dict(extra={'stat.tsv': 'label\tcpu\tuser\tnice\tsystem\tidle\tiowait\tirq\tsoftirq\tsteal\n'}),
             Unconfirmed.STEAL),
        ]
        for k, (kwargs, reason) in enumerate(cases):
            j = job(write(os.path.join(root, f'c{k}'), **kwargs))
            got = refusal(j, os.path.join(j.path, 'jvm-1.tsv'))
            assert got == NotConfirmed(os.path.join(j.path, 'jvm-1.tsv'), reason), (k, got)
        # a file of an earlier protocol is priced only when that protocol is admitted
        legacy = (ratios.header(20, protocol=ratios.Protocol.GROSS_2).replace('# protocol', f'# configuration {reference_label(4)}\n# protocol')
                  + f'C\t2\t{case}\tunique\t6000\t1\t512\n' + ''.join(rnd_rows))
        j = job(write(os.path.join(root, 'legacy'), extra={'jvm-1.tsv': legacy}))
        got = refusal(j, os.path.join(j.path, 'jvm-1.tsv'))
        assert got == NotConfirmed(os.path.join(j.path, 'jvm-1.tsv'), Unconfirmed.PROTOCOL), got
        assert refusal(j, os.path.join(j.path, 'jvm-1.tsv'), (ratios.PROTOCOL, ratios.Protocol.GROSS_2)) is None
        # a case charged nothing, as its check and its raw file agree, is priced at an infinite multiple of its charge
        zero = good_text.replace('\tunique\t6000\t1\t512\n', '\tunique\t0\t1\t512\n')
        j = job(write(os.path.join(root, 'zero'), check=(6000, 1000, 0), extra={'jvm-1.tsv': zero}))
        assert refusal(j, os.path.join(j.path, 'jvm-1.tsv')) is None
        rows = measure_rows([j], {}, {os.path.join(j.path, 'jvm-1.tsv'): ratios.PROTOCOL})
        assert [(r[8], r[16], r[20]) for r in rows] == [('12000', 'inf', 0)], rows
        # a process file whose number is not written canonically is an alias, refused and never priced again
        j = job(write(os.path.join(root, 'alias'), extra={'jvm-01.tsv': good_text, 'jvm-001.tsv': good_text}))
        refused = {p: e for p in process_files(j) if (e := refusal(j, p)) is not None}
        aliases = [os.path.join(j.path, name) for name in ('jvm-001.tsv', 'jvm-01.tsv')]
        assert refused == {p: NotConfirmed(p, Unconfirmed.NAME) for p in aliases}, refused
        rows = measure_rows([j], refused, {os.path.join(j.path, 'jvm-1.tsv'): ratios.PROTOCOL})
        assert [r[6] for r in rows] == ['1/2/1'] and rows[0][19] == 'procs,refused,single-job', rows
        # a vouched-for file without an accepted round (its case baselines disagree in every round) is complete but
        # unpriced: its row prices no process
        disagreeing = [ratios.g_row(2, k, 180000, [((60300.0, 0.0, 0), (300.0, 0.0, 0), (300.0, 0.0, 0))] * 2 +
                                    [((120300.0, 0.0, 0), (30300.0, 0.0, 0), (300.0, 0.0, 0))] * 2 +
                                    [((5300.0, 0.0, 0), (300.0, 0.0, 0), (300.0, 0.0, 0))]) for k in range(20)]
        unpriced = (good_text.split('C\t2\t')[0] + f'C\t2\t{case}\tunique\t6000\t1\t512\n' + ratios.clean_rows(2)
                    + ''.join(disagreeing))
        j = job(write(os.path.join(root, 'unpriced'), extra={'jvm-1.tsv': unpriced}))
        assert refusal(j, os.path.join(j.path, 'jvm-1.tsv')) is None
        rows = measure_rows([j], {}, {os.path.join(j.path, 'jvm-1.tsv'): ratios.PROTOCOL})
        assert rows == [['int-5-permuted-unique', 'jvm', 4, 'glibc 2.39', 'model', 1, '0/0/1', 0] + ['-'] * 10 +
                        ['0/0/20/0', 'procs,no-accepted,baseline,single-job', 6000]], rows
        for k, (kwargs, record) in enumerate([(dict(spec=[]), 'job.json'),
                                              (dict(spec=dict(spec, kind='bad-kind')), 'job.json'),
                                              (dict(spec=dict(spec, op='unique-x')), 'job.json'),
                                              (dict(spec=dict(spec, count=0)), 'job.json'),
                                              (dict(spec=dict(spec, count='5')), 'job.json'),
                                              (dict(statuses=(('jvm-check', 0), ('jvm-check', 0))), 'status.tsv'),
                                              (dict(statuses=(('jvm-check', 0), ('rust-1', 0))), 'status.tsv'),
                                              (dict(statuses=(('jvm-check', 0), ('jvm-999x', 0))), 'status.tsv')]):
            d = write(os.path.join(root, f'm{k}'), **kwargs)
            try:
                job(d)
            except MalformedRecord as error:
                assert error == MalformedRecord(f'm{k}', record, 1 if record == 'job.json' else 3), error
            else:
                raise AssertionError(f'expected a malformed {record}')
        try:
            job(write(os.path.join(root, 'p'), spec=dict(spec, heap=8)), {spec['id']: spec})
        except MalformedRecord as error:
            assert error == MalformedRecord('p', 'job.json', 1), error
        else:
            raise AssertionError('expected a job.json the plan does not name')
        # a measuring job whose check exhausts the heap is a capacity result, and its process is never priced
        for d in os.listdir(root):
            shutil.rmtree(os.path.join(root, d))
        oom = job(write(os.path.join(root, 'oom'), statuses=(('jvm-check', 3), ('check-exact', 1))))
        assert capacity_rows([oom]) == [['int-5-permuted-unique', 4, 'measure', 'jvm-check', 'model', 'glibc 2.39',
                                         'heap-exhausted', 3, 'no result', '1', 0, 0, '0.0']], capacity_rows([oom])
        assert capacity_rows([good]) == [], 'a measuring job that did not exhaust its heap is no capacity result'
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            main(root)
        assert median_interval(list(range(5))) is None and median_interval(list(range(6))) == (0, 5, 0.96875)
    finally:
        shutil.rmtree(root)
    print('selftest ok')


if __name__ == '__main__':
    if sys.argv[1:] == ['--selftest']:
        selftest()
        sys.exit()
    if sys.argv[1:2] == ['--confirm'] and len(sys.argv) == 3:
        try:
            sys.exit(confirm(sys.argv[2]))
        except (CampaignError, ratios.AnalysisError) as error:
            sys.exit(f'refused: {error!r}')
    admitted, args = ratios.admissions(sys.argv[1:])
    if not args:
        sys.exit('usage: campaign.py [--gross-1] [--gross-2] <directory> [campaign.json] | --confirm <job> | --selftest')
    try:
        main(args[0], args[1] if len(args) > 1 else None, admitted)
    except (CampaignError, ratios.AnalysisError, plan.PlanError) as error:
        sys.exit(f'refused: {error!r}')
