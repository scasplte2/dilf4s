#!/usr/bin/env python3
"""The job matrix of a calibration campaign (`gas-calibration.yml`), from its plan (`campaign.json`).

A plan has `measure` groups, each a cartesian product of backends, kinds, counts, orders and operations, run as `jobs`
independent runner jobs per shape and backend, each starting `processes` measuring processes of `rounds` rounds
(JVM heap `heap` GiB; 4 is the reference configuration), and `capacity` groups: one JVM check per operation and heap,
which records whether the shape evaluates in that heap at all. A group may name its runner image (`runner`, default
ubuntu-latest). Prints `matrix=<json>` for `$GITHUB_OUTPUT`.

usage: plan.py <campaign.json> | plan.py --selftest
"""
import enum
import itertools
import json
import sys
from dataclasses import dataclass


class Backend(enum.Enum):
    JVM = 'jvm'
    RUST = 'rust'


class Kind(enum.Enum):
    INT = 'int'
    SHORT = 'short'
    PREFIX = 'prefix'


class Order(enum.Enum):
    ASCENDING = 'ascending'
    DESCENDING = 'descending'
    PERMUTED = 'permuted'
    REPEATED = 'repeated'


class Operation(enum.Enum):
    UNIQUE = 'unique'
    INTERSECT = 'intersect'


class Runner(enum.Enum):
    """A GitHub-hosted runner image: its glibc decides how the Rust harness's allocator defers work."""
    LATEST = 'ubuntu-latest'
    NOBLE = 'ubuntu-24.04'


class Mode(enum.Enum):
    MEASURE = 'measure'
    CAPACITY = 'capacity'


class PlanError(Exception):
    """A plan the matrix refuses."""


@dataclass
class InvalidField(PlanError):
    group: int
    field: str


@dataclass
class TooManyJobs(PlanError):
    jobs: int


MAX_JOBS = 256
# the largest array of each kind within the canonical weight cap (README.md)
MAX_COUNT = {Kind.INT: 16777215, Kind.SHORT: 1864135, Kind.PREFIX: 16241}


def positive(group, g, name, upper):
    v = g.get(name)
    if not isinstance(v, int) or isinstance(v, bool) or not 0 < v <= upper:
        raise InvalidField(group, name)
    return v


def values(group, g, name, kind):
    v = g.get(name)
    if not isinstance(v, list) or not v:
        raise InvalidField(group, name)
    try:
        return [kind(x) for x in v]
    except (ValueError, TypeError) as error:
        raise InvalidField(group, name) from error


def counts(group, g):
    v = g.get('counts')
    if not isinstance(v, list) or not v or any(
            not isinstance(n, int) or isinstance(n, bool) or not 0 < n < 2**24 or n % 104729 == 0 for n in v):
        raise InvalidField(group, 'counts')
    return v


def runner(group, g):
    try:
        return Runner(g.get('runner', Runner.LATEST.value))
    except ValueError as error:
        raise InvalidField(group, 'runner') from error


def matrix(plan):
    if not isinstance(plan, dict) or not all(isinstance(plan.get(k, []), list) for k in ('measure', 'capacity')) or \
            not all(isinstance(g, dict) for k in ('measure', 'capacity') for g in plan.get(k, [])):
        raise InvalidField(-1, 'plan')
    jobs = []
    for i, g in enumerate(plan.get('measure', [])):
        rounds, processes, per = positive(i, g, 'rounds', 1001), positive(i, g, 'processes', 20), positive(i, g, 'jobs', 64)
        heap, image = positive(i, g, 'heap', 64), runner(i, g)
        product = itertools.product(values(i, g, 'kinds', Kind), counts(i, g), values(i, g, 'orders', Order),
                                    values(i, g, 'ops', Operation), values(i, g, 'backends', Backend), range(1, per + 1))
        for kind, n, order, op, be, job in product:
            if n > MAX_COUNT[kind]:
                raise InvalidField(i, 'counts')
            jobs.append(dict(mode=Mode.MEASURE.value, backend=be.value, kind=kind.value, count=n, order=order.value,
                             op=op.value, rounds=rounds, processes=processes, heap=heap, job=job, runner=image.value))
    for i, g in enumerate(plan.get('capacity', []), start=len(plan.get('measure', []))):
        heaps, image = g.get('heaps'), runner(i, g)
        if not isinstance(heaps, list) or not heaps or any(
                not isinstance(h, int) or isinstance(h, bool) or not 0 < h <= 64 for h in heaps):
            raise InvalidField(i, 'heaps')
        for kind, n, order, op, heap in itertools.product(values(i, g, 'kinds', Kind), counts(i, g),
                                                          values(i, g, 'orders', Order), values(i, g, 'ops', Operation),
                                                          heaps):
            if n > MAX_COUNT[kind]:
                raise InvalidField(i, 'counts')
            jobs.append(dict(mode=Mode.CAPACITY.value, backend=Backend.JVM.value, kind=kind.value, count=n,
                             order=order.value, op=op.value, rounds=0, processes=0, heap=heap, job=1, runner=image.value))
    if not 0 < len(jobs) <= MAX_JOBS:
        raise TooManyJobs(len(jobs))
    for k, j in enumerate(jobs, start=1):
        j['id'] = (f"{k:03d}-{j['mode']}-{j['backend']}-{j['kind']}-{j['count']}-{j['order']}-{j['op']}-h{j['heap']}-j{j['job']}"
                   + ('' if j['runner'] == Runner.LATEST.value else f"-{j['runner']}"))
    return jobs


def selftest():
    """Exact expansion and exact refusals."""
    group = dict(backends=['jvm', 'rust'], kinds=['int'], counts=[65536], orders=['permuted', 'repeated'], ops=['unique'],
                 jobs=2, processes=3, rounds=31, heap=4)
    jobs = matrix(dict(measure=[group, dict(group, backends=['rust'], orders=['permuted'], jobs=1, runner='ubuntu-24.04')],
                       capacity=[dict(kinds=['int'], counts=[16777215], orders=['permuted'], ops=['unique', 'intersect'],
                                      heaps=[4, 12])]))
    ids = [j['id'] for j in jobs]
    assert ids == ['001-measure-jvm-int-65536-permuted-unique-h4-j1', '002-measure-jvm-int-65536-permuted-unique-h4-j2',
                   '003-measure-rust-int-65536-permuted-unique-h4-j1', '004-measure-rust-int-65536-permuted-unique-h4-j2',
                   '005-measure-jvm-int-65536-repeated-unique-h4-j1', '006-measure-jvm-int-65536-repeated-unique-h4-j2',
                   '007-measure-rust-int-65536-repeated-unique-h4-j1', '008-measure-rust-int-65536-repeated-unique-h4-j2',
                   '009-measure-rust-int-65536-permuted-unique-h4-j1-ubuntu-24.04',
                   '010-capacity-jvm-int-16777215-permuted-unique-h4-j1',
                   '011-capacity-jvm-int-16777215-permuted-unique-h12-j1',
                   '012-capacity-jvm-int-16777215-permuted-intersect-h4-j1',
                   '013-capacity-jvm-int-16777215-permuted-intersect-h12-j1'], ids
    assert jobs[0] == dict(mode='measure', backend='jvm', kind='int', count=65536, order='permuted', op='unique', rounds=31,
                           processes=3, heap=4, job=1, runner='ubuntu-latest', id=ids[0]), jobs[0]
    assert jobs[9]['processes'] == 0 and jobs[9]['rounds'] == 0 and jobs[9]['backend'] == 'jvm', jobs[9]
    refusals = [
        (dict(measure=[dict(group, kinds=['prefix'], counts=[16242])]), InvalidField(0, 'counts')),
        (dict(measure=[dict(group, counts=[104729])]), InvalidField(0, 'counts')),
        (dict(measure=[dict(group, orders=['sorted'])]), InvalidField(0, 'orders')),
        (dict(measure=[dict(group, rounds=0)]), InvalidField(0, 'rounds')),
        (dict(measure=[dict(group, heap=True)]), InvalidField(0, 'heap')),
        (dict(measure=[dict(group, runner='macos-latest')]), InvalidField(0, 'runner')),
        (dict(measure=[group], capacity=[dict(kinds=['int'], counts=[5], orders=['permuted'], ops=['unique'], heaps=[])]),
         InvalidField(1, 'heaps')),
        (dict(capacity=[dict(kinds=['int'], counts=[5], orders=['permuted'], ops=['unique'], heaps=[True])]),
         InvalidField(0, 'heaps')),
        (dict(measure=[dict(group, jobs=64, processes=1, kinds=['int', 'short'], orders=['permuted', 'repeated'])]),
         TooManyJobs(512)),
        (dict(), TooManyJobs(0)),
        ([], InvalidField(-1, 'plan')),
        (dict(measure=[None]), InvalidField(-1, 'plan')),
        (dict(measure=None), InvalidField(-1, 'plan')),
        (dict(measure={}), InvalidField(-1, 'plan')),
    ]
    for plan, expected in refusals:
        try:
            matrix(plan)
        except PlanError as error:
            assert error == expected, f'{error!r} != {expected!r}'
        else:
            raise AssertionError(f'expected {expected!r}')
    print('selftest ok')


if __name__ == '__main__':
    if sys.argv[1:] == ['--selftest']:
        selftest()
        sys.exit()
    try:
        with open(sys.argv[1]) as f:
            print('matrix=' + json.dumps(matrix(json.load(f)), separators=(',', ':')))
    except PlanError as error:
        sys.exit(f'refused: {error!r}')
