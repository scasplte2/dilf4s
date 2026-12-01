#!/usr/bin/env python3
"""Measured gas against a schedule's charges: one row per case, worst backend first.

Joins `ratios.py`'s table (the measured gas per case and backend) with one or two `GasRatios check` outputs (what a
schedule charges each case, and what its program evaluates to), and flags every case charged less than it costs
(UNDER) or more than twice (over2x). A case no backend priced is `unpriced`, never compared with its charge; a
measured case the schedule's check does not list is `uncharged`; a check line that does not parse is refused.

usage: compare.py <ratios table> <check output (new schedule)> [check output (old schedule)]
"""
import enum
import os
import re
import sys
from dataclasses import dataclass

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # its sibling modules, also under python -I
from ratios import Flag  # noqa: E402

KEPT = {Flag.UNCONVERGED, Flag.SPREAD, Flag.BASELINE, Flag.COLLECTIONS, Flag.NO_ACCEPTED}


class Result(enum.Enum):
    """What a case's program evaluated to in `GasRatios check`: `ok`, `false`, or `error <kind>`."""
    OK = 'ok'
    FALSE = 'false'
    ERROR = 'error'


@dataclass(frozen=True)
class Outcome:
    result: Result
    kind: str  # the error's wire kind, or ''


def outcome(text):
    """A check's third column as a typed outcome, or None for a line that is not a check row."""
    head, _, kind = text.partition(' ')
    try:
        result = Result(head)
    except ValueError:
        return None
    exact = re.fullmatch(r'[A-Za-z]+', kind) if result == Result.ERROR else text == result.value
    return Outcome(result, kind) if exact else None


def flags_of(column):
    """The backend flags in a ratios.py `flags` column, as (backend, Flag) pairs: `jvm:spread`, `rust:procs=2`, ..."""
    out = []
    for token in filter(None, column.split(',')):
        backend, _, rest = token.partition(':')
        value = rest.split('=', 1)[0]
        if rest and value in {f.value for f in Flag}:
            out.append((backend, Flag(value)))
    return out


@dataclass
class MalformedCheck(Exception):
    """A line of a `GasRatios check` output that is not `name, charge, outcome`, or names a case twice."""
    path: str
    line: int


def charges(path):
    out = {}
    for n, line in enumerate(open(path), start=1):
        f = line.rstrip('\n').split('\t')
        if len(f) != 3 or not f[0] or not re.fullmatch(r'-?[0-9]{1,19}', f[1]) or outcome(f[2]) is None or f[0] in out:
            raise MalformedCheck(path, n)
        out[f[0]] = (int(f[1]), outcome(f[2]))
    return out


def gas(text):
    """A ratios.py gas column: the measured gas, or None where the backend has no price."""
    return float(text) if text not in ('-', '') else None


def main(table, new, old=None):
    rows = [l.rstrip('\n').split('\t') for l in open(table) if not l.startswith('#')]
    ix = {h: i for i, h in enumerate(rows[0])}
    now = charges(new)
    before = charges(old) if old else {}
    print('\t'.join(['name', 'jvm_gas', 'rust_gas', 'worst', 'old', 'new', 'worst/new', 'flags']))
    for r in rows[1:]:
        name = r[0]
        if name not in now:
            print('\t'.join([name, r[ix['jvm_gas']], r[ix['rust_gas']], '-', '-', '-', '-', 'uncharged']))
            continue
        measured = [g for g in (gas(r[ix['jvm_gas']]), gas(r[ix['rust_gas']])) if g is not None]
        c, result = now[name]
        flags = [f'{backend}:{flag.value}' for backend, flag in flags_of(r[ix['flags']]) if flag in KEPT]
        if result.result != Result.OK:
            flags.append(f'{result.result.value} {result.kind}'.strip())
        o = str(before[name][0]) if name in before else '-'
        if not measured:
            flags.append('unpriced')
            print('\t'.join([name, r[ix['jvm_gas']], r[ix['rust_gas']], '-', o, str(c), '-', ','.join(flags)]))
            continue
        worst = max(measured)
        ratio = worst / c if c > 0 else float('inf')
        if ratio > 1.0:
            flags.append('UNDER')
        if 0 < ratio < 0.5:
            flags.append('over2x')
        print('\t'.join([name, r[ix['jvm_gas']], r[ix['rust_gas']], f'{worst:.0f}', o, str(c), f'{ratio:.2f}', ','.join(flags)]))


if __name__ == '__main__':
    try:
        main(*sys.argv[1:])
    except MalformedCheck as error:
        sys.exit(f'refused: {error!r}')
