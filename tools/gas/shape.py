#!/usr/bin/env python3
"""One unique/intersect host-input shape as a cases file: the anchor and the reference (the first two cases of
`GasRatios export`), then the shape, whose data is a compact recipe both harnesses generate (`DedupInputs`).

The baseline is one `a0` lookup; `repeated` unique looks up `a2` (its exact first occurrences) instead.

usage: shape.py <all cases> <out cases> <int|short|prefix> <count> <ascending|descending|permuted|repeated> <unique|intersect>
"""
import argparse
import enum
import json
import sys
from dataclasses import dataclass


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


class ShapeError(Exception):
    """A shape the cases file refuses."""


@dataclass
class CountRange(ShapeError):
    count: int


@dataclass
class NonBijective(ShapeError):
    """`permuted` multiplies by 104729 modulo the count, a bijection only when the count is coprime to it."""
    count: int


def checked(n):
    if not 0 < n < 2**24:
        raise CountRange(n)
    if n % 104729 == 0:
        raise NonBijective(n)
    return n


def row(kind, n, order, op):
    reads = [{'var': 'a0'}] if op == Operation.UNIQUE else [{'var': 'a0'}, {'var': 'a1'}]
    baseline = {'var': 'a2' if order == Order.REPEATED and op == Operation.UNIQUE else 'a0'}
    compact = dict(separators=(',', ':'))
    return '\t'.join([f'dedup/{kind.value}-{n}-{order.value}-{op.value}', op.value, '0', json.dumps({op.value: reads}, **compact),
                      json.dumps(baseline, **compact), f'dedup:{kind.value}:{n}:{order.value}'])


def main():
    p = argparse.ArgumentParser(description=__doc__.split('\n\n')[0])
    p.add_argument('all_cases')
    p.add_argument('out')
    p.add_argument('kind', type=Kind)
    p.add_argument('count', type=int)
    p.add_argument('order', type=Order)
    p.add_argument('op', type=Operation)
    a = p.parse_args()
    try:
        n = checked(a.count)
    except ShapeError as error:
        sys.exit(f'refused: {error!r}')
    with open(a.all_cases) as f:
        units = [next(f), next(f)]
    with open(a.out, 'w') as f:
        f.write(''.join(units) + row(a.kind, n, a.order, a.op) + '\n')


if __name__ == '__main__':
    main()
