#!/usr/bin/env python3
"""A calibration job's cases file: the anchor and the reference (the first two cases of `GasRatios export`), then its
shape's cases.

A shape is written as a token. `dedup:<kind>:<count>:<order>:<op>` is one unique/intersect host-input case, whose data
is a compact recipe both harnesses generate (`DedupInputs`): the baseline is one `a0` lookup, and `repeated` unique
looks up `a2` (its exact first occurrences) instead. `suite:<name>` is a fixed list of named cases of the export
(`SUITES`), each by its exact name, timed one after another in each process, in that order: every name must occur in
the export exactly once.

usage: shape.py <all cases> <out cases> <shape> | shape.py --verify <all cases> | shape.py --selftest
"""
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


class Suite(enum.Enum):
    """A named list of cases of the export: the shapes behind schedule v2's provisional prices (docs/specs/jlvm.md §7)."""
    IO_DECODE = 'io-decode'
    IO_PARSE = 'io-parse'
    IO_RATIONAL = 'io-rational'
    IO_EXPONENT = 'io-exponent'
    IO_RESULT = 'io-result'
    EXTREMA = 'extrema'
    FRAMES = 'frames'
    MAP_BOUND = 'map-bound'
    ED25519 = 'ed25519'


# the ordinary values `IoCases` decodes, parses and encodes
ORDINARY = ('a map of 46,656 3-character keys', 'a map of 1024 keys sharing a 1024-character prefix', '262,144 empty arrays',
            '262,144 empty maps', '262,144 empty texts', '262,144 nulls', '262,144 small integers', '65,536 64-bit integers',
            '512 4096-bit integers', '1024 chains of 250 nested arrays', '1 MiB of text', '1 MiB of bytes')
PROGRAMS = ('100,000 integer literals', '40,000 var reads', '20,000 additions', 'a map expression of 32,768 3-character keys',
            '2000 chains of 100 negations')
FRAME_SHAPES = ((8, 1, 1), (8, 4096, 1), (1024, 1, 1), (1024, 1, 4), (65536, 1, 1), (65536, 1, 4), (1048576, 1, 1),
                (1024, 4096, 2))
# the ground challenge GasCases finds for its fixed Ed25519 key, of 2^14 messages
GROUND = 'a ground challenge (99 Euclidean steps)'

SUITES = {
    Suite.IO_DECODE: tuple(f'decode data: {v}' for v in ORDINARY) + tuple(f'decode program: {p}' for p in PROGRAMS),
    Suite.IO_PARSE: tuple(f'parse data: {v}' for v in ORDINARY) + tuple(f'parse program: {p}' for p in PROGRAMS),
    Suite.IO_RATIONAL: tuple(f'decode rationals: {r}' for r in (
        'one Fibonacci rational of 33,219-bit parts', 'one hashed rational of 33,219-bit parts',
        '64 Fibonacci rationals of 4096-bit parts', '4096 Fibonacci rationals of 256-bit parts',
        '4096 rationals of 64-bit parts', '65,536 rationals 1/3')),
    Suite.IO_EXPONENT: ('parse program: 64 literals 7e-9999', 'parse program: 64 literals 7e-999',
                        'parse program: 64 literals 7e-99', 'parse program: 64 literals 7e-9',
                        'parse program: 64 literals 8e9999', 'parse data: 64 literals 7e-9999'),
    Suite.IO_RESULT: ('encode result: 60 rationals doubled 10 times', 'encode result: an integer doubled 18 times')
    + tuple(f'encode result: {v}' for v in ORDINARY),
    Suite.EXTREMA: ('max: a 4096-bit rational accumulator over 999 ones', 'min: a 4096-bit rational accumulator over 999 ones',
                    'max: a 4096-bit integer accumulator over 999 ones',
                    'max: a 4096-bit rational accumulator over 999 smaller 4096-bit rationals',
                    'max: a spread of 10,000 ones', 'min: a spread of 10,000 ones',
                    'max: a spread of 1000 1000-bit rationals', 'min: a spread of 1000 1000-bit rationals'),
    Suite.FRAMES: tuple(f'var: an absent key in {d} map frames of {n} keys, {p}-character prefix, 256 times'
                        for n, p, d in FRAME_SHAPES),
    Suite.MAP_BOUND: ('map: 1000 bodies returning a 16,001-weight array', 'map: 1000 bodies returning an integer',
                      'map: 4000 elements, a literal body'),
    Suite.ED25519: tuple(f'{op}: {what}' for op in ('ed25519_verify_strict', 'ed25519_verify')
                         for what in ('18-byte message', '64000-byte message', GROUND)),
}


class ShapeError(Exception):
    """A shape the cases file refuses."""


@dataclass
class Malformed(ShapeError):
    """A token that is neither `dedup:<kind>:<count>:<order>:<op>` nor `suite:<name>`, or names no such value."""
    token: str


@dataclass
class CountRange(ShapeError):
    count: int


@dataclass
class NonBijective(ShapeError):
    """`permuted` multiplies by 104729 modulo the count, a bijection only when the count is coprime to it."""
    count: int


@dataclass
class MissingCase(ShapeError):
    """A suite's case the export does not hold."""
    name: str


@dataclass
class RepeatedCase(ShapeError):
    """A name the export, or a suite, holds more than once."""
    name: str


@dataclass(frozen=True)
class Dedup:
    """One unique/intersect host-input case."""
    kind: Kind
    count: int
    order: Order
    op: Operation

    def render(self):
        return f'{self.kind.value}-{self.count}-{self.order.value}-{self.op.value}'

    def token(self):
        return f'dedup:{self.kind.value}:{self.count}:{self.order.value}:{self.op.value}'

    def cases(self):
        """The names of the cases this shape times, in order: `shape.py` writes the one recipe case."""
        return [f'dedup/{self.render()}']


@dataclass(frozen=True)
class Named:
    """A suite of named cases of the export."""
    suite: Suite

    def render(self):
        return f'suite-{self.suite.value}'

    def token(self):
        return f'suite:{self.suite.value}'

    def cases(self):
        return list(SUITES[self.suite])


def checked(n):
    if not 0 < n < 2**24:
        raise CountRange(n)
    if n % 104729 == 0:
        raise NonBijective(n)
    return n


def parse(token):
    """A shape token, typed: every field parsed into its closed type, a count within its range."""
    fields = token.split(':') if isinstance(token, str) else []
    try:
        if len(fields) == 5 and fields[0] == 'dedup' and fields[2].isascii() and fields[2].isdigit() and \
                fields[2] == str(int(fields[2])):
            return Dedup(Kind(fields[1]), checked(int(fields[2])), Order(fields[3]), Operation(fields[4]))
        if len(fields) == 2 and fields[0] == 'suite':
            return Named(Suite(fields[1]))
    except ValueError as error:
        raise Malformed(str(token)[:64]) from error
    raise Malformed(str(token)[:64])


def row(shape):
    """A dedup shape's case line (the cases file's seven fields)."""
    reads = [{'var': 'a0'}] if shape.op == Operation.UNIQUE else [{'var': 'a0'}, {'var': 'a1'}]
    baseline = {'var': 'a2' if shape.order == Order.REPEATED and shape.op == Operation.UNIQUE else 'a0'}
    compact = dict(separators=(',', ':'))
    return '\t'.join([shape.cases()[0], shape.op.value, '0', json.dumps({shape.op.value: reads}, **compact),
                      json.dumps(baseline, **compact), f'dedup:{shape.kind.value}:{shape.count}:{shape.order.value}',
                      'evaluate'])


def index(lines):
    """The export's lines by case name, each name once."""
    out = {}
    for line in lines:
        name = line.split('\t', 1)[0]
        if name in out:
            raise RepeatedCase(name[:64])
        out[name] = line
    return out


def lines(all_cases, shape):
    """The cases file's lines: the anchor, the reference, then the shape's cases."""
    units, by_name = all_cases[:2], index(all_cases[2:])
    if isinstance(shape, Dedup):
        return units + [row(shape)]
    names = shape.cases()
    for name in names:
        if names.count(name) > 1:
            raise RepeatedCase(name[:64])
        if name not in by_name:
            raise MissingCase(name[:64])
    return units + [by_name[name] for name in names]


def verify(all_cases):
    """Every suite resolves in this export."""
    for suite in Suite:
        lines(all_cases, Named(suite))


def selftest():
    """Exact parses, rows and refusals."""
    assert parse('dedup:int:65536:permuted:unique') == Dedup(Kind.INT, 65536, Order.PERMUTED, Operation.UNIQUE)
    assert parse('suite:io-decode') == Named(Suite.IO_DECODE)
    for shape in (Dedup(Kind.SHORT, 5, Order.REPEATED, Operation.UNIQUE), Named(Suite.ED25519)):
        assert parse(shape.token()) == shape, shape
    assert Dedup(Kind.SHORT, 5, Order.REPEATED, Operation.UNIQUE).render() == 'short-5-repeated-unique'
    assert Named(Suite.FRAMES).render() == 'suite-frames'
    refusals = [('dedup:int:65536:permuted', Malformed('dedup:int:65536:permuted')),
                ('dedup:int:0x10:permuted:unique', Malformed('dedup:int:0x10:permuted:unique')),
                ('dedup:int:065536:permuted:unique', Malformed('dedup:int:065536:permuted:unique')),
                ('dedup:int:16777216:permuted:unique', CountRange(16777216)),
                ('dedup:int:104729:permuted:unique', NonBijective(104729)),
                ('dedup:float:5:permuted:unique', Malformed('dedup:float:5:permuted:unique')),
                ('suite:io', Malformed('suite:io')), ('suite:io-decode:x', Malformed('suite:io-decode:x')),
                ('', Malformed('')), (None, Malformed('None'))]
    for token, expected in refusals:
        try:
            parse(token)
        except ShapeError as error:
            assert error == expected, f'{error!r} != {expected!r}'
        else:
            raise AssertionError(f'expected {expected!r}')
    assert row(parse('dedup:int:5:repeated:unique')) == (
        'dedup/int-5-repeated-unique\tunique\t0\t{"unique":[{"var":"a0"}]}\t{"var":"a2"}\tdedup:int:5:repeated\tevaluate')
    assert row(parse('dedup:short:7:ascending:intersect')).split('\t')[3:5] == [
        '{"intersect":[{"var":"a0"},{"var":"a1"}]}', '{"var":"a0"}']
    export = ['anchor\tx', 'reference\tx'] + [f'{n}\tg\t0\tp\tb\tnull\tevaluate' for s in Suite for n in SUITES[s]]
    verify(export)
    assert lines(export, Named(Suite.MAP_BOUND)) == export[:2] + [f'{n}\tg\t0\tp\tb\tnull\tevaluate' for n in SUITES[Suite.MAP_BOUND]]
    assert len(lines(export, parse('dedup:int:5:permuted:unique'))) == 3
    for broken, expected in ((export[:-1], MissingCase(SUITES[Suite.ED25519][-1])), (export + export[-1:], RepeatedCase(SUITES[Suite.ED25519][-1]))):
        try:
            verify(broken)
        except ShapeError as error:
            assert error == expected, f'{error!r} != {expected!r}'
        else:
            raise AssertionError(f'expected {expected!r}')
    assert [len(SUITES[s]) for s in Suite] == [17, 17, 6, 6, 14, 8, 8, 3, 6], [len(SUITES[s]) for s in Suite]
    assert all(len(set(SUITES[s])) == len(SUITES[s]) for s in Suite)
    print('selftest ok')


def main(args):
    if args == ['--selftest']:
        selftest()
        return
    try:
        if len(args) == 2 and args[0] == '--verify':
            with open(args[1]) as f:
                verify(f.read().splitlines())
            print(f'every suite resolves: {", ".join(f"{s.value} {len(SUITES[s])}" for s in Suite)}')
            return
        if len(args) != 3:
            sys.exit(__doc__.split('usage: ')[1])
        shape = parse(args[2])
        with open(args[0]) as f:
            out = lines(f.read().splitlines(), shape)
    except ShapeError as error:
        sys.exit(f'refused: {error!r}')
    with open(args[1], 'w') as f:
        f.write(''.join(line + '\n' for line in out))


if __name__ == '__main__':
    main(sys.argv[1:])
