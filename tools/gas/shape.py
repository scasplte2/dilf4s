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
    """A named list of cases of the export: the shapes behind schedule v2's campaign prices and input and result rates
    (docs/specs/jlvm.md §7)."""
    IO_DECODE = 'io-decode'
    IO_PARSE = 'io-parse'
    IO_RATIONAL = 'io-rational'
    IO_EXPONENT = 'io-exponent'
    IO_RESULT = 'io-result'
    EXTREMA = 'extrema'
    FRAMES = 'frames'
    MAP_BOUND = 'map-bound'
    ED25519 = 'ed25519'


class Work(enum.Enum):
    """What a case times, its cases-file seventh field (`GasCases.Work`)."""
    EVALUATE = 'evaluate'
    PARSE_PROGRAM = 'parse-program'
    DECODE_PROGRAM = 'decode-program'
    DECODE_DATA = 'decode-data'
    PARSE_DATA = 'parse-data'
    ENCODE_RESULT = 'encode-result'


@dataclass(frozen=True)
class Case:
    """A case's identity in a cases file: its exact name, its group (an operation, or the rate it is charged at) and its
    work."""
    name: str
    group: str
    work: Work


# the export's first two cases, the units every case is timed against (GasCases.AnchorName, GasCases.ReferenceName)
ANCHOR = Case('anchor: secp256k1_verify, 18-byte message', 'anchor', Work.EVALUATE)
REFERENCE = Case('reference: sha256, 1024 bytes', 'reference', Work.EVALUATE)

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


def named(group, work, names):
    return tuple(Case(n, group, work) for n in names)


SUITES = {
    Suite.IO_DECODE: named('dataByte', Work.DECODE_DATA, (f'decode data: {v}' for v in ORDINARY))
    + named('programByte', Work.DECODE_PROGRAM, (f'decode program: {p}' for p in PROGRAMS)),
    Suite.IO_PARSE: named('dataByte', Work.PARSE_DATA, (f'parse data: {v}' for v in ORDINARY))
    + named('programByte', Work.PARSE_PROGRAM, (f'parse program: {p}' for p in PROGRAMS)),
    # each width's Fibonacci pair (Euclid's worst case) beside its Jacobsthal pair (a worst case of the binary gcd's,
    # which the JVM and Rust run on parts this close in length); the charge counts each part's bytes in whole limbs of
    # 8, rounded up, so the Jacobsthal parts of 520, 512 and 112 down to 24 bytes are the widest at their charge, and
    # the 33-byte and 33,219-bit (4153-byte) parts the narrowest; parts held in their heads are charged the gcd limbs
    # alone: (2^64 - 3)/(2^63 + 3), and its negation, take the JVM's binary gcd 63 iterations
    Suite.IO_RATIONAL: named('inputRationalLimbs2', Work.DECODE_DATA, (f'decode rationals: {r}' for r in (
        'one Fibonacci rational of 33,219-bit parts', 'one Jacobsthal rational of 33,219-bit parts',
        'one hashed rational of 33,219-bit parts', '64 Jacobsthal rationals of 4160-bit parts',
        '64 Fibonacci rationals of 4096-bit parts', '64 Jacobsthal rationals of 4096-bit parts',
        '768 Jacobsthal rationals of 896-bit parts', '896 Jacobsthal rationals of 832-bit parts',
        '1024 Jacobsthal rationals of 768-bit parts', '1152 Jacobsthal rationals of 704-bit parts',
        '1280 Jacobsthal rationals of 640-bit parts', '1536 Jacobsthal rationals of 576-bit parts',
        '1792 Jacobsthal rationals of 512-bit parts', '2048 Jacobsthal rationals of 448-bit parts',
        '2560 Jacobsthal rationals of 384-bit parts', '3072 Jacobsthal rationals of 320-bit parts',
        '3072 Jacobsthal rationals of 258-bit parts', '4096 Fibonacci rationals of 256-bit parts',
        '4096 Jacobsthal rationals of 256-bit parts', '5120 Jacobsthal rationals of 192-bit parts',
        '4096 rationals of 64-bit parts', '4096 rationals (2^64 - 3)/(2^63 + 3)',
        '4096 rationals -(2^64 - 3)/(2^63 + 3)', '65,536 rationals 1/3'))),
    Suite.IO_EXPONENT: named('literalExponent', Work.PARSE_PROGRAM, (f'parse program: 64 literals {x}' for x in (
        '7e-9999', '7e-999', '7e-99', '7e-9', '8e9999')))
    + named('literalExponent', Work.PARSE_DATA, ('parse data: 64 literals 7e-9999',)),
    Suite.IO_RESULT: named('resultByte', Work.ENCODE_RESULT, tuple(f'encode result: 60 rationals doubled {d} times' for d in (10, 15, 17))
                           + ('encode result: an integer doubled 18 times',) + tuple(f'encode result: {v}' for v in ORDINARY)
                           + ('encode result: 1024 chains of 250 nested arrays, built a level at a time',)),
    Suite.EXTREMA: tuple(Case(f'{op}: {what}', op, Work.EVALUATE) for op, what in (
        ('max', 'a 4096-bit rational accumulator over 999 ones'), ('min', 'a 4096-bit rational accumulator over 999 ones'),
        ('max', 'a 4096-bit integer accumulator over 999 ones'),
        ('max', 'a 4096-bit rational accumulator over 999 smaller 4096-bit rationals'),
        ('max', 'a spread of 10,000 ones'), ('min', 'a spread of 10,000 ones'),
        ('max', 'a spread of 1000 1000-bit rationals'), ('min', 'a spread of 1000 1000-bit rationals'))),
    Suite.FRAMES: named('var', Work.EVALUATE, (
        f'var: 16 reads of an absent key in {d} map frames of {n} keys, {p}-character prefix, 256 times'
        for n, p, d in FRAME_SHAPES)),
    Suite.MAP_BOUND: named('map', Work.EVALUATE, ('map: 1000 bodies returning a 16,001-weight array',
                                                  'map: 1000 bodies returning an integer', 'map: 4000 elements, a literal body')),
    Suite.ED25519: tuple(Case(f'{op}: {what}', op, Work.EVALUATE) for op in ('ed25519_verify_strict', 'ed25519_verify')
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
    """A suite's case, or a unit, the export does not hold."""
    name: str


@dataclass
class MismatchedCase(ShapeError):
    """A case the export holds under its name with another group or work, or a unit out of its place."""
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
        return [c.name for c in self.expected()]

    def expected(self):
        """The cases this shape times, in order, each with its group and work."""
        return [Case(f'dedup/{self.render()}', self.op.value, Work.EVALUATE)]


@dataclass(frozen=True)
class Named:
    """A suite of named cases of the export."""
    suite: Suite

    def render(self):
        return f'suite-{self.suite.value}'

    def token(self):
        return f'suite:{self.suite.value}'

    def cases(self):
        return [c.name for c in self.expected()]

    def expected(self):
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


def identity(line):
    """A case line's identity: its name, group and work (the first, second and seventh of its seven fields), or None
    for a line that is not seven fields or names no work."""
    f = line.split('\t')
    try:
        return Case(f[0], f[1], Work(f[6])) if len(f) == 7 else None
    except ValueError:
        return None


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
    """The cases file's lines: the anchor, the reference, then the shape's cases, each the export's exactly as the
    shape names it (its name, group and work)."""
    for unit, line in zip((ANCHOR, REFERENCE), all_cases[:2] + [''] * 2):
        if identity(line) != unit:
            raise MismatchedCase(unit.name)
    units, by_name = all_cases[:2], index(all_cases[2:])
    if isinstance(shape, Dedup):
        return units + [row(shape)]
    expected = shape.expected()
    for case in expected:
        if [c.name for c in expected].count(case.name) > 1:
            raise RepeatedCase(case.name[:64])
        if case.name not in by_name:
            raise MissingCase(case.name[:64])
        if identity(by_name[case.name]) != case:
            raise MismatchedCase(case.name[:64])
    return units + [by_name[c.name] for c in expected]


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
    def line(c):
        return f'{c.name}\t{c.group}\t0\tp\tb\tnull\t{c.work.value}'
    export = [line(ANCHOR), line(REFERENCE)] + [line(c) for s in Suite for c in SUITES[s]]
    verify(export)
    assert lines(export, Named(Suite.MAP_BOUND)) == export[:2] + [line(c) for c in SUITES[Suite.MAP_BOUND]]
    assert lines(export, parse('dedup:int:5:permuted:unique')) == export[:2] + [row(parse('dedup:int:5:permuted:unique'))]
    last = SUITES[Suite.ED25519][-1]
    refused = [(export[:-1], MissingCase(last.name)), (export + export[-1:], RepeatedCase(last.name)),
               (export[:-1] + [line(Case(last.name, 'ed25519_verify_strict', last.work))], MismatchedCase(last.name)),
               (export[:-1] + [line(Case(last.name, last.group, Work.DECODE_DATA))], MismatchedCase(last.name)),
               (export[:-1] + [line(last).rsplit('\t', 1)[0]], MismatchedCase(last.name)),
               (export[1:], MismatchedCase(ANCHOR.name)), ([export[1], export[0]] + export[2:], MismatchedCase(ANCHOR.name)),
               (export[:1], MismatchedCase(REFERENCE.name))]
    for broken, expected in refused:
        try:
            verify(broken)
        except ShapeError as error:
            assert error == expected, f'{error!r} != {expected!r}'
        else:
            raise AssertionError(f'expected {expected!r}')
    assert [len(SUITES[s]) for s in Suite] == [17, 17, 24, 6, 17, 8, 8, 3, 6], [len(SUITES[s]) for s in Suite]
    assert all(len({c.name for c in SUITES[s]}) == len(SUITES[s]) for s in Suite)
    assert [c.work for c in SUITES[Suite.IO_EXPONENT]] == [Work.PARSE_PROGRAM] * 5 + [Work.PARSE_DATA]
    assert Dedup(Kind.INT, 5, Order.PERMUTED, Operation.INTERSECT).expected() == [
        Case('dedup/int-5-permuted-intersect', 'intersect', Work.EVALUATE)]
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
