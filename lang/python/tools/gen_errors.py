"""Generates the error families of `shared/schemas/*-errors.cddl` as frozen dataclasses: `python/dilf4s/errors`.

Each family (`x-error = { "kind": "A", ... // "kind": "B", ... }`, or one map `{ "kind": "A", ... }` beside a kind rule
of its one literal, `x-error-kind = "A"`: a family of one kind, as the Scala generator's profile reads it) becomes a
module: one frozen, final dataclass per kind, holding that kind's fields (camelCase names in snake_case, as the Rust
emitter names them) and its `kind` literal; a `Kind` literal of every kind in the family's order (checked against
`x-error-kind`); the family itself, the union of its kinds; and `CLASSES`, every kind's class in that order, which the
native binding indexes by a kind's position among its generated kind enum's `ALL` (never by the kind's text). A choice
of text literals becomes a `Literal` alias in the module of the first family that names it. `preview` is the SDK's own
`dilf4s.Preview`, as the schema says. A bounded array `[m*n T]` is a `tuple[T, ...]`; an array without a finite maximum
is refused, as the Scala generator's profile refuses it.

    python tools/gen_errors.py           # writes python/dilf4s/errors
    python tools/gen_errors.py --check   # fails if a written file differs (tests/test_generated.py runs it)
"""

from __future__ import annotations

import argparse
import keyword
import re
import sys
import textwrap
from dataclasses import dataclass
from enum import Enum
from pathlib import Path
from typing import Final, assert_never

ROOT: Final = Path(__file__).resolve().parents[3]
SCHEMAS: Final = ROOT / "shared" / "schemas"
OUT: Final = Path(__file__).resolve().parents[1] / "python" / "dilf4s" / "errors"
FILES: Final = (
    "codec-errors",
    "hash-errors",
    "crypto-errors",
    "proofs-errors",
    "jlvm-errors",
    "store-errors",
    "bloom-errors",
)
WIDTH: Final = 120

RULE = re.compile(r"^([a-z0-9_-]+) =(.*)$")
FIELD = re.compile(r'^(\?\s*)?"([A-Za-z0-9]+)"\s*:\s*(.+)$')
# a line's code: what comes before its first `;` outside a text or byte literal
CODE = re.compile(r'(?:[^";\']|"(?:[^"\\]|\\.)*"|\'[^\']*\')*')
IMPORT = re.compile(r"^;# import ([a-z0-9-]+) as ([a-z0-9]+)$")
# a range's end is an integer or a constant's name, which may be another schema's (`129..hash.max-safe-integer`)
RANGE_END = r"(-?[0-9]+|[a-z][a-z0-9-]*(\.[a-z][a-z0-9-]*)?)"
INT_RANGE = re.compile(rf"^{RANGE_END}\.\.{RANGE_END}$")
# the documentation of a module's CLASSES, as generated
CLASSES_DOC = (
    '"""Every kind\'s class, in the order of the family\'s kinds: '
    'the binding finds a class by its kind\'s position."""\n'
)
KIND_KEY = re.compile(r'"kind"\s*:')
# a text literal, its escapes as the shared generator reads them (`\n`, `\t`, `\r`, and `\c` for any other `c`)
LITERAL = re.compile(r'"(?:[^"\\]|\\.)*"')
ESCAPE = re.compile(r"\\(.)", re.DOTALL)
ESCAPES: Final = {"n": "\n", "t": "\t", "r": "\r"}
PASCAL = re.compile(r"[A-Z][A-Za-z0-9]*")
# the profile's `.regexp` patterns (models-gen `Profile.Patterns`; codec-errors.cddl's `profile-pattern`)
PATTERNS: Final = (
    "([0-9a-f]{2})*",
    "0x([0-9a-f]{2})*",
    "0|[1-9][0-9]*",
    "[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*",
)
ENUM_CASE = re.compile(r"\s*([A-Za-z0-9_-]+)\s*:\s*-?(?:0x[0-9A-Fa-f]+|0b[01]+|[0-9]+)\s*")
# the shared parser's identifier (RFC 8610 `id`: dots and dashes only between alphanumerics), and a number literal
IDENT = re.compile(r"[A-Za-z@_$](?:(?:-+|\.)?[A-Za-z0-9@_$])*")
IDENT_CHAR = re.compile(r"[A-Za-z0-9@_$]")
NUMBER = re.compile(r"-?(?:0x[0-9A-Fa-f]+|0b[01]+|[0-9]+(?:\.[0-9]+(?:[eE][+-]?[0-9]+)?)?)")
# a byte string literal (`h'00'`, `'text'`), and a tag's head (`#6.32`)
BYTES = re.compile(r"h?'[^']*'")
TAG = re.compile(r"#[0-9]*(?:\.[0-9]+)?")
# the operator between a type's two operands: a range (`..` inclusive, `...` exclusive) or a control (`.size`)
OPERATOR = re.compile(rf"(\.\.\.|\.\.|\.{IDENT.pattern})\s*")
# the brackets a type's groups, arrays and maps open and close (generic arguments' `<` opens only after a name)
BRACKETS: Final = {"(": ")", "[": "]", "{": "}"}
# an integer literal: decimal, hexadecimal or binary, signed
INTEGER = re.compile(r"(-?)(?:0x([0-9A-Fa-f]+)|0b([01]+)|([0-9]+))")
# the largest size the shared generator takes (a Scala Int)
MAX_SIZE: Final = 2**31 - 1
# the most significant digits of a size literal in each base that can still be a size
SIZE_DIGITS: Final = {10: 10, 16: 8, 2: 31}


@dataclass(frozen=True)
class PlainText:
    """`text` or `tstr`."""


@dataclass(frozen=True)
class SizedText:
    """A text with a `.size` bound the shared generator takes."""


@dataclass(frozen=True)
class PatternText:
    """A text or sized text with a `.regexp` pattern, its escapes read (the profile checks which once typed)."""

    pattern: str


@dataclass(frozen=True)
class UnsupportedSize:
    """A text with a `.size` bound that is no size: the shared generator's `Unsupported(SizeBound)`, a type."""

    bound: str


@dataclass(frozen=True)
class UnsupportedControl:
    """A control the shared generator does not type on its base: its `Unsupported(Control)`, a type."""


# a text-rooted type as the shared generator types it; an unsupported one stays a type until the field is checked
TextType = PlainText | SizedText | PatternText | UnsupportedSize | UnsupportedControl


class Operator(Enum):
    """The operator between a type's two operands, read from the schema: a range or a control."""

    INCLUSIVE = ".."
    EXCLUSIVE = "..."
    SIZE = ".size"
    REGEXP = ".regexp"
    DEFAULT = ".default"
    # any other control (`.cbor`, `.le`, ...), which no text takes here
    OTHER = "other"

    @staticmethod
    def of(written: str) -> Operator:
        """The operator a schema writes, any control outside this enumeration's being OTHER."""
        known = {operator.value: operator for operator in Operator if operator is not Operator.OTHER}
        return known.get(written, Operator.OTHER)


ARRAY = re.compile(
    r"^\[\s*(?:(?P<optional>\?)|(?P<plus>\+)|(?P<least>[0-9]*)\s*(?P<star>\*)\s*(?P<most>[0-9]*))?\s*(?P<element>.+?)\s*\]$"
)


# not frozen: raising an exception sets its traceback
@dataclass
class UnboundedErrorArray(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """An array field of an error with no finite maximum (`[* x]`, `[1* x]`): an error holds only what its kind bounds.

    Attributes:
        expr: The field's type, as the schema writes it.
    """

    expr: str


@dataclass
class NameClash(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """Two names one generated module would declare: a kind's class and a text alias, say.

    Attributes:
        module: The module, by its family's schema name.
        name: The name declared twice.
    """

    module: str
    name: str


@dataclass
class UnreadFamily(Exception):  # noqa: N818 - named like the Scala generator's refusals
    """A rule shaped like an error family (a map with a `"kind"`) that this reader cannot read: never skipped silently.

    Attributes:
        file: The schema file.
        name: The rule.
    """

    file: str
    name: str


@dataclass
class UnsupportedPattern(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """A `.regexp` pattern outside the profile's (`PATTERNS`), which no SDK validates.

    Attributes:
        file: The schema file.
        pattern: The pattern, its escapes read.
    """

    file: str
    pattern: str


@dataclass
class AliasCycle(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """A field type whose aliases lead back to one of themselves, so name no type.

    Attributes:
        file: The schema file of the rule reached again.
        name: That rule.
    """

    file: str
    name: str


@dataclass
class NonLiteralBound(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """A size bound's end that is neither an integer literal nor a rule naming one.

    Attributes:
        file: The schema file.
        expr: The end, as the schema writes it.
    """

    file: str
    expr: str


@dataclass
class SizeBound(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """A `.size` bound that is no size: not an integer or a range of them, or ends outside 0 to 2^31 - 1 or reversed.

    Attributes:
        file: The schema file.
        expr: The bound, as the schema writes it.
    """

    file: str
    expr: str


@dataclass
class UnknownRule(Exception):  # noqa: N818 - named like the Scala generator's refusals
    """A field type naming no rule the schema files define.

    Attributes:
        file: The schema file.
        expr: The field's type, as the schema writes it.
    """

    file: str
    expr: str


@dataclass
class UntypedField(Exception):  # noqa: N818 - named like the Scala generator's refusals
    """A field type naming a rule that is no type this generator gives a Python annotation (a choice of several types).

    Attributes:
        file: The schema file.
        expr: The field's type, as the schema writes it.
    """

    file: str
    expr: str


@dataclass
class KindsOutOfOrder(Exception):  # noqa: N818 - named like the Scala generator's refusals
    """A family whose `-kind` rule is missing or does not list the family's kinds in their order.

    Attributes:
        file: The schema file.
        name: The family.
    """

    file: str
    name: str


@dataclass
class ErrorKindField(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """A family's kind whose discriminator is not one required `"kind"` entry holding a text literal.

    Attributes:
        file: The schema file.
        name: The family.
    """

    file: str
    name: str


@dataclass
class InvalidErrorKind(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """A family's kind that is not a PascalCase identifier, so names no class.

    Attributes:
        file: The schema file.
        name: The family.
        kind: The kind, as written.
    """

    file: str
    name: str
    kind: str


@dataclass
class FreeTextInError(Exception):
    """A family's field holding free text (a text or sized text, not a pattern), through aliases and bounded arrays.

    Attributes:
        file: The schema file.
        name: The family.
        kind: The kind holding the field.
        field: The field, by its wire key.
    """

    file: str
    name: str
    kind: str
    field: str


@dataclass
class MixedTextAlternatives(Exception):  # noqa: N818 - named like the Scala generator's refusal
    """A choice naming a rule of one text literal (a named text) beside anything else, as no closed type reads it.

    Attributes:
        file: The schema file.
        name: The choice.
    """

    file: str
    name: str


def element(expr: str) -> str | None:
    """The element type of a bounded array field, one layer, as written; None when the type is no array.

    `[0*16 path-segment]`, `[0*2 uint .le 7]` and `[0*2 [0*2 uint]]` are arrays of `path-segment`, `uint .le 7` and
    `[0*2 uint]`.

    Raises:
        UnboundedErrorArray: The array has no finite maximum.
    """
    matched = ARRAY.match(expr.strip())
    if not matched:
        return None
    # the occurrence: none (exactly one), `?` (at most one) and `m*n` are bounded; `+`, `*` and `m*` are not
    if matched.group("plus") or (matched.group("star") and not matched.group("most")):
        raise UnboundedErrorArray(expr)
    return matched.group("element")


def innermost(expr: str) -> str:
    """The type a field holds through every layer of bounded arrays, each checked as `element` checks it."""
    inner = element(expr)
    return expr if inner is None else innermost(inner)


@dataclass(frozen=True)
class Rule:
    """A CDDL rule: its file, name, body (comments removed from code lines, kept as `;` lines) and doc comment."""

    file: str
    name: str
    body: str
    doc: str


@dataclass(frozen=True)
class Field:
    """One field of a kind."""

    name: str
    type: str
    optional: bool
    doc: str


@dataclass(frozen=True)
class Variant:
    """One kind of a family."""

    kind: str
    doc: str
    fields: tuple[Field, ...]


@dataclass(frozen=True)
class Alternative:
    """One map of a rule led by `"kind"`, as written: its `"kind"` entries (each optional or not, with its type)."""

    discriminators: tuple[tuple[bool, str], ...]
    doc: str
    fields: tuple[Field, ...]

    def variant(self, file: str, name: str) -> Variant:
        """This map as a kind of family `name`: one required `"kind"`, a PascalCase text literal, as the profile reads.

        Raises:
            ErrorKindField: The map has no such `"kind"`, or more than one.
            InvalidErrorKind: Its kind is not a PascalCase identifier.
        """
        match self.discriminators:
            case ((False, written),) if LITERAL.fullmatch(written):
                kind = unquote(written)
                if not PASCAL.fullmatch(kind):
                    raise InvalidErrorKind(file, name, kind)
                return Variant(kind, self.doc, self.fields)
            case _:
                raise ErrorKindField(file, name)


def read_file(file: str) -> tuple[dict[str, Rule], dict[str, str]]:
    """The rules of one schema file, and its imports (namespace to file).

    A rule starts at a line `name =` in the first column and runs to the next blank line or first-column comment,
    except inside braces it has not closed; the first-column comments just before it are its doc.
    """
    rules: dict[str, Rule] = {}
    imports: dict[str, str] = {}
    pending: list[str] = []
    current: tuple[str, list[str], str] | None = None

    def close() -> None:
        nonlocal current
        if current:
            rules[current[0]] = Rule(file, current[0], "\n".join(current[1]), current[2])
            current = None

    for line in (SCHEMAS / f"{file}.cddl").read_text(encoding="utf-8").splitlines():
        imported = IMPORT.match(line)
        started = RULE.match(line)
        open_braces = current is not None and not is_closed(current[1])
        if imported:
            imports[imported.group(2)] = imported.group(1)
        elif started:
            close()
            current = (started.group(1), [code_of(started.group(2))], comment_text(pending))
            pending = []
        elif open_braces and current:
            current[1].append(code_of(line))
        elif line.startswith(";"):
            close()
            pending.append(line)
        elif not line.strip():
            close()
            pending = []
        elif current:
            current[1].append(code_of(line))
    close()
    return rules, imports


def code_of(line: str) -> str:
    """A rule's line without its trailing comment, so no comment reads as code; a comment line is kept whole."""
    if line.strip().startswith(";"):
        return line
    code = CODE.match(line)
    end = code.end() if code else 0
    return line[:end].rstrip() if line[end:].startswith(";") else line


def ungrouped(expr: str) -> str:
    """A type without parentheses around the whole of it: `(text .regexp "p")` is `text .regexp "p"`."""
    inner = expr.strip()
    while inner.startswith("(") and bracket_end(inner) == len(inner) - 1:
        inner = inner[1:-1].strip()
    return inner


class Mark(Enum):
    """What a character outside literals is to the brackets of a type."""

    PLAIN = "plain"
    OPEN = "open"
    CLOSE = "close"
    # a closing bracket that closes none, or another than the one open
    MISMATCH = "mismatch"


def scan(expr: str) -> list[tuple[int, str, int, Mark]]:
    """Each character outside text and byte literals: its index, the depth of brackets it is in, and its mark.

    A `<` opens a generic's arguments only right after a name, and a `>` closes only them, so a map's `=>` is no
    bracket. An opening bracket is at the depth it opens, a closing one at the depth it closes.
    """
    out: list[tuple[int, str, int, Mark]] = []
    expected: list[str] = []
    quoted = escaped = in_bytes = False
    for i, c in enumerate(expr):
        if quoted:
            escaped, quoted = (False, True) if escaped else (c == "\\", c != '"')
        elif in_bytes:
            in_bytes = c != "'"
        elif c in "\"'":
            quoted, in_bytes = c == '"', c == "'"
        elif c in BRACKETS or (c == "<" and i > 0 and IDENT_CHAR.match(expr[i - 1])):
            expected.append(BRACKETS.get(c, ">"))
            out.append((i, c, len(expected), Mark.OPEN))
        elif c in BRACKETS.values() or (c == ">" and expected[-1:] == [">"]):
            closes = bool(expected) and expected[-1] == c
            out.append((i, c, len(expected), Mark.CLOSE if closes else Mark.MISMATCH))
            if not closes:
                return out
            expected.pop()
        else:
            out.append((i, c, len(expected), Mark.PLAIN))
    return out


def bracket_end(expr: str) -> int | None:
    """The index of the bracket closing the one `expr` opens with, skipping literals; None if unclosed or mismatched."""
    for i, _, depth, mark in scan(expr):
        if mark is Mark.MISMATCH:
            return None
        if mark is Mark.CLOSE and depth == 1:
            return i
    return None


def operand_end(expr: str) -> int | None:
    """Where a type's first operand ends, as the shared parser's `ty2` reads one; None when there is none.

    An operand is a group, array or map, a literal (text, bytes or number), a name (with its generic arguments), a tag
    (`#6.32(t)`), an enumeration (`&` and a group or a name) or an unwrap (`~` and a name).
    """
    if expr[:1] and expr[:1] in BRACKETS:
        end = bracket_end(expr)
        return None if end is None else end + 1
    if expr.startswith(("&", "~")):
        rest = expr[1:].lstrip()
        # an unwrap takes a name; an enumeration a group or a name
        if expr.startswith("~") and not IDENT.match(rest):
            return None
        if expr.startswith("&") and not (rest.startswith("(") or IDENT.match(rest)):
            return None
        end = operand_end(rest)
        return None if end is None else len(expr) - len(rest) + end
    tag = TAG.match(expr) if expr.startswith("#") else None
    if tag:
        rest = expr[tag.end() :]
        end = bracket_end(rest) if rest.startswith("(") else -1
        return None if end is None else tag.end() + end + 1
    literal = LITERAL.match(expr) or BYTES.match(expr) or NUMBER.match(expr)
    if literal:
        return literal.end()
    name = IDENT.match(expr)
    if name is None:
        return None
    if not expr[name.end() :].startswith("<"):
        return name.end()
    arguments = bracket_end(expr[name.end() - 1 :])
    return None if arguments is None else name.end() + arguments


def alternatives(expr: str) -> list[str]:
    """A type's choice alternatives (`a / b`), split outside literals and brackets; one for a type of no choice."""
    parts, start = [], 0
    for i, c, depth, mark in scan(expr):
        if (
            mark is Mark.PLAIN
            and c == "/"
            and depth == 0
            and expr[i - 1 : i] != "/"
            and expr[i + 1 : i + 2] not in "/="
        ):
            parts.append(expr[start:i].strip())
            start = i + 1
    return [*parts, expr[start:].strip()]


def operands(expr: str) -> tuple[str, Operator | None, str] | None:
    """A type's first operand, its operator and its second operand, as the shared parser reads one.

    A type is `a`, or `a OP b`, each operand as `operand_end` reads one. The operator is None and the second operand
    empty for one operand; None is a type of another form (a choice, an unclosed group).
    """
    written = expr.strip()
    end = operand_end(written)
    if end is None:
        return None
    first, rest = written[:end], written[end:].lstrip()
    if not rest:
        return first, None, ""
    operator = OPERATOR.match(rest)
    if operator is None:
        return None
    second = rest[operator.end() :].strip()
    return (first, Operator.of(operator.group(1)), second) if operand_end(second) == len(second) else None


def size_literal(literal: re.Match[str]) -> int:
    """An integer literal's value, read as one past the largest size when it is larger.

    Only its comparison with sizes matters, and a long literal is never converted whole (Python limits the digits of a
    decimal conversion).
    """
    sign, hexadecimal, binary, decimal = literal.groups()
    base, digits = (16, hexadecimal) if hexadecimal else (2, binary) if binary else (10, decimal)
    significant = digits.lstrip("0") or "0"
    magnitude = int(significant, base) if len(significant) <= SIZE_DIGITS[base] else MAX_SIZE + 1
    magnitude = min(magnitude, MAX_SIZE + 1)
    return -magnitude if sign else magnitude


def unquote(literal: str) -> str:
    """A text literal's text: its quotes removed and its escapes read as the shared generator reads them."""
    return ESCAPE.sub(lambda m: ESCAPES.get(m.group(1), m.group(1)), literal[1:-1])


def is_closed(lines: list[str]) -> bool:
    """Whether a rule's lines so far close every brace they open, outside literals."""
    code = "\n".join(line for line in lines if not line.strip().startswith(";"))
    marks = [(c, mark) for _, c, _, mark in scan(code)]
    return marks.count(("{", Mark.OPEN)) == marks.count(("}", Mark.CLOSE))


def comment_text(lines: list[str]) -> str:
    """Comment lines as one paragraph, without their `;` marks."""
    return " ".join(line.lstrip(";").strip() for line in lines if not line.startswith(";;")).strip()


def variants(rule: Rule) -> tuple[Alternative, ...] | None:
    """A rule's maps, each with its `"kind"` entries as written; None when it is no choice of maps with `"kind"`."""
    body = rule.body.strip()
    if not (body.startswith("{") and body.endswith("}")):
        return None
    found: list[Alternative] = []
    pending: list[str] = []
    kinds: list[tuple[bool, str]] = []
    kind_doc = ""
    fields: list[Field] = []
    # a field may run over lines (its type on the line after its colon, an array opened on one and closed on another):
    # read it as one, and a field still unfinished at the end leaves the rule unread, never silently shortened
    carry = ""
    for raw in body[1:-1].splitlines():
        line = raw.strip()
        if line.startswith(";"):
            if not carry:
                pending.append(line)
            continue
        # the code ends at a comment or at the line's end: a text left open leaves the rule unread
        code = CODE.match(line)
        rest = line[code.end() :] if code else line
        if rest and not rest.startswith(";"):
            return None
        line = line[: len(line) - len(rest)].strip()
        line = f"{carry} {line}" if carry else line
        if line.count("[") > line.count("]") or line.endswith(":"):
            carry = line
            continue
        carry = ""
        for piece in re.split(r"(//|,)", line):
            part = piece.strip()
            if part in {"", ","}:
                continue
            if part == "//":
                if not kinds:
                    return None
                found.append(Alternative(tuple(kinds), kind_doc, tuple(fields)))
                kinds, fields = [], []
                continue
            matched = FIELD.match(part)
            if not matched:
                return None
            optional, name, type_ = bool(matched.group(1)), matched.group(2), matched.group(3).strip()
            # a field left without its type runs into the next field: unread, never typed as that field
            if FIELD.match(type_):
                return None
            if name == "kind":
                # every "kind" entry, as written: a second one, or an optional one, is the family's refusal
                kind_doc = kind_doc if kinds else comment_text(pending)
                kinds.append((optional, type_))
                pending = []
            else:
                fields.append(Field(name, type_, optional, comment_text(pending)))
                pending = []
    if not kinds or carry:
        return None
    found.append(Alternative(tuple(kinds), kind_doc, tuple(fields)))
    return tuple(found)


def choices(rule: Rule) -> tuple[str, ...]:
    """The alternatives of a type choice (`a / b / "c"`)."""
    code = " ".join(line for line in rule.body.splitlines() if not line.strip().startswith(";"))
    # a `/` inside a text literal (the operation "/") or a group does not separate alternatives
    return tuple(part for part in alternatives(code) if part)


def snake(name: str) -> str:
    """`keyBytes` as `key_bytes`: the Rust emitter's field names."""
    return re.sub(r"(?<!^)([A-Z])", r"_\1", name).lower()


def attribute(name: str) -> str:
    """A field's Python attribute: its snake_case name, a Python keyword (`from`) with a trailing underscore."""
    s = snake(name)
    return f"{s}_" if keyword.iskeyword(s) else s


def imported(module: str, names: list[str]) -> list[str]:
    """`from module import names`, on one line within the width or one name per line, as ruff formats it."""
    line = f"from {module} import {', '.join(names)}"
    return [line] if len(line) <= WIDTH else [f"from {module} import (", *(f"    {n}," for n in names), ")"]


def camel(rule: str) -> str:
    """`canonical-error` as `CanonicalError`."""
    return "".join(part[:1].upper() + part[1:] for part in re.split(r"[-_]", rule))


def module_of(family: str) -> str:
    """The module of a family: its name without `-error`, in snake_case."""
    return family.removesuffix("-error").replace("-", "_")


class Schemas:
    """Every rule the error files reach, by file."""

    def __init__(self) -> None:
        """Reads the error files and every file they import."""
        self.rules: dict[str, dict[str, Rule]] = {}
        self.imports: dict[str, dict[str, str]] = {}
        todo = list(FILES)
        while todo:
            file = todo.pop()
            if file in self.rules:
                continue
            self.rules[file], self.imports[file] = read_file(file)
            todo.extend(self.imports[file].values())
        self.families: dict[tuple[str, str], tuple[Variant, ...]] = {}
        for file in FILES:
            for name, rule in self.rules[file].items():
                found = variants(rule)
                if found is not None and (len(found) > 1 or self.one_literal(file, f"{name}-kind")):
                    self.families[(file, name)] = tuple(a.variant(file, name) for a in found)
                elif found is not None:
                    # one map with a "kind" but no kind rule of one literal beside it: a record, as the profile reads it
                    continue
                elif rule.body.strip().startswith("{") and KIND_KEY.search(rule.body):
                    raise UnreadFamily(file, name)
        # no free text in a family, at any depth: a nested family is checked as itself
        for (file, name), kinds in self.families.items():
            for variant in kinds:
                held = next((f for f in variant.fields if self.free_text(file, f.type)), None)
                if held is not None:
                    raise FreeTextInError(file, name, variant.kind, held.name)
        # each text alias's home: the module of the first family that names it
        self.aliases: dict[tuple[str, str], str] = {}
        for (file, name), kinds in self.families.items():
            for variant in kinds:
                for f in variant.fields:
                    for target in self.reached(file, f.type):
                        self.aliases.setdefault(target, module_of(name))

    def reached(self, file: str, expr: str, seen: frozenset[tuple[str, str]] = frozenset()) -> list[tuple[str, str]]:
        """The choices of texts a field type names, through bounded arrays and aliases (`flag-list = [0*2 flag]`)."""
        target = self.resolve(file, innermost(expr))
        if target is None or target in seen or target in self.families or target[1] == "preview":
            return []
        if self.literals(*target) or self.enumeration(*target):
            return [target]
        alternatives = choices(self.rules[target[0]][target[1]])
        return self.reached(target[0], alternatives[0], seen | {target}) if len(alternatives) == 1 else []

    def free_text(self, file: str, expr: str, seen: frozenset[tuple[str, str]] = frozenset()) -> bool:
        """Whether a field type is free text (text or sized text, not a pattern), through bounded arrays and aliases.

        Raises:
            AliasCycle: An alias leads back to itself.
            NonLiteralBound: A `.size` bound's end that names no integer.
            SizeBound: A `.size` bound that is no size.
            UnsupportedPattern: A pattern outside the profile's.
            UntypedField: An empty group, or a text with a control the shared generator does not type.
        """
        inner = ungrouped(innermost(expr))
        if not inner:
            raise UntypedField(file, innermost(expr))
        typed = self.text_type(file, inner)
        # the field is typed first; the profile then checks what it is
        match typed:
            case None:
                pass
            case PlainText() | SizedText():
                return True
            case PatternText(pattern):
                if pattern not in PATTERNS:
                    raise UnsupportedPattern(file, pattern)
                return False
            case UnsupportedSize(bound):
                raise SizeBound(file, bound)
            case UnsupportedControl():
                raise UntypedField(file, inner)
            case _:
                assert_never(typed)
        head = inner.lstrip("( ").split(maxsplit=1)[0]
        if head in {"text", "tstr"} and len(alternatives(inner)) > 1:
            # a choice with a text is free text all the same
            return True
        if head in {"text", "tstr"}:
            # a text of no form the shared parser reads (`text .default 0 .regexp "p"`: one control to a type)
            raise UntypedField(file, inner)
        target = self.resolve(file, head)
        if target is None or target in self.families or target[1] == "preview":
            return False
        if target in seen:
            raise AliasCycle(*target)
        options = choices(self.rules[target[0]][target[1]])
        if len(options) > 1:
            # a rule of several alternatives is typed alternative by alternative, for their refusals
            for option in options:
                self.text_type(target[0], option)
            return False
        return len(options) == 1 and self.free_text(target[0], options[0], seen | {target})

    def one_literal(self, file: str, name: str) -> bool:
        """Whether rule `name` of `file` is one text literal (a family of one kind's kind rule)."""
        rule = self.rules[file].get(name)
        if rule is None:
            return False
        alternatives = choices(rule)
        return len(alternatives) == 1 and LITERAL.fullmatch(alternatives[0]) is not None

    def text_type(self, file: str, expr: str) -> TextType | None:
        """A text-rooted type as the shared generator types it (`Schema.ty` and `control`); None for any other type.

        `.size` on a plain text sizes it, or is `UnsupportedSize` when its bound is no size; `.default` leaves its
        base's type; `.regexp` on a plain or sized text, its operand a text literal, is a pattern; any other control
        on a text, and `.regexp` on anything else, is `UnsupportedControl`. An unsupported type stays a type, which an
        enclosing control may replace, as the shared generator's does; a failure (a bound's end that names no
        integer) is raised at once. A choice is typed alternative by alternative, for their failures, and is no one
        text; a range's ends must name integers.

        Raises:
            AliasCycle: A bound's rule leads back to itself.
            NonLiteralBound: A size bound's or a range's end that names no integer.
        """
        written = ungrouped(expr)
        choice = alternatives(written)
        if len(choice) > 1:
            for alternative in choice:
                self.text_type(file, alternative)
            return None
        parts = operands(written)
        if parts is None:
            return None
        first, operator, second = parts
        if operator is None:
            return PlainText() if first in {"text", "tstr"} else None
        if operator is Operator.INCLUSIVE or operator is Operator.EXCLUSIVE:
            # an integer range, its ends naming integers (`text .. 8` names none), is no text
            self.int_of(file, first)
            self.int_of(file, second)
            return None
        base = self.text_type(file, first)
        match operator:
            case Operator.DEFAULT:
                return base
            case Operator.REGEXP:
                pattern = ungrouped(second)
                textual = isinstance(base, PlainText | SizedText) and LITERAL.fullmatch(pattern)
                return PatternText(unquote(pattern)) if textual else UnsupportedControl()
            case Operator.SIZE if isinstance(base, PlainText):
                return SizedText() if self.size_fits(file, second) else UnsupportedSize(second.strip())
            case Operator.SIZE | Operator.OTHER:
                return None if base is None else UnsupportedControl()
            case _:
                assert_never(operator)

    def size_fits(self, file: str, bound: str) -> bool:
        """Whether a `.size` bound is a size or a range of sizes from 0 to 2^31 - 1, as the shared generator's `sizes`.

        A single bound is a literal or a name, which must name an integer; any other operand is no size.

        Raises:
            AliasCycle: An end's rule leads back to itself.
            NonLiteralBound: An end that names no integer.
        """
        parts = operands(ungrouped(bound))
        if parts is None:
            return False
        first, operator, second = parts
        if operator is Operator.INCLUSIVE or operator is Operator.EXCLUSIVE:
            lo, hi = self.int_of(file, first), self.int_of(file, second)
            return 0 <= lo <= hi <= MAX_SIZE and (operator is Operator.INCLUSIVE or hi > lo)
        single = LITERAL.fullmatch(first) or BYTES.fullmatch(first) or NUMBER.fullmatch(first) or IDENT.fullmatch(first)
        return operator is None and single is not None and 0 <= self.int_of(file, first) <= MAX_SIZE

    def int_of(self, file: str, expr: str, seen: frozenset[tuple[str, str]] = frozenset()) -> int:
        """The integer a size bound's end is, a literal or a rule naming one, read as `size_literal` reads it.

        Raises:
            AliasCycle: A rule leads back to itself.
            NonLiteralBound: The end names no integer.
        """
        written = ungrouped(expr)
        literal = INTEGER.fullmatch(written)
        if literal:
            return size_literal(literal)
        target = self.resolve(file, written) if IDENT.fullmatch(written) else None
        if target is None:
            raise NonLiteralBound(file, written)
        if target in seen:
            raise AliasCycle(*target)
        alternatives = choices(self.rules[target[0]][target[1]])
        if len(alternatives) != 1:
            raise NonLiteralBound(file, written)
        return self.int_of(target[0], alternatives[0], seen | {target})

    def resolve(self, file: str, ref: str) -> tuple[str, str] | None:
        """The (file, rule) a reference names, or None when it is not a rule."""
        namespace, _, name = ref.rpartition(".")
        target = self.imports[file].get(namespace) if namespace else file
        if target is None or name not in self.rules.get(target, {}):
            return None
        return (target, name)

    def enumeration(self, file: str, name: str) -> tuple[str, ...] | None:
        """The labels of a rule that is a labelled integer enumeration (`&(left: 1, right: 2)`), or None."""
        code = " ".join(line for line in self.rules[file][name].body.splitlines() if not line.strip().startswith(";"))
        matched = re.fullmatch(r"\s*&\((.*)\)\s*", code)
        if not matched:
            return None
        # the profile's integers (decimal, 0x, 0b, signed), and one trailing comma at most
        cases = matched.group(1).split(",")
        cases = cases[:-1] if len(cases) > 1 and not cases[-1].strip() else cases
        labels = [ENUM_CASE.fullmatch(case) for case in cases]
        return tuple(m.group(1) for m in labels if m) if all(labels) else None

    def texts_of(self, file: str, name: str) -> tuple[str, ...]:
        """A closed type's members as Python names them: a choice's texts, or an enumeration's labels."""
        return self.literals(file, name) or self.enumeration(file, name) or ()

    def kind_of_one(self, file: str, name: str) -> bool:
        """Whether rule `name` of `file` is the kind rule of a family of one kind beside it (`w-kind` of `w`)."""
        family = self.families.get((file, name.removesuffix("-kind")), ())
        return name.endswith("-kind") and len(family) == 1 and self.one_literal(file, name)

    def member(self, file: str, ref: str) -> str | None:
        """The text of a rule of one text literal a choice names (a named text), never a family of one kind's kinds."""
        target = self.resolve(file, ref)
        if target is None or self.kind_of_one(*target) or not self.one_literal(*target):
            return None
        return unquote(choices(self.rules[target[0]][target[1]])[0])

    def kind_texts(self, file: str, name: str) -> tuple[str, ...] | None:
        """The kinds a family's kind rule lists, as the profile reads one: its text literals or its named texts."""
        parts = choices(self.rules[file][name])
        if all(LITERAL.fullmatch(p) for p in parts):
            return tuple(unquote(p) for p in parts)
        members = [self.member(file, p) for p in parts]
        named = [m for m in members if m is not None]
        if named and len(named) != len(parts):
            raise MixedTextAlternatives(file, name)
        return tuple(named) if named else None

    def literals(self, file: str, name: str, seen: frozenset[tuple[str, str]] = frozenset()) -> tuple[str, ...] | None:
        """The texts of a rule that is a choice of text literals (through other such rules), or None.

        Raises:
            AliasCycle: The choice names itself, through other rules.
            MixedTextAlternatives: The choice names a rule of one text literal beside anything else.
        """
        parts = choices(self.rules[file][name])
        named = [p for p in parts if self.member(file, p) is not None]
        if named and len(named) != len(parts):
            raise MixedTextAlternatives(file, name)
        out: list[str] = []
        for part in parts:
            if LITERAL.fullmatch(part):
                out.append(unquote(part))
                continue
            target = self.resolve(file, part)
            if target is not None and target in seen | {(file, name)}:
                raise AliasCycle(*target)
            nested = self.literals(*target, seen | {(file, name)}) if target else None
            if nested is None:
                return None
            out.extend(nested)
        return tuple(out)

    def python_type(
        self, file: str, expr: str, home: str, seen: frozenset[tuple[str, str]] = frozenset()
    ) -> tuple[str, set[str]]:
        """A field type's Python annotation, and the modules it needs: a bounded array is a tuple of its elements.

        Raises:
            AliasCycle: An alias leads back to itself.
        """
        inner = element(expr)
        if inner is not None:
            annotation, modules = self.python_type(file, inner, home, seen)
            return f"tuple[{annotation}, ...]", modules
        # a sized pattern, `(text .size (0..n)) .regexp "..."`, is its parenthesised base's type
        head = expr.lstrip("( ").split(maxsplit=1)[0]
        if head in {"text", "tstr"}:
            return "str", set()
        if head in {"uint", "int", "nint"} or INT_RANGE.match(head):
            return "int", set()
        if head == "bool":
            return "bool", set()
        if head in {"bytes", "bstr"}:
            return "bytes", set()
        target = self.resolve(file, head)
        if target is None:
            raise UnknownRule(file, expr)
        if target[1] == "preview":
            return "Preview", {"preview"}
        if target in self.families:
            module = module_of(target[1])
            name = camel(target[1])
            return (name, set()) if module == home else (f"{module}.{name}", {module})
        if target in self.aliases:
            module = self.aliases[target]
            name = camel(target[1])
            return (name, set()) if module == home else (f"{module}.{name}", {module})
        if target in seen:
            raise AliasCycle(*target)
        alternatives = choices(self.rules[target[0]][target[1]])
        if len(alternatives) == 1:
            return self.python_type(target[0], alternatives[0], home, seen | {target})
        raise UntypedField(file, expr)


def docstring(text: str, indent: str, attributes: list[tuple[str, str]] | None = None) -> list[str]:
    """A docstring, wrapped, with a Google-style attribute list."""
    width = WIDTH - len(indent)
    summary = text or "No description."
    lines = textwrap.wrap(summary.replace("\\", "\\\\"), width=width - 3)
    lines[-1] += "." if not lines[-1].endswith((".", ":", ")")) else ""
    if attributes:
        lines += ["", "Attributes:"]
        for name, doc in attributes:
            body = (doc or "See the schema.").replace("\\", "\\\\")
            wrapped = textwrap.wrap(f"{name}: {body}", width=width - 4, subsequent_indent="    ")
            lines += [f"    {w}" for w in wrapped]
    if len(lines) == 1 and len(lines[0]) + 6 <= width:
        return [f'{indent}"""{lines[0]}"""']
    out = [f'{indent}"""{lines[0]}']
    out += [f"{indent}{line}" if line else "" for line in lines[1:]]
    out.append(f'{indent}"""')
    return out


def literal(name: str, texts: tuple[str, ...]) -> list[str]:
    """A `Literal` alias, one text per line when it does not fit on one."""
    one = f"{name}: TypeAlias = Literal[{', '.join(repr_text(t) for t in texts)}]"
    if len(one) <= WIDTH:
        return [one]
    return [f"{name}: TypeAlias = Literal[", *[f"    {repr_text(t)}," for t in texts], "]"]


def repr_text(text: str) -> str:
    """A text as a double-quoted Python literal, a control character escaped as the schema escapes it."""
    escaped = text.replace("\\", "\\\\").replace('"', '\\"')
    return '"' + escaped.replace("\n", "\\n").replace("\t", "\\t").replace("\r", "\\r") + '"'


def union(name: str, members: list[str]) -> list[str]:
    """A union alias, one member per line when it does not fit on one."""
    one = f"{name}: TypeAlias = {' | '.join(members)}"
    if len(one) <= WIDTH:
        return [one]
    inner = f"    {' | '.join(members)}"
    if len(inner) <= WIDTH:
        return [f"{name}: TypeAlias = (", inner, ")"]
    return [f"{name}: TypeAlias = (", *[f"    {m}" if i == 0 else f"    | {m}" for i, m in enumerate(members)], ")"]


def render(schemas: Schemas, file: str, name: str, found: tuple[Variant, ...]) -> str:
    """One family's module."""
    home = module_of(name)
    rule = schemas.rules[file][name]
    kind_rule = schemas.rules[file].get(f"{name}-kind")
    kinds = tuple(v.kind for v in found)
    if kind_rule is None or schemas.kind_texts(file, kind_rule.name) != kinds:
        raise KindsOutOfOrder(file, name)
    needed: set[str] = set()
    classes: list[str] = []
    # a field named `field` would shadow `dataclasses.field` in its class: the module then imports it by another name
    helper = "dataclass_field" if any(attribute(f.name) == "field" for v in found for f in v.fields) else "field"
    for variant in found:
        annotations = []
        for f in variant.fields:
            annotation, modules = schemas.python_type(file, f.type, home)
            needed |= modules
            attr = attribute(f.name)
            # an escaped keyword's docstring keeps the wire key visible
            doc = (
                f.doc if attr == snake(f.name) else f"{(f.doc or 'See the schema.').rstrip('.')} (wire key `{f.name}`)."
            )
            annotations.append((attr, f"{annotation} | None" if f.optional else annotation, doc))
        lines = ["", "", "", "@final", "@dataclass(frozen=True, slots=True)", f"class {variant.kind}:"]
        lines += docstring(variant.doc, "    ", [(n, d) for n, _, d in annotations] or None)
        lines.append("")
        lines += [f"    {n}: {a}" for n, a, _ in annotations]
        lines.append(f'    kind: Literal["{variant.kind}"] = {helper}(default="{variant.kind}", init=False)')
        classes.append("\n".join(lines))
    homed = [target for target, module in schemas.aliases.items() if module == home]
    declared = [camel(t[1]) for t in homed] + [f"{camel(name)}Kind", camel(name), "CLASSES"] + list(kinds)
    clash = next((n for i, n in enumerate(declared) if n in declared[:i]), None)
    if clash is not None:
        raise NameClash(name, clash)
    aliases = [literal(camel(target[1]), schemas.texts_of(*target)) for target in homed]
    header = [
        f'"""GENERATED by lang/python/tools/gen_errors.py from shared/schemas/{file}.cddl (`{name}`). Do not edit.',
        "",
        *textwrap.wrap((rule.doc or "An error family.").replace("\\", "\\\\"), width=WIDTH),
        '"""',
        "",
        # the families refer to each other (a decode reason holds a canonical error, whose type mismatch holds a
        # schema reason, which holds decode reasons' texts): annotations are read only once every module is loaded
        "from __future__ import annotations",
        "",
        "from dataclasses import dataclass"
        + (", field" if helper == "field" else f"\nfrom dataclasses import field as {helper}"),
        "from typing import Final, Literal, TypeAlias, final",
    ]
    imports = sorted(m for m in needed if m != "preview")
    if "preview" in needed:
        header += ["", "from dilf4s._preview import Preview"]
    if imports:
        header += ([] if "preview" in needed else [""]) + imported("dilf4s.errors", imports)
    body = [*header]
    for alias in aliases:
        body += ["", *alias]
    body += ["", *literal(f"{camel(name)}Kind", kinds)]
    out = "\n".join(body) + "".join(classes) + "\n\n\n"
    out += "\n".join(union(camel(name), list(kinds))) + "\n"
    out += "\n" + "\n".join(classes_of(kinds)) + "\n"
    out += CLASSES_DOC
    return out


def classes_of(kinds: tuple[str, ...]) -> list[str]:
    """`CLASSES`, the tuple of every kind's class in the family's order, one per line when it does not fit on one."""
    members = ", ".join(kinds) + ("," if len(kinds) == 1 else "")
    one = f"CLASSES: Final = ({members})"
    if len(one) <= WIDTH:
        return [one]
    return ["CLASSES: Final = (", *[f"    {k}," for k in kinds], ")"]


def render_init(schemas: Schemas) -> str:
    """The package: every family's module, by the family's schema name."""
    modules = sorted(module_of(name) for _, name in schemas.families)
    lines = [
        '"""GENERATED by lang/python/tools/gen_errors.py from shared/schemas/*-errors.cddl. Do not edit.',
        "",
        "The error families of the schemas, one module each: a frozen dataclass per kind, the family's `Kind`",
        "literal and the family as the union of its kinds. A refusal names its family by module, as",
        "`canonical.TypeMismatch`.",
        '"""',
        "",
        "from types import ModuleType",
        "from typing import Final",
        "",
        "from dilf4s.errors import (",
        *[f"    {m}," for m in modules],
        ")",
        "",
        "FAMILIES: Final[dict[str, ModuleType]] = {",
        *[f'    "{name}": {module_of(name)},' for _, name in sorted(schemas.families, key=lambda k: k[1])],
        "}",
        '"""Every family\'s module, by the family\'s schema name."""',
        "",
        "__all__ = [",
        *[f"    {repr_text(m)}," for m in ["FAMILIES", *modules]],
        "]",
    ]
    return "\n".join(lines) + "\n"


def outputs() -> dict[Path, str]:
    """Every file the generator writes, and its text."""
    schemas = Schemas()
    files = {OUT / f"{module_of(name)}.py": render(schemas, f, name, v) for (f, name), v in schemas.families.items()}
    files[OUT / "__init__.py"] = render_init(schemas)
    return files


def main() -> int:
    """Writes the modules, or with `--check` reports any that differ."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="fail if a generated file is stale")
    args = parser.parse_args()
    files = outputs()
    stale = sorted(p.name for p, text in files.items() if not p.exists() or p.read_text(encoding="utf-8") != text)
    extra = sorted(p.name for p in OUT.glob("*.py") if p not in files)
    if args.check:
        for name in stale + extra:
            print(f"stale: python/dilf4s/errors/{name}", file=sys.stderr)
        return 1 if stale or extra else 0
    OUT.mkdir(parents=True, exist_ok=True)
    for path, text in files.items():
        path.write_text(text, encoding="utf-8")
    for name in extra:
        (OUT / name).unlink()
    return 0


if __name__ == "__main__":
    sys.exit(main())
