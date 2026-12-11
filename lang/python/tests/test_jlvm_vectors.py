"""`shared/vectors/jlvm_v3.json` through the Python API, as the reference's `JlvmVectors.run` runs it.

Each case: parse the program, the data and the host bindings (the first failure is the outcome, with no gas), add the
bindings built with shared parts, then evaluate with the case's gas limit (the file's when absent). Every case must give
the same value (canonical CBOR) or the same whole typed error (the row's error read into the generated dataclasses), the
same gas and the same ordered warning kinds and preview contents.
"""

from functools import cache
from typing import Final, cast, get_args

import pytest

from dilf4s import Err, Ok, Preview, Result, Value, jlvm
from dilf4s.core import Data, TypeMismatch, cbor_encode, hash_algorithm, json_render
from dilf4s.errors import (
    canonical,
    crypto_encoding_reason,
    crypto_subject,
    decode_reason,
    jlvm_argument_count,
    jlvm_crypto_cause,
    jlvm_crypto_reason,
    jlvm_domain_reason,
    jlvm_limit_reason,
    jlvm_malformed_reason,
    jlvm_path_refusal,
    jlvm_role,
    jlvm_type_reason,
    path_segment,
)
from dilf4s.errors import crypto as crypto_errors
from dilf4s.errors import jlvm as jlvm_errors
from dilf4s.errors import render as render_errors
from dilf4s.jlvm import (
    AmbiguousPath,
    JlvmError,
    JlvmWarning,
    Outcome,
    Program,
    decode,
    evaluate,
    from_canonical,
    parse,
    parse_value,
    render,
)
from tests.support import VECTORS as VECTOR_DIR
from tests.support import Json, Mismatch, argument, built, err, failures, load, ok, untyped, wire
from tests.support import mismatch as type_mismatch

VECTORS: Final = load("jlvm_v3.json")


def failed(error: JlvmError | TypeMismatch) -> Outcome:
    """A parse failure as an outcome: no gas, no warnings."""
    assert not isinstance(error, TypeMismatch), f"a vector's text is a str: {error!r}"
    return Outcome(gas_used=0, result=Err(error), warnings=())


def outcome_of(case: Json) -> Outcome:
    """`JlvmVectors.run`: the first parse failure (program, then data, then the bindings in code-point order of their
    names, `jlvm-vectors.cddl` `env`) is the outcome, with no gas."""
    program = parse(case["program"])
    if isinstance(program, Err):
        return failed(program.error)
    data = parse_value(case["data"])
    if isinstance(data, Err):
        return failed(data.error)
    bindings: dict[str, Value] = {}
    # str order is code-point order, whatever order the file's object holds them in
    for name, text in sorted(case.get("env", {}).items()):
        parsed = parse_value(text)
        if isinstance(parsed, Err):
            return failed(parsed.error)
        bindings[name] = parsed.value
    for name, recipe in case.get("built", {}).items():
        bindings[name] = built(recipe)
    limit = case.get("gasLimit", VECTORS["gasLimit"])
    return ok(evaluate(program.value, data.value, bindings, limit), case["name"])


type Recorded = Ok[str] | Err[JlvmError]
"""An outcome's result as the vectors record it: `Ok` of the value's canonical CBOR (hex), or `Err` of the whole
error."""


def recorded_as(o: Outcome) -> Recorded:
    """An outcome's result, as the vectors record it."""
    match o.result:
        case Ok(v):
            return Ok(ok(cbor_encode(v), "encode").hex())
        case Err(e):
            return Err(e)


def row_error(outcome: Json) -> JlvmError:
    """A row's whole error, read into the generated dataclasses."""
    error = wire(jlvm_errors.JlvmError, outcome["error"])
    assert isinstance(error, jlvm_errors.JlvmError), f"{outcome!r} is a JLVM error"
    return error


def recorded(outcome: Json) -> Recorded:
    """A row's result, as it records it."""
    return Err(row_error(outcome)) if "error" in outcome else Ok(outcome["cbor"])


def warning(row: Json) -> JlvmWarning:
    """A row's warning, read as the generated family's dataclass."""
    w = wire(JlvmWarning, row)
    assert isinstance(w, AmbiguousPath), f"{row!r} is a JLVM warning"
    return w


def warned(case: Json) -> tuple[JlvmWarning, ...]:
    """A case's warnings, as the SDK's."""
    return tuple(map(warning, case["warnings"]))


def mismatch(case: Json) -> Mismatch | None:
    """Where a case's result, gas and warnings differ from the vector's, if they do: the whole outcome kept."""
    o = outcome_of(case)
    want = (recorded(case["outcome"]), case["gasUsed"], warned(case))
    if (recorded_as(o), o.gas_used, o.warnings) == want:
        return None
    return Mismatch(case=case["name"], check="result, gas, warnings", expected=want, actual=o)


def test_every_case_gives_its_outcome_gas_and_warnings() -> None:
    n = failures(VECTORS["cases"], mismatch)
    assert n == len(VECTORS["cases"]) == 3498


def test_the_file_is_the_version_and_schedule_this_sdk_runs() -> None:
    assert VECTORS["version"] == 3, "vector version"
    assert VECTORS["language"] == jlvm.VERSION, "language version"
    assert VECTORS["schedule"] == jlvm.GAS_SCHEDULE, "gas schedule"


def test_every_jlvm_error_kind_has_a_row() -> None:
    """The coverage gate (conformance.md section 6): every kind of the family has a case, through this API, and every
    error row (each case's and each decoding's) reads whole into the family's dataclasses."""
    cases = [row_error(c["outcome"]) for c in VECTORS["cases"] if "error" in c["outcome"]]
    decodings = [row_error(d["outcome"]) for d in VECTORS["decodings"] if "error" in d["outcome"]]
    assert len(cases) == 2333, f"{len(cases)} case error rows"
    assert len(decodings) == 32, f"{len(decodings)} decoding error rows"
    kinds = {e.kind for e in cases}
    assert kinds == set(get_args(jlvm_errors.JlvmErrorKind)), "every kind, and only the family's kinds"
    families = {e.cause.kind for e in cases if isinstance(e, jlvm_errors.Crypto) and e.cause is not None}
    assert families <= set(get_args(jlvm_crypto_cause.JlvmCryptoCauseKind)), f"causes {families}"


def test_each_alias_parses_to_its_operation_with_the_rows_form_and_identity() -> None:
    assert len(VECTORS["aliases"]) == 4, "one row per alias"
    for row in VECTORS["aliases"]:
        alias = ok(parse(row["program"]), row["alias"])
        own = ok(parse(row["own"]), row["op"])
        assert alias == own, f"{row['alias']} parses as {row['op']}"
        assert ok(alias.encode(), "encode").hex() == row["cbor"], f"{row['alias']}: canonical form"
        assert ok(alias.id(), "id").hex() == row["id"], f"{row['alias']}: identity"
        assert ok(alias.id("SHA-256"), "id").hex() == row["id"], f"{row['alias']}: identity, named"
        decoded = ok(decode(bytes.fromhex(row["cbor"])), f"{row['alias']}: decode")
        assert decoded == own, f"{row['alias']}: the CBOR is the program its own name writes"


def read_as(r: Ok[Program] | Err[JlvmError | TypeMismatch]) -> Ok[str] | Err[JlvmError | TypeMismatch]:
    """A read program as the rows record it: `Ok` of its canonical CBOR (hex), or `Err` of the whole refusal."""
    match r:
        case Ok(p):
            return Ok(ok(p.encode(), "encode").hex())
        case Err(e):
            return Err(e)


MAX_CANONICAL_WEIGHT: Final[int] = 1 << 24
"""`jlvm-max-canonical-weight` (`shared/schemas/limits.cddl`)."""


def test_every_canonical_form_is_read_as_its_row_says() -> None:
    """`decodings` (jlvm.md section 1): a form built with shared parts, read by `from_canonical`, and by `decode`.
    Every form but the two too heavy to write out is read from its CBOR alike; those two are refused from their
    weight, before anything reads them. Each form that reads as a program renders exactly, those at the depth bound
    included: its rendering parses back to it."""
    rows = VECTORS["decodings"]
    assert len(rows) == 37, f"{len(rows)} decodings rows"
    unwritten: list[tuple[str, Recorded]] = []
    written = 0
    rendered: list[str] = []
    for row in rows:
        form = built(row["form"])
        want = recorded(row["outcome"])
        read = from_canonical(form)
        assert read_as(read) == want, f"{row['name']}: read {read!r}"
        if isinstance(read, Ok):
            surface = ok(render(read.value), f"{row['name']}: renders")
            assert ok(parse(surface), f"{row['name']}: its rendering parses") == read.value, row["name"]
            rendered.append(row["name"])
        if form.weight <= 1 << 20:
            decoded = decode(ok(cbor_encode(form), "encode"))
            assert read_as(decoded) == want, f"{row['name']}, from its CBOR: read {decoded!r}"
            written += 1
        else:
            unwritten.append((row["name"], want))
    overweight = Err(jlvm_errors.Limit(reason=jlvm_limit_reason.CanonicalWeight(max=MAX_CANONICAL_WEIGHT)))
    assert unwritten == [
        ("an overweight form that is not a map is Limit, before its shape is read", overweight),
        ("an overweight map with a wrong version is Limit, before its version is read", overweight),
    ], "the forms too heavy to write out as CBOR, each refused from its weight"
    assert written == 35, f"{written} decodings rows also read from their CBOR"
    assert rendered == [
        "a program of shared parts reads as itself",
        "a null var default reads as none: the canonical form drops null",
        "a var default 253 arrays deep, an empty one innermost, renders 256 deep, at the bound, and reads as itself",
        "a var default 253 maps deep, an empty one innermost, renders 256 deep, at the bound, and reads as itself",
        "a 0x-hex map key, and text with an uppercase digit or an odd count of digits, are text: the program reads as itself",
    ], "the forms that read as programs, each rendered and read back"


@cache
def vector_programs() -> tuple[Program, ...]:
    """Every program of the vectors that parses, as the Rust SDK's `programs::read` reads them: the cases' programs, the
    refused ones exactly `jlvm_parse_refusals_v2.tsv`'s (each its row's whole error), then each alias row's two texts."""
    expected = dict(line.split("\t") for line in (VECTOR_DIR / "jlvm_parse_refusals_v2.tsv").read_text().splitlines())
    assert len(expected) == 74, "expected program parse refusals"
    assert len(VECTORS["cases"]) == 3498
    assert len(VECTORS["aliases"]) == 4
    parsed_cases = [(c, parse(c["program"])) for c in VECTORS["cases"]]
    refused = {c["name"]: r.error.kind for c, r in parsed_cases if isinstance(r, Err)}
    assert refused == expected, "exact program parse refusals, by case name and error kind"
    for c, r in parsed_cases:
        if isinstance(r, Err):
            assert Err(r.error) == recorded(c["outcome"]), f"{c['name']}: the parse refusal is its row's whole error"
    accepted = [r.value for _, r in parsed_cases if isinstance(r, Ok)]
    accepted += [ok(parse(t), a["alias"]) for a in VECTORS["aliases"] for t in (a["program"], a["own"])]
    assert len(accepted) == 3432, "programs including aliases"
    return tuple(accepted)


def test_every_program_round_trips_through_its_canonical_form() -> None:
    programs = 0
    for p in vector_programs():
        text = repr(p)
        encoded = ok(p.encode(), text)
        back = ok(decode(encoded), text)
        assert back == p, f"{text}: decoded"
        assert ok(back.encode(), text) == encoded, f"{text}: re-encoded"
        assert ok(back.id(), text) == ok(p.id(), text), f"{text}: identity"
        assert ok(from_canonical(ok(p.canonical(), text)), text) == p, f"{text}: from its form"
        programs += 1
    assert programs == 3432, f"{programs} programs round-trip"


def test_every_vector_program_reads_back_from_its_rendering() -> None:
    """Rendering is exact (jlvm.md section 1), as the Rust and TypeScript SDKs' render tests run it: every program of the
    vectors that parses renders to text that parses back to the same program, with the same canonical encoding, and
    rendering that program gives the same text."""
    rendered = 0
    for p in vector_programs():
        surface = ok(render(p), repr(p))
        back = ok(parse(surface), surface[:80])
        assert back == p, f"{surface[:80]}: reads back as the same program"
        assert ok(back.encode(), surface[:80]) == ok(p.encode(), repr(p)), f"{surface[:80]}: the same encoding"
        assert render(back) == Ok(surface), f"{surface[:80]}: rendering is a fixed point"
        rendered += 1
    assert rendered == 3432, "programs rendered, aliases included"


RENDERINGS: Final = (
    ('{"object": {"if": 1}}', '{"object":{"if":1}}'),
    ('{"_result": 1}', '{"_result":1}'),
    ('[{"literal": "+"}, 1]', '[{"literal":"+"},1]'),
    ('{"literal": [1, {"a": 2}]}', '{"literal":[1,{"a":2}]}'),
    ('"0x00ff"', '"0x00ff"'),
    ('{"var": ["a", {"literal": {"k": 1}}]}', '{"var":["a",{"literal":{"k":1}}]}'),
    ('{"var": {"cat": ["a", "b"]}}', '{"var":{"cat":["a","b"]}}'),
    ('{"var": [["a.b", 0]]}', '{"var":[["a.b",0]]}'),
    ('{"+": {"var": "xs"}}', '{"+":{"var":"xs"}}'),
    ('{"let": [{"b": 1, "a": 2}, {"var": "$a"}]}', '{"let":[{"a":2,"b":1},{"var":"$a"}]}'),
    ('{"size": ["x"]}', '{"length":["x"]}'),
    ('{"var": {"literal": null}}', '{"var":{"literal":null}}'),
    ('{"var": [{"literal": null}, 1]}', '{"var":[{"literal":null},1]}'),
    ('{"var": [{"literal": "a.b"}, 1]}', '{"var":[{"literal":"a.b"},1]}'),
    ('{"let": [[["if", 1]], {"var": "$if"}]}', '{"let":[[["if",1]],{"var":"$if"}]}'),
    ('{"var": [{"literal": [1, 2]}]}', '{"var":{"literal":[1,2]}}'),
    ('{"merge": []}', '{"merge":[]}'),
)
"""Programs and their exact surfaces, the Rust SDK's `render.rs` cases: a single-key map is an object, data headed by a
call is quoted, bytes are hex text, and an alias is written by its operation's own name."""


def test_each_program_renders_to_its_exact_surface() -> None:
    assert len(RENDERINGS) == 17
    for text, surface in RENDERINGS:
        program = ok(parse(text), text)
        assert render(program) == Ok(surface), text
        assert parse(surface) == Ok(program), f"{surface} reads back"


def program_of(expr: Data) -> Program:
    """The program of a canonical expression (jlvm.cddl), built from Python data."""
    return ok(from_canonical(ok(Value.of({"jlvm": 1, "expr": expr}), "form")), "program")


def read(expr: Data) -> Result[Program, JlvmError | TypeMismatch]:
    """Reading the canonical form around a canonical expression (jlvm.cddl), built from Python data."""
    return from_canonical(ok(Value.of({"jlvm": 1, "expr": expr}), "form"))


def test_a_literal_with_no_surface_form_is_refused_by_its_reason() -> None:
    """A tree whose literal has no surface form is no program (jlvm.md section 1, "Every program has a surface form"):
    reading it is refused as rendering would refuse it. `0x`-hex text as `HexTextSurface`, a non-terminating rational
    or one past the JSON bounds as `Render` with core's own refusal of its rendering, and a value with both for its
    rendering, which comes first; of a path and its default, the path first."""
    hex_text = ok(Value.text("0xab"), "0x text")
    third = ok(Value.number(1, 3), "1/3")
    unrendered = err(json_render(third, 1 << 20), "core cannot render 1/3")
    assert unrendered == render_errors.Canonical(cause=canonical.NotJsonRepresentable(what="non-terminating rational"))
    # 10,001 decimal places: one past the scale JSON reads
    fine = ok(Value.number(1, 1 << 10001), "1/2^10001")
    over_long = render_errors.Canonical(cause=canonical.NotJsonRepresentable(what="over-long number"))

    def refused(reason: jlvm_malformed_reason.JlvmMalformedReason) -> Err[JlvmError]:
        return Err(jlvm_errors.Malformed(reason=reason))

    hex_surface, rendering = (
        refused(jlvm_malformed_reason.HexTextSurface()),
        refused(jlvm_malformed_reason.Render(cause=unrendered)),
    )
    assert read({"lit": hex_text}) == hex_surface, "0x text"
    assert read({"lit": third}) == rendering, "1/3"
    assert read({"lit": fine}) == refused(jlvm_malformed_reason.Render(cause=over_long)), "1/2^10001"
    assert read({"lit": [hex_text, third]}) == rendering, "both: the rendering first"
    assert read({"lit": {"k": hex_text}}) == hex_surface, "a map value of 0x text"
    assert render(program_of({"lit": {"0xab": 1}})) == Ok('{"literal":{"0xab":1}}'), "a 0x key is text"
    assert read({"op": "+", "args": [{"lit": 1}, {"lit": third}]}) == rendering, "an argument"
    # a computed path's literal is checked before its default
    assert read({"path": {"lit": hex_text}, "default": third}) == hex_surface, "the path first"
    assert read({"path": {"lit": third}, "default": hex_text}) == rendering, "the path first"
    # and an expression's: a program's literals are checked, and refused, in its text's order
    assert read({"path": {"arr": [{"lit": hex_text}]}, "default": third}) == hex_surface, "path first"
    assert read({"path": {"arr": [{"lit": third}]}, "default": hex_text}) == rendering, "path first"
    # a program, and nothing else, compiled programs included
    p = ok(parse('{"+": [1, 2]}'), "program")
    assert render(untyped(ok(p.canonical(), "form"))) == type_mismatch(argument("program", 0)), "its canonical form"
    assert render(untyped(ok(jlvm.compile(p), "compiled"))) == type_mismatch(argument("program", 0)), "a compiled one"
    assert render(untyped('{"+": [1, 2]}')) == type_mismatch(argument("program", 0)), "its text"


def test_compiled_programs_evaluate_alike() -> None:
    p = ok(parse('{"+": [1, {"var": "x"}]}'), "parse")
    c = ok(jlvm.compile(p), "compile")
    data = ok(parse_value('{"x": 2}'), "data")
    a = ok(evaluate(p, data), "evaluate")
    b = ok(evaluate(c, data), "evaluate compiled")
    assert a == b, "a program and its compiled form evaluate alike"
    assert a.result == Ok(ok(Value.int(3), "3")), "1 + 2"
    assert c.program == p, "the compiled program is the program"


@pytest.mark.parametrize("name", ["SHA-512", "BLAKE2b-256"])
def test_identity_under_another_algorithm(name: str) -> None:
    p = ok(parse('{"var": "x"}'), "parse")
    assert ok(p.id(name), name) != ok(p.id(), "SHA-256"), "a different hash, a different identity"
    assert len(ok(p.id(name), name)) in {32, 64}, "a digest"
    assert ok(hash_algorithm(name), name) == name, "the name is an algorithm's"
    assert err(p.id("MD5"), "MD5").kind == "UnknownAlgorithm", "an unknown algorithm is refused"


def test_a_gas_limit_outside_its_range_is_limit_through_both_entry_points() -> None:
    """jlvm.md section 7: 0 to 2**53 - 1, metered alike at the maximum; outside it (negative, 2**53, or past what a
    u64 holds) the `Limit` outcome with no gas used, never a refusal of the call. Not an int is a `TypeMismatch`."""
    p = ok(parse('{"+": [1, 2]}'), "parse")
    c = ok(jlvm.compile(p), "compile")
    data = ok(parse_value("null"), "data")
    assert jlvm.MAX_GAS_LIMIT == 2**53 - 1, "the largest limit"
    for target in (p, c):
        at_max = ok(evaluate(target, data, None, jlvm.MAX_GAS_LIMIT), "at the maximum")
        assert at_max.result == Ok(ok(Value.int(3), "3")), "metered at the maximum"
        assert at_max.gas_used == 148, f"the gas at the maximum: {at_max.gas_used}"
        for limit in (-1, -(2**64), 2**53, 2**63, 2**64 - 1, 2**64, 2**200):
            o = ok(evaluate(target, data, None, limit), f"limit {limit}")
            reason = (
                jlvm_limit_reason.NegativeGas()
                if limit < 0
                else jlvm_limit_reason.GasRange(bits=limit.bit_length(), max=jlvm.MAX_GAS_LIMIT)
            )
            assert o.result == Err(jlvm_errors.Limit(reason=reason)), f"limit {limit}: {o.result!r}"
            assert o.gas_used == 0, f"limit {limit}: no gas used, got {o.gas_used}"
        for wrong in (1.5, "10", True):
            assert evaluate(target, data, None, wrong) == type_mismatch(argument("integer", 3)), f"limit {wrong!r}"  # type: ignore[arg-type]


class Twin(str):
    """A name a dict holds apart from every other: its own `__eq__` and `__hash__` are by identity."""

    __slots__ = ()

    def __eq__(self, other: object) -> bool:
        return self is other

    def __hash__(self) -> int:
        return id(self)


def test_the_host_bindings_are_never_merged_and_their_names_are_text() -> None:
    """jlvm.md section 4.1: before the program is compiled or run, with no gas used, a limit outside its range is
    `Limit` (before an entry's type is read), then a name given twice is `Malformed` `DuplicateBinding`, then a name
    that is not text (a `str` holding a surrogate code point) is `Malformed` `BindingName`, the first such name in
    code-point order; through both entry points. A program that does not compile is refused after them."""
    read_a = ok(parse('{"var": "$a"}'), "parse")
    # compiles to Malformed(BindingName("a.b")): a let name with '.'
    uncompilable = ok(parse('{"let": [[["a.b", 1]], 1]}'), "parse")
    data = ok(parse_value("null"), "data")
    one, two = ok(Value.int(1), "1"), ok(Value.int(2), "2")
    duplicate = jlvm_errors.Malformed(reason=jlvm_malformed_reason.DuplicateBinding())

    def not_text(head: str, length: int) -> JlvmError:
        return jlvm_errors.Malformed(reason=jlvm_malformed_reason.BindingName(name=Preview(head, length, False)))

    compiled = ok(jlvm.compile(read_a), "compile")

    def refused(what: str, error: JlvmError, bindings: dict[str, Value]) -> None:
        for entry, target in (("program", read_a), ("compiled", compiled), ("uncompilable", uncompilable)):
            assert evaluate(target, data, bindings) == Ok(Outcome(0, Err(error), ())), f"{what}, {entry}"

    twice: dict[str, Value] = {Twin("a"): one, Twin("a"): two}
    assert len(twice) == 2, "two keys"
    refused("a name given twice", duplicate, twice)
    refused("a name given twice before one that is not text", duplicate, {"\ud800": data, **twice})
    refused("a surrogate given twice", duplicate, {Twin("\ud800"): data, Twin("\ud800"): data})
    refused("one name", not_text("\ufffd", 3), {"\ud800": data})
    # U+FF00 orders before U+1F600 by code point, after it by UTF-16 code unit (0xD83D)
    bmp, astral = "\uff00\ud800", "\U0001f600\ud800"
    refused("the first in code-point order", not_text("\uff00\ufffd", 6), {"a": one, astral: data, bmp: data})
    refused("in any order", not_text("\uff00\ufffd", 6), {bmp: data, astral: data, "a": one})
    refused("a surrogate its own code point", not_text("\ufffdx", 4), {"\ue000": data, bmp: data, "\udc00x": data})
    # the limit first, before an entry's type is read: every argument's own type, then the limit, then the entries
    for names in (twice, {"\ud800": data}, cast("dict[str, Value]", {1: data}), cast("dict[str, Value]", {"a": 1})):
        for target in (read_a, compiled, uncompilable):
            o = ok(evaluate(target, data, names, -1), "a negative limit")
            assert o == Outcome(0, Err(jlvm_errors.Limit(reason=jlvm_limit_reason.NegativeGas())), ()), repr(o)
    # names given once evaluate; a program that does not compile is refused after them
    ran = ok(evaluate(read_a, data, {"a": one, "b": data}), "names given once")
    assert ran.result == Ok(one), repr(ran)
    let_name = not_text("a.b", 3)
    assert evaluate(uncompilable, data, {"a": one}) == Ok(Outcome(0, Err(let_name), ())), "the let name"


def preview(text: str) -> Preview:
    """Short text as an error holds it."""
    return Preview(head=text, length=len(text.encode("utf-8")), truncated=False)


def refused(source: str) -> JlvmError:
    """The error a program's evaluation gives, against null data."""
    o = ok(evaluate(ok(parse(source), source), ok(parse_value("null"), "null")), source)
    assert isinstance(o.result, Err), f"{source}: accepted as {o.result!r}"
    return o.result.error


def test_each_kind_holds_its_typed_reason() -> None:
    """The errors' reasons, each typed and with its payload, as the reference projects them (jlvm-errors.cddl)."""
    assert refused('{"upper": [1]}') == jlvm_errors.Type(
        op="upper",
        reason=jlvm_type_reason.Expected(expected=("text",), actual="int", role=jlvm_role.Argument()),
    )
    assert refused('{"upper": [1, 2]}') == jlvm_errors.Arity(
        op="upper", expected=jlvm_argument_count.Exactly(count=1), actual=2
    )
    assert refused('{"split": ["a", ""]}') == jlvm_errors.Domain(op="split", reason=jlvm_domain_reason.EmptySeparator())
    assert refused('{"var": {"cat": ["a..b"]}}') == jlvm_errors.Domain(
        op="var",
        reason=jlvm_domain_reason.ComputedPath(refusal=jlvm_path_refusal.EmptyPathSegment(path=preview("a..b"))),
    )
    assert refused('{"bn254_add": [{"unhex": "0x00"}, {"unhex": "0x00"}]}') == jlvm_errors.Crypto(
        op="bn254_add",
        reason=jlvm_crypto_reason.ByteWidth(role=jlvm_role.A(), expected=64, actual=1),
        cause=None,
    )
    assert refused('{"ed25519_verify": [{"unhex": "0x01"}, {"unhex": "0x"}, {"unhex": "0x00"}]}') == (
        jlvm_errors.Crypto(
            op="ed25519_verify",
            reason=jlvm_crypto_reason.Refused(role=jlvm_role.Argument()),
            cause=jlvm_crypto_cause.Signing(
                error=crypto_errors.InvalidEncoding(
                    subject=crypto_subject.VerifyingKey(scheme="Ed25519"),
                    reason=crypto_encoding_reason.Width(expected=32, actual=1),
                )
            ),
        )
    )
    o = ok(evaluate(ok(parse('{"+": [1, 2]}'), "+"), ok(parse_value("null"), "null"), None, 10), "out of gas")
    assert o.result == Err(jlvm_errors.OutOfGas(available=10)), f"out of gas: {o.result!r}"
    assert parse('{"var": "a..b"}') == Err(
        jlvm_errors.Malformed(
            reason=jlvm_malformed_reason.VarPath(refusal=jlvm_path_refusal.EmptyPathSegment(path=preview("a..b")))
        )
    )
    assert parse('{"noop": []}') == Err(jlvm_errors.Malformed(reason=jlvm_malformed_reason.RemovedOperation(op="noop")))


def test_a_canonical_forms_refusal_is_its_decoders_with_the_path_from_the_root() -> None:
    form = ok(parse_value('{"jlvm": 1, "expr": {"op": "+", "args": [{"lit": 1}, {"var": 2}]}}'), "form")
    path = (
        path_segment.Key(key=preview("expr")),
        path_segment.Key(key=preview("args")),
        path_segment.Index(index=1),
        path_segment.Key(key=preview("var")),
    )
    reason = decode_reason.ExpectedType(expected=("text",), actual="int")
    want = Err(jlvm_errors.Malformed(reason=jlvm_malformed_reason.Decode(reason=reason, path=path, depth=4)))
    assert from_canonical(form) == want, "from the form"
    assert decode(ok(cbor_encode(form), "encode")) == want, "from its CBOR"


def test_jlvm_text_with_a_surrogate_is_refused_where_it_stands() -> None:
    """As the reference's strict parser refuses it: in a string, `UnpairedSurrogate`; elsewhere a syntax error at its
    offset; each `Malformed` with that canonical refusal."""

    def malformed(cause: canonical.CanonicalError) -> Err[JlvmError]:
        return Err(jlvm_errors.Malformed(reason=jlvm_malformed_reason.Canonical(cause=cause)))

    unpaired = malformed(canonical.UnpairedSurrogate())
    assert parse_value('"\ud800"') == unpaired, "data: in a string"
    assert parse_value('"\\\ud800"') == malformed(canonical.JsonSyntax(offset=1, reason="invalidEscape")), "escape"
    assert parse_value("[1, \ud800]") == malformed(canonical.JsonSyntax(offset=4, reason="expectedValue")), "outside"
    assert parse('{"cat": ["\ud800"]}') == unpaired, "a program's text literal"
    assert parse('{"cat": ["a"], "x": \ud800}') == malformed(canonical.JsonSyntax(offset=20, reason="expectedValue")), (
        "a program, outside a string"
    )
