"""The package against its sources: the error families against the Rust SDK's, the name sets against the native module,
the generated modules against the generator, and the bindings' lockfile against the Rust SDK's."""

import dataclasses
import importlib.util
import keyword
import re
import sys
import tomllib
from pathlib import Path
from types import ModuleType
from typing import Final, get_args

import pytest

import dilf4s
from dilf4s import _native_types, core, errors, jlvm, proofs, signing
from dilf4s.errors import FAMILIES

SDK: Final = Path(__file__).resolve().parents[2]
GENERATED: Final = SDK / "rust" / "core" / "src" / "generated"


def camel(rule: str) -> str:
    return "".join(part[:1].upper() + part[1:] for part in rule.split("-"))


def rust_families() -> dict[str, dict[str, list[str]]]:
    """Every `pub enum` of the Rust SDK's generated error files: its variants and each variant's fields, in order."""
    found: dict[str, dict[str, list[str]]] = {}
    for path in GENERATED.glob("*_errors.rs"):
        enum: str | None = None
        variant: str | None = None
        for line in path.read_text(encoding="utf-8").splitlines():
            if m := re.match(r"^pub enum (\w+) \{$", line):
                enum, found[m.group(1)] = m.group(1), {}
            elif line == "}":
                enum = None
            elif enum and (m := re.match(r"^    (\w+)(?: \{|,)$", line)):
                variant = m.group(1)
                found[enum][variant] = []
            elif enum and variant and (m := re.match(r"^        (\w+): ", line)):
                found[enum][variant].append(m.group(1))
    return found


RUST: Final = rust_families()


@pytest.mark.parametrize(("schema", "module"), sorted(FAMILIES.items()))
def test_each_family_is_the_rust_sdks_kind_for_kind_and_field_for_field(schema: str, module: ModuleType) -> None:
    family = camel(schema)
    rust = RUST.get(family)
    assert rust is not None, f"no Rust family {family}"
    kinds = get_args(getattr(module, f"{family}Kind"))
    assert list(kinds) == list(rust), f"{family}: the kinds, in the family's order"
    # a family of one kind is its one class; a family of several, the union of theirs
    union = set(get_args(getattr(module, family))) or {getattr(module, family)}
    classes = module.CLASSES
    assert [c.__dataclass_fields__["kind"].default for c in classes] == list(kinds), f"{family}: CLASSES, by kind"
    assert set(classes) == union, f"{family}: CLASSES is the family's classes"
    for kind, fields in rust.items():
        cls = getattr(module, kind)
        assert cls in union, f"{family}.{kind} is in the family"
        names = [f.name for f in dataclasses.fields(cls) if f.name != "kind"]
        # a Python keyword (`from`) is the attribute with a trailing underscore, as the generator escapes it
        escaped = [f"{n}_" if keyword.iskeyword(n) else n for n in fields]
        assert names == escaped, f"{family}.{kind}: the Rust fields, by name and order"
        params = getattr(cls, "__dataclass_params__", None)
        assert params is not None
        assert params.frozen, f"{family}.{kind} is frozen"


def test_the_name_sets_are_the_native_modules() -> None:
    assert set(get_args(_native_types.Scheme.__value__)) == set(signing.SCHEMES)
    assert set(get_args(_native_types.Signer.__value__)) == set(signing.SIGNERS)
    assert set(get_args(_native_types.VrfSuite.__value__)) == set(signing.VRF_SUITES)
    assert set(get_args(_native_types.HashAlgorithmName.__value__)) == set(core.HASH_ALGORITHMS)
    made = [signing.Kes.sum("SHA-256", 1), signing.Kes.product("SHA-256", 1, 1), signing.Kes.cardano(1)]
    constructions = {k.value.construction for k in made if isinstance(k, dilf4s.Ok)}
    assert constructions == set(get_args(_native_types.KesConstruction.__value__))


def test_the_generated_modules_are_current() -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    for path, text in gen.outputs().items():
        assert path.read_text(encoding="utf-8") == text, f"{path.name} is stale: run tools/gen_errors.py"
    written = {p.name for p in (SDK / "python" / "python" / "dilf4s" / "errors").glob("*.py")}
    assert written == {p.name for p in gen.outputs()}, "no module the generator does not write"


def test_the_generator_types_a_bounded_array_as_a_tuple_and_refuses_an_unbounded_one() -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    assert gen.element("[0*16 path-segment]") == "path-segment", "an array's element"
    assert gen.element("[1*8 value-kind]") == "value-kind", "a least size"
    assert gen.element("[0*2 uint .le 7]") == "uint .le 7", "an element written with a control"
    assert gen.element("[0*2 [0*3 uint]]") == "[0*3 uint]", "one layer at a time"
    assert gen.element("value-kind") is None, "no array"
    assert gen.element("[0*1 uint]") == "uint", "at most one, written as a repeat"
    assert gen.element("[1*1 uint]") == "uint", "exactly one, written as a repeat"
    assert gen.element("[? uint]") == "uint", "at most one"
    assert gen.element("[uint]") == "uint", "exactly one"
    assert gen.innermost("[0*2 [0*3 value-kind]]") == "value-kind", "through every layer"
    schemas = gen.Schemas()
    assert schemas.literals("codec-errors", "profile-pattern") == gen.PATTERNS, "the profile's patterns"
    assert schemas.python_type("codec-errors", "[0*16 path-segment]", "decode_refusal") == (
        "tuple[path_segment.PathSegment, ...]",
        {"path_segment"},
    ), "a family's array, from another module"
    assert schemas.python_type("codec-errors", "[1*8 value-kind]", "decode_reason") == (
        "tuple[ValueKind, ...]",
        set(),
    ), "a kind's array, in its home module"
    assert schemas.python_type("codec-errors", "[0*2 uint .le 7]", "decode_reason") == ("tuple[int, ...]", set())
    assert schemas.python_type("codec-errors", "[0*2 [0*3 uint]]", "decode_reason") == (
        "tuple[tuple[int, ...], ...]",
        set(),
    )
    for unbounded, refused_layer in (
        ("[* value-kind]", "[* value-kind]"),
        ("[1* value-kind]", "[1* value-kind]"),
        ("[+ value-kind]", "[+ value-kind]"),
        ("[0*2 [* uint]]", "[* uint]"),
        ("[0*2 [+ uint]]", "[+ uint]"),
        ("[1*\tuint]", "[1*\tuint]"),
        ("[0*2 [1*\tuint]]", "[1*\tuint]"),
    ):
        with pytest.raises(gen.UnboundedErrorArray) as refused:
            gen.innermost(unbounded)
        assert refused.value == gen.UnboundedErrorArray(refused_layer), unbounded


def test_the_generator_reads_a_family_of_one_kind_only_beside_its_kind_rule(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    (tmp_path / "hash-errors.cddl").write_text("max-safe-integer = 9007199254740991\n", encoding="utf-8")
    (tmp_path / "x-errors.cddl").write_text(
        ";# import hash-errors as hash\n\n"
        'x-warning = {\n  "kind": "Only",\n  "n": uint .le 9,\n  "m": 129..hash.max-safe-integer\n}\n\nx-warning-kind = "Only"\n\n'
        'x-record = { "kind": "Plain", "n": uint }\n\n'
        'x-error = {\n  "kind": "A" //\n  "kind": "B"\n}\n\nx-error-kind = "A" / "B"\n',
        encoding="utf-8",
    )
    monkeypatch.setattr(gen, "SCHEMAS", tmp_path)
    monkeypatch.setattr(gen, "FILES", ("x-errors",))
    written = {path.name: text for path, text in gen.outputs().items()}
    assert set(written) == {"x_warning.py", "x.py", "__init__.py"}, (
        "a family of one is a module; a record beside no kind rule is not"
    )
    one = written["x_warning.py"]
    assert 'XWarningKind: TypeAlias = Literal["Only"]\n' in one, "its kinds, a closed choice of one"
    assert "class Only:\n" in one
    assert "XWarning: TypeAlias = Only\n" in one, "the family, its one class"
    assert "CLASSES: Final = (Only,)\n" in one, "its classes, a tuple of one"
    assert "    m: int\n" in one, "a range whose end names another schema's constant is an integer"
    several = written["x.py"]
    assert "CLASSES: Final = (A, B)\n" in several, "every kind's class, in the family's order"
    for name, text in written.items():
        compile(text, name, "exec")
    (tmp_path / "x-errors.cddl").write_text(
        'x-error = {\n  "kind": "CLASSES" //\n  "kind": "B"\n}\n\nx-error-kind = "CLASSES" / "B"\n', encoding="utf-8"
    )
    with pytest.raises(gen.NameClash) as refused:
        gen.outputs()
    assert refused.value == gen.NameClash("x-error", "CLASSES"), "a kind named as the classes' tuple"


def test_the_generator_refuses_two_declarations_of_one_name_in_a_module(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    (tmp_path / "x-errors.cddl").write_text(
        'x-error = {\n  "kind": "Misuse", "misuse": misuse //\n  "kind": "Other"\n}\n\n'
        'x-error-kind = "Misuse" / "Other"\n\nmisuse = "a" / "b"\n',
        encoding="utf-8",
    )
    monkeypatch.setattr(gen, "SCHEMAS", tmp_path)
    monkeypatch.setattr(gen, "FILES", ("x-errors",))
    with pytest.raises(gen.NameClash) as refused:
        gen.outputs()
    assert refused.value == gen.NameClash("x-error", "Misuse"), "a kind's class and a text alias of one name"


def test_the_generator_escapes_a_keyword_field_and_wraps_a_long_import(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    assert gen.attribute("from") == "from_", "a Python keyword, with a trailing underscore"
    assert gen.attribute("class") == "class_"
    assert gen.attribute("keyBytes") == "key_bytes", "any other name, in snake_case"
    assert gen.attribute("fromKey") == "from_key", "a keyword only as a whole name"
    names = [f"module_{i}" for i in range(12)]
    assert gen.imported("dilf4s.errors", names[:2]) == ["from dilf4s.errors import module_0, module_1"]
    assert gen.imported("dilf4s.errors", names) == [
        "from dilf4s.errors import (",
        *(f"    {n}," for n in names),
        ")",
    ], "past the width, one name per line"
    (tmp_path / "x-errors.cddl").write_text(
        'x-error = {\n  "kind": "A",\n  ; The start.\n  "from": uint //\n  "kind": "B"\n}\n\n'
        'x-error-kind = "A" / "B"\n',
        encoding="utf-8",
    )
    monkeypatch.setattr(gen, "SCHEMAS", tmp_path)
    monkeypatch.setattr(gen, "FILES", ("x-errors",))
    module = next(text for path, text in gen.outputs().items() if path.name == "x.py")
    assert "    from_: int\n" in module, "the attribute, escaped"
    assert "        from_: The start (wire key `from`).\n" in module, "its docstring keeps the wire key"
    compile(module, "x.py", "exec")
    (tmp_path / "x-errors.cddl").write_text(
        'x-error = {\n  "kind": "A", "field": uint //\n  "kind": "B"\n}\n\nx-error-kind = "A" / "B"\n',
        encoding="utf-8",
    )
    module = next(text for path, text in gen.outputs().items() if path.name == "x.py")
    assert "from dataclasses import field as dataclass_field\n" in module, "a field named field shadows no helper"
    assert '    field: int\n    kind: Literal["A"] = dataclass_field(default="A", init=False)\n' in module
    compile(module, "x.py", "exec")


def test_the_generator_follows_aliases_and_arrays_to_a_choice_of_texts(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    (tmp_path / "x-errors.cddl").write_text(
        'x-error = {\n  "kind": "A", "flags": flag-list //\n  "kind": "B"\n}\n\n'
        'x-error-kind = "A" / "B"\n\nflag-list = [0*2 flag]\n\nflag = "on" / "off"\n',
        encoding="utf-8",
    )
    monkeypatch.setattr(gen, "SCHEMAS", tmp_path)
    monkeypatch.setattr(gen, "FILES", ("x-errors",))
    module = next(text for path, text in gen.outputs().items() if path.name == "x.py")
    assert 'Flag: TypeAlias = Literal["on", "off"]' in module, "the choice behind the alias and the array"
    assert "    flags: tuple[Flag, ...]\n" in module, "the field, a tuple of the choice"


def test_the_generator_reads_a_field_over_lines_and_an_enumeration_behind_an_array(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    monkeypatch.setattr(gen, "SCHEMAS", tmp_path)
    monkeypatch.setattr(gen, "FILES", ("x-errors",))
    schema = 'x-error = {\n  "kind": "A", "modes": [\n    0*2 mode\n  ] //\n  "kind": "B"\n}\n\n'
    tail = 'x-error-kind = "A" / "B"\n\nmode = &(left: 1, right: 2)\n'
    (tmp_path / "x-errors.cddl").write_text(schema + tail, encoding="utf-8")
    module = next(text for path, text in gen.outputs().items() if path.name == "x.py")
    assert 'Mode: TypeAlias = Literal["left", "right"]' in module, "an enumeration by its labels"
    assert "    modes: tuple[Mode, ...]\n" in module, "a field read over three lines"
    (tmp_path / "x-errors.cddl").write_text(schema.replace("0*2", "1*") + tail, encoding="utf-8")
    with pytest.raises(gen.UnboundedErrorArray) as refused:
        gen.outputs()
    assert refused.value == gen.UnboundedErrorArray("[ 1* mode ]"), "an unbounded array over lines"
    (tmp_path / "x-errors.cddl").write_text(schema.replace('"modes": [', '"modes" [') + tail, encoding="utf-8")
    with pytest.raises(gen.UnreadFamily) as unread:
        gen.outputs()
    assert unread.value == gen.UnreadFamily("x-errors", "x-error"), "a family it cannot read is refused, never dropped"
    spaced = schema.replace('"kind": ', '"kind" : ').replace('"modes": [', '"modes" [')
    (tmp_path / "x-errors.cddl").write_text(spaced + tail, encoding="utf-8")
    with pytest.raises(gen.UnreadFamily) as unread:
        gen.outputs()
    assert unread.value == gen.UnreadFamily("x-errors", "x-error"), "whatever the space before the kind's colon"
    last = 'x-error = {\n  "kind": "B" //\n  "kind": "A", "modes": [\n    0*2 mode\n}\n\nx-error-kind = "B" / "A"\n\n'
    (tmp_path / "x-errors.cddl").write_text(last + "mode = &(left: 1, right: 2)\n", encoding="utf-8")
    with pytest.raises(gen.UnreadFamily) as unread:
        gen.outputs()
    assert unread.value == gen.UnreadFamily("x-errors", "x-error"), "a last field left unfinished, never dropped"
    run_on = 'x-error = {\n  "kind": "A", "n":\n  "m": uint //\n  "kind": "B"\n}\n\n'
    (tmp_path / "x-errors.cddl").write_text(run_on + tail, encoding="utf-8")
    with pytest.raises(gen.UnreadFamily) as unread:
        gen.outputs()
    assert unread.value == gen.UnreadFamily("x-errors", "x-error"), "a field without its type, never typed as the next"
    open_text = 'x-error = {\n  "kind": "A", "n": uint, "unterminated\n  //\n  "kind": "B"\n}\n\n'
    (tmp_path / "x-errors.cddl").write_text(open_text + tail, encoding="utf-8")
    with pytest.raises(gen.UnreadFamily) as unread:
        gen.outputs()
    assert unread.value == gen.UnreadFamily("x-errors", "x-error"), "a text left open, never cut off"
    doubled = 'x-error-kind = "A" / "B"\n\nmode = &(left: 1,, right: 2)\n'
    (tmp_path / "x-errors.cddl").write_text(schema + doubled, encoding="utf-8")
    with pytest.raises(gen.UnknownRule) as unknown:
        gen.outputs()
    assert unknown.value == gen.UnknownRule("x-errors", "&(left: 1,, right: 2)"), "an empty case is no enumeration"
    after_colon = schema.replace('"modes": [', '"modes": ; the modes, on the next line\n    [')
    hexed = 'x-error-kind = "A" / "B"\n\nmode = &(left: -1, right: 0x2, up: 0b10, down: -0x3, back: -0b1,)\n'
    (tmp_path / "x-errors.cddl").write_text(after_colon + hexed, encoding="utf-8")
    module = next(text for path, text in gen.outputs().items() if path.name == "x.py")
    assert 'Mode: TypeAlias = Literal["left", "right", "up", "down", "back"]' in module, "the profile's integer syntax"
    assert "    modes: tuple[Mode, ...]\n" in module, "a type on the line after its colon"


def test_the_generator_refuses_what_it_cannot_type_with_typed_refusals(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    monkeypatch.setattr(gen, "SCHEMAS", tmp_path)
    monkeypatch.setattr(gen, "FILES", ("x-errors",))

    def refused(field: str, rest: str) -> Exception:
        family = f'x-error = {{\n  "kind": "A", "n": {field} //\n  "kind": "B"\n}}\n\n'
        (tmp_path / "x-errors.cddl").write_text(family + rest, encoding="utf-8")
        with pytest.raises(Exception) as caught:  # noqa: PT011 - each case's exact type and fields are asserted below
            gen.outputs()
        return caught.value

    kinds = 'x-error-kind = "A" / "B"\n'
    assert refused("nothing", kinds) == gen.UnknownRule("x-errors", "nothing"), "a field naming no rule"
    assert refused("pair", kinds + "pair = uint / bool\n") == gen.UntypedField("x-errors", "pair"), "a choice of types"
    swapped = 'x-error-kind = "B" / "A"\n'
    assert refused("uint", swapped) == gen.KindsOutOfOrder("x-errors", "x-error"), "kinds listed out of order"
    assert refused("uint", "") == gen.KindsOutOfOrder("x-errors", "x-error"), "no kind rule"


def test_the_generator_refuses_a_family_the_profile_refuses(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    spec = importlib.util.spec_from_file_location("gen_errors", SDK / "python" / "tools" / "gen_errors.py")
    assert spec is not None
    assert spec.loader is not None
    gen = importlib.util.module_from_spec(spec)
    sys.modules["gen_errors"] = gen
    spec.loader.exec_module(gen)
    monkeypatch.setattr(gen, "SCHEMAS", tmp_path)
    monkeypatch.setattr(gen, "FILES", ("x-errors",))

    def generated(schema: str) -> str:
        (tmp_path / "x-errors.cddl").write_text(schema, encoding="utf-8")
        module: str = next(text for path, text in gen.outputs().items() if path.name == "x.py")
        return module

    def outcome(schema: str) -> Exception:
        (tmp_path / "x-errors.cddl").write_text(schema, encoding="utf-8")
        with pytest.raises(Exception) as caught:  # noqa: PT011 - each case's exact type and fields are asserted below
            gen.outputs()
        return caught.value

    one = 'x-error-kind = "A"\n'
    two = 'x-error-kind = "A" / "B"\n'
    family = 'x-error = {{\n  {a} //\n  "kind": "B"\n}}\n\n'
    refusal = gen.ErrorKindField("x-errors", "x-error")
    assert outcome('x-error = { ? "kind": "A", "n": uint }\n\n' + one) == refusal, "an optional kind, of one"
    assert outcome(family.format(a='? "kind": "A"') + two) == refusal, "an optional kind"
    assert outcome(family.format(a='"kind": "A", "kind": "A"') + two) == refusal, "two kinds in one map"
    assert outcome(family.format(a='"kind": tstr') + two) == refusal, "a kind that is no literal"
    lower = gen.InvalidErrorKind("x-errors", "x-error", "a")
    assert outcome(family.format(a='"kind": "a"') + 'x-error-kind = "a" / "B"\n') == lower, "a kind that names no class"
    free = gen.FreeTextInError("x-errors", "x-error", "A", "n")
    assert outcome(family.format(a='"kind": "A", "n": text') + two) == free, "free text"
    assert outcome(family.format(a='"kind": "A", "n": tstr .size (1..8)') + two) == free, "sized free text"
    names = two + "names = [0*2 name]\n\nname = text .size (1..8)\n"
    assert outcome(family.format(a='"kind": "A", "n": names') + names) == free, "behind an alias and an array"
    patterned = two + 'names = [0*2 name]\n\nname = text .regexp "0|[1-9][0-9]*"\n'
    assert "    n: tuple[str, ...]\n" in generated(family.format(a='"kind": "A", "n": names') + patterned), "a pattern"
    grouped = two + 'names = [0*2 name]\n\nname = (text .regexp "0|[1-9][0-9]*")\n'
    assert "    n: tuple[str, ...]\n" in generated(family.format(a='"kind": "A", "n": names') + grouped), "grouped"
    sized = two + 'names = [0*2 name]\n\nname = ((text .size (1..8)) .regexp "0|[1-9][0-9]*")\n'
    assert "    n: tuple[str, ...]\n" in generated(family.format(a='"kind": "A", "n": names') + sized), "sized, grouped"
    operand = two + 'names = [0*2 name]\n\nname = text .regexp ("0|[1-9][0-9]*")\n'
    assert "    n: tuple[str, ...]\n" in generated(family.format(a='"kind": "A", "n": names') + operand), (
        "grouped operand"
    )
    # a sized text's bound is read as the shared generator reads it, before the pattern or the profile
    bounded = two + 'names = [0*2 name]\n\nname = (text .size {b}) .regexp ("0|[1-9][0-9]*")\n\nlimit = {c}\n'
    field = family.format(a='"kind": "A", "n": names')
    non_literal = gen.NonLiteralBound("x-errors", '"bogus"')
    assert outcome(field + bounded.format(b='"bogus"', c="8")) == non_literal, "a bound naming no integer"
    assert outcome(family.format(a='"kind": "A", "n": tstr .size "bogus"') + two) == non_literal, "on free text too"
    reversed_range = gen.SizeBound("x-errors", "(8..1)")
    assert outcome(field + bounded.format(b="(8..1)", c="8")) == reversed_range, "a reversed range"
    assert outcome(field + bounded.format(b="(1...1)", c="8")) == gen.SizeBound("x-errors", "(1...1)"), "no size"
    assert outcome(field + bounded.format(b="-1", c="8")) == gen.SizeBound("x-errors", "-1"), "a negative size"
    assert "    n: tuple[str, ...]\n" in generated(field + bounded.format(b="(0..limit)", c="0x10")), "a named end"
    assert "    n: tuple[str, ...]\n" in generated(field + bounded.format(b="((0)..(8))", c="8")), "grouped ends"
    assert "    n: tuple[str, ...]\n" in generated(field + bounded.format(b="(0..limit)", c="(0x10)")), "a grouped body"
    quoted = gen.NonLiteralBound("x-errors", '"a..b"')
    assert outcome(field + bounded.format(b='"a..b"', c="8")) == quoted, "a text literal is one operand"
    # a literal past the largest size is out of range, however many digits it has
    long_size = "9" * 4301
    assert outcome(field + bounded.format(b=long_size, c="8")) == gen.SizeBound("x-errors", long_size), "a long size"
    long_range = f"(0..{long_size})"
    assert outcome(field + bounded.format(b=long_range, c="8")) == gen.SizeBound("x-errors", long_range), "a long end"
    past = gen.SizeBound("x-errors", "(0..0x80000000)")
    assert outcome(field + bounded.format(b="(0..0x80000000)", c="8")) == past, "2^31, one past the largest size"
    largest = bounded.format(b="(0..0b1111111111111111111111111111111)", c="8")
    assert "    n: tuple[str, ...]\n" in generated(field + largest), "2^31 - 1, the largest size"
    cyclic = bounded.format(b="(0..limit)", c="other") + "other = limit\n"
    assert outcome(field + cyclic) == gen.AliasCycle("x-errors", "limit"), "a named end that names itself"
    # `.default` leaves its base's type, so a pattern on a defaulted text is a pattern
    defaulted = two + 'names = [0*2 name]\n\nname = (text .default "0") .regexp "0|[1-9][0-9]*"\n'
    assert "    n: tuple[str, ...]\n" in generated(field + defaulted), "a pattern on a defaulted text"
    other_control = two + 'names = [0*2 name]\n\nname = (text .cbor uint) .regexp "0|[1-9][0-9]*"\n'
    untyped = gen.UntypedField("x-errors", '(text .cbor uint) .regexp "0|[1-9][0-9]*"')
    assert outcome(field + other_control) == untyped, "a text with a control the shared generator does not type"
    # an operand is read as the shared parser reads one: a choice is no operand, and an array is no size
    pattern_on = two + 'names = [0*2 name]\n\nname = {t} .regexp "0|[1-9][0-9]*"\n'
    on_choice = '(text .default 0/bool) .regexp "0|[1-9][0-9]*"'
    choice_refused = gen.UntypedField("x-errors", on_choice)
    assert outcome(field + pattern_on.format(t="(text .default 0/bool)")) == choice_refused, "a pattern on a choice"
    on_pattern = '(text .regexp "bad") .regexp "0|[1-9][0-9]*"'
    pattern_refused = gen.UntypedField("x-errors", on_pattern)
    assert outcome(field + pattern_on.format(t='(text .regexp "bad")')) == pattern_refused, "typed before the profile"
    assert outcome(field + bounded.format(b="[0]", c="8")) == gen.SizeBound("x-errors", "[0]"), "an array bound"
    assert outcome(field + bounded.format(b="(1/2)", c="8")) == gen.SizeBound("x-errors", "(1/2)"), "a choice bound"
    array_end = gen.NonLiteralBound("x-errors", "[0]")
    assert outcome(field + bounded.format(b="([0]..8)", c="8")) == array_end, "an array as a range's end"
    in_choice = family.format(a='"kind": "A", "n": tstr .size "bogus" / bool') + two
    assert outcome(in_choice) == non_literal, "each alternative of a choice is typed"
    text_range = family.format(a='"kind": "A", "n": text..8') + two
    assert outcome(text_range) == gen.NonLiteralBound("x-errors", "text"), "a range's end that names no integer"
    empty = gen.UntypedField("x-errors", "()")
    assert outcome(family.format(a='"kind": "A", "n": nothing') + two + "nothing = ()\n") == empty, "an empty group"
    commented = two + "names = [0*2 name]\n\nname = text ; .regexp appears only in this comment\n"
    assert outcome(family.format(a='"kind": "A", "n": names') + commented) == free, "a comment is no pattern"
    unsupported = two + 'names = [0*2 name]\n\nname = text .regexp "[a-z]+"\n'
    pattern = gen.UnsupportedPattern("x-errors", "[a-z]+")
    assert outcome(family.format(a='"kind": "A", "n": names') + unsupported) == pattern, "a pattern outside the profile"
    cycle = two + "a = b\n\nb = a\n"
    assert outcome(family.format(a='"kind": "A", "n": a') + cycle) == gen.AliasCycle("x-errors", "a"), "a cycle"
    # a family of one's kind rule is no named text, so no other family's kinds name it
    singleton = 'w = { "kind": "Only" }\n\nw-kind = "Only"\n\nx-b = "B"\n\n'
    mixed = gen.MixedTextAlternatives("x-errors", "x-error-kind")
    reused = singleton + 'x-error = {\n  "kind": "Only" //\n  "kind": "B"\n}\n\nx-error-kind = w-kind / x-b\n'
    assert outcome(reused) == mixed, "a family of one's kind rule as a named text"
    beside = 'x-error = {\n  "kind": "A" //\n  "kind": "B"\n}\n\nx-error-kind = "A" / x-b\n\nx-b = "B"\n'
    assert outcome(beside) == mixed, "a named text beside a literal"
    named = 'x-error = {\n  "kind": "A" //\n  "kind": "B"\n}\n\nx-error-kind = x-a / x-b\n\nx-a = "A"\n\nx-b = "B"\n'
    assert "CLASSES: Final = (A, B)\n" in generated(named), "named texts, in the kind rule's order (Rust's index())"
    # a text literal's escapes are read as the shared generator reads them: `"\\A"` is the kind A
    escaped = 'x-error = {\n  "kind": "\\A" //\n  "kind": "B"\n}\n\nx-error-kind = "\\A" / "B"\n'
    assert "CLASSES: Final = (A, B)\n" in generated(escaped), "an escaped kind, in its schema order"
    escaped_named = named.replace('x-a = "A"', 'x-a = "\\A"').replace('"kind": "A"', '"kind": "\\A"')
    assert "CLASSES: Final = (A, B)\n" in generated(escaped_named), "an escaped named text, in its schema order"


def test_the_bindings_build_the_crates_the_rust_sdk_tests() -> None:
    """Every crate both lockfiles hold resolves to the same version and source in each."""

    def packages(lock: Path) -> dict[str, set[tuple[str, str]]]:
        out: dict[str, set[tuple[str, str]]] = {}
        for p in tomllib.loads(lock.read_text(encoding="utf-8"))["package"]:
            out.setdefault(p["name"], set()).add((p["version"], p.get("source", "path")))
        return out

    ours, theirs = packages(SDK / "python" / "Cargo.lock"), packages(SDK / "rust" / "native" / "Cargo.lock")
    shared = set(ours) & set(theirs)
    assert {"dilf4s-core", "dilf4s-jlvm", "dilf4s-proofs", "dilf4s-signing", "k256", "bls12_381"} <= shared
    differ = {name: (ours[name], theirs[name]) for name in shared if not ours[name] <= theirs[name]}
    assert not differ, f"crates the bindings resolve otherwise than lang/rust: {differ}"


def test_every_exported_name_resolves() -> None:
    for module in (dilf4s, core, signing, proofs, jlvm, errors):
        for name in module.__all__:
            assert hasattr(module, name), f"{module.__name__}.{name}"


def test_secret_keys_never_show_their_bytes() -> None:
    seed = bytes(range(32))
    sk = dilf4s.signing.SigningKey.from_seed("Ed25519", seed)
    assert isinstance(sk, dilf4s.Ok)
    assert seed.hex() not in repr(sk.value)
    assert "redacted" in repr(sk.value)
    vrf = dilf4s.signing.VrfSigningKey.from_seed("ECVRF-EDWARDS25519-SHA512-TAI", seed)
    assert isinstance(vrf, dilf4s.Ok)
    assert seed.hex() not in repr(vrf.value)
