"""`canonical_encoding_v1.json` and `diagnostics_v1.json` through the Python API."""

import re
from typing import Final, get_args

from dilf4s import Err, Ok, Result
from dilf4s.core import (
    HASH_ALGORITHMS,
    Value,
    cbor_decode,
    cbor_encode,
    cbor_encode_within,
    cbor_encoded_length_within,
    content_hash,
    digest,
    digest_from_hex,
    domain_tag,
    expand_message_xmd,
    hash_algorithm,
    json_parse,
    json_render,
    preview,
    tagged_hash,
)
from dilf4s.errors import canonical, decode_reason, encode, render, schema_reason
from dilf4s.errors import hash as hash_errors
from tests.support import Json, err, failures, kind_of, load, ok, wire

V: Final = load("canonical_encoding_v1.json")
TAG: Final = V["contentHashTag"]
ALGORITHM: Final = V["contentHashAlgorithm"]


def refused[T](case: str, actual: Result[T, object], expected: Err[object]) -> str | None:
    """A row's refusal, compared whole: the SDK's against the row's, read into the family's dataclasses."""
    return None if actual == expected else f"{case}: expected {expected!r}, got {actual!r}"


def test_json_cases() -> None:
    def check(c: Json) -> str | None:
        r = json_parse(c["json"])
        if "error" in c:
            return refused(c["json"][:60], r, Err(wire(canonical.CanonicalError, c["error"])))
        v = ok(r, c["json"])
        problems = [
            ("cbor", c["cbor"], ok(cbor_encode(v), "encode").hex()),
            ("content hash", c["contentHash"], ok(content_hash(ALGORITHM, TAG, v), "hash").hex()),
            ("render", c["render"], ok(json_render(v, 2**64 - 1), "render")),
            (
                "decode then encode",
                c["cbor"],
                ok(cbor_encode(ok(cbor_decode(bytes.fromhex(c["cbor"])), "decode")), "e").hex(),
            ),
        ]
        bad = [f"{c['json']}: {what} expected {want}, got {got}" for what, want, got in problems if want != got]
        return "; ".join(bad) or None

    assert failures(V["json"], check) == 138
    assert sum("error" in c for c in V["json"]) == 67, "the refusals among them"


def test_model_cases() -> None:
    def check(c: Json) -> str | None:
        v = ok(cbor_decode(bytes.fromhex(c["cbor"])), c["value"])
        same = ok(cbor_encode(v), "encode").hex() == c["cbor"]
        hashed = ok(content_hash(ALGORITHM, TAG, v), "hash").hex() == c["contentHash"]
        return None if same and hashed else f"{c['value']}: cbor {same}, content hash {hashed}"

    failures(V["model"], check)


def test_render_rejections() -> None:
    def check(c: Json) -> str | None:
        r = json_render(ok(cbor_decode(bytes.fromhex(c["cbor"])), c["cbor"][:40]), 2**64 - 1)
        return refused(c["cbor"][:40], r, Err(wire(render.RenderError, c["error"])))

    assert failures(V["renderRejections"], check) == 3


def limited(c: Json) -> Ok[object] | Err[object]:
    """A `limits` row's outcome: its output, or its whole refusal (`encode` for CBOR, `render` for JSON)."""
    match c["outcome"]:
        case "accepted":
            return Ok(bytes.fromhex(c["output"]) if c["encoding"] == "cbor" else c["output"])
        case {"encodeError": e}:
            return Err(wire(encode.EncodeError, e))
        case {"renderError": e}:
            return Err(wire(render.RenderError, e))
    msg = f"{c['name']}: no outcome {c['outcome']!r}"
    raise AssertionError(msg)


def test_limits() -> None:
    """Encoding/rendering and CBOR length measurement match each row's exact outcome and output."""
    assert sum(c["encoding"] == "cbor" for c in V["limits"]) == 9

    def check(c: Json) -> str | None:
        v: Value = ok(cbor_decode(bytes.fromhex(c["value"])), c["name"])
        expected = limited(c)
        if c["encoding"] == "cbor":
            r: Ok[object] | Err[object] = cbor_encode_within(v, c["maxBytes"])
            measured = cbor_encoded_length_within(v, c["maxBytes"])
            length = Ok(len(r.value)) if isinstance(r, Ok) and isinstance(r.value, bytes) else r
            if measured != length:
                return f"{c['name']}: measured length expected {length}, got {measured}"
        else:
            r = json_render(v, c["maxBytes"])
        return (
            refused(c["name"], r, expected)
            if isinstance(expected, Err)
            else (None if r == expected else f"{c['name']}: expected {expected!r}, got {r!r}")
        )

    assert failures(V["limits"], check) == 19


def test_cbor_rejections() -> None:
    def check(c: Json) -> str | None:
        r = cbor_decode(bytes.fromhex(c["cbor"]))
        return refused(c["cbor"][:40], r, Err(wire(canonical.CanonicalError, c["error"])))

    assert failures(V["cborRejections"], check) == 62


EXEMPT: Final = {"TypeMismatch"}
"""The kinds no canonical row this harness executes reaches. TypeMismatch is a typed encoder's refusal: its rows are
`versioned_trie_v1.json`'s state-key "schema" outcomes, whose producer is the generated STATE_KEY codec (run by
lang/rust/core/tests/conformance.rs). Python binds no generated model codec, so it accounts for those rows as an
exclusion (`test_the_state_key_schema_rows_are_excluded_with_their_whole_outcome`), never as coverage."""


def test_every_canonical_error_kind_has_a_row() -> None:
    """Every kind is reached by a row this harness executes (the JSON, render and CBOR tests above), but the exempt."""
    executed = {c["error"]["kind"] for c in V["json"] if "error" in c}
    executed |= {c["error"]["cause"]["kind"] for c in V["renderRejections"] if c["error"]["kind"] == "Canonical"}
    executed |= {c["error"]["kind"] for c in V["cborRejections"]}
    assert executed.isdisjoint(EXEMPT), "an exempt kind a row reaches is covered by it, never exempt"
    assert executed | EXEMPT == set(get_args(canonical.CanonicalErrorKind))


STATE_KEY_PATTERN: Final = "[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*"


def test_the_state_key_schema_rows_are_excluded_with_their_whole_outcome() -> None:
    """Harness exclusion: the 33 state-key "schema" outcomes are the generated STATE_KEY codec's (Rust's, run by
    lang/rust/core/tests/conformance.rs), which Python does not bind. Each row's outcome is still asserted whole:
    "accepted" for a key the pattern matches, else the TypeMismatch of that pattern and the key's preview."""
    assert STATE_KEY_PATTERN in get_args(decode_reason.ProfilePattern)
    rows = load("versioned_trie_v1.json")["stateKeys"]
    assert len(rows) == 33, "excluded: every state-key row's schema outcome"
    assert sum(c["schema"] != "accepted" for c in rows) == 21, "of which refused"

    def check(c: Json) -> str | None:
        key = c["key"]
        if re.fullmatch(STATE_KEY_PATTERN, key):
            return None if c["schema"] == "accepted" else f"{key!r}: the pattern matches, refused {c['schema']!r}"
        reason = schema_reason.PatternMismatch(pattern=STATE_KEY_PATTERN, actual=ok(preview(key), "preview"))
        expected = canonical.TypeMismatch(reason=reason)
        if c["schema"] == "accepted":
            return f"{key!r}: the pattern does not match, accepted"
        got = wire(canonical.CanonicalError, c["schema"]["error"])
        return None if got == expected else f"{key!r}: expected {expected!r}, got {got!r}"

    assert failures(rows, check) == 33


def test_tagged_hashes_and_digests() -> None:
    for c in V["taggedHash"]:
        assert ok(tagged_hash(c["algorithm"], c["tag"], bytes.fromhex(c["message"])), "tagged").hex() == c["digest"], c
    for c in V["digests"]:
        assert ok(digest(c["algorithm"], bytes.fromhex(c["message"])), "digest").hex() == c["digest"], c


def hash_outcome(r: Ok[object] | Err[object]) -> tuple[str, int | None, str | None]:
    """A hash call's outcome as a row records it: "accepted", or the kind with its `offset` or `refusal`."""
    match r:
        case Ok(_):
            return ("accepted", None, None)
        case Err(hash_errors.InvalidHex(offset=o)):
            return ("InvalidHex", o, None)
        case Err(hash_errors.InvalidExpansion(refusal=x)):
            return ("InvalidExpansion", None, x)
        case Err(e):
            return (kind_of(e), None, None)


def test_domain_tags_algorithms_digest_hex_and_expansions() -> None:
    for c in V["domainTags"]:
        assert hash_outcome(domain_tag(c["tag"]))[0] == c["outcome"], repr(c["tag"])
    for c in V["algorithms"]:
        named = hash_algorithm(c["name"])
        assert hash_outcome(named)[0] == c["outcome"], repr(c["name"])
        if isinstance(named, Ok):
            assert named.value == c["name"]
    for c in V["digestHex"]:
        d = digest_from_hex(c["algorithm"], c["hex"])
        assert hash_outcome(d)[:2] == (c["outcome"], c.get("offset")), f"{c['algorithm']} {c['hex']!r}"
        if isinstance(d, Ok):
            assert d.value.hex() == c["hex"].removeprefix("0x").removeprefix("0X").lower()
    for c in V["expansions"]:
        x = expand_message_xmd(c["algorithm"], [bytes.fromhex(c["message"])], bytes.fromhex(c["dst"]), c["length"])
        assert hash_outcome(x) == (c["outcome"], None, c.get("refusal")), f"{c['algorithm']} {c['length']}"
        assert (x.value.hex() if isinstance(x, Ok) else None) == c.get("output")
    assert {c["name"] for c in V["algorithms"] if c["outcome"] == "accepted"} == set(HASH_ALGORITHMS)


def test_hash_refusals_name_their_algorithm_as_a_typed_member() -> None:
    assert digest_from_hex("SHA3-512", "ab") == Err(
        hash_errors.InvalidLength(algorithm="SHA3-512", expected=64, actual=1)
    )
    assert expand_message_xmd("BLAKE2b-512", [b""], b"", 32) == Err(
        hash_errors.InvalidExpansion(refusal="emptyDst", algorithm="BLAKE2b-512", limit=16320)
    )
    assert get_args(hash_errors.HashAlgorithm) == tuple(HASH_ALGORITHMS)


def test_every_hash_error_kind_has_a_row() -> None:
    pinned = {c["outcome"] for section in ("domainTags", "algorithms", "digestHex", "expansions") for c in V[section]}
    assert set(get_args(hash_errors.HashErrorKind)) <= pinned
    assert set(get_args(hash_errors.ExpansionRefusal)) <= {c.get("refusal") for c in V["expansions"]}


def test_a_preview_keeps_the_first_32_code_points_and_the_utf8_length() -> None:
    rows = load("diagnostics_v1.json")["previews"]
    assert len(rows) == 11
    for c in rows:
        e = err(json_parse(c["json"]), c["json"])
        assert isinstance(e, canonical.DuplicateKey), c["json"]
        assert (e.key.head, e.key.length, e.key.truncated) == (c["head"], c["length"], c["truncated"]), c["json"]
        assert ok(preview(e.key.head), "preview").head == c["head"]


def test_a_repeated_1_mib_member_name_is_a_preview() -> None:
    key = "k" * (1 << 20)
    e = err(json_parse(f'{{"{key}":1,"{key}":2}}'), "duplicate")
    assert isinstance(e, canonical.DuplicateKey)
    assert (len(e.key.head), e.key.length, e.key.truncated) == (32, 1 << 20, True)
    assert len(repr(e)) < 512, "a refusal renders boundedly"
