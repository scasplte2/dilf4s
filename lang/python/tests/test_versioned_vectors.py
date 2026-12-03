"""`versioned_trie_v1.json` and `refusals_v1.json` through the Python API."""

import tracemalloc
from collections.abc import Iterator, Sequence
from typing import Final, get_args

import pytest

from dilf4s import Err, Ok, Value
from dilf4s.core import Data, cbor_decode, cbor_encode
from dilf4s.errors import hash as hash_errors
from dilf4s.errors import merkle as merkle_errors
from dilf4s.errors import poseidon_merkle as pmt_errors
from dilf4s.errors import state_key as state_key_errors
from dilf4s.errors import trie as trie_errors
from dilf4s.errors import trusted_root, version_refusal, vt_limit_subject, vt_malformed_reason, vt_snapshot_refusal
from dilf4s.errors import versioned_trie as vt_errors
from dilf4s.proofs import (
    MAX_PROOF_WEIGHT,
    VERSIONED_MAX_VALUE_BYTES,
    VERSIONED_MAX_VALUE_DEPTH,
    ConsistencyProof,
    HeadChunk,
    HistoryChunk,
    InclusionProof,
    KeyMode,
    MerkleHashing,
    NotCovered,
    PoseidonMerkleProof,
    Replica,
    StateChunk,
    TrieHashing,
    VersionedHead,
    VersionedTrie,
    VersionKey,
    merkle_check_consistency,
    merkle_check_inclusion,
    merkle_verify,
    state_key_from_bytes,
    state_key_parse,
    state_namespace_parse,
    trie_check,
    trie_prefix_verify,
    trie_verify,
)
from tests.support import Json, argument, built, err, kind_of, load, mismatch, ok, untyped

VECTORS: Final = load("versioned_trie_v1.json")
VT: Final = ok(VersionedTrie.of(ok(VersionKey.unsigned_long(VECTORS["width"]), "key"), "SHA-256"), "profile")
ROOT: Final = bytes.fromhex(VECTORS["root"])


def value_of(hex_cbor: str) -> Value:
    return ok(cbor_decode(bytes.fromhex(hex_cbor)), hex_cbor[:40])


def head_of(h: Json) -> VersionedHead:
    return ok(VT.decode_head(value_of(h["cbor"])), "head")


FINAL: Final = head_of(VECTORS["head"])
# a reader budget no snapshot here reaches
ANY: Final = 2**53 - 1


def key_outcome(r: Ok[str] | Err[object]) -> Json:
    if isinstance(r, Ok):
        return "accepted"
    e = r.error
    if isinstance(e, state_key_errors.InvalidSegment | state_key_errors.SegmentTooLong):
        return {"kind": e.kind, "segment": e.segment}
    return {"kind": kind_of(e)}


def test_the_empty_state_root_and_the_head() -> None:
    assert VT.empty_state_root.hex() == VECTORS["emptyStateRoot"]
    h = VECTORS["head"]
    assert FINAL.version == h["version"]
    assert ok(VT.vkey(h["version"]), "vkey").hex() == h["vkey"]
    assert (FINAL.state_root.hex(), FINAL.history_root.hex()) == (h["stateRoot"], h["historyRoot"])
    assert ok(cbor_encode(ok(VT.encode_head(FINAL), "encode")), "cbor").hex() == h["cbor"]
    assert ok(VT.root(FINAL), "root").hex() == h["root"] == VECTORS["root"]


def test_every_commits_delta_replays_through_a_replica_to_its_roots() -> None:
    replica = ok(Replica.empty(VT), "empty")
    for c in VECTORS["commits"]:
        delta = ok(VT.decode_delta(value_of(c["delta"])), f"delta {c['version']}")
        assert [(k, ok(cbor_encode(v), "v").hex()) for k, v in delta.upserts] == [
            (u["key"], u["value"]) for u in c["upserts"]
        ]
        assert list(delta.removes) == c["removes"]
        before = replica
        replica = ok(replica.apply_delta(value_of(c["delta"])), f"applies {c['version']}")
        assert replica.head is not None
        assert replica.head.version == c["version"]
        assert (replica.head.state_root.hex(), replica.head.history_root.hex()) == (c["stateRoot"], c["historyRoot"])
        assert ok(replica.root(), "root") == bytes.fromhex(c["root"])
        assert before.head is None or before.head.version < c["version"], "the replica it applied to is unchanged"
    assert ok(replica.root(), "root") == ROOT


def test_the_snapshot_restores_chunk_by_chunk_to_the_root() -> None:
    chunks = [bytes.fromhex(c) for c in VECTORS["snapshot"]["chunks"]]
    for c in chunks:
        decoded = ok(VT.decode_chunk(c), "chunk")
        match decoded:
            case StateChunk(entries=es):
                assert len(es) <= VECTORS["snapshot"]["chunkEntries"]
            case HistoryChunk(versions=vs):
                assert len(vs) <= VECTORS["snapshot"]["chunkEntries"]
            case HeadChunk(head=h):
                assert h == FINAL
    replica = ok(Replica.restore(VT, FINAL, chunks, ANY, ANY), "restores")
    assert ok(replica.root(), "root") == ROOT
    assert ok(replica.get("oracle/a/b"), "get") == ok(Value.text("a"), "a")
    assert len(replica) == len(replica.entries())


def test_restore_refuses_at_the_first_chunk_that_fails_reading_none_after_it() -> None:
    """Each chunk is decoded and fed in turn: state chunks before the head are refused by their order, before a later
    chunk that does not decode is read (and a list of many references to one chunk costs it once)."""
    chunks = [bytes.fromhex(c) for c in VECTORS["snapshot"]["chunks"]]
    state = next(c for c in chunks if isinstance(ok(VT.decode_chunk(c), "chunk"), StateChunk))
    refusal = err(Replica.restore(VT, FINAL, [state] * 3 + [b"\xff"], ANY, ANY), "out of order")
    missing_head = vt_malformed_reason.Snapshot(refusal=vt_snapshot_refusal.MissingInitialHead())
    assert refusal == vt_errors.Malformed(reason=missing_head)


ITEMS: Final = vt_limit_subject.SnapshotTotal(resource="items")
"""A snapshot reader's total of items, as its budget's refusal names it."""


def snapshot_totals(chunks: list[bytes]) -> tuple[int, int]:
    """The items and bytes the reader budget counts (versioned-trie.md section 7): a state entry's key and canonical
    CBOR value, a history entry's version key and state root."""
    items, size = 0, 0
    for c in chunks:
        match ok(VT.decode_chunk(c), "chunk"):
            case StateChunk(entries=es):
                items += len(es)
                size += sum(len(k.encode()) + len(ok(cbor_encode(v), "encode")) for k, v in es)
            case HistoryChunk(versions=vs):
                items += len(vs)
                size += sum(VECTORS["width"] + len(s) for _, s in vs)
            case HeadChunk():
                pass
    return items, size


def test_restore_is_bounded_by_the_callers_budget() -> None:
    """Exactly at the budget a snapshot restores; one under either limit it is refused, by the last chunk, as the
    family's TooLarge with the budget's limit."""
    chunks = [bytes.fromhex(c) for c in VECTORS["snapshot"]["chunks"]]
    items, size = snapshot_totals(chunks)
    replica = ok(Replica.restore(VT, FINAL, chunks, items, size), "at the budget")
    assert ok(replica.root(), "root") == ROOT
    over_items = err(Replica.restore(VT, FINAL, chunks, items - 1, size), "one item over")
    assert over_items == vt_errors.TooLarge(subject=ITEMS, limit=items - 1)
    over_bytes = err(Replica.restore(VT, FINAL, chunks, items, size - 1), "one byte over")
    assert over_bytes == vt_errors.TooLarge(subject=vt_limit_subject.SnapshotTotal(resource="bytes"), limit=size - 1)
    # the first state chunk over a zero budget is refused before a later chunk that does not decode is read
    nothing = err(Replica.restore(VT, FINAL, [*chunks[:2], b"\xff"], 0, 0), "zero budget")
    assert nothing == vt_errors.TooLarge(subject=ITEMS, limit=0)


def test_a_budget_limit_is_an_int_up_to_2_53_minus_1() -> None:
    chunks = [bytes.fromhex(c) for c in VECTORS["snapshot"]["chunks"]]
    # the budget is Replica.restore's arguments 3 (max_items) and 4 (max_bytes)
    over_items = mismatch(argument("safeSize", 3))
    over_bytes = mismatch(argument("safeSize", 4))
    for items, size, expected in [
        (2**53, ANY, over_items),
        (ANY, 2**53, over_bytes),
        (-1, ANY, over_items),
        (ANY, "1", over_bytes),
    ]:
        refusal = Replica.restore(VT, FINAL, chunks, items, size)  # type: ignore[arg-type]
        assert refusal == expected, (items, size)


class Pulls[T](Iterator[T]):
    """Chunks as a stream: an iterator that records the index of each chunk the reader takes from it."""

    def __init__(self, chunks: Sequence[T]) -> None:
        self.taken: list[int] = []
        self._chunks = chunks

    def __next__(self) -> T:
        at = len(self.taken)
        if at == len(self._chunks):
            raise StopIteration
        self.taken.append(at)
        return self._chunks[at]


def test_restore_streams_its_chunks_taking_none_after_a_refusal() -> None:
    """From an iterator, a snapshot restores as from a list; a refusal at a chunk takes no chunk after it, so a stream
    over the budget is read only as far as the chunk that passes it."""
    chunks = [bytes.fromhex(c) for c in VECTORS["snapshot"]["chunks"]]
    whole = Pulls(chunks)
    replica = ok(Replica.restore(VT, FINAL, whole, ANY, ANY), "streamed")
    assert ok(replica.root(), "root") == ROOT
    assert whole.taken == list(range(len(chunks)))
    # the head, then the first state chunk, which passes a zero item budget
    over = Pulls(chunks)
    refusal = err(Replica.restore(VT, FINAL, over, 0, ANY), "zero items")
    assert refusal == vt_errors.TooLarge(subject=ITEMS, limit=0)
    assert len(chunks) == 6, "the snapshot's six chunks: four follow the refused one"
    assert over.taken == [0, 1], "no chunk after the refused one is taken"


def test_restore_measures_a_chunk_before_copying_it_and_takes_no_item_after_a_refusal() -> None:
    """A memoryview or bytearray over the 4 MiB chunk limit is refused by its length, before it is copied: no copy of
    the view's bytes is ever allocated. The item after it, which is not bytes, is never taken."""
    chunks = [bytes.fromhex(c) for c in VECTORS["snapshot"]["chunks"]]
    limit = 4 * 1024 * 1024
    too_large = vt_errors.TooLarge(subject=vt_limit_subject.SnapshotChunk(), limit=limit)
    for huge in [memoryview(bytearray(limit + 1)), bytearray(limit + 1)]:
        stream = Pulls([chunks[0], huge, "not bytes"])
        tracemalloc.start()
        try:
            refusal = err(Replica.restore(VT, FINAL, stream, ANY, ANY), "too large")  # type: ignore[type-var]
            _, peak = tracemalloc.get_traced_memory()
        finally:
            tracemalloc.stop()
        assert refusal == too_large, type(huge)
        assert stream.taken == [0, 1], type(huge)
        assert peak < limit // 4, f"{type(huge).__name__}: {peak} bytes allocated, as if the chunk were copied"


def test_restore_takes_a_list_a_tuple_or_an_iterator_and_raises_what_the_iterator_raises() -> None:
    chunks = [bytes.fromhex(c) for c in VECTORS["snapshot"]["chunks"]]
    shapes: list[tuple[bytes, ...] | Iterator[bytes]] = [tuple(chunks), iter(chunks), (c for c in chunks)]
    for shape in shapes:
        assert ok(ok(Replica.restore(VT, FINAL, shape, ANY, ANY), "restores").root(), "root") == ROOT
    for not_a_stream in [set(chunks), {c: c for c in chunks}, chunks[0], range(3)]:
        refusal = Replica.restore(VT, FINAL, not_a_stream, ANY, ANY)  # type: ignore[arg-type]
        assert refusal == mismatch(argument("iterable", 2)), type(not_a_stream)
    # a chunk that is not bytes, by its place in the stream
    stream = untyped(iter([chunks[0], "x"]))
    assert Replica.restore(VT, FINAL, stream, ANY, ANY) == mismatch(argument("bytes", 2, 1))
    closed = ConnectionResetError("the stream closed")

    def broken() -> Iterator[bytes]:
        yield chunks[0]
        raise closed

    with pytest.raises(ConnectionResetError) as raised:
        Replica.restore(VT, FINAL, broken(), ANY, ANY)
    assert raised.value is closed


def test_state_keys_namespaces_and_their_bytes() -> None:
    for c in VECTORS["stateKeys"]:
        assert key_outcome(state_key_parse(c["key"])) == c["outcome"], repr(c["key"])[:40]
    for c in VECTORS["stateKeyBytes"]:
        assert key_outcome(state_key_from_bytes(bytes.fromhex(c["bytes"]))) == c["outcome"], c["bytes"][:40]
    for c in VECTORS["namespaces"]:
        assert key_outcome(state_namespace_parse(c["namespace"])) == c["outcome"], c["namespace"][:40]
    outcomes = [c["outcome"] for c in VECTORS["stateKeys"] + VECTORS["stateKeyBytes"] + VECTORS["namespaces"]]
    pinned = {o["kind"] for o in outcomes if o != "accepted"}
    assert set(get_args(state_key_errors.StateKeyErrorKind)) <= pinned, "every state key error kind has a row"


def test_a_surrogate_counts_three_utf8_bytes_as_in_typescript() -> None:
    assert err(state_key_parse("\ud800" * 86), "258 bytes") == state_key_errors.TooLong(limit=256)
    assert kind_of(err(state_key_parse("\ud800" * 85), "255 bytes")) == "InvalidSegment"


def test_version_keys() -> None:
    """Each row's key, or, for a version past 2**63 - 1, exactly its refusal, by the row's version: by its bit length."""
    past = vt_errors.InvalidVersion(reason=version_refusal.ValueRange(negative=False, bits=64, maximum=2**63 - 1))
    refused = {2**63: past, 2**63 + 1: past, 2**64 - 1: past}
    rows = {c["version"] for c in VECTORS["versionKeys"] if c["outcome"] != "accepted"}
    assert rows == set(refused), "every refused row has its refusal, and no other"
    for c in VECTORS["versionKeys"]:
        got = VT.vkey(c["version"])
        if c["outcome"] == "accepted":
            assert got == Ok(bytes.fromhex(c["key"])), c["version"]
        else:
            assert got == Err(refused[c["version"]]), c["version"]
            assert kind_of(got.error) == c["outcome"]["kind"], f"{c['version']}: the row's kind"


def test_an_int_version_no_u64_holds_is_the_keys_refusal_in_its_turn() -> None:
    """A negative version, or one past 2**64 - 1, is the version key's ValueRange (by its sign and its magnitude's bit
    length, with the key's maximum), never a TypeMismatch, and refused after the root, before the proof is read."""
    proof = value_of(next(p for p in VECTORS["proofs"] if p["kind"] == "versions")["cbor"])
    not_a_proof = ok(Value.int(1), "not a proof")
    short_root = Err(
        vt_errors.Malformed(
            reason=vt_malformed_reason.InvalidDigest(
                subject="root", error=hash_errors.InvalidLength(algorithm="SHA-256", expected=32, actual=31)
            )
        )
    )
    for version, negative, bits in ((-1, True, 1), (2**64, False, 65)):
        refused = Err(
            vt_errors.InvalidVersion(reason=version_refusal.ValueRange(negative=negative, bits=bits, maximum=2**63 - 1))
        )
        assert VT.vkey(version) == refused, version
        assert VT.verify_version(ROOT, not_a_proof, version) == refused, f"{version}: before the proof"
        assert VT.verify_historical_key(ROOT, not_a_proof, version) == refused
        assert VT.verify_as_of(ROOT, not_a_proof, version) == refused
        assert VT.verify_versions(ROOT, not_a_proof, version, None, []) == refused, "from"
        assert VT.verify_versions(ROOT, not_a_proof, 1, version, []) == refused, "until"
        assert VT.verify_versions(ROOT, not_a_proof, 1, None, [(version, ROOT)]) == refused, "a claim"
        assert VT.verify_version(ROOT[:31], proof, version) == short_root, f"{version}: the root first"
        assert VT.verify_versions(ROOT[:31], proof, 1, None, [(version, ROOT)]) == short_root
    assert VT.vkey(untyped("1")) == mismatch(argument("integer", 0)), "a version of an unsigned-long key is an int"


def test_claimed_versions_are_checked_one_by_one_their_roots_read_in_turn() -> None:
    """Each claim in order: its version's key (a bytes version of another width by its length, never copied), then
    its state root's width, so the first claim at fault answers, with nothing standing in for those after it."""
    c = next(r for r in VECTORS["versionErrors"] if r["name"] == "historical: version b was never committed, width 32")
    vt = ok(VersionedTrie.of(ok(VersionKey.bytes(32), "key")), "profile")
    proof, good = value_of(c["proof"]), bytes.fromhex(c["at"])
    root = vt.empty_state_root
    short = Err(vt_errors.InvalidVersion(reason=version_refusal.EncodedWidth(expected=32, actual=31)))
    long = Err(vt_errors.InvalidVersion(reason=version_refusal.EncodedWidth(expected=32, actual=1_000_000)))
    state_root = Err(
        vt_errors.Malformed(
            reason=vt_malformed_reason.InvalidDigest(
                subject="stateRoot", error=hash_errors.InvalidLength(algorithm="SHA-256", expected=32, actual=31)
            )
        )
    )
    big = bytes(1_000_000)
    assert vt.verify_versions(root, proof, good, None, [(good, root), (good[:31], root)]) == short, "the second claim"
    assert vt.verify_versions(root, proof, good, None, [(good, root[:31]), (good[:31], root)]) == state_root, (
        "the first claim's root, before the second claim's version"
    )
    assert vt.verify_versions(root, proof, good, None, [(good[:31], root[:31])]) == short, "a version before its root"
    assert vt.verify_versions(root, proof, good, None, [(good, root), (big, root), (big, root)]) == long, (
        "a long version by its length"
    )


def test_requested_versions_are_checked_before_the_proof_is_bound() -> None:
    """Cheapest first (conformance.md section 5, stage 1): a requested version, either bound of a range, and every
    claimed version are the caller's arguments, so a key of another width is refused before the proof is decoded or
    bound, never as the binding's RootMismatch."""
    c = next(r for r in VECTORS["versionErrors"] if r["width"] == 32 and r["check"] == "historical")
    vt = ok(VersionedTrie.of(ok(VersionKey.bytes(32), "key")), "profile")
    proof, good, short = value_of(c["proof"]), bytes.fromhex(c["at"]), b"\x31" * 31
    other = vt.empty_state_root
    unbound = vt_errors.RootMismatch(
        component="root", expected=trusted_root.Digest(hex=other.hex()), computed=c["root"]
    )
    assert vt.verify_version(other, proof, good) == Err(unbound), "a well-formed version reaches the binding"
    assert vt.verify_versions(other, proof, good, None, []) == Err(unbound)
    refused = Err(vt_errors.InvalidVersion(reason=version_refusal.EncodedWidth(expected=32, actual=31)))
    assert vt.verify_version(other, proof, short) == refused, "verify_version"
    assert vt.verify_historical_key(other, proof, short) == refused, "verify_historical_key"
    assert vt.verify_as_of(other, proof, short) == refused, "verify_as_of"
    assert vt.verify_versions(other, proof, short, None, []) == refused, "from"
    assert vt.verify_versions(other, proof, good, short, []) == refused, "until"
    assert vt.verify_versions(other, proof, good, None, [(short, other)]) == refused, "a claim"
    assert vt.verify_versions(other, proof, good, short, [(b"\x32" * 33, other)]) == refused, "the bounds first"
    not_a_proof = ok(Value.int(1), "not a proof")
    assert vt.verify_version(other, not_a_proof, short) == refused, "before the proof is decoded"
    assert vt.verify_versions(other, not_a_proof, good, None, [(short, other)]) == refused, "a claim, before decoding"


def version_error(c: Json) -> Json:
    """A row's refusal, under the bytes key of its width: "at" is the version itself, given to the verifier as it is
    (at width 8 the default key's decoding of it is the same version's key), so a version of another width reaches
    the verifier, which refuses it before it binds the proof."""
    vt = ok(VersionedTrie.of(ok(VersionKey.bytes(c["width"]), "key")), "profile")
    if c["check"] == "replica":
        replica = ok(Replica.empty(vt), "empty")
        for d in c["deltas"]:
            match replica.apply_delta(value_of(d)):
                case Ok(next_replica):
                    replica = next_replica
                case Err(e):
                    return e
        return None
    state = vt.verify_historical_key(bytes.fromhex(c["root"]), value_of(c["proof"]), bytes.fromhex(c["at"]))
    return state.error if isinstance(state, Err) else None


def version_key(first: int, width: int) -> str:
    """The key of version `first` of `width` bytes, as the reference builds the rows' versions a < b < c: its first
    byte, then `0x30 + i % 0x4f` at each later byte `i`, so a truncated key could not pass for the full one."""
    return bytes([first, *(0x30 + i % 0x4F for i in range(1, width))]).hex()


def expected_version_errors() -> dict[str, object]:
    """The reference's refusal of every `versionErrors` row, by its name: a and c committed, b never; at the bytes
    key's widths, a version one byte short of b refused before the proof is bound."""
    rows: dict[str, object] = {}
    for width in (8, 32, 1024):
        rows[f"replica: version a after c, width {width}"] = vt_errors.VersionNotIncreasing(
            head=version_key(3, width), next=version_key(1, width)
        )
        rows[f"historical: version b was never committed, width {width}"] = vt_errors.UnknownVersion(
            version=version_key(2, width)
        )
        if width != 8:
            short = f"historical precedence: a version one byte short, against another root: the version first, width {width}"
            rows[short] = vt_errors.InvalidVersion(
                reason=version_refusal.EncodedWidth(expected=width, actual=width - 1)
            )
    return rows


def test_version_errors_name_versions_by_their_full_keys() -> None:
    """Each row's refusal is exactly the reference's, by its name, and the outcome the row records: the versions a
    refusal names in full, and a version of another width refused before the proof is bound."""
    expected = expected_version_errors()
    names = [c["name"] for c in VECTORS["versionErrors"]]
    assert set(names) == set(expected), "every row has its refusal, and no other"
    assert len(names) == len(expected) == 8, "no row repeats a name"
    for c in VECTORS["versionErrors"]:
        e = version_error(c)
        assert e == expected[c["name"]], c["name"]
        o = c["outcome"]
        match e:
            case vt_errors.VersionNotIncreasing(head=h, next=n):
                assert {"kind": e.kind, "head": h, "next": n} == o, c["name"]
            case vt_errors.UnknownVersion(version=v):
                assert {"kind": e.kind, "version": v} == o, c["name"]
            case vt_errors.InvalidVersion(reason=version_refusal.EncodedWidth(expected=w, actual=n)):
                assert {"kind": e.kind, "reason": {"kind": "EncodedWidth", "expected": w, "actual": n}} == o, c["name"]
            case _:
                msg = f"{c['name']}: {e!r}"
                raise AssertionError(msg)


def test_every_proof_answers_its_claims() -> None:
    assert {p["kind"] for p in VECTORS["proofs"]} == {"state", "historical", "version", "asOf", "head", "versions"}
    for p in VECTORS["proofs"]:
        proof = value_of(p["cbor"])
        assert ok(VT.decode_proof(proof), p["name"]) == FINAL, f"{p['name']}: the head binds to the root"
        at = p.get("at")
        match p["kind"]:
            case "state" | "historical":
                state = ok(
                    VT.verify_state(ROOT, proof) if p["kind"] == "state" else VT.verify_historical_key(ROOT, proof, at),
                    p["name"],
                )
                for c in p.get("claims", []):
                    claimed = None if "value" not in c else value_of(c["value"])
                    assert state.holds(c["key"], claimed) == Ok(True), f"{p['name']}: {c['key']}"
                    looked = ok(state.lookup(c["key"]), "lookup")
                    assert looked == (None if claimed is None else ok(VT.value_hash(claimed), "hash"))
                    if claimed is not None:
                        assert state.holds(c["key"], ok(Value.int(424242), "other")) == Ok(False), "another value"
                for listing in p.get("listings", []):
                    got = [(k, h.hex()) for k, h in ok(state.namespace(listing["namespace"]), "namespace")]
                    want = [
                        (e["key"], ok(VT.value_hash(value_of(e["value"])), "hash").hex()) for e in listing["entries"]
                    ]
                    assert got == want, f"{p['name']}: {listing['namespace']}"
            case "version":
                state_root = ok(VT.verify_version(ROOT, proof, at), p["name"])
                assert (None if state_root is None else state_root.hex()) == p.get("answer", {}).get("stateRoot")
                mismatch = vt_malformed_reason.VersionMismatch(
                    actual=ok(VT.vkey(at), "vkey").hex(), expected=ok(VT.vkey(at + 1), "vkey").hex()
                )
                assert VT.verify_version(ROOT, proof, at + 1) == Err(vt_errors.Malformed(reason=mismatch))
            case "asOf":
                found = ok(VT.verify_as_of(ROOT, proof, at), p["name"])
                assert ({} if found is None else {"version": found[0], "stateRoot": found[1].hex()}) == p["answer"]
            case "head":
                assert ok(VT.verify_head(ROOT, proof), p["name"]) == FINAL
            case "versions":
                versions = [(v["version"], bytes.fromhex(v["stateRoot"])) for v in p.get("versions", [])]
                assert VT.verify_versions(ROOT, proof, at, p.get("until"), versions) == Ok(True), p["name"]
                assert VT.verify_versions(ROOT, proof, at, p.get("until"), versions[1:]) == Ok(False), "one left out"
        unbound = vt_errors.RootMismatch(
            component="root", expected=trusted_root.Digest(hex=VT.empty_state_root.hex()), computed=ROOT.hex()
        )
        assert VT.verify_head(VT.empty_state_root, proof) == Err(unbound), f"{p['name']}: the binding fails"


# ------------------------------------------------------------------------------------------------ refusals_v1.json

REFUSALS: Final = load("refusals_v1.json")
TAGGED: Final = ok(MerkleHashing.tagged(), "tagged")
T: Final = ok(TrieHashing.of(), "trie")
# proofs that decode, so a check of them refuses a caller's digest of the wrong width before anything else: the SDK
# takes a decoded proof, and these probe its digest arguments ahead of the row's own proof's decoding
ANY_INCLUSION: Final = ok(InclusionProof.of(TAGGED, 0, 1, []), "a proof that decodes")
ANY_CONSISTENCY: Final = ok(ConsistencyProof.of(TAGGED, 0, 0, []), "a proof that decodes")


def mode_of(m: Json | None) -> KeyMode:
    m = m or {"fixed": 0}
    return ok(KeyMode.fixed(m["fixed"]) if "fixed" in m else KeyMode.variable(m["variable"]), "mode")


def outcome_of(e: object) -> Json:
    """A refusal as the vectors record it: its family and kind, and its normative fields."""
    match e:
        case vt_errors.TooLarge(limit=limit):
            return {"versionedTrie": "TooLarge", "limit": limit}
        case vt_errors.TooDeep(depth=depth, limit=limit):
            return {"versionedTrie": "TooDeep", "limit": limit, "depth": depth}
        case vt_errors.Trie(error=t):
            return {"versionedTrie": "Trie", "cause": {"trie": t.kind}}
        case vt_errors.Key(error=k):
            segment = getattr(k, "segment", None)
            return {
                "versionedTrie": "Key",
                "cause": {"stateKey": k.kind} | ({} if segment is None else {"segment": segment}),
            }
        case vt_errors.RootMismatch(component=c):
            return {"versionedTrie": "RootMismatch", "component": c}
        case (
            vt_errors.Empty()
            | vt_errors.InvalidVersion()
            | vt_errors.VersionNotIncreasing()
            | vt_errors.VersionConflict()
        ):
            return {"versionedTrie": kind_of(e)}
        case vt_errors.CommitRewrite() | vt_errors.NotRetained() | vt_errors.UnknownVersion() | vt_errors.NotCovered():
            return {"versionedTrie": kind_of(e)}
        case vt_errors.Malformed() | vt_errors.Store():
            return {"versionedTrie": kind_of(e)}
        case merkle_errors.TooLarge(limit=limit):
            return {"merkle": "TooLarge", "limit": limit}
        case merkle_errors.IndexOutOfRange() | merkle_errors.InvalidSizes() | merkle_errors.InvalidProof():
            return {"merkle": kind_of(e)}
        case merkle_errors.RootMismatch() | merkle_errors.Encoding():
            return {"merkle": kind_of(e)}
        case trie_errors.TooLarge(limit=limit):
            return {"trie": "TooLarge", "limit": limit}
        case (
            trie_errors.InvalidKey()
            | trie_errors.MissingNode()
            | trie_errors.InvalidNode()
            | trie_errors.InvalidProof()
        ):
            return {"trie": kind_of(e)}
        case trie_errors.RootMismatch() | trie_errors.Encoding() | trie_errors.NotCovered():
            return {"trie": kind_of(e)}
        case pmt_errors.Position(depth=depth):
            return {"poseidonMerkle": "Position", "depth": depth}
        case pmt_errors.Depth() | pmt_errors.OccupiedPosition() | pmt_errors.Encoding() | pmt_errors.DepthMismatch():
            return {"poseidonMerkle": kind_of(e)}
    return {"unexpected": repr(e)}


def refused(r: Ok[object] | Err[object]) -> Json:
    return "accepted" if isinstance(r, Ok) else outcome_of(r.error)


def commit(c: Json) -> Json:
    """`vt-commit`: each value's depth and weight alone, then the delta's weight, then each value's measured length."""
    upserts = [(u["stateKey"], built(u["value"])) for u in c.get("batch", [])]
    for k, v in upserts:
        if v.depth > VERSIONED_MAX_VALUE_DEPTH or v.weight > VERSIONED_MAX_VALUE_BYTES:
            r = VT.check_value(k, v)
            if isinstance(r, Err):
                return outcome_of(r.error)
    head: dict[str, Data] = {"v": bytes.fromhex("0000000000000001"), "s": bytes(32), "h": bytes(32)}
    writes: list[Data] = [{"k": k, "v": v} for k, v in upserts]
    delta = ok(Value.of({"head": head, "upserts": writes, "removes": []}), "delta")
    if delta.weight > MAX_PROOF_WEIGHT:
        return {"versionedTrie": "TooLarge", "limit": MAX_PROOF_WEIGHT}
    for k, v in upserts:
        r = VT.check_value(k, v)
        if isinstance(r, Err):
            return outcome_of(r.error)
    return "accepted"


def run(c: Json) -> Json:
    """A case's outcome, by its check (conformance.md section 6)."""
    match c["check"]:
        case "vt-value":
            return refused(VT.check_value(c["stateKey"], built(c["input"])))
        case "vt-chunk":
            return refused(VT.decode_chunk(bytes.fromhex(c["chunk"]) if "chunk" in c else bytes(c["zeros"])))
        case "vt-delta":
            return refused(VT.decode_delta(built(c["input"])))
        case "vt-proof":
            return refused(VT.decode_proof(built(c["input"])))
        case "vt-state" | "vt-historical":
            # the binding parses the caller's root first, then decodes the proof
            proof, root = built(c["input"]), bytes.fromhex(c["root"])
            state = (
                VT.verify_state(root, proof)
                if c["check"] == "vt-state"
                else VT.verify_historical_key(root, proof, c["at"])
            )
            return refused(state.value.lookup(c["stateKey"]) if isinstance(state, Ok) else state)
        case "vt-replica":
            replica = ok(Replica.empty(VT), "empty")
            for d in c.get("inputs", []):
                match replica.apply_delta(built(d)):
                    case Err(e):
                        return outcome_of(e)
                    case Ok(next_replica):
                        replica = next_replica
            return "accepted"
        # cheap checks first: the caller's digests are parsed before the proof is decoded
        case "merkle-inclusion":
            probe = merkle_check_inclusion(
                TAGGED, bytes.fromhex(c["root"]), bytes.fromhex(c["leafHash"]), ANY_INCLUSION
            )
            if isinstance(probe, Err) and isinstance(probe.error, merkle_errors.Encoding):
                return outcome_of(probe.error)
            p = InclusionProof.decode(TAGGED, built(c["input"]))
            if isinstance(p, Err):
                return outcome_of(p.error)
            return refused(
                merkle_check_inclusion(TAGGED, bytes.fromhex(c["root"]), bytes.fromhex(c["leafHash"]), p.value)
            )
        case "merkle-consistency":
            probe = merkle_check_consistency(
                TAGGED, bytes.fromhex(c["oldRoot"]), bytes.fromhex(c["root"]), ANY_CONSISTENCY
            )
            if isinstance(probe, Err) and isinstance(probe.error, merkle_errors.Encoding):
                return outcome_of(probe.error)
            q = ConsistencyProof.decode(TAGGED, built(c["input"]))
            if isinstance(q, Err):
                return outcome_of(q.error)
            return refused(
                merkle_check_consistency(TAGGED, bytes.fromhex(c["oldRoot"]), bytes.fromhex(c["root"]), q.value)
            )
        case "trie-lookup":
            checked = trie_check(T, mode_of(c.get("mode")), bytes.fromhex(c["root"]), built(c["input"]))
            if isinstance(checked, Err):
                return outcome_of(checked.error)
            found = checked.value.lookup(bytes.fromhex(c["key"]))
            if isinstance(found, Err):
                return outcome_of(found.error)
            return {"trie": "NotCovered"} if isinstance(found.value, NotCovered) else "accepted"
        case "poseidon-proof":
            return refused(PoseidonMerkleProof.decode(built(c["input"])))
        case "vt-commit":
            return commit(c)
        case "merkle-verify":
            claim = built(c.get("claim", {"leaf": ""}))
            return refused(merkle_verify(TAGGED, bytes.fromhex(c["root"]), c.get("size", 0), claim, built(c["input"])))
        case "trie-verify":
            claimed = built(c["claim"]) if "claim" in c else None
            return refused(
                trie_verify(
                    T,
                    mode_of(c.get("mode")),
                    bytes.fromhex(c["root"]),
                    bytes.fromhex(c["key"]),
                    claimed,
                    built(c["input"]),
                )
            )
        case "trie-prefix-verify":
            entries = [(bytes.fromhex(e["key"]), built(e["value"])) for e in c.get("entries", [])]
            return refused(
                trie_prefix_verify(
                    T,
                    mode_of(c.get("mode")),
                    bytes.fromhex(c["root"]),
                    bytes.fromhex(c["prefix"]),
                    entries,
                    built(c["input"]),
                )
            )
    msg = f"unknown check {c['check']}"
    raise AssertionError(msg)


def normalised(o: Json) -> Json:
    """A vector outcome without its absent fields."""
    return {k: normalised(v) for k, v in o.items() if v is not None} if isinstance(o, dict) else o


def test_every_refusal_case_gives_its_kind_and_normative_fields() -> None:
    assert len(REFUSALS["cases"]) == 80, "refusal cases"
    assert len({c["check"] for c in REFUSALS["cases"]}) == 15, "a case for every check"
    failed = [
        f"{c['name']}: expected {c['outcome']}, got {run(c)}"
        for c in REFUSALS["cases"]
        if run(c) != normalised(c["outcome"])
    ]
    assert not failed, "\n".join(failed)


def test_every_kind_of_the_proof_families_has_a_row_or_is_exempt() -> None:
    outcomes = [c["outcome"] for c in REFUSALS["cases"] if c["outcome"] != "accepted"]
    vts = {o["versionedTrie"] for o in outcomes if "versionedTrie" in o}
    vts |= {r["outcome"]["kind"] for r in VECTORS["versionErrors"]}
    merkles = {o["merkle"] for o in outcomes if "merkle" in o} | {
        r["error"] for r in load("merkle_v1.json")["malformed"]
    }
    tries = {o["trie"] for o in outcomes if "trie" in o} | {r["error"] for r in load("trie_v1.json")["malformed"]}
    tries |= {o["cause"]["trie"] for o in outcomes if "trie" in o.get("cause", {})}
    poseidons = {o["poseidonMerkle"] for o in outcomes if "poseidonMerkle" in o}
    exempt_vt = {"Empty", "VersionConflict", "CommitRewrite", "NotRetained", "Store"}
    for k in get_args(vt_errors.VersionedTrieErrorKind):
        assert (k in vts) != (k in exempt_vt), f"versioned trie {k}: a row exactly when not exempt"
    assert set(get_args(merkle_errors.MerkleErrorKind)) <= merkles, "every Merkle kind has a row"
    for k in get_args(trie_errors.TrieErrorKind):
        assert (k in tries) != (k in {"MissingNode", "InvalidNode"}), f"trie {k}: a row exactly when not exempt"
    # DepthMismatch is a verifier's, which poseidon-proof (a decoding) never reaches: jlvm_v1.json's pmt_verify rows pin it
    exempt_poseidon = {"Depth", "OccupiedPosition", "DepthMismatch"}
    for k in get_args(pmt_errors.PoseidonMerkleErrorKind):
        assert (k in poseidons) != (k in exempt_poseidon), f"Poseidon {k}: a row exactly when not exempt"
