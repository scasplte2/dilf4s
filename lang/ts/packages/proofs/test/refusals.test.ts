/**
 * `shared/vectors/refusals_v1.json` (docs/specs/conformance.md): every case run as section 6 of the spec defines its
 * check, and its outcome compared with the vector's: "accepted", or the refusal's kind and normative fields. Each
 * refusal is also compared whole, typed, with the reference's (`RefusalVectors.scala`, projected to the wire families).
 */
import { describe, expect, it } from "vitest";

import { digestFromBytes, fromHex, models, Preview, Value, type TypeMismatch } from "@kd5ujc/dilf4s-core";

import { MAX_PROOF_WEIGHT, merkle, poseidon, trie, versioned } from "../src/index.js";
import { bytes, expectOk, loadVectors, valueOf } from "./vectors.js";

type Case = models.refusalVectors.RefusalCase;
type Outcome = models.refusalVectors.RefusalOutcome;

const vectors = loadVectors("refusals_v1.json", models.refusalVectors.RefusalVectors);
const vt = expectOk(versioned.VersionedTrie.of("SHA-256", expectOk(versioned.VersionKey.unsignedLong(8), "version key")), "profile");

/** `template` with every text `"$"` replaced by `v`; templates are a few levels deep. */
function fill(template: Value, v: Value): Value {
  if (template.kind === "text") return template.value === "$" ? v : template;
  if (template.kind === "array") return expectOk(Value.array(template.items.map((x) => fill(x, v))), "array");
  if (template.kind === "map") return expectOk(Value.map(template.entries().map(([k, x]) => [k, fill(x, v)] as const)), "map");
  return template;
}

/** A `built-value`: every occurrence is the one value, shared, so building never costs the weight. */
function built(b: models.refusalVectors.BuiltValue): Value {
  return (b.steps ?? []).reduce<Value>((v, step) => {
    if ("copies" in step) return expectOk(Value.array(Array.from({ length: Number(step.copies) }, () => v)), "copies");
    const t = valueOf(step.template);
    return Array.from({ length: Number(step.times) }).reduce<Value>((x) => fill(t, x), v);
  }, valueOf(b.leaf));
}

/** A check's refusal, whole and typed, by the family its check belongs to. */
type Refused =
  | { readonly kind: "refused"; readonly family: "versionedTrie"; readonly error: versioned.VersionedTrieError }
  | { readonly kind: "refused"; readonly family: "merkle"; readonly error: merkle.MerkleError }
  | { readonly kind: "refused"; readonly family: "trie"; readonly error: trie.TrieError }
  | { readonly kind: "refused"; readonly family: "poseidonMerkle"; readonly error: poseidon.PoseidonMerkleError };

/**
 * A case's result: accepted, its first refusal, or an argument refused as of the wrong type (a `TypeMismatch`, kept
 * whole), which is no family's and which no row holds.
 */
type Ran = { readonly kind: "accepted" } | Refused | { readonly kind: "unexpected"; readonly error: TypeMismatch };

const ACCEPTED: Ran = Object.freeze({ kind: "accepted" });
const unexpected = (error: TypeMismatch): Ran => ({ kind: "unexpected", error });

type Checked<E> = { readonly ok: true } | { readonly ok: false; readonly error: E };
const vtRan = (r: Checked<versioned.VersionedRefusal>): Ran => (r.ok ? ACCEPTED : r.error.kind === "TypeMismatch" ? unexpected(r.error) : { kind: "refused", family: "versionedTrie", error: r.error });
const merkleRan = (r: Checked<merkle.MerkleError | TypeMismatch>): Ran => (r.ok ? ACCEPTED : r.error.kind === "TypeMismatch" ? unexpected(r.error) : { kind: "refused", family: "merkle", error: r.error });
const trieRan = (r: Checked<trie.TrieError | TypeMismatch>): Ran => (r.ok ? ACCEPTED : r.error.kind === "TypeMismatch" ? unexpected(r.error) : { kind: "refused", family: "trie", error: r.error });
const poseidonRan = (r: Checked<poseidon.PoseidonMerkleError | TypeMismatch>): Ran =>
  r.ok ? ACCEPTED : r.error.kind === "TypeMismatch" ? unexpected(r.error) : { kind: "refused", family: "poseidonMerkle", error: r.error };

/** A versioned-trie refusal as the vectors record it: its kind, the kind it wraps, and its normative fields. */
function versionedOutcome(e: versioned.VersionedTrieError): Outcome {
  const segment = e.kind === "Key" && (e.error.kind === "InvalidSegment" || e.error.kind === "SegmentTooLong") ? BigInt(e.error.segment) : undefined;
  const cause = e.kind === "Trie" ? { trie: e.error.kind } : e.kind === "Key" ? { stateKey: e.error.kind, segment } : undefined;
  const limit = e.kind === "TooLarge" || e.kind === "TooDeep" ? BigInt(e.limit) : undefined;
  const depth = e.kind === "TooDeep" ? BigInt(e.depth) : undefined;
  const component = e.kind === "RootMismatch" ? e.component : undefined;
  return { versionedTrie: e.kind, cause, limit, depth, component };
}

/** A refusal as the vectors record it: its family's kind and the normative fields. */
function refusalOutcome(r: Refused): Outcome {
  switch (r.family) {
    case "versionedTrie":
      return versionedOutcome(r.error);
    case "merkle":
      return { merkle: r.error.kind, limit: r.error.kind === "TooLarge" ? BigInt(r.error.limit) : undefined };
    case "trie":
      return { trie: r.error.kind, limit: r.error.kind === "TooLarge" ? BigInt(r.error.limit) : undefined };
    case "poseidonMerkle":
      return { poseidonMerkle: r.error.kind, depth: r.error.kind === "Position" ? BigInt(r.error.depth) : undefined };
  }
}

/**
 * A case's result as the corpus records it, for the comparison alone: "accepted", or the refusal's projection. A
 * `TypeMismatch` stays whole, which equals no outcome, so the case fails and shows it.
 */
function outcomeOf(r: Ran): Outcome | TypeMismatch {
  switch (r.kind) {
    case "accepted":
      return "accepted";
    case "refused":
      return refusalOutcome(r);
    case "unexpected":
      return r.error;
  }
}

const modeOf = (m: models.refusalVectors.RefusalMode | undefined): trie.KeyMode => {
  const x = m ?? { fixed: 0n };
  return expectOk("fixed" in x ? trie.KeyMode.fixed(Number(x.fixed)) : trie.KeyMode.variable(Number(x.variable)), "mode");
};

/** The hash family's refusal of a caller's digest, as `digestFromBytes` gives it. */
type DigestRefusal = Extract<ReturnType<typeof digestFromBytes>, { readonly ok: false }>["error"];

/**
 * A caller's digest as the SDK takes it, parsed before the proof is decoded (cheap checks first, conformance.md section
 * 5): `undefined` when it is a SHA-256 digest, else its family's malformed refusal naming it, `refused`.
 */
function unparsed(digest: Uint8Array, refused: (e: DigestRefusal) => Ran): Ran | undefined {
  const d = digestFromBytes("SHA-256", digest);
  return d.ok ? undefined : refused(d.error);
}

type MerkleSubject = models.proofsErrors.MerkleDigestSubject;
const merkleDigest =
  (subject: MerkleSubject) =>
  (e: DigestRefusal): Ran =>
    e.kind === "TypeMismatch" ? unexpected(e) : { kind: "refused", family: "merkle", error: { kind: "Encoding", reason: { kind: "InvalidDigest", subject, error: e } } };
const trieRoot = (e: DigestRefusal): Ran =>
  e.kind === "TypeMismatch" ? unexpected(e) : { kind: "refused", family: "trie", error: { kind: "Encoding", reason: { kind: "InvalidDigest", subject: { kind: "Root" }, error: e } } };
const vtRoot = (e: DigestRefusal): Ran =>
  e.kind === "TypeMismatch" ? unexpected(e) : { kind: "refused", family: "versionedTrie", error: { kind: "Malformed", reason: { kind: "InvalidDigest", subject: "root", error: e } } };

/** The case's result, by its check (conformance.md section 6): its first refusal, or accepted. */
function run(c: Case, rootOverride?: Uint8Array): Ran {
  const input = (): Value => built(c.input ?? { leaf: "" });
  const stateKey = (): versioned.StateKey => expectOk(versioned.StateKey.parse(c.stateKey ?? ""), "state key");
  const root = (): Uint8Array => rootOverride ?? bytes(c.root ?? "");
  switch (c.check) {
    case "vt-value":
      return vtRan(vt.checkValue(stateKey(), input()));
    case "vt-chunk":
      return vtRan(vt.decodeChunk(c.chunk === undefined ? new Uint8Array(Number(c.zeros)) : bytes(c.chunk)));
    case "vt-delta":
      return vtRan(vt.decodeDelta(input()));
    case "vt-proof":
      return vtRan(vt.decodeProof(input()));
    case "vt-state": {
      const r = unparsed(root(), vtRoot);
      if (r !== undefined) return r;
      const p = vt.decodeProof(input());
      if (!p.ok) return vtRan(p);
      const s = vt.verifyState(root(), p.value);
      return vtRan(s.ok ? s.value.lookup(stateKey()) : s);
    }
    case "vt-historical": {
      const r = unparsed(root(), vtRoot);
      if (r !== undefined) return r;
      const p = vt.decodeProof(input());
      if (!p.ok) return vtRan(p);
      const s = vt.verifyHistoricalKey(root(), p.value, c.at ?? 0n);
      return vtRan(s.ok ? s.value.lookup(stateKey()) : s);
    }
    case "vt-replica": {
      let replica = expectOk(versioned.Replica.empty(vt), "Replica.empty");
      for (const d of c.inputs ?? []) {
        const delta = vt.decodeDelta(built(d));
        if (!delta.ok) return vtRan(delta);
        const next = replica.applyDelta(delta.value);
        if (!next.ok) return vtRan(next);
        replica = next.value;
      }
      return ACCEPTED;
    }
    case "merkle-inclusion": {
      const hashing = expectOk(merkle.TaggedMerkleHashing.of("SHA-256"), "TaggedMerkleHashing.of");
      const r = unparsed(root(), merkleDigest({ kind: "Root" })) ?? unparsed(bytes(c.leafHash ?? ""), merkleDigest({ kind: "LeafHash" }));
      if (r !== undefined) return r;
      const p = merkle.InclusionProof.decode(hashing, input());
      return merkleRan(p.ok ? merkle.checkInclusion(hashing, root(), bytes(c.leafHash ?? ""), p.value) : p);
    }
    case "merkle-consistency": {
      const hashing = expectOk(merkle.TaggedMerkleHashing.of("SHA-256"), "TaggedMerkleHashing.of");
      const r = unparsed(bytes(c.oldRoot ?? ""), merkleDigest({ kind: "OldRoot" })) ?? unparsed(root(), merkleDigest({ kind: "NewRoot" }));
      if (r !== undefined) return r;
      const p = merkle.ConsistencyProof.decode(hashing, input());
      return merkleRan(p.ok ? merkle.checkConsistency(hashing, bytes(c.oldRoot ?? ""), root(), p.value) : p);
    }
    case "trie-lookup": {
      const mode = modeOf(c.mode);
      const hashing = expectOk(trie.TrieHashing.of("SHA-256"), "TrieHashing.of");
      const r = unparsed(root(), trieRoot);
      if (r !== undefined) return r;
      const p = trie.TrieProof.decode(hashing, input());
      if (!p.ok) return trieRan(p);
      const verified = trie.check(hashing, mode, root(), p.value);
      if (!verified.ok) return trieRan(verified);
      const found = verified.value.lookup(bytes(c.key ?? ""));
      if (!found.ok) return trieRan(found);
      // the lookup's own NotCovered answer is the check's refusal (trie_verify's for a key)
      return found.value.kind === "notCovered" ? { kind: "refused", family: "trie", error: { kind: "NotCovered", query: "key" } } : ACCEPTED;
    }
    case "vt-commit": {
      // the reference store's refusals before it writes, reproduced (this SDK has no store): what each value's depth and
      // weight alone refuse, then the weight of the delta it would serve at version 1 (no parent; the head's version
      // key and roots at their widths), `TooLarge` of the delta, then each value's measured length
      const upserts: models.versionedTrie.VersionedTrieUpsert[] = (c.batch ?? []).map((u) => ({ k: u.stateKey, v: built(u.value) }));
      for (const u of upserts.filter((x) => x.v.depth > versioned.MAX_VALUE_DEPTH || x.v.weight > BigInt(versioned.MAX_VALUE_BYTES))) {
        const deep = vt.checkValue(expectOk(versioned.StateKey.parse(u.k), "state key"), u.v);
        if (!deep.ok) return vtRan(deep);
      }
      const head = { v: expectOk(fromHex("0000000000000001"), "vkey"), s: new Uint8Array(32), h: new Uint8Array(32) };
      const delta = expectOk(models.versionedTrie.VersionedTrieDelta.encode({ head, upserts, removes: [] }), "delta");
      if (delta.weight > MAX_PROOF_WEIGHT) return { kind: "refused", family: "versionedTrie", error: { kind: "TooLarge", subject: { kind: "Delta" }, limit: Number(MAX_PROOF_WEIGHT) } };
      for (const u of upserts) {
        const checked = vt.checkValue(expectOk(versioned.StateKey.parse(u.k), "state key"), u.v);
        if (!checked.ok) return vtRan(checked);
      }
      return ACCEPTED;
    }
    case "merkle-verify": {
      const hashing = expectOk(merkle.TaggedMerkleHashing.of("SHA-256"), "TaggedMerkleHashing.of");
      const head = { root: root(), size: c.size ?? 0n };
      return merkleRan(merkle.merkleVerify(hashing, head, built(c.claim ?? { leaf: "" }), input()));
    }
    case "trie-verify": {
      const claim = c.claim === undefined ? null : built(c.claim);
      return trieRan(trie.trieVerify(expectOk(trie.TrieHashing.of("SHA-256"), "TrieHashing.of"), modeOf(c.mode), root(), bytes(c.key ?? ""), claim, input()));
    }
    case "trie-prefix-verify": {
      const entries: readonly trie.ClaimedEntry[] = (c.entries ?? []).map((e) => [bytes(e.key), built(e.value)] as const);
      return trieRan(trie.triePrefixVerify(expectOk(trie.TrieHashing.of("SHA-256"), "TrieHashing.of"), modeOf(c.mode), root(), bytes(c.prefix ?? ""), entries, input()));
    }
    case "poseidon-proof":
      return poseidonRan(poseidon.PoseidonMerkleProof.decode(input()));
  }
}

// ------------------------------------------------------------------ each refusal, whole

const rowNamed = (name: string): Case => {
  const c = vectors.cases.find((x) => x.name === name);
  if (c === undefined) throw new Error(`no row ${name}`);
  return c;
};
/** A row's trusted root, as the lowercase hex a refusal names it by. */
const rootOf = (name: string): string => rowNamed(name).root ?? "";

const WEIGHT_CAP = Number(MAX_PROOF_WEIGHT);
const SHA256 = "SHA-256";
const width = (actual: number): models.hashErrors.HashError => ({ kind: "InvalidLength", algorithm: SHA256, expected: 32, actual });
/** The largest version of an 8-byte `Long` key, 2^63 - 1. */
const LONG_MAX = (1n << 63n) - 1n;
/** A version key that spells 2^63: one more than a `Long` key decodes. */
const VERSION_2_63: versioned.VersionedTrieError = { kind: "InvalidVersion", reason: { kind: "EncodedRange", bits: 64, maximum: LONG_MAX } };
const OVER_WEIGHT: models.codecErrors.DecodeRefusal = { kind: "Decode", reason: { kind: "OverWeight", limit: MAX_PROOF_WEIGHT }, path: [], depth: 0 };
const key = (k: string): models.codecErrors.PathSegment => ({ kind: "Key", key: Preview.of(k) });

const vtRefused = (error: versioned.VersionedTrieError): Refused => ({ kind: "refused", family: "versionedTrie", error });
const merkleRefused = (error: merkle.MerkleError): Refused => ({ kind: "refused", family: "merkle", error });
const trieRefused = (error: trie.TrieError): Refused => ({ kind: "refused", family: "trie", error });
const poseidonRefused = (error: poseidon.PoseidonMerkleError): Refused => ({ kind: "refused", family: "poseidonMerkle", error });
const merkleWidth = (subject: MerkleSubject, actual: number): Refused => merkleRefused({ kind: "Encoding", reason: { kind: "InvalidDigest", subject, error: width(actual) } });
const trieRootWidth = (actual: number): Refused => trieRefused({ kind: "Encoding", reason: { kind: "InvalidDigest", subject: { kind: "Root" }, error: width(actual) } });
const valueTooLarge = vtRefused({ kind: "TooLarge", subject: { kind: "StateValue", key: Preview.of("a/1") }, limit: versioned.MAX_VALUE_BYTES });

/**
 * Every refusal row's exact typed error, by its name: the reference's (`RefusalVectors.scala`'s pinned native results,
 * and the reference's checks for the rest), projected to the wire families.
 */
const EXPECTED: Readonly<Record<string, Refused>> = {
  "value: 2^20 + 1 bytes, measured to the limit (weight 327,681)": valueTooLarge,
  "value: weight 2^21 - 1, refused by weight alone": valueTooLarge,
  "value: a saturated weight (70 doublings)": valueTooLarge,
  "value: 254 levels deep": vtRefused({ kind: "TooDeep", subject: { kind: "StateValue", key: Preview.of("a/1") }, depth: versioned.MAX_VALUE_DEPTH + 1, limit: versioned.MAX_VALUE_DEPTH }),
  // a zero byte is the integer 0: the rest are bytes past the item
  "chunk: 2^22 zero bytes pass the size check and do not decode": vtRefused({ kind: "Malformed", reason: { kind: "Value", cause: { kind: "Canonical", cause: { kind: "TrailingBytes", offset: 1 } } } }),
  "chunk: 2^22 + 1 zero bytes, refused by size": vtRefused({ kind: "TooLarge", subject: { kind: "SnapshotChunk" }, limit: versioned.MAX_CHUNK_BYTES }),
  "delta: weight 2^24 + 1, refused before decoding": vtRefused({ kind: "Malformed", reason: { kind: "Value", cause: OVER_WEIGHT } }),
  "delta: a saturated weight, refused before decoding": vtRefused({ kind: "Malformed", reason: { kind: "Value", cause: OVER_WEIGHT } }),
  "delta: a key the schema pattern accepts but the grammar refuses (a 65-byte segment)": vtRefused({ kind: "Key", error: { kind: "SegmentTooLong", key: Preview.of("x".repeat(65)), segment: 0, limit: versioned.MAX_SEGMENT_LENGTH } }),
  "proof precedence: head version 2^63, and a trailing top record: the head first": vtRefused(VERSION_2_63),
  "proof precedence: a trailing top record, and an at version 2^63: the top first": vtRefused({ kind: "Trie", error: { kind: "Encoding", reason: { kind: "TrailingRecords" } } }),
  "proof precedence: an at version 2^63, and a trailing history record: at first": vtRefused(VERSION_2_63),
  "proof precedence: head version 2^63, and a 31-byte state root in the head: v first": vtRefused(VERSION_2_63),
  "delta precedence: a 31-byte parent root, and head version 2^63: the parent first": vtRefused({ kind: "Malformed", reason: { kind: "InvalidDigest", subject: "encoded", error: width(31) } }),
  "delta precedence: head version 2^63, and an upserted key the grammar refuses: the head first": vtRefused(VERSION_2_63),
  "proof precedence: head version 2^63, and a top that is not an array: the shape first": vtRefused({
    kind: "Malformed",
    reason: { kind: "Value", cause: { kind: "Decode", reason: { kind: "ExpectedType", expected: ["array"], actual: "int" }, path: [key("top")], depth: 1 } },
  }),
  "delta precedence: head version 2^63, and upserts that are not an array: the shape first": vtRefused({
    kind: "Malformed",
    reason: { kind: "Value", cause: { kind: "Decode", reason: { kind: "ExpectedType", expected: ["array"], actual: "int" }, path: [key("upserts")], depth: 1 } },
  }),
  "chunk precedence: a history version 2^63 with a state root that is not bytes: the shape first": vtRefused({
    kind: "Malformed",
    reason: { kind: "Value", cause: { kind: "Decode", reason: { kind: "ExpectedType", expected: ["bytes"], actual: "int" }, path: [key("history"), key("[0]"), key("s")], depth: 3 } },
  }),
  "chunk precedence: a history version 2^63 with a 31-byte state root: v first": vtRefused(VERSION_2_63),
  "proof: a top trie with a trailing record": vtRefused({ kind: "Trie", error: { kind: "Encoding", reason: { kind: "TrailingRecords" } } }),
  "proof: an at version no version key decodes (2^63)": vtRefused(VERSION_2_63),
  "proof: a saturated weight, refused before decoding": vtRefused({ kind: "Malformed", reason: { kind: "Value", cause: OVER_WEIGHT } }),
  "state: against another root": vtRefused({ kind: "RootMismatch", component: "root", expected: { kind: "Digest", hex: rootOf("state: against another root") }, computed: rootOf("state: a/1 at the head") }),
  "state: precedence: an at version 2^63, against a 31-byte root: the root first": vtRefused({ kind: "Malformed", reason: { kind: "InvalidDigest", subject: "root", error: width(31) } }),
  "state: a/2, behind a stub of a proof of a/1": vtRefused({ kind: "NotCovered", query: { kind: "Key", key: Preview.of("a/2") } }),
  "historical: version 3 was never committed": vtRefused({ kind: "UnknownVersion", version: "0000000000000003" }),
  "replica: the first delta, then version 1 again": vtRefused({ kind: "VersionNotIncreasing", head: "0000000000000001", next: "0000000000000001" }),
  "merkle inclusion: against another root": merkleRefused({ kind: "RootMismatch", expected: rootOf("merkle inclusion: against another root"), computed: rootOf("merkle inclusion: leaf 0 of 3") }),
  "merkle inclusion: a path one digest short": merkleRefused({ kind: "InvalidProof", reason: { kind: "PathTooShort", proof: "inclusion" } }),
  "merkle inclusion: precedence: a path one digest short, against another root: the path first": merkleRefused({ kind: "InvalidProof", reason: { kind: "PathTooShort", proof: "inclusion" } }),
  "merkle inclusion: precedence: an index not below the size, and a 31-byte path digest: the path first": merkleWidth({ kind: "Path", index: 0 }, 31),
  "merkle inclusion: precedence: a path one digest short, against a 31-byte root: the root first": merkleWidth({ kind: "Root" }, 31),
  "merkle inclusion: precedence: an index not below the size, and a 31-byte leaf hash: the leaf hash first": merkleWidth({ kind: "LeafHash" }, 31),
  "merkle inclusion: precedence: a proof over the weight cap, against a 33-byte root: the root first": merkleWidth({ kind: "Root" }, 33),
  "merkle inclusion: a path of 508400 digests, over the weight cap": merkleRefused({ kind: "Encoding", reason: { kind: "Value", cause: OVER_WEIGHT } }),
  "merkle consistency: a saturated weight": merkleRefused({ kind: "Encoding", reason: { kind: "Value", cause: OVER_WEIGHT } }),
  "merkle consistency: precedence: a 31-byte old root, and sizes 3 to 1: the old root first": merkleWidth({ kind: "OldRoot" }, 31),
  "merkle consistency: precedence: a 31-byte old root, and a 33-byte new root: the old root first": merkleWidth({ kind: "OldRoot" }, 31),
  "merkle consistency: precedence: a 33-byte new root, and a saturated weight: the root first": merkleWidth({ kind: "NewRoot" }, 33),
  "trie: against another root": trieRefused({ kind: "RootMismatch", expected: rootOf("trie: against another root"), computed: rootOf("trie: key 0x01") }),
  "trie: key 0x02, behind a stub": trieRefused({ kind: "NotCovered", query: "key" }),
  "trie: a two-byte key in a fixed(1) trie": trieRefused({ kind: "InvalidKey", reason: { kind: "FixedLength", bytes: 1, actual: 2 } }),
  "trie: a saturated weight": trieRefused({ kind: "Encoding", reason: { kind: "Value", cause: OVER_WEIGHT } }),
  "trie: precedence: a proof invalid for the mode, against another root: the structure first": trieRefused({ kind: "InvalidProof", reason: { kind: "LeafEnd", bit: 8n, mode: { kind: "Fixed", bytes: 2 } } }),
  "trie: precedence: a proof invalid for the mode, against a 31-byte root: the root first": trieRootWidth(31),
  "trie: precedence: a saturated weight, against a 33-byte root: the root first": trieRootWidth(33),
  "poseidon: position 4 of depth 2": poseidonRefused({ kind: "Position", positionBits: 3, depth: 2 }),
  "poseidon: precedence: a sibling not below r, and position 4 of depth 2: the siblings first": poseidonRefused({
    kind: "Encoding",
    reason: {
      kind: "Value",
      cause: {
        kind: "Decode",
        // r - 1 is past 128 bits: the bound is held by its sign and bit length
        reason: { kind: "IntegerRange", bits: 254, lower: { kind: "Exact", value: 0n }, upper: { kind: "Wide", negative: false, bits: 254 } },
        path: [key("siblings"), key("[1]")],
        depth: 2,
      },
    },
  }),
  "poseidon: a saturated weight": poseidonRefused({ kind: "Encoding", reason: { kind: "Value", cause: OVER_WEIGHT } }),
  "trie prefix verify: an entry with an empty key and a null value: the null is refused first": trieRefused({ kind: "Encoding", reason: { kind: "NullEntryValue" } }),
  "merkle verify: a leaf of weight 2^24 + 1, refused before it is hashed": merkleRefused({ kind: "TooLarge", limit: WEIGHT_CAP }),
  "merkle verify: a leaf of saturated weight": merkleRefused({ kind: "TooLarge", limit: WEIGHT_CAP }),
  "merkle verify: a leaf over the cap with a 31-byte root: the head is checked first": merkleWidth({ kind: "Root" }, 31),
  "merkle verify: a leaf over the cap with a 33-byte root: the head is checked first": merkleWidth({ kind: "Root" }, 33),
  "trie verify: a value of weight 2^24 + 1, refused before it is hashed": trieRefused({ kind: "TooLarge", limit: WEIGHT_CAP }),
  "trie verify: precedence: a claim over the cap with a 31-byte root: the root first": trieRootWidth(31),
  "trie verify: a 31-byte root, with no claim to refuse first": trieRootWidth(31),
  "trie verify: precedence: a claim over the cap with a 33-byte root: the root first": trieRootWidth(33),
  "trie verify: a 33-byte root, with no claim to refuse first": trieRootWidth(33),
  "trie verify: precedence: a two-byte key in a fixed(1) trie, with a 31-byte root: the root first": trieRootWidth(31),
  "trie verify: precedence: a two-byte key in a fixed(1) trie, and a claim over the cap: the key first": trieRefused({ kind: "InvalidKey", reason: { kind: "FixedLength", bytes: 1, actual: 2 } }),
  "trie verify: precedence: a saturated weight, against a 31-byte root: the root first": trieRootWidth(31),
  "trie prefix verify: values of 2^23 and 2^23 + 1, each under the cap, together over it": trieRefused({ kind: "TooLarge", limit: WEIGHT_CAP }),
  "trie prefix verify: precedence: values together over the cap, against a 31-byte root: the root first": trieRootWidth(31),
  "trie prefix verify: precedence: an entry with a null value, against a 33-byte root: the root first": trieRootWidth(33),
  "commit: a batch whose delta would weigh 2^24 + 1, refused before anything is written": vtRefused({ kind: "TooLarge", subject: { kind: "Delta" }, limit: WEIGHT_CAP }),
};

/**
 * The rows whose refusal holds a decode cause with a path: compared by the cause's reason and the outer kinds. The
 * decode path is pinned after DecodeFailure's path is typed (its segments are previews until then, so an index and a
 * key alike are a `Key`).
 */
const DECODE_PATH_PENDING: ReadonlySet<string> = new Set([
  "proof precedence: head version 2^63, and a top that is not an array: the shape first",
  "delta precedence: head version 2^63, and upserts that are not an array: the shape first",
  "chunk precedence: a history version 2^63 with a state root that is not bytes: the shape first",
  "poseidon: precedence: a sibling not below r, and position 4 of depth 2: the siblings first",
]);

type DecodeRefusal = models.codecErrors.DecodeRefusal;

/** A decode cause with its path and depth dropped; any other cause as it is. */
const pathless = (cause: DecodeRefusal): unknown => (cause.kind === "Decode" ? { kind: "Decode", reason: cause.reason } : cause);

/** The decode cause a refusal holds with a path, if any, by each family's structure. */
function decodeCause(r: Refused): DecodeRefusal | undefined {
  const e = r.error;
  if (r.family === "versionedTrie" && e.kind === "Malformed" && e.reason.kind === "Value") return e.reason.cause;
  const inner = r.family === "versionedTrie" ? (e.kind === "Trie" ? e.error : undefined) : e;
  return inner?.kind === "Encoding" && inner.reason.kind === "Value" ? inner.reason.cause : undefined;
}

/** `r` with its decode cause's path dropped: the outer kinds and fields, and the cause's reason. */
function withoutDecodePath(r: Ran): unknown {
  if (r.kind !== "refused") return r;
  const cause = decodeCause(r);
  if (cause === undefined) return r;
  const e = r.error;
  const value = { kind: "Value", cause: pathless(cause) };
  if (r.family === "versionedTrie" && e.kind === "Trie") return { kind: r.kind, family: r.family, error: { kind: "Trie", error: { kind: "Encoding", reason: value } } };
  return { kind: r.kind, family: r.family, error: { kind: e.kind, reason: value } };
}

describe("refusals_v1.json", { timeout: 120_000 }, () => {
  it("has a case for every check", () => {
    expect(vectors.cases.length, "the corpus's cases").toBe(80);
    expect(new Set(vectors.cases.map((c) => c.check)).size).toBe(15);
  });

  it("pins exactly the corpus's refusal rows, whole", () => {
    const refusals = vectors.cases.filter((c) => c.outcome !== "accepted").map((c) => c.name);
    expect(Object.keys(EXPECTED).sort(), "the rows pinned").toEqual([...refusals].sort());
    const withPath = Object.entries(EXPECTED).flatMap(([name, r]) => {
      const cause = decodeCause(r);
      return cause?.kind === "Decode" && cause.path.length > 0 ? [name] : [];
    });
    expect(withPath.sort(), "the rows compared by their decode reason").toEqual([...DECODE_PATH_PENDING].sort());
  });

  for (const c of vectors.cases) {
    it(c.name, () => {
      const start = performance.now();
      const got = run(c);
      expect(outcomeOf(got), "the vector's outcome").toEqual(c.outcome);
      if (c.outcome !== "accepted") {
        const want = EXPECTED[c.name];
        if (DECODE_PATH_PENDING.has(c.name)) expect(withoutDecodePath(got), "the refusal, but its decode path").toEqual(withoutDecodePath(want ?? ACCEPTED));
        else expect(got, "the refusal").toEqual(want);
      }
      expect(performance.now() - start, "bounded work").toBeLessThan(20_000);
    });
  }

  // the boundary refuses nothing past a bound: a root longer than the digest is refused where a shorter wrong-sized one
  // is (first, before the proof is decoded), so each precedence a short root pins holds for a long one too, even one
  // too long to copy
  it("each precedence pinned with a 31-byte root holds with a 33-byte root and with a 64 MiB shared one, uncopied", () => {
    const pinned = vectors.cases.filter((c) => c.name.includes("31-byte root"));
    expect(new Set(pinned.map((c) => c.check)), "the checks pinning it").toEqual(new Set(["merkle-inclusion", "trie-lookup", "trie-verify", "trie-prefix-verify", "merkle-verify", "vt-state"]));
    expect(pinned.length, "the cases pinning it").toBe(9);
    const huge = new Uint8Array(new SharedArrayBuffer(64 << 20));
    for (const c of pinned) {
      const long = Uint8Array.from([...bytes(c.root ?? ""), 0, 0]);
      expect(outcomeOf(run(c, long)), `${c.name}, 33 bytes`).toEqual(c.outcome);
      const before = process.memoryUsage().arrayBuffers;
      expect(outcomeOf(run(c, huge)), `${c.name}, 64 MiB`).toEqual(c.outcome);
      expect(process.memoryUsage().arrayBuffers - before, `${c.name}: the 64 MiB root was not copied`).toBeLessThan(1 << 20);
    }
  });
});

/**
 * The gate of conformance.md section 6, total over each family's generated kinds: a `Record` keyed by the kind union,
 * so a kind added to the schema does not compile until it is listed, as pinned by a row or exempt (a kind no input
 * reaches through an SDK's verifier). The rows are refusals_v1.json's (each of its check's family), the `malformed`
 * rows of merkle_v1.json and trie_v1.json, a versioned trie's `Trie` cause, and versioned_trie_v1.json's version errors.
 */
describe("every kind of the proof families has a row, or is exempt", () => {
  type Pin = "row" | "exempt";
  const vtKinds: Readonly<Record<versioned.VersionedTrieError["kind"], Pin>> = {
    Key: "row",
    InvalidVersion: "row",
    Empty: "exempt",
    VersionNotIncreasing: "row",
    VersionConflict: "exempt",
    CommitRewrite: "exempt",
    NotRetained: "exempt",
    UnknownVersion: "row",
    RootMismatch: "row",
    NotCovered: "row",
    Malformed: "row",
    TooLarge: "row",
    TooDeep: "row",
    Store: "exempt",
    Trie: "row",
  };
  const merkleKinds: Readonly<Record<merkle.MerkleError["kind"], Pin>> = {
    IndexOutOfRange: "row",
    InvalidSizes: "row",
    InvalidProof: "row",
    RootMismatch: "row",
    Encoding: "row",
    TooLarge: "row",
  };
  const trieKinds: Readonly<Record<trie.TrieError["kind"], Pin>> = {
    InvalidKey: "row",
    MissingNode: "exempt",
    InvalidNode: "exempt",
    InvalidProof: "row",
    RootMismatch: "row",
    Encoding: "row",
    NotCovered: "row",
    TooLarge: "row",
  };
  const poseidonKinds: Readonly<Record<poseidon.PoseidonMerkleError["kind"], Pin>> = {
    Position: "row",
    Depth: "exempt",
    OccupiedPosition: "exempt",
    // only verifying reaches it, which no refusals_v1.json row does: jlvm_v1.json's pmt_verify rows pin it
    DepthMismatch: "exempt",
    Encoding: "row",
  };
  const merkleRows = loadVectors("merkle_v1.json", models.merkleVectors.MerkleVectors).malformed.map((r) => r.error);
  const trieRows = loadVectors("trie_v1.json", models.trieVectors.TrieVectors).malformed.map((r) => r.error);
  const versionRows = loadVectors("versioned_trie_v1.json", models.versionedTrieVectors.VersionedTrieVectors).versionErrors.map((r) => r.outcome.kind);
  const outcomes = vectors.cases.map((c) => [c.check, c.outcome] as const);
  const family = (check: string): string => (check.startsWith("vt-") ? "versionedTrie" : check.startsWith("merkle-") ? "merkle" : check.startsWith("trie-") ? "trie" : "poseidonMerkle");

  it("every row is of its check's family", () => {
    for (const [check, o] of outcomes) if (o !== "accepted") expect(Object.keys(o), check).toContain(family(check));
  });

  const refused = outcomes.flatMap(([, o]) => (o === "accepted" ? [] : [o]));
  const vtRows = new Set<string>([...refused.flatMap((o) => ("versionedTrie" in o ? [o.versionedTrie] : [])), ...versionRows]);
  const merklePinned = new Set<string>([...refused.flatMap((o) => ("merkle" in o ? [o.merkle] : [])), ...merkleRows]);
  const triePinned = new Set<string>([
    ...refused.flatMap((o) => ("trie" in o ? [o.trie] : [])),
    ...refused.flatMap((o) => ("versionedTrie" in o && o.cause !== undefined && "trie" in o.cause ? [o.cause.trie] : [])),
    ...trieRows,
  ]);
  const poseidonPinned = new Set<string>(refused.flatMap((o) => ("poseidonMerkle" in o ? [o.poseidonMerkle] : [])));
  const families: readonly (readonly [string, Readonly<Record<string, Pin>>, Set<string>])[] = [
    ["versioned trie", vtKinds, vtRows],
    ["merkle", merkleKinds, merklePinned],
    ["trie", trieKinds, triePinned],
    ["poseidon", poseidonKinds, poseidonPinned],
  ];
  for (const [name, kinds, rows] of families) {
    it(`${name}: a row exactly for each kind not exempt`, () => {
      expect(Object.entries(kinds).filter(([k, pin]) => (pin === "row") !== rows.has(k))).toEqual([]);
      expect([...rows].filter((k) => !(k in kinds))).toEqual([]);
    });
  }
});
