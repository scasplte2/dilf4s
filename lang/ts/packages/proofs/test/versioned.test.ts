import { describe, expect, it, vi } from "vitest";

import { cbor, describeSchemaReason, models, Value, type TypeMismatch } from "@kd5ujc/dilf4s-core";

import { trie, versioned } from "../src/index.js";
import { VERSIONED } from "../src/versioned-internal.js";
import { argMismatch, bytes, bytesValue, expectErr, expectOk, int, loadVectors, valueOf, hexOf, snapshotBudget } from "./vectors.js";

const vectors = loadVectors("versioned_trie_v1.json", models.versionedTrieVectors.VersionedTrieVectors);
const versionKey = expectOk(versioned.VersionKey.unsignedLong(Number(vectors.width)), "version key");
const vt = expectOk(versioned.VersionedTrie.of("SHA-256", versionKey), "profile");
const root = bytes(vectors.root);
const key = (s: string): versioned.StateKey => expectOk(versioned.StateKey.parse(s), `state key ${s}`);
const ns = (s: string): versioned.StateNamespace => expectOk(versioned.StateNamespace.parse(s), `namespace ${s}`);
const proofOf = (hex: string): versioned.VersionedTrieProof<bigint> => expectOk(vt.decodeProof(valueOf(hex)), "proof decodes");
const finalHead = expectOk(vt.decodeHead(valueOf(vectors.head.cbor)), "head decodes");

const entriesHex = (es: readonly versioned.StateEntry[]): unknown => es.map(([k, h]) => [k.value, hexOf(h)]);

/** A state-key outcome as the vectors record it: "accepted", or the kind and its normative segment. */
function keyOutcome(r: { readonly ok: true } | { readonly ok: false; readonly error: versioned.StateKeyError | TypeMismatch }): models.versionedTrieVectors.VtStateKeyOutcome {
  if (r.ok) return "accepted";
  const e = r.error;
  // a vector's key is text, so its parse is never a TypeMismatch: one fails the case, its reason shown
  if (e.kind === "TypeMismatch") return expect.unreachable(`a TypeMismatch: ${describeSchemaReason(e.reason)}`);
  return e.kind === "InvalidSegment" || e.kind === "SegmentTooLong" ? { kind: e.kind, segment: BigInt(e.segment) } : { kind: e.kind };
}

describe("versioned_trie_v1.json", () => {
  it("the empty state root", () => {
    expect(hexOf(vt.hashing.empty)).toBe(vectors.emptyStateRoot);
  });

  it("the head KAT: the head's wire form and its top-trie root", () => {
    const h = vectors.head;
    expect(finalHead.version).toBe(h.version);
    expect(hexOf(expectOk(versionKey.encode(h.version), "vkey"))).toBe(h.vkey);
    expect([hexOf(finalHead.stateRoot), hexOf(finalHead.historyRoot)]).toEqual([h.stateRoot, h.historyRoot]);
    expect(hexOf(expectOk(cbor.encode(expectOk(vt.encodeHead(finalHead), "encodes")), "encodes"))).toBe(h.cbor);
    expect(hexOf(expectOk(vt.root(finalHead), "root"))).toBe(h.root);
    expect(h.root).toBe(vectors.root);
  });

  it("every commit's delta replays through a replica to its roots", () => {
    let replica = expectOk(versioned.Replica.empty(vt), "Replica.empty");
    for (const c of vectors.commits) {
      const delta = expectOk(vt.decodeDelta(valueOf(c.delta)), `delta ${c.version.toString()}`);
      expect(delta.upserts.map(([k, v]) => [k.value, hexOf(expectOk(cbor.encode(v), "encodes"))])).toEqual(c.upserts.map((u) => [u.key, u.value]));
      expect(delta.removes.map((k) => k.value)).toEqual(c.removes);
      replica = expectOk(replica.applyDelta(delta), `applies ${c.version.toString()}`);
      expect(replica.head?.version).toBe(c.version);
      expect(hexOf(replica.head?.stateRoot ?? new Uint8Array(0))).toBe(c.stateRoot);
      expect(hexOf(replica.head?.historyRoot ?? new Uint8Array(0))).toBe(c.historyRoot);
      expect(hexOf(expectOk(replica.root(), "root") ?? new Uint8Array(0))).toBe(c.root);
    }
    expect(hexOf(expectOk(replica.root(), "root") ?? new Uint8Array(0))).toBe(vectors.root);
  });

  it("the snapshot restores, chunk by chunk, to the root", () => {
    const chunks = vectors.snapshot.chunks.map(bytes);
    for (const c of chunks) {
      const decoded = expectOk(vt.decodeChunk(c), "chunk decodes");
      if (decoded.kind !== "head") expect(decoded.kind === "state" ? decoded.entries.length : decoded.versions.length).toBeLessThanOrEqual(Number(vectors.snapshot.chunkEntries));
    }
    const replica = expectOk(versioned.Replica.restore(vt, finalHead, chunks, snapshotBudget), "restores");
    expect(hexOf(expectOk(replica.root(), "root") ?? new Uint8Array(0))).toBe(vectors.root);
    expect(replica.history().map(([v]) => v)).toEqual(vectors.commits.map((c) => c.version));
    expect(expectOk(replica.get(key("oracle/a/b")), "get")).toEqual(expectOk(Value.text("a"), "text"));
  });

  it.each(vectors.stateKeys.map((c) => [JSON.stringify(c.key).slice(0, 40), c] as const))("state key %s", (_, c) => {
    expect(keyOutcome(versioned.StateKey.parse(c.key)), "the grammar with its limits").toEqual(c.outcome);
    // the schema pattern's typed encoder: accepted, or its whole refusal as the row holds it (decoded through the
    // generated codec of codec-errors.cddl), compared with this SDK's own
    const encoded = models.versionedTrie.StateKey.encode(c.key);
    expect(encoded.ok ? "accepted" : { error: encoded.error }, "the schema pattern's encoder").toStrictEqual(c.schema);
    // its decoder refuses the same texts
    const text = Value.text(c.key);
    if (text.ok) expect(models.versionedTrie.StateKey.decode(text.value).ok, "the schema pattern's decoder").toBe(c.schema === "accepted");
  });

  it.each(vectors.stateKeyBytes.map((c) => [c.bytes.slice(0, 40), c] as const))("state key bytes %s", (_, c) => {
    expect(keyOutcome(versioned.StateKey.fromBytes(bytes(c.bytes)))).toEqual(c.outcome);
  });

  it.each(vectors.namespaces.map((c) => [JSON.stringify(c.namespace).slice(0, 40), c] as const))("namespace %s", (_, c) => {
    expect(keyOutcome(versioned.StateNamespace.parse(c.namespace))).toEqual(c.outcome);
  });

  it("coverage (conformance.md section 6): every StateKeyError kind has a row", () => {
    // a Record over the SDK's kinds: a kind added to StateKeyError does not compile until it is listed here
    const coverage: Record<versioned.StateKeyError["kind"], models.versionedTrieVectors.StateKeyErrorKind> = {
      Empty: "Empty",
      TooLong: "TooLong",
      NotUtf8: "NotUtf8",
      TooManySegments: "TooManySegments",
      InvalidSegment: "InvalidSegment",
      SegmentTooLong: "SegmentTooLong",
      NamespaceFull: "NamespaceFull",
    };
    // and every kind the schema names is one of the SDK's
    const toSdk = (k: models.versionedTrieVectors.StateKeyErrorKind): versioned.StateKeyError["kind"] => k;
    expect(toSdk("NamespaceFull")).toBe("NamespaceFull");
    const outcomes = [...vectors.stateKeys, ...vectors.stateKeyBytes, ...vectors.namespaces].map((c) => c.outcome);
    const pinned = new Set<string>(outcomes.flatMap((o) => (o === "accepted" ? [] : [o.kind])));
    expect(Object.values(coverage).filter((k) => !pinned.has(k))).toEqual([]);
  });

  describe.each(vectors.proofs.map((p) => [p.name, p] as const))("proof %s", (_, p) => {
    const proof = proofOf(p.cbor);
    const at = p.at;

    it("the head binds to the root", () => {
      expect(expectOk(vt.sameHead(proof.head, finalHead), "compares")).toBe(true);
    });

    switch (p.kind) {
      case "state":
      case "historical":
        it("answers its claims and listings", () => {
          const state = expectOk(p.kind === "state" ? vt.verifyState(root, proof) : vt.verifyHistoricalKey(root, proof, at ?? -1n), "verifies");
          for (const c of p.claims ?? []) {
            const claimed = c.value === undefined ? null : valueOf(c.value);
            expect(expectOk(state.holds(key(c.key), claimed), "holds"), c.key).toBe(true);
            const looked = expectOk(state.lookup(key(c.key)), "lookup");
            expect(looked === null ? null : hexOf(looked)).toBe(claimed === null ? null : hexOf(expectOk(vt.valueHash(claimed), "encodes")));
            if (claimed !== null) expect(expectOk(state.holds(key(c.key), int(424242n)), "holds"), "another value").toBe(false);
          }
          for (const l of p.listings ?? []) {
            expect(entriesHex(expectOk(state.namespace(ns(l.namespace)), "listing")), l.namespace).toEqual(l.entries.map((e) => [e.key, hexOf(expectOk(vt.valueHash(valueOf(e.value)), "encodes"))]));
          }
        });
        break;
      case "version":
        it("answers whether the version was committed", () => {
          const r = expectOk(vt.verifyVersion(root, proof, at ?? -1n), "verifies");
          expect(r === null ? undefined : hexOf(r)).toBe(p.answer?.stateRoot);
          expect(expectErr(vt.verifyVersion(root, proof, (at ?? 0n) + 1n), "another version").kind).toBe("Malformed");
        });
        break;
      case "asOf":
        it("answers the latest version at or before its time", () => {
          const r = expectOk(vt.verifyAsOf(root, proof, at ?? -1n), "verifies");
          expect(r === null ? {} : { version: r.version, stateRoot: hexOf(r.stateRoot) }).toEqual(p.answer);
        });
        break;
      case "head":
        it("proves the head invariant", () => {
          const h = expectOk(vt.verifyHead(root, proof), "verifies");
          expect(expectOk(vt.sameHead(h, finalHead), "compares")).toBe(true);
        });
        break;
      case "versions":
        it("lists exactly the committed versions in its range", () => {
          const claimed = (p.versions ?? []).map((v) => [v.version ?? -1n, bytes(v.stateRoot ?? "")] as const);
          expect(expectOk(vt.verifyVersions(root, proof, at ?? -1n, p.until ?? null, claimed), "verifies")).toBe(true);
          expect(expectOk(vt.verifyVersions(root, proof, at ?? -1n, p.until ?? null, claimed.slice(1)), "verdict"), "a version left out").toBe(false);
          const forged = claimed.map(([v, s], i) => [v, i === 0 ? vt.hashing.empty : s] as const);
          expect(expectOk(vt.verifyVersions(root, proof, at ?? -1n, p.until ?? null, forged), "verdict"), "another state root").toBe(false);
        });
        break;
    }

    it("against another root, the binding fails", () => {
      expect(expectErr(vt.verifyHead(vt.hashing.empty, proof), "mismatch")).toMatchObject({ kind: "RootMismatch", component: "root" });
    });
  });

  it("the proof kinds the reference emits are all covered", () => {
    expect(new Set(vectors.proofs.map((p) => p.kind))).toEqual(new Set(["state", "historical", "version", "asOf", "head", "versions"]));
  });
});

describe("versioned trie checks", () => {
  const byName = (name: string): versioned.VersionedTrieProof<bigint> => proofOf(vectors.proofs.find((p) => p.name === name)?.cbor ?? "");

  it("a proof checked as the wrong kind is refused, never answered", () => {
    expect(expectErr(vt.verifyState(root, byName("key-at-version-1")), "historical as current").kind).toBe("Malformed");
    expect(expectErr(vt.verifyHead(root, byName("current-keys")), "no history").kind).toBe("Malformed");
    expect(expectErr(vt.verifyVersion(root, byName("current-keys"), 1n), "no at").kind).toBe("Malformed");
    expect(expectErr(vt.verifyHistoricalKey(root, byName("version-3-never-committed"), 3n), "never committed").kind).toBe("UnknownVersion");
  });

  it("cheap checks first: a trusted root of the wrong width is Malformed, naming it, before the proof is read", () => {
    const short = root.slice(1);
    const width = { kind: "Malformed", reason: "the root is 32 bytes, got 31" };
    expect(expectErr(vt.verifyHead(short, byName("current-keys")), "a 31-byte root, a proof with no history")).toEqual(width);
    expect(expectErr(vt.verifyState(short, byName("key-at-version-1")), "a 31-byte root, a historical proof")).toEqual(width);
    expect(expectErr(vt.verifyVersion(new Uint8Array(33), byName("current-keys"), 1n), "a 33-byte root, a proof with no at")).toEqual({ kind: "Malformed", reason: "the root is 32 bytes, got 33" });
    expect(expectErr(vt.verifyHistoricalKey(short, byName("version-3-never-committed"), 3n), "a 31-byte root, a version never committed")).toEqual(width);
    expect(expectErr(vt.verifyVersions(short, byName("current-keys"), 0n, null, []), "versions: a 31-byte root")).toEqual(width);
    expect(expectErr(vt.verifyAsOf(short, byName("current-keys"), 1n), "as of: a 31-byte root")).toEqual(width);
  });

  it("a head that does not hash to the root, and a top trie of another head", () => {
    const p = byName("head");
    const forgedHead = { ...p.head, stateRoot: vt.hashing.empty };
    expect(expectErr(vt.verifyHead(root, { ...p, head: forgedHead }), "forged head")).toMatchObject({ kind: "RootMismatch", component: "root" });
    const otherRoot = expectOk(vt.root(forgedHead), "root");
    const e = expectErr(vt.verifyHead(otherRoot, { ...p, head: forgedHead }), "top of another head");
    expect(e.kind).toBe("Trie");
  });

  it("a state query the proof does not reach is NotCovered", () => {
    const state = expectOk(vt.verifyState(root, byName("current-keys")), "verifies");
    expect(expectErr(state.range(key("a"), undefined), "not covered").kind).toBe("NotCovered");
  });

  it("as-of answers must not be after the time", () => {
    const p = byName("as-of-299");
    expect(expectErr(vt.verifyAsOf(root, p, 255n), "after").kind).toBe("Malformed");
  });

  it("decoding: malformed shapes, digests and keys", () => {
    expect(expectErr(vt.decodeProof(Value.null), "not a map").kind).toBe("Malformed");
    expect(expectErr(vt.decodeHead(expectOk(models.versionedTrie.VersionedTrieHead.encode({ v: new Uint8Array(7), s: new Uint8Array(32), h: new Uint8Array(32) }), "head")), "short vkey").kind).toBe("InvalidVersion");
    expect(expectErr(vt.decodeHead(expectOk(models.versionedTrie.VersionedTrieHead.encode({ v: new Uint8Array(8), s: new Uint8Array(31), h: new Uint8Array(32) }), "head")), "short root").kind).toBe("Malformed");
    expect(expectErr(vt.decodeHead(expectOk(models.versionedTrie.VersionedTrieHead.encode({ v: Uint8Array.of(0x80, 0, 0, 0, 0, 0, 0, 0), s: new Uint8Array(32), h: new Uint8Array(32) }), "head")), "2^63").kind).toBe("InvalidVersion");
    const delta = models.versionedTrie.VersionedTrieDelta.encode({ head: { v: new Uint8Array(8), s: new Uint8Array(32), h: new Uint8Array(32) }, upserts: [], removes: ["a".repeat(65)] });
    expect(expectErr(vt.decodeDelta(expectOk(delta, "delta")), "long segment").kind).toBe("Key");
    expect(expectErr(vt.decodeChunk(new Uint8Array(versioned.MAX_CHUNK_BYTES + 1)), "too large").kind).toBe("TooLarge");
    expect(expectErr(vt.decodeChunk(Uint8Array.of(0xff)), "not CBOR").kind).toBe("Malformed");
  });

  it("state keys and namespaces", () => {
    expect(expectErr(versioned.StateKey.parse("a/"), "trailing slash")).toMatchObject({ kind: "InvalidSegment", segment: 1 });
    expect(expectErr(versioned.StateKey.fromBytes(Uint8Array.of(0xc3, 0xa9)), "not ASCII")).toMatchObject({ kind: "InvalidSegment", segment: 0 });
    expect(expectErr(versioned.StateKey.fromBytes(Uint8Array.of(0xed, 0xa0, 0x80)), "a surrogate")).toEqual({ kind: "NotUtf8" });
    // versioned-trie.md section 2: an unpaired surrogate counts 3 UTF-8 bytes (no vector holds one: Rust's text cannot)
    expect(expectErr(versioned.StateKey.parse("\ud800".repeat(86)), "258 bytes")).toEqual({ kind: "TooLong", limit: 256 });
    expect(expectErr(versioned.StateKey.parse("\ud800".repeat(85)), "255 bytes")).toMatchObject({ kind: "InvalidSegment", segment: 0 });
    expect(expectErr(versioned.StateKey.parse("a".repeat(254) + "\ud800"), "257 bytes in 255 units")).toEqual({ kind: "TooLong", limit: 256 });
    expect(expectErr(versioned.StateKey.parse("a".repeat(253) + "\u{1f600}"), "257 bytes")).toEqual({ kind: "TooLong", limit: 256 });
    expect(expectErr(versioned.StateKey.parse("a".repeat(252) + "\u{1f600}"), "256 bytes")).toMatchObject({ kind: "InvalidSegment", segment: 0 });
    expect(versioned.StateNamespace.parse(Array.from({ length: 16 }, () => "a").join("/")).ok).toBe(false);
    expect(versioned.StateNamespace.parse(Array.from({ length: 15 }, () => "a").join("/")).ok).toBe(true);
    expect(versioned.StateNamespace.parse("x".repeat(64) + "/" + "x".repeat(64) + "/" + "x".repeat(64) + "/" + "x".repeat(61)).ok).toBe(false);
    expect(expectOk(ns("fiber").contains(key("fiber/1")), "contains")).toBe(true);
    expect(expectOk(ns("fiber").contains(key("fiberx/1")), "contains")).toBe(false);
  });

  // conformance.md section 8: a 1 MiB key or trie key is refused by its length, as a preview or a size
  it("a huge state key is refused with a bounded error", () => {
    const huge = 1 << 20;
    const text = expectErr(versioned.StateKey.parse("a/".repeat(huge / 2)), "a long key");
    const fromBytes = expectErr(versioned.StateKey.fromBytes(new Uint8Array(huge).fill(0xff)), "long bytes");
    const namespace = expectErr(versioned.StateNamespace.parse("x".repeat(huge)), "a long namespace");
    for (const e of [text, fromBytes, namespace]) {
      const rendered = JSON.stringify(e);
      expect(rendered.length, "the refusal renders boundedly").toBeLessThanOrEqual(512);
    }
    expect(text).toEqual({ kind: "TooLong", limit: 256 });
    expect(namespace).toEqual({ kind: "TooLong", limit: 256 });
    // refused by its length alone: nothing reads the text (a preview would read every code point)
    const reads = vi.spyOn(String.prototype, "codePointAt");
    versioned.StateKey.parse("q".repeat(huge));
    expect(reads.mock.calls.length, "code points read").toBe(0);
    reads.mockRestore();
    expect(fromBytes).toEqual({ kind: "TooLong", limit: 256 });
    const segments = expectErr(versioned.StateKey.parse("a/".repeat(100) + "a"), "too many segments");
    expect(segments.kind === "TooManySegments" ? Array.from(segments.key.head).length : -1, "a preview of at most 32 code points").toBe(32);
    expect(key("a".repeat(64)).preview().head).toBe("a".repeat(32));
  });

  it("version keys", () => {
    expect(hexOf(expectOk(versioned.VersionKey.long.encode(300n), "encodes"))).toBe("000000000000012c");
    expect(expectErr(versioned.VersionKey.long.encode(2n ** 63n), "too big").kind).toBe("InvalidVersion");
    expect(expectErr(versioned.VersionKey.long.encode(-1n), "negative").kind).toBe("InvalidVersion");
    const w2 = expectOk(versioned.VersionKey.unsignedLong(2), "width 2");
    expect(hexOf(expectOk(w2.encode(65535n), "encodes"))).toBe("ffff");
    expect(expectErr(w2.encode(65536n), "too big").kind).toBe("InvalidVersion");
    expect(expectErr(versioned.VersionKey.long.decode(bytes("8000000000000000")), "top bit set").kind).toBe("InvalidVersion");
    expect(expectOk(versioned.VersionKey.long.decode(bytes("7fffffffffffffff")), "decodes")).toBe(2n ** 63n - 1n);
    expect(versioned.VersionKey.unsignedLong(0).ok).toBe(false);
    expect(versioned.VersionKey.unsignedLong(9).ok).toBe(false);
  });
});

describe("snapshots and replicas", () => {
  const chunks = vectors.snapshot.chunks.map(bytes);
  const feedAll = (cs: readonly Uint8Array[]): versioned.VersionedRefusal | undefined => {
    let reader = expectOk(versioned.SnapshotReader.start(vt, finalHead, snapshotBudget), "SnapshotReader.start");
    for (const c of cs) {
      const r = reader.feedBytes(c);
      if (!r.ok) return r.error;
      reader = r.value;
    }
    const f = reader.finish();
    return f.ok ? undefined : f.error;
  };
  const reason = (e: versioned.VersionedRefusal | undefined): string => (e?.kind === "Malformed" ? e.reason : JSON.stringify(e?.kind));

  it("the reader refuses reordered, truncated, foreign and doubled snapshots at the first bad chunk", () => {
    expect(feedAll(chunks)).toBeUndefined();
    const [head, ...rest] = chunks;
    if (head === undefined) throw new Error("a head chunk");
    expect(reason(feedAll(rest))).toMatch(/starts with its head/);
    expect(reason(feedAll([head, head]))).toMatch(/one head/);
    expect(reason(feedAll(chunks.slice(0, -1)))).toMatch(/ends before the head version/);
    expect(reason(feedAll([head, ...[...rest].reverse()]))).toMatch(/precede|does not follow|after|nothing follows/);
    expect(reason(feedAll([...chunks, chunks[chunks.length - 1] ?? head]))).toMatch(/nothing follows/);
    const stateChunks = rest.filter((c) => expectOk(vt.decodeChunk(c), "decodes").kind === "state");
    if (stateChunks.length > 1) expect(reason(feedAll([head, stateChunks[1] ?? head, stateChunks[0] ?? head]))).toMatch(/does not follow/);
    const other = { ...finalHead, stateRoot: vt.hashing.empty };
    const foreign = expectOk(versioned.SnapshotReader.start(vt, other, snapshotBudget), "SnapshotReader.start").feedBytes(head);
    expect(reason(foreign.ok ? undefined : foreign.error)).toMatch(/not the trusted head/);
  });

  it("each feed appends one node to the list its reader held and shares it, so n chunks cost O(n)", () => {
    const n = 3000;
    const keyAt = (i: number): versioned.StateKey => key(`k${i.toString().padStart(5, "0")}`);
    const stateRootOf = (es: readonly (readonly [versioned.StateKey, Value])[]): Uint8Array =>
      expectOk(trie.trieRoot(vt.hashing, vt.stateMode, es.map(([k, v]) => [k.bytes(), expectOk(vt.valueHash(v), "value hash")] as const)), "state root");
    const fedEntries = Array.from({ length: n }, (_, i) => [keyAt(i), int(BigInt(i))] as const);
    // a head committing to exactly the entries fed, so that finish rebuilds both roots
    const version = 1n;
    const stateRoot = stateRootOf(fedEntries);
    const historyRoot = expectOk(
      trie.trieRoot(vt.hashing, vt.historyMode, [[expectOk(versionKey.encode(version), "version key"), expectOk(vt.bytesHash(stateRoot), "root hash")] as const]),
      "history root",
    );
    const head = { version, stateRoot, historyRoot };
    const started = expectOk(versioned.SnapshotReader.start(vt, head, snapshotBudget), "start");
    const readers = [started, expectOk(started.feed({ kind: "head", head }), "head")];
    for (const [i, entry] of fedEntries.entries()) {
      const last = readers[readers.length - 1] ?? started;
      readers.push(expectOk(last.feed({ kind: "state", entries: [entry] }), `state chunk ${i.toString()}`));
    }
    const fed = readers[readers.length - 1] ?? started;
    const done = expectOk(fed.feed({ kind: "history", versions: [[version, stateRoot]] }), "history");
    readers.push(done);
    const copied = readers.slice(1).flatMap((r, i) => (VERSIONED.readerShares(r, readers[i] ?? started) ? [] : [i]));
    expect(copied, "feeds whose reader does not share the list of the reader it was fed from").toEqual([]);
    const [, headRead, oneChunk] = readers;
    if (headRead === undefined || oneChunk === undefined) throw new Error("readers after the head and one chunk");
    expect(VERSIONED.readerShares(fed, headRead), "a reader many chunks on is not one append away").toBe(false);
    const replica = expectOk(done.finish(), "finish");
    expect(replica.entries().map(([k, v]) => [hexOf(k.bytes()), v]), "the entries in the order they were fed").toEqual(
      fedEntries.map(([k, v]) => [hexOf(k.bytes()), v]),
    );
    expect(replica.history()).toEqual([[version, stateRoot]]);
    // an earlier reader fed again keeps its own list: the branch holds its two entries alone, and the readers fed from
    // the earlier one are unchanged
    const branchEntries = [fedEntries[0] ?? [keyAt(0), int(0n)], [keyAt(n), int(-1n)] as const] as const;
    const branch = expectOk(expectOk(oneChunk.feed({ kind: "state", entries: [branchEntries[1]] }), "branch").feed({ kind: "history", versions: [[version, stateRoot]] }), "branch history");
    expect(expectErr(branch.finish(), "branch finish")).toEqual({ kind: "RootMismatch", component: "state", expected: hexOf(stateRoot), computed: hexOf(stateRootOf(branchEntries)) });
    expect(expectOk(done.finish(), "finish again").entries().length, "the reader fed n chunks is unchanged by the branch").toBe(n);
  });

  it("restoring checks the roots against the trusted head", () => {
    const snapshot = { head: finalHead, entries: [] as const, history: [[finalHead.version, finalHead.stateRoot] as const] };
    expect(expectErr(versioned.Replica.fromSnapshot(vt, finalHead, snapshot, snapshotBudget), "dropped entries")).toMatchObject({ kind: "RootMismatch", component: "state" });
  });

  it("a replica owns its roots: mutating what goes in or comes out leaves it intact", () => {
    const [d1, d2] = vectors.commits.map((c) => expectOk(vt.decodeDelta(valueOf(c.delta)), "delta"));
    if (d1 === undefined || d2 === undefined) throw new Error("two deltas");
    const one = expectOk(expectOk(versioned.Replica.empty(vt), "empty").applyDelta(d1), "first");
    const root = expectOk(one.root(), "root");
    // the caller's delta head, the head getter and the history listing are all the caller's to scribble on
    d1.head.stateRoot.fill(0);
    d1.head.historyRoot.fill(0);
    one.head?.stateRoot.fill(0);
    for (const [, stateRoot] of one.history()) stateRoot.fill(0);
    expect(expectOk(one.root(), "root after")).toEqual(root);
    expectOk(one.applyDelta(d2), "the next delta still applies");

    const restored = expectOk(versioned.Replica.restore(vt, finalHead, vectors.snapshot.chunks.map(bytes), snapshotBudget), "restores");
    for (const [, stateRoot] of restored.history()) stateRoot.fill(0);
    expect(restored.history().every(([, r]) => r.some((b) => b !== 0))).toBe(true);
  });

  it("a replica refuses deltas that do not chain, go backwards, or claim another state", () => {
    const deltas = vectors.commits.map((c) => expectOk(vt.decodeDelta(valueOf(c.delta)), "delta"));
    const [d1, d2] = deltas;
    if (d1 === undefined || d2 === undefined) throw new Error("two deltas");
    const empty = expectOk(versioned.Replica.empty(vt), "Replica.empty");
    expect(expectErr(empty.applyDelta(d2), "gap")).toMatchObject({ kind: "RootMismatch", component: "parent" });
    const one = expectOk(empty.applyDelta(d1), "first");
    expect(expectErr(one.applyDelta(d1), "replay")).toMatchObject({ kind: "RootMismatch", component: "parent" });
    expect(expectErr(one.applyDelta({ ...d2, head: { ...d2.head, version: 1n } }), "not increasing").kind).toBe("VersionNotIncreasing");
    expect(expectErr(one.applyDelta({ ...d2, upserts: d2.upserts.slice(1) }), "dropped write")).toMatchObject({ kind: "RootMismatch", component: "state" });
    expect(expectErr(one.applyDelta({ ...d2, head: { ...d2.head, historyRoot: vt.hashing.empty } }), "forged history")).toMatchObject({ kind: "RootMismatch", component: "history" });
    const k = key("fiber/1");
    expect(expectErr(one.applyDelta({ ...d2, upserts: [[k, int(1n)]], removes: [k] }), "both").kind).toBe("Malformed");
    expect(expectErr(one.applyDelta({ ...d2, upserts: [[k, int(1n)], [k, int(2n)]] }), "twice").kind).toBe("Malformed");
    expect(expectErr(one.applyDelta({ ...d2, upserts: [[k, Value.null]] }), "null").kind).toBe("Malformed");
    let deep: Value = int(0n);
    for (let i = 0; i < 254; i++) deep = expectOk(Value.array([deep]), "array");
    expect(expectErr(one.applyDelta({ ...d2, upserts: [[k, deep]] }), "too deep").kind).toBe("TooDeep");
    const big = bytesValue(new Uint8Array(versioned.MAX_VALUE_BYTES));
    expect(expectErr(one.applyDelta({ ...d2, upserts: [[k, big]] }), "too large").kind).toBe("TooLarge");
  });
});

describe("versioned_trie_v1.json version keys", () => {
  it("the default key is int_to_bytes [v, 8], and stops at 2^63 - 1 both ways", () => {
    const k = versioned.VersionKey.long;
    const kind = (c: (typeof vectors.versionKeys)[number]): string => (c.outcome === "accepted" ? "accepted" : c.outcome.kind);
    expect(vectors.versionKeys.some((c) => kind(c) === "InvalidVersion")).toBe(true);
    expect(vectors.versionKeys.some((c) => kind(c) === "accepted")).toBe(true);
    for (const c of vectors.versionKeys) {
      const encoded = k.encode(c.version);
      const decoded = k.decode(bytes(c.key));
      const accepted = kind(c) === "accepted";
      expect(c.key, `version ${c.version.toString()}`).toBe(c.version.toString(16).padStart(16, "0"));
      expect(encoded.ok ? hexOf(encoded.value) : encoded.error.kind, `encode ${c.version.toString()}`).toBe(accepted ? c.key : kind(c));
      expect(decoded.ok ? decoded.value : decoded.error.kind, `decode ${c.key}`).toBe(accepted ? c.version : kind(c));
    }
  });
});

describe("refusals name a number by its size", () => {
  it("a version of any size", () => {
    expect(expectErr(versioned.VersionKey.long.encode(1n << 1_000_000n), "refused")).toMatchObject({ reason: "version of 1000001 bits is outside 0..9223372036854775807" });
  });
});

/** A `versionErrors` case under `key`: the refusal its check gives, or "accepted". */
function versionError<V>(key: versioned.VersionKey<V>, c: models.versionedTrieVectors.VtVersionErrorCase): versioned.VersionedRefusal | "accepted" {
  const p = expectOk(versioned.VersionedTrie.of("SHA-256", key), "profile");
  if (c.check === "replica") {
    let replica = expectOk(versioned.Replica.empty(p), "Replica.empty");
    for (const d of c.deltas ?? []) {
      const delta = p.decodeDelta(valueOf(d));
      if (!delta.ok) return delta.error;
      const next = replica.applyDelta(delta.value);
      if (!next.ok) return next.error;
      replica = next.value;
    }
    return "accepted";
  }
  const proof = expectOk(p.decodeProof(valueOf(c.proof ?? "")), "proof");
  const at = expectOk(key.decode(bytes(c.at ?? "")), "at");
  const s = p.verifyHistoricalKey(bytes(c.root ?? ""), proof, at);
  return s.ok ? "accepted" : s.error;
}

describe("versioned_trie_v1.json versionErrors: a refusal names versions by their full keys", () => {
  const rows = vectors.versionErrors;

  it("covers the default width, a wide one and the widest", () => {
    expect([...new Set(rows.map((c) => c.width))]).toEqual([8n, 32n, 1024n]);
  });

  for (const c of rows) {
    it(c.name, () => {
      const w = Number(c.width);
      const e = w === 8 ? versionError(versioned.VersionKey.long, c) : versionError(expectOk(versioned.VersionKey.bytes(w), "bytes key"), c);
      const got =
        e === "accepted" || e.kind === "TypeMismatch"
          ? e
          : e.kind === "VersionNotIncreasing"
            ? { kind: e.kind, head: e.head, next: e.next }
            : e.kind === "UnknownVersion"
              ? { kind: e.kind, version: e.version }
              : e;
      expect(got).toEqual(c.outcome);
      const keys: readonly string[] = "version" in c.outcome ? [c.outcome.version] : [c.outcome.head, c.outcome.next];
      expect(keys.every((k) => k.length === 2 * w && /^([0-9a-f]{2})*$/.test(k))).toBe(true);
    });
  }

  it("a caller's version key wider than the history trie keys is a TypeMismatch; up to 1024 bytes it is accepted", () => {
    const own = (width: number): versioned.VersionKey<Uint8Array> => ({ width, encode: (v) => ({ ok: true, value: v }), decode: (b) => ({ ok: true, value: b }) });
    expect(versioned.VersionedTrie.of("SHA-256", own(1024)).ok).toBe(true);
    expect(expectErr(versioned.VersionedTrie.of("SHA-256", own(1025)), "width 1025")).toStrictEqual(argMismatch("versionKey", 1));
    expect(expectErr(versioned.VersionKey.bytes(1025), "bytes key 1025").kind).toBe("InvalidVersion");
    expect(expectErr(expectOk(versioned.VersionKey.bytes(4), "bytes key").encode(new Uint8Array(5)), "5 bytes").kind).toBe("InvalidVersion");
  });
});

describe("a snapshot's out-of-order versions are named by their full keys", () => {
  for (const w of [32, 1024]) {
    it(`at ${w.toString()} bytes, keys differing only in their last byte`, () => {
      const key = expectOk(versioned.VersionKey.bytes(w), "bytes key");
      const p = expectOk(versioned.VersionedTrie.of("SHA-256", key), "profile");
      const [a, b] = [new Uint8Array(w), new Uint8Array(w)];
      a[w - 1] = 1;
      b[w - 1] = 2;
      const root = p.hashing.empty;
      const head = { version: b, stateRoot: root, historyRoot: root };
      const reader = expectOk(expectOk(versioned.SnapshotReader.start(p, head, snapshotBudget), "start").feed({ kind: "head", head }), "head");
      const e = expectErr(reader.feed({ kind: "history", versions: [[b, root], [a, root]] }), "out of order");
      expect(e.kind === "Malformed" ? e.reason : e.kind).toContain(`version ${hexOf(a)} does not follow ${hexOf(b)}`);
    });
  }
});
