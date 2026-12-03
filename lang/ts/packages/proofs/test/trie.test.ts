import { describe, expect, it } from "vitest";

import { models, Value, type Result } from "@kd5ujc/dilf4s-core";

import { MAX_PROOF_WEIGHT, trie } from "../src/index.js";
import { TRIE } from "../src/trie-internal.js";
import { boolValue, bytes, bytesValue, expectErr, expectOk, int, loadVectors, valueOf, hexOf } from "./vectors.js";

const vectors = loadVectors("trie_v1.json", models.trieVectors.TrieVectors);
const T = expectOk(trie.TrieHashing.of("SHA-256"), "TrieHashing.of");

const modeOf = (m: models.trieVectors.TrieMode): trie.KeyMode =>
  expectOk("fixed" in m ? trie.KeyMode.fixed(Number(m.fixed)) : trie.KeyMode.variable(Number(m.variable)), "mode");

const listingHex = (l: trie.Listing): unknown => (l.kind === "listed" ? l.entries.map((e) => ({ key: hexOf(e.key), valueHash: hexOf(e.valueHash) })) : "notCovered");

const lookupHex = (l: trie.Lookup): unknown => (l.kind === "present" ? { present: hexOf(l.valueHash) } : l.kind);

const verifiedOf = (mode: trie.KeyMode, root: Uint8Array, proof: trie.TrieProof): trie.VerifiedTrieProof => {
  const v = expectOk(trie.verify(T, mode, root, proof), "verifies");
  if (v === null) throw new Error("root mismatch");
  return v;
};

describe("trie_v1.json", () => {
  it("the empty root", () => {
    expect(hexOf(T.empty)).toBe(vectors.emptyRoot);
  });

  it("node hashes", () => {
    const { leaf, branch } = vectors.nodeHashes;
    const ls = expectOk(trie.Segment.of(leaf.segment.bits, bytes(leaf.segment.bytes)), "segment");
    expect(hexOf(expectOk(T.leafHash(ls, bytes(leaf.valueHash)), "leafHash"))).toBe(leaf.hash);
    const bs = expectOk(trie.Segment.of(branch.segment.bits, bytes(branch.segment.bytes)), "segment");
    expect(hexOf(expectOk(T.branchHash(bs, bytes(branch.valueHash), bytes(branch.left), undefined), "branchHash"))).toBe(branch.hash);
  });

  describe.each(vectors.fixtures.map((f) => [f.name, f] as const))("%s", (_, f) => {
    const mode = modeOf(f.mode);
    const root = bytes(f.root);
    const proof = expectOk(trie.TrieProof.decode(T, valueOf(f.proof.cbor)), "decodes");

    it("entries hash as the reference does, and build the root", () => {
      const built = expectOk(trie.trieRoot(T, mode, f.entries.map((e) => [bytes(e.key), bytes(e.valueHash)] as const)), "builds");
      expect(hexOf(built)).toBe(f.root);
      const reversed = expectOk(trie.trieRoot(T, mode, [...f.entries].reverse().map((e) => [bytes(e.key), bytes(e.valueHash)] as const)), "builds");
      expect(hexOf(reversed), "independent of order").toBe(f.root);
    });

    it("the proof re-encodes to the same records", () => {
      const encoded = expectOk(proof.encode(), "encodes");
      expect(encoded).toEqual(valueOf(f.proof.cbor));
    });

    it("lookups", () => {
      const v = verifiedOf(mode, root, proof);
      for (const l of f.proof.lookups) expect(lookupHex(expectOk(v.lookup(bytes(l.key)), "lookup")), l.key).toEqual(l.result);
    });

    it("prefix listings", () => {
      const v = verifiedOf(mode, root, proof);
      for (const p of f.proof.prefixListings) expect(listingHex(expectOk(v.prefix(bytes(p.prefix)), "prefix")), p.prefix).toEqual(p.entries);
    });

    it("range listings", () => {
      const v = verifiedOf(mode, root, proof);
      for (const r of f.proof.rangeListings) {
        const expected = r.result === "notCovered" ? "notCovered" : r.result.entries;
        expect(listingHex(expectOk(v.range(bytes(r.from), r.until === undefined ? undefined : bytes(r.until)), "range")), `[${r.from}, ${r.until ?? ""})`).toEqual(expected);
      }
    });

    it("every range the proof was made for is covered", () => {
      const v = verifiedOf(mode, root, proof);
      for (const r of f.proof.ranges) expect(expectOk(v.range(bytes(r.from), r.until === undefined ? undefined : bytes(r.until)), "range").kind, `[${r.from}, ${r.until ?? ""})`).toBe("listed");
    });

    it("trie_range_verify: not covered is an error; a covered range with a wrong claim is false", () => {
      // the fixtures hash raw value bytes (Trie.putValue), which no JLVM claim can name, so only wrong claims are checked here
      for (const r of f.proof.rangeListings) {
        const until = r.until === undefined ? null : bytes(r.until);
        const verdict = trie.trieRangeVerify(T, mode, root, bytes(r.from), until, [[bytes(f.entries[0]?.key ?? ""), int(0n)]], valueOf(f.proof.cbor));
        if (r.result === "notCovered") expect(expectErr(verdict, "not covered").kind).toBe("NotCovered");
        else expect(expectOk(verdict, "verdict")).toBe(false);
      }
    });

    it("the proof does not verify against another root", () => {
      const other = Uint8Array.from(root, (b, i) => (i === 0 ? b ^ 1 : b));
      expect(expectOk(trie.verify(T, mode, other, proof), "verdict")).toBeNull();
      const mismatch = expectErr(trie.check(T, mode, other, proof), "mismatch");
      expect(mismatch.kind).toBe("RootMismatch");
      // conformance.md sections 5 and 8: a root of the wrong width is the root's Encoding, before the proof is hashed,
      // and named by its length, never hex-encoded whole
      const huge = expectErr(trie.check(T, mode, new Uint8Array(1 << 20), proof), "a 1 MiB root");
      expect(huge).toEqual({ kind: "Encoding", reason: "the root is 32 bytes, got 1048576" });
    });
  });
});

// a trie of committed values, as the JLVM claims them
const variable = expectOk(trie.KeyMode.variable(8), "mode");
const fixed2 = expectOk(trie.KeyMode.fixed(2), "mode");
const text = (s: string): Value => expectOk(Value.text(s), "text");
const committed: readonly (readonly [Uint8Array, Value])[] = [
  [Uint8Array.of(0x61), text("a")],
  [Uint8Array.of(0x61, 0x62), bytesValue(Uint8Array.of(0x61, 0x61))],
  [Uint8Array.of(0x62), int(7n)],
  [Uint8Array.of(0x62, 0x00, 0x01), boolValue(true)],
];
const committedRoot = expectOk(trie.trieRoot(T, variable, committed.map(([k, v]) => [k, expectOk(T.valueHash(v), "encodes")] as const)), "root");

/**
 * A full proof of a small trie, built by hand from its records: a variable(8) trie of "a" -> 1, "ab" -> 2, with root
 * Branch(segment "a" (8 bits), value, right: Leaf("ab" bits after the branch bit)).
 */
function records(value: readonly models.trie.TrieRecord[]): Value {
  return expectOk(models.trie.TrieProof.encode(value), "records encode");
}

describe("JLVM trie operations", () => {
  // the whole trie as a proof: a prefix listing of everything needs it fully expanded
  const segment = (n: bigint, b: number[]): models.trie.TrieSegment => ({ n, b: Uint8Array.from(b) });
  const v1 = expectOk(T.valueHash(int(1n)), "encodes");
  const v2 = expectOk(T.valueHash(int(2n)), "encodes");
  // "a" = 0x61 = 0110 0001, "ab" = 0x61 0x62: after the branch at bit 8 with bit 0 (0x62 = 0110 0010), 7 bits remain: 110 0010
  const full = records([
    { s: segment(8n, [0x61]), v: v1, c: "left" },
    { s: segment(7n, [0xc4]), v: v2 },
  ]);
  const hashOf = (r: Result<Uint8Array, unknown>): Uint8Array => expectOk(r, "root");
  const root = hashOf(trie.trieRoot(T, variable, [[Uint8Array.of(0x61), v1], [Uint8Array.of(0x61, 0x62), v2]]));

  it("a hand-built proof decodes and verifies", () => {
    const p = expectOk(trie.TrieProof.decode(T, full), "decodes");
    const v = verifiedOf(variable, root, p);
    expect(lookupHex(expectOk(v.lookup(Uint8Array.of(0x61, 0x62)), "lookup"))).toEqual({ present: hexOf(v2) });
    expect(lookupHex(expectOk(v.lookup(Uint8Array.of(0x61, 0x63)), "lookup"))).toBe("absent");
    expect(listingHex(expectOk(v.prefix(new Uint8Array(0)), "prefix"))).toEqual([
      { key: "61", valueHash: hexOf(v1) },
      { key: "6162", valueHash: hexOf(v2) },
    ]);
    expect(listingHex(expectOk(v.range(Uint8Array.of(0x61, 0x00)), "range"))).toEqual([{ key: "6162", valueHash: hexOf(v2) }]);
    expect(listingHex(expectOk(v.range(new Uint8Array(0), Uint8Array.of(0x61, 0x62)), "range"))).toEqual([{ key: "61", valueHash: hexOf(v1) }]);
  });

  it("trie_verify: present, absent, wrong value, null value, wrong root", () => {
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x61), int(1n), full), "verdict")).toBe(true);
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x61), int(2n), full), "verdict")).toBe(false);
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x61), null, full), "verdict")).toBe(false);
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x62), null, full), "verdict")).toBe(true);
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x62), Value.null, full), "verdict")).toBe(true);
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x62), int(1n), full), "verdict")).toBe(false);
    expect(expectOk(trie.trieVerify(T, variable, T.empty, Uint8Array.of(0x61), int(1n), full), "verdict")).toBe(false);
  });

  it("bytes and the text whose CBOR they are commit apart", () => {
    const k = Uint8Array.of(0x6b);
    const r = hashOf(trie.trieRoot(T, variable, [[k, expectOk(T.valueHash(text("a")), "encodes")]]));
    const proof = records([{ s: segment(8n, [0x6b]), v: expectOk(T.valueHash(text("a")), "encodes") }]);
    expect(expectOk(trie.trieVerify(T, variable, r, k, text("a"), proof), "verdict")).toBe(true);
    expect(expectOk(trie.trieVerify(T, variable, r, k, bytesValue(Uint8Array.of(0x61, 0x61)), proof), "verdict")).toBe(false);
  });

  it("not covered is an error, never false", () => {
    const stubbed = records([{ s: segment(8n, [0x61]), v: v1, c: "left" }, { h: expectOk(T.leafHash(expectOk(trie.Segment.of(7n, Uint8Array.of(0xc4)), "segment"), v2), "leafHash") }]);
    expect(expectErr(trie.trieVerify(T, variable, root, Uint8Array.of(0x61, 0x62), int(2n), stubbed), "not covered").kind).toBe("NotCovered");
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x61), int(1n), stubbed), "verdict")).toBe(true);
    expect(expectErr(trie.triePrefixVerify(T, variable, root, new Uint8Array(0), [], stubbed), "not covered").kind).toBe("NotCovered");
    expect(expectErr(trie.trieRangeVerify(T, variable, root, Uint8Array.of(0x61, 0x00), null, [], stubbed), "not covered").kind).toBe("NotCovered");
    // a range that avoids the stub is covered
    expect(expectOk(trie.trieRangeVerify(T, variable, root, new Uint8Array(0), Uint8Array.of(0x61), [], stubbed), "verdict")).toBe(true);
    // [0x00, 0x6100) reaches the stub: at the bit level, keys between 0x61 and 0x6100 lie below it
    expect(expectErr(trie.trieRangeVerify(T, variable, root, new Uint8Array(0), Uint8Array.of(0x61, 0x00), [[Uint8Array.of(0x61), int(1n)]], stubbed), "not covered").kind).toBe("NotCovered");
  });

  it("prefix and range verification compare the whole listing", () => {
    const all: readonly trie.ClaimedEntry[] = [
      [Uint8Array.of(0x61), int(1n)],
      [Uint8Array.of(0x61, 0x62), int(2n)],
    ];
    expect(expectOk(trie.triePrefixVerify(T, variable, root, Uint8Array.of(0x61), all, full), "verdict")).toBe(true);
    expect(expectOk(trie.triePrefixVerify(T, variable, root, Uint8Array.of(0x61), all.slice(1), full), "verdict")).toBe(false);
    expect(expectOk(trie.triePrefixVerify(T, variable, root, Uint8Array.of(0x61), [...all].reverse(), full), "verdict")).toBe(false);
    expect(expectOk(trie.triePrefixVerify(T, variable, root, Uint8Array.of(0x62), [], full), "verdict")).toBe(true);
    expect(expectOk(trie.trieRangeVerify(T, variable, root, new Uint8Array(0), null, all, full), "verdict")).toBe(true);
    expect(expectOk(trie.trieRangeVerify(T, variable, root, Uint8Array.of(0x61, 0x62), null, all.slice(1), full), "verdict")).toBe(true);
    expect(expectOk(trie.trieRangeVerify(T, variable, root, Uint8Array.of(0x61, 0x62), Uint8Array.of(0x61, 0x62), [], full), "verdict")).toBe(true);
    expect(expectErr(trie.triePrefixVerify(T, variable, root, Uint8Array.of(0x61), [[Uint8Array.of(0x61), Value.null]], full), "null entry").kind).toBe("Encoding");
  });

  it("a key invalid for the mode is InvalidKey", () => {
    expect(expectErr(trie.trieVerify(T, fixed2, root, Uint8Array.of(0x61), null, full), "invalid key").kind).toBe("InvalidKey");
    expect(expectErr(trie.trieVerify(T, variable, root, new Uint8Array(9), null, full), "invalid key").kind).toBe("InvalidKey");
    expect(expectErr(trie.KeyMode.fixed(0), "mode").kind).toBe("InvalidKey");
    expect(expectErr(trie.KeyMode.fixed(1025), "mode").kind).toBe("InvalidKey");
    expect(expectErr(trie.KeyMode.variable(65536), "mode").kind).toBe("InvalidKey");
  });

  it("a structure the mode forbids is InvalidProof, an error", () => {
    // in fixed(2), a branch carrying a value, and a leaf ending at the wrong depth
    expect(expectErr(trie.trieVerify(T, fixed2, root, Uint8Array.of(0x61, 0x62), null, full), "branch value").kind).toBe("InvalidProof");
    const shortLeaf = records([{ s: segment(8n, [0x61]), v: v1 }]);
    expect(expectErr(trie.trieVerify(T, fixed2, root, Uint8Array.of(0x61, 0x62), null, shortLeaf), "short leaf").kind).toBe("InvalidProof");
    // in variable(1), a leaf below the key-length bound
    expect(expectErr(trie.trieVerify(T, expectOk(trie.KeyMode.variable(1), "mode"), root, Uint8Array.of(0x61), null, full), "too deep").kind).toBe("InvalidProof");
    // a leaf ending off a byte boundary in variable mode
    const oddLeaf = records([{ s: segment(7n, [0x60]), v: v1 }]);
    expect(expectErr(trie.trieVerify(T, variable, root, Uint8Array.of(0x61), null, oddLeaf), "odd leaf").kind).toBe("InvalidProof");
  });

  it("cheap checks first: a root of the wrong width is Encoding, before the key, the claims and the proof", () => {
    let heavy: Value = Value.null;
    for (let i = 0; i < 30; i++) heavy = expectOk(Value.array([heavy, heavy]), "array");
    const short = root.slice(1);
    const rootWidth = (n: number): unknown => ({ kind: "Encoding", reason: `the root is 32 bytes, got ${n.toString()}` });
    expect(expectErr(trie.trieVerify(T, variable, short, Uint8Array.of(0x61), heavy, full), "a 31-byte root, a claim over the cap")).toEqual(rootWidth(31));
    expect(expectErr(trie.trieVerify(T, fixed2, short, Uint8Array.of(0x61), null, full), "a 31-byte root, a key the mode refuses")).toEqual(rootWidth(31));
    expect(expectErr(trie.trieVerify(T, variable, new Uint8Array(33), Uint8Array.of(0x61), null, Value.null), "a 33-byte root, a proof that does not decode")).toEqual(rootWidth(33));
    expect(expectErr(trie.trieVerify(T, fixed2, root, Uint8Array.of(0x61), heavy, full), "a key the mode refuses, a claim over the cap")).toEqual({
      kind: "InvalidKey",
      reason: "fixed(2) mode needs 2-byte keys, got 1",
    });
    expect(expectErr(trie.triePrefixVerify(T, variable, short, new Uint8Array(0), [[Uint8Array.of(0x61), heavy]], full), "prefix: a 31-byte root, claims over the cap")).toEqual(rootWidth(31));
    expect(expectErr(trie.trieRangeVerify(T, variable, short, new Uint8Array(0), null, [[Uint8Array.of(0x61), heavy]], full), "range: a 31-byte root, claims over the cap")).toEqual(rootWidth(31));
    // check and verify: a proof the mode forbids against a root of the wrong width is the root's refusal, never RootMismatch
    const p = expectOk(trie.TrieProof.decode(T, full), "decodes");
    expect(expectErr(trie.check(T, fixed2, short, p), "check: a 31-byte root, a proof the mode forbids")).toEqual(rootWidth(31));
    expect(expectErr(trie.verify(T, fixed2, short, p), "verify: a 31-byte root, a proof the mode forbids")).toEqual(rootWidth(31));
    expect(expectErr(trie.check(T, variable, new Uint8Array(33), p), "check: a 33-byte root")).toEqual(rootWidth(33));
  });

  it("malformed records are Encoding errors", () => {
    const decode = (rs: readonly models.trie.TrieRecord[]): { kind: string; reason: string } => {
      const e = expectErr(trie.TrieProof.decode(T, records(rs)), "malformed");
      return { kind: e.kind, reason: e.kind !== "TypeMismatch" && "reason" in e ? e.reason : "" };
    };
    expect(decode([{ s: segment(8n, [0x61]), v: v1, c: "both" }, { h: v1 }]).reason).toMatch(/unfinished/);
    expect(decode([{ h: v1 }, { h: v1 }]).reason).toMatch(/trailing/);
    expect(decode([{ s: segment(8n, [0x61]), c: "left" }, { h: v1 }]).reason).toMatch(/branch needs/);
    expect(decode([{ s: segment(7n, [0x61]), v: v1 }]).reason).toMatch(/padding/);
    expect(decode([{ s: segment(9n, [0x61]), v: v1 }]).reason).toMatch(/bits in/);
    expect(decode([{ s: segment(8n, [0x61, 0x00]), v: v1 }]).reason).toMatch(/bits in/);
    // bigint division truncates toward zero, so (-8 + 7) / 8 = 0 bytes: a negative length must be refused outright
    expect(expectErr(trie.Segment.of(-8n, new Uint8Array(0)), "negative segment").kind).toBe("Encoding");
    expect(expectErr(trie.TrieProof.fromRecords(T, [{ s: segment(-8n, []), v: v1 }]), "negative record").kind).toBe("Encoding");
    expect(decode([{ h: v1.slice(1) }]).reason).toMatch(/digest/);
    expect(expectErr(trie.TrieProof.decode(T, Value.null), "not an array").kind).toBe("Encoding");
    expect(expectErr(trie.trieVerify(T, variable, root.slice(1), Uint8Array.of(0x61), null, full), "short root").kind).toBe("Encoding");
  });

  it("the empty proof proves the empty trie", () => {
    const empty = records([]);
    expect(expectOk(trie.trieVerify(T, variable, T.empty, Uint8Array.of(0x61), null, empty), "verdict")).toBe(true);
    expect(expectOk(trie.trieVerify(T, variable, root, Uint8Array.of(0x61), null, empty), "verdict")).toBe(false);
    expect(expectOk(trie.trieRangeVerify(T, variable, T.empty, new Uint8Array(0), null, [], empty), "verdict")).toBe(true);
  });

  it("a 5000-level proof decodes, verifies and lists without recursion", { timeout: 60_000 }, () => {
    const mode = expectOk(trie.KeyMode.variable(65535), "mode");
    const n = 5000;
    // keys of 1..n+1 zero bytes: a branch per key ending, each with a value and one left child, then a leaf
    const recs: models.trie.TrieRecord[] = [{ s: segment(8n, [0]), v: v1, c: "left" }];
    for (let i = 1; i < n; i++) recs.push({ s: segment(7n, [0]), v: v1, c: "left" });
    recs.push({ s: segment(7n, [0]), v: v2 });
    const r = expectOk(trie.trieRoot(T, mode, Array.from({ length: n + 1 }, (_, i) => [new Uint8Array(i + 1), i === n ? v2 : v1] as const)), "root");
    const p = expectOk(trie.TrieProof.decode(T, records(recs)), "decodes");
    const v = verifiedOf(mode, r, p);
    expect(lookupHex(expectOk(v.lookup(new Uint8Array(n + 1)), "lookup"))).toEqual({ present: hexOf(v2) });
    const all = expectOk(v.prefix(new Uint8Array(0)), "prefix");
    expect(all.kind === "listed" ? all.entries.length : -1).toBe(n + 1);
    const tail = expectOk(v.range(new Uint8Array(n)), "range");
    expect(tail.kind === "listed" ? tail.entries.length : -1).toBe(2);
    expect(expectOk(p.encode(), "encodes")).toEqual(records(recs));
  });

  it("committed values build a root, and a deep chain verifies without recursion", { timeout: 60_000 }, () => {
    expect(committedRoot).toHaveLength(32);
    // 65535-byte keys sharing all but the last bit: a single branch with a 524279-bit segment
    const mode = expectOk(trie.KeyMode.variable(65535), "mode");
    const a = new Uint8Array(65535);
    const b = Uint8Array.from(a);
    b[65534] = 1;
    const r = expectOk(trie.trieRoot(T, mode, [[a, v1], [b, v2]]), "root");
    expect(r).toHaveLength(32);
    // a deep unary chain: keys 0x00^i for i = 0..2000, each a prefix of the next
    const chain = Array.from({ length: 2001 }, (_, i) => [new Uint8Array(i), v1] as const);
    const deep = expectOk(trie.trieRoot(T, mode, chain), "root");
    expect(deep).toHaveLength(32);
  });
});

describe("trie_v1.json malformed proofs", () => {
  it("decoding refuses the mode-free rules (Encoding); verification the mode's (InvalidProof)", () => {
    expect(vectors.malformed.length).toBe(15);
    for (const c of vectors.malformed) {
      const p = trie.TrieProof.decode(T, valueOf(c.cbor));
      const r = p.ok ? trie.verify(T, modeOf(c.mode), bytes(c.root), p.value) : p;
      expect(r.ok ? "accepted" : r.error.kind, c.name).toBe(c.error);
    }
  });
});

describe("refusals name a number by its size", () => {
  it("a segment length of any size", () => {
    const e = expectErr(trie.Segment.of(1n << 1_000_000n, new Uint8Array()), "refused");
    expect(e).toMatchObject({ reason: "segment of a 1000001-bit count of bits in 0 bytes" });
  });
});

describe("producing proofs", () => {
  // Every proof is built from records or a value, each bounded by MAX_PROOF_WEIGHT, so the heaviest weighs the limit
  // and encodes; one byte more is refused when it is built (Encoding), before encode's TooLarge could apply. A one-leaf
  // proof weighs 46 and its segment's bytes.
  it("a proof over MAX_PROOF_WEIGHT is never emitted: refused when built", () => {
    const leaf = (n: number): Result<trie.TrieProof, unknown> =>
      trie.TrieProof.fromRecords(T, [{ s: { n: BigInt(n * 8), b: new Uint8Array(n) }, v: new Uint8Array(32) }]);
    const heaviest = Number(MAX_PROOF_WEIGHT) - 46;
    expect(expectOk(expectOk(leaf(heaviest), "the heaviest").encode(), "encodes").weight).toBe(MAX_PROOF_WEIGHT);
    expect(expectErr(leaf(heaviest + 1), "over")).toEqual({ kind: "Encoding", reason: `<root>: the value weighs over ${MAX_PROOF_WEIGHT.toString()}` });
    expect(expectOk(expectOk(leaf(1024), "under").encode(), "under").weight <= MAX_PROOF_WEIGHT).toBe(true);
  });

  // Records whose value would weigh over MAX_PROOF_WEIGHT are refused as decode refuses their value (parity.md GAP-22,
  // closed); at exactly the limit both go on to the same checks. Each shape pads one field: a stub's digest (kept as its
  // measured length past the digest size), a leaf's value, a branch's segment bytes beside its value and child, and a
  // valid proof's trailing stub.
  it("records over MAX_PROOF_WEIGHT are refused as their value is", () => {
    const limit = Number(MAX_PROOF_WEIGHT);
    const over = { kind: "Encoding", reason: `<root>: the value weighs over ${MAX_PROOF_WEIGHT.toString()}` };
    const digest = (pad: number): unknown => ({ kind: "Encoding", reason: `a digest is 32 bytes, got ${pad.toString()}` });
    const segment = (pad: number): unknown => ({ kind: "Encoding", reason: `segment of 8 bits in ${pad.toString()} bytes` });
    // each shape, and the exact refusal it gets at the limit, from its padded field
    const shapes: readonly [string, (pad: number) => models.trie.TrieProof, (pad: number) => unknown][] = [
      ["stub", (pad) => [{ h: new Uint8Array(pad) }], digest],
      ["leaf", (pad) => [{ s: { n: 0n, b: new Uint8Array() }, v: new Uint8Array(pad) }], digest],
      ["branch with a value", (pad) => [{ s: { n: 8n, b: new Uint8Array(pad) }, v: new Uint8Array(32), c: "left" }, { h: new Uint8Array(32) }], segment],
      ["branch with two children", (pad) => [{ s: { n: 8n, b: new Uint8Array(pad) }, c: "both" }, { h: new Uint8Array(32) }, { h: new Uint8Array(32) }], segment],
      ["trailing", (pad) => [{ h: new Uint8Array(32) }, { h: new Uint8Array(pad) }], () => ({ kind: "Encoding", reason: "trailing proof records" })],
    ];
    for (const [shape, records, atLimit] of shapes) {
      const base = Number(expectOk(models.trie.TrieProof.encode(records(0)), shape).weight);
      const at = records(limit - base);
      const past = records(limit - base + 1);
      const atValue = expectOk(models.trie.TrieProof.encode(at), shape);
      const pastValue = expectOk(models.trie.TrieProof.encode(past), shape);
      expect([atValue.weight, pastValue.weight], shape).toEqual([MAX_PROOF_WEIGHT, MAX_PROOF_WEIGHT + 1n]);
      expect(expectErr(trie.TrieProof.fromRecords(T, at), shape), `${shape} at the limit`).toEqual(atLimit(limit - base));
      expect(expectErr(trie.TrieProof.decode(T, atValue), shape), `${shape} at the limit, as a value`).toEqual(atLimit(limit - base));
      expect(expectErr(trie.TrieProof.fromRecords(T, past), shape), `${shape} past the limit`).toEqual(over);
      expect(expectErr(trie.TrieProof.decode(T, pastValue), shape), `${shape} past the limit, as a value`).toEqual(over);
      // the internal rebuilder, which the versioned proofs' parts take, is bounded too
      expect(expectErr(TRIE.fromRecords(T, past), shape), `${shape} past the limit, internally`).toEqual(over);
      expect(expectErr(TRIE.fromRecords(T, at), shape), `${shape} at the limit, internally`).toEqual(atLimit(limit - base));
    }
  });

  it("segment bytes wider than MAX_PROOF_WEIGHT, whose count matches them, are refused by their length, uncopied", () => {
    const over = { kind: "Encoding", reason: `<root>: the value weighs over ${MAX_PROOF_WEIGHT.toString()}` };
    const huge = new Uint8Array(new SharedArrayBuffer(64 << 20));
    const before = process.memoryUsage().arrayBuffers;
    const refused = trie.TrieProof.fromRecords(T, [{ s: { n: BigInt(huge.length) * 8n, b: huge }, v: new Uint8Array(32) }]);
    expect(process.memoryUsage().arrayBuffers - before, "the 64 MiB segment was not copied").toBeLessThan(1 << 20);
    expect(expectErr(refused, "over"), "refused by its weight").toEqual(over);
  });
});
