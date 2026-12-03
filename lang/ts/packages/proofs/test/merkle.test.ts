import { describe, expect, it } from "vitest";

import { cbor, models, Value, valueCommitment } from "@kd5ujc/dilf4s-core";

import { MAX_PROOF_WEIGHT, merkle } from "../src/index.js";
import { bytes, bytesValue, expectErr, expectOk, loadVectors, valueOf, hexOf } from "./vectors.js";

const vectors = loadVectors("merkle_v1.json", models.merkleVectors.MerkleVectors);
const tagged = expectOk(merkle.TaggedMerkleHashing.of("SHA-256"), "TaggedMerkleHashing.of");
const rfc = expectOk(merkle.Rfc6962MerkleHashing.of("SHA-256"), "Rfc6962MerkleHashing.of");
const leaves = vectors.leaves.map(bytes);
const leafHashes = vectors.leafHashes.map(bytes);

const taggedRoot = (n: number): Uint8Array => expectOk(merkle.merkleRoot(tagged, leafHashes.slice(0, n)), "root");
const rfcRoot = (n: number): Uint8Array =>
  expectOk(
    merkle.merkleRoot(
      rfc,
      leaves.slice(0, n).map((l) => expectOk(rfc.leaf(l), "encodes")),
    ),
    "root",
  );


describe("merkle_v1.json", () => {
  it("the empty roots", () => {
    expect(hexOf(taggedRoot(0))).toBe(vectors.trees[0]?.root);
    expect(hexOf(rfc.empty)).toBe(vectors.trees[0]?.rfc6962Root);
  });

  describe.each(vectors.trees.map((t) => [Number(t.size), t] as const))("tree of %i leaves", (size, tree) => {
    const profiles = [
      { name: "tagged", hashing: tagged, root: taggedRoot, leafHash: (i: number) => leafHashes[i], inclusion: tree.inclusion, consistency: tree.consistency, treeRoot: tree.root },
      { name: "rfc6962", hashing: rfc, root: rfcRoot, leafHash: (i: number) => expectOk(rfc.leaf(leaves[i] ?? new Uint8Array(0)), "encodes"), inclusion: tree.rfc6962Inclusion, consistency: tree.rfc6962Consistency, treeRoot: tree.rfc6962Root },
    ] as const;

    it.each(profiles.map((p) => [p.name, p] as const))("%s root from the leaves", (_, p) => {
      expect(hexOf(p.root(size))).toBe(p.treeRoot);
    });

    it.each(profiles.map((p) => [p.name, p] as const))("%s inclusion proofs verify, and fail for any other leaf", (_, p) => {
      expect(p.inclusion).toHaveLength(size);
      const root = bytes(p.treeRoot);
      for (const [i, hex] of p.inclusion.entries()) {
        const proof = expectOk(merkle.InclusionProof.decode(p.hashing, valueOf(hex)), `proof ${i.toString()}`);
        expect(proof.index).toBe(BigInt(i));
        expect(proof.size).toBe(BigInt(size));
        expect(hexOf(expectOk(cbor.encode(expectOk(proof.encode(), "encodes")), "encodes")), "re-encodes").toBe(hex);
        const leafHash = p.leafHash(i) ?? new Uint8Array(0);
        expect(expectOk(merkle.verifyInclusion(p.hashing, root, leafHash, proof), "verifies"), `leaf ${i.toString()}`).toBe(true);
        const other = p.leafHash((i + 1) % 8) ?? new Uint8Array(0);
        expect(expectOk(merkle.verifyInclusion(p.hashing, root, other, proof), "verdict"), "another leaf").toBe(false);
      }
    });

    it.each(profiles.map((p) => [p.name, p] as const))("%s consistency proofs from every smaller size verify", (_, p) => {
      expect(p.consistency).toHaveLength(size + 1);
      const newRoot = bytes(p.treeRoot);
      for (const [m, hex] of p.consistency.entries()) {
        const proof = expectOk(merkle.ConsistencyProof.decode(p.hashing, valueOf(hex)), `proof from ${m.toString()}`);
        expect([proof.oldSize, proof.newSize]).toEqual([BigInt(m), BigInt(size)]);
        expect(hexOf(expectOk(cbor.encode(expectOk(proof.encode(), "encodes")), "encodes"))).toBe(hex);
        const oldRoot = p.root(m);
        expect(expectOk(merkle.verifyConsistency(p.hashing, oldRoot, newRoot, proof), "verifies"), `from ${m.toString()}`).toBe(true);
        expect(expectOk(merkle.merkleConsistencyVerify(p.hashing, { root: oldRoot, size: BigInt(m) }, { root: newRoot, size: BigInt(size) }, valueOf(hex)), "jlvm")).toBe(true);
        if (m > 0 && m < size) {
          const wrong = p.root(m - 1);
          expect(expectOk(merkle.verifyConsistency(p.hashing, wrong, newRoot, proof), "verdict"), "a wrong old root").toBe(false);
        }
      }
    });
  });

  it("value commitments hash as the leaf of a value", () => {
    for (const c of vectors.valueCommitments) {
      expect(hexOf(expectOk(valueCommitment(valueOf(c.cbor)), "encodes")), "commit(v)").toBe(c.commitment);
      expect(hexOf(expectOk(tagged.leaf(valueOf(c.cbor)), "encodes")), "leaf hash").toBe(c.leafHash);
    }
  });
});

// conformance.md section 8: a refusal's sizes and indices are 64-bit, as Scala's; a wider value is saturated
describe("bounded Merkle refusals", () => {
  it("a huge index or size is not kept whole", () => {
    const huge = 1n << 100_000n;
    const max = (1n << 63n) - 1n;
    expect(expectErr(merkle.InclusionProof.of(huge, huge, []), "huge")).toEqual({ kind: "IndexOutOfRange", index: max, size: max });
    expect(expectErr(merkle.ConsistencyProof.of(-huge, huge, []), "huge")).toEqual({ kind: "InvalidSizes", oldSize: -max - 1n, newSize: max });
  });

  it("the constructors take sizes up to 2^63 - 1, as Rust's and Scala's", () => {
    const max = (1n << 63n) - 1n;
    expect(merkle.InclusionProof.of(max - 1n, max, []).ok).toBe(true);
    expect(expectErr(merkle.InclusionProof.of(max, 1n << 63n, []), "past the range").kind).toBe("IndexOutOfRange");
    expect(merkle.ConsistencyProof.of(max, max, []).ok).toBe(true);
    expect(expectErr(merkle.ConsistencyProof.of(0n, 1n << 63n, []), "past the range").kind).toBe("InvalidSizes");
  });

  it("a refusal holds a caller's unbounded integer saturated at the signed 64-bit range, never whole", () => {
    const max = (1n << 63n) - 1n;
    const wide = expectErr(merkle.InclusionProof.of(1n << 100_000n, -(1n << 100_000n), []), "out of range");
    expect(wide).toEqual({ kind: "IndexOutOfRange", index: max, size: -max - 1n });
    const sizes = expectErr(merkle.ConsistencyProof.of(1n << 100_000n, 0n, []), "out of order");
    expect(sizes).toEqual({ kind: "InvalidSizes", oldSize: max, newSize: 0n });
  });
});

describe("JLVM merkle_verify", () => {
  const tree = vectors.trees.find((t) => t.size === 5n);
  if (tree === undefined) throw new Error("a tree of 5 leaves");
  const root = bytes(tree.root);
  const proof2 = valueOf(tree.inclusion[2] ?? "");

  it("a value leaf verifies through its commitment, a bytes leaf with the same CBOR does not", () => {
    const leafValue = Value.text("a");
    if (!leafValue.ok) throw new Error("text");
    const hashes = [expectOk(tagged.leaf(leafValue.value), "encodes"), ...leafHashes.slice(1, 5)];
    const r = expectOk(merkle.merkleRoot(tagged, hashes), "root");
    const proof = valueOf(tree.inclusion[0] ?? "");
    expect(expectOk(merkle.merkleVerify(tagged, { root: r, size: 5n }, leafValue.value, proof), "verdict")).toBe(true);
    expect(expectOk(merkle.merkleVerify(tagged, { root: r, size: 5n }, bytesValue(Uint8Array.of(0x61)), proof), "verdict")).toBe(false);
  });

  it("a head whose size differs from the proof's is false, even with the right root", () => {
    expect(expectOk(merkle.merkleVerify(tagged, { root, size: 6n }, Value.null, proof2), "verdict")).toBe(false);
  });

  it("a tampered path is false", () => {
    const p = expectOk(merkle.InclusionProof.decode(tagged, proof2), "decodes");
    const path = [...p.path];
    path[0] = Uint8Array.from(path[0] ?? [], (b, i) => (i === 0 ? b ^ 1 : b));
    const tampered = expectOk(merkle.InclusionProof.of(p.index, p.size, path), "constructs");
    expect(expectOk(merkle.verifyInclusion(tagged, root, leafHashes[2] ?? new Uint8Array(0), tampered), "verdict")).toBe(false);
    expect(expectErr(merkle.checkInclusion(tagged, root, leafHashes[2] ?? new Uint8Array(0), tampered), "fails").kind).toBe("RootMismatch");
  });

  it("a path of the wrong length is InvalidProof, so false", () => {
    const p = expectOk(merkle.InclusionProof.decode(tagged, proof2), "decodes");
    const longer = expectOk(merkle.InclusionProof.of(p.index, p.size, [...p.path, root]), "constructs");
    const shorter = expectOk(merkle.InclusionProof.of(p.index, p.size, p.path.slice(1)), "constructs");
    expect(expectErr(merkle.checkInclusion(tagged, root, leafHashes[2] ?? new Uint8Array(0), longer), "fails").kind).toBe("InvalidProof");
    expect(expectErr(merkle.checkInclusion(tagged, root, leafHashes[2] ?? new Uint8Array(0), shorter), "fails").kind).toBe("InvalidProof");
    expect(expectOk(merkle.verifyInclusion(tagged, root, leafHashes[2] ?? new Uint8Array(0), longer), "verdict")).toBe(false);
  });

  it("malformed proofs and heads are typed errors", () => {
    const shortDigest = models.merkle.MerkleInclusion.encode({ index: 0n, size: 2n, path: [new Uint8Array(31)] });
    expect(expectErr(merkle.merkleVerify(tagged, { root, size: 2n }, Value.null, expectOk(shortDigest, "encodes")), "fails").kind).toBe("Encoding");
    const outOfRange = models.merkle.MerkleInclusion.encode({ index: 2n, size: 2n, path: [] });
    expect(expectErr(merkle.merkleVerify(tagged, { root, size: 2n }, Value.null, expectOk(outOfRange, "encodes")), "fails")).toEqual({ kind: "IndexOutOfRange", index: 2n, size: 2n });
    expect(expectErr(merkle.merkleVerify(tagged, { root, size: 5n }, Value.null, Value.null), "fails").kind).toBe("Encoding");
    expect(expectErr(merkle.merkleVerify(tagged, { root: root.slice(1), size: 5n }, Value.null, proof2), "fails").kind).toBe("Encoding");
    expect(expectErr(merkle.merkleVerify(tagged, { root, size: -1n }, Value.null, proof2), "fails").kind).toBe("Encoding");
    const backwards = models.merkle.MerkleConsistency.encode({ old: 3n, new: 2n, path: [] });
    expect(expectErr(merkle.merkleConsistencyVerify(tagged, { root, size: 3n }, { root, size: 2n }, expectOk(backwards, "encodes")), "fails")).toEqual({ kind: "InvalidSizes", oldSize: 3n, newSize: 2n });
  });

  it("cheap checks first: a root of the wrong width is Encoding, naming it, before the head's size, the leaf and the proof", () => {
    let heavy: Value = Value.null;
    for (let i = 0; i < 30; i++) heavy = expectOk(Value.array([heavy, heavy]), "array");
    const short = root.slice(1);
    expect(expectErr(merkle.merkleVerify(tagged, { root: short, size: -1n }, heavy, Value.null), "a 31-byte root, a size, a leaf and a proof all refused")).toEqual({
      kind: "Encoding",
      reason: "head.root is 31 bytes, not 32",
    });
    expect(expectErr(merkle.merkleVerify(tagged, { root, size: -1n }, heavy, Value.null), "a size and a leaf refused: the size first")).toEqual({
      kind: "Encoding",
      reason: "head.size of 0 bits is not a tree size",
    });
    expect(expectErr(merkle.merkleVerify(tagged, { root, size: 5n }, heavy, Value.null), "a leaf over the cap, a proof that does not decode")).toEqual({ kind: "TooLarge", limit: Number(MAX_PROOF_WEIGHT) });
    const backwards = expectOk(models.merkle.MerkleConsistency.encode({ old: 3n, new: 2n, path: [] }), "encodes");
    expect(expectErr(merkle.merkleConsistencyVerify(tagged, { root: short, size: 3n }, { root, size: 2n }, backwards), "a 31-byte old root, sizes out of order")).toEqual({
      kind: "Encoding",
      reason: "oldHead.root is 31 bytes, not 32",
    });
    const tooShort = expectOk(merkle.InclusionProof.of(0n, 5n, []), "constructs");
    expect(expectErr(merkle.checkInclusion(tagged, short, leafHashes[0] ?? new Uint8Array(0), tooShort), "a 31-byte root, a path too short")).toEqual({
      kind: "Encoding",
      reason: "root is 31 bytes, not 32",
    });
    const sizes = expectOk(merkle.ConsistencyProof.of(1n, 5n, []), "constructs");
    expect(expectErr(merkle.checkConsistency(tagged, short, root, sizes), "a 31-byte old root, an empty path")).toEqual({ kind: "Encoding", reason: "old root is 31 bytes, not 32" });
  });

  it("consistency: heads whose sizes differ from the proof's are false", () => {
    const hex = tree.consistency[3] ?? "";
    expect(expectOk(merkle.merkleConsistencyVerify(tagged, { root: taggedRoot(3), size: 2n }, { root, size: 5n }, valueOf(hex)), "verdict")).toBe(false);
    expect(expectOk(merkle.merkleConsistencyVerify(tagged, { root: taggedRoot(3), size: 3n }, { root, size: 5n }, valueOf(hex)), "verdict")).toBe(true);
    expect(expectOk(merkle.merkleConsistencyVerify(tagged, { root: taggedRoot(3), size: 3n }, { root: taggedRoot(4), size: 5n }, valueOf(hex)), "verdict")).toBe(false);
  });

  it("the rfc6962 profile takes raw bytes and never verifies under the tagged hashing", () => {
    const rfcTree = bytes(tree.rfc6962Root);
    const p = valueOf(tree.rfc6962Inclusion[2] ?? "");
    expect(expectOk(merkle.merkleVerify(rfc, { root: rfcTree, size: 5n }, leaves[2] ?? new Uint8Array(0), p), "verdict")).toBe(true);
    expect(expectOk(merkle.merkleVerify(tagged, { root: rfcTree, size: 5n }, bytesValue(leaves[2] ?? new Uint8Array(0)), p), "verdict")).toBe(false);
  });
});

describe("merkle_v1.json malformed proofs", () => {
  it("each is refused at decode with the recorded kind", () => {
    expect(vectors.malformed.length).toBe(12);
    for (const c of vectors.malformed) {
      const proof = valueOf(c.cbor);
      const r = c.kind === "inclusion" ? merkle.InclusionProof.decode(tagged, proof) : merkle.ConsistencyProof.decode(tagged, proof);
      expect(r.ok ? "accepted" : r.error.kind, c.name).toBe(c.error);
    }
  });
});

describe("refusals name a number by its size", () => {
  it("a head size of any size", () => {
    const head = { root: new Uint8Array(32), size: 1n << 1_000_000n };
    expect(expectErr(merkle.merkleVerify(tagged, head, Value.null, Value.null), "refused")).toMatchObject({ reason: "head.size of 1000001 bits is not a tree size" });
  });
});
