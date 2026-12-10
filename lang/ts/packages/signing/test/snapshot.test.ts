/**
 * Every signer and the VRF read one snapshot of a caller's buffer (`canonical-encoding.md` §1, "Caller bytes"): a
 * buffer that changes while they run, even this realm's own unshared `ArrayBuffer` (the host's asynchronous I/O writes
 * one from another thread), gives the signature, proof or verdict of the bytes as they were when the call began. Here
 * the change is made from inside the call: after each SHA-256 or SHA-512 this package computes, and before each noble
 * signer's own read, a hook rewrites the caller's buffer. A scheme that read the buffer twice (Ed25519's nonce and
 * challenge, a TAI try per counter) would mix two messages; one that read it after the boundary would sign another.
 */
import { describe, expect, onTestFinished, test, vi } from "vitest";

/** The hook run inside a call (a write to the caller's buffer), and how many times it ran. */
const state = vi.hoisted((): { touch: (() => void) | undefined; before: (() => void) | undefined; touched: number; taiTries: number } => ({
  touch: undefined,
  before: undefined,
  touched: 0,
  taiTries: 0,
}));

/**
 * `o` (noble's frozen objects) with its method `name` running the hook first: noble's own read of the message follows
 * it. An object whose prototype is `o`, shadowing `name` alone.
 */
const hookedMethod = vi.hoisted(
  () =>
    <T extends object>(o: T, name: PropertyKey): T => {
      const f: unknown = Reflect.get(o, name);
      const hooked = (...args: unknown[]): unknown => {
        state.touch?.();
        return typeof f === "function" ? Reflect.apply(f, o, args) : undefined;
      };
      return Object.create(o, { [name]: { value: hooked } }) as T;
    },
);

vi.mock(import("@noble/hashes/sha2.js"), async (original) => {
  const m = await original();
  const after =
    (f: (x: Uint8Array) => Uint8Array, counts: (x: Uint8Array) => boolean) =>
    (x: Uint8Array): Uint8Array => {
      if (counts(x)) state.taiTries += 1;
      state.before?.();
      const out = f(x);
      state.touch?.();
      return out;
    };
  // a TAI try hashes `0x03 0x01 || pk || alpha || ctr || 0x00`
  const isTaiTry = (x: Uint8Array): boolean => x[0] === 0x03 && x[1] === 0x01;
  return { ...m, sha256: Object.assign(after(m.sha256, () => false), m.sha256), sha512: Object.assign(after(m.sha512, isTaiTry), m.sha512) };
});
vi.mock(import("@noble/curves/nist.js"), async (original) => {
  const m = await original();
  return { ...m, p256: hookedMethod(m.p256, "sign") };
});
vi.mock(import("@noble/curves/secp256k1.js"), async (original) => {
  const m = await original();
  return { ...m, secp256k1: hookedMethod(m.secp256k1, "sign"), schnorr: hookedMethod(m.schnorr, "sign") };
});
vi.mock(import("@noble/curves/bls12-381.js"), async (original) => {
  const m = await original();
  const signatures = hookedMethod(m.bls12_381.longSignatures, "hash");
  return { ...m, bls12_381: Object.create(m.bls12_381, { longSignatures: { value: signatures } }) as typeof m.bls12_381 };
});

import type { Result } from "@kd5ujc/dilf4s-core";

import {
  bip340,
  blsPop,
  generateMnemonic,
  toEntropy,
  CardanoSumKes,
  ecvrfDraft03,
  ecvrfEll2,
  ecvrfTai,
  ed25519,
  ed25519Bip32,
  KesProduct,
  KesSum,
  Message32,
  p256Ecdsa,
  ristretto255Schnorr,
  secp256k1Ecdsa,
  taggedSchnorr,
  type Vrf,
  type VrfSuiteName,
} from "../src/index.js";

/** The value `r` holds, which must be one: its refusal kept as the cause. */
function okOf<T>(r: Result<T, unknown>, what: string): T {
  if (!r.ok) throw new Error(`${what}: refused`, { cause: r.error });
  return r.value;
}

const seed = new Uint8Array(32).fill(9);
const message = new TextEncoder().encode("signed as it was when the call began");
const aux = new Uint8Array(32).fill(7);

/**
 * What `f` makes of `changing` while the hook rewrites its first byte each time it runs (never back to the byte it began
 * with), and how many times it ran.
 */
function whileChanging<T>(changing: Uint8Array, f: (bytes: Uint8Array) => T): { readonly made: T; readonly touched: number } {
  const first = changing[0] ?? 0;
  state.touched = 0;
  state.touch = () => {
    state.touched += 1;
    changing[0] = first ^ (0x80 | (state.touched & 0x7f));
  };
  onTestFinished(() => {
    state.touch = undefined;
  });
  const made = f(changing);
  state.touch = undefined;
  return { made, touched: state.touched };
}

/** `sign`'s signature of `message` with no hook, and of a copy of it the hook changes as `sign` runs. */
function signedBoth(sign: (bytes: Uint8Array) => Uint8Array): { readonly expected: Uint8Array; readonly got: Uint8Array; readonly touched: number } {
  const expected = sign(message.slice());
  const { made, touched } = whileChanging(message.slice(), sign);
  return { expected, got: made, touched };
}

describe("a signer signs the message as it was when the call began", () => {
  test("Ed25519 and Ed25519-BIP32: the nonce and the challenge hash one snapshot", () => {
    const pair = okOf(ed25519.fromSeed(seed), "a key pair");
    const ed = signedBoth((m) => okOf(ed25519.sign(pair.signing, m), "signed").bytes);
    expect(ed.touched, "the buffer changed between the nonce's hash and the challenge's").toBeGreaterThanOrEqual(2);
    expect(ed.got, "Ed25519: the snapshot's signature").toEqual(ed.expected);
    const key = okOf(ed25519Bip32.signingKey(new Uint8Array(64).fill(0x10)), "an Ed25519-BIP32 key");
    const bip32 = signedBoth((m) => okOf(ed25519Bip32.sign(key, m), "signed").bytes);
    expect(bip32.touched, "the buffer changed between the two hashes").toBeGreaterThanOrEqual(2);
    expect(bip32.got, "Ed25519-BIP32: the snapshot's signature").toEqual(bip32.expected);
  });

  test("a KES leaf, in each composition", () => {
    const sum = okOf(okOf(KesSum.of("SHA-256", 1), "a sum scheme").generate(seed), "a sum key");
    const product = okOf(okOf(KesProduct.of("SHA-256", 1, 1), "a product scheme").generate(seed), "a product key");
    const cardano = okOf(okOf(CardanoSumKes.of(1), "a Cardano scheme").generate(seed), "a Cardano key");
    for (const [name, sign] of [
      ["sum", (m: Uint8Array) => okOf(sum.sign(m), "signed")],
      ["product", (m: Uint8Array) => okOf(product.sign(m), "signed")],
      ["Cardano", (m: Uint8Array) => okOf(cardano.sign(m), "signed")],
    ] as const) {
      const { expected, got, touched } = signedBoth(sign);
      expect(touched, `${name}: the buffer changed while the leaf signed`).toBeGreaterThanOrEqual(2);
      expect(got, `${name}: the snapshot's signature`).toEqual(expected);
    }
  });

  test("ristretto255, with the caller's randomness and with the host's", () => {
    const pair = okOf(ristretto255Schnorr.fromSeed(seed), "a key pair");
    const given = signedBoth((m) => okOf(ristretto255Schnorr.sign(pair.signing, m, aux), "signed").bytes);
    expect(given.touched, "the buffer changed between the nonce's hash and the challenge's").toBeGreaterThanOrEqual(2);
    expect(given.got, "the snapshot's signature").toEqual(given.expected);
    const { made, touched } = whileChanging(message.slice(), (m) => okOf(ristretto255Schnorr.signRandom(pair.signing, m), "signed"));
    expect(touched, "the buffer changed while signing").toBeGreaterThanOrEqual(2);
    expect(ristretto255Schnorr.verify(pair.verifying, message, made), "signRandom: it verifies over the snapshot").toStrictEqual({ ok: true, value: true });
  });

  test("tagged Schnorr and BIP-340, with the caller's auxiliary randomness and with the host's", () => {
    const tagged = okOf(taggedSchnorr.fromSeed(seed), "a tagged key pair");
    const given = signedBoth((m) => okOf(taggedSchnorr.sign(tagged.signing, m, aux), "signed").bytes);
    expect(given.touched, "the buffer changed before noble signed").toBeGreaterThanOrEqual(1);
    expect(given.got, "tagged: the snapshot's signature").toEqual(given.expected);
    const random = whileChanging(message.slice(), (m) => okOf(taggedSchnorr.signRandom(tagged.signing, m), "signed"));
    expect(random.touched, "the buffer changed before noble signed").toBeGreaterThanOrEqual(1);
    expect(taggedSchnorr.verify(tagged.verifying, message, random.made), "tagged signRandom: it verifies over the snapshot").toStrictEqual({ ok: true, value: true });
    // a BIP-340 message is a Message32, copied when it is made: the caller's buffer is never read again
    const pair = okOf(bip340.fromSeed(seed), "a BIP-340 key pair");
    const bytes32 = message.slice(0, 32);
    const signed32 = signedBoth((m) => okOf(bip340.sign(pair.signing, okOf(Message32.of(m.subarray(0, 32)), "a message"), aux), "signed").bytes);
    expect(signed32.touched, "the buffer changed before noble signed").toBeGreaterThanOrEqual(1);
    expect(signed32.got, "BIP-340: the snapshot's signature").toEqual(signed32.expected);
    expect(bip340.verify(pair.verifying, okOf(Message32.of(bytes32), "a message"), okOf(bip340.signature(signed32.got), "a signature"))).toStrictEqual({ ok: true, value: true });
  });

  test("P-256 and secp256k1 ECDSA: noble hashes the snapshot, never the caller's buffer", () => {
    const p256 = okOf(p256Ecdsa.fromSeed(seed), "a P-256 key pair");
    const k1 = okOf(secp256k1Ecdsa.fromSeed(seed), "a secp256k1 key pair");
    for (const [name, sign] of [
      ["P-256", (m: Uint8Array) => okOf(p256Ecdsa.sign(p256.signing, m), "signed").bytes],
      ["secp256k1", (m: Uint8Array) => okOf(secp256k1Ecdsa.sign(k1.signing, m), "signed").bytes],
    ] as const) {
      const { expected, got, touched } = signedBoth(sign);
      expect(touched, `${name}: the buffer changed before noble read the message`).toBeGreaterThanOrEqual(1);
      expect(got, `${name}: the snapshot's signature`).toEqual(expected);
    }
  });

  test("BLS: noble hashes the snapshot to the curve", () => {
    const pair = okOf(blsPop.fromSeed(seed), "a key pair");
    const { expected, got, touched } = signedBoth((m) => okOf(blsPop.sign(pair.signing, m), "signed").bytes);
    expect(touched, "the buffer changed before noble hashed it").toBeGreaterThanOrEqual(1);
    expect(got, "the snapshot's signature").toEqual(expected);
  });
});

/** An alpha whose TAI hash to the curve takes more than one try, so a verifier reads it more than once. */
function alphaOfSeveralTries(vk: Parameters<Vrf<"ECVRF-EDWARDS25519-SHA512-TAI">["verify"]>[0], proofOf: (alpha: Uint8Array) => Parameters<Vrf<"ECVRF-EDWARDS25519-SHA512-TAI">["verify"]>[2]): Uint8Array {
  for (let i = 0; i < 64; i++) {
    const alpha = new TextEncoder().encode(`alpha ${String(i)}`);
    const proof = proofOf(alpha);
    state.taiTries = 0;
    okOf(ecvrfTai.verify(vk, alpha, proof), "verified");
    if (state.taiTries >= 2) return alpha;
  }
  throw new Error("no alpha of several tries among 64");
}

describe("the VRF proves and verifies alpha as it was when the call began", () => {
  const suites = [ecvrfTai, ecvrfEll2, ecvrfDraft03] as readonly Vrf<VrfSuiteName>[];

  test("prove: every suite's proof and output are the snapshot's", () => {
    for (const vrf of suites) {
      const pair = okOf(vrf.fromSeed(seed), "a key pair");
      const prove = (alpha: Uint8Array) => okOf(vrf.prove(pair.signing as never, alpha), "proved");
      const expected = prove(message.slice());
      const { made, touched } = whileChanging(message.slice(), prove);
      expect(touched, `${vrf.name}: alpha changed after it was taken`).toBeGreaterThanOrEqual(1);
      expect(made.proof.bytes, `${vrf.name}: the snapshot's proof`).toEqual(expected.proof.bytes);
      expect(made.output.bytes, `${vrf.name}: the snapshot's output`).toEqual(expected.output.bytes);
    }
  });

  test("verify and verifyBytes: TAI reads one alpha in every try, and every suite verifies the snapshot", () => {
    const pair = okOf(ecvrfTai.fromSeed(seed), "a key pair");
    const proofOf = (alpha: Uint8Array) => okOf(ecvrfTai.prove(pair.signing, alpha), "proved").proof;
    const alpha = alphaOfSeveralTries(pair.verifying, proofOf);
    const proof = proofOf(alpha);
    const expected = okOf(ecvrfTai.verify(pair.verifying, alpha, proof), "verified").bytes;
    state.taiTries = 0;
    const viaVerify = whileChanging(alpha.slice(), (a) => ecvrfTai.verify(pair.verifying, a, proof));
    expect(state.taiTries, "several tries, each reading alpha").toBeGreaterThanOrEqual(2);
    expect(viaVerify.touched, "alpha changed between the tries").toBeGreaterThanOrEqual(2);
    expect(okOf(viaVerify.made, "verify").bytes, "verify: the snapshot's output").toEqual(expected);
    const viaBytes = whileChanging(alpha.slice(), (a) => ecvrfTai.verifyBytes(pair.verifying.bytes, a, proof.bytes));
    expect(viaBytes.touched, "alpha changed between the tries").toBeGreaterThanOrEqual(2);
    expect(okOf(viaBytes.made, "verifyBytes").bytes, "verifyBytes: the snapshot's output").toEqual(expected);
    for (const vrf of [ecvrfEll2, ecvrfDraft03] as readonly Vrf<VrfSuiteName>[]) {
      const p = okOf(vrf.fromSeed(seed), "a key pair");
      const pf = okOf(vrf.prove(p.signing as never, message.slice()), "proved").proof;
      const out = okOf(vrf.verify(p.verifying as never, message.slice(), pf as never), "verified").bytes;
      const changed = whileChanging(message.slice(), (a) => vrf.verifyBytes(p.verifying.bytes, a, pf.bytes));
      expect(okOf(changed.made, `${vrf.name} verifyBytes`).bytes, `${vrf.name}: the snapshot's output`).toEqual(out);
    }
  });
  test("verifyBytes and verify: a key, a proof or alpha written between reads is verified as it was, in every suite", () => {
    for (const vrf of suites) {
      const p = okOf(vrf.fromSeed(seed), "a key pair");
      const pf = okOf(vrf.prove(p.signing as never, message.slice()), "proved").proof;
      const out = okOf(vrf.verifyBytes(p.verifying.bytes, message.slice(), pf.bytes), "verified").bytes;
      const viaKey = whileChanging(p.verifying.bytes.slice(), (k) => vrf.verifyBytes(k, message.slice(), pf.bytes));
      expect(viaKey.touched, `${vrf.name}: the key changed after it was taken`).toBeGreaterThanOrEqual(1);
      expect(okOf(viaKey.made, `${vrf.name} verifyBytes, its key written`).bytes, `${vrf.name}: the key's snapshot verified`).toEqual(out);
      const viaProof = whileChanging(pf.bytes.slice(), (b) => vrf.verifyBytes(p.verifying.bytes, message.slice(), b));
      expect(viaProof.touched, `${vrf.name}: the proof changed after it was taken`).toBeGreaterThanOrEqual(1);
      expect(okOf(viaProof.made, `${vrf.name} verifyBytes, its proof written`).bytes, `${vrf.name}: the proof's snapshot verified`).toEqual(out);
      const viaVerify = whileChanging(message.slice(), (a) => vrf.verify(p.verifying as never, a, pf as never));
      expect(viaVerify.touched, `${vrf.name}: alpha changed after it was taken`).toBeGreaterThanOrEqual(1);
      expect(okOf(viaVerify.made, `${vrf.name} verify, alpha written`).bytes, `${vrf.name}: alpha's snapshot verified`).toEqual(out);
    }
  });
});

describe("the host's randomness is the SDK's own copy", () => {
  test("a generator that keeps the array it filled, written before the checksum is hashed, gives a mnemonic of the entropy drawn", () => {
    const kept: Uint8Array[] = [];
    const spy = vi.spyOn(globalThis.crypto, "getRandomValues").mockImplementation(<T extends ArrayBufferView | null>(array: T): T => {
      if (array instanceof Uint8Array) {
        array.set(Uint8Array.from({ length: array.length }, (_, i) => (i * 37 + 11) & 0xff));
        kept.push(array);
      }
      return array;
    });
    onTestFinished(() => {
      spy.mockRestore();
      state.before = undefined;
    });
    const drawn = Uint8Array.from({ length: 16 }, (_, i) => (i * 37 + 11) & 0xff);
    let writes = 0;
    state.before = () => {
      const k = kept[0];
      if (k === undefined) return;
      writes += 1;
      k[0] = (k[0] ?? 0) ^ 0xff;
    };
    const mnemonic = okOf(generateMnemonic(16), "a mnemonic");
    state.before = undefined;
    expect(writes, "the generator's array written before the checksum was hashed").toBeGreaterThanOrEqual(1);
    const back = okOf(toEntropy(mnemonic.phrase), "its checksum holds");
    expect(back.entropy.bytes, "the entropy as drawn").toEqual(drawn);
  });

  test("a generator that gives back anything but the bytes asked gives no randomness", () => {
    for (const [name, given] of [
      ["a number", 16],
      ["too few bytes", new Uint8Array(15)],
      ["not bytes", [1, 2, 3]],
    ] as const) {
      const spy = vi.spyOn(globalThis.crypto, "getRandomValues").mockImplementation(() => given as never);
      const r = generateMnemonic(16);
      spy.mockRestore();
      expect(r, `${name}: the randomness at argument 2 refused`).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "randomness", position: 2 } } });
    }
  });
});
