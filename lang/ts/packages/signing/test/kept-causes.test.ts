/**
 * A refusal noble's throw leads to keeps what noble threw, under the foreign call's closed tag (core's `thrownCause`),
 * beside a refusal whose wire shape is unchanged; a refusal no throw led to keeps nothing.
 */
import { describe, expect, onTestFinished, test, vi } from "vitest";

import { thrownCause, type ForeignCall, type Result } from "@kd5ujc/dilf4s-core";

import { bip340, blsPop, ecvrfTai, ed25519, ed25519Bip32, generateMnemonic, Message32, p256Ecdsa, ristretto255Schnorr as ristretto255, secp256k1Ecdsa, sigma, taggedSchnorr } from "../src/index.js";

/** `length` bytes, `head` first and `last` at the end, zeros between. */
function bytes(length: number, head: number, last: number): Uint8Array {
  const b = new Uint8Array(length);
  b[0] = head;
  b[length - 1] = last;
  return b;
}

/** The refusal `r` holds, which must be one. */
function refusal<T, E>(r: Result<T, E>): E {
  if (r.ok) throw new Error("a refusal was expected");
  return r.error;
}

/** `e`'s kept cause: exactly `call`'s tag, and the `Error` noble threw, itself. */
function expectThrown(e: unknown, call: ForeignCall): void {
  const kept = thrownCause(e);
  expect(kept === undefined ? undefined : Object.keys(kept), "a cause is kept, its tag and what was thrown").toEqual(["call", "thrown"]);
  expect(kept?.call, "the foreign call's tag").toBe(call);
  expect(kept?.thrown, "what noble threw, kept whole").toBeInstanceOf(Error);
  expect(Object.isFrozen(kept), "the cause is frozen").toBe(true);
}

describe("a refusal keeps what noble's decoder threw", () => {
  test("ECDSA keys: an x that is no curve point's, under each curve's own decoder", () => {
    const k1 = refusal(secp256k1Ecdsa.verifyingKey(bytes(33, 0x02, 5)));
    expect(k1).toStrictEqual({ kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "secp256k1-ECDSA" } });
    expectThrown(k1, "secp256k1PointFromBytes");
    const p = refusal(p256Ecdsa.verifyingKey(bytes(33, 0x02, 1)));
    expect(p).toStrictEqual({ kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "P-256-ECDSA" } });
    expectThrown(p, "p256PointFromBytes");
  });

  test("BIP-340 keys: an x-only key that lifts to no point", () => {
    const e = refusal(bip340.verifyingKey(bytes(32, 0, 5)));
    expect(e).toStrictEqual({ kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "BIP-340" } });
    expectThrown(e, "secp256k1PointFromBytes");
  });

  test("Ed25519 and Ed25519-BIP32 keys: a y that is no point's, each refusal made for its call", () => {
    const a = refusal(ed25519.verifyingKey(bytes(32, 2, 0)));
    const b = refusal(ed25519Bip32.verifyingKey(bytes(32, 2, 0)));
    for (const e of [a, b]) {
      expect(e).toStrictEqual({ kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "Ed25519" } });
      expect(Object.isFrozen(e), "frozen whole").toBe(true);
      expectThrown(e, "ed25519PointFromBytes");
    }
    expect(a, "never one refusal shared by two calls").not.toBe(b);
    expect(thrownCause(a)?.thrown, "each its own throw").not.toBe(thrownCause(b)?.thrown);
  });

  test("ristretto255: a non-canonical key, and a signature whose R is none; the identity keeps nothing", () => {
    const key = refusal(ristretto255.verifyingKey(new Uint8Array(32).fill(0xff)));
    expect(key).toStrictEqual({ kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "ristretto255-Schnorr" } });
    expectThrown(key, "ristretto255FromBytes");
    const signature = refusal(ristretto255.signature(new Uint8Array(64).fill(0xff)));
    expect(signature).toStrictEqual({ kind: "InvalidEncoding", subject: { kind: "Signature", scheme: "ristretto255-Schnorr" }, reason: { kind: "NotAPoint" } });
    expectThrown(signature, "ristretto255FromBytes");
    const identity = refusal(ristretto255.verifyingKey(new Uint8Array(32)));
    expect(identity).toStrictEqual({ kind: "InvalidKey", reason: { kind: "Identity", scheme: "ristretto255-Schnorr" } });
    expect(thrownCause(identity), "no throw led to it").toBeUndefined();
  });

  test("BLS: a G1 key and a G2 signature that do not decode", () => {
    const key = refusal(blsPop.verifyingKey(bytes(48, 0x80, 1)));
    expect(key).toStrictEqual({ kind: "InvalidKey", reason: { kind: "NotInGroup", scheme: "BLS12-381-PoP" } });
    expectThrown(key, "bls12381G1FromBytes");
    const signature = refusal(blsPop.signature(bytes(96, 0x80, 1)));
    expect(signature).toStrictEqual({ kind: "InvalidEncoding", subject: { kind: "Signature", scheme: "BLS12-381-PoP" }, reason: { kind: "NotInGroup" } });
    expectThrown(signature, "bls12381G2FromBytes");
  });

  test("sigma: a key whose x is no point's", () => {
    const e = refusal(sigma.verifyDlogBytes(bytes(33, 0x02, 5), new Uint8Array(0), new Uint8Array(56)));
    expect(e).toStrictEqual({ kind: "InvalidPoint", role: "pk", reason: { kind: "NotOnCurve" } });
    expectThrown(e, "secp256k1PointFromBytes");
  });

  test("VRF: a key, and a proof's gamma, that are no points", () => {
    const key = refusal(ecvrfTai.verifyingKey(bytes(32, 2, 0)));
    expect(key).toStrictEqual({ kind: "InvalidPublicKey" });
    expectThrown(key, "ed25519PointFromBytes");
    const pair = ecvrfTai.fromSeed(new Uint8Array(32).fill(7));
    if (!pair.ok) throw new Error("a key pair from a seed", { cause: pair.error });
    const proof = new Uint8Array(80);
    proof.set(bytes(32, 2, 0));
    const gamma = refusal(ecvrfTai.verifyBytes(pair.value.verifying.bytes, new Uint8Array(0), proof));
    expect(gamma).toStrictEqual({ kind: "InvalidGamma" });
    expectThrown(gamma, "ed25519PointFromBytes");
  });
});

describe("a refusal no throw led to keeps nothing", () => {
  test("a length, a prefix, a non-canonical encoding", () => {
    expect(thrownCause(refusal(secp256k1Ecdsa.verifyingKey(new Uint8Array(32)))), "a length").toBeUndefined();
    expect(thrownCause(refusal(secp256k1Ecdsa.verifyingKey(bytes(33, 0x05, 1)))), "a prefix").toBeUndefined();
    // y = p + 3 decodes under ZIP-215, so a VRF's strict decoding refuses it for its encoding alone
    const nonCanonical = new Uint8Array(32).fill(0xff);
    nonCanonical[0] = 0xf0;
    nonCanonical[31] = 0x7f;
    const e = refusal(ecvrfTai.verifyingKey(nonCanonical));
    expect(e).toStrictEqual({ kind: "InvalidPublicKey" });
    expect(thrownCause(e)).toBeUndefined();
  });
});

describe("the SDK's own randomness, from a host with none: the randomness refused, what was thrown kept", () => {
  /** The refusal of the randomness at argument 2: the source gave no bytes. */
  const noRandomness = { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "randomness", position: 2 } };
  // keys and a message made while the host has randomness: noble blinds a key's multiplication with it
  const seed = new Uint8Array(32).fill(7);
  const keyOf = <K>(r: Result<{ readonly signing: K }, unknown>): K => {
    if (!r.ok) throw new Error("a key pair from a seed", { cause: r.error });
    return r.value.signing;
  };
  const bipKey = keyOf(bip340.fromSeed(seed));
  const taggedKey = keyOf(taggedSchnorr.fromSeed(seed));
  const ristKey = keyOf(ristretto255.fromSeed(seed));
  const message = ((): Message32 => {
    const m = Message32.of(new Uint8Array(32));
    if (!m.ok) throw new Error("a 32-byte message", { cause: m.error });
    return m.value;
  })();

  /** Each of the SDK's own draws refused as {@link noRandomness}, a refusal made for its call keeping `call`'s throw. */
  function expectRefused(thrown: (t: unknown) => void): void {
    const refusals = [
      refusal(generateMnemonic(16)),
      refusal(bip340.signRandom(bipKey, message)),
      refusal(taggedSchnorr.signRandom(taggedKey, new Uint8Array(3))),
      refusal(ristretto255.signRandom(ristKey, new Uint8Array(3))),
    ];
    for (const e of refusals) {
      expect(e, "the randomness refused").toStrictEqual(noRandomness);
      expect(thrownCause(e)?.call, "noble's randomBytes").toBe("randomBytes");
      thrown(thrownCause(e)?.thrown);
    }
    expect(new Set(refusals).size, "each refusal made for its call").toBe(refusals.length);
  }

  test("a host generator that throws: that very throw is kept", () => {
    const known = new Error("the host's generator");
    vi.stubGlobal("crypto", {
      getRandomValues: () => {
        throw known;
      },
    });
    onTestFinished(() => {
      vi.unstubAllGlobals();
    });
    expectRefused((t) => {
      expect(t, "the generator's own throw").toBe(known);
    });
  });

  test("no host generator at all (Node's --no-experimental-global-webcrypto): noble's refusal of it is kept", () => {
    vi.stubGlobal("crypto", undefined);
    onTestFinished(() => {
      vi.unstubAllGlobals();
    });
    expectRefused((t) => {
      expect(t, "noble's own Error").toBeInstanceOf(Error);
    });
  });

  test("a caller's source is the caller's code: what it throws propagates, never kept", () => {
    const own = new RangeError("the caller's source");
    expect(() =>
      generateMnemonic(16, undefined, () => {
        throw own;
      }),
    ).toThrow(own);
  });
});
