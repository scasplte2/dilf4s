/**
 * The cause a refusal keeps is what the foreign call threw, itself: each of noble's decoders, BLS's subgroup checks
 * and edwards25519's hasher is made to throw a known value on input it would accept, and the refusal keeps that very
 * value under the call's own tag. noble's classes are frozen, so each module is mocked with a call that throws when
 * asked to and is noble's own otherwise.
 */
import { afterEach, describe, expect, test, vi } from "vitest";

import { thrownCause, type ForeignCall, type Result } from "@kd5ujc/dilf4s-core";

import { bip340, blsPop, ecrecover, ecvrfEll2, ecvrfTai, ed25519, p256Ecdsa, ristretto255Schnorr, secp256k1Ecdsa, sigma } from "../src/index.js";

/**
 * What the mocked decoders, the mocked ECDSA signers, the subgroup checks of the points the decoders give, and
 * edwards25519's mocked hasher throw, when set.
 */
const state = vi.hoisted((): { throwing: Error | undefined; signing: Error | undefined; torsion: Error | undefined; encoding: Error | undefined } => ({
  throwing: undefined,
  signing: undefined,
  torsion: undefined,
  encoding: undefined,
}));

/**
 * `decoder`'s owner, its `fromBytes` throwing what {@link state} holds when it holds something, noble's own otherwise;
 * the point it gives checks its subgroup by throwing what {@link state} holds for that when it holds something.
 */
const throwingWhenAsked = vi.hoisted(
  () =>
    <T extends object>(owner: T): T =>
      Object.create(owner, {
        fromBytes: {
          value: (...args: unknown[]): unknown => {
            if (state.throwing !== undefined) throw state.throwing;
            const point: unknown = Reflect.apply(Reflect.get(owner, "fromBytes") as (...a: unknown[]) => unknown, owner, args);
            const torsion = state.torsion;
            if (torsion === undefined || typeof point !== "object" || point === null) return point;
            return Object.create(point, {
              isTorsionFree: {
                value: (): never => {
                  throw torsion;
                },
              },
            }) as unknown;
          },
        },
      }) as T,
);

/** `curve`'s ECDSA signer, throwing what {@link state} holds for a signer when it holds something, noble's own otherwise. */
const signingWhenAsked = vi.hoisted(
  () =>
    (curve: object): unknown =>
    (...args: unknown[]): unknown => {
      if (state.signing !== undefined) throw state.signing;
      return Reflect.apply(Reflect.get(curve, "sign") as (...a: unknown[]) => unknown, curve, args);
    },
);

vi.mock(import("@noble/curves/secp256k1.js"), async (original) => {
  const m = await original();
  return { ...m, secp256k1: { ...m.secp256k1, Point: throwingWhenAsked(m.secp256k1.Point), sign: signingWhenAsked(m.secp256k1) as typeof m.secp256k1.sign } };
});
vi.mock(import("@noble/curves/nist.js"), async (original) => {
  const m = await original();
  return { ...m, p256: { ...m.p256, Point: throwingWhenAsked(m.p256.Point), sign: signingWhenAsked(m.p256) as typeof m.p256.sign } };
});
vi.mock(import("@noble/curves/ed25519.js"), async (original) => {
  const m = await original();
  const hasher = m.ed25519_hasher;
  const encodeToCurve: typeof hasher.encodeToCurve = (...args) => {
    if (state.encoding !== undefined) throw state.encoding;
    return hasher.encodeToCurve(...args);
  };
  return {
    ...m,
    ed25519: { ...m.ed25519, Point: throwingWhenAsked(m.ed25519.Point) },
    ristretto255: { ...m.ristretto255, Point: throwingWhenAsked(m.ristretto255.Point) },
    ed25519_hasher: { ...hasher, encodeToCurve },
  };
});
vi.mock(import("@noble/curves/bls12-381.js"), async (original) => {
  const m = await original();
  const b = m.bls12_381;
  return {
    ...m,
    bls12_381: { ...b, G1: { ...b.G1, Point: throwingWhenAsked(b.G1.Point) }, longSignatures: { ...b.longSignatures, Signature: throwingWhenAsked(b.longSignatures.Signature) } },
  };
});

afterEach(() => {
  state.throwing = undefined;
  state.signing = undefined;
  state.torsion = undefined;
  state.encoding = undefined;
});

/** The refusal `r` holds, which must be one. */
function refusal<T, E>(r: Result<T, E>): E {
  if (r.ok) throw new Error("a refusal was expected");
  return r.error;
}

/** `r` refused with `expected`, keeping `known` itself under `call`'s tag. */
function expectKept<T, E>(r: Result<T, E>, expected: unknown, call: ForeignCall, known: Error): void {
  const e = refusal(r);
  expect(e, "the refusal").toStrictEqual(expected);
  expect(thrownCause(e)?.call, "the foreign call's tag").toBe(call);
  expect(thrownCause(e)?.thrown, "what it threw, itself").toBe(known);
}

/** Valid encodings, made before any decoder is made to throw. */
const seed = new Uint8Array(32).fill(7);
const keyOf = (r: Result<{ readonly verifying: { readonly bytes: Uint8Array } }, unknown>, what: string): Uint8Array => {
  if (!r.ok) throw new Error(`a ${what} key pair`, { cause: r.error });
  return r.value.verifying.bytes;
};
const k1 = keyOf(secp256k1Ecdsa.fromSeed(seed), "secp256k1");
const p256Key = keyOf(p256Ecdsa.fromSeed(seed), "P-256");
const xOnly = keyOf(bip340.fromSeed(seed), "BIP-340");
const edKey = keyOf(ed25519.fromSeed(seed), "Ed25519");
const ristKey = keyOf(ristretto255Schnorr.fromSeed(seed), "ristretto255");
const blsKey = keyOf(blsPop.fromSeed(seed), "BLS");
const vrfKey = keyOf(ecvrfTai.fromSeed(seed), "VRF");
const signingOf = <K>(r: Result<{ readonly signing: K }, unknown>): K => {
  if (!r.ok) throw new Error("a key pair from a seed", { cause: r.error });
  return r.value.signing;
};
const k1Signing = signingOf(secp256k1Ecdsa.fromSeed(seed));
const p256Signing = signingOf(p256Ecdsa.fromSeed(seed));
const blsSignature = ((): Uint8Array => {
  const s = blsPop.sign(signingOf(blsPop.fromSeed(seed)), new Uint8Array([1, 2, 3]));
  if (!s.ok) throw new Error("a BLS signature", { cause: s.error });
  return s.value.bytes;
})();
const ell2Signing = signingOf(ecvrfEll2.fromSeed(seed));
const ell2Proof = ((): Parameters<typeof ecvrfEll2.verify>[2] => {
  const proved = ecvrfEll2.prove(ell2Signing, new Uint8Array([1, 2, 3]));
  if (!proved.ok) throw new Error("an ELL2 proof", { cause: proved.error });
  return proved.value.proof;
})();
const ell2Key = ((): Parameters<typeof ecvrfEll2.verify>[0] => {
  const pair = ecvrfEll2.fromSeed(seed);
  if (!pair.ok) throw new Error("an ELL2 key pair", { cause: pair.error });
  return pair.value.verifying;
})();

describe("a kept cause is the foreign call's own throw", () => {
  test("ECDSA, BIP-340 and sigma keys, and ecrecover's no-key answer, under secp256k1's and P-256's decoders", () => {
    const known = new Error("secp256k1's decoder");
    state.throwing = known;
    expectKept(secp256k1Ecdsa.verifyingKey(k1), { kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "secp256k1-ECDSA" } }, "secp256k1PointFromBytes", known);
    expectKept(bip340.verifyingKey(xOnly), { kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "BIP-340" } }, "secp256k1PointFromBytes", known);
    expectKept(sigma.verifyDlogBytes(k1, new Uint8Array(0), new Uint8Array(56)), { kind: "InvalidPoint", role: "pk", reason: { kind: "NotOnCurve" } }, "secp256k1PointFromBytes", known);
    const signature = new Uint8Array(65);
    signature[31] = 1;
    signature[63] = 1;
    signature[64] = 27;
    const none = ecrecover(new Uint8Array(32), signature);
    expect(none).toStrictEqual({ ok: true, value: { kind: "NoRecoveredKey" } });
    expect(none.ok ? thrownCause(none.value)?.thrown : undefined, "ecrecover's lift").toBe(known);
    const other = new Error("P-256's decoder");
    state.throwing = other;
    expectKept(p256Ecdsa.verifyingKey(p256Key), { kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "P-256-ECDSA" } }, "p256PointFromBytes", other);
  });

  test("Ed25519 and VRF keys under edwards25519's decoder, and ristretto255 keys under its own", () => {
    const known = new Error("edwards25519's decoder");
    state.throwing = known;
    expectKept(ed25519.verifyingKey(edKey), { kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "Ed25519" } }, "ed25519PointFromBytes", known);
    expectKept(ecvrfTai.verifyingKey(vrfKey), { kind: "InvalidPublicKey" }, "ed25519PointFromBytes", known);
    expectKept(ristretto255Schnorr.verifyingKey(ristKey), { kind: "InvalidKey", reason: { kind: "NotAPoint", scheme: "ristretto255-Schnorr" } }, "ristretto255FromBytes", known);
  });

  test("ECDSA's signers, on both curves: a throw past the checks is the BackendFailure of ecdsaSign, keeping that throw", () => {
    const known = new Error("noble's nonce search");
    state.signing = known;
    const message = new Uint8Array([1, 2, 3]);
    expectKept(secp256k1Ecdsa.sign(k1Signing, message), { kind: "BackendFailure", operation: "ecdsaSign", cause: { call: "secp256k1EcdsaSign", thrown: known } }, "secp256k1EcdsaSign", known);
    expectKept(p256Ecdsa.sign(p256Signing, message), { kind: "BackendFailure", operation: "ecdsaSign", cause: { call: "p256EcdsaSign", thrown: known } }, "p256EcdsaSign", known);
    state.signing = undefined;
    expect(secp256k1Ecdsa.sign(k1Signing, message).ok, "noble's own signer otherwise").toBe(true);
  });

  test("BLS keys and signatures under G1's and G2's decoders", () => {
    const known = new Error("BLS12-381's decoders");
    state.throwing = known;
    expectKept(blsPop.verifyingKey(blsKey), { kind: "InvalidKey", reason: { kind: "NotInGroup", scheme: "BLS12-381-PoP" } }, "bls12381G1FromBytes", known);
    const signature = new Uint8Array(96);
    signature[0] = 0xc0;
    expectKept(blsPop.signature(signature), { kind: "InvalidEncoding", subject: { kind: "Signature", scheme: "BLS12-381-PoP" }, reason: { kind: "NotInGroup" } }, "bls12381G2FromBytes", known);
  });

  test("BLS keys and signatures under G1's and G2's subgroup checks: a throw is the coarse NotInGroup, keeping it under the check's tag", () => {
    const known = new Error("BLS12-381's subgroup checks");
    state.torsion = known;
    expectKept(blsPop.verifyingKey(blsKey), { kind: "InvalidKey", reason: { kind: "NotInGroup", scheme: "BLS12-381-PoP" } }, "bls12381G1TorsionFree", known);
    expectKept(blsPop.signature(blsSignature), { kind: "InvalidEncoding", subject: { kind: "Signature", scheme: "BLS12-381-PoP" }, reason: { kind: "NotInGroup" } }, "bls12381G2TorsionFree", known);
    state.torsion = undefined;
    expect(blsPop.signature(blsSignature).ok, "noble's own check otherwise").toBe(true);
  });

  test("ELL2 VRF's proving and verifying under edwards25519's hasher: a throw is HashToCurveFailed, keeping it under the hasher's tag", () => {
    const known = new Error("edwards25519's encode_to_curve");
    state.encoding = known;
    const alpha = new Uint8Array([1, 2, 3]);
    const failed = { kind: "HashToCurveFailed", reason: "elligator2NoPoint" };
    expectKept(ecvrfEll2.prove(ell2Signing, alpha), failed, "ed25519EncodeToCurve", known);
    expectKept(ecvrfEll2.verify(ell2Key, alpha, ell2Proof), failed, "ed25519EncodeToCurve", known);
    state.encoding = undefined;
    expect(ecvrfEll2.verify(ell2Key, alpha, ell2Proof).ok, "noble's own hasher otherwise").toBe(true);
  });
});
