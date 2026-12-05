/** ECDSA over P-256 and secp256k1 (`signing.md` 1.3): SHA-256(message), RFC 6979 nonces, compact `r || s`, low-S only. */
import { err, ok, type Err, type ForeignCall, type Result, type TypeMismatch } from "@kd5ujc/dilf4s-core";
import { attempt, keepThrown } from "@kd5ujc/dilf4s-core/internal";
import type { ECDSA } from "@noble/curves/abstract/weierstrass.js";
import { p256 } from "@noble/curves/nist.js";
import { secp256k1 } from "@noble/curves/secp256k1.js";

import { invalidEncoding, invalidKey, signatureSubject, signingKeySubject, verifyingKeySubject, type EcdsaSignerFailure } from "./errors.js";
import type { Signature, SigningKey } from "./keys.js";
import { beToBig } from "./internal/bytes.js";
import {
  checkedPublicKey,
  checkedSign,
  checkedVerify,
  encodingsOf,
  seedIsKey,
  signatureOf,
  signingKeyOf,
  sized,
  verifiedMessage,
  verifyBytesWith,
  verifyingKeyOf,
  type SchemeCodec,
  type SeedDerivation,
  type Verifier,
} from "./scheme.js";

export type EcdsaSchemeName = "P-256-ECDSA" | "secp256k1-ECDSA";

export interface EcdsaScheme<S extends EcdsaSchemeName> extends SchemeCodec<S>, Verifier<S>, SeedDerivation<S> {
  /**
   * Deterministic (RFC 6979 with HMAC-SHA-256 over SHA-256(message)); `s` is normalised low. A key that is not this
   * scheme's `SigningKey`, or a message that is not bytes, is a `TypeMismatch`; noble's signer giving up its nonce
   * search past its retry limit (no input is known to reach it) is an {@link EcdsaSignerFailure} keeping what it threw.
   */
  readonly sign: (key: SigningKey<S>, message: Uint8Array) => Result<Signature<S>, TypeMismatch | EcdsaSignerFailure>;
}

// every option is set explicitly: noble's defaults are not part of the contract
const SIGN_OPTS = { prehash: true, lowS: true, format: "compact", extraEntropy: false } as const;
const VERIFY_OPTS = { prehash: true, lowS: true, format: "compact" } as const;

/** `name` over `curve`, whose SEC1 point decoder is the foreign call `decoder` and whose signer is `signer`. */
function ecdsaScheme<S extends EcdsaSchemeName>(
  name: S,
  curve: ECDSA,
  decoder: Extract<ForeignCall, "p256PointFromBytes" | "secp256k1PointFromBytes">,
  signer: Extract<ForeignCall, "p256EcdsaSign" | "secp256k1EcdsaSign">,
): EcdsaScheme<S> {
  const n = curve.Point.Fn.ORDER;
  const half = n / 2n;
  const codec: SchemeCodec<S> = {
    name,
    signingKey: (bytes) => {
      const b = sized(signingKeySubject(name), 32, bytes);
      if (!b.ok) return b;
      const d = beToBig(b.value);
      return d >= 1n && d < n ? ok(signingKeyOf(name, b.value)) : err(invalidKey({ kind: "ScalarRange", scheme: name }));
    },
    // 33-byte compressed SEC1 (02 or 03), then on the curve (noble's decoder alone would also take 65-byte keys); the
    // decoder's throw is the refusal's kept cause
    verifyingKey: (bytes) => {
      const b = sized(verifyingKeySubject(name), 33, bytes);
      if (!b.ok) return b;
      if (b.value[0] !== 0x02 && b.value[0] !== 0x03) return err(invalidKey({ kind: "NotCompressed", scheme: name }));
      const point = attempt(decoder, () => curve.Point.fromBytes(b.value));
      return point.ok ? ok(verifyingKeyOf(name, b.value)) : err(keepThrown(invalidKey({ kind: "NotAPoint", scheme: name }), point.error));
    },
    // r, s in [1, n), then s <= n/2: the high-S twin is a decode error (one encoding per signature)
    signature: (bytes) => {
      const b = sized(signatureSubject(name), 64, bytes);
      if (!b.ok) return b;
      const r = beToBig(b.value.subarray(0, 32));
      const s = beToBig(b.value.subarray(32, 64));
      if (!(r >= 1n && r < n && s >= 1n && s < n)) return err(invalidEncoding(signatureSubject(name), { kind: "ScalarRange" }));
      return s <= half ? ok(signatureOf(name, b.value)) : err(invalidEncoding(signatureSubject(name), { kind: "HighS" }));
    },
    publicKey: checkedPublicKey(name, (sk) => curve.getPublicKey(sk, true)),
  };
  const raw = (key: Uint8Array, message: Uint8Array, signature: Uint8Array): boolean => curve.verify(signature, message, key, VERIFY_OPTS);
  // a checked key and message: what noble's signer can still throw is its nonce search giving up, kept as the cause
  const signRaw = (sk: Uint8Array, message: Uint8Array): Uint8Array | Err<EcdsaSignerFailure> => {
    const signed = attempt(signer, () => curve.sign(message, sk, SIGN_OPTS));
    return signed.ok ? signed.value : err(keepThrown<EcdsaSignerFailure>({ kind: "BackendFailure", operation: "ecdsaSign", cause: signed.error }, signed.error));
  };
  const encodings = encodingsOf(name, 33, 64);
  return Object.freeze({
    ...codec,
    ...seedIsKey(codec),
    sign: checkedSign(name, signRaw),
    encodings,
    verify: checkedVerify(name, verifiedMessage, raw),
    verifyBytes: verifyBytesWith(codec, encodings, verifiedMessage, raw),
  });
}

export const p256Ecdsa: EcdsaScheme<"P-256-ECDSA"> = ecdsaScheme("P-256-ECDSA", p256, "p256PointFromBytes", "p256EcdsaSign");
export const secp256k1Ecdsa: EcdsaScheme<"secp256k1-ECDSA"> = ecdsaScheme("secp256k1-ECDSA", secp256k1, "secp256k1PointFromBytes", "secp256k1EcdsaSign");
