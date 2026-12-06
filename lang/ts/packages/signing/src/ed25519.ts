/** Ed25519 (`signing.md` 1.1) and Ed25519-BIP32 signing (1.2). */
import { err, ok, type Err, type Result, type TypeMismatch } from "@kd5ujc/dilf4s-core";
import { ed25519 as noble } from "@noble/curves/ed25519.js";

import { invalidKey, signatureSubject, signingKeySubject, verifyingKeySubject, type ZeroNonce } from "./errors.js";
import type { Signature, SigningKey, VerifyingKey } from "./keys.js";
import { equal, leToBig } from "./internal/bytes.js";
import {
  canonicalY,
  decodeZip215,
  expandSeed,
  hashToScalar,
  keepingFault,
  pointOf,
  type EdDecodeFault,
  isSmallOrder,
  L,
  mulBase,
  mulPublic,
  Point,
  scalarBytes,
} from "./internal/edwards.js";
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
  type CryptoRefusal,
  type SchemeCodec,
  type SeedDerivation,
  type Verifier,
} from "./scheme.js";

const SIG = 64;
/** Ed25519's encodings, which Ed25519-BIP32's verifying keys and signatures share. */
const ED25519 = encodingsOf("Ed25519", 32, SIG);

/**
 * ZIP-215: `A` and `R` decode with non-canonical `y` and negative zero accepted, `S < L`, and the cofactored equation
 * `[8]([S]B - R - [k]A) = 0` with `k` over the encodings as given. This is noble's `zip215: true` rule, which the tests
 * pin case by case. Over this package's own plain bytes, unchecked.
 */
export function verifyZip215(key: Uint8Array, message: Uint8Array, signature: Uint8Array): boolean {
  return key.length === 32 && signature.length === SIG && noble.verify(signature, message, key, { zip215: true });
}

/** A canonical encoding (`y < p`, no sign bit on `x = 0`) of a point not of small order. */
export const strictPoint = (bytes: Uint8Array): boolean => {
  // bytes that are no point verify false: that is the answer, and nothing is kept
  const p = pointOf(decodeZip215(bytes));
  return p !== undefined && equal(p.toBytes(), bytes) && !isSmallOrder(p);
};

/**
 * Strict (RFC 8032 section 5.1.7): `A` and `R` canonical encodings, neither of small order, then ZIP-215's `S < L` and
 * cofactored equation. It accepts a subset of what `verifyZip215` accepts. Over this package's own plain bytes, unchecked.
 */
export function verifyStrictRule(key: Uint8Array, message: Uint8Array, signature: Uint8Array): boolean {
  return key.length === 32 && signature.length === SIG && strictPoint(key) && strictPoint(signature.subarray(0, 32)) && verifyZip215(key, message, signature);
}

/**
 * libsodium's `crypto_sign_ed25519_verify_detached`: `S < L`; `A` with canonical `y` and not of small order; and the
 * cofactorless `[S]B - [k]A` encodes exactly to `R` and is not of small order. noble has no such rule, so it is built
 * on `Point`. Over this package's own plain bytes, unchecked.
 */
export function verifyLibsodiumRule(key: Uint8Array, message: Uint8Array, signature: Uint8Array): boolean {
  if (key.length !== 32 || signature.length !== SIG || !canonicalY(key)) return false;
  const s = leToBig(signature.subarray(32));
  if (s >= L) return false;
  // a key that is no point verifies false: that is the answer, and nothing is kept
  const a = pointOf(decodeZip215(key));
  if (a === undefined || isSmallOrder(a)) return false;
  const rBytes = signature.subarray(0, 32);
  const k = hashToScalar(rBytes, key, message);
  const r = mulPublic(Point.BASE, s).subtract(mulPublic(a, k));
  return equal(r.toBytes(), rBytes) && !isSmallOrder(r);
}

export interface Ed25519Scheme extends SchemeCodec<"Ed25519">, Verifier<"Ed25519">, SeedDerivation<"Ed25519"> {
  /**
   * RFC 8032 section 5.1.6 (pure Ed25519). A key that is not an Ed25519 `SigningKey`, or a message that is not bytes, is
   * a `TypeMismatch`; a nonce of zero, which no input is known to reach, is refused ({@link ZeroNonce}).
   */
  readonly sign: (key: SigningKey<"Ed25519">, message: Uint8Array) => Result<Signature<"Ed25519">, TypeMismatch | ZeroNonce>;
  /** Strict verification (RFC 8032 section 5.1.7); `verify` is ZIP-215. */
  readonly verifyStrict: (key: VerifyingKey<"Ed25519">, message: Uint8Array, signature: Signature<"Ed25519">) => Result<boolean, TypeMismatch>;
  /** Strict verification over raw encodings, decoded as `verifyBytes` decodes them. */
  readonly verifyStrictBytes: (key: Uint8Array, message: Uint8Array, signature: Uint8Array) => Result<boolean, CryptoRefusal>;
  /** libsodium's rule (Cardano KES leaves); `verify` is ZIP-215. */
  readonly verifyLibsodium: (key: VerifyingKey<"Ed25519">, message: Uint8Array, signature: Signature<"Ed25519">) => Result<boolean, TypeMismatch>;
  /** libsodium's rule over raw encodings, decoded as `verifyBytes` decodes them. */
  readonly verifyLibsodiumBytes: (key: Uint8Array, message: Uint8Array, signature: Uint8Array) => Result<boolean, CryptoRefusal>;
}

/**
 * An Ed25519 verifying key that is no curve point (Ed25519-BIP32's verifying keys are Ed25519's), frozen whole and made
 * for `fault` alone, keeping what noble's decoder threw.
 */
const notAPoint = (fault: EdDecodeFault): CryptoRefusal => keepingFault(Object.freeze(invalidKey(Object.freeze({ kind: "NotAPoint", scheme: "Ed25519" }))), fault);

const edCodec = Object.freeze<SchemeCodec<"Ed25519">>({
  name: "Ed25519",
  signingKey: (bytes) => {
    const b = sized(signingKeySubject("Ed25519"), 32, bytes);
    return b.ok ? ok(signingKeyOf("Ed25519", b.value)) : b;
  },
  // ZIP-215 decoding: a non-canonical key is a key; one that is not a curve point is not
  verifyingKey: (bytes) => {
    const b = sized(verifyingKeySubject("Ed25519"), 32, bytes);
    if (!b.ok) return b;
    const p = decodeZip215(b.value);
    return p.ok ? ok(verifyingKeyOf("Ed25519", b.value)) : err(notAPoint(p.error));
  },
  // only the length: a non-canonical S, or an R that does not decode, verifies false
  signature: (bytes) => {
    const b = sized(signatureSubject("Ed25519"), SIG, bytes);
    return b.ok ? ok(signatureOf("Ed25519", b.value)) : b;
  },
  publicKey: checkedPublicKey("Ed25519", (sk) => noble.getPublicKey(sk)),
});

export const ed25519: Ed25519Scheme = Object.freeze({
  ...edCodec,
  ...seedIsKey(edCodec),
  sign: checkedSign("Ed25519", (sk, message) => signSeed(sk, message)),
  encodings: ED25519,
  verify: checkedVerify("Ed25519", verifiedMessage, verifyZip215),
  verifyBytes: verifyBytesWith(edCodec, ED25519, verifiedMessage, verifyZip215),
  verifyStrict: checkedVerify("Ed25519", verifiedMessage, verifyStrictRule),
  verifyStrictBytes: verifyBytesWith(edCodec, ED25519, verifiedMessage, verifyStrictRule),
  verifyLibsodium: checkedVerify("Ed25519", verifiedMessage, verifyLibsodiumRule),
  verifyLibsodiumBytes: verifyBytesWith(edCodec, ED25519, verifiedMessage, verifyLibsodiumRule),
});

// ------------------------------------------------------------------ Ed25519-BIP32 (Icarus, CIP-0003)

/** `kL` is a multiple of 8 with bit 255 clear. */
export const validKL = (kL: Uint8Array): boolean => kL.length === 32 && ((kL[0] ?? 0) & 0x07) === 0 && ((kL[31] ?? 0) & 0x80) === 0;

/** `A = [kL mod L]B`. */
export const extendedPublicKey = (kL: Uint8Array): Uint8Array => mulBase(leToBig(kL)).toBytes();

const ZERO_NONCE: Err<ZeroNonce> = Object.freeze(err(Object.freeze({ kind: "InvalidKey" as const, reason: Object.freeze({ kind: "ZeroNonce" as const }) })));

/**
 * `r = SHA-512(prefix || M) mod L`, `R = [r]B`, `A = [a]B`, `S = r + SHA-512(R || A || M) a mod L`, for a secret
 * scalar `a` reduced mod L: RFC 8032's signing (section 5.1.6). The message is copied once, before anything else, and
 * both hashes read the copy: the multiplications may ask the host's generator to blind them, which caller code can
 * replace, and two messages under one nonce give the key away. A nonce of zero is refused ({@link ZeroNonce}) before
 * anything is multiplied: its signature would give the key away too.
 */
function signExpanded(a: bigint, prefix: Uint8Array, message: Uint8Array): Uint8Array | Err<ZeroNonce> {
  // its internal slots copied, never through an iterator or a method caller code can replace
  const m = new Uint8Array(message);
  const r = hashToScalar(prefix, m);
  if (r === 0n) return ZERO_NONCE;
  const pub = mulBase(a).toBytes();
  const rPoint = mulBase(r).toBytes();
  const k = hashToScalar(rPoint, pub, m);
  const s = (r + k * a) % L;
  const out = new Uint8Array(SIG);
  out.set(rPoint, 0);
  out.set(scalarBytes(s), 32);
  return out;
}

/**
 * Ed25519 signing of `message` by the 32-byte `seed`: its RFC 8032 expansion, signed by {@link signExpanded}, which is
 * noble's signature byte for byte for every nonce but zero, which both refuse.
 */
export const signSeed = (seed: Uint8Array, message: Uint8Array): Uint8Array | Err<ZeroNonce> => {
  const { scalar, prefix } = expandSeed(seed);
  return signExpanded(scalar, prefix, message);
};

/** `r = SHA-512(kR || M) mod L`, `R = [r]B`, `S = r + SHA-512(R || A || M) kL mod L`; any `kL`, validated or not. */
export const signExtended = (kL: Uint8Array, kR: Uint8Array, message: Uint8Array): Uint8Array | Err<ZeroNonce> => signExpanded(leToBig(kL) % L, kR, message);

export interface Ed25519Bip32Scheme extends SchemeCodec<"Ed25519-BIP32">, Verifier<"Ed25519-BIP32"> {
  /**
   * A key that is not an Ed25519-BIP32 `SigningKey`, or a message that is not bytes, is a `TypeMismatch`; a nonce of
   * zero, which no input is known to reach, is refused ({@link ZeroNonce}).
   */
  readonly sign: (key: SigningKey<"Ed25519-BIP32">, message: Uint8Array) => Result<Signature<"Ed25519-BIP32">, TypeMismatch | ZeroNonce>;
}

const bip32Codec = Object.freeze<SchemeCodec<"Ed25519-BIP32">>({
  name: "Ed25519-BIP32",
  signingKey: (bytes) => {
    const b = sized(signingKeySubject("Ed25519-BIP32"), 64, bytes);
    if (!b.ok) return b;
    return validKL(b.value.subarray(0, 32)) ? ok(signingKeyOf("Ed25519-BIP32", b.value)) : err(invalidKey({ kind: "Ed25519Bip32Scalar" }));
  },
  // its verifying keys and signatures are Ed25519's, refused as Ed25519's
  verifyingKey: (bytes) => {
    const b = sized(verifyingKeySubject("Ed25519"), 32, bytes);
    if (!b.ok) return b;
    const p = decodeZip215(b.value);
    return p.ok ? ok(verifyingKeyOf("Ed25519-BIP32", b.value)) : err(notAPoint(p.error));
  },
  signature: (bytes) => {
    const b = sized(signatureSubject("Ed25519"), SIG, bytes);
    return b.ok ? ok(signatureOf("Ed25519-BIP32", b.value)) : b;
  },
  publicKey: checkedPublicKey("Ed25519-BIP32", (sk) => extendedPublicKey(sk.subarray(0, 32))),
});

export const ed25519Bip32: Ed25519Bip32Scheme = Object.freeze({
  ...bip32Codec,
  sign: checkedSign("Ed25519-BIP32", (sk, message) => signExtended(sk.subarray(0, 32), sk.subarray(32, 64), message)),
  encodings: ED25519,
  verify: checkedVerify("Ed25519-BIP32", verifiedMessage, verifyZip215),
  verifyBytes: verifyBytesWith(bip32Codec, ED25519, verifiedMessage, verifyZip215),
});
