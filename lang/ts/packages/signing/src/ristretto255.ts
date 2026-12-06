/**
 * ristretto255 Schnorr that verifies under the FROST(ristretto255, SHA-512) rule, RFC 9591, with dilf4s's own
 * hedged-nonce signer (`signing.md` 1.5).
 */
import { err, ok, type Err, type Result, type Thrown, type TypeMismatch } from "@kd5ujc/dilf4s-core";
import { argumentType, attempt, bytesLength, keepThrown, ownCopy } from "@kd5ujc/dilf4s-core/internal";
import { ristretto255 } from "@noble/curves/ed25519.js";
import { sha512 } from "@noble/hashes/sha2.js";
import { utf8ToBytes } from "@noble/hashes/utils.js";

import { invalidEncoding, invalidKey, lengthError, signatureSubject, signingKeySubject, verifyingKeySubject, ZERO_NONCE, type ZeroNonce } from "./errors.js";
import { ownSigningKey, type Signature, type SigningKey } from "./keys.js";
import { freshBytes, signedCopy, type RandomnessSource } from "./internal/check.js";
import { concat, leToBig, mod } from "./internal/bytes.js";
import { L, scalarBytes } from "./internal/edwards.js";
import {
  checkedPublicKey,
  checkedVerify,
  encodingsOf,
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

const RPoint = ristretto255.Point;
type RistrettoPoint = InstanceType<typeof ristretto255.Point>;
const NAME = "ristretto255-Schnorr";
const CONTEXT = "FROST-RISTRETTO255-SHA512-v1";
const H2 = utf8ToBytes(`${CONTEXT}chal`);
/** The signer's hedged nonce hash `Hn` (`signing.md` 1.5), bound to the message; not RFC 9591's `H3`. */
const HN = utf8ToBytes(`${CONTEXT}hedged-nonce-v1`);

const hashToScalar = (label: Uint8Array, ...parts: readonly Uint8Array[]): bigint => mod(leToBig(sha512(concat(label, ...parts))), L);

/**
 * Why bytes are no element `DeserializeElement` accepts: not a canonical encoding (checked first; noble's decoder
 * refuses it, by its length or its value, and what it threw is kept), or the identity.
 */
type ElementFault = { readonly kind: "NotAPoint"; readonly thrown: Thrown<"ristretto255FromBytes"> } | { readonly kind: "Identity" };

const IDENTITY: Err<ElementFault> = Object.freeze(err(Object.freeze({ kind: "Identity" as const })));

/** RFC 9591 `DeserializeElement`: the element, or why the bytes are none. */
function decodeElement(b: Uint8Array): Result<RistrettoPoint, ElementFault> {
  const e = attempt("ristretto255FromBytes", () => RPoint.fromBytes(b));
  return !e.ok ? err({ kind: "NotAPoint", thrown: e.error }) : e.value.is0() ? IDENTITY : e;
}

/** `refusal`, built for `fault` alone, keeping what the decoder threw when the fault is one. */
const keepingFault = <E extends object>(refusal: E, fault: ElementFault): E => (fault.kind === "NotAPoint" ? keepThrown(refusal, fault.thrown) : refusal);

/**
 * RFC 9591 `DeserializeElement`: a canonical encoding of a non-identity element, for a verification, where bytes that
 * are none verify false: that is the answer, so no refusal is made and what the decoder threw is not kept.
 */
function element(b: Uint8Array): RistrettoPoint | undefined {
  const e = decodeElement(b);
  return e.ok ? e.value : undefined;
}

function canonicalScalar(b: Uint8Array): bigint | undefined {
  const s = leToBig(b);
  return b.length === 32 && s < L ? s : undefined;
}

const mulBase = (s: bigint): RistrettoPoint => (s === 0n ? RPoint.ZERO : RPoint.BASE.multiply(s));

/** The widths of a verifying key and a signature. */
const ENCODINGS = encodingsOf(NAME, 32, 64);

const codec = Object.freeze<SchemeCodec<typeof NAME>>({
  name: NAME,
  signingKey: (bytes) => {
    const b = sized(signingKeySubject(NAME), 32, bytes);
    if (!b.ok) return b;
    const s = canonicalScalar(b.value);
    return s !== undefined && s !== 0n ? ok(signingKeyOf(NAME, b.value)) : err(invalidKey({ kind: "ScalarRange", scheme: NAME }));
  },
  verifyingKey: (bytes) => {
    const b = sized(verifyingKeySubject(NAME), 32, bytes);
    if (!b.ok) return b;
    const e = decodeElement(b.value);
    return e.ok ? ok(verifyingKeyOf(NAME, b.value)) : err(keepingFault(invalidKey({ kind: e.error.kind, scheme: NAME }), e.error));
  },
  // R's encoding, then R the identity, then z
  signature: (bytes) => {
    const b = sized(signatureSubject(NAME), 64, bytes);
    if (!b.ok) return b;
    const r = decodeElement(b.value.subarray(0, 32));
    if (!r.ok) return err(keepingFault(invalidEncoding(signatureSubject(NAME), { kind: r.error.kind }), r.error));
    return canonicalScalar(b.value.subarray(32)) !== undefined ? ok(signatureOf(NAME, b.value)) : err(invalidEncoding(signatureSubject(NAME), { kind: "ScalarRange" }));
  },
  publicKey: checkedPublicKey(NAME, (sk) => publicOf(sk)),
});

/** The public key of a secret scalar's bytes. */
const publicOf = (sk: Uint8Array): Uint8Array => mulBase(leToBig(sk)).toBytes();

/**
 * A signature by the secret `sk` over `m`, with 32 bytes of nonce randomness, all three the signer's own and checked.
 * Both hashes read `m`, the signer's one copy of the message: the multiplications may ask the host's generator to blind
 * them, which caller code can replace, and two messages under one nonce give the key away. A nonce of zero is refused
 * ({@link ZeroNonce}) before anything is multiplied: its signature would give the key away too, and this scheme's own
 * decoder refuses its `R`, the identity.
 */
function signWith(sk: Uint8Array, m: Uint8Array, randomness: Uint8Array): Result<Signature<typeof NAME>, ZeroNonce> {
  const k = hashToScalar(HN, randomness, sk, m);
  if (k === 0n) return ZERO_NONCE;
  const x = leToBig(sk);
  const r = mulBase(k).toBytes();
  const c = hashToScalar(H2, r, publicOf(sk), m);
  return ok(signatureOf(NAME, concat(r, scalarBytes(k + c * x))));
}

/** The refusals of `sign`'s arguments: the key (0), the message (1) and the nonce randomness (2). */
const NOT_A_KEY: Err<TypeMismatch> = Object.freeze(err(argumentType("signingKey", 0)));
const NOT_A_MESSAGE: Err<TypeMismatch> = Object.freeze(err(argumentType("bytes", 1)));
const NOT_RANDOMNESS: Err<TypeMismatch> = Object.freeze(err(argumentType("bytes", 2)));

/**
 * The caller's 32 bytes of nonce randomness, measured by their internal length and copied from their own memory (the
 * copy itself, no wrapper around it), or the refusal: `TypeMismatch` for what is not bytes, `InvalidEncoding` for
 * another length.
 */
function randomnessOf(x: unknown): Uint8Array | Err<CryptoRefusal> {
  const own = ownCopy(x, 32);
  if (own === undefined) return NOT_RANDOMNESS;
  const got = typeof own === "number" ? own : own.length;
  return typeof own !== "number" && got === 32 ? own : err(lengthError({ kind: "NonceRandomness" }, 32, got));
}

/**
 * Fresh nonce randomness from the host: nothing of the caller's to check, and a host with none refused as the
 * randomness `sign` takes (argument 2), what was thrown kept.
 */
const freshRandomness = (): Uint8Array | Err<TypeMismatch> => freshBytes(32, 2);

/**
 * A signature by `key` over `message` with the nonce randomness `randomness` reads from `given`, each checked in turn:
 * the key must be the scheme's (a copy of its bytes read), the message bytes (nothing read), then the caller's
 * randomness, if `source` is it; only then is the message copied, once, from its internal slots (`signedCopy`),
 * and only after that is the host's generator asked, if `source` is it. The functions are the module's own, made once:
 * a passing check allocates those copies and no wrapper or closure, and a nonce of zero is refused ({@link ZeroNonce}).
 */
function signChecked<E>(
  key: unknown,
  message: unknown,
  given: unknown,
  randomness: (x: unknown) => Uint8Array | Err<E>,
  source: RandomnessSource,
): Result<Signature<typeof NAME>, TypeMismatch | ZeroNonce | E> {
  const k = ownSigningKey(key, NAME);
  if (k === undefined) return NOT_A_KEY;
  if (bytesLength(message) === undefined) return NOT_A_MESSAGE;
  const checked = source === "Given" ? randomness(given) : undefined;
  if (checked !== undefined && !(checked instanceof Uint8Array)) return checked;
  const m = signedCopy(message);
  if (m === undefined) return NOT_A_MESSAGE;
  const r = checked ?? randomness(given);
  return r instanceof Uint8Array ? signWith(k, m, r) : r;
}

const verify = (kb: Uint8Array, message: Uint8Array, sb: Uint8Array): boolean => {
  const pk = element(kb);
  const r = element(sb.subarray(0, 32));
  const z = canonicalScalar(sb.subarray(32));
  if (pk === undefined || r === undefined || z === undefined) return false;
  const c = hashToScalar(H2, sb.subarray(0, 32), kb, message);
  return RPoint.BASE.multiplyUnsafe(z).equals(r.add(pk.multiplyUnsafe(c)));
};

export interface Ristretto255Scheme extends SchemeCodec<typeof NAME>, Verifier<typeof NAME>, SeedDerivation<typeof NAME> {
  /**
   * `k = Hn(randomness || sk || message)`: caller-supplied 32 bytes of nonce randomness (known answers, external RNGs).
   * Repeating them for another message no longer forces a repeated nonce, but they should still be fresh for each
   * signature. A nonce of zero, which no input is known to reach, is refused ({@link ZeroNonce}).
   */
  readonly sign: (key: SigningKey<typeof NAME>, message: Uint8Array, randomness: Uint8Array) => Result<Signature<typeof NAME>, CryptoRefusal>;
  /**
   * With fresh randomness from the host (`@noble/hashes` `randomBytes`); a host with none is the `TypeMismatch` of the
   * randomness `sign` takes (argument 2), what was thrown kept (core's `thrownCause`); a nonce of zero is refused, as
   * by `sign`.
   */
  readonly signRandom: (key: SigningKey<typeof NAME>, message: Uint8Array) => Result<Signature<typeof NAME>, TypeMismatch | ZeroNonce>;
}

export const ristretto255Schnorr: Ristretto255Scheme = Object.freeze({
  ...codec,
  sign: (key: SigningKey<typeof NAME>, message: Uint8Array, randomness: Uint8Array) => signChecked(key, message, randomness, randomnessOf, "Given"),
  signRandom: (key: SigningKey<typeof NAME>, message: Uint8Array) => signChecked(key, message, undefined, freshRandomness, "Host"),
  encodings: ENCODINGS,
  verify: checkedVerify(NAME, verifiedMessage, verify),
  verifyBytes: verifyBytesWith(codec, ENCODINGS, verifiedMessage, verify),
  /** `SHA-512(seed) mod L`, rejecting the (negligible) zero scalar. */
  fromSeed: (seed: Uint8Array) => {
    const s = sized({ kind: "RistrettoSeed" }, 32, seed);
    if (!s.ok) return s;
    const sk = codec.signingKey(scalarBytes(leToBig(sha512(s.value))));
    if (!sk.ok) return sk;
    const vk = codec.publicKey(sk.value);
    return vk.ok ? ok({ signing: sk.value, verifying: vk.value }) : vk;
  },
});
