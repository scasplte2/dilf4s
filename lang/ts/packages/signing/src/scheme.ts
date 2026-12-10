/**
 * The capabilities every signature scheme offers (Scala `SchemeCodec`, `PublicKeyOf`, `Verifier`, `SeedDerivation`).
 *
 * Every function of a scheme checks what a caller passes past the types once, in O(1) per argument, before reading
 * it: an argument of the wrong type is core's `TypeMismatch` (internal/check.ts), never a throw, never bytes read as
 * empty, and never a verdict. A key or signature must be one this package made for the scheme at hand (a private-brand
 * check, then its scheme): a key of another scheme is refused, not verified under rules it was not decoded by.
 */
import { err, ok, type Err, type Result, type TypeMismatch } from "@kd5ujc/dilf4s-core";
import { argumentType, bytesLength, ownCopy } from "@kd5ujc/dilf4s-core/internal";

import { lengthError, signatureSubject, verifyingKeySubject, type CryptoError, type CryptoSubject, type SigningScheme } from "./errors.js";
import { ownSignature, ownSigningKey, ownVerifyingKey, Signature, SigningKey, VerifyingKey, type KeyPair, type SchemeName } from "./keys.js";
import { messageOf, movedTo, verdict } from "./internal/check.js";
import { INTERNAL } from "./internal/token.js";

/** A scheme's refusal, or an argument of the wrong type. */
export type CryptoRefusal = CryptoError | TypeMismatch;

/** Validating decoders: a wrong length is `InvalidEncoding`; a key failing the scheme's rules is `InvalidKey`. */
export interface SchemeCodec<S extends SchemeName> {
  readonly name: S;
  /** A signing key from its encoding, measured by its internal length and copied; non-bytes are a `TypeMismatch`. */
  readonly signingKey: (bytes: Uint8Array) => Result<SigningKey<S>, CryptoRefusal>;
  /** A verifying key from its encoding, as `signingKey` reads it. */
  readonly verifyingKey: (bytes: Uint8Array) => Result<VerifyingKey<S>, CryptoRefusal>;
  /** A signature from its encoding, as `signingKey` reads it. */
  readonly signature: (bytes: Uint8Array) => Result<Signature<S>, CryptoRefusal>;
  /** The verifying key of a signing key; one that is not this scheme's `SigningKey` is a `TypeMismatch`. */
  readonly publicKey: (key: SigningKey<S>) => Result<VerifyingKey<S>, TypeMismatch>;
}

/**
 * Verification of decoded values, and over raw encodings (`conformance.md` section 5's order, see `verifyBytesWith`). A
 * message, key or signature of the wrong type is a `TypeMismatch`, never `false` and never `true`.
 */
export interface Verifier<S extends SchemeName, M = Uint8Array> {
  /** The widths of the scheme's verifying keys and signatures, each of which measures raw bytes ({@link Encoding.measure}). */
  readonly encodings: Encodings;
  /** The verdict over a decoded key and signature of this scheme. */
  readonly verify: (key: VerifyingKey<S>, message: M, signature: Signature<S>) => Result<boolean, TypeMismatch>;
  /**
   * The verdict over raw encodings, the message's bytes included: every argument's type, then the key's, the message's
   * and the signature's widths, then the key's rules, then the signature's.
   */
  readonly verifyBytes: (key: Uint8Array, message: Uint8Array, signature: Uint8Array) => Result<boolean, CryptoRefusal>;
}

/** Deterministic key derivation from a 32-byte seed (`signing.md` section 1.7). */
export interface SeedDerivation<S extends SchemeName> {
  /** The key pair of a seed; a seed that is not a `Uint8Array` is a `TypeMismatch`. */
  readonly fromSeed: (seed: Uint8Array) => Result<KeyPair<S>, CryptoRefusal>;
}

export const signingKeyOf = <S extends SchemeName>(scheme: S, bytes: Uint8Array): SigningKey<S> =>
  new SigningKey(INTERNAL, scheme, bytes);
export const verifyingKeyOf = <S extends SchemeName>(scheme: S, bytes: Uint8Array): VerifyingKey<S> =>
  new VerifyingKey(INTERNAL, scheme, bytes);
export const signatureOf = <S extends SchemeName>(scheme: S, bytes: Uint8Array): Signature<S> => new Signature(INTERNAL, scheme, bytes);

/**
 * The caller's bytes as a fresh copy, if they are a `Uint8Array` of the expected length: measured by their internal
 * length before anything is copied (bytes of another length are refused unread), then copied once from their own
 * memory, so the bytes a decoder validates are the bytes it keeps, whatever another thread or a subclass does.
 */
export function sized(subject: CryptoSubject, expected: number, bytes: Uint8Array, position = 0): Result<Uint8Array, CryptoRefusal> {
  // measured before it is copied: bytes longer are refused uncopied, shorter ones once copied (they are short)
  const own = ownCopy(bytes, expected);
  if (own === undefined) return err(argumentType("bytes", position));
  const got = typeof own === "number" ? own : own.length;
  return typeof own !== "number" && got === expected ? ok(own) : err(lengthError(subject, expected, got));
}

/**
 * How a verification reads its message: `read` gives the message as the scheme checks it, or `undefined` when it is
 * not of its type, refused then as `refusal`: the message is argument 1 of every call that reads one (`sign`, `verify`,
 * `verifyBytes`). Nothing is allocated for a message that passes but what `read` makes.
 */
export interface MessageReader<M> {
  readonly read: (m: unknown) => M | undefined;
  readonly refusal: TypeMismatch;
}

/** A message to verify, copied once (see `messageOf`); what is not a `Uint8Array` is a `TypeMismatch`. */
export const verifiedMessage: MessageReader<Uint8Array> = Object.freeze({ read: messageOf, refusal: argumentType("bytes", 1) });

/** A fixed-width encoding: the subject a refusal of another width names, and the width. Made only by this package. */
export interface Encoding {
  readonly subject: CryptoSubject;
  readonly width: number;
  /**
   * Whether `bytes` are of this width, measured by their internal length and none of them read (Scala
   * `SchemeCodec.verifyingKeyWidth` and `signatureWidth`): another width is `InvalidEncoding` naming the subject, and
   * what is not a `Uint8Array` is a `TypeMismatch` of argument 0. A check of several encodings measures each before any
   * is decoded, as `conformance.md` section 5 orders a call's faults.
   */
  readonly measure: (bytes: unknown) => Result<undefined, CryptoRefusal>;
}

/** A scheme's verifying-key and signature encodings, as the scheme its refusals name reads them. */
export interface Encodings {
  readonly verifyingKey: Encoding;
  readonly signature: Encoding;
}

export const encodingsOf = (scheme: SigningScheme, verifyingKey: number, signature: number): Encodings =>
  Object.freeze({
    verifyingKey: encodingOf(Object.freeze(verifyingKeySubject(scheme)), verifyingKey),
    signature: encodingOf(Object.freeze(signatureSubject(scheme)), signature),
  });

const MEASURED: Result<undefined, never> = Object.freeze(ok(undefined));
const NOT_BYTES: Result<never, TypeMismatch> = Object.freeze(err(argumentType("bytes", 0)));

/** The encoding of `subject` and `width`, frozen with its own `measure`: no caller's descriptor reaches the check. */
export function encodingOf(subject: CryptoSubject, width: number): Encoding {
  const e: Encoding = Object.freeze({
    subject,
    width,
    measure: Object.freeze((bytes: unknown): Result<undefined, CryptoRefusal> => {
      const length = bytesLength(bytes);
      if (length === undefined) return NOT_BYTES;
      return misfit(e, length) ?? MEASURED;
    }),
  });
  return e;
}

/** A raw message: read as `verifiedMessage` reads it, and measured against `encoding` where its scheme fixes one. */
export interface RawMessages extends MessageReader<Uint8Array> {
  readonly encoding?: Encoding;
}

/** Bytes of a fixed width: `undefined` when they are, else the refusal of their width. */
const misfit = (e: Encoding, actual: number): Result<never, CryptoError> | undefined =>
  actual === e.width ? undefined : err(lengthError(e.subject, e.width, actual));


/** A verification over the scheme's key, message and signature bytes, each already checked. */
export type RawVerify<M> = (key: Uint8Array, message: M, signature: Uint8Array) => boolean;

/**
 * `verify` for a scheme: the key and signature must be this scheme's (a copy of their bytes is read, as `keys.ts` gives
 * no instance's own), and the message is read by `messages`. A refusal is a shared constant, the verdict one of two
 * shared results; a passing check allocates the two copies and the message's, where `messages` makes one.
 */
export function checkedVerify<S extends SchemeName, M>(
  scheme: S,
  messages: MessageReader<M>,
  raw: RawVerify<M>,
): (key: VerifyingKey<S>, message: unknown, signature: Signature<S>) => Result<boolean, TypeMismatch> {
  // shared refusals, frozen: one a caller changed would answer every later call
  const notKey = Object.freeze(err(argumentType("verifyingKey", 0)));
  const notSignature = Object.freeze(err(argumentType("signature", 2)));
  const notMessage = Object.freeze(err(messages.refusal));
  return (key, message, signature) => {
    const k = ownVerifyingKey(key, scheme);
    if (k === undefined) return notKey;
    const s = ownSignature(signature, scheme);
    if (s === undefined) return notSignature;
    const m = messages.read(message);
    return m === undefined ? notMessage : verdict(raw(k, m, s));
  };
}

/**
 * Composes the decoders with a raw verification. A call with several faults is refused for the first in
 * `conformance.md` section 5's order: every argument's type in argument order, then the key's, the message's (where
 * `messages` fixes its width) and the signature's widths, measured, none of their bytes read, then the key's rules
 * (its point), then the signature's.
 */
export function verifyBytesWith<S extends SchemeName>(
  codec: SchemeCodec<S>,
  encodings: Encodings,
  messages: RawMessages,
  raw: RawVerify<Uint8Array>,
): (key: Uint8Array, message: unknown, signature: Uint8Array) => Result<boolean, CryptoRefusal> {
  const notKey = Object.freeze(err(argumentType("bytes", 0)));
  const notMessage = Object.freeze(err(messages.refusal));
  const notSignature = Object.freeze(err(argumentType("bytes", 2)));
  return (key, message, signature) => {
    const keyLength = bytesLength(key);
    if (keyLength === undefined) return notKey;
    // measured in O(1), unread: the message, of any length, is copied only once every cheaper check has passed
    const messageLength = bytesLength(message);
    if (messageLength === undefined) return notMessage;
    const signatureLength = bytesLength(signature);
    if (signatureLength === undefined) return notSignature;
    const width =
      misfit(encodings.verifyingKey, keyLength) ??
      (messages.encoding === undefined ? undefined : misfit(messages.encoding, messageLength)) ??
      misfit(encodings.signature, signatureLength);
    if (width !== undefined) return width;
    const k = codec.verifyingKey(key);
    if (!k.ok) return k;
    // the signature's decoder takes it first: here it is argument 2
    const s = movedTo(codec.signature(signature), 2);
    if (!s.ok) return s;
    const m = messages.read(message);
    if (m === undefined) return notMessage;
    // the snapshot's width, which a resizable buffer may have changed since it was measured
    const snapshotWidth = messages.encoding === undefined ? undefined : misfit(messages.encoding, m.length);
    if (snapshotWidth !== undefined) return snapshotWidth;
    // the decoded key and signature are this scheme's own: their bytes are read, never copied again
    const kb = ownVerifyingKey(k.value, codec.name);
    const sb = ownSignature(s.value, codec.name);
    if (kb === undefined) return err(argumentType("verifyingKey", 0));
    return sb === undefined ? err(argumentType("signature", 2)) : verdict(raw(kb, m, sb));
  };
}

/** `publicKey` for a scheme: the key must be this scheme's `SigningKey`; `of` maps its own bytes to the public key's. */
export function checkedPublicKey<S extends SchemeName>(scheme: S, of: (secret: Uint8Array) => Uint8Array): (key: SigningKey<S>) => Result<VerifyingKey<S>, TypeMismatch> {
  const notKey = Object.freeze(err(argumentType("signingKey", 0)));
  return (key) => {
    const k = ownSigningKey(key, scheme);
    return k === undefined ? notKey : ok(verifyingKeyOf(scheme, of(k)));
  };
}

/**
 * `sign` for a scheme: the key must be this scheme's `SigningKey` (a copy of its bytes read, as `keys.ts` gives no
 * instance's own), and the message is copied once (see `messageOf`): the two allocations a passing check makes.
 */
export function checkedSign<S extends SchemeName, E = never>(
  scheme: S,
  raw: (secret: Uint8Array, message: Uint8Array) => Uint8Array | Err<E>,
): (key: SigningKey<S>, message: Uint8Array) => Result<Signature<S>, TypeMismatch | E> {
  const notKey = Object.freeze(err(argumentType("signingKey", 0)));
  const notMessage = Object.freeze(err(argumentType("bytes", 1)));
  return (key, message) => {
    const k = ownSigningKey(key, scheme);
    if (k === undefined) return notKey;
    const m = messageOf(message);
    if (m === undefined) return notMessage;
    // the signer's bytes, or its own refusal once the arguments passed (a scheme's backend failure)
    const signed = raw(k, m);
    return signed instanceof Uint8Array ? ok(signatureOf(scheme, signed)) : signed;
  };
}

/** Seed derivation for schemes whose secret key is the seed itself (validated by the codec). */
export function seedIsKey<S extends SchemeName>(codec: SchemeCodec<S>): SeedDerivation<S> {
  return {
    fromSeed: (seed) => {
      const sk = codec.signingKey(seed);
      if (!sk.ok) return sk;
      const vk = codec.publicKey(sk.value);
      return vk.ok ? ok({ signing: sk.value, verifying: vk.value }) : vk;
    },
  };
}
