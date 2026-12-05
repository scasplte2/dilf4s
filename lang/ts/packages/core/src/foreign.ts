/**
 * The one place this repository's TypeScript catches. Some foreign calls (an engine intrinsic, a library such as
 * noble, the engine's JSON parser) signal what they refuse only by throwing, and have no form that does not throw:
 * {@link attempt} runs one such call and gives what it threw as a typed result, under the call's closed tag
 * ({@link ForeignCall}), kept whole (its identity, stack and chain), never read, rendered or compared by its text. The
 * ESLint config allows a catch in this file alone. An exception from caller code (a getter, a trap, a hand-made codec)
 * is never caught: only the foreign call is placed inside.
 *
 * What a call threw is the typed cause of the refusal it leads to: a refusal this SDK builds from one keeps it beside
 * the refusal, by the refusal's identity ({@link keepThrown}), so a refusal's wire shape is unchanged, and
 * {@link thrownCause} gives it back. Where a throw is the answer to the question asked (a brand check's `false`, a
 * verification's `false` for bytes that are no point, as the specification defines it), the answer is the outcome and
 * no refusal is made.
 *
 * Calls whose arguments are checked first, so that nothing they are given can make them throw, are not attempted. Nor
 * is the host's randomness, which noble draws for every secret-scalar multiplication (a public key, a signature) and
 * which is the default source of a mnemonic's entropy and a random signer's auxiliary bytes: `crypto.getRandomValues`
 * does not throw for the lengths asked on any engine this SDK supports (`engines`), and one a caller replaces is caller
 * code, whose exception propagates. A typed refusal for a failing host generator would need backend operations and
 * kinds the shared error schemas do not have.
 */
import { err, ok, type Result } from "./result.js";

/**
 * Each foreign call this repository's TypeScript makes that refuses what it is given only by throwing: a closed list,
 * one tag per call, so a kept cause names the call that threw it.
 *
 * - `arrayIsArray`: `Array.isArray`, which throws for a revoked Proxy (core's guard).
 * - `arrayBufferByteLength`: `ArrayBuffer.prototype`'s `byteLength` getter, which throws for anything but an unshared
 *   `ArrayBuffer` (core's guard).
 * - `secp256k1PointFromBytes`, `p256PointFromBytes`: noble's SEC1 point decoders (an x-coordinate lifted to a point
 *   included).
 * - `secp256k1SignSchnorr`: noble's BIP-340 signer; `secp256k1Bip340Nonce`: BIP-340's nonce, computed on noble's
 *   field and group to confirm a zero nonce.
 * - `ed25519PointFromBytes`, `ed25519EncodeToCurve`: noble's edwards25519 point decoder and RFC 9380 hasher.
 * - `ristretto255FromBytes`: noble's ristretto255 decoder.
 * - `bls12381G1FromBytes`, `bls12381G2FromBytes`, `bls12381G1TorsionFree`, `bls12381G2TorsionFree`,
 *   `bls12381Verify`, `bls12381VerifyBatch`: noble's BLS12-381 point decoders, subgroup checks and verifiers.
 * - `jsonParse`: the engine's `JSON.parse` (the MCP server's stdio framing).
 */
export type ForeignCall =
  | "arrayIsArray"
  | "arrayBufferByteLength"
  | "secp256k1PointFromBytes"
  | "p256PointFromBytes"
  | "secp256k1SignSchnorr"
  | "secp256k1Bip340Nonce"
  | "ed25519PointFromBytes"
  | "ed25519EncodeToCurve"
  | "ristretto255FromBytes"
  | "bls12381G1FromBytes"
  | "bls12381G2FromBytes"
  | "bls12381G1TorsionFree"
  | "bls12381G2TorsionFree"
  | "bls12381Verify"
  | "bls12381VerifyBatch"
  | "jsonParse";

/** What foreign call `call` threw, kept whole: TypeScript only, never on the wire, read, rendered or compared by text. */
export interface Thrown<C extends ForeignCall = ForeignCall> {
  readonly call: C;
  readonly thrown: unknown;
}

/**
 * `f()`, or `f(a)`, the one foreign call `call` names: its value, or what it threw under `call`'s closed tag. Nothing
 * but that call is placed inside: `f` is the call itself or a closure making only it, never caller code.
 */
export function attempt<C extends ForeignCall, V>(call: C, f: () => V): Result<V, Thrown<C>>;
export function attempt<C extends ForeignCall, A, V>(call: C, f: (a: A) => V, a: A): Result<V, Thrown<C>>;
export function attempt<C extends ForeignCall, V>(call: C, f: (a?: unknown) => V, a?: unknown): Result<V, Thrown<C>> {
  try {
    return ok(f(a));
  } catch (thrown) {
    return err(Object.freeze({ call, thrown }));
  }
}

/**
 * The cause each refusal built from a foreign call's throw keeps, by the refusal's identity: no property of a refusal
 * is read to find it, so its wire shape is unchanged and a foreign object's getter can neither run nor forge one.
 */
const kept = new WeakMap<object, Thrown>();

/**
 * `refusal`, with what a foreign call threw kept beside it as its cause. `refusal` is one the caller just built for this
 * throw alone, never a shared one. Internal to this SDK's packages.
 */
export function keepThrown<E extends object>(refusal: E, cause: Thrown): E {
  kept.set(refusal, cause);
  return refusal;
}

/**
 * What a foreign call threw for `refusal`, under the call's tag, when this SDK built `refusal` from that throw;
 * `undefined` for every other value (one with no foreign cause, a copy of a refusal, anything that is not one). Found by
 * `refusal`'s identity alone: no property of it is read, and no caller code runs.
 */
export function thrownCause(refusal: unknown): Thrown | undefined {
  return typeof refusal === "object" && refusal !== null ? kept.get(refusal) : undefined;
}
