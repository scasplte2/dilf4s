/**
 * Checks of what a caller passes past the types (from JavaScript, or a cast), made once at each public entry point, in
 * O(1) for each argument, before it is read: an argument of the wrong type is core's `TypeMismatch`, never a throw, an
 * argument read as another type, or (the reverted attempt's second regression) bytes read as empty. Past the check the
 * schemes work on plain, owned data. An exception from caller code (a getter, a Proxy's trap or handler, a source of
 * randomness) propagates unchanged: `docs/specs/canonical-encoding.md` §1, "Caller code".
 */
import { err, ok, type Err, type HostType, type Result, type TypeMismatch } from "@kd5ujc/dilf4s-core";
import { argumentType, attempt, isArrayGuarded, isArrayLength, isRevokedProxy, keepThrown, ownBytes, ownCopy, readGuarded, REVOKED, UNBOUNDED } from "@kd5ujc/dilf4s-core/internal";
import { randomBytes } from "@noble/hashes/utils.js";

/**
 * A message, through core's boundary as `read` takes it (`ownBytes`, or `ownCopy` for one copy always): a message to
 * sign or verify has no length bound in any scheme's spec.
 */
function messageBytes(x: unknown, read: typeof ownBytes): Uint8Array | undefined {
  const b = read(x, UNBOUNDED);
  return typeof b === "number" ? undefined : b;
}

/** Whether `x` may have its properties read: an object (a Proxy's `get` traps are the caller's own code). */
export const isObject = (x: unknown): x is object => ((typeof x === "object" && x !== null) || typeof x === "function") && !isRevokedProxy(x);

/**
 * Bytes to verify, through core's byte boundary (`ownBytes`, unbounded): measured by their internal length, then a view of stable
 * memory (this realm's own unshared, non-resizable `ArrayBuffer`) or else one copy, so a check that reads them more than
 * once reads one snapshot; `undefined` if they are not a `Uint8Array`.
 */
export const viewOf = (x: unknown): Uint8Array | undefined => messageBytes(x, ownBytes);

/**
 * Bytes to sign, through core's byte boundary (`ownBytes`, unbounded). Signing reads a message more than once (Ed25519 hashes it
 * for the nonce and again for the challenge, BIP-340 likewise): another thread rewriting it between the reads would
 * give two signatures with one nonce over two messages, which reveals the key. So memory another thread can write (a
 * `SharedArrayBuffer`, told apart by the engine's brand check, never by a prototype), a resizable buffer or another
 * realm's is copied once here; this realm's own unshared, fixed `ArrayBuffer` is read in place, and each signer reads
 * it once (noble's ECDSA hashes it first) or copies it before its first read (noble's BIP-340 and Ed25519, and this
 * package's Ed25519 and ristretto255), since a blinded multiplication between two reads may ask the host's generator, which caller code
 * can replace.
 */
export function signedOf(x: unknown): Uint8Array | undefined {
  return messageBytes(x, ownBytes);
}

/**
 * Bytes to sign, copied once, whatever memory they are in (core's `ownCopy`, unbounded): for a signer that asks the
 * host's generator, which caller code can replace, before its first read of the message.
 */
export const signedCopy = (x: unknown): Uint8Array | undefined => messageBytes(x, ownCopy);

/** {@link viewOf} as a `Result`: what is not bytes is the refusal of the argument at `position`. */
export const bytesArg = (x: unknown, position: number): Result<Uint8Array, TypeMismatch> => {
  const view = messageBytes(x, ownBytes);
  return view === undefined ? err(argumentType("bytes", position)) : ok(view);
};

/**
 * A caller's array, the argument at `position`, read by index: `isArrayGuarded` first (no trap runs on a Proxy for it,
 * and a revoked Proxy is refused), then its length once and each item once, each given to `item`, whose first refusal
 * is the result. What is not an array (or one revoked while it is read) is refused as `expected` at `position`.
 */
export function readArray<T, E>(x: unknown, expected: HostType, position: number, item: (v: unknown, i: number) => Result<T, E>): Result<T[], E | TypeMismatch> {
  if (!isArrayGuarded(x)) return err(argumentType(expected, position));
  const length: unknown = (x as readonly unknown[]).length;
  if (!isArrayLength(length)) return err(argumentType(expected, position));
  const out: T[] = [];
  for (let i = 0; i < length; i++) {
    // guarded: an earlier read (the length's, an item's: a Proxy's trap) may have revoked the array
    const v: unknown = readGuarded(x, i);
    if (v === REVOKED) return err(argumentType(expected, position));
    const r = item(v, i);
    if (!r.ok) return r;
    out.push(r.value);
  }
  return ok(out);
}

/**
 * `r`, the result of a check that takes the argument it refuses first (a scheme's decoder, a key's method), as the call
 * that delegated to it refuses: an argument refusal names the argument at `position` of the caller's own call. Any
 * other refusal is passed on as it is.
 */
export function movedTo<T, E extends { readonly kind: string }>(r: Result<T, E>, position: number): Result<T, E | TypeMismatch> {
  if (r.ok) return r;
  const e: E | TypeMismatch = r.error;
  return isTypeMismatch(e) && e.reason.kind === "ArgumentType" ? err(argumentType(e.reason.expected, position, e.reason.element)) : r;
}

/** Whether a refusal of this package's is core's `TypeMismatch`: no family of this package's has that kind. */
const isTypeMismatch = (e: { readonly kind: string }): e is TypeMismatch => e.kind === "TypeMismatch";

/** A verdict without an allocation: the two successes of a boolean check, shared and frozen. */
export const TRUE: Result<boolean, never> = Object.freeze({ ok: true, value: true });
export const FALSE: Result<boolean, never> = Object.freeze({ ok: true, value: false });
/** The shared result of a boolean verdict. */
export const verdict = (b: boolean): Result<boolean, never> => (b ? TRUE : FALSE);

/**
 * Where a signer's randomness comes from: the caller's argument (`Given`), checked in O(1) with the other arguments
 * before the message is read, running no caller code; or the host's generator (`Host`), asked only once the message is
 * the signer's own (copied, or hashed), since caller code can replace the generator and rewrite the message as it runs.
 */
export type RandomnessSource = "Given" | "Host";

/**
 * `n` fresh bytes of the host's randomness (`@noble/hashes` `randomBytes`, which throws where the host has no
 * `crypto.getRandomValues`), the SDK's own source where a caller gives none; failing that, the refusal of the randomness
 * at argument `position` (a `TypeMismatch` of host type `randomness`: the source gave no bytes), made for this call and
 * keeping what was thrown under `randomBytes` (core's `thrownCause`).
 */
export function freshBytes(n: number, position: number): Uint8Array | Err<TypeMismatch> {
  const drawn = attempt("randomBytes", randomBytes, n);
  return drawn.ok ? drawn.value : err(keepThrown(argumentType("randomness", position), drawn.error));
}
