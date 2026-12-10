/**
 * Checks of what a caller passes past the types (from JavaScript, or a cast), made once at each public entry point, in
 * O(1) for each argument, before it is read: an argument of the wrong type is core's `TypeMismatch`, never a throw, an
 * argument read as another type, or (the reverted attempt's second regression) bytes read as empty. Past the check the
 * schemes work on plain, owned data. An exception from caller code (a getter, a Proxy's trap or handler, a source of
 * randomness) propagates unchanged: `docs/specs/canonical-encoding.md` §1, "Caller code".
 */
import { err, ok, type Err, type HostType, type Result, type TypeMismatch } from "@kd5ujc/dilf4s-core";
import { argumentType, attempt, isArrayLength, isReadableArray, isRevokedProxy, keepThrown, ownCopy, readGuarded, REVOKED, UNBOUNDED } from "@kd5ujc/dilf4s-core/internal";
import { randomBytes } from "@noble/hashes/utils.js";

/** Whether `x` may have its properties read: an object (a Proxy's `get` traps are the caller's own code). */
export const isObject = (x: unknown): x is object => ((typeof x === "object" && x !== null) || typeof x === "function") && !isRevokedProxy(x);

/**
 * A message to sign or verify, through core's byte boundary (`ownCopy`, unbounded: no scheme's spec bounds a message):
 * measured by its internal length and copied once, or `undefined` if it is not a `Uint8Array`. Every scheme reads that
 * snapshot, never the caller's memory: signing reads a message more than once (Ed25519 hashes it for the nonce and
 * again for the challenge, ristretto255 likewise, a VRF's try-and-increment once per try), and a caller's buffer,
 * even this realm's own unshared `ArrayBuffer`, can change between two reads: another thread writes shared memory, the
 * host's asynchronous I/O (Node's `crypto.randomFill`, `fs.read`, a stream) writes any buffer from another thread
 * while JavaScript runs, and caller code the SDK runs (a replaced host generator, which a blinded multiplication may
 * ask) can write it too. Two messages under one nonce give the key away.
 */
export function messageOf(x: unknown): Uint8Array | undefined {
  const b = ownCopy(x, UNBOUNDED);
  return typeof b === "number" ? undefined : b;
}

/**
 * A caller's array, the argument at `position`, read by index: `isReadableArray` first (a revoked Proxy, or an array
 * whose prototypes reach one, is refused; only a Proxy's `getPrototypeOf` trap may run), then its length once and each
 * item once, each given to `item`, whose first refusal is the result. What is not an array (or one revoked while it is
 * read) is refused as `expected` at `position`.
 */
export function readArray<T, E>(x: unknown, expected: HostType, position: number, item: (v: unknown, i: number) => Result<T, E>): Result<T[], E | TypeMismatch> {
  if (!isReadableArray(x)) return err(argumentType(expected, position));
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
 * {@link readArray} for a check that keeps nothing of the items: the same guards, each item read once by index and
 * given to `item`, whose first refusal (anything but `undefined`) is the result. Nothing is collected, so a call that
 * is refused costs no memory per item.
 */
export function readEach<E>(x: unknown, expected: HostType, position: number, item: (v: unknown, i: number) => E | undefined): Result<undefined, E | TypeMismatch> {
  if (!isReadableArray(x)) return err(argumentType(expected, position));
  const length: unknown = (x as readonly unknown[]).length;
  if (!isArrayLength(length)) return err(argumentType(expected, position));
  for (let i = 0; i < length; i++) {
    // guarded, as readArray's: an earlier read may have revoked the array
    const v: unknown = readGuarded(x, i);
    if (v === REVOKED) return err(argumentType(expected, position));
    const refused = item(v, i);
    if (refused !== undefined) return err(refused);
  }
  return EACH_READ;
}

const EACH_READ: Result<undefined, never> = Object.freeze({ ok: true, value: undefined });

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
 * `crypto.getRandomValues`), copied once (only the SDK holds them; anything but `n` bytes is no randomness), the SDK's
 * own source where a caller gives none; failing that, the refusal of the randomness
 * at argument `position` (a `TypeMismatch` of host type `randomness`: the source gave no bytes), made for this call and
 * keeping what was thrown under `randomBytes` (core's `thrownCause`).
 */
export function freshBytes(n: number, position: number): Uint8Array | Err<TypeMismatch> {
  const drawn = attempt("randomBytes", randomBytes, n);
  if (!drawn.ok) return err(keepThrown(argumentType("randomness", position), drawn.error));
  // one copy, through the boundary: what the host's generator filled, or gave back in its place, may be kept by a
  // replaced generator and written later; anything but exactly `n` bytes gave no randomness
  const own = ownCopy(drawn.value, n);
  return own instanceof Uint8Array && own.length === n ? own : err(argumentType("randomness", position));
}
