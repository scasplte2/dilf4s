/**
 * Checks of what a caller passes past the types (from JavaScript, or a cast), made once at each public entry point, in
 * O(1) for each argument, before it is read: an argument of the wrong type is core's `TypeMismatch`, never a throw or an
 * argument read as another type. Past the check the verifiers work on plain, owned data. An exception from caller code
 * (a getter, a Proxy's trap or handler, an iterator's methods) propagates unchanged: `docs/specs/canonical-encoding.md` §1, "Caller code".
 * Internal: not exported from the package.
 */
import { err, isValue, ok, type HostType, type Result, type TypeMismatch, type Value } from "@kd5ujc/dilf4s-core";
import { argumentType, bytesLength, close, isAlgorithm, isArrayGuarded, isArrayLength, isResult, isRevokedProxy, openWith, ownBytes, ownCopy, readGuarded, UNBOUNDED, readStep, REVOKED, walksAsArray } from "@kd5ujc/dilf4s-core/internal";
import type { HashAlgorithm } from "@kd5ujc/dilf4s-core";

// Each check names the argument it refuses by its position in the public call the caller made (from 0, a method's
// receiver not counted) and the host type the call takes there (core's `argumentType`): never what was given.

/**
 * `x` if it is a `Uint8Array` of exactly `width` bytes, through core's byte boundary (`ownBytes`: a view of stable
 * memory, or one copy); else its length, measured by its internal length with nothing copied (`bytesLength`); or
 * `undefined` for what is not bytes. For a fixed-width argument whose width a check refuses before any copy is made.
 */
export function exactBytes(x: unknown, width: number): Uint8Array | number | undefined {
  const n = bytesLength(x);
  return n === undefined || n !== width ? n : ownBytes(x, width);
}

/** {@link exactBytes} for bytes kept, or still in use while caller code runs: always one copy (`ownCopy`). */
export function exactCopy(x: unknown, width: number): Uint8Array | number | undefined {
  const n = bytesLength(x);
  return n === undefined || n !== width ? n : ownCopy(x, width);
}

/**
 * `x` through core's byte boundary within `max` bytes (`ownBytes`: measured by its internal length, a view of stable
 * memory or else one copy), or a refusal; past `max`, uncopied. For bytes read before any caller code runs again;
 * bytes kept, or in use while caller code runs, take `ownCopy`.
 */
export const bytesArg = (x: unknown, position: number): Result<Uint8Array, TypeMismatch> => {
  // bytes with no bound of their own (data to hash, to commit): the boundary refuses only what is not bytes
  const view = ownBytes(x, UNBOUNDED);
  return view === undefined || typeof view === "number" ? err(argumentType("bytes", position)) : ok(view);
};

let oversizedOf!: (length: number) => Oversized;
/** The key `measured` builds an {@link Oversized} with: this module's alone. */
const MEASURED: unique symbol = Symbol("dilf4s-proofs: a measured length");

/**
 * Bytes a caller passed that are longer than their field's bound: their length alone, never their bytes (they are
 * never copied). A class of its own, with a private brand, so the compiler keeps it apart from bytes: nothing that
 * hashes, compares, encodes or returns bytes takes one, and the only way from a {@link Measured} value to bytes is a
 * check that narrows it ({@link isMeasuredBytes}, {@link isSized}), made at the stage the specs pin for its size.
 */
export class Oversized {
  // true only for one `measured` made: a constructor called from outside (JavaScript can) builds one that is no
  // Oversized, and keeps no length of the caller's, so none can stand for bytes or carry another value
  readonly #oversized: boolean;
  readonly length: number;
  private constructor(key: typeof MEASURED, length: number) {
    this.#oversized = key === MEASURED;
    this.length = key === MEASURED ? length : 0;
    Object.freeze(this);
  }

  /** Whether `x` is one this module made: one private-brand check, and its mark. */
  static is(x: unknown): x is Oversized {
    return typeof x === "object" && x !== null && #oversized in x && x.#oversized;
  }

  static {
    oversizedOf = (length) => new Oversized(MEASURED, length);
  }
}
Object.freeze(Oversized);
Object.freeze(Oversized.prototype);

/**
 * A caller's bytes as the boundary measured them against a field's bound: the owned bytes, or an {@link Oversized}
 * for ones longer (never copied). The boundary refuses nothing past the bound: the oversized value flows on to the
 * check that refused such bytes before (a digest's size, a key's mode, a leaf's weight), at the stage the specs pin.
 * Both have a `length`, the bytes' own.
 */
export type Measured = Uint8Array | Oversized;

/** What core's boundary gives (bytes, or the length of bytes past the bound) as a {@link Measured} value. */
export const measured = (b: Uint8Array | number): Measured => (typeof b === "number" ? oversizedOf(b) : b);

/** Whether measured bytes are bytes (within their bound): the narrowing every use of them as bytes takes. */
export const isMeasuredBytes = (m: Measured): m is Uint8Array => !Oversized.is(m);

/** Whether measured bytes are bytes of exactly `size` (a digest of its profile's size). */
export const isSized = (m: Measured, size: number): m is Uint8Array => !Oversized.is(m) && m.length === size;

/** `x` if it is a canonical value made by core (`isValue`, one private-brand check: no Proxy trap runs). */
export const valueArg = (x: unknown, position: number): Result<Value, TypeMismatch> => (isValue(x) ? ok(x) : err(argumentType("value", position)));

/** `x` if it is a `bigint`, never converted. */
export const bigintArg = (x: unknown, position: number): Result<bigint, TypeMismatch> => (typeof x === "bigint" ? ok(x) : err(argumentType("integer", position)));

const INT64_MIN = -(1n << 63n);
const INT64_MAX = (1n << 63n) - 1n;

/**
 * `x` if it is a `bigint` in the signed 64-bit range, never converted: the reference's `Long`, which bounds the argument
 * by its type. Not a `bigint` is a `TypeMismatch` (`integer`); outside the range, one (`int64`).
 */
export const int64Arg = (x: unknown, position: number): Result<bigint, TypeMismatch> => {
  const n = bigintArg(x, position);
  return !n.ok || (n.value >= INT64_MIN && n.value <= INT64_MAX) ? n : err(argumentType("int64", position));
};

/** `x` if it is one of core's `HASH_ALGORITHMS`, compared with each name, never converted. */
export const algorithmArg = (x: unknown, position: number): Result<HashAlgorithm, TypeMismatch> => (isAlgorithm(x) ? ok(x) : err(argumentType("hashAlgorithm", position)));

/** Whether `x` may have its properties read: an object (a Proxy's `get` traps are the caller's own code). */
export const isObject = (x: unknown): x is object => ((typeof x === "object" && x !== null) || typeof x === "function") && !isRevokedProxy(x);

/**
 * A caller's array, read by index: `isArrayGuarded` first (no trap runs on a Proxy for it, and a revoked Proxy is refused), then its length once and
 * each item once, each given to `item`, whose first refusal is the result. An array that is none (or is revoked while
 * it is read) is refused as the argument at `position` that is not `expected`: the array itself, or the argument that
 * holds it. `bound`, when given, refuses the length (read once) before any item is read: an array with a size limit
 * is never walked past it.
 */
export function readArray<T, E>(x: unknown, expected: HostType, position: number, item: (v: unknown, i: number) => Result<T, E>, bound?: (length: number) => E | undefined): Result<T[], E | TypeMismatch> {
  if (!isArrayGuarded(x)) return err(argumentType(expected, position));
  const length: unknown = (x as readonly unknown[]).length;
  if (!isArrayLength(length)) return err(argumentType(expected, position));
  const outside = bound?.(length);
  if (outside !== undefined) return err(outside);
  return readArrayItems(x, expected, position, item, 0, length);
}

/** Reads a range of an array whose length has already been checked, refused as {@link readArray} refuses it. */
export function readArrayItems<T, E>(x: readonly unknown[], expected: HostType, position: number, item: (v: unknown, i: number) => Result<T, E>, start: number, end: number): Result<T[], E | TypeMismatch> {
  const out: T[] = [];
  for (let i = start; i < end; i++) {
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
 * A caller's pair `[a, b]`, if it is an array, for its reader to read by index, in order, once each: an item that is
 * bytes is copied before the next is read, since reading it (a getter, a Proxy's trap) may run caller code.
 */
export function readPair(x: unknown): readonly unknown[] | undefined {
  return isArrayGuarded(x) ? x : undefined;
}

/**
 * A caller's iterable, read once as `for...of` reads it (an array the intrinsic iterator walks is read by index), each
 * item folded into the state by `step`; the iterator is closed when `step` refuses an item or caller code throws while
 * one is read, as leaving `for...of` early closes it. What `for...of` throws a `TypeError` for (no iterator, a `next` or
 * a result not of the protocol's type) is a `TypeMismatch` of the argument at `position` instead: not an `iterable`, or
 * a step result that is not an object (`iteratorResult`).
 */
export function foldIterable<S, E>(x: unknown, position: number, init: S, step: (s: S, v: unknown, i: number) => Result<S, E>): Result<S, E | TypeMismatch> {
  if (!isResult(x)) return err(argumentType("iterable", position));
  const method: unknown = Reflect.get(x, Symbol.iterator);
  let state = init;
  if (walksAsArray(x, method)) {
    // a Proxy of an array walks as one, and may report any length: only one an array can have is read up to
    // each read guarded: the iterator method's read, or an item's, may have revoked the array (a Proxy's trap)
    const length: unknown = readGuarded(x, "length");
    if (!isArrayLength(length)) return err(argumentType("iterable", position));
    for (let i = 0; i < length; i++) {
      const v: unknown = readGuarded(x, i);
      if (v === REVOKED) return err(argumentType("iterable", position));
      const r = step(state, v, i);
      if (!r.ok) return r;
      state = r.value;
    }
    return ok(state);
  }
  const read = openWith<unknown>(x, method);
  if (read === undefined) return err(argumentType("iterable", position));
  let reading = false;
  try {
    for (let i = 0; ; i++) {
      const r = readStep(read.next());
      if (r === undefined) return err(argumentType("iteratorResult", position));
      if (r.done) return ok(state);
      const v: unknown = r.value;
      reading = true;
      const next = step(state, v, i);
      if (!next.ok) return next;
      state = next.value;
      reading = false;
    }
  } finally {
    if (reading) close(read);
  }
}

/** A caller's iterable, read as {@link foldIterable} reads it, each item checked by `item` and kept in order. */
export function readIterable<T, E>(x: unknown, position: number, item: (v: unknown, i: number) => Result<T, E>): Result<T[], E | TypeMismatch> {
  const out: T[] = [];
  const r = foldIterable(x, position, out, (o, v, i) => {
    const checked = item(v, i);
    if (!checked.ok) return checked;
    o.push(checked.value);
    return ok(o);
  });
  return r;
}
