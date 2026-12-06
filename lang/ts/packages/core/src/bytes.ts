/**
 * Caller bytes, read through `%TypedArray%.prototype`'s own getters (internal to this package): what a caller passes as
 * a `Uint8Array` may be another realm's, a `Buffer`, or a subclass whose `length`, `byteOffset`, `buffer`, accessors or
 * iterator are its own, so each is read from the array's internal slots, never from its properties.
 */

import { isArrayBufferBranded } from "./guard.js";

/** `%TypedArray%.prototype`, which every typed array's prototype inherits from. */
const typedArrayPrototype: object = Object.getPrototypeOf(Uint8Array.prototype) as object;

/** `%TypedArray%.prototype`'s own getter for `name`: it reads the array's internal slots, which nothing overrides. */
const typedArrayGetter = (name: PropertyKey): ((this: unknown) => unknown) | undefined =>
  Reflect.get(Object.getOwnPropertyDescriptor(typedArrayPrototype, name) ?? {}, "get") as ((this: unknown) => unknown) | undefined;

/** `Uint8Array.prototype`'s `Symbol.toStringTag` getter, from `%TypedArray%`: it reads an array's internal type name. */
const typedArrayName = typedArrayGetter(Symbol.toStringTag);
const typedArrayBuffer = typedArrayGetter("buffer");
const typedArrayOffset = typedArrayGetter("byteOffset");
const typedArrayLength = typedArrayGetter("length");

/**
 * Whether `x` is a `Uint8Array` (a `Buffer` included), from any realm, in O(1). It reads the typed array's internal
 * name through `%TypedArray%`'s own getter, which nothing can fake: unlike `instanceof`, it accepts another realm's
 * array and runs no Proxy trap, and unlike `Object.prototype.toString` or `constructor.name`, an object claiming the
 * name (by `Symbol.toStringTag`, or a renamed constructor) is not one.
 */
export function isBytes(x: unknown): x is Uint8Array {
  return typedArrayName === undefined ? x instanceof Uint8Array : typedArrayName.call(x) === "Uint8Array";
}

/**
 * `x` as a plain `Uint8Array` over the same memory, if it is bytes (see {@link isBytes}), in O(1). Its buffer, offset
 * and length are read through `%TypedArray%.prototype`'s own getters, from the array's internal slots: a subclass, or an
 * own property, that overrides `length`, `byteOffset` or `buffer` is not believed, and the view has no such overrides
 * (nor a `Buffer`'s methods). A detached or out-of-bounds array has length 0, and is read as empty.
 */
export function plainBytes(x: unknown): Uint8Array | undefined {
  if (!isBytes(x)) return undefined;
  if (typedArrayBuffer === undefined || typedArrayOffset === undefined || typedArrayLength === undefined) return x;
  const length = typedArrayLength.call(x) as number;
  return length === 0 ? new Uint8Array(0) : new Uint8Array(typedArrayBuffer.call(x) as ArrayBufferLike, typedArrayOffset.call(x) as number, length);
}

/**
 * `x`'s internal length, if it is bytes (see {@link isBytes}), in O(1) and with nothing allocated: read through
 * `%TypedArray%.prototype`'s own getter, never its `length` property. Code that reads only `x`'s indices up to this
 * length can use `x` itself without a view: a typed array's indexed reads go to its memory, and no subclass, own
 * property or prototype can change them (a detached or out-of-bounds array has length 0).
 */
export function bytesLength(x: unknown): number | undefined {
  if (!isBytes(x)) return undefined;
  const length: unknown = typedArrayLength?.call(x);
  return typeof length === "number" ? length : new Uint8Array(x).length;
}

/**
 * A fresh plain copy of caller bytes, or `undefined` if they are not bytes (see {@link isBytes}). The `Uint8Array`
 * constructor, given a typed array, copies from its internal slots in one block: a subclass's `length`, accessors or
 * iterator are never consulted. A detached or out-of-bounds array, which that constructor throws on, has length 0 (read
 * through `%TypedArray%.prototype`'s own getter) and is copied as empty. `slice` would not do: on a Node `Buffer` it
 * returns a view sharing memory.
 */
export function takeBytes(x: unknown): Uint8Array | undefined {
  if (!isBytes(x)) return undefined;
  return typedArrayLength?.call(x) === 0 ? new Uint8Array(0) : new Uint8Array(x);
}

/** `ArrayBuffer.prototype`'s own `resizable` getter (ES2024), read once when this module loads; absent in older engines. */
const arrayBufferResizable: unknown = Reflect.get(Object.getOwnPropertyDescriptor(ArrayBuffer.prototype, "resizable") ?? {}, "get");
const NO_ARGUMENTS: readonly unknown[] = Object.freeze([]);

/**
 * Whether `view`'s memory is this realm's own `ArrayBuffer`, unshared and not resizable (by the engine's brand check,
 * never a prototype, so no `SharedArrayBuffer`): memory whose length nothing changes while the SDK runs without calling
 * caller code, and which a host decoder (`TextDecoder`) takes as it is. Its bytes are another matter: the host's
 * asynchronous I/O (Node's `crypto.randomFill`, `fs.read`, a stream) writes such a buffer from another thread while
 * JavaScript runs, so only a reader that reads each byte once, in one pass, may read it in place ({@link onePassView}).
 */
export function isStableBuffer(view: Uint8Array): boolean {
  const buffer: unknown = typedArrayBuffer?.call(view);
  if (typeof buffer !== "object" || buffer === null || Object.getPrototypeOf(buffer) !== ArrayBuffer.prototype) return false;
  // a buffer's brand and resizability are fixed when it is made: one found stable once is stable for good, so its
  // later arguments take one WeakSet lookup instead of the brand checks
  if (STABLE.has(buffer)) return true;
  if (!isArrayBufferBranded(buffer)) return false;
  // an ArrayBuffer (brand-checked above), for which the getter only reads an internal slot
  const stable = typeof arrayBufferResizable !== "function" || Reflect.apply(arrayBufferResizable, buffer, NO_ARGUMENTS) === false;
  if (stable) STABLE.add(buffer);
  return stable;
}

/** The buffers {@link isStableBuffer} has found stable: held weakly, never keeping one alive. */
const STABLE = new WeakSet();

/** The bound of a caller byte argument with no length limit of its own (a message, data to hash). */
export const UNBOUNDED: number = Number.MAX_SAFE_INTEGER;

/**
 * **The boundary** through which public code turns a caller's byte argument into bytes it reads
 * (docs/specs/canonical-encoding.md section 1, "Caller bytes"): `x` measured by its internal length (one fixed-length
 * view of its memory, never its own `length`), refused past `max` without anything copied, and else one snapshot of
 * that view, a copy only this SDK holds, which every later read sees whatever any thread, the host's I/O or caller
 * code does to the caller's memory meanwhile. The result is `undefined` for what is not a `Uint8Array`, the length (a
 * number) for one longer than `max`, and else the copy, which internals read from then on, never the caller's object.
 */
export function ownCopy(x: unknown, max: number): Uint8Array | number | undefined {
  const view = plainBytes(x);
  if (view === undefined) return undefined;
  return view.length > max ? view.length : copyBytes(view);
}

/**
 * {@link ownCopy}'s one exception, for a reader that reads each byte at most once, in one pass, and runs no caller code
 * while it reads: bytes rendered as hexadecimal, and data to hash, whose reader (`hash.ts`'s `absorb`) may run caller
 * code between two pieces (a replaced method of noble's) and so reads the data's length again before each. It is measured as `ownCopy` measures it, and then read in
 * place when its memory is stable ({@link isStableBuffer}), nothing copied, and otherwise copied once (shared,
 * resizable or another realm's memory, whose length may change too). A write meanwhile (another thread, the host's
 * I/O) changes what that one pass reads, never two reads apart. Every other reader, and any that reads a byte twice
 * (a signer's nonce and challenge, a try-and-increment hash's tries, a decoder's check and its decoding), takes
 * `ownCopy`. A test lists every use, by file.
 */
export function onePassView(x: unknown, max: number): Uint8Array | number | undefined {
  const view = plainBytes(x);
  if (view === undefined) return undefined;
  if (view.length > max) return view.length;
  // an empty view is a fresh array of its own (plainBytes makes one): nothing in it can change
  return view.length === 0 || isStableBuffer(view) ? view : copyBytes(view);
}

/**
 * The first `n` bytes of `x` at most, copied once from one view of what was measured, or `undefined` for what is not a
 * `Uint8Array`: for a query compared with keys of at most `n - 1` bytes (a prefix, a range bound, a claimed key or
 * digest), whose bytes past the `n`th decide nothing, so a longer one is never copied whole.
 */
export function ownCopyPrefix(x: unknown, n: number): Uint8Array | undefined {
  const view = plainBytes(x);
  if (view === undefined) return undefined;
  return copyBytes(view.length > n ? view.subarray(0, n) : view);
}

/** A fresh copy of one of this package's own plain arrays (never a caller's: see {@link takeBytes}). */
export function copyBytes(bytes: Uint8Array): Uint8Array {
  return new Uint8Array(bytes);
}
