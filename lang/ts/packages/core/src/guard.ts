/**
 * Questions put to a caller's object through an intrinsic that runs no caller code: whether it is an array, and whether
 * a buffer is an unshared `ArrayBuffer` ({@link isArrayBufferBranded}). `Array.isArray` throws a `TypeError` for a
 * revoked Proxy (or a Proxy whose target is one), and no other question can be put to such an object without the
 * engine throwing too: reading a property, its prototype or its keys all throw. Each intrinsic runs through core's
 * {@link attempt} (`foreign.ts`, the one sanctioned catch) under its closed tag, and nothing else is placed inside it,
 * so the throw it gives can only ever be the engine's own refusal, never a caller's exception. That refusal is the
 * question's answer (a revoked Proxy is no array; anything the getter refuses is no `ArrayBuffer`): it carries nothing
 * past its tag, so no refusal keeps it. An exception from caller code (a getter, a trap, a Proxy whose handler is
 * unusable) propagates, by the rule of `docs/specs/canonical-encoding.md` §1, "Caller code". Internal to this SDK,
 * through `@kd5ujc/dilf4s-core/internal`.
 */
import { attempt } from "./foreign.js";

/**
 * `Array.isArray(x)`, with a revoked Proxy (which no code can use) answered `false` instead of the engine's
 * `TypeError`: so every array entry point refuses it as the `TypeMismatch` it gives a non-array. O(1), no caller code
 * runs, and nothing is allocated but {@link attempt}'s result.
 */
export function isArrayGuarded(x: unknown): x is unknown[] {
  const is = attempt("arrayIsArray", Array.isArray, x);
  return is.ok && is.value;
}

/**
 * Whether `x` is a revoked Proxy (or a Proxy whose target, at any depth, is one): an object whose every property read
 * throws. A field reader asks this before its first read, so such an object is refused as a `TypeMismatch` instead of
 * throwing from the engine. O(1), no caller code runs.
 */
export function isRevokedProxy(x: unknown): boolean {
  if ((typeof x !== "object" || x === null) && typeof x !== "function") return false;
  return !attempt("arrayIsArray", Array.isArray, x).ok;
}

/**
 * What {@link readGuarded} gives for a read of an object that is now a revoked Proxy: a symbol of this module's own,
 * which no check of a caller's value accepts as a type the SDK takes. A reader that takes any value (a version, a
 * decoded value, a field handed to a codec) compares with it before keeping what it read.
 */
export const REVOKED: unique symbol = Symbol("dilf4s: a revoked Proxy");

/**
 * `o[key]`, read once (`Reflect.get`), or {@link REVOKED} when `o` is now a revoked Proxy: caller code an earlier read
 * ran (a getter, a Proxy's trap) may have revoked `o`, and the engine would throw a `TypeError` for the read. Every
 * read of a caller's object after its first check goes through this, so such an object is refused as a
 * `TypeMismatch`, never a throw. O(1): the guard's one `Array.isArray`, then the read, the only caller code it runs.
 */
export function readGuarded(o: object, key: PropertyKey): unknown {
  return isRevokedProxy(o) ? REVOKED : Reflect.get(o, key);
}

/**
 * `o`'s own enumerable string keys, in their order, as `Object.keys` gives them, or {@link REVOKED} when `o` is, or
 * becomes while its keys are read, a revoked Proxy: `Object.keys` asks each key's descriptor after the keys' trap, and
 * the engine throws for one asked of an object that trap (or an earlier descriptor's) revoked. Each descriptor is asked
 * after the guard; no getter runs.
 */
export function ownKeysGuarded(o: object): readonly string[] | typeof REVOKED {
  if (isRevokedProxy(o)) return REVOKED;
  const out: string[] = [];
  for (const key of Reflect.ownKeys(o)) {
    if (typeof key !== "string") continue;
    if (isRevokedProxy(o)) return REVOKED;
    if (Object.getOwnPropertyDescriptor(o, key)?.enumerable === true) out.push(key);
  }
  return out;
}

const NO_ARGUMENTS: readonly unknown[] = Object.freeze([]);

/** `ArrayBuffer.prototype`'s own `byteLength` getter, read once when this module loads. */
const arrayBufferByteLength: unknown = Reflect.get(Object.getOwnPropertyDescriptor(ArrayBuffer.prototype, "byteLength") ?? {}, "get");

/** That getter, called on `b`: made once, so a brand check allocates no closure. */
const byteLengthOf =
  typeof arrayBufferByteLength === "function" ? (b: object): unknown => Reflect.apply(arrayBufferByteLength, b, NO_ARGUMENTS) : undefined;

/**
 * Whether `x` is an `ArrayBuffer`, never a `SharedArrayBuffer`, by the engine's own brand check, which a prototype
 * cannot fake: `ArrayBuffer.prototype`'s `byteLength` getter throws a `TypeError` for anything else, a
 * `SharedArrayBuffer` given `ArrayBuffer.prototype` included. The getter runs no caller code (it reads internal slots),
 * so the throw {@link attempt} gives sees only that refusal, nothing else placed inside it. O(1), nothing allocated but
 * {@link attempt}'s result (the getter's argument list is one frozen array, its call made once).
 */
export function isArrayBufferBranded(x: unknown): boolean {
  if (byteLengthOf === undefined || typeof x !== "object" || x === null) return false;
  return attempt("arrayBufferByteLength", byteLengthOf, x).ok;
}
