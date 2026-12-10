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

/** Whether object `x` is itself a revoked Proxy (or a Proxy whose target, at any depth, is one). */
const revokedHere = (x: object): boolean => !attempt("arrayIsArray", Array.isArray, x).ok;

/** `x`'s prototype, as `Object.getPrototypeOf` gives it (a Proxy's trap, caller code, may answer). */
const prototypeOf = (x: object): object | null => Object.getPrototypeOf(x) as object | null;

/**
 * The most prototypes a guard walks, `Object.prototype` not counted: an object whose chain goes past it (far past any a
 * program builds by design, and endless when a Proxy's trap makes it so) is refused, since a link past it, never asked,
 * may be revoked.
 */
const MAX_PROTOTYPES = 4096;

/**
 * Whether `x` is a revoked Proxy (or a Proxy whose target, at any depth, is one), or reaches one through its
 * prototypes: an object a property read of which the engine may throw for. A field reader asks this before its first
 * read, so such an object is refused as a `TypeMismatch` instead of throwing from the engine (a read of a property `x`
 * lacks asks its prototypes, and throws at a revoked one though no caller code runs). The prototypes are walked as
 * `Object.getPrototypeOf` gives them, up to `Object.prototype` (whose own is fixed), and asked again once the walk is
 * done: a Proxy's `getPrototypeOf` trap, caller code the walk runs, may revoke a link already passed. A chain longer
 * than {@link MAX_PROTOTYPES} is answered `true` as well, unwalked past it: refused, never taken as safe. O(1) for an
 * object whose prototype is `Object.prototype` or `null`, and otherwise its chain's length, at most that bound.
 */
export function isRevokedProxy(x: unknown): boolean {
  if ((typeof x !== "object" || x === null) && typeof x !== "function") return false;
  if (revokedHere(x)) return true;
  const above = prototypeOf(x);
  if (above === null || above === Object.prototype) return revokedHere(x);
  const chain: object[] = [x];
  let p: object | null = above;
  // `x` itself, then at most MAX_PROTOTYPES prototypes
  for (; p !== null && p !== Object.prototype && chain.length <= MAX_PROTOTYPES; p = prototypeOf(p)) {
    if (revokedHere(p)) return true;
    chain.push(p);
  }
  // a link the walk stopped short of, never asked
  const unfinished = p !== null && p !== Object.prototype;
  return unfinished || chain.some(revokedHere);
}

/**
 * Whether `x` is an array a reader may take: {@link isArrayGuarded}, and not {@link isRevokedProxy}. An array whose
 * prototypes reach a revoked Proxy is refused as one that is not an array even when it has no item to read (an empty
 * one, whose items a reader never reads through the guard): every object whose prototypes reach one is refused alike
 * (`docs/specs/canonical-encoding.md` §1), whether or not a read would meet it. Every caller-facing reader of an array's
 * items asks this first. Its prototypes' walk may run a Proxy's `getPrototypeOf` trap, as every guarded read does; at
 * most {@link MAX_PROTOTYPES} links, and O(1) beyond `Array.prototype` for an ordinary array.
 */
export function isReadableArray(x: unknown): x is unknown[] {
  return isArrayGuarded(x) && !isRevokedProxy(x);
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
