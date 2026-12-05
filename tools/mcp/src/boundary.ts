/**
 * Where a caller's value meets an engine operation that can throw: reading an object's or an array's parts (which
 * throws once caller code has revoked a Proxy), and writing a value as JSON text (which throws for a bigint or a
 * cycle). Every read after an object's first check asks core's guard first, so an object that caller code (a trap) has
 * revoked meanwhile is answered, never thrown on; `JSON.stringify`, which has no form that does not throw, runs through
 * core's `attempt`, what it threw kept under its tag. An exception a caller's trap raises while it is read is the
 * caller's own, and propagates (`docs/specs/canonical-encoding.md` §1, "Caller code").
 */
import { err, ok, type Result, type Thrown } from "@kd5ujc/dilf4s-core";
import { attempt, isArrayLength, isRevokedProxy, readGuarded, REVOKED } from "@kd5ujc/dilf4s-core/internal";

/** Why an object's or an array's parts were not read: caller code revoked it while it was read, or it holds more than `max`. */
export type NoParts = { readonly kind: "Revoked" } | { readonly kind: "TooMany"; readonly max: number };

const REVOKED_PARTS: NoParts = Object.freeze({ kind: "Revoked" });

/**
 * `o`'s own enumerable string-keyed fields, in their order, at most `max`: each read once, through its descriptor, so
 * no getter runs (an accessor's value is `undefined`). `o` is an object; a revoked Proxy, or one revoked while it is
 * read, is `Revoked`.
 */
export function ownFields(o: object, max: number): Result<readonly (readonly [string, unknown])[], NoParts> {
  if (isRevokedProxy(o)) return err(REVOKED_PARTS);
  const out: (readonly [string, unknown])[] = [];
  for (const key of Reflect.ownKeys(o)) {
    if (typeof key !== "string") continue;
    // guarded: the keys' trap, or an earlier field's, may have revoked it
    if (isRevokedProxy(o)) return err(REVOKED_PARTS);
    const field = Object.getOwnPropertyDescriptor(o, key);
    if (field?.enumerable !== true) continue;
    if (out.length === max) return err({ kind: "TooMany", max });
    out.push([key, field.value]);
  }
  return ok(out);
}

/**
 * The elements of the array `a`, at most `max`: its length read once, then each element once, by index, never through
 * its iterator. A revoked Proxy, or one revoked while it is read, is `Revoked`; a length that is no array's (a Proxy's
 * trap may give anything) holds no elements.
 */
export function elementsOf(a: readonly unknown[], max: number): Result<readonly unknown[], NoParts> {
  const length: unknown = readGuarded(a, "length");
  if (length === REVOKED) return err(REVOKED_PARTS);
  if (!isArrayLength(length)) return ok([]);
  if (length > max) return err({ kind: "TooMany", max });
  const out: unknown[] = [];
  for (let i = 0; i < length; i++) {
    const x: unknown = readGuarded(a, i);
    if (x === REVOKED) return err(REVOKED_PARTS);
    out.push(x);
  }
  return ok(out);
}

/**
 * Why a value has no JSON text: `JSON.stringify` threw (a bigint, a cycle, or a `toJSON` or getter of the value's own),
 * what it threw kept; or it gave none (for `undefined`, a function or a symbol, or a `toJSON` giving one).
 */
export type NoJsonText = { readonly kind: "Threw"; readonly cause: Thrown<"jsonStringify"> } | { readonly kind: "NoText" };

const NO_TEXT: NoJsonText = Object.freeze({ kind: "NoText" });

/** `JSON.stringify` of `x`, which may throw, or give no text: called through core's `attempt` alone. */
const stringify = (x: unknown): string | undefined => JSON.stringify(x);

/** `x` as JSON text, or why it has none. */
export function jsonText(x: unknown): Result<string, NoJsonText> {
  const text = attempt("jsonStringify", stringify, x);
  if (!text.ok) return err({ kind: "Threw", cause: text.error });
  return text.value === undefined ? err(NO_TEXT) : ok(text.value);
}
