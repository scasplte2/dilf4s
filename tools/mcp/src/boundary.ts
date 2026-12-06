/**
 * Where a caller's value meets an engine operation that can throw: reading an object's or an array's parts (which
 * throws once caller code has revoked a Proxy), and writing a value as JSON text (which throws for a bigint or a
 * cycle). Every read after an object's first check asks core's guard first, so an object that caller code (a trap) has
 * revoked meanwhile is answered, never thrown on; `JSON.stringify`, which has no form that does not throw, runs through
 * core's `attempt`, what it threw kept under its tag. An exception a caller's trap raises while it is read is the
 * caller's own, and propagates (`docs/specs/canonical-encoding.md` §1, "Caller code").
 */
import { err, ok, type Result, type Thrown } from "@kd5ujc/dilf4s-core";
import { attempt, isArrayGuarded, isArrayLength, isRevokedProxy, readGuarded, REVOKED } from "@kd5ujc/dilf4s-core/internal";

/** Why an object's or an array's parts were not read: caller code revoked it while it was read, or it holds more than `max`. */
export type NoParts = { readonly kind: "Revoked" } | { readonly kind: "TooMany"; readonly max: number };

/**
 * Why the values `JSON.stringify` reads from an object or an array were not read: as {@link NoParts}, or `Unfinished`,
 * its prototypes going past the bound core's guard walks, so what `JSON.stringify` reads through them (a hole, a
 * `toJSON`) cannot be counted.
 */
export type NoElements = NoParts | { readonly kind: "Unfinished" };

const REVOKED_PARTS: NoParts = Object.freeze({ kind: "Revoked" });
const UNFINISHED: NoElements = Object.freeze({ kind: "Unfinished" });

/** An object's own string-keyed property, read once through its descriptor: its value (an accessor's is `undefined`), and whether it is enumerable. */
export interface OwnProperty {
  readonly key: string;
  readonly value: unknown;
  readonly enumerable: boolean;
}

/** Which of an object's own string-keyed properties a read takes: the enumerable ones, or all. */
type Taken = "Enumerable" | "All";

/**
 * `o`'s own string-keyed properties that `taken` names, in their order, at most `max`: each read once, through its
 * descriptor, so no getter runs. `o` is an object; a revoked Proxy, or one revoked while it is read, is `Revoked`.
 */
function ownOf(o: object, max: number, taken: Taken): Result<OwnProperty[], NoParts> {
  if (isRevokedProxy(o)) return err(REVOKED_PARTS);
  const out: OwnProperty[] = [];
  for (const key of Reflect.ownKeys(o)) {
    if (typeof key !== "string") continue;
    // guarded: the keys' trap, or an earlier property's, may have revoked it
    if (isRevokedProxy(o)) return err(REVOKED_PARTS);
    const property = Object.getOwnPropertyDescriptor(o, key);
    if (property === undefined) continue;
    const enumerable = property.enumerable === true;
    if (!enumerable && taken === "Enumerable") continue;
    if (out.length === max) return err({ kind: "TooMany", max });
    out.push({ key, value: property.value, enumerable });
  }
  return ok(out);
}

/** `o`'s own enumerable string-keyed fields, read as {@link ownOf} reads them, at most `max`. */
export function ownFields(o: object, max: number): Result<readonly (readonly [string, unknown])[], NoParts> {
  const fields = ownOf(o, max, "Enumerable");
  return fields.ok ? ok(fields.value.map((f) => [f.key, f.value] as const)) : fields;
}

/** All of `o`'s own string-keyed properties, enumerable or not, read as {@link ownOf} reads them, at most `max`. */
export function ownProperties(o: object, max: number): Result<readonly OwnProperty[], NoParts> {
  return ownOf(o, max, "All");
}

/** Whether `x` is itself a revoked Proxy: the guard's one question, of one object alone (core's `attempt`, O(1)). */
const revokedHere = (x: object): boolean => !attempt("arrayIsArray", Array.isArray, x).ok;

/** The most prototypes a hole is looked up through, `Object.prototype` not counted: core's guard's own bound. */
const MAX_LINKS = 4096;

/** Why an object's prototypes were not read whole: a link is a revoked Proxy, or there are more than {@link MAX_LINKS}. */
type NoChain = "Revoked" | "Unfinished";

/**
 * `a`'s prototypes, nearest first, each asked once (`Object.getPrototypeOf`; a Proxy's trap may answer), up to `null`,
 * `Object.prototype` among them but not counted, as core's guard counts: or why they were not read whole. A chain past
 * {@link MAX_LINKS} (a trap can make one endless) is `Unfinished`: a link past the bound, never asked, may hold data.
 */
function prototypesOf(a: object): readonly object[] | NoChain {
  const out: object[] = [];
  let counted = 0;
  for (let p: object | null = a; p !== null; ) {
    if (revokedHere(p)) return "Revoked";
    const up = Object.getPrototypeOf(p) as object | null;
    if (up !== null && up !== Object.prototype) counted += 1;
    if (counted > MAX_LINKS) return "Unfinished";
    if (up !== null) out.push(up);
    p = up;
  }
  return out;
}

/**
 * What `JSON.stringify` reads for index `i` of an array without an own slot there: the first of `chain`'s data
 * properties `i` (an accessor's value is `undefined`, never run), or `undefined`; `REVOKED` when a link is now revoked.
 */
function inheritedSlot(chain: readonly object[], i: number): unknown {
  for (const p of chain) {
    if (revokedHere(p)) return REVOKED;
    const found = Object.getOwnPropertyDescriptor(p, i);
    if (found !== undefined) return found.value;
  }
  return undefined;
}

/**
 * Why core's guard refused `o`, failing closed: `Revoked` only when a second walk ({@link prototypesOf}) itself finds a
 * revoked link; `Unfinished` otherwise, the second walk past the bound, or finished short of it (a `getPrototypeOf`
 * trap may answer the guard's walk and this one differently).
 */
const refusalOf = (o: object): NoElements => (prototypesOf(o) === "Revoked" ? REVOKED_PARTS : UNFINISHED);

/**
 * The elements of the array `a`, at most `max`, as `JSON.stringify` reads them: its length read once, then each slot
 * once, by index, through its descriptor, never through its iterator, so no getter runs (an accessor's slot holds
 * `undefined`). A hole is read as `JSON.stringify` reads it, through `a`'s prototypes (read once, at the first hole), so
 * data a prototype holds there is counted too; a hole whose prototypes go past core's guard's bound is `Unfinished`. A
 * revoked Proxy, or one revoked while it is read, is `Revoked`; a length that is no array's (a Proxy's trap may give
 * anything) holds no elements.
 */
export function elementsOf(a: readonly unknown[], max: number): Result<readonly unknown[], NoElements> {
  const length: unknown = readGuarded(a, "length");
  if (length === REVOKED) return err(refusalOf(a));
  if (!isArrayLength(length)) return ok([]);
  if (length > max) return err({ kind: "TooMany", max });
  const out: unknown[] = [];
  let chain: readonly object[] | NoChain | undefined;
  for (let i = 0; i < length; i++) {
    // guarded: the length's read, or an earlier slot's (a Proxy's trap), may have revoked it
    if (isRevokedProxy(a)) return err(refusalOf(a));
    const own = Object.getOwnPropertyDescriptor(a, i);
    if (own !== undefined) {
      out.push(own.value);
      continue;
    }
    chain ??= prototypesOf(a);
    if (chain === "Unfinished") return err(UNFINISHED);
    const inherited = chain === "Revoked" ? REVOKED : inheritedSlot(chain, i);
    if (inherited === REVOKED) return err(REVOKED_PARTS);
    out.push(inherited);
  }
  return ok(out);
}

/**
 * The values of `o`'s own enumerable fields, at most `max`, as {@link ownFields} reads them: `Unfinished` in place of
 * `Revoked` when `o`'s prototypes go past core's guard's bound.
 */
export function fieldValuesOf(o: object, max: number): Result<readonly unknown[], NoElements> {
  const fields = ownOf(o, max, "Enumerable");
  if (fields.ok) return ok(fields.value.map((f) => f.value));
  switch (fields.error.kind) {
    case "Revoked":
      return err(refusalOf(o));
    case "TooMany":
      return err(fields.error);
  }
}

/** Whether `o` has its own `key`, asked once, guarded: an earlier question's trap may have revoked it. */
const hasOwnGuarded = (o: object, key: string): boolean => !isRevokedProxy(o) && Object.hasOwn(o, key);

/**
 * The id a reply to `m` can name, or none: `m` is an object, no array, whose own `id` is a data property holding a
 * string or a safe integer (an accessor's is never run, and names nothing), and it names a method or, naming none, is
 * no response (it has neither `result` nor `error` of its own). Each part is asked once, guarded, and no getter runs.
 * The one rule for every message answered before the SDK sees it: the stdio transport's `InvalidRequest`, and each
 * request admission answers itself.
 */
export function replyId(m: unknown): string | number | undefined {
  if (typeof m !== "object" || m === null || isRevokedProxy(m) || isArrayGuarded(m)) return undefined;
  const response = hasOwnGuarded(m, "result") || hasOwnGuarded(m, "error");
  if (response && !hasOwnGuarded(m, "method")) return undefined;
  // guarded: a trap the questions above ran may have revoked it
  const id: unknown = isRevokedProxy(m) ? undefined : Object.getOwnPropertyDescriptor(m, "id")?.value;
  return typeof id === "string" || (typeof id === "number" && Number.isSafeInteger(id)) ? id : undefined;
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

/** The engine's `JSON.rawJSON` (Node 21 and later), read once: a value `JSON.stringify` writes as its text. */
const rawJson: unknown = Reflect.get(JSON, "rawJSON");

/** The engine's `JSON.isRawJSON`, read once. */
const isRawJson: unknown = Reflect.get(JSON, "isRawJSON");

/** Whether `x` is a raw JSON value (`JSON.rawJSON`'s): an object that `JSON.stringify` writes as a number's text. */
export const isRawJsonValue = (x: unknown): boolean => typeof isRawJson === "function" && Reflect.apply(isRawJson, JSON, [x]) === true;

/**
 * A number `JSON.parse` read, as data that writes as its own text: the number when `JSON.stringify` writes it as that
 * text, else `JSON.rawJSON` of the text (an integer past 2^53, a decimal a double does not hold), never a rounded one.
 * Without the engine's `JSON.rawJSON`, or the source text it gives a reviver, the number.
 */
function ownDigits(_key: string, value: unknown, context?: { readonly source?: unknown }): unknown {
  const source = context?.source;
  if (typeof value !== "number" || typeof source !== "string" || typeof rawJson !== "function" || JSON.stringify(value) === source) return value;
  return Reflect.apply(rawJson, JSON, [source]) as unknown;
}

/** `JSON.parse` of `text`, its numbers kept as their own text: called through core's `attempt` alone. */
const parseOwnDigits = (text: string): unknown => JSON.parse(text, ownDigits) as unknown;

/**
 * JSON text as plain data that `JSON.stringify` writes as that text again: objects, arrays, strings, booleans, null,
 * and numbers, each kept as its own digits. For text a `JSON.stringify` gave, the data holds nothing but what the text
 * does: no getter, no `toJSON`, no Proxy. `JSON.parse` has no form that does not throw: what it threw is kept.
 */
export function jsonData(text: string): Result<unknown, Thrown<"jsonParse">> {
  return attempt("jsonParse", parseOwnDigits, text);
}

/** Why a value has no JSON snapshot: it has no JSON text, or `JSON.parse` threw on that text, what it threw kept. */
export type NoJsonSnapshot = NoJsonText | { readonly kind: "NotReparsed"; readonly cause: Thrown<"jsonParse"> };

/**
 * `x` as JSON data: its JSON text (each getter and `toJSON` it has run once), read back by {@link jsonData}, so nothing
 * read of it after runs caller code or meets a revoked Proxy.
 */
export function jsonSnapshot(x: unknown): Result<unknown, NoJsonSnapshot> {
  const text = jsonText(x);
  if (!text.ok) return text;
  const data = jsonData(text.value);
  return data.ok ? data : err({ kind: "NotReparsed", cause: data.error });
}
