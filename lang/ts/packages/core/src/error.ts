import { isArrayGuarded, isRevokedProxy, readGuarded } from "./guard.js";
import { isArrayLength } from "./iterator.js";
import { isPreview, Preview } from "./preview.js";

import type {
  CanonicalError,
  CanonicalErrorKind,
  CodecMisuse,
  DecodeReason,
  DecodeReasonKind,
  IntegerBound,
  JsonSyntaxReason,
  NonCanonicalReason,
  NotJson,
  NumberBound,
  PathSegment,
  PreviewRefusal,
  ProfilePattern,
  UnsupportedItem,
  ValueKind,
} from "./generated/codec_errors.js";

/**
 * Why a canonical value, encoding or JSON text was refused: generated from `shared/schemas/codec-errors.cddl`, with the
 * same kinds and fields as the reference's and the Rust SDK's. A refusal describes caller input by its size or by a
 * {@link Preview}, never by the input itself (docs/specs/conformance.md section 8).
 */
export type { CanonicalError, CanonicalErrorKind, JsonSyntaxReason, NonCanonicalReason, NotJson, NumberBound, UnsupportedItem };

/**
 * Why a canonical value is not a typed model's shape (`decode-reason` of `shared/schemas/codec-errors.cddl`), and its
 * parts: a {@link DecodeFailure}'s reason, the same in every SDK.
 */
export type { CodecMisuse, DecodeReason, DecodeReasonKind, IntegerBound, PathSegment, PreviewRefusal, ProfilePattern, ValueKind };

/**
 * The refusal of an argument that is not of its static type (a JavaScript caller's, or one cast past the types), found
 * in O(1) before it is read: `CanonicalError`'s `TypeMismatch`. `reason` says what was expected, never what was given.
 */
export type TypeMismatch = Extract<CanonicalError, { readonly kind: "TypeMismatch" }>;

/**
 * A value whose canonical CBOR, commitment or JSON is longer than a limit, found without producing more than the limit.
 * It carries the limit only: how far past it the value goes is never measured (docs/specs/conformance.md).
 */
export interface TooLarge {
  readonly kind: "TooLarge";
  /** The limit, in bytes. */
  readonly limit: number;
}

/**
 * Why a canonical value is not the expected type, and where: `path` runs from the root (map keys and `[i]`). A key may
 * be the caller's, so each segment is a {@link Preview}; `reason` is typed (`decode-reason` of
 * `shared/schemas/codec-errors.cddl`, the same in every SDK) and quotes caller input only through a preview.
 */
export interface DecodeFailure {
  readonly path: readonly Preview[];
  readonly reason: DecodeReason;
}

export function decodeFailure(reason: DecodeReason, path: readonly string[] = []): DecodeFailure {
  return { path: path.map((p) => Preview.of(p)), reason };
}

/** `failure`, one level further down. */
export function at(failure: DecodeFailure, segment: string): DecodeFailure {
  return { path: [Preview.of(segment), ...failure.path], reason: failure.reason };
}

/** What {@link describeFailure} gives for something that is not a {@link DecodeFailure}. */
export const NOT_A_FAILURE = "<not a decode failure>";

/**
 * `failure` as text: its path from the root (`<root>` when empty), then its reason ({@link describeReason}). Something
 * that is not a `DecodeFailure` (from a JavaScript caller, or a cast) is {@link NOT_A_FAILURE}: its path must be an array
 * of previews and its reason a decode reason ({@link readReason}), each read once, the path by index and its length
 * once.
 */
export function describeFailure(failure: DecodeFailure): string {
  const given: unknown = failure;
  if (typeof given !== "object" || given === null || isRevokedProxy(given)) return NOT_A_FAILURE;
  const path: unknown = Reflect.get(given, "path");
  // guarded, as is each segment's read: a getter run by an earlier read may have revoked what is read next
  const reason = readReason(readGuarded(given, "reason"));
  const length: unknown = isArrayGuarded(path) ? (path as readonly unknown[]).length : undefined;
  if (!isArrayLength(length) || reason === undefined) return NOT_A_FAILURE;
  const segments: Preview[] = [];
  for (let i = 0; i < length; i++) {
    const p: unknown = readGuarded(path as readonly unknown[], i);
    if (!isPreview(p)) return NOT_A_FAILURE;
    segments.push(p);
  }
  return `${segments.length === 0 ? "<root>" : segments.map((p) => p.short()).join(".")}: ${describeReason(reason)}`;
}

/** What each misuse of a codec says (the reason a TypeScript caller's schema or argument gives, never an input's). */
const MISUSE: Readonly<Record<CodecMisuse, string>> = {
  schemaFunctions: "the schema's functions are not functions",
  schemaIntegerBounds: "the schema's integer bounds are not bigints",
  schemaSizeBounds: "the schema's size bounds are not numbers",
  schemaPattern: "the schema's pattern is not one of the shared patterns",
  schemaTextLiteral: "the schema's literal is not a string",
  schemaIntegerLiteral: "the schema's literal is not a bigint",
  schemaName: "the schema's name is not a string",
  schemaCases: "the schema's enumeration or family cases are not of their type",
  schemaFields: "the schema's fields are not an object of record fields",
  schemaNames: "the schema's names are not arrays of strings",
  revokedFunction: "the schema's function is a revoked Proxy",
  notAValue: "expected a canonical value",
  weightBudget: "the weight budget is not a bigint",
  notAResult: "a hand-made codec gave what is not a Result",
  notACodec: "the schema's codec is not a codec",
  circularCodec: "the codec refers to itself without reading a container",
  noDecoder: "a codec without a decoder",
};

/** An end of a range as text: exact, or a wider one by its sign and bit length; none for an unbounded end. */
const bound = (b: IntegerBound | undefined): string =>
  b === undefined ? "" : b.kind === "Exact" ? b.value.toString() : `${b.negative ? "-" : ""}<${b.bits.toString()}-bit integer>`;

const upTo = (n: number | undefined): string => (n === undefined ? "" : n.toString());

/** `reason` as text, the presentation of a decode reason: nothing reads it back. */
export function describeReason(reason: DecodeReason): string {
  switch (reason.kind) {
    case "ExpectedType":
      return `expected ${reason.expected.join(" or ")}, got ${reason.actual}`;
    case "IntegerRange":
      return `integer of ${reason.bits.toString()} bits outside ${bound(reason.lower)}..${bound(reason.upper)}`;
    case "ByteLength":
      return `byte string of ${reason.actual.toString()} bytes, expected ${reason.lower.toString()}..${upTo(reason.upper)}`;
    case "TextLength":
      return `text of ${reason.actual.toString()} UTF-8 bytes, expected ${reason.lower.toString()}..${upTo(reason.upper)}`;
    case "ArrayLength":
      return `array of ${reason.actual.toString()} elements, expected ${reason.lower.toString()}..${upTo(reason.upper)}`;
    case "MissingKey":
      return `missing required key ${JSON.stringify(reason.key.head)}${reason.key.truncated ? "…" : ""}`;
    case "UnknownKeys":
      return `${reason.count.toString()} unknown ${reason.count === 1 ? "key" : "keys"}, the first ${reason.first.toString()}`;
    case "IntegerLiteral":
      return `expected ${reason.expected.toString()}, got an integer of ${reason.actualBits.toString()} bits`;
    case "TextLiteral":
      return `expected ${JSON.stringify(reason.expected.head)}${reason.expected.truncated ? "…" : ""}, got ${reason.actual.toString()}`;
    case "PatternMismatch":
      return `${reason.actual.toString()} does not match ${reason.pattern}`;
    case "UnknownTextAlternative":
      return `${reason.actual.toString()} is not an alternative`;
    case "NoMapAlternative":
      return `no alternative fits a map of ${reason.keys.toString()} keys`;
    case "UnknownEnumInteger":
      return `an integer of ${reason.actualBits.toString()} bits is not a ${reason.enumName.short()}`;
    case "InvalidPreview":
      return `not a preview: ${reason.refusal}`;
    case "OverWeight":
      return `the value weighs over ${reason.limit.toString()}`;
    case "Canonical":
      return `not canonical: ${reason.cause.kind}`;
    case "Misuse":
      return MISUSE[reason.misuse];
  }
}

// ------------------------------------------------------------------------------------------------ reading a reason

/** Every member of a closed type, from a record keyed by it, so a member added to the schema does not compile unlisted. */
const membersOf = (listed: Readonly<Record<string, true>>): readonly string[] => Object.freeze(Object.keys(listed));

const VALUE_KINDS = membersOf({ null: true, bool: true, int: true, rational: true, text: true, bytes: true, array: true, map: true } satisfies Record<ValueKind, true>);
const PATTERNS = membersOf({
  "([0-9a-f]{2})*": true,
  "0x([0-9a-f]{2})*": true,
  "0|[1-9][0-9]*": true,
  "[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*": true,
} satisfies Record<ProfilePattern, true>);
const CANONICAL_KINDS = membersOf({
  UnpairedSurrogate: true,
  DuplicateKey: true,
  RationalTooWide: true,
  IntegerTooWide: true,
  JsonSyntax: true,
  InvalidNumber: true,
  NotJsonRepresentable: true,
  TypeMismatch: true,
  UnexpectedEnd: true,
  TrailingBytes: true,
  DepthExceeded: true,
  NonCanonical: true,
  Unsupported: true,
  InvalidUtf8: true,
} satisfies Record<CanonicalErrorKind, true>);
const PREVIEW_REFUSALS = membersOf({ headTooLong: true, lengthBelowHead: true, headNotFull: true } satisfies Record<PreviewRefusal, true>);
const MISUSES = Object.freeze(Object.keys(MISUSE));

/** A size: a safe integer from 0. */
const isSize = (x: unknown): x is number => typeof x === "number" && Number.isSafeInteger(x) && x >= 0;
const member = (x: unknown, of: readonly string[]): x is string => typeof x === "string" && of.includes(x);

/** `x`'s field `k`, read once, guarded: a getter or Proxy trap run by an earlier read may have revoked `x`. */
const field = (x: object, k: string): unknown => readGuarded(x, k);

/** An integer bound read once, field by field, as a fresh copy, or `undefined` for anything else. */
function readBound(x: unknown): IntegerBound | undefined {
  if (typeof x !== "object" || x === null || isRevokedProxy(x)) return undefined;
  const kind = field(x, "kind");
  if (kind === "Exact") {
    const value = field(x, "value");
    return typeof value === "bigint" ? { kind, value } : undefined;
  }
  if (kind !== "Wide") return undefined;
  const negative = field(x, "negative");
  const bits = field(x, "bits");
  return typeof negative === "boolean" && isSize(bits) ? { kind, negative, bits } : undefined;
}

/** An optional field: absent, or what `read` makes of it; `null` when it is there but not of its type. */
function optionalOf<T>(x: unknown, read: (v: unknown) => T | undefined): T | undefined | null {
  if (x === undefined) return undefined;
  return read(x) ?? null;
}

/** A value-kind array of 1 to 8 members, read by index (its length once), as a fresh copy. */
function readKinds(x: unknown): readonly ValueKind[] | undefined {
  const length: unknown = isArrayGuarded(x) ? (x as readonly unknown[]).length : undefined;
  if (!isArrayLength(length) || length < 1 || length > 8) return undefined;
  const out: ValueKind[] = [];
  for (let i = 0; i < length; i++) {
    const k: unknown = readGuarded(x as readonly unknown[], i);
    if (!member(k, VALUE_KINDS)) return undefined;
    out.push(k as ValueKind);
  }
  return out;
}

/**
 * `x` as a decode reason, a fresh copy of what was read, or `undefined` when it is not one: an object (not a revoked
 * Proxy) whose `kind`, read once, is a decode-reason kind, and each of that kind's fields, read once, of its type. A
 * `Canonical` reason's cause must be an object whose `kind`, read once, is one of `CanonicalError`'s (a closed list);
 * past its kind it is passed on as given, as a hand-made codec's encode refusal is. Internal to this package: a
 * hand-made codec's refusal is read through it.
 */
export function readReason(x: unknown): DecodeReason | undefined {
  if (typeof x !== "object" || x === null || isRevokedProxy(x)) return undefined;
  const kind: unknown = field(x, "kind");
  switch (kind) {
    case "ExpectedType": {
      const expected = readKinds(field(x, "expected"));
      const actual = field(x, "actual");
      return expected !== undefined && member(actual, VALUE_KINDS) ? { kind, expected, actual: actual as ValueKind } : undefined;
    }
    case "IntegerRange": {
      const bits = field(x, "bits");
      const lower = optionalOf(field(x, "lower"), readBound);
      const upper = optionalOf(field(x, "upper"), readBound);
      if (!isSize(bits) || lower === null || upper === null) return undefined;
      return { kind, bits, ...(lower === undefined ? {} : { lower }), ...(upper === undefined ? {} : { upper }) };
    }
    case "ByteLength":
    case "TextLength":
    case "ArrayLength": {
      const actual = field(x, "actual");
      const lower = field(x, "lower");
      const upper = optionalOf(field(x, "upper"), (v) => (isSize(v) ? v : undefined));
      if (!isSize(actual) || !isSize(lower) || upper === null) return undefined;
      return { kind, actual, lower, ...(upper === undefined ? {} : { upper }) };
    }
    case "MissingKey": {
      const key = field(x, "key");
      return isPreview(key) ? { kind, key } : undefined;
    }
    case "UnknownKeys": {
      const count = field(x, "count");
      const first = field(x, "first");
      return isSize(count) && isPreview(first) ? { kind, count, first } : undefined;
    }
    case "IntegerLiteral": {
      const expected = field(x, "expected");
      const actualBits = field(x, "actualBits");
      return typeof expected === "number" && Number.isSafeInteger(expected) && isSize(actualBits) ? { kind, expected, actualBits } : undefined;
    }
    case "TextLiteral": {
      const expected = field(x, "expected");
      const actual = field(x, "actual");
      return isPreview(expected) && isPreview(actual) ? { kind, expected, actual } : undefined;
    }
    case "PatternMismatch": {
      const pattern = field(x, "pattern");
      const actual = field(x, "actual");
      return member(pattern, PATTERNS) && isPreview(actual) ? { kind, pattern: pattern as ProfilePattern, actual } : undefined;
    }
    case "UnknownTextAlternative": {
      const actual = field(x, "actual");
      return isPreview(actual) ? { kind, actual } : undefined;
    }
    case "NoMapAlternative": {
      const keys = field(x, "keys");
      return isSize(keys) ? { kind, keys } : undefined;
    }
    case "UnknownEnumInteger": {
      const enumName = field(x, "enumName");
      const actualBits = field(x, "actualBits");
      return isPreview(enumName) && isSize(actualBits) ? { kind, enumName, actualBits } : undefined;
    }
    case "InvalidPreview": {
      const refusal = field(x, "refusal");
      return member(refusal, PREVIEW_REFUSALS) ? { kind, refusal: refusal as PreviewRefusal } : undefined;
    }
    case "OverWeight": {
      const limit = field(x, "limit");
      return typeof limit === "bigint" && limit >= 0n && limit < 2n ** 64n ? { kind, limit } : undefined;
    }
    case "Canonical": {
      // a cause of one of the closed CanonicalError kinds, read once; past its kind it is passed on as given, as a
      // hand-made codec's encode refusal is
      const cause = field(x, "cause");
      const ok = typeof cause === "object" && cause !== null && !isRevokedProxy(cause) && member(readGuarded(cause, "kind"), CANONICAL_KINDS);
      return ok ? { kind, cause: cause as CanonicalError } : undefined;
    }
    case "Misuse": {
      const misuse = field(x, "misuse");
      return member(misuse, MISUSES) ? { kind, misuse: misuse as CodecMisuse } : undefined;
    }
    default:
      return undefined;
  }
}
