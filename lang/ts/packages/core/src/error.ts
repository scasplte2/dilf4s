import { bitLengthOf } from "./bigint.js";
import { isArrayGuarded, isRevokedProxy, readGuarded } from "./guard.js";
import { isArrayLength } from "./iterator.js";
import { isPreview, MAX_DECODED_PREVIEW_LENGTH, Preview, previewRefusal } from "./preview.js";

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
  NumberBoundKind,
  PathSegment,
  PreviewRefusal,
  ProfilePattern,
  UnsupportedItem,
  UnsupportedItemKind,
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
  schemaSizeBounds: "the schema's size bounds are not a range of sizes",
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
      return `expected ${bound(reason.expected)}, got an integer of ${reason.actualBits.toString()} bits`;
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
const JSON_SYNTAX_REASONS = membersOf({
  expectedValue: true,
  expectedMemberName: true,
  expectedColon: true,
  expectedCommaOrBracket: true,
  expectedCommaOrBrace: true,
  trailingContent: true,
  unterminatedString: true,
  controlCharacter: true,
  invalidEscape: true,
} satisfies Record<JsonSyntaxReason, true>);
const NON_CANONICAL_REASONS = membersOf({
  nonShortestArgument: true,
  keyOrder: true,
  nullMapValue: true,
  bignumLeadingZero: true,
  bignumInRange: true,
  bignumNotBytes: true,
  rationalNotPair: true,
  rationalNotInteger: true,
  rationalDenominator: true,
  rationalNotReduced: true,
} satisfies Record<NonCanonicalReason, true>);
const NOT_JSON = membersOf({ bytes: true, "non-terminating rational": true, "over-long number": true } satisfies Record<NotJson, true>);
const PREVIEW_REFUSALS = membersOf({ headTooLong: true, lengthBelowHead: true, headNotFull: true } satisfies Record<PreviewRefusal, true>);
const MISUSES = Object.freeze(Object.keys(MISUSE));

/** A size: a safe integer from 0. */
const isSize = (x: unknown): x is number => typeof x === "number" && Number.isSafeInteger(x) && x >= 0;
const member = (x: unknown, of: readonly string[]): x is string => typeof x === "string" && of.includes(x);

/** `x`'s field `k`, read once, guarded: a getter or Proxy trap run by an earlier read may have revoked `x`. */
const field = (x: object, k: string): unknown => readGuarded(x, k);

/** The widest end a refusal holds exactly. */
const MAX_EXACT_BITS = 128;

/**
 * An integer bound read once, field by field, as a fresh copy, or `undefined` for anything else: an `Exact` end of at
 * most 128 bits, or a `Wide` one of more, as a refusal holds an end (Java's bit length, as everywhere).
 */
function readBound(x: unknown): IntegerBound | undefined {
  if (typeof x !== "object" || x === null || isRevokedProxy(x)) return undefined;
  const kind = field(x, "kind");
  if (kind === "Exact") {
    const value = field(x, "value");
    return typeof value === "bigint" && bitLengthOf(value) <= MAX_EXACT_BITS ? { kind, value } : undefined;
  }
  if (kind !== "Wide") return undefined;
  const negative = field(x, "negative");
  const bits = field(x, "bits");
  return typeof negative === "boolean" && isSize(bits) && bits > MAX_EXACT_BITS ? { kind, negative, bits } : undefined;
}

/** An object (not a revoked Proxy) to read fields of. */
const isObjectToRead = (x: unknown): x is object => typeof x === "object" && x !== null && !isRevokedProxy(x);

/** An integer from 0 to 255. */
const upTo255 = (x: unknown): x is number => isSize(x) && x <= 255;

/**
 * A preview a codec would write: one {@link Preview.of} built, or one decoded (brand-checked), whose head and length the
 * preview decoder accepts (`previewRefusal`), so `Preview.notText` is none. A preview is frozen and its fields are its
 * own, so reading them runs no caller code.
 */
const isWirePreview = (x: unknown): x is Preview => isPreview(x) && x.length <= MAX_DECODED_PREVIEW_LENGTH && previewRefusal(x.head, x.length) === undefined;

/**
 * `x`, an object of a closed family, as a fresh snapshot: its `kind`, read once, is one of `readers`' keys (own keys
 * only: a caller's kind is never looked up past them), and that kind's reader reads each of its fields once, into the
 * snapshot, or gives `undefined` when one is not of its type. Nothing reads `x` again.
 */
function readFamily<K extends string, T>(x: unknown, readers: Readonly<Record<K, (x: object) => T | undefined>>): T | undefined {
  if (!isObjectToRead(x)) return undefined;
  const kind = field(x, "kind");
  return typeof kind === "string" && Object.hasOwn(readers, kind) ? readers[kind as K](x) : undefined;
}

/** A field that is a size, or `undefined`. */
const sizeOf = (x: unknown): number | undefined => (isSize(x) ? x : undefined);

/** A number bound (`number-bound`), each kind's fields read once into a snapshot. */
const NUMBER_BOUND: Readonly<Record<NumberBoundKind, (x: object) => NumberBound | undefined>> = Object.freeze<Record<NumberBoundKind, (x: object) => NumberBound | undefined>>({
  Digits: (x: object) => {
    const digits = field(x, "digits");
    const limit = field(x, "limit");
    return isSize(digits) && isSize(limit) ? { kind: "Digits", digits, limit } : undefined;
  },
  Scale: (x: object) => {
    const scale = field(x, "scale");
    const limit = field(x, "limit");
    const int32 = typeof scale === "number" && Number.isSafeInteger(scale) && scale >= -2147483648 && scale <= 2147483647;
    return int32 && isSize(limit) ? { kind: "Scale", scale, limit } : undefined;
  },
  Exponents: (x: object) => {
    const exponents = field(x, "exponents");
    const limit = field(x, "limit");
    return isSize(exponents) && isSize(limit) ? { kind: "Exponents", exponents, limit } : undefined;
  },
});

/** An unsupported CBOR item (`unsupported-item`), each kind's fields read once into a snapshot. */
const UNSUPPORTED_ITEM: Readonly<Record<UnsupportedItemKind, (x: object) => UnsupportedItem | undefined>> = Object.freeze<
  Record<UnsupportedItemKind, (x: object) => UnsupportedItem | undefined>
>({
  FloatOrSimple: (x: object) => {
    const info = field(x, "info");
    return upTo255(info) ? { kind: "FloatOrSimple", info } : undefined;
  },
  SimpleValue: (x: object) => {
    const value = field(x, "value");
    return upTo255(value) ? { kind: "SimpleValue", value } : undefined;
  },
  IndefiniteLength: () => ({ kind: "IndefiniteLength" }),
  ReservedInfo: (x: object) => {
    const info = field(x, "info");
    return upTo255(info) ? { kind: "ReservedInfo", info } : undefined;
  },
  Tag: (x: object) => {
    const tag = field(x, "tag");
    return typeof tag === "bigint" && tag >= 0n && tag < 2n ** 64n ? { kind: "Tag", tag } : undefined;
  },
  NonTextKey: () => ({ kind: "NonTextKey" }),
});

/** A canonical refusal whose one field is its `limit`, a size, read once into a snapshot. */
const withLimit =
  (kind: "RationalTooWide" | "IntegerTooWide" | "DepthExceeded") =>
  (x: object): CanonicalError | undefined => {
    const limit = field(x, "limit");
    return isSize(limit) ? { kind, limit } : undefined;
  };

/** A canonical refusal whose one field is its `offset`, a size, read once into a snapshot. */
const withOffset =
  (kind: "UnexpectedEnd" | "TrailingBytes" | "InvalidUtf8") =>
  (x: object): CanonicalError | undefined => {
    const offset = field(x, "offset");
    return isSize(offset) ? { kind, offset } : undefined;
  };

/**
 * A canonical refusal (`canonical-error`): each kind with its fields, read once into a snapshot and of their types
 * (closed choices from their lists, previews as a codec writes them, nested families read the same way). Keyed by the
 * generated kinds, so a kind added to the schema does not compile until it is read here.
 */
const CANONICAL_ERROR: Readonly<Record<CanonicalErrorKind, (x: object) => CanonicalError | undefined>> = Object.freeze<
  Record<CanonicalErrorKind, (x: object) => CanonicalError | undefined>
>({
  UnpairedSurrogate: () => ({ kind: "UnpairedSurrogate" }),
  DuplicateKey: (x: object) => {
    const key = field(x, "key");
    return isWirePreview(key) ? { kind: "DuplicateKey", key } : undefined;
  },
  RationalTooWide: withLimit("RationalTooWide"),
  IntegerTooWide: withLimit("IntegerTooWide"),
  JsonSyntax: (x: object) => {
    const offset = field(x, "offset");
    const reason = field(x, "reason");
    return isSize(offset) && member(reason, JSON_SYNTAX_REASONS) ? { kind: "JsonSyntax", offset, reason: reason as JsonSyntaxReason } : undefined;
  },
  InvalidNumber: (x: object) => {
    const length = optionalOf(field(x, "length"), sizeOf);
    const offset = optionalOf(field(x, "offset"), sizeOf);
    const bound = optionalOf(field(x, "bound"), (b) => readFamily(b, NUMBER_BOUND));
    if (length === null || offset === null || bound === null) return undefined;
    return {
      kind: "InvalidNumber",
      ...(length === undefined ? {} : { length }),
      ...(offset === undefined ? {} : { offset }),
      ...(bound === undefined ? {} : { bound }),
    };
  },
  NotJsonRepresentable: (x: object) => {
    const what = field(x, "what");
    return member(what, NOT_JSON) ? { kind: "NotJsonRepresentable", what: what as NotJson } : undefined;
  },
  TypeMismatch: (x: object) => {
    const reason = field(x, "reason");
    return typeof reason === "string" ? { kind: "TypeMismatch", reason } : undefined;
  },
  UnexpectedEnd: withOffset("UnexpectedEnd"),
  TrailingBytes: withOffset("TrailingBytes"),
  DepthExceeded: withLimit("DepthExceeded"),
  NonCanonical: (x: object) => {
    const offset = field(x, "offset");
    const reason = field(x, "reason");
    return isSize(offset) && member(reason, NON_CANONICAL_REASONS) ? { kind: "NonCanonical", offset, reason: reason as NonCanonicalReason } : undefined;
  },
  Unsupported: (x: object) => {
    const offset = field(x, "offset");
    const item = readFamily(field(x, "item"), UNSUPPORTED_ITEM);
    return isSize(offset) && item !== undefined ? { kind: "Unsupported", offset, item } : undefined;
  },
  InvalidUtf8: withOffset("InvalidUtf8"),
});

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
 * `Canonical` reason's cause must be a canonical refusal, one of `CanonicalError`'s kinds with that kind's fields of
 * their types, and is copied as the rest is: every field read once, into the snapshot, so rendering and encoding the
 * reason read only the snapshot, never the caller's object again. A preview must be one a codec writes (brand-checked,
 * and as the preview decoder accepts it), kept as the `Preview` it is; an integer bound is exact within 128 bits and
 * wide past them. Internal to this package: a hand-made codec's refusal is read through it.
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
      return isWirePreview(key) ? { kind, key } : undefined;
    }
    case "UnknownKeys": {
      const count = field(x, "count");
      const first = field(x, "first");
      return isSize(count) && isWirePreview(first) ? { kind, count, first } : undefined;
    }
    case "IntegerLiteral": {
      const expected = readBound(field(x, "expected"));
      const actualBits = field(x, "actualBits");
      return expected !== undefined && isSize(actualBits) ? { kind, expected, actualBits } : undefined;
    }
    case "TextLiteral": {
      const expected = field(x, "expected");
      const actual = field(x, "actual");
      return isWirePreview(expected) && isWirePreview(actual) ? { kind, expected, actual } : undefined;
    }
    case "PatternMismatch": {
      const pattern = field(x, "pattern");
      const actual = field(x, "actual");
      return member(pattern, PATTERNS) && isWirePreview(actual) ? { kind, pattern: pattern as ProfilePattern, actual } : undefined;
    }
    case "UnknownTextAlternative": {
      const actual = field(x, "actual");
      return isWirePreview(actual) ? { kind, actual } : undefined;
    }
    case "NoMapAlternative": {
      const keys = field(x, "keys");
      return isSize(keys) ? { kind, keys } : undefined;
    }
    case "UnknownEnumInteger": {
      const enumName = field(x, "enumName");
      const actualBits = field(x, "actualBits");
      return isWirePreview(enumName) && isSize(actualBits) ? { kind, enumName, actualBits } : undefined;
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
      // a cause of one of CanonicalError's kinds, its fields read once into a snapshot: the caller's is not read again
      const cause = readFamily(field(x, "cause"), CANONICAL_ERROR);
      return cause === undefined ? undefined : { kind, cause };
    }
    case "Misuse": {
      const misuse = field(x, "misuse");
      return member(misuse, MISUSES) ? { kind, misuse: misuse as CodecMisuse } : undefined;
    }
    default:
      return undefined;
  }
}
