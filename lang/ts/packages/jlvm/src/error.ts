/**
 * Every way a parse or an evaluation can fail (`JlvmError.scala`). The error's kinds and its site are generated from
 * `shared/schemas/jlvm-errors.cddl`; evaluation failures are reported with the gas they used.
 *
 * A failure is built only from a typed reason: a closed union mirroring the Scala reference's `MalformedReason`,
 * `TypeReason`, `ArgumentCount`, `ArithmeticReason`, `DomainReason` and `LimitReason`, carrying structured payloads and
 * the original typed cause. Its `message` is the reason's presentation, rendered here and nowhere else, so the wire
 * shape (`models.jlvmErrors.JlvmError`) stays the same while every native failure keeps its reason.
 */
import { describeFailure, err, type CanonicalError, type cbor, type DecodeFailure, type Err, type HashErrorOf, type json, type models, type Preview, type RationalValue, type TypeMismatch, type Value } from "@kd5ujc/dilf4s-core";
import { isResult, readGuarded } from "@kd5ujc/dilf4s-core/internal";

import { opFromWire, type JlvmOp } from "./op.js";

/** A parse or evaluation failure on the wire (generated): the presentation view every {@link JlvmError} satisfies. */
export type JlvmWireError = models.jlvmErrors.JlvmError;


/** The kind of a {@link JlvmError} (generated). */
export type JlvmErrorKind = models.jlvmErrors.JlvmErrorKind;

/** Where an operation-level error arose: an operation's own wire name, or `var` (generated). */
export type JlvmSite = models.jlvmErrors.JlvmSite;

/** A value's kind, as the data model names it. */
export type ValueKind = Value["kind"];

/** The construct a value bound applies to: an operation, or an array or object literal (`JlvmError.Construct`). */
export type Construct = JlvmOp | "array" | "object";

/** How many arguments a call takes (`JlvmError.ArgumentCount`). */
export type ArgumentCount =
  | { readonly kind: "Exactly"; readonly count: number }
  | { readonly kind: "Between"; readonly min: number; readonly max: number }
  | { readonly kind: "AtLeast"; readonly min: number };

export const exactly = (count: number): ArgumentCount => ({ kind: "Exactly", count });
export const between = (min: number, max: number): ArgumentCount => ({ kind: "Between", min, max });
export const atLeast = (min: number): ArgumentCount => ({ kind: "AtLeast", min });

/** A name that reads like an operation but was removed, each with what to write instead (`JlvmError.RemovedOp`). */
export type RemovedOp = "prove_dlog_verify" | "prove_dhtuple_verify" | "mpt_verify" | "mpt_prefix_verify" | "smt_verify" | "noop";

/** A Crypto error's cause: the family that refused, and its typed refusal (generated). */
export type JlvmCryptoCause = models.jlvmErrors.JlvmCryptoCause;

/** A cryptographic family, by its normative name. */
export type CryptoFamily = JlvmCryptoCause["kind"];

/** A tree head's role in a Merkle operation. */
export type HeadRole = "head" | "oldHead" | "newHead";

/** Which argument, or which part of one, a refusal is about (`JlvmError.Role`). */
export type Role =
  | "argument"
  | "key"
  | "keys"
  | "mode"
  | "entries"
  | "prefix"
  | "from"
  | "until"
  | "root"
  | "leaf"
  | "rfc6962Leaf"
  | HeadRole
  | "index"
  | "siblings"
  | "depth"
  | "vkey"
  | "publicValues"
  | "proof"
  | "pk"
  | "alpha"
  | "a"
  | "b"
  | "point"
  | "scalar"
  | { readonly kind: "Input"; readonly index: number }
  | { readonly kind: "Sibling"; readonly index: number }
  | { readonly kind: "Pair"; readonly index: number }
  | { readonly kind: "PairG1"; readonly index: number }
  | { readonly kind: "PairG2"; readonly index: number }
  | { readonly kind: "HeadRoot"; readonly head: HeadRole };

/** A facility a cryptographic operation builds once, at load (`CryptoReason.Unavailable`). */
export type CryptoFacility = "Sp1Groth16Key" | "MerkleHashing" | "TrieHashing";

/** Why a cryptographic operation refused its input (`JlvmError.CryptoReason`). */
export type CryptoReason =
  | { readonly kind: "Refused"; readonly cause: JlvmCryptoCause; readonly role: Role }
  | { readonly kind: "InvalidInput"; readonly family: CryptoFamily; readonly cause: TypeMismatch }
  | { readonly kind: "Unavailable"; readonly facility: "Sp1Groth16Key"; readonly cause: FamilyError<"Groth16"> | TypeMismatch }
  | { readonly kind: "Unavailable"; readonly facility: "MerkleHashing" | "TrieHashing"; readonly cause: TypeMismatch }
  | { readonly kind: "NoRecoveredKey" }
  | { readonly kind: "ByteWidth"; readonly role: Role; readonly expected: number; readonly actual: number }
  | { readonly kind: "PairCount"; readonly max: number; readonly actual: number }
  | { readonly kind: "PairWidth"; readonly index: number; readonly actual: number }
  | { readonly kind: "TreeSize"; readonly role: HeadRole }
  | { readonly kind: "TreeHead"; readonly role: HeadRole }
  | { readonly kind: "ResultEncoding"; readonly cause: CanonicalError };

/** A name heading an array that reads as a call (`JlvmError.CallName`). */
export type CallName = { readonly kind: "Operation"; readonly op: JlvmOp; readonly name: Preview } | { readonly kind: "Variable" } | { readonly kind: "Removed"; readonly op: RemovedOp };

/** Why core has no number for a result (`RationalValue.number`'s refusal, which covers `IntValue.of`'s). */
export type NumberCause = Extract<ReturnType<typeof RationalValue.number>, { readonly ok: false }>["error"];

/** The typed refusal of family `F` (generated). */
export type FamilyError<F extends CryptoFamily> = Extract<JlvmCryptoCause, { readonly kind: F }>["error"];

/** A kind an operand was expected to have, as the operation names it. */
export type ExpectedKind = "number" | "integer" | "string" | "string key" | "array" | "object" | "bytes" | "bytes or hex text" | "bytes or a string";

/** Why a program is not one of this language version (`JlvmError.MalformedReason`). */
export type MalformedReason =
  | { readonly kind: "EmptyProgram" }
  | { readonly kind: "NotJson" }
  | { readonly kind: "NotCanonicalJson"; readonly cause: CanonicalError }
  | { readonly kind: "NotAValue"; readonly cause: CanonicalError }
  | { readonly kind: "NotCanonicalProgram"; readonly cause: CanonicalError }
  | { readonly kind: "Decode"; readonly cause: DecodeFailure }
  | { readonly kind: "ProgramTag"; readonly cause: HashErrorOf<"InvalidDomainTag"> | TypeMismatch }
  | { readonly kind: "UnpairedSurrogate"; readonly cause: CanonicalError }
  | { readonly kind: "NoJsonText"; readonly cause: json.RenderError }
  | { readonly kind: "NoJsonSurface"; readonly cause: json.RenderError }
  | { readonly kind: "BytesWithoutHex"; readonly cause: CanonicalError }
  | { readonly kind: "RenderTooLarge"; readonly max: number }
  | { readonly kind: "HexTextSurface" }
  | { readonly kind: "ObjectShape" }
  | { readonly kind: "VarPathShape" }
  | { readonly kind: "VarArguments" }
  | { readonly kind: "UnquotedDefault" }
  | { readonly kind: "NullDefault" }
  | { readonly kind: "NullLiteral" }
  | { readonly kind: "EmptyPathSegment"; readonly path: Preview }
  | { readonly kind: "EmptyBindingName"; readonly path: Preview }
  | { readonly kind: "SpreadUnsupported"; readonly op: JlvmOp }
  | { readonly kind: "SpreadArgumentList"; readonly op: JlvmOp }
  | { readonly kind: "SpreadKind"; readonly op: JlvmOp; readonly actual: ValueKind }
  | { readonly kind: "BindingShadow"; readonly path: Preview; readonly name: Preview }
  | { readonly kind: "ObjectKeys"; readonly cause: CanonicalError }
  | { readonly kind: "FormArguments"; readonly op: JlvmOp; readonly expected: ArgumentCount; readonly actual: number }
  | { readonly kind: "BindingName"; readonly name: Preview }
  | { readonly kind: "BindingShape" }
  | { readonly kind: "BindingsShape" }
  | { readonly kind: "DuplicateBinding" }
  | { readonly kind: "UnboundBinding"; readonly name: Preview }
  | { readonly kind: "ArrayCall"; readonly call: CallName }
  | { readonly kind: "RemovedOperation"; readonly op: RemovedOp }
  | { readonly kind: "UnknownOperation"; readonly name: Preview }
  | { readonly kind: "NotAnOperation"; readonly name: Preview };

/** Why an operand has the wrong kind (`JlvmError.TypeReason`). */
export type TypeReason =
  | { readonly kind: "Expected"; readonly expected: ExpectedKind; readonly actual: ValueKind; readonly role: Role }
  | { readonly kind: "Entry" }
  | { readonly kind: "Ordering"; readonly left: ValueKind; readonly right: ValueKind }
  | { readonly kind: "Length"; readonly actual: ValueKind }
  | { readonly kind: "TextRendering"; readonly actual: ValueKind }
  | { readonly kind: "Membership"; readonly needle: ValueKind; readonly haystack: ValueKind }
  | { readonly kind: "ComputedPath"; readonly actual: ValueKind }
  | { readonly kind: "PathSegment"; readonly actual: ValueKind }
  | { readonly kind: "SpreadArgument"; readonly actual: ValueKind }
  | { readonly kind: "KeyPath"; readonly actual: ValueKind };

/** Why arithmetic has no result (`JlvmError.ArithmeticReason`). */
export type ArithmeticReason =
  | { readonly kind: "DivisionByZero" }
  | { readonly kind: "ExponentRange"; readonly limit: number }
  | { readonly kind: "NonTerminatingDecimal"; readonly numeratorBits: number; readonly denominatorBits: number; readonly cause: json.DecimalError };

/** Why a value of the right kind is outside an operation's domain (`JlvmError.DomainReason`). */
export type DomainReason =
  | { readonly kind: "EmptySeparator" }
  | { readonly kind: "InvalidHex" }
  | { readonly kind: "NegativeInteger"; readonly cause: TypeMismatch }
  | { readonly kind: "PathSegmentWidth" }
  | { readonly kind: "IntegerWidth"; readonly max: number }
  | { readonly kind: "IntegerDoesNotFit"; readonly width: number }
  | { readonly kind: "ComputedPath"; readonly cause: JlvmError }
  | { readonly kind: "MerkleProfile" }
  | { readonly kind: "TrieModeShape" }
  | { readonly kind: "TrieMode"; readonly cause: FamilyError<"Trie"> | TypeMismatch };

/** Which resource bound a program or value passed (`JlvmError.LimitReason`). */
export type LimitReason =
  | { readonly kind: "CountBound"; readonly cause: CanonicalError }
  | { readonly kind: "NumberBits"; readonly op: JlvmOp; readonly max: number }
  | { readonly kind: "NumberValue"; readonly op: JlvmOp; readonly cause: NumberCause }
  | { readonly kind: "ResultBits"; readonly op: JlvmOp; readonly max: number }
  | { readonly kind: "ValueWeight"; readonly where: Construct; readonly max: bigint }
  | { readonly kind: "UnpairedSurrogate"; readonly where: Construct; readonly cause: CanonicalError }
  | { readonly kind: "NotBytes"; readonly where: Construct; readonly cause: CanonicalError }
  | { readonly kind: "Canonical"; readonly where: Construct; readonly cause: CanonicalError }
  | { readonly kind: "KeyBytes"; readonly op: JlvmOp; readonly max: number }
  | { readonly kind: "DedupElements"; readonly op: JlvmOp; readonly max: number }
  | { readonly kind: "KeyEncoding"; readonly op: JlvmOp; readonly max: number; readonly cause: cbor.EncodeError }
  | { readonly kind: "SurfaceDepth"; readonly actual: number; readonly max: number }
  | { readonly kind: "ProgramSize"; readonly max: number }
  | { readonly kind: "ProgramDepth"; readonly max: number }
  | { readonly kind: "CanonicalDepth"; readonly cause: Extract<CanonicalError, { readonly kind: "DepthExceeded" }> }
  | { readonly kind: "CanonicalWeight"; readonly max: bigint }
  | { readonly kind: "ProgramEncoding"; readonly cause: cbor.EncodeError }
  | { readonly kind: "NegativeGas"; readonly requested: number }
  | { readonly kind: "GasRange"; readonly requested: number; readonly max: number };

/**
 * A parse or evaluation failure, native: the wire shape of its kind (a {@link JlvmWireError}), with the typed reason
 * its message presents and the causes it retains (`JlvmError.scala`).
 */
export type JlvmError =
  | { readonly kind: "Malformed"; readonly reason: MalformedReason; readonly message: string }
  | { readonly kind: "Type"; readonly op: JlvmSite; readonly reason: TypeReason; readonly message: string }
  | { readonly kind: "Arity"; readonly op: JlvmSite; readonly expected: ArgumentCount; readonly actual: number; readonly message: string }
  | { readonly kind: "Arithmetic"; readonly op: JlvmSite; readonly reason: ArithmeticReason; readonly message: string }
  | { readonly kind: "Domain"; readonly op: JlvmSite; readonly reason: DomainReason; readonly message: string }
  | { readonly kind: "Crypto"; readonly op: JlvmSite; readonly reason: Refusal; readonly message: string; readonly cause: JlvmCryptoCause }
  | { readonly kind: "Crypto"; readonly op: JlvmSite; readonly reason: Exclude<CryptoReason, Refusal>; readonly message: string; readonly cause?: never }
  | { readonly kind: "Limit"; readonly reason: LimitReason; readonly message: string }
  | { readonly kind: "OutOfGas"; readonly required: number; readonly available: number };

export const malformed = (reason: MalformedReason): JlvmError => ({ kind: "Malformed", reason, message: malformedMessage(reason) });
export const typeError = (op: JlvmSite, reason: TypeReason): JlvmError => ({ kind: "Type", op, reason, message: typeMessage(reason) });
export const arity = (op: JlvmSite, expected: ArgumentCount, actual: number): JlvmError => ({
  kind: "Arity",
  op,
  expected,
  actual,
  message: `takes ${countMessage(expected)} arguments, got ${actual.toString()}`,
});
export const arithmetic = (op: JlvmSite, reason: ArithmeticReason): JlvmError => ({ kind: "Arithmetic", op, reason, message: arithmeticMessage(reason) });
export const domain = (op: JlvmSite, reason: DomainReason): JlvmError => ({ kind: "Domain", op, reason, message: domainMessage(reason) });
export const limit = (reason: LimitReason): JlvmError => ({ kind: "Limit", reason, message: limitMessage(reason) });

/** A family's refusal: the reason a `Crypto` error with a normative cause holds. */
export type Refusal = Extract<CryptoReason, { readonly kind: "Refused" }>;

/** A `Crypto` error; its normative `cause` is the refusing family's, present exactly when a family refused. */
export const cryptoError = (op: JlvmSite, reason: CryptoReason): JlvmError =>
  reason.kind === "Refused" ? { kind: "Crypto", op, reason, message: cryptoMessage(reason), cause: reason.cause } : { kind: "Crypto", op, reason, message: cryptoMessage(reason) };

/** The wire view of `e` (`jlvm-errors.cddl`): its kind, site, message and normative cause, without the native reason. */
export function toWire(e: JlvmError): JlvmWireError {
  switch (e.kind) {
    case "Malformed":
    case "Limit":
      return { kind: e.kind, message: e.message };
    case "Type":
    case "Arity":
    case "Arithmetic":
    case "Domain":
      return { kind: e.kind, op: e.op, message: e.message };
    case "Crypto":
      return e.cause === undefined ? { kind: "Crypto", op: e.op, message: e.message } : { kind: "Crypto", op: e.op, message: e.message, cause: e.cause };
    case "OutOfGas":
      return { kind: "OutOfGas", required: e.required, available: e.available };
  }
}

/** A type error for an operand that is not of the `expected` kind. */
export const expectedKind = (op: JlvmSite, expected: ExpectedKind, v: Value, role: Role = "argument"): JlvmError => typeError(op, { kind: "Expected", expected, actual: v.kind, role });

/** A failed result holding `e`. */
export const fail = (e: JlvmError): Err<JlvmError> => err(e);

// ---- presentation: the only place a reason becomes text

/** An error's message: its reason's presentation, or the gas it ran out of (`JlvmError.message`). */
export function messageOf(e: JlvmError): string {
  return e.kind === "OutOfGas" ? `out of gas: ${e.required.toString()} required, ${e.available.toString()} available` : e.message;
}

/** A value kind as the language names it: numbers are one kind, text is a string and a map an object. */
export function kindLabel(k: ValueKind): string {
  switch (k) {
    case "null":
      return "null";
    case "bool":
      return "boolean";
    case "int":
    case "rational":
      return "number";
    case "text":
      return "string";
    case "bytes":
      return "bytes";
    case "array":
      return "array";
    case "map":
      return "object";
  }
}

const expectedLabel = (k: ExpectedKind): string => {
  switch (k) {
    case "number":
    case "string":
    case "string key":
    case "object":
      return `a ${k}`;
    case "integer":
    case "array":
      return `an ${k}`;
    case "bytes":
    case "bytes or hex text":
    case "bytes or a string":
      return k;
  }
};

/** What to write instead of a removed operation. */
export function removedHint(op: RemovedOp): string {
  switch (op) {
    case "prove_dlog_verify":
      return 'use a one-leaf sigma_verify over {"type": "dlog"} (docs/specs/sigma.md)';
    case "prove_dhtuple_verify":
      return 'use a one-leaf sigma_verify over {"type": "dhtuple"} (docs/specs/sigma.md)';
    case "mpt_verify":
    case "smt_verify":
      return "use trie_verify (docs/specs/trie.md)";
    case "mpt_prefix_verify":
      return "use trie_prefix_verify (docs/specs/trie.md)";
    case "noop":
      return "omit it: it does nothing";
  }
}

export function countMessage(c: ArgumentCount): string {
  switch (c.kind) {
    case "Exactly":
      return c.count.toString();
    case "Between":
      return `${c.min.toString()} to ${c.max.toString()}`;
    case "AtLeast":
      return `at least ${c.min.toString()}`;
  }
}

const preview = (p: Preview): string => p.toString();

/** A rendering's refusal by its kind: a canonical refusal's own kind, or `TooLarge`. */
const renderKind = (e: json.RenderError): string => (e.kind === "Canonical" ? e.cause.kind : e.kind);

/** A call name as written: an operation's own spelling (a short name, never truncated), `var`, or the removed name. */
function spelling(c: CallName): string {
  switch (c.kind) {
    case "Operation":
      return c.name.short();
    case "Variable":
      return "var";
    case "Removed":
      return c.op;
  }
}

const MODE_MESSAGE = "the trie refuses the mode";

export function malformedMessage(r: MalformedReason): string {
  switch (r.kind) {
    case "EmptyProgram":
      return "an empty program";
    case "NotJson":
      return "not JSON";
    case "NotCanonicalJson":
      return `not canonical JSON: ${r.cause.kind}`;
    case "NotAValue":
      return `not a value: ${r.cause.kind}`;
    case "NotCanonicalProgram":
      return `not a canonical program: ${r.cause.kind}`;
    case "Decode":
      return `not a canonical program: ${describeFailure(r.cause)}`;
    case "ProgramTag":
      return `the program tag is not a domain tag: ${r.cause.kind}`;
    case "UnpairedSurrogate":
      return `text with an unpaired surrogate: ${r.cause.kind}`;
    case "NoJsonText":
      return `no JSON text: ${renderKind(r.cause)}`;
    case "NoJsonSurface":
      return `no JSON surface form: ${renderKind(r.cause)}`;
    case "BytesWithoutHex":
      return `bytes with no hex form: ${r.cause.kind}`;
    case "RenderTooLarge":
      return `the value is too large to render (over ${r.max.toString()} bytes)`;
    case "HexTextSurface":
      return "a value with 0x-hex text has no JSON surface form";
    case "ObjectShape":
      return 'object takes an object: {"object": {key: expression, ...}}';
    case "VarPathShape":
      return "a var path is text, an integer, or an expression computing one";
    case "VarArguments":
      return "var takes a path, or [path, default]";
    case "UnquotedDefault":
      return 'a var default is a literal value: quote an object or array default with {"literal": ...}';
    case "NullDefault":
      return "a var default is never null: the canonical form cannot tell it from no default";
    case "NullLiteral":
      return "the null literal is written as {}, never as a literal of null";
    case "EmptyPathSegment":
      return `empty segment in var path ${preview(r.path)}`;
    case "EmptyBindingName":
      return `empty binding name in ${preview(r.path)}`;
    case "SpreadUnsupported":
      return `${r.op} does not spread its argument`;
    case "SpreadArgumentList":
      return `a spread ${r.op} takes one expression, not an argument list`;
    case "SpreadKind":
      return `a spread ${r.op} takes an array, and its argument is always of kind ${kindLabel(r.actual)}`;
    case "BindingShadow":
      return `${preview(r.path)} starts with ${preview(r.name)}, which let binds: read the binding with a leading '$', the data as {"var": [[name, ...]]}, or a callback element's field as "$current." and the name`;
    case "ObjectKeys":
      return `an object literal's keys are distinct text: ${r.cause.kind}`;
    case "FormArguments":
      return `${r.op} takes ${countMessage(r.expected)} arguments, got ${r.actual.toString()}`;
    case "BindingName":
      return `let cannot bind ${preview(r.name)}: names are non-empty, without '.' or a leading '$'`;
    case "BindingShape":
      return "a let binding is [name, expression]";
    case "BindingsShape":
      return "let takes [bindings, body]";
    case "DuplicateBinding":
      return "let binds a name twice";
    case "UnboundBinding":
      return `the binding ${preview(r.name)} is not bound`;
    case "ArrayCall": {
      const name = spelling(r.call);
      const call = r.call.kind === "Removed" ? `"${name}" is not an operation: ${removedHint(r.call.op)}` : `write the call as {"${name}": [...]}`;
      return `an array may not start with "${name}", which reads as a call: ${call}; quote data as {"literal": [...]}, or start it with {"literal": "${name}"}`;
    }
    case "RemovedOperation":
      return `"${r.op}" is not an operation: ${removedHint(r.op)}`;
    case "UnknownOperation":
      return `unknown operation ${preview(r.name)}: write single-key data as {"object": {...}} or {"literal": {...}}`;
    case "NotAnOperation":
      return `${preview(r.name)} is not an operation of this language version`;
  }
}

export function roleMessage(r: Role): string {
  if (typeof r === "object") {
    switch (r.kind) {
      case "Input":
        return `input[${r.index.toString()}]`;
      case "Sibling":
        return `sibling[${r.index.toString()}]`;
      case "Pair":
        return `pair[${r.index.toString()}]`;
      case "PairG1":
        return `pair[${r.index.toString()}].g1`;
      case "PairG2":
        return `pair[${r.index.toString()}].g2`;
      case "HeadRoot":
        return `${r.head}.root`;
    }
  }
  return r === "rfc6962Leaf" ? "an rfc6962 leaf" : r;
}

const facilityMessage = (f: CryptoFacility): string => {
  switch (f) {
    case "Sp1Groth16Key":
      return "SP1's Groth16 verifying key";
    case "MerkleHashing":
      return "SHA-256 Merkle hashing";
    case "TrieHashing":
      return "SHA-256 trie hashing";
  }
};

export function cryptoMessage(r: CryptoReason): string {
  switch (r.kind) {
    case "Refused":
      return `${roleMessage(r.role)}: ${r.cause.kind} refused it (${r.cause.error.kind})`;
    case "InvalidInput":
      return `${r.family} refused an argument's JavaScript type (${r.cause.kind})`;
    case "Unavailable":
      return `${facilityMessage(r.facility)} is unavailable: ${r.cause.kind}`;
    case "NoRecoveredKey":
      return "the signature recovers no key (r or s out of range, high s, or r not an x-coordinate)";
    case "ByteWidth":
      return `${roleMessage(r.role)}: expected ${r.expected.toString()} bytes, got ${r.actual.toString()}`;
    case "PairCount":
      return `at most ${r.max.toString()} pairs, got ${r.actual.toString()}`;
    case "PairWidth":
      return `pair[${r.index.toString()}]: expected [g1, g2], got ${r.actual.toString()} elements`;
    case "TreeSize":
      return `${r.role}.size is a tree size`;
    case "TreeHead":
      return `${r.role} is a tree head {root, size}`;
    case "ResultEncoding":
      return `the result does not encode: ${r.cause.kind}`;
  }
}

export function typeMessage(r: TypeReason): string {
  switch (r.kind) {
    case "Expected":
      return `${r.role === "argument" ? "" : `${roleMessage(r.role)}: `}expected ${expectedLabel(r.expected)}, got ${kindLabel(r.actual)}`;
    case "Entry":
      return "an entry is [key, value], with a value";
    case "Ordering":
      return `cannot order ${kindLabel(r.left)} and ${kindLabel(r.right)}`;
    case "Length":
      return `cannot take the length of ${kindLabel(r.actual)}`;
    case "TextRendering":
      return `cannot render ${kindLabel(r.actual)} as text`;
    case "Membership":
      return `cannot look for ${kindLabel(r.needle)} in ${kindLabel(r.haystack)}`;
    case "ComputedPath":
      return `a computed path is text or an array of segments, got ${kindLabel(r.actual)}`;
    case "PathSegment":
      return `a path segment is text or an integer, got ${kindLabel(r.actual)}`;
    case "SpreadArgument":
      return `a spread argument is an array, got ${kindLabel(r.actual)}`;
    case "KeyPath":
      return `a key is a string path, got ${kindLabel(r.actual)}`;
  }
}

export function arithmeticMessage(r: ArithmeticReason): string {
  switch (r.kind) {
    case "DivisionByZero":
      return "division by zero";
    case "ExponentRange":
      return `the exponent must be an integer in -${r.limit.toString()}..${r.limit.toString()}`;
    case "NonTerminatingDecimal":
      return `a rational of ${r.numeratorBits.toString()}/${r.denominatorBits.toString()} bits has no finite decimal form (${r.cause.kind})`;
  }
}

export function domainMessage(r: DomainReason): string {
  switch (r.kind) {
    case "EmptySeparator":
      return "the separator must not be empty";
    case "InvalidHex":
      return "expected 0x followed by an even number of lowercase hex digits";
    case "NegativeInteger":
      return `negative integer (${r.cause.kind})`;
    case "PathSegmentWidth":
      return "an integer path segment must fit in 64 bits";
    case "IntegerWidth":
      return `the width must be in 0..${r.max.toString()}`;
    case "IntegerDoesNotFit":
      return `the integer does not fit in ${r.width.toString()} bytes`;
    case "ComputedPath":
      return messageOf(r.cause);
    case "MerkleProfile":
      return 'the only optional profile is "rfc6962"';
    case "TrieModeShape":
      return 'a mode is {"fixed": n} or {"variable": max}';
    case "TrieMode":
      return `${MODE_MESSAGE}: ${r.cause.kind}`;
  }
}

export function limitMessage(r: LimitReason): string {
  switch (r.kind) {
    case "CountBound":
      return "a count past the integer bound";
    case "NumberBits":
      return `${r.op}: a number exceeds ${r.max.toString()} bits`;
    case "NumberValue":
      return `${r.op}: no number: ${r.cause.kind}`;
    case "ResultBits":
      return `${r.op}: the result would exceed ${r.max.toString()} bits`;
    case "ValueWeight":
      return `${r.where}: the result exceeds weight ${r.max.toString()}`;
    case "UnpairedSurrogate":
      return `${r.where}: text with an unpaired surrogate`;
    case "NotBytes":
      return `${r.where}: not bytes`;
    case "Canonical":
      return r.cause.kind === "DepthExceeded" ? `${r.where}: nests deeper than ${r.cause.limit.toString()}` : `${r.where}: ${r.cause.kind}`;
    case "KeyBytes":
      return `${r.op}: a byte string past ${r.max.toString()} bytes`;
    case "DedupElements":
      return `${r.op}: an array has more than ${r.max.toString()} elements`;
    case "KeyEncoding":
      return `${r.op}: the encoding exceeds ${r.max.toString()} bytes (${r.cause.kind})`;
    case "SurfaceDepth":
      return `the program's JSON surface nests ${r.actual.toString()} deep, deeper than ${r.max.toString()}`;
    case "ProgramSize":
      return `the program is larger than ${r.max.toString()}`;
    case "ProgramDepth":
      return `the program nests deeper than ${r.max.toString()}`;
    case "CanonicalDepth":
      return `the program nests deeper than its canonical form allows (${r.cause.limit.toString()} levels)`;
    case "CanonicalWeight":
      return `the form weighs more than any program's, ${r.max.toString()}`;
    case "ProgramEncoding":
      return `the program's encoding is over the encoding ceiling: ${r.cause.kind}`;
    case "NegativeGas":
      return "a gas limit is negative";
    case "GasRange":
      return `a gas limit of ${BigInt(r.requested).toString(2).length.toString()} bits is over 2^53 - 1`;
  }
}

// ---- reading an error a caller passes

/** What {@link siteOf} gives for something that is not a JLVM error: a typed sentinel, so the input is never echoed. */
export const NOT_A_JLVM_ERROR: unique symbol = Symbol("not a JLVM error");

/**
 * Where an operation-level error arose: its normative `op`; `undefined` for `Malformed`, `Limit` and `OutOfGas`.
 * What a caller passes past the types is read once per field, guarded, and something that is not a JLVM error (not an
 * object, a revoked Proxy, one revoked while it is read, an unknown kind, or an `op` that is no site) is
 * {@link NOT_A_JLVM_ERROR}. An exception the caller's own code raises (a getter, a trap) propagates.
 */
export function siteOf(e: JlvmWireError): JlvmSite | undefined | typeof NOT_A_JLVM_ERROR {
  const given: unknown = e;
  if (!isResult(given)) return NOT_A_JLVM_ERROR;
  const kind: unknown = readGuarded(given, "kind");
  switch (kind) {
    case "Type":
    case "Arity":
    case "Arithmetic":
    case "Domain":
    case "Crypto": {
      const op: unknown = readGuarded(given, "op");
      return isSite(op) ? op : NOT_A_JLVM_ERROR;
    }
    case "Malformed":
    case "Limit":
    case "OutOfGas":
      return undefined;
    default:
      return NOT_A_JLVM_ERROR;
  }
}

/** Whether `x` is a site: an operation's own wire name, or `var`. */
function isSite(x: unknown): x is JlvmSite {
  return x === "var" || (typeof x === "string" && opFromWire(x) !== undefined);
}
