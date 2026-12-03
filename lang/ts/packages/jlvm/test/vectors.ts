import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";

import { ArrayValue, cbor, type codec, type DecodeFailure, describeFailure, fromHex, json, MapValue, models, Preview, type Result, toHex, type Value } from "@kd5ujc/dilf4s-core";

import { toWire, type JlvmError, type Outcome } from "../src/index.js";

type Codec<T> = codec.Codec<T>;

/** The repository root, for the shared vectors and the specification. */
export const repoDir = fileURLToPath(new URL("../../../../../", import.meta.url));

export const readRepoFile = (path: string): string => readFileSync(repoDir + path, "utf8");

/** The value of a success; a failure fails the test with its error. */
export function expectOk<T, E>(r: Result<T, E>, what: string): T {
  if (!r.ok) throw new Error(`${what}: ${JSON.stringify(r.error, (_, x: unknown) => (typeof x === "bigint" ? x.toString() : x))}`);
  return r.value;
}

/** The error of a failure; a success fails the test. */
export function expectErr<T, E>(r: Result<T, E>, what: string): E {
  if (r.ok) throw new Error(`${what}: expected a failure`);
  return r.error;
}

/** A vector file parsed with core's JSON parser and decoded into its generated type. */
export function loadVectors<T>(file: string, c: Codec<T>): T {
  const value = expectOk(json.parse(readRepoFile(`shared/vectors/${file}`)), `${file} is canonical JSON`);
  const decoded = c.decode(value);
  if (!decoded.ok) throw new Error(`${file} does not fit its schema: ${describeFailure(decoded.error)}`);
  return decoded.value;
}

export const bytes = (text: string): Uint8Array => expectOk(fromHex(text), "hex");

/** The lowercase hex of bytes a test holds. */
export const hex = (b: Uint8Array): string => expectOk(toHex(b), "bytes");

/** The canonical value of hex CBOR. */
export const valueOf = (hex: string): Value => expectOk(cbor.decode(bytes(hex)), "canonical CBOR");

/** Every text `"$"` in `template` replaced by `inner`, which is shared, never copied. */
function substitute(template: Value, inner: Value): Value {
  switch (template.kind) {
    case "text":
      return template.value === "$" ? inner : template;
    case "array":
      return expectOk(ArrayValue.of(template.items.map((x) => substitute(x, inner))), "a template array");
    case "map":
      return expectOk(MapValue.of(template.entries().map(([k, x]) => [k, substitute(x, inner)] as const)), "a template map");
    case "null":
    case "bool":
    case "int":
    case "rational":
    case "bytes":
      return template;
  }
}

/**
 * A `built-value` binding (`jlvm-vectors.cddl`), built with sharing: from `leaf`, each step in order, so a value far
 * heavier than any text could carry is a few objects, and is never encoded or copied whole.
 */
export function built(b: models.jlvmVectors.BuiltValue): Value {
  let v = valueOf(b.leaf);
  for (const step of b.steps ?? []) {
    if ("copies" in step) {
      const n = Number(step.copies);
      v = expectOk(ArrayValue.of(Array.from({ length: n }, () => v)), "copies");
    } else {
      const t = valueOf(step.template);
      for (let i = 0n; i < step.times; i++) v = substitute(t, v);
    }
  }
  return v;
}

/** The one `jlvm_v1.json` case this SDK's generated codec cannot hold, by name, and the exact refusal decoding it gives. */
export interface Unrepresentable {
  readonly name: string;
  /** The refusal of decoding the case's row (`jlvm-case`), its path from the row. */
  readonly failure: DecodeFailure;
}

const key = (k: string): DecodeFailure["path"][number] => ({ kind: "Key", key: Preview.of(k) });

/**
 * `pmt_verify` with a 2^100 depth: the reference refuses it as PoseidonMerkle `Depth`, recording the depth clamped to
 * 2^63 - 1, past the safe integers a generated signed field holds here (decoded up to 2^53 - 1). Once the schema records
 * this depth by its sign and bit length, the row decodes and {@link loadJlvmVectors} fails until this exclusion goes.
 */
export const UNREPRESENTABLE: Unrepresentable = {
  name: "dilf4s pmt_verify: depth binding: a 2^100 depth",
  failure: {
    path: [key("outcome"), key("error"), key("cause"), key("error"), key("depth")],
    reason: { kind: "IntegerRange", bits: 63, lower: { kind: "Exact", value: -(2n ** 53n - 1n) }, upper: { kind: "Exact", value: 2n ** 53n - 1n } },
  },
};

type Case = models.jlvmVectors.JlvmCase;

/** `jlvm_v1.json` decoded without {@link UNREPRESENTABLE}'s case; that case's row as the file has it, and the row read without its outcome. */
export interface JlvmVectorFile {
  readonly vectors: models.jlvmVectors.JlvmVectors;
  readonly excluded: { readonly row: MapValue; readonly case: Omit<Case, "outcome"> };
}

const text = (m: Value, k: string): string | undefined => {
  const v = m.kind === "map" ? m.get(k) : undefined;
  return v?.kind === "text" ? v.value : undefined;
};

/**
 * `jlvm_v1.json`, every case decoded alone: exactly one is refused, {@link UNREPRESENTABLE}'s, with exactly its refusal,
 * and the file without it decodes whole. Anything else (another case refused, this one refused otherwise, or none
 * refused) fails the test.
 */
export function loadJlvmVectors(): JlvmVectorFile {
  const file = expectOk(json.parse(readRepoFile("shared/vectors/jlvm_v1.json")), "jlvm_v1.json is canonical JSON");
  const cases = file.kind === "map" ? file.get("cases") : undefined;
  if (file.kind !== "map" || cases?.kind !== "array") throw new Error("jlvm_v1.json has no case array");
  const refused = cases.items.flatMap((c) => {
    const decoded = models.jlvmVectors.JlvmCase.decode(c);
    return decoded.ok ? [] : [{ name: text(c, "name"), failure: decoded.error, row: c }];
  });
  const [only] = refused;
  if (refused.length !== 1 || only?.name !== UNREPRESENTABLE.name || only.row.kind !== "map") {
    throw new Error(`jlvm_v1.json: want exactly ${UNREPRESENTABLE.name} refused, got ${JSON.stringify(refused.map((r) => [r.name, describeFailure(r.failure)]))}`);
  }
  if (!isDeepStrictEqual(only.failure, UNREPRESENTABLE.failure)) {
    throw new Error(`${UNREPRESENTABLE.name}: want ${describeFailure(UNREPRESENTABLE.failure)}, got ${describeFailure(only.failure)}`);
  }
  const kept = expectOk(ArrayValue.of(cases.items.filter((c) => c !== only.row)), "the representable cases");
  const vectors = expectOk(models.jlvmVectors.JlvmVectors.decode(expectOk(file.set("cases", kept), "the file without it")), "jlvm_v1.json without it");
  // the row read with a placeholder outcome, which is then dropped: everything but the outcome is the file's
  const placeholder = expectOk(models.jlvmVectors.JlvmOutcome.encode({ cbor: "f6" }), "a placeholder outcome");
  const { outcome: read, ...rest } = expectOk(models.jlvmVectors.JlvmCase.decode(expectOk(only.row.set("outcome", placeholder), "the row")), "the row but its outcome");
  if (!("cbor" in read) || read.cbor !== "f6") throw new Error(`${UNREPRESENTABLE.name}: the placeholder outcome did not read back`);
  return { vectors, excluded: { row: only.row, case: rest } };
}

/** An error's wire form (`jlvm-errors.cddl`) as canonical JSON, or the codec's refusal to encode it. */
export function wireJson(e: models.jlvmErrors.JlvmError): Result<string, unknown> {
  const v = models.jlvmErrors.JlvmError.encode(e);
  return v.ok ? json.renderWithin(v.value, json.MAX_RENDER_BYTES) : v;
}

/** A JLVM error's wire form ({@link toWire}) as canonical JSON, or the codec's refusal to encode it. */
export const errorJson = (e: JlvmError): Result<string, unknown> => wireJson(toWire(e));

/** A row's outcome rendered for comparison: a value's CBOR, or the whole error's canonical JSON. */
export const rendered = (o: models.jlvmVectors.JlvmOutcome): string => ("cbor" in o ? `value ${o.cbor}` : `error ${JSON.stringify(wireJson(o.error))}`);

/** An outcome rendered as {@link rendered} renders a row's. */
export function renderedOutcome(o: Outcome): string {
  return o.result.ok ? `value ${hex(expectOk(cbor.encode(o.result.value), "encodes"))}` : `error ${JSON.stringify(errorJson(o.result.error))}`;
}
