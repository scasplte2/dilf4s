import { readFileSync, readdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";

import { ArrayValue, type BoolValue, type BytesValue, cbor, type DecodeFailure, type IntValue, json, type MapValue, models, Preview, type Result, Value, toHex } from "../src/index.js";
import type { Codec } from "../src/codec.js";
import { describeFailure } from "../src/error.js";

/** The repository's shared/vectors, read at test time. */
export const vectorsDir = fileURLToPath(new URL("../../../../../shared/vectors/", import.meta.url));

export const vectorFiles = (): string[] => readdirSync(vectorsDir).filter((f) => f.endsWith(".json")).sort();

export const readVectors = (file: string): string => readFileSync(vectorsDir + file, "utf8");

/** The value of a success; a failure fails the test with its error. */
export function expectOk<T, E>(r: Result<T, E>, what: string): T {
  if (!r.ok) throw new Error(`${what}: ${JSON.stringify(r.error, (_, x: unknown) => (typeof x === "bigint" ? x.toString() : x))}`);
  return r.value;
}

/** The integer `n`, which a test knows is within the data model's bound (`MAX_INTEGER_BITS`). */
export const int = (n: bigint): IntValue => expectOk(Value.int(n), "an integer within MAX_INTEGER_BITS");

/** The byte string holding a copy of `b`, which a test knows is a `Uint8Array`. */
export const bytesValue = (b: Uint8Array): BytesValue => expectOk(Value.bytes(b), "a Uint8Array");

/** The boolean `b`, which a test knows is a boolean. */
export const boolValue = (b: boolean): BoolValue => expectOk(Value.bool(b), "a boolean");

/**
 * The canonical CBOR of the integer `n`, whatever its width: what {@link cbor.encode} writes when `n` is a value, and for
 * a bignum too wide to be one, the bytes a decoder must refuse. Its magnitude is at most 65535 bytes.
 */
export function integerBytes(n: bigint): Uint8Array {
  if (n >= -(1n << 64n) && n < 1n << 64n) return expectOk(cbor.encode(int(n)), "encodes");
  const magnitude = expectOk(cbor.magnitudeBytes(n < 0n ? -1n - n : n), "a magnitude");
  return Uint8Array.from([n < 0n ? 0xc3 : 0xc2, 0x59, magnitude.length >> 8, magnitude.length & 0xff, ...magnitude]);
}

/** A vector file parsed with this SDK's JSON parser and decoded into its generated type. */
export function loadVectors<T>(file: string, codec: Codec<T>): T {
  const value = expectOk(json.parse(readVectors(file)), `${file} is canonical JSON`);
  const decoded = codec.decode(value);
  if (!decoded.ok) throw new Error(`${file} does not fit its schema: ${describeFailure(decoded.error)}`);
  return decoded.value;
}

/** Lowercase hex of bytes, or of a success's bytes; a failure (or what `toHex` refuses) fails the test. */
export const hexOf = (b: Uint8Array | Result<Uint8Array, unknown>): string => expectOk(toHex(b instanceof Uint8Array ? b : expectOk(b, "bytes")), "hex");

const key = (k: string): DecodeFailure["path"][number] => ({ kind: "Key", key: Preview.of(k) });

/**
 * The one `jlvm_v1.json` case this SDK's generated codec cannot hold, by name, and the exact refusal decoding its row
 * (`jlvm-case`) gives: `pmt_verify` with a 2^100 depth, whose PoseidonMerkle `Depth` records the depth clamped to
 * 2^63 - 1, past the safe integers a generated signed field holds here. Once the schema records that depth by its sign
 * and bit length, the row decodes and {@link splitJlvmVectors} fails until this exclusion goes.
 */
export const UNREPRESENTABLE = {
  name: "dilf4s pmt_verify: depth binding: a 2^100 depth",
  failure: {
    path: [key("outcome"), key("error"), key("cause"), key("error"), key("depth")],
    reason: { kind: "IntegerRange", bits: 63, lower: { kind: "Exact", value: -(2n ** 53n - 1n) }, upper: { kind: "Exact", value: 2n ** 53n - 1n } },
  } satisfies DecodeFailure,
} as const;

/** `jlvm_v1.json` decoded without {@link UNREPRESENTABLE}'s case, and that case's row and place in the file. */
export interface JlvmVectorFile {
  readonly vectors: models.jlvmVectors.JlvmVectors;
  readonly excluded: { readonly row: MapValue; readonly index: number };
}

const nameOf = (c: Value): string | undefined => {
  const v = c.kind === "map" ? c.get("name") : undefined;
  return v?.kind === "text" ? v.value : undefined;
};

/**
 * `jlvm_v1.json` as parsed, every case decoded alone: exactly one is refused, {@link UNREPRESENTABLE}'s, with exactly
 * its refusal, and the file without it decodes whole. Anything else fails the test.
 */
export function splitJlvmVectors(file: Value): JlvmVectorFile {
  const cases = file.kind === "map" ? file.get("cases") : undefined;
  if (file.kind !== "map" || cases?.kind !== "array") throw new Error("jlvm_v1.json has no case array");
  const refused = cases.items.flatMap((c, index) => {
    const decoded = models.jlvmVectors.JlvmCase.decode(c);
    return decoded.ok ? [] : [{ name: nameOf(c), failure: decoded.error, row: c, index }];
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
  return { vectors, excluded: { row: only.row, index: only.index } };
}

/** `jlvm_v1.json`, read and split as {@link splitJlvmVectors} splits it. */
export const loadJlvmVectors = (): JlvmVectorFile => splitJlvmVectors(expectOk(json.parse(readVectors("jlvm_v1.json")), "jlvm_v1.json is canonical JSON"));
