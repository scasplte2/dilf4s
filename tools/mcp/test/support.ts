import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";

import { ArrayValue, cbor, type codec, type DecodeFailure, describeFailure, fromHex, json, MapValue, models, Preview, type Result, type Value } from "@kd5ujc/dilf4s-core";
import { Client } from "@modelcontextprotocol/sdk/client/index.js";
import { InMemoryTransport } from "@modelcontextprotocol/sdk/inMemory.js";
import { expect } from "vitest";

import { createServer, type ServerOptions } from "../src/index.js";

/** The repository root, for the shared vectors and the specification. */
export const repoDir = fileURLToPath(new URL("../../../", import.meta.url));

export function expectOk<T, E>(r: Result<T, E>, what: string): T {
  if (!r.ok) throw new Error(`${what}: ${JSON.stringify(r.error, (_, x: unknown) => (typeof x === "bigint" ? x.toString() : x))}`);
  return r.value;
}

/** A vector file parsed with core's JSON parser and decoded into its generated type. */
export function loadVectors<T>(file: string, c: codec.Codec<T>): T {
  const value = expectOk(json.parse(readFileSync(`${repoDir}shared/vectors/${file}`, "utf8")), `${file} is canonical JSON`);
  const decoded = c.decode(value);
  if (!decoded.ok) throw new Error(`${file} does not fit its schema: ${describeFailure(decoded.error)}`);
  return decoded.value;
}

const key = (k: string): DecodeFailure["path"][number] => ({ kind: "Key", key: Preview.of(k) });

/**
 * The one `jlvm_v1.json` case this SDK's generated codec cannot hold, by name, and the exact refusal decoding its row
 * (`jlvm-case`) gives: `pmt_verify` with a 2^100 depth, whose PoseidonMerkle `Depth` records the depth clamped to
 * 2^63 - 1, past the safe integers a generated signed field holds here. Once the schema records that depth by its sign
 * and bit length, the row decodes and {@link loadJlvmVectors} fails until this exclusion goes.
 */
export const UNREPRESENTABLE = {
  name: "dilf4s pmt_verify: depth binding: a 2^100 depth",
  failure: {
    path: [key("outcome"), key("error"), key("cause"), key("error"), key("depth")],
    reason: { kind: "IntegerRange", bits: 63, lower: { kind: "Exact", value: -(2n ** 53n - 1n) }, upper: { kind: "Exact", value: 2n ** 53n - 1n } },
  } satisfies DecodeFailure,
} as const;

/** `jlvm_v1.json` decoded without {@link UNREPRESENTABLE}'s case, and that case read without its outcome. */
export interface JlvmVectorFile {
  readonly vectors: models.jlvmVectors.JlvmVectors;
  readonly excluded: Omit<models.jlvmVectors.JlvmCase, "outcome">;
}

const nameOf = (c: Value): string | undefined => {
  const v = c.kind === "map" ? c.get("name") : undefined;
  return v?.kind === "text" ? v.value : undefined;
};

/**
 * `jlvm_v1.json`, every case decoded alone: exactly one is refused, {@link UNREPRESENTABLE}'s, with exactly its refusal,
 * and the file without it decodes whole. Anything else fails the test.
 */
export function loadJlvmVectors(): JlvmVectorFile {
  const file = expectOk(json.parse(readFileSync(`${repoDir}shared/vectors/jlvm_v1.json`, "utf8")), "jlvm_v1.json is canonical JSON");
  const cases = file.kind === "map" ? file.get("cases") : undefined;
  if (file.kind !== "map" || cases?.kind !== "array") throw new Error("jlvm_v1.json has no case array");
  const refused = cases.items.flatMap((c) => {
    const decoded = models.jlvmVectors.JlvmCase.decode(c);
    return decoded.ok ? [] : [{ name: nameOf(c), failure: decoded.error, row: c }];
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
  return { vectors, excluded: rest };
}

const valueOf = (hex: string): Value => expectOk(cbor.decode(expectOk(fromHex(hex), "hex")), "canonical CBOR");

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

/** A `built-value` binding (`jlvm-vectors.cddl`), built with sharing, as the jlvm package's conformance test builds it. */
export function built(b: models.jlvmVectors.BuiltValue): Value {
  let v = valueOf(b.leaf);
  for (const step of b.steps ?? []) {
    if ("copies" in step) v = expectOk(ArrayValue.of(Array.from({ length: Number(step.copies) }, () => v)), "copies");
    else {
      const t = valueOf(step.template);
      for (let i = 0n; i < step.times; i++) v = substitute(t, v);
    }
  }
  return v;
}

/** What a tool call returned: its structured content, as the client validated it against the tool's output schema. */
export interface Called {
  readonly structured: Readonly<Record<string, unknown>>;
  readonly isError: boolean;
  readonly text: string;
}

/** A client connected in memory to a new server, its tools listed first so that it validates every result. */
export async function connected(options?: ServerOptions): Promise<{ readonly call: (name: string, args?: unknown) => Promise<Called>; readonly close: () => Promise<void> }> {
  const made = createServer(options);
  if (!made.ok) throw new Error(`no server: ${JSON.stringify(made.error)}`);
  const [clientSide, serverSide] = InMemoryTransport.createLinkedPair();
  await made.value.connect(serverSide);
  const client = new Client({ name: "dilf4s-mcp-test", version: "0.0.0" });
  await client.connect(clientSide);
  await client.listTools();
  const call = async (name: string, args?: unknown): Promise<Called> => {
    const r = await client.callTool({ name, arguments: args as Record<string, unknown> | undefined });
    const content = r.content as readonly { readonly type: string; readonly text?: string }[];
    const structured = r.structuredContent as Readonly<Record<string, unknown>>;
    const text = content[0]?.text ?? "";
    expect(content, "one text block").toHaveLength(1);
    expect(text, "the text block is the structured content").toBe(JSON.stringify(structured));
    return { structured, isError: r.isError === true, text };
  };
  return { call, close: () => client.close() };
}

/** A refusal's kind, or `undefined` for a success. */
export const refusalKind = (c: Called): string | undefined => (c.structured["ok"] === true ? undefined : (c.structured["refusal"] as { readonly kind: string }).kind);
