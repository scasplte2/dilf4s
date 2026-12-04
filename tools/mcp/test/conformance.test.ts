/**
 * Every textual conformance vector in `shared/vectors/jlvm_v1.json`, called through `jlvm_evaluate` by an MCP client,
 * each giving the vector's value (canonical CBOR, and its surface JSON exactly when the vector records one) or its
 * error's record (kind, `op`, cause's family and kind, as a statement commits to it), its gas and its warnings. A text
 * that does not parse is a refusal, which the vectors record as that error with no gas. Each error, and each refusal
 * of a text, holds as its typed reason the row's committed error (`outcome.error`, `jlvm-errors.cddl`), compared whole
 * with the file's own JSON, never with what an implementation gives. The rows the server refuses before the JLVM reads
 * them are pinned by name with their whole refusals. Each case's gas limit is sent exactly: as a number when a
 * JavaScript number holds it, else as its digits on the stdio transport. Every proved call of
 * `shared/vectors/zk_jlvm_v1.json` gives the file's statement, whose canonical CBOR is the proof's public values.
 *
 * The cases whose bindings are built with shared parts (`built`) are heavier than any text the server accepts: each is
 * checked to be so.
 */
import { readFileSync } from "node:fs";
import { isDeepStrictEqual } from "node:util";

import { json, models } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import { GAS_CAP_CEILING, MAX_TEXT_BYTES, measure, type RefusalKind, type Where } from "../src/index.js";
import { built, connected, loadVectors, repoDir, serve, settle, type Called } from "./support.js";

type Case = models.jlvmVectors.JlvmCase;

const vectors = loadVectors("jlvm_v1.json", models.jlvmVectors.JlvmVectors);
const zk = loadVectors("zk_jlvm_v1.json", models.zkJlvmVectors.ZkJlvmVectors);

/**
 * Each row's committed error, by name, as the file's JSON holds it: the typed reason a result must hold, read apart
 * from every package under test. Every integer in it is one a JavaScript number holds, as the typed decoding above
 * requires of an error's.
 */
const committed: ReadonlyMap<string, unknown> = new Map(
  (JSON.parse(readFileSync(`${repoDir}shared/vectors/jlvm_v1.json`, "utf8")) as { readonly cases: readonly { readonly name: string; readonly outcome: { readonly error?: unknown } }[] }).cases.map(
    (c) => [c.name, c.outcome.error],
  ),
);

const textual = vectors.cases.filter((c) => c.built === undefined);

const family = (name: string): string => name.toLowerCase();

/** A whole error's record, as a statement commits to it: its kind, its `op`, and a Crypto error's cause's family and kind. */
function record(e: models.jlvmErrors.JlvmError): string {
  const op = "op" in e ? e.op : "none";
  const cause = e.kind === "Crypto" && e.cause !== undefined ? `${family(e.cause.kind)}:${e.cause.error.kind}` : "none";
  return `error ${e.kind} op ${op} cause ${cause}`;
}

/** A case's outcome, rendered for comparison: the value's CBOR and JSON, or the error's record; its gas; its warnings. */
function expected(c: Case): string {
  const o = c.outcome;
  const outcome = "cbor" in o ? `value ${o.cbor} json ${o.json ?? "<none>"}` : record(o.error);
  const warnings = c.warnings.map((w) => ({ kind: w.kind, path: w.path.head, pathBytes: w.path.length.toString(), truncated: w.path.truncated }));
  return `${outcome} gas ${c.gasUsed.toString()} warnings ${JSON.stringify(warnings)}`;
}

/** Whether every text of a case is within the server's measure: its UTF-8 length plus its numbers' exponents. */
function fits(c: Case): boolean {
  return [c.program, c.data, ...(c.env ?? new Map<string, string>()).values()].every((t) => measure(t, MAX_TEXT_BYTES) <= MAX_TEXT_BYTES);
}

interface Shown {
  readonly error?: string;
  readonly op?: string;
  readonly cause?: Readonly<Record<string, string>>;
}

function actual(r: Called): string {
  const s = r.structured;
  if (s["ok"] !== true) {
    const refusal = s["refusal"] as { readonly kind: string };
    return `error ${refusal.kind} op none cause none gas 0 warnings []`;
  }
  const outcome = s["outcome"] as { readonly value?: { readonly cbor?: string; readonly json?: string; readonly omitted?: { readonly json?: string } }; readonly error?: Shown };
  const warnings = (s["warnings"] as readonly { readonly kind: string; readonly path: string; readonly pathBytes: number }[])
    .map((w) => ({ kind: w.kind, path: w.path, pathBytes: w.pathBytes.toString(), truncated: new TextEncoder().encode(w.path).length < w.pathBytes }));
  const tail = ` gas ${String(s["gasUsed"])} warnings ${JSON.stringify(warnings)}`;
  if (outcome.value !== undefined) {
    const j = outcome.value.json ?? (outcome.value.omitted?.json === "NoSurfaceForm" ? "<none>" : `<omitted ${String(outcome.value.omitted?.json)}>`);
    return `value ${outcome.value.cbor ?? "<omitted>"} json ${j}${tail}`;
  }
  const e = outcome.error ?? {};
  const [cause] = Object.entries(e.cause ?? {});
  return `error ${e.error ?? "?"} op ${e.op ?? "none"} cause ${cause === undefined ? "none" : `${family(cause[0])}:${cause[1]}`}${tail}`;
}

/** The typed reason a result holds, or its omission: an error outcome's, or a refusal's; none for a value or the server's own refusal. */
function reasonOf(r: Called): Readonly<Record<string, unknown>> | undefined {
  const s = r.structured;
  const holder = s["ok"] === true ? (s["outcome"] as { readonly error?: Readonly<Record<string, unknown>> }).error : (s["refusal"] as Readonly<Record<string, unknown>>);
  if (holder === undefined) return undefined;
  if ("reason" in holder) return { reason: holder["reason"] };
  return "omitted" in holder ? { omitted: holder["omitted"] } : undefined;
}

/** The refusals the server makes of its arguments before the JLVM reads them: never a JLVM error, so never a reason. */
const ADMISSION: ReadonlySet<RefusalKind> = new Set<RefusalKind>(["InvalidArguments", "UnknownTool", "InputTooLarge", "GasLimitOutOfRange"]);

/** A refusal as a test pins it: its kind and where it arose; its message is presentation only. */
interface Admission {
  readonly kind: RefusalKind;
  readonly where: Where;
}

/** The server's own refusal of a result's arguments, or `undefined` for a result the JLVM gave (a value, an error, or its refusal of a text). */
function admissionOf(r: Called): Admission | undefined {
  if (r.structured["ok"] === true) return undefined;
  const { kind, where } = r.structured["refusal"] as Admission;
  return ADMISSION.has(kind) ? { kind, where } : undefined;
}

/**
 * The rows the server refuses before the JLVM reads them, each with its refusal: two whose texts are past its measure
 * (their exponents pass core's 2^24 budget, so they pass the measure, which counts exponents, by far); one whose limit,
 * 2^53 - 1, is past the server's highest cap; and those whose limit is past 2^53 - 1, which no integer argument the
 * server reads exactly reaches, refused as such, whatever else they hold.
 */
const ADMITTED: ReadonlyMap<string, Admission> = new Map<string, Admission>([
  ["dilf4s JSON exponent budget: a program past it is refused", { kind: "InputTooLarge", where: { argument: "program" } }],
  ["dilf4s JSON exponent budget: a binding past it is refused", { kind: "InputTooLarge", where: { argument: "bindings", binding: "x" } }],
  ["dilf4s gas limit: 2^53 - 1, the largest, is metered like any other", { kind: "GasLimitOutOfRange", where: { argument: "gasLimit" } }],
  ["dilf4s gas limit: 2^53 is Limit, with no gas used", { kind: "InvalidArguments", where: { argument: "gasLimit" } }],
  ["dilf4s gas limit: 2^53 is Limit before the program is compiled", { kind: "InvalidArguments", where: { argument: "gasLimit" } }],
  ["dilf4s gas limit: a program that is not JSON is Malformed, even at 2^53", { kind: "InvalidArguments", where: { argument: "gasLimit" } }],
  ["dilf4s gas limit: a binding that is not JSON is Malformed, even at 2^53", { kind: "InvalidArguments", where: { argument: "gasLimit" } }],
  ["reason: a gas limit of 2^54 - 1 is Limit GasRange by its exact 54 bits", { kind: "InvalidArguments", where: { argument: "gasLimit" } }],
  ["reason: a gas limit of 2^63 - 1 is Limit GasRange by its exact 63 bits", { kind: "InvalidArguments", where: { argument: "gasLimit" } }],
]);

const argsOf = (c: { readonly program: string; readonly data: string; readonly env?: ReadonlyMap<string, string> }, gasLimit: number): Readonly<Record<string, unknown>> => ({
  program: c.program,
  data: c.data,
  bindings: Object.fromEntries(c.env ?? []),
  gasLimit,
});

/**
 * `jlvm_evaluate` of `c` on the stdio transport, its gas limit written as the limit's exact digits: what a client whose
 * JSON carries any integer sends, and which no JavaScript number holds. Its result, as the in-memory client gives one.
 */
async function calledOverStdio(c: Case, limit: bigint): Promise<Called> {
  const { input, replies, close } = await serve(undefined, { gasCap: GAS_CAP_CEILING });
  const args = [`"program":${JSON.stringify(c.program)}`, `"data":${JSON.stringify(c.data)}`, `"bindings":${JSON.stringify(Object.fromEntries(c.env ?? []))}`, `"gasLimit":${limit.toString()}`];
  input.write(`{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"jlvm_evaluate","arguments":{${args.join(",")}}}}\n`);
  await settle(() => replies().length >= 1);
  await close();
  const result = replies()[0]?.result as { readonly structuredContent: Readonly<Record<string, unknown>>; readonly isError?: boolean; readonly content: readonly { readonly text: string }[] };
  return { structured: result.structuredContent, isError: result.isError === true, text: result.content[0]?.text ?? "" };
}

describe("jlvm_v1.json through jlvm_evaluate", { timeout: 600_000 }, () => {
  it("the file holds exactly the textual and built cases this test covers", () => {
    expect(vectors.cases.length, "cases").toBe(3483);
    expect(textual.length, "textual cases").toBe(3456);
    expect(vectors.cases.filter((c) => c.built !== undefined).length, "built cases").toBe(27);
    expect(committed.size, "the file's rows, each named once").toBe(3483);
  });

  it("every text of every case a text carries is within the server's caps, but the rows past the exponent budget", () => {
    expect(textual.filter((c) => !fits(c)).map((c) => c.name)).toEqual(["dilf4s JSON exponent budget: a program past it is refused", "dilf4s JSON exponent budget: a binding past it is refused"]);
  });

  it("each textual case gives the vector's outcome, gas and warnings, its value's JSON included, and each error the row's whole error as its typed reason", async () => {
    // the highest cap, so the cases with a limit past the default run at their own
    const { call, close } = await connected({ gasCap: GAS_CAP_CEILING });
    const failures: string[] = [];
    const admitted = new Map<string, Admission>();
    const overStdio: string[] = [];
    let reasoned = 0;
    for (const c of textual) {
      const limit = c.gasLimit ?? vectors.gasLimit;
      // a limit no JavaScript number holds is sent as its digits, never rounded
      const exact = BigInt(Number(limit)) === limit;
      if (!exact) overStdio.push(c.name);
      const r = exact ? await call("jlvm_evaluate", argsOf(c, Number(limit))) : await calledOverStdio(c, limit);
      const refusal = admissionOf(r);
      if (refusal !== undefined) {
        admitted.set(c.name, refusal);
        if (reasonOf(r) !== undefined) failures.push(`${c.name}: the server's own refusal holds a reason, ${JSON.stringify(reasonOf(r))}`);
        continue;
      }
      const [want, got] = [expected(c), actual(r)];
      if (got !== want) failures.push(`${c.name}: want ${want.slice(0, 300)}, got ${got.slice(0, 300)}`);
      const error = committed.get(c.name);
      const wantReason = error === undefined ? undefined : { reason: error };
      if (wantReason !== undefined) reasoned++;
      if (!isDeepStrictEqual(reasonOf(r), wantReason)) failures.push(`${c.name}: reason want ${JSON.stringify(wantReason)}, got ${JSON.stringify(reasonOf(r))}`);
    }
    await close();
    expect(failures).toEqual([]);
    expect(admitted, "the rows the server refuses before the JLVM, each with its whole refusal").toEqual(ADMITTED);
    expect(overStdio, "the rows whose limit no JavaScript number holds").toEqual([
      "reason: a gas limit of 2^54 - 1 is Limit GasRange by its exact 54 bits",
      "reason: a gas limit of 2^63 - 1 is Limit GasRange by its exact 63 bits",
    ]);
    // every textual case the vectors record as an error holds the row's error as its reason, but the eight of those
    // the server refuses before the JLVM reads them
    expect(textual.filter((c) => "error" in c.outcome).length, "the textual error cases").toBe(2307);
    expect([...ADMITTED.keys()].filter((name) => committed.get(name) !== undefined).length, "the error rows refused before the JLVM").toBe(8);
    expect(reasoned, "the cases whose result holds the row's error as its typed reason").toBe(2299);
  });

  it("each case whose bindings are built with shared parts has a binding no text within the cap can carry", () => {
    const heavy = vectors.cases.filter((c) => c.built !== undefined);
    expect(heavy.length, "the built cases this test checks").toBe(27);
    for (const c of heavy) {
      const renderings = [...(c.built ?? new Map<string, models.jlvmVectors.BuiltValue>()).values()].map((b) => json.renderWithin(built(b), MAX_TEXT_BYTES));
      expect(
        renderings.some((r) => !r.ok && r.error.kind === "TooLarge"),
        `${c.name}: a binding's JSON is longer than ${MAX_TEXT_BYTES.toString()} bytes`,
      ).toBe(true);
    }
  });
});

describe("zk_jlvm_v1.json through jlvm_evaluate", { timeout: 120_000 }, () => {
  it("each call's statement is the file's, and its canonical CBOR is the proof's public values", async () => {
    const { call, close } = await connected();
    expect(zk.calls.length).toBe(8);
    for (const c of zk.calls) {
      const limit = Number(c.gasLimit);
      expect(BigInt(limit), `${c.name}: a limit a number holds exactly`).toBe(c.gasLimit);
      const r = await call("jlvm_evaluate", argsOf(c, limit));
      expect(r.structured["ok"], c.name).toBe(true);
      const s = r.structured["statement"] as Readonly<Record<string, unknown>>;
      expect({ program: s["program"], input: s["input"], bindings: s["bindings"], gasUsed: s["gasUsed"] }, `${c.name}: the digests`).toEqual({
        program: c.statement.program,
        input: c.statement.input,
        bindings: c.statement.bindings,
        gasUsed: Number(c.statement.gasUsed),
      });
      expect(r.structured["statementCbor"], `${c.name}: the public values`).toBe(c.publicValues);
    }
    await close();
  });
});
