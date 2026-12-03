/**
 * Every textual conformance vector in `shared/vectors/jlvm_v1.json`, called through `jlvm_evaluate` by an MCP client
 * in memory, each giving the vector's value (canonical CBOR, and its surface JSON exactly when the vector records one)
 * or its error's record (kind, `op`, cause's family and kind, as a statement commits to it), its gas and its warnings.
 * A text that does not parse is a refusal, which the vectors record as that error with no gas. Each error, and each
 * refusal of a text, holds as its typed reason exactly the wire form (`jlvm-errors.cddl`) of the error the jlvm package
 * gives for the same case, which the jlvm package's conformance test compares with the row's whole error. The one case
 * whose row this SDK cannot hold (`UNREPRESENTABLE`) is run by name: its record is the jlvm package's, its reason
 * omitted as NotEncodable. Every proved call of
 * `shared/vectors/zk_jlvm_v1.json` gives the file's statement, whose canonical CBOR is the proof's public values.
 *
 * The cases whose bindings are built with shared parts (`built`) are heavier than any text the server accepts: each is
 * checked to be so.
 */
import { isDeepStrictEqual } from "node:util";

import { json, models, type Value } from "@kd5ujc/dilf4s-core";
import { Bindings, evaluate, parse, parseValue, toWire, type JlvmError } from "@kd5ujc/dilf4s-jlvm";
import { describe, expect, it } from "vitest";

import { GAS_CAP_CEILING, MAX_TEXT_BYTES, measure } from "../src/index.js";
import { built, connected, expectOk, loadJlvmVectors, loadVectors, UNREPRESENTABLE, type Called } from "./support.js";

type Case = models.jlvmVectors.JlvmCase;

/** A case without its outcome: what is run. */
type Input = Omit<Case, "outcome">;

const { vectors, excluded } = loadJlvmVectors();
const zk = loadVectors("zk_jlvm_v1.json", models.zkJlvmVectors.ZkJlvmVectors);

const textual = vectors.cases.filter((c) => c.built === undefined);

const family = (name: string): string => name.toLowerCase();

/** A whole error's record, as a statement commits to it: its kind, its `op`, and a Crypto error's cause's family and kind. */
function record(e: models.jlvmErrors.JlvmError): string {
  const op = "op" in e ? e.op : "none";
  const cause = e.kind === "Crypto" && e.cause !== undefined ? `${family(e.cause.kind)}:${e.cause.error.kind}` : "none";
  return `error ${e.kind} op ${op} cause ${cause}`;
}

/** A case's outcome, rendered for comparison: the value's CBOR and JSON, or the error's record; its gas; its warnings. */
function expected(c: Input, o: models.jlvmVectors.JlvmOutcome): string {
  const outcome = "cbor" in o ? `value ${o.cbor} json ${o.json ?? "<none>"}` : record(o.error);
  const warnings = c.warnings.map((w) => ({ kind: w.kind, path: w.path.head, pathBytes: w.path.length.toString(), truncated: w.path.truncated }));
  return `${outcome} gas ${c.gasUsed.toString()} warnings ${JSON.stringify(warnings)}`;
}

/** Whether every text of a case is within the server's measure: its UTF-8 length plus its numbers' exponents. */
function fits(c: Input): boolean {
  return [c.program, c.data, ...(c.env ?? new Map<string, string>()).values()].every((t) => measure(t, MAX_TEXT_BYTES) <= MAX_TEXT_BYTES);
}

/**
 * What the server answers for a case: a text past its measure, or a limit past its highest cap, never reaches the
 * JLVM. A text past the measure is `InputTooLarge`; a limit past 2^53 is not a whole number JSON carries exactly, so it
 * is `InvalidArguments`; one past the cap is `GasLimitOutOfRange` (server.test.ts).
 */
function expectedOf(c: Input, outcome: models.jlvmVectors.JlvmOutcome, limit: bigint): string {
  const refused = (kind: string): string => `error ${kind} op none cause none gas 0 warnings []`;
  // a text past the server's measure is refused before anything is read
  if (!fits(c)) return refused("InputTooLarge");
  if (limit > BigInt(Number.MAX_SAFE_INTEGER)) return refused("InvalidArguments");
  if (limit > BigInt(GAS_CAP_CEILING)) return refused("GasLimitOutOfRange");
  return expected(c, outcome);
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

/**
 * The case's error, run by the jlvm package directly as the vectors run a case (the program, the data, then each
 * binding in order; the first refusal wins), or `undefined` for a value or a case the server refuses before the JLVM.
 */
function direct(c: Input, limit: bigint): JlvmError | undefined {
  if (!fits(c) || limit > BigInt(GAS_CAP_CEILING)) return undefined;
  const program = parse(c.program);
  if (!program.ok) return program.error.kind === "TypeMismatch" ? undefined : program.error;
  const data = parseValue(c.data);
  if (!data.ok) return data.error.kind === "TypeMismatch" ? undefined : data.error;
  const env: [string, Value][] = [];
  for (const [k, t] of c.env ?? []) {
    const v = parseValue(t);
    if (!v.ok) return v.error.kind === "TypeMismatch" ? undefined : v.error;
    env.push([k, v.value]);
  }
  const o = expectOk(evaluate(program.value, data.value, { env: expectOk(Bindings.of(env), "the bindings"), gasLimit: Number(limit) }), "evaluates");
  return o.result.ok ? undefined : o.result.error;
}

/** An error's wire form as its canonical JSON, what the tool's typed reason is; or, if it does not encode, its omission. */
function wireJson(e: JlvmError): Readonly<Record<string, unknown>> {
  const v = models.jlvmErrors.JlvmError.encode(toWire(e));
  if (!v.ok) return { omitted: { reason: "NotEncodable" } };
  const reason: unknown = JSON.parse(expectOk(json.renderWithin(v.value, json.MAX_RENDER_BYTES), "renders"));
  return { reason };
}

/** The typed reason a result holds, or its omission: an error outcome's, or a refusal's; none for a value or the server's own refusal. */
function reasonOf(r: Called): Readonly<Record<string, unknown>> | undefined {
  const s = r.structured;
  const holder = s["ok"] === true ? (s["outcome"] as { readonly error?: Readonly<Record<string, unknown>> }).error : (s["refusal"] as Readonly<Record<string, unknown>>);
  if (holder === undefined) return undefined;
  if ("reason" in holder) return { reason: holder["reason"] };
  return "omitted" in holder ? { omitted: holder["omitted"] } : undefined;
}

const argsOf = (c: { readonly program: string; readonly data: string; readonly env?: ReadonlyMap<string, string>; readonly gasLimit?: bigint }, defaultLimit: bigint): Readonly<Record<string, unknown>> => ({
  program: c.program,
  data: c.data,
  bindings: Object.fromEntries(c.env ?? []),
  gasLimit: Number(c.gasLimit ?? defaultLimit),
});

describe("jlvm_v1.json through jlvm_evaluate", { timeout: 600_000 }, () => {
  it("the file holds exactly the textual and built cases this test covers", () => {
    // with UNREPRESENTABLE's, a textual case: 3468 cases, 3447 textual
    expect(excluded.name).toBe(UNREPRESENTABLE.name);
    expect(excluded.built, "UNREPRESENTABLE's case is textual").toBeUndefined();
    expect(vectors.cases.length, "cases").toBe(3467);
    expect(textual.length, "textual cases").toBe(3446);
    expect(vectors.cases.filter((c) => c.built !== undefined).length, "built cases").toBe(21);
  });

  it("every text of every case a text carries is within the server's caps, but the rows past the exponent budget", () => {
    // their exponents pass core's 2^24 budget, so they pass the server's measure (which counts exponents) by far
    expect(textual.filter((c) => !fits(c)).map((c) => c.name)).toEqual(["dilf4s JSON exponent budget: a program past it is refused", "dilf4s JSON exponent budget: a binding past it is refused"]);
  });

  it("each textual case gives the vector's outcome, gas and warnings, its value's JSON included, and each error its typed reason", async () => {
    // the highest cap, so the cases with a limit past the default run at their own
    const { call, close } = await connected({ gasCap: GAS_CAP_CEILING });
    const failures: string[] = [];
    let reasoned = 0;
    const unreasoned: string[] = [];
    const omitted: string[] = [];
    for (const c of textual) {
      const r = await call("jlvm_evaluate", argsOf(c, vectors.gasLimit));
      const got = actual(r);
      const limit = c.gasLimit ?? vectors.gasLimit;
      const want = expectedOf(c, c.outcome, limit);
      if (got !== want) failures.push(`${c.name}: want ${want.slice(0, 300)}, got ${got.slice(0, 300)}`);
      const e = direct(c, limit);
      const wantReason = e === undefined ? undefined : wireJson(e);
      if (wantReason !== undefined && "reason" in wantReason) reasoned++;
      else if (wantReason !== undefined) omitted.push(c.name);
      else if ("error" in c.outcome) unreasoned.push(c.name);
      if (!isDeepStrictEqual(reasonOf(r), wantReason)) failures.push(`${c.name}: reason want ${JSON.stringify(wantReason)}, got ${JSON.stringify(reasonOf(r))}`);
    }
    await close();
    expect(failures).toEqual([]);
    // every textual case the vectors record as an error, but those the server refuses before the JLVM reads them: two
    // past its measure, four past its highest gas cap
    // and UNREPRESENTABLE's, an error, below: 2298 textual error cases, 2291 with a reason
    expect(textual.filter((c) => "error" in c.outcome).length, "the textual error cases").toBe(2297);
    expect(reasoned, "the cases whose result holds a typed reason").toBe(2291);
    expect(omitted, "the cases whose reason is omitted").toEqual([]);
    expect(unreasoned).toEqual([
      "dilf4s JSON exponent budget: a program past it is refused",
      "dilf4s JSON exponent budget: a binding past it is refused",
      "dilf4s gas limit: 2^53 is Limit, with no gas used",
      "dilf4s gas limit: 2^53 is Limit before the program is compiled",
      "dilf4s gas limit: a program that is not JSON is Malformed, even at 2^53",
      "dilf4s gas limit: a binding that is not JSON is Malformed, even at 2^53",
    ].sort((a, b) => textual.findIndex((c) => c.name === a) - textual.findIndex((c) => c.name === b)));
  });

  it("UNREPRESENTABLE's case gives the jlvm package's record, gas and warnings, its reason omitted as NotEncodable", async () => {
    // the depth asked for, saturated to 2^63 - 1, is past what TypeScript's model of PoseidonMerkle's Depth holds (a
    // safe integer): its record and message are shown, and the reason is omitted, said to be NotEncodable
    const { call, close } = await connected({ gasCap: GAS_CAP_CEILING });
    const r = await call("jlvm_evaluate", argsOf(excluded, vectors.gasLimit));
    await close();
    const e = direct(excluded, excluded.gasLimit ?? vectors.gasLimit) ?? expect.unreachable("pmt_verify refuses a 2^100 depth");
    expect(record(toWire(e))).toBe("error Crypto op pmt_verify cause poseidonmerkle:Depth");
    expect(actual(r)).toBe(expectedOf(excluded, { error: toWire(e) }, excluded.gasLimit ?? vectors.gasLimit));
    expect(wireJson(e)).toStrictEqual({ omitted: { reason: "NotEncodable" } });
    expect(reasonOf(r)).toStrictEqual({ omitted: { reason: "NotEncodable" } });
  });

  it("each case whose bindings are built with shared parts has a binding no text within the cap can carry", () => {
    const heavy = vectors.cases.filter((c) => c.built !== undefined);
    expect(heavy.length, "the built cases this test checks").toBe(21);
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
      const r = await call("jlvm_evaluate", argsOf(c, 0n));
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
