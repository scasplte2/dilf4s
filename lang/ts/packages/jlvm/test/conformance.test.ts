/**
 * The conformance vectors `shared/vectors/jlvm_v1.json`, run as the reference's `JlvmVectors.run` runs them: parse the
 * program, the data and the host bindings (the first failure is the outcome, with no gas), add the bindings built with
 * shared parts, then evaluate with the case's gas limit (the file's when absent) and the latest schedule. Every case
 * must give the same value (canonical CBOR) or the same whole error (its wire form, `jlvm-errors.cddl`, every field
 * of which is normative), the same gas and the same warnings in order. Every case runs, and every one is compared but
 * the one this SDK's generated codec cannot hold (`UNREPRESENTABLE`), which is accounted for by name.
 *
 * `JLVM_CASE=<substring>` runs only the matching cases and prints each outcome.
 */
import { json, type models, type TypeMismatch, type Value } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import { Bindings, evaluate, fromCanonical, opNamed, parse, parseValue, toWire, type JlvmError, type Outcome } from "../src/index.js";
import { built, errorJson, expectOk, hex, loadJlvmVectors, readRepoFile, rendered, renderedOutcome, UNREPRESENTABLE } from "./vectors.js";

type Case = models.jlvmVectors.JlvmCase;

const { vectors, excluded } = loadJlvmVectors();

/** {@link UNREPRESENTABLE}'s outcome as the file records it. */
const EXCLUDED_OUTCOME =
  '{"error":{"cause":{"error":{"depth":9223372036854775807,"kind":"Depth"},"kind":"PoseidonMerkle"},"kind":"Crypto","op":"pmt_verify","reason":{"kind":"Refused","role":{"kind":"Depth"}}}}';

/** The refusal of encoding this SDK's error for {@link UNREPRESENTABLE}'s case: its depth is no safe integer. */
const EXCLUDED_REFUSAL = { ok: false, error: { kind: "TypeMismatch", reason: { kind: "ValueType", expected: "wholeNumber" } } };

/** A text input's refusal: a JLVM error, never a TypeMismatch (a vector's text is text). */
const jlvmError = (e: JlvmError | TypeMismatch): JlvmError => (e.kind === "TypeMismatch" ? expect.unreachable("a vector's text is text") : e);

const failed = (e: JlvmError | TypeMismatch): Outcome => ({ gasUsed: 0, result: { ok: false, error: jlvmError(e) }, warnings: [] });

/** `JlvmVectors.run`: the first parse failure (program, then data, then bindings) is the outcome, with no gas. */
export function run(c: Omit<Case, "outcome">, defaultLimit: bigint): Outcome {
  const program = parse(c.program);
  if (!program.ok) return failed(program.error);
  const data = parseValue(c.data);
  if (!data.ok) return failed(data.error);
  const env: [string, Value][] = [];
  for (const [k, v] of c.env ?? []) {
    const x = parseValue(v);
    if (!x.ok) return failed(x.error);
    env.push([k, x.value]);
  }
  for (const [k, b] of c.built ?? []) env.push([k, built(b)]);
  const bindings = expectOk(Bindings.of(env), "the host bindings");
  return expectOk(evaluate(program.value, data.value, { env: bindings, gasLimit: Number(c.gasLimit ?? defaultLimit) }), "evaluates");
}

describe("jlvm_v1.json", { timeout: 600_000 }, () => {
  it("every case gives the vector's outcome, whole, its gas and its warnings", () => {
    // with UNREPRESENTABLE's, 3468 cases and 2312 errors
    expect(vectors.cases).toHaveLength(3467);
    expect(vectors.cases.filter((c) => "error" in c.outcome)).toHaveLength(2311);
    const filter = process.env["JLVM_CASE"];
    let passed = 0;
    const failures: string[] = [];
    for (const c of vectors.cases) {
      if (filter !== undefined && !c.name.includes(filter)) continue;
      const o = run(c, vectors.gasLimit);
      if (filter !== undefined) console.log(`${c.name}: ${renderedOutcome(o)} gas ${o.gasUsed.toString()}`);
      const [want, got] = [rendered(c.outcome), renderedOutcome(o)];
      if (want !== got) failures.push(`outcome ${c.name}: want ${want}, got ${got}`);
      else if (BigInt(o.gasUsed) !== c.gasUsed) failures.push(`gas ${c.name}: want ${c.gasUsed.toString()}, got ${o.gasUsed.toString()} (${got})`);
      else {
        const warnings = o.warnings.map((w) => ({ kind: w.kind, path: { head: w.path.head, length: BigInt(w.path.length), truncated: w.path.truncated } }));
        expect(warnings, `${c.name}: warnings in order`).toEqual(c.warnings);
        passed++;
      }
    }
    console.log(`jlvm_v1.json: ${passed.toString()} of ${vectors.cases.length.toString()} cases pass`);
    for (const f of failures.slice(0, 60)) console.log(`  ${f}`);
    expect(failures, `${failures.length.toString()} cases differ`).toEqual([]);
    const selected = vectors.cases.filter(c => filter === undefined || c.name.includes(filter)).length;
    expect(selected, "JLVM_CASE matched no cases").not.toBe(0);
    expect(passed).toBe(selected);
  });

  it("the one case this SDK cannot hold is refused by its name and exact reason, and gives the reference's error but that depth", () => {
    // the row's outcome, which is what the codec refuses, as the file has it
    const outcome = excluded.row.get("outcome") ?? expect.unreachable("the row has an outcome");
    expect(expectOk(json.renderWithin(outcome, json.MAX_RENDER_BYTES), "renders")).toBe(EXCLUDED_OUTCOME);
    // the rest of the row, read without that outcome
    const c = excluded.case;
    expect(c.name).toBe(UNREPRESENTABLE.name);
    const o = run(c, vectors.gasLimit);
    expect(BigInt(o.gasUsed), "its gas").toBe(c.gasUsed);
    expect(o.warnings, "its warnings").toEqual(c.warnings);
    const e = o.result.ok ? expect.unreachable("pmt_verify refuses a 2^100 depth") : o.result.error;
    // the reference's error, Refused with role Depth and the PoseidonMerkle Depth cause, whose depth this SDK holds as
    // the number nearest 2^63 - 1, 2^63, which is no safe integer and which the codec refuses to encode
    expect(toWire(e)).toStrictEqual({
      kind: "Crypto",
      op: "pmt_verify",
      reason: { kind: "Refused", role: { kind: "Depth" } },
      cause: { kind: "PoseidonMerkle", error: { kind: "Depth", depth: 2 ** 63 } },
    });
    expect(errorJson(e)).toStrictEqual(EXCLUDED_REFUSAL);
  });

  it("every program the parser refuses is refused with its case row's whole error", () => {
    const refusals = readRepoFile("shared/vectors/jlvm_parse_refusals_v1.tsv").trimEnd().split("\n").map((l) => l.split("\t")[0] ?? "");
    expect(refusals).toHaveLength(74);
    const byName = new Map(vectors.cases.map((c) => [c.name, c] as const));
    for (const name of refusals) {
      const c = byName.get(name) ?? expect.unreachable(`${name} is a case`);
      const p = parse(c.program);
      const e = p.ok ? expect.unreachable(`${name}: its program is refused`) : jlvmError(p.error);
      expect(`error ${JSON.stringify(errorJson(e))}`, name).toBe(rendered(c.outcome));
    }
  });

  it("every canonical form is read as its row says, its refusals whole and in the normative order (jlvm.md section 1)", () => {
    expect(vectors.decodings.length).toBe(10);
    expect(vectors.decodings.filter((d) => "error" in d.outcome)).toHaveLength(8);
    for (const row of vectors.decodings) {
      const r = fromCanonical(built(row.form));
      const got = r.ok ? `value ${hex(expectOk(r.value.encode(), "encodes"))}` : `error ${JSON.stringify(errorJson(jlvmError(r.error)))}`;
      expect(got, row.name).toBe(rendered(row.outcome));
    }
  });

  it("every alias parses to the program its own name writes, with the row's canonical form and identity", () => {
    expect(vectors.aliases).toHaveLength(4);
    for (const row of vectors.aliases) {
      const alias = expectOk(parse(row.program), row.alias);
      const own = expectOk(parse(row.own), row.op);
      const encoded = hex(expectOk(alias.encode(), "encodes"));
      expect(encoded, `${row.alias}: its canonical form`).toBe(row.cbor);
      expect(hex(expectOk(own.encode(), "encodes")), `${row.alias} parses as ${row.op}`).toBe(encoded);
      expect(hex(expectOk(alias.id(), "an identity")), `${row.alias}: its identity`).toBe(row.id);
      expect(opNamed(row.alias), `${row.alias} names ${row.op}`).toBe(row.op);
      expect(encoded.includes(hex(new TextEncoder().encode(row.alias))), `${row.alias}: the canonical form never names the alias`).toBe(false);
    }
  });

  it("every error kind of the schema has a row, and a row with op var", () => {
    const errors = vectors.cases.flatMap((c) => ("error" in c.outcome ? [c.outcome.error] : []));
    // keyed by the generated kinds, so a new kind does not compile until it is listed
    const kinds: { readonly [K in models.jlvmErrors.JlvmErrorKind]: K } = {
      Malformed: "Malformed",
      Type: "Type",
      Arity: "Arity",
      Arithmetic: "Arithmetic",
      Domain: "Domain",
      Crypto: "Crypto",
      Limit: "Limit",
      OutOfGas: "OutOfGas",
    };
    expect(Object.values(kinds).filter((k) => !errors.some((e) => e.kind === k)), "kinds without a row").toEqual([]);
    expect(errors.filter((e) => "op" in e && e.op === "var").length, "rows with op var").toBe(4);
  });
});
