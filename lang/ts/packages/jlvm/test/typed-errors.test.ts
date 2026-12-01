// A guard on the package's sources: a failure is built only from a typed reason (error.ts), and its message is that
// reason's presentation, rendered in error.ts and read nowhere else. A new string-built error fails here.
import { readdirSync, readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

import { Preview, type Value } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import { evaluate, parse, parseValue, type JlvmError } from "../src/index.js";
import { expectErr, expectOk } from "./vectors.js";

const SRC = fileURLToPath(new URL("../src/", import.meta.url));
const FILES = readdirSync(SRC)
  .filter((f) => f.endsWith(".ts"))
  .sort();
const source = (f: string): string => readFileSync(`${SRC}${f}`, "utf8");

/** A line that is only a comment: prose may name what the code never does. */
const commentOnly = (line: string): boolean => /^\s*(\/\/|\/\*|\*)/.test(line);

/** The code lines of `f` that match `pattern`, as `file:line`. */
function hits(f: string, pattern: RegExp): readonly string[] {
  return source(f)
    .split("\n")
    .flatMap((line, i) => (!commentOnly(line) && pattern.test(line) ? [`${f}:${(i + 1).toString()}`] : []));
}

const everywhere = (pattern: RegExp, except: readonly string[] = []): readonly string[] => FILES.filter((f) => !except.includes(f)).flatMap((f) => hits(f, pattern));

describe("the JLVM's errors are typed", () => {
  it("reads exactly the package's source files", () => {
    expect(FILES).toEqual(["ast.ts", "bindings.ts", "crypto.ts", "error.ts", "gas.ts", "index.ts", "machine.ts", "node.ts", "op.ts", "ops.ts", "radix.ts", "ratio.ts", "render.ts", "surface.ts", "values.ts"]);
  });

  it("never throws", () => {
    expect(everywhere(/\bthrow\b|\bnew Error\(/)).toEqual([]);
  });

  it("passes no string as a reason to an error constructor", () => {
    const reasonFirst = /\b(malformed|limit)\(\s*["'`]/;
    const reasonSecond = /\b(typeError|arity|arithmetic|domain|cryptoError|crypto|expectedKind)\(\s*[^,()]*,\s*["'`]/;
    expect(everywhere(reasonFirst)).toEqual([]);
    expect(everywhere(reasonSecond).filter((at) => !EXPECTED_KIND_LITERALS.has(at))).toEqual([]);
  });

  it("builds no error object with a message outside error.ts", () => {
    expect(everywhere(/\bmessage\s*:\s*[`"'a-z]/, ["error.ts"])).toEqual([]);
  });

  it("reads no error's rendered message outside error.ts", () => {
    expect(everywhere(/\.message\b/, ["error.ts"])).toEqual([]);
  });

  it("builds a core TypeMismatch from text only at the sites core's own type still requires", () => {
    // core's `TypeMismatch` carries its reason as text (a core-wide migration); these are the JLVM's only producers
    const files = everywhere(/kind:\s*"TypeMismatch",\s*reason:/).map((at) => at.slice(0, at.indexOf(":")));
    expect(files).toEqual(["ast.ts", "ast.ts", "ast.ts", "bindings.ts", "index.ts"]);
  });
});

/** `expectedKind(op, "<kind>", v)`: the expected kind is a closed `ExpectedKind` literal, not a message. */
const EXPECTED_KIND_LITERALS: ReadonlySet<string> = new Set(everywhere(/\bexpectedKind\(\s*[^,()]*,\s*"(number|integer|string|string key|array|object|bytes|bytes or hex text|bytes or a string)"/));

const NO_DATA: Value = expectOk(parseValue("{}"), "data");

/** The error evaluating `text` fails with, at the default gas limit. */
function failure(text: string, gasLimit?: number): JlvmError {
  const p = expectOk(parse(text), text);
  const o = expectOk(evaluate(p, NO_DATA, gasLimit === undefined ? {} : { gasLimit }), "evaluates");
  return expectErr(o.result, text);
}

describe("each failure carries its typed reason and retained cause", () => {
  it("a parse failure: the path, previewed, in its reason", () => {
    const e = expectErr(parse('{"var": "a..b"}'), "an empty segment");
    expect(e).toEqual({ kind: "Malformed", reason: { kind: "EmptyPathSegment", path: Preview.of("a..b") }, message: 'empty segment in var path "a..b" (UTF-8 length 4)' });
  });

  it("an unknown operation, and a removed one, by name", () => {
    expect(expectErr(parse('{"nope": 1}'), "unknown")).toMatchObject({ kind: "Malformed", reason: { kind: "UnknownOperation", name: Preview.of("nope") } });
    expect(expectErr(parse('{"noop": 1}'), "removed")).toMatchObject({ kind: "Malformed", reason: { kind: "RemovedOperation", op: "noop" } });
    expect(expectErr(parse('["noop", 1]'), "an array call")).toMatchObject({ kind: "Malformed", reason: { kind: "ArrayCall", name: Preview.of("noop"), removed: "noop" } });
  });

  it("a form's argument count", () => {
    expect(failure('{"reduce": [[1]]}')).toMatchObject({ kind: "Malformed", reason: { kind: "FormArguments", op: "reduce", expected: { kind: "Between", min: 2, max: 3 }, actual: 1 } });
  });

  it("an operand's kind: what was expected and what was given", () => {
    expect(failure('{"+": [1, "a"]}')).toMatchObject({ kind: "Type", op: "+", reason: { kind: "Expected", expected: "number", actual: "text", role: "argument" } });
    expect(failure('{"<": [1, "a"]}')).toMatchObject({ kind: "Type", op: "<", reason: { kind: "Ordering", left: "int", right: "text" } });
  });

  it("an operation's argument count", () => {
    expect(failure('{"substr": ["a"]}')).toEqual({ kind: "Arity", op: "substr", expected: { kind: "Between", min: 2, max: 3 }, actual: 1, message: "takes 2 to 3 arguments, got 1" });
  });

  it("arithmetic and domain refusals", () => {
    expect(failure('{"/": [1, 0]}')).toEqual({ kind: "Arithmetic", op: "/", reason: { kind: "DivisionByZero" }, message: "division by zero" });
    expect(failure('{"int_to_bytes": [256, 1]}')).toMatchObject({ kind: "Domain", op: "int_to_bytes", reason: { kind: "IntegerDoesNotFit", width: 1 } });
  });

  it("a computed path that does not parse keeps the parse failure as its cause", () => {
    expect(failure('{"var": {"cat": ["a.", ".b"]}}')).toEqual({
      kind: "Domain",
      op: "var",
      reason: { kind: "ComputedPath", cause: { kind: "Malformed", reason: { kind: "EmptyPathSegment", path: Preview.of("a..b") }, message: 'empty segment in var path "a..b" (UTF-8 length 4)' } },
      message: 'empty segment in var path "a..b" (UTF-8 length 4)',
    });
  });

  it("a gas limit out of range", () => {
    expect(failure("1", -1)).toMatchObject({ kind: "Limit", reason: { kind: "NegativeGas", requested: -1 } });
  });

  it("a Crypto check of the operation's own has no normative cause", () => {
    const e = failure('{"bn254_pairing": [[["0x00"]]]}');
    expect(e).toEqual({ kind: "Crypto", op: "bn254_pairing", reason: { kind: "PairWidth", index: 0, actual: 1 }, message: "pair[0]: expected [g1, g2], got 1 elements" });
    expect("cause" in e).toBe(false);
  });

  it("a family's refusal is the normative cause, and the reason says which argument it was about", () => {
    const e = failure('{"merkle_verify": [{"object": {"root": "0x00", "size": 1}}, 1, "0x"]}');
    expect(e).toMatchObject({ kind: "Crypto", op: "merkle_verify", reason: { kind: "Refused", role: { kind: "HeadRoot", head: "head" }, cause: { kind: "Hash", error: { kind: "InvalidLength" } } } });
    expect(e.kind === "Crypto" ? e.cause : undefined).toBe(e.kind === "Crypto" && e.reason.kind === "Refused" ? e.reason.cause : "not a refusal");
  });
});
