// A guard on the package's sources, read as TypeScript syntax trees: a failure is built only from a typed reason
// (error.ts), its message is that reason's presentation, rendered in error.ts and read nowhere else, and no reason
// carries free text. A new string-built error fails here.
import { readdirSync, readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

import { cbor, json, models, Preview, RationalValue, type Value } from "@kd5ujc/dilf4s-core";
import { MAX_PROOF_WEIGHT } from "@kd5ujc/dilf4s-proofs";
import ts from "typescript";
import { describe, expect, it } from "vitest";

import { Bindings, evaluate, MAX_RESULT_WEIGHT, messageOf, parse, parseValue, toWire, type JlvmError } from "../src/index.js";
import { built, expectErr, expectOk, loadVectors } from "./vectors.js";

const SRC = fileURLToPath(new URL("../src/", import.meta.url));
const FILES = readdirSync(SRC)
  .filter((f) => f.endsWith(".ts"))
  .sort();
const tree = (f: string): ts.SourceFile => ts.createSourceFile(f, readFileSync(`${SRC}${f}`, "utf8"), ts.ScriptTarget.Latest, true);

/** Every node of `f`'s tree that `test` picks, as `file:line`. */
function nodes(f: string, test: (n: ts.Node) => boolean): readonly string[] {
  const sf = tree(f);
  const found: string[] = [];
  const visit = (n: ts.Node): void => {
    if (test(n)) found.push(`${f}:${(sf.getLineAndCharacterOfPosition(n.getStart(sf)).line + 1).toString()}`);
    ts.forEachChild(n, visit);
  };
  visit(sf);
  return found;
}

const everywhere = (test: (n: ts.Node) => boolean, except: readonly string[] = []): readonly string[] => FILES.filter((f) => !except.includes(f)).flatMap((f) => nodes(f, test));

/** A property name, as written: an identifier, or a string or numeric literal. */
const nameOf = (n: ts.PropertyName): string | undefined => (ts.isIdentifier(n) || ts.isStringLiteral(n) || ts.isNumericLiteral(n) ? n.text : undefined);

/** An object literal with a property named `name`. */
const hasProperty = (o: ts.ObjectLiteralExpression, name: string): boolean => o.properties.some((p) => p.name !== undefined && nameOf(p.name) === name);

/** A read of `.message`, `["message"]` or a destructured `{ message }`. */
const readsMessage = (n: ts.Node): boolean =>
  (ts.isPropertyAccessExpression(n) && n.name.text === "message") ||
  (ts.isElementAccessExpression(n) && ts.isStringLiteralLike(n.argumentExpression) && n.argumentExpression.text === "message") ||
  (ts.isBindingElement(n) && ts.isObjectBindingPattern(n.parent) && ((n.propertyName !== undefined && nameOf(n.propertyName) === "message") || (n.propertyName === undefined && ts.isIdentifier(n.name) && n.name.text === "message")));

/** The reason types error.ts declares: none may hold a `string` field. */
const REASON_TYPES = ["ArgumentCount", "ArithmeticReason", "CallName", "CryptoReason", "DomainReason", "LimitReason", "MalformedReason", "Role", "TypeReason"];

describe("the JLVM's errors are typed", () => {
  it("reads exactly the package's source files", () => {
    expect(FILES).toEqual(["ast.ts", "bindings.ts", "crypto.ts", "error.ts", "gas.ts", "index.ts", "io-charges.ts", "machine.ts", "node.ts", "op.ts", "ops.ts", "radix.ts", "ratio.ts", "render.ts", "surface.ts", "values.ts"]);
  });

  it("never throws", () => {
    expect(everywhere((n) => ts.isThrowStatement(n) || (ts.isNewExpression(n) && ts.isIdentifier(n.expression) && n.expression.text === "Error"))).toEqual([]);
  });

  it("builds no error object with a message, and reads none, outside error.ts", () => {
    expect(everywhere((n) => ts.isObjectLiteralExpression(n) && hasProperty(n, "message"), ["error.ts"])).toEqual([]);
    expect(everywhere(readsMessage, ["error.ts"])).toEqual([]);
  });

  it("passes no text as a reason to an error constructor, cast or not", () => {
    // the argument each constructor takes its reason from: an op site before it may be a literal, as it is typed
    const reasonAt: ReadonlyMap<string, number> = new Map([
      ["malformed", 0],
      ["limit", 0],
      ["typeError", 1],
      ["arithmetic", 1],
      ["domain", 1],
      ["cryptoError", 1],
      ["crypto", 1],
      ["arity", 1],
    ]);
    const bare = (e: ts.Expression): ts.Expression => (ts.isAsExpression(e) || ts.isParenthesizedExpression(e) || ts.isTypeAssertionExpression(e) || ts.isNonNullExpression(e) || ts.isSatisfiesExpression(e) ? bare(e.expression) : e);
    const text = (e: ts.Expression): boolean => ts.isStringLiteral(e) || ts.isTemplateExpression(e) || ts.isNoSubstitutionTemplateLiteral(e) || ts.isBinaryExpression(e);
    const textual = (f: string): readonly string[] => {
      // a constructor imported under another name (`limit as limitError`) is found by the name it was imported as
      const local = new Map<string, string>();
      nodes(f, (n) => {
        if (ts.isImportSpecifier(n) && n.propertyName !== undefined && ts.isIdentifier(n.propertyName)) local.set(n.name.text, n.propertyName.text);
        return false;
      });
      return nodes(f, (n) => {
        if (!ts.isCallExpression(n) || !ts.isIdentifier(n.expression)) return false;
        const at = reasonAt.get(local.get(n.expression.text) ?? n.expression.text);
        const arg = at === undefined ? undefined : n.arguments[at];
        return arg !== undefined && text(bare(arg));
      });
    };
    expect(FILES.flatMap(textual)).toEqual([]);
  });

  it("declares every reason without a free-text field", () => {
    const declared = nodes("error.ts", (n) => ts.isTypeAliasDeclaration(n) && REASON_TYPES.includes(n.name.text));
    expect(declared).toHaveLength(REASON_TYPES.length);
    const inReason = (n: ts.Node): boolean => {
      const alias = ts.findAncestor(n, ts.isTypeAliasDeclaration);
      return alias !== undefined && REASON_TYPES.includes(alias.name.text);
    };
    expect(nodes("error.ts", (n) => ts.isPropertySignature(n) && n.type?.kind === ts.SyntaxKind.StringKeyword && inReason(n))).toEqual([]);
  });

  it("builds no core TypeMismatch itself, and gives core's constructors no text for a reason", () => {
    // core's `TypeMismatch` carries a typed reason (a schema reason), built by core's constructors alone: no literal
    // `{ kind: "TypeMismatch", ... }` anywhere, cast or not
    const producer = (n: ts.Node): boolean =>
      ts.isObjectLiteralExpression(n) && n.properties.some((p) => ts.isPropertyAssignment(p) && nameOf(p.name) === "kind" && ts.isStringLiteralLike(p.initializer) && p.initializer.text === "TypeMismatch");
    expect(everywhere(producer)).toEqual([]);
    // `typeMismatch(reason)` takes a schema reason: never text, a template or a concatenation
    const bare = (e: ts.Expression): ts.Expression => (ts.isAsExpression(e) || ts.isParenthesizedExpression(e) || ts.isTypeAssertionExpression(e) || ts.isNonNullExpression(e) || ts.isSatisfiesExpression(e) ? bare(e.expression) : e);
    const textual = (n: ts.Node): boolean => {
      if (!ts.isCallExpression(n) || !ts.isIdentifier(n.expression) || n.expression.text !== "typeMismatch") return false;
      const arg = n.arguments[0];
      return arg !== undefined && (ts.isStringLiteralLike(bare(arg)) || ts.isTemplateExpression(bare(arg)) || ts.isBinaryExpression(bare(arg)));
    };
    expect(everywhere(textual)).toEqual([]);
  });
});

const NO_DATA: Value = expectOk(parseValue("{}"), "data");

const VECTORS = loadVectors("jlvm_v1.json", models.jlvmVectors.JlvmVectors);

/** The error the shared vector `name` fails with, run as the conformance suite runs it. */
function vector(name: string): JlvmError {
  const c = VECTORS.cases.find((x) => x.name === name);
  if (c === undefined) return expect.unreachable(`no vector ${name}`);
  const env: [string, Value][] = [...(c.built ?? new Map<string, models.jlvmVectors.BuiltValue>())].map(([k, b]) => [k, built(b)]);
  const bindings = expectOk(Bindings.of(env), "the host bindings");
  const p = expectOk(parse(c.program), name);
  const o = expectOk(evaluate(p, expectOk(parseValue(c.data), "data"), { env: bindings, gasLimit: Number(c.gasLimit ?? VECTORS.gasLimit) }), "evaluates");
  return expectErr(o.result, name);
}

/** The error evaluating `text` fails with, at the default gas limit. */
function failure(text: string, gasLimit?: number): JlvmError {
  const p = expectOk(parse(text), text);
  const o = expectOk(evaluate(p, NO_DATA, gasLimit === undefined ? {} : { gasLimit }), "evaluates");
  return expectErr(o.result, text);
}

describe("each failure carries its typed reason and retained cause", () => {
  it("a parse failure: the path, previewed, in its reason", () => {
    const e = expectErr(parse('{"var": "a..b"}'), "an empty segment");
    expect(e).toStrictEqual({ kind: "Malformed", reason: { kind: "EmptyPathSegment", path: Preview.of("a..b") }, message: 'empty segment in var path "a..b" (UTF-8 length 4)' });
  });

  it("an unknown operation, and a removed one, by name", () => {
    expect(expectErr(parse('{"nope": 1}'), "unknown")).toMatchObject({ kind: "Malformed", reason: { kind: "UnknownOperation", name: Preview.of("nope") } });
    expect(expectErr(parse('{"noop": 1}'), "removed")).toMatchObject({ kind: "Malformed", reason: { kind: "RemovedOperation", op: "noop" } });
    expect(expectErr(parse('["noop", 1]'), "an array call")).toMatchObject({ kind: "Malformed", reason: { kind: "ArrayCall", call: { kind: "Removed", op: "noop" } } });
    expect(expectErr(parse('["+", 1, 2]'), "an operation's call")).toStrictEqual({
      kind: "Malformed",
      reason: { kind: "ArrayCall", call: { kind: "Operation", op: "+", name: Preview.of("+") } },
      message: 'an array may not start with "+", which reads as a call: write the call as {"+": [...]}; quote data as {"literal": [...]}, or start it with {"literal": "+"}',
    });
  });

  it("a form's argument count", () => {
    expect(failure('{"reduce": [[1]]}')).toMatchObject({ kind: "Malformed", reason: { kind: "FormArguments", op: "reduce", expected: { kind: "Between", min: 2, max: 3 }, actual: 1 } });
  });

  it("an operand's kind: what was expected and what was given", () => {
    expect(failure('{"+": [1, "a"]}')).toMatchObject({ kind: "Type", op: "+", reason: { kind: "Expected", expected: "number", actual: "text", role: "argument" } });
    expect(failure('{"<": [1, "a"]}')).toMatchObject({ kind: "Type", op: "<", reason: { kind: "Ordering", left: "int", right: "text" } });
  });

  it("an operation's argument count", () => {
    expect(failure('{"substr": ["a"]}')).toStrictEqual({ kind: "Arity", op: "substr", expected: { kind: "Between", min: 2, max: 3 }, actual: 1, message: "takes 2 to 3 arguments, got 1" });
  });

  it("arithmetic and domain refusals", () => {
    expect(failure('{"/": [1, 0]}')).toStrictEqual({ kind: "Arithmetic", op: "/", reason: { kind: "DivisionByZero" }, message: "division by zero" });
    expect(failure('{"int_to_bytes": [256, 1]}')).toMatchObject({ kind: "Domain", op: "int_to_bytes", reason: { kind: "IntegerDoesNotFit", width: 1 } });
  });

  it("a computed path that does not parse keeps the parse failure as its cause", () => {
    expect(failure('{"var": {"cat": ["a.", ".b"]}}')).toStrictEqual({
      kind: "Domain",
      op: "var",
      reason: { kind: "ComputedPath", cause: { kind: "Malformed", reason: { kind: "EmptyPathSegment", path: Preview.of("a..b") }, message: 'empty segment in var path "a..b" (UTF-8 length 4)' } },
      message: 'empty segment in var path "a..b" (UTF-8 length 4)',
    });
  });

  it("a refusal keeps core's own: a decimal that does not terminate, a negative magnitude", () => {
    // each expected cause is core's refusal of the same value, so the whole payload is compared, not only its tag
    const third = RationalValue.of(1n, 3n) ?? expect.unreachable("1/3 is a rational");
    const nonTerminating = expectErr(json.decimal(third), "1/3 has no decimal");
    const decimal = failure('{"cat": [{"/": [1, 3]}]}');
    expect(decimal).toStrictEqual({ kind: "Arithmetic", op: "cat", reason: { kind: "NonTerminatingDecimal", numeratorBits: 1, denominatorBits: 2, cause: nonTerminating }, message: messageOf(decimal) });
    const negative = expectErr(cbor.magnitudeBytes(-1n), "-1 has no magnitude");
    const magnitude = failure('{"int_to_bytes": [-1]}');
    expect(magnitude).toStrictEqual({ kind: "Domain", op: "int_to_bytes", reason: { kind: "NegativeInteger", cause: negative }, message: messageOf(magnitude) });
  });

  it("claims over the proof weight are the structure's TooLarge, about the argument", () => {
    const limit = Number(MAX_PROOF_WEIGHT);
    expect(vector("dilf4s proof weight: merkle_verify, a leaf one over the cap: Crypto")).toMatchObject({
      kind: "Crypto",
      op: "merkle_verify",
      reason: { kind: "Refused", role: "argument", cause: { kind: "Merkle", error: { kind: "TooLarge", limit } } },
      cause: { kind: "Merkle", error: { kind: "TooLarge", limit } },
    });
    expect(vector("dilf4s proof weight: trie_verify, a claimed value one over the cap: Crypto")).toMatchObject({
      kind: "Crypto",
      op: "trie_verify",
      reason: { kind: "Refused", role: "argument", cause: { kind: "Trie", error: { kind: "TooLarge", limit } } },
      cause: { kind: "Trie", error: { kind: "TooLarge", limit } },
    });
  });

  it("pmt_verify's depth refusals are PoseidonMerkle's, about the depth, then about the siblings", () => {
    const depth = vector("dilf4s pmt_verify: depth binding: a 2^100 depth");
    const outside = { kind: "PoseidonMerkle", error: { kind: "Depth", negative: false, depthBits: 101 } } as const;
    expect(depth).toStrictEqual({ kind: "Crypto", op: "pmt_verify", reason: { kind: "Refused", role: "depth", cause: outside }, message: messageOf(depth), cause: outside });
    const longer = vector("dilf4s pmt_verify: depth binding: a path longer than the depth");
    const mismatch = { kind: "PoseidonMerkle", error: { kind: "DepthMismatch", expected: 1, actual: 2 } } as const;
    expect(longer).toStrictEqual({ kind: "Crypto", op: "pmt_verify", reason: { kind: "Refused", role: "siblings", cause: mismatch }, message: messageOf(longer), cause: mismatch });
  });

  it("pmt_verify refuses the index against the depth (Position, about the index) before any sibling is read", () => {
    for (const [name, positionBits] of [
      ["an index of 4 at depth 2, before a sibling not below r", 3],
      ["an index of -1 at depth 2, before a sibling that is not a field element", 0],
    ] as const) {
      const e = vector(`dilf4s pmt_verify: depth binding: ${name}`);
      const cause = { kind: "PoseidonMerkle", error: { kind: "Position", positionBits, depth: 2 } } as const;
      expect(e).toStrictEqual({ kind: "Crypto", op: "pmt_verify", reason: { kind: "Refused", role: "index", cause }, message: messageOf(e), cause });
    }
    // within [0, 2^depth) the index passes, and the sibling is refused by its own fault
    const sibling = vector("dilf4s pmt_verify: depth binding: a sibling not below r");
    const nonCanonical = { kind: "Poseidon", error: { kind: "NonCanonical", bits: 254 } } as const;
    expect(sibling).toStrictEqual({ kind: "Crypto", op: "pmt_verify", reason: { kind: "Refused", role: { kind: "Sibling", index: 0 }, cause: nonCanonical }, message: messageOf(sibling), cause: nonCanonical });
  });

  it("map's running result bound is the result's ValueWeight, at map", () => {
    const e = vector("dilf4s map: the body past the result bound is Limit, and no later body runs");
    expect(e).toStrictEqual({ kind: "Limit", reason: { kind: "ValueWeight", where: "map", max: MAX_RESULT_WEIGHT }, message: messageOf(e) });
  });

  it("a gas limit out of range", () => {
    expect(failure("1", -1)).toMatchObject({ kind: "Limit", reason: { kind: "NegativeGas", requested: -1 } });
  });

  it("a Crypto check of the operation's own has no normative cause", () => {
    const e = failure('{"bn254_pairing": [[["0x00"]]]}');
    expect(e).toStrictEqual({ kind: "Crypto", op: "bn254_pairing", reason: { kind: "PairWidth", index: 0, actual: 1 }, message: "pair[0]: expected [g1, g2], got 1 elements" });
    expect("cause" in e).toBe(false);
  });

  it("a family's refusal is the normative cause, and the reason says which argument it was about", () => {
    const e = failure('{"merkle_verify": [{"object": {"root": "0x00", "size": 1}}, 1, "0x"]}');
    expect(e).toMatchObject({ kind: "Crypto", op: "merkle_verify", reason: { kind: "Refused", role: { kind: "HeadRoot", head: "head" }, cause: { kind: "Hash", error: { kind: "InvalidLength" } } } });
    expect(toWire(e)).toStrictEqual({ kind: "Crypto", op: "merkle_verify", message: messageOf(e), cause: e.kind === "Crypto" ? e.cause : undefined });
    expect(e.kind === "Crypto" ? e.cause : undefined).toBe(e.kind === "Crypto" && e.reason.kind === "Refused" ? e.reason.cause : "not a refusal");
  });
});
