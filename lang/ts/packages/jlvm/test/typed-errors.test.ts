// A guard on the package's sources: a failure is built only from a typed reason (error.ts), and its message is that
// reason's presentation, rendered in error.ts and read nowhere else. A new string-built error fails here.
import { readdirSync, readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

import { describe, expect, it } from "vitest";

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
    expect(everywhere(/kind:\s*"TypeMismatch",\s*reason:/)).toEqual(["ast.ts:410", "ast.ts:420", "ast.ts:427", "bindings.ts:12", "index.ts:42"]);
  });
});

/** `expectedKind(op, "<kind>", v)`: the expected kind is a closed `ExpectedKind` literal, not a message. */
const EXPECTED_KIND_LITERALS: ReadonlySet<string> = new Set(everywhere(/\bexpectedKind\(\s*[^,()]*,\s*"(number|integer|string|string key|array|object|bytes|bytes or hex text|bytes or a string)"/));
