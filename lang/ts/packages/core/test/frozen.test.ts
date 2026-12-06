import { readdirSync } from "node:fs";
import { runInNewContext } from "node:vm";
import { describe, expect, it } from "vitest";

import { codec, describeFailure, hashCommitment, json, models, Preview, Value, valueCommitmentWithin, type CodecMisuse, type DecodeFailure, type PathSegment, type Result } from "../src/index.js";
import type { Codec, CodecShape } from "../src/codec.js";
import { typeMismatch as mismatchOf } from "../src/internal.js";
import { expectOk, int } from "./vectors.js";

const { jlvm, jlvmErrors } = models;
const { alternative, family, intEnum, record, required, text, uint, union } = codec;

const textValue = (s: string): Value => expectOk(Value.text(s), "text");

/** `x` as a `T`, past the types, as a JavaScript caller passes it. */
const bad = (x: unknown): never => x as never;

/**
 * Every object reachable from `roots` through own data properties, deferred references resolved: an iterative walk
 * with a visited set, so a cycle through a reference ends. Functions are not entered (a leaf's code is its own).
 */
function reachable(roots: readonly unknown[]): readonly object[] {
  const seen = new Set<object>();
  const todo = [...roots];
  for (let x = todo.pop(); todo.length > 0 || x !== undefined; x = todo.pop()) {
    if (typeof x !== "object" || x === null || seen.has(x)) continue;
    seen.add(x);
    for (const key of Reflect.ownKeys(x)) {
      const d = Object.getOwnPropertyDescriptor(x, key);
      if (d !== undefined && "value" in d) todo.push(d.value);
    }
    const shape: unknown = Reflect.get(x, "shape");
    if (typeof shape === "object" && shape !== null && Reflect.get(shape, "kind") === "defer") todo.push((shape as CodecShape & { kind: "defer" }).resolve());
  }
  return [...seen];
}

describe("every generated model and core codec is deeply frozen when its module has loaded", () => {
  const generated = Object.values(models).flatMap((ns) => Object.values(ns) as unknown[]);
  const objects = reachable([...generated, codec.any, codec.bool, codec.int, codec.uint, codec.nint, codec.bytes, codec.text]);

  it("the walk reaches every generated constant's codec, its shape and their parts", () => {
    expect(generated.filter((x) => typeof x === "object").length, "the generated codecs").toBeGreaterThan(250);
    expect(objects.length, "codecs, shapes, field lists, fields, alternatives and name arrays").toBeGreaterThan(2000);
  });

  it("each object reached is frozen", () => {
    expect(objects.filter((o) => !Object.isFrozen(o))).toEqual([]);
  });

  it("each generated constant is a frozen codec or a primitive", () => {
    const loose = generated.filter((x) => !(typeof x === "number" || typeof x === "bigint" || (typeof x === "object" && x !== null && Object.isFrozen(x) && "shape" in x)));
    expect(loose).toEqual([]);
  });
});

type Mode = "strict" | "sloppy";

/** The outcome of `body` (an expression over `t`, `k` and `x`) run as script in `mode`: `ok:` its value, or `throw:` the error's name. */
function attempt(mode: Mode, body: string, t: object, k: PropertyKey, x: unknown): string {
  const script = `${mode === "strict" ? '"use strict";' : ""}(function () { try { return "ok:" + String(${body}); } catch (e) { return "throw:" + e.name; } })()`;
  return runInNewContext(script, { t, k, x }) as string;
}

/**
 * Every way a caller might change `t[k]` to `x`, and what each gives in each mode. A frozen object refuses each one:
 * strict code gets a TypeError for an assignment, sloppy code has it ignored, and `Reflect` answers false in both.
 */
const writes: readonly { readonly name: string; readonly body: string; readonly strict: string; readonly sloppy: string }[] = [
  { name: "assignment", body: "(t[k] = x, 'done')", strict: "throw:TypeError", sloppy: "ok:done" },
  { name: "defineProperty", body: "Object.defineProperty(t, k, { value: x }) && 'done'", strict: "throw:TypeError", sloppy: "throw:TypeError" },
  { name: "Reflect.set", body: "Reflect.set(t, k, x)", strict: "ok:false", sloppy: "ok:false" },
  { name: "Reflect.defineProperty", body: "Reflect.defineProperty(t, k, { value: x })", strict: "ok:false", sloppy: "ok:false" },
  { name: "delete", body: "delete t[k]", strict: "throw:TypeError", sloppy: "ok:false" },
  { name: "setPrototypeOf", body: "Object.setPrototypeOf(t, { [k]: x }) && 'done'", strict: "throw:TypeError", sloppy: "throw:TypeError" },
];

/** And for an array: growing or emptying it. */
const arrayWrites: readonly { readonly name: string; readonly body: string; readonly strict: string; readonly sloppy: string }[] = [
  { name: "push", body: "t.push(x)", strict: "throw:TypeError", sloppy: "throw:TypeError" },
  { name: "length = 0", body: "(t.length = 0, 'done')", strict: "throw:TypeError", sloppy: "ok:done" },
  { name: "splice", body: "t.splice(0, 1, x).length", strict: "throw:TypeError", sloppy: "throw:TypeError" },
  { name: "unshift", body: "t.unshift(x)", strict: "throw:TypeError", sloppy: "throw:TypeError" },
];

/** Tries each write on each target, in both modes, then checks each refused as it should and `probe` gives what it gave before. */
function cannotChange(targets: readonly { readonly what: string; readonly t: object; readonly k: PropertyKey; readonly x: unknown }[], probe: () => unknown): void {
  const before = probe();
  for (const mode of ["strict", "sloppy"] as const) {
    for (const { what, t, k, x } of targets) {
      for (const w of [...writes, ...(Array.isArray(t) ? arrayWrites : [])]) {
        expect(attempt(mode, w.body, t, k, x), `${w.name} on ${what}, ${mode}`).toBe(w[mode]);
      }
    }
  }
  expect(probe(), "what the codecs accept and produce").toEqual(before);
}

const shapeOf = <K extends CodecShape["kind"]>(c: Codec<unknown>, kind: K): CodecShape & { readonly kind: K } => {
  expect(c.shape.kind).toBe(kind);
  return c.shape as CodecShape & { readonly kind: K };
};

describe("no write changes what a generated codec accepts or produces", () => {
  it("the JLVM operation choice (texts)", () => {
    const op = shapeOf(jlvm.JlvmOp, "union");
    cannotChange(
      [
        { what: "its texts", t: op.texts, k: 0, x: "evil" },
        { what: "its shape's texts", t: op, k: "texts", x: ["evil"] },
        { what: "the codec's shape", t: jlvm.JlvmOp, k: "shape", x: codec.text.shape },
        { what: "the codec's decode", t: jlvm.JlvmOp, k: "decode", x: (v: Value) => codec.text.decode(v) },
      ],
      () => [jlvm.JlvmOp.decode(textValue("evil")), jlvm.JlvmOp.decode(textValue("if")), jlvm.JlvmOp.encode("evil" as models.jlvm.JlvmOp), jlvm.JlvmOp.encode("if")],
    );
    expect(jlvm.JlvmOp.decode(textValue("evil")).ok, "an unknown operation").toBe(false);
  });

  it("the JLVM program record (fields and their codecs)", () => {
    const program = shapeOf(jlvm.JlvmProgram, "record");
    const version = program.fields[0];
    expect(version?.key).toBe("jlvm");
    cannotChange(
      [
        { what: "its version field's codec", t: version ?? {}, k: "codec", x: codec.int },
        { what: "its version field's key", t: version ?? {}, k: "key", x: "other" },
        { what: "its fields", t: program.fields, k: 0, x: codec.required("jlvm", codec.int) },
        { what: "its allowed keys", t: program.allowed, k: 0, x: "other" },
        { what: "its shape's fields", t: program, k: "fields", x: [] },
      ],
      () => [
        codec.fromJson(jlvm.JlvmProgram, '{"jlvm":2,"expr":{}}'),
        codec.fromJson(jlvm.JlvmProgram, '{"jlvm":1,"expr":{}}'),
        jlvm.JlvmProgram.encode({ jlvm: bad(2n), expr: {} }),
        jlvm.JlvmProgram.encode({ jlvm: 1n, expr: {} }),
      ],
    );
    expect(codec.fromJson(jlvm.JlvmProgram, '{"jlvm":2,"expr":{}}').ok, "a version-2 program").toBe(false);
  });

  it("a deferred reference (its resolution)", () => {
    const apply = shapeOf(jlvm.JlvmApply, "record");
    const ref = apply.fields[0]?.codec ?? codec.any;
    const deferred = shapeOf(ref, "defer");
    const expr = shapeOf(jlvm.JlvmExpr, "union");
    expect(deferred.resolve(), "the reference resolves to the operation choice").toBe(jlvm.JlvmOp);
    cannotChange(
      [
        { what: "its resolution", t: deferred, k: "resolve", x: () => codec.text },
        { what: "the reference's shape", t: ref, k: "shape", x: codec.text.shape },
        { what: "what it resolves to", t: deferred.resolve(), k: "shape", x: codec.text.shape },
        { what: "the expression choice's alternatives", t: expr.alternatives, k: 0, x: codec.alternative(codec.any, [[], []], [[], []]) },
        { what: "an alternative's codec", t: expr.alternatives[4] ?? {}, k: "codec", x: codec.any },
        { what: "an alternative's wire keys", t: expr.alternatives[4]?.keys[1] ?? [], k: 0, x: "evil" },
      ],
      () => [
        codec.fromJson(jlvm.JlvmApply, '{"op":"evil","args":[]}'),
        codec.fromJson(jlvm.JlvmApply, '{"op":"+","args":[{"op":"if","args":[]}]}'),
        codec.fromJson(jlvm.JlvmApply, '{"op":"+","args":[{"op":"if","args":[],"evil":1}]}'),
      ],
    );
    expect(deferred.resolve(), "still the operation choice").toBe(jlvm.JlvmOp);
  });

  it("an error-kind list", () => {
    const kinds = shapeOf(jlvmErrors.JlvmErrorKind, "union");
    cannotChange([{ what: "its texts", t: kinds.texts, k: 0, x: "Evil" }], () => [
      jlvmErrors.JlvmErrorKind.decode(textValue("Evil")),
      jlvmErrors.JlvmErrorKind.decode(textValue("OutOfGas")),
      jlvmErrors.JlvmErrorKind.encode("Evil" as models.jlvmErrors.JlvmErrorKind),
    ]);
    expect(jlvmErrors.JlvmErrorKind.decode(textValue("Evil")).ok).toBe(false);
  });
});

describe("a combinator keeps a copy of what it is given, so changing the original changes nothing", () => {
  it("a union's texts", () => {
    const texts: string[] = ["a", "b"];
    const U = union<"a" | "b">("U", [], texts as ("a" | "b")[]);
    texts.push("evil");
    texts[0] = "z";
    expect(U.decode(textValue("evil")).ok, "a text added later").toBe(false);
    expect(U.decode(textValue("a")), "a text replaced later").toEqual({ ok: true, value: "a" });
    expect(U.encode("evil" as "a")).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "UnknownTextAlternative", actual: Preview.of("evil") } } });
    expect(U.shape).toMatchObject({ texts: ["a", "b"] });
  });

  it("an alternative's names and keys, and the alternatives list", () => {
    const names: string[] = ["x"];
    const A = record<{ readonly x: bigint }>({ x: required("x", uint) });
    const made = alternative(A, [names, names], [names, names]);
    const literal = { codec: A, required: ["x"], allowed: ["x"], keys: [["x"], ["x"]] as [string[], string[]] };
    const alternatives = [made, literal];
    const U = union<{ readonly x: bigint }>("U", alternatives, []);
    names.push("y");
    names[0] = "z";
    literal.keys[0].push("y");
    literal.keys[1][0] = "z";
    alternatives.length = 0;
    expect(Object.isFrozen(made) && Object.isFrozen(made.required) && Object.isFrozen(made.keys) && Object.isFrozen(made.keys[0]), "the alternative itself").toBe(true);
    expect(codec.fromJson(U, '{"x":1}'), "the original keys").toEqual({ ok: true, value: { x: 1n } });
    expect(codec.fromJson(U, '{"z":1}').ok, "a key replaced later").toBe(false);
    expect(codec.fromJson(U, '{"x":1,"y":2}').ok, "a key added later").toBe(false);
    expect(U.encode({ x: 1n }).ok, "the original names").toBe(true);
    expect(U.encode({ z: 1n } as unknown as { x: bigint }).ok, "a name replaced later").toBe(false);
  });

  it("an enumeration's cases", () => {
    const cases: [string, bigint][] = [["a", 1n]];
    const E = intEnum("E", cases);
    (cases[0] ?? ["", 0n])[1] = 2n;
    cases.push(["b", 3n]);
    expect(E.decode(int(1n)), "the original case").toEqual({ ok: true, value: "a" });
    expect(E.decode(int(2n)).ok, "a wire value replaced later").toBe(false);
    expect(E.decode(int(3n)).ok, "a case added later").toBe(false);
    expect(E.encode("b").ok, "a label added later").toBe(false);
  });

  it("a record's fields", () => {
    const fields = { x: required("x", uint) };
    const R = record<{ readonly x: bigint }>(fields);
    Object.assign(fields, { x: required("x", text) });
    expect(Object.isFrozen(required("x", uint)), "a field").toBe(true);
    expect(codec.fromJson(R, '{"x":1}')).toEqual({ ok: true, value: { x: 1n } });
    expect(codec.fromJson(R, '{"x":"a"}').ok, "a field's codec replaced later").toBe(false);
  });
});

describe("schema arguments that are not of their types make a codec that refuses everything", () => {
  const refuses = (c: Codec<unknown>, misuse: CodecMisuse): void => {
    expect(c.encode("a"), "encoding").toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "Misuse", misuse } } });
    expect(c.decode(textValue("a")), "decoding").toStrictEqual({ ok: false, error: { path: [], reason: { kind: "Misuse", misuse } } });
  };


  /** `target` behind a Proxy whose keys' trap revokes it, then lists the keys: `Object.keys` would throw asking the first's descriptor. */
  const revokedListingKeys = (target: object): object => {
    const p = Proxy.revocable(target, {
      ownKeys: (t) => {
        p.revoke();
        return Reflect.ownKeys(t);
      },
    });
    return p.proxy;
  };

  it("a union's name, alternatives and texts", () => {
    refuses(union(bad(1), [], ["a"]), "schemaName");
    refuses(union("U", bad(null), ["a"]), "schemaNames");
    refuses(union("U", [], bad(["a", 1])), "schemaNames");
    refuses(union("U", [bad({ codec: text, required: ["a"], allowed: ["a"], keys: [["a"], [1]] })], []), "schemaNames");
    refuses(union("U", [alternative(text, bad([["a"], null]), [["a"], ["a"]])], []), "schemaNames");
    const revoked = Proxy.revocable([], {});
    revoked.revoke();
    refuses(union("U", bad(revoked.proxy), []), "schemaNames");
  });

  it("a record's fields", () => {
    refuses(record(bad(null)), "schemaFields");
    refuses(record(bad({ x: { key: 1, codec: text, optional: false } })), "schemaFields");
    refuses(record(bad({ x: { key: "x", codec: text, optional: "no" } })), "schemaFields");
    refuses(record(bad(revokedListingKeys({ x: { key: "x", codec: text, optional: false } }))), "schemaFields");
  });

  it("a family's cases revoked as their kinds are listed", () => {
    refuses(family("F", bad(revokedListingKeys({ A: record({}) }))), "schemaCases");
  });

  it("lets the engine's TypeError for a keys trap that revokes its own target propagate, as that trap's (§1, Caller code)", () => {
    const targetRevokedByTrap = (): object => {
      const inner = Proxy.revocable({}, {});
      return new Proxy(inner.proxy, {
        ownKeys: () => {
          inner.revoke();
          return [];
        },
      });
    };
    expect(() => record(bad(targetRevokedByTrap())), "a record's fields").toThrow(TypeError);
    expect(() => family("F", bad(targetRevokedByTrap())), "a family's cases").toThrow(TypeError);
  });

  it("an enumeration's name and cases", () => {
    refuses(intEnum(bad(Symbol("E")), [["a", 1n]]), "schemaName");
    refuses(intEnum("E", bad([["a", 1]])), "schemaCases");
    refuses(intEnum("E", bad({ length: 1, 0: ["a", 1n] })), "schemaCases");
  });
});

/** The realm's own prototypes (`Object.prototype`, `Map.prototype`, the iterators'...), where a walk of core's objects stops. */
const intrinsics: ReadonlySet<unknown> = new Set([
  Object.getPrototypeOf([].values()),
  Object.getPrototypeOf(Object.getPrototypeOf([].values())),
  ...Object.getOwnPropertyNames(globalThis).flatMap((name): unknown[] => {
    const g: unknown = Reflect.get(globalThis, name);
    const p: unknown = typeof g === "function" ? Reflect.get(g, "prototype") : undefined;
    return typeof p === "object" && p !== null ? [p, Object.getPrototypeOf(p) as unknown] : [];
  }),
]);

/** Whether `f` is a class: its `prototype` is fixed, as a class's is and a plain function's is not. */
const isClass = (f: unknown): boolean => typeof f === "function" && Object.getOwnPropertyDescriptor(f, "prototype")?.writable === false;

/**
 * Every object and class reachable from `roots` through own properties (values and accessors), prototypes and a
 * class's superclass, up to the realm's own: iterative, with a visited set. A plain function is not entered.
 */
function reachableWithClasses(roots: readonly unknown[]): readonly object[] {
  const seen = new Set<object>();
  const todo = [...roots];
  while (todo.length > 0) {
    const x = todo.pop();
    const entered = (typeof x === "object" && x !== null) || isClass(x);
    if (!entered || seen.has(x as object) || intrinsics.has(x)) continue;
    const o = x as object;
    seen.add(o);
    todo.push(Object.getPrototypeOf(o));
    for (const key of Reflect.ownKeys(o)) {
      const d = Object.getOwnPropertyDescriptor(o, key);
      if (d !== undefined) todo.push(d.value, Reflect.get(d, "get"), Reflect.get(d, "set"));
    }
  }
  return [...seen];
}

describe("core's classes, their prototypes and its exported objects are frozen", () => {
  it("every object and class reachable from any of core's modules, as shipped (entry points or not)", async () => {
    // each module's exports, as a caller importing the shipped file by its URL gets them
    const files = readdirSync(new URL("../src/", import.meta.url)).filter((f) => f.endsWith(".ts"));
    expect(files, "core's modules").toContain("cbor.ts");
    const modules = await Promise.all(files.map(async (f) => (await import(/* @vite-ignore */ new URL(`../src/${f}`, import.meta.url).href)) as Record<string, unknown>));
    const decoded = expectOk(codec.fromJson(codec.textMap(codec.uint), '{"a":1}'), "a text map");
    const roots = [...modules.flatMap((m) => Object.values(m)), decoded, expectOk(Value.text("x"), "text")];
    const reached = reachableWithClasses(roots);
    expect(reached.filter(isClass).length, "core's classes").toBeGreaterThanOrEqual(12);
    // a module namespace (cbor, codec, models...) is not frozen, but no code can write to it
    const namespace = (o: object): boolean => Object.prototype.toString.call(o) === "[object Module]";
    expect(reached.filter((o) => !Object.isFrozen(o) && !namespace(o)).map((o) => (isClass(o) ? `class ${(o as { name: string }).name}` : Object.prototype.toString.call(o)))).toEqual([]);
    expect(Object.isFrozen(Object.getPrototypeOf(decoded)), "a decoded text map's private class").toBe(true);
  });

  it("replacing a value class's factory or accessor changes nothing a codec accepts or produces", async () => {
    const { IntValue } = await import("../src/index.js");
    const probe = (): unknown => [jlvm.JlvmProgram.encode({ jlvm: 1n, expr: {} }), codec.fromJson(jlvm.JlvmProgram, '{"jlvm":2,"expr":{}}')];
    const before = probe();
    for (const mode of ["strict", "sloppy"] as const) {
      for (const w of writes) {
        expect(attempt(mode, w.body, IntValue, "of", () => IntValue.of(2n)), `${w.name} on IntValue.of, ${mode}`).toBe(w[mode]);
        expect(attempt(mode, w.body, IntValue.prototype, "value", 1n), `${w.name} on IntValue.prototype.value, ${mode}`).toBe(w[mode]);
        expect(attempt(mode, w.body, Value, "int", () => IntValue.of(2n)), `${w.name} on Value.int, ${mode}`).toBe(w[mode]);
      }
    }
    expect(probe()).toEqual(before);
  });
});

describe("schema arguments of the wrong type for a leaf or literal make a codec that refuses everything", () => {
  const refuses = (c: Codec<unknown>, misuse: CodecMisuse): void => {
    expect(c.encode("a"), "encoding").toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "Misuse", misuse } } });
    expect(c.decode(textValue("a")), "decoding").toStrictEqual({ ok: false, error: { path: [], reason: { kind: "Misuse", misuse } } });
  };

  it("literals, patterns, leaves and references", () => {
    const circular: Record<string, unknown> = {};
    const literal = codec.literalText(bad(circular));
    circular["self"] = circular;
    refuses(literal, "schemaTextLiteral");
    refuses(codec.literalText(bad(1n)), "schemaTextLiteral");
    refuses(codec.literalInt(bad(null)), "schemaIntegerLiteral");
    refuses(codec.literalInt(bad("1")), "schemaIntegerLiteral");
    const shown = (r: Result<unknown, DecodeFailure>): string => (r.ok ? "accepted" : describeFailure(r.error));
    expect(shown(literal.decode(textValue("a"))), "its presentation").toBe("<root>: the schema's literal is not a string");
    expect(shown(codec.literalInt(bad(null)).decode(textValue("a"))), "its presentation").toBe("<root>: the schema's literal is not a bigint");
    refuses(codec.matching(bad("[a-z]+")), "schemaPattern");
    refuses(codec.matching(bad({ toString: () => "([0-9a-f]{2})*" })), "schemaPattern");
    refuses(codec.leaf(bad(1), bad(2)), "schemaFunctions");
    refuses(codec.defer(bad(null)), "schemaFunctions");
    const revoked = Proxy.revocable(() => codec.text, {});
    revoked.revoke();
    refuses(codec.defer(bad(revoked.proxy)), "schemaFunctions");
  });

  it("a part that is not a codec is refused where it is used, never called", () => {
    const notACodec = { ok: false, error: { kind: "TypeMismatch", reason: { kind: "Misuse", misuse: "notACodec" } } };
    const items = codec.vector<unknown>(bad(undefined), 0, null);
    expect(items.encode([1])).toStrictEqual(notACodec);
    const decoded = codec.fromJson(items, "[1]");
    expect(decoded.ok ? undefined : decoded.error.kind === "Decode" ? decoded.error.failure.reason : undefined).toEqual({ kind: "Misuse", misuse: "notACodec" });
    const field = codec.record<{ readonly x: number }>({ x: required("x", bad({ encode: 1, decode: null })) });
    expect(field.encode({ x: 1 })).toStrictEqual(notACodec);
    expect(codec.defer(() => bad(42)).decode(int(1n))).toEqual({ ok: false, error: { path: [], reason: { kind: "Misuse", misuse: "notACodec" } } });
  });
});

describe("a refusal one caller is given cannot change what the next caller is given", () => {
  /** `n` arrays around null, built one level at a time: past the depth limit, the shared DepthExceeded. */
  const nested = (n: number): Result<unknown, unknown> =>
    Array.from({ length: n }).reduce<Result<Value, unknown>>((inner) => (inner.ok ? Value.array([inner.value]) : inner), { ok: true, value: Value.null });
  const probes: readonly (readonly [string, () => Result<unknown, unknown>])[] = [
    ["a bool codec's refusal", () => codec.bool.encode(bad(null))],
    ["a generated record's refusal of a bool field", () => models.jlvmVectors.JlvmVectors.encode(bad({ cases: null }))],
    ["an integer too wide", () => Value.int(1n << 40_000n)],
    ["a rational too wide", () => Value.number(1n << 40_000n, 3n)],
    ["not a bigint", () => Value.int(bad(1))],
    ["not an array", () => Value.array(bad(1))],
    ["not entries", () => Value.map(bad(1))],
    ["the depth limit", () => nested(300)],
    ["a non-terminating decimal", () => json.decimal(bad(expectOk(Value.number(1n, 3n), "1/3")))],
    ["not a value to commit", () => valueCommitmentWithin(bad(1), 10)],
    ["not a byte limit", () => valueCommitmentWithin(Value.null, bad("10"))],
    ["not an algorithm", () => hashCommitment(bad("MD5"), [], Value.null)],
    ["not a prefix", () => hashCommitment("SHA-256", bad(1), Value.null)],
  ];

  for (const [what, probe] of probes) {
    it(what, () => {
      const first = probe();
      const again = probe();
      expect(first.ok, "a refusal").toBe(false);
      const error: unknown = first.ok ? undefined : first.error;
      if (typeof error !== "object" || error === null) return;
      const shared = !again.ok && again.error === error;
      expect(!shared || Object.isFrozen(error), "an error given to every caller is frozen").toBe(true);
      const before = structuredClone(error);
      for (const mode of ["strict", "sloppy"] as const) {
        for (const w of writes) attempt(mode, w.body, error, "kind", "Poisoned");
        attempt(mode, "(t.reason = x, t.limit = x, 'done')", error, "reason", "poisoned");
      }
      expect(again.ok ? undefined : again.error, "what the next caller is given").toEqual(before);
      const third = probe();
      expect(third.ok ? undefined : third.error).toEqual(before);
    });
  }
});

describe("a caller's function or codec revoked after a codec is built is refused, never called", () => {
  const revoked = { kind: "Misuse", misuse: "revokedFunction" } as const;
  const notACodec = { kind: "Misuse", misuse: "notACodec" } as const;
  const textEncode = (v: string): ReturnType<typeof codec.text.encode> => codec.text.encode(v);
  const textDecode = (v: Value): ReturnType<typeof codec.text.decode> => codec.text.decode(v);

  it("a leaf's functions", () => {
    const encode = Proxy.revocable(textEncode, {});
    const decode = Proxy.revocable(textDecode, {});
    const L = codec.leaf(encode.proxy, decode.proxy);
    expect(L.encode("a").ok, "before").toBe(true);
    encode.revoke();
    decode.revoke();
    expect(L.encode("a")).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: revoked } });
    expect(L.decode(textValue("a"))).toEqual({ ok: false, error: { path: [], reason: { kind: "Misuse", misuse: "revokedFunction" } } });
  });

  it("a reference's function, before and after it first resolves", () => {
    const early = Proxy.revocable(() => codec.text, {});
    const unresolved = codec.defer(early.proxy);
    early.revoke();
    expect(unresolved.encode("a")).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: revoked } });
    expect(unresolved.decode(textValue("a"))).toEqual({ ok: false, error: { path: [], reason: { kind: "Misuse", misuse: "revokedFunction" } } });
    const late = Proxy.revocable(() => codec.text, {});
    const resolved = codec.defer(late.proxy);
    expect(resolved.encode("a").ok, "resolved before the revocation").toBe(true);
    late.revoke();
    expect(resolved.encode("a").ok, "its target is kept").toBe(true);
    expect(resolved.decode(textValue("a"))).toEqual({ ok: true, value: "a" });
  });

  it("a hand-made codec, or its methods", () => {
    const whole = Proxy.revocable({ encode: textEncode, decode: textDecode, shape: codec.text.shape }, {});
    const method = Proxy.revocable(textEncode, {});
    const viaWhole = codec.vector(whole.proxy, 0, null);
    const viaMethod = codec.vector({ encode: method.proxy, decode: textDecode, shape: codec.text.shape }, 0, null);
    expect([viaWhole.encode(["a"]).ok, viaMethod.encode(["a"]).ok], "before").toEqual([true, true]);
    whole.revoke();
    method.revoke();
    expect(viaWhole.encode(["a"])).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: notACodec } });
    const decoded = viaWhole.decode(expectOk(Value.array([textValue("a")]), "an array"));
    expect(decoded.ok ? undefined : decoded.error.reason).toEqual({ kind: "Misuse", misuse: "notACodec" });
    expect(viaMethod.encode(["a"])).toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: notACodec } });
  });
});

describe("a reference resolves once, for good; a hand-made codec's methods are called as they are", () => {
  it("a resolution that returns nothing is kept, and refused, however the function's answer changes", () => {
    const target: { codec?: Codec<string> } = {};
    let calls = 0;
    const ref = codec.defer(() => {
      calls++;
      return bad(target.codec);
    });
    expect(ref.decode(textValue("a"))).toEqual({ ok: false, error: { path: [], reason: { kind: "Misuse", misuse: "notACodec" } } });
    Object.assign(target, { codec: codec.text });
    expect(ref.decode(textValue("a")).ok, "the first answer is kept").toBe(false);
    expect(ref.encode("a").ok).toBe(false);
    expect(calls, "the function is called once").toBe(1);
  });

  it("a resolution that throws resolves nothing, so the next use resolves", () => {
    const early: { readonly codec?: Codec<string> } = {};
    const ref = codec.defer(() => early.codec ?? bad((null as unknown as { x: never }).x));
    expect(() => ref.encode("a"), "the caller's own TypeError").toThrow(TypeError);
    Object.assign(early, { codec: codec.text });
    expect(ref.encode("a").ok).toBe(true);
  });

  it("a method whose own call property is replaced is still called", () => {
    const encode = (v: string): ReturnType<typeof codec.text.encode> => codec.text.encode(v);
    const decode = (v: Value): ReturnType<typeof codec.text.decode> => codec.text.decode(v);
    Object.assign(encode, { call: null, apply: null });
    Object.assign(decode, { call: null, apply: null });
    const items = codec.vector({ encode, decode, shape: codec.text.shape }, 0, null);
    const v = expectOk(items.encode(["a"]), "encodes");
    expect(items.decode(v)).toEqual({ ok: true, value: ["a"] });
  });
});

describe("a hand-made codec or leaf that gives what is not a Result is refused, never thrown on", () => {
  const notAResult = { kind: "Misuse", misuse: "notAResult" } as const;
  const revoked = Proxy.revocable({ ok: true, value: Value.null }, {});
  revoked.revoke();
  const given: readonly (readonly [string, unknown])[] = [
    ["undefined", undefined],
    ["a number", 42],
    ['{ ok: "yes" }', { ok: "yes", value: Value.null }],
    ["{ ok: 1 }", { ok: 1, value: Value.null }],
    ["a revoked Proxy", revoked.proxy],
  ];
  const encodeRefusal = { ok: false, error: { kind: "TypeMismatch", reason: notAResult } };
  const notAResultReason = { kind: "Misuse", misuse: "notAResult" } as const;
  const decodeRefusal = { ok: false, error: { path: [], reason: notAResultReason } };
  const first: PathSegment = { kind: "Index", index: 0 };
  const nestedDecodeRefusal = { ok: false, error: { path: [first], reason: notAResultReason } };

  for (const [what, r] of given) {
    it(`${what}, from a leaf, a codec made otherwise, nested or at the root`, () => {
      const L = codec.leaf<string>(() => bad(r), () => bad(r));
      const H: Codec<string> = { encode: () => bad(r), decode: () => bad(r), shape: codec.text.shape };
      expect(L.encode("a"), "the leaf's own encode").toEqual(encodeRefusal);
      expect(L.decode(textValue("a")), "the leaf's own decode").toEqual(decodeRefusal);
      for (const [name, c] of [["a leaf", L], ["a codec made otherwise", H]] as const) {
        const items = codec.vector(c, 0, null);
        expect(items.encode(["a"]), `${name} in a vector, encoding`).toEqual(encodeRefusal);
        expect(items.decode(expectOk(Value.array([textValue("a")]), "an array")), `${name} in a vector, decoding`).toEqual(nestedDecodeRefusal);
        expect(codec.toCbor(c, "a"), `toCbor with ${name}`).toEqual(encodeRefusal);
        expect(codec.fromJson(c, '"a"'), `fromJson with ${name}`).toEqual({ ok: false, error: { kind: "Decode", failure: decodeRefusal.error } });
        expect(codec.fromCbor(c, Uint8Array.of(0x61, 0x61)), `fromCbor with ${name}`).toEqual({ ok: false, error: { kind: "Decode", failure: decodeRefusal.error } });
        expect(codec.decodeWithin(c, textValue("a"), 10n), `decodeWithin with ${name}`).toEqual(decodeRefusal);
      }
    });
  }

  it("a decode refusal that is not a decode failure, nested where its path is read", () => {
    const r = { kind: "OverWeight", limit: 1n };
    const failures: readonly unknown[] = [
      null,
      1,
      { reason: r },
      { path: 1, reason: r },
      { path: [], reason: 1 },
      { path: [], reason: "a string reason" },
      { path: [], reason: { kind: "NoSuchReason" } },
      { path: [], reason: { kind: "OverWeight", limit: -1n } },
      { path: [], reason: { kind: "OverWeight", limit: 1 } },
      { path: [], reason: { kind: "ExpectedType", expected: [], actual: "int" } },
      { path: [], reason: { kind: "MissingKey", key: "k" } },
      { path: ["x"], reason: r },
      { path: [Preview.of("x")], reason: r },
      { path: [{ kind: "Key", key: "x" }], reason: r },
      { path: { length: 1, 0: { kind: "Key", key: Preview.of("x") } }, reason: r },
    ];
    const array = expectOk(Value.array([textValue("a")]), "an array");
    for (const [i, error] of failures.entries()) {
      const items = codec.vector(codec.leaf<string>((s) => codec.text.encode(s), () => bad({ ok: false, error })), 0, null);
      // by position: a bigint limit has no JSON form
      expect(items.decode(array), `failure ${i.toString()}`).toEqual(nestedDecodeRefusal);
    }
  });

  it("an encode refusal is a canonical refusal, read into a snapshot, the refusal as given kept beside it", () => {
    const textReason = { kind: "TypeMismatch", reason: "expected a string" };
    const unknownHost = { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "anything", position: 0 } };
    const unknownKind = { kind: "NotAKind" };
    const textField = { kind: "DuplicateKey", key: "a" };
    const textLimit = { kind: "DepthExceeded", limit: "1" };
    for (const error of [null, 1, "TypeMismatch", {}, { kind: 1 }, textReason, unknownHost, { kind: "TypeMismatch" }, unknownKind, textField, textLimit]) {
      const items = codec.vector(codec.leaf<string>(() => bad({ ok: false, error }), (v) => codec.text.decode(v)), 0, null);
      expect(items.encode(["a"]), JSON.stringify(error)).toStrictEqual(encodeRefusal);
    }
    // a valid refusal is copied, field by field, into a frozen snapshot: later changes to the caller's reach nothing
    const reason = { kind: "PatternMismatch", pattern: "0|[1-9][0-9]*", actual: Preview.of("x") };
    const own = { kind: "TypeMismatch", reason };
    const L = codec.leaf<string>(() => bad({ ok: false, error: own }), (v) => codec.text.decode(v));
    const given = codec.vector(L, 0, null).encode(["a"]);
    const snapshot = { kind: "TypeMismatch", reason: { kind: "PatternMismatch", pattern: "0|[1-9][0-9]*", actual: Preview.of("x") } };
    expect(given, "the leaf's own refusal, copied").toStrictEqual({ ok: false, error: snapshot });
    const e = given.ok ? expect.unreachable("refused") : given.error;
    expect(e, "a copy").not.toBe(own);
    expect(Object.isFrozen(e), "frozen").toBe(true);
    (reason as { pattern: string }).pattern = "changed";
    expect(e, "unchanged by the caller").toStrictEqual(snapshot);
    // the refusal as given is kept beside the snapshot, by identity: an Error keeps its stack and chain
    expect(codec.givenRefusal(e), "the leaf's own object").toBe(own);
    const thrown = Object.assign(new Error("a foreign refusal", { cause: "underneath" }), { kind: "TypeMismatch", reason: { kind: "ValueType", expected: "text" } });
    const F = codec.leaf<string>(() => bad({ ok: false, error: thrown }), (v) => codec.text.decode(v));
    const foreign = codec.vector(F, 0, null).encode(["a"]);
    expect(foreign, "an Error's fields, read into the snapshot").toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "ValueType", expected: "text" } } });
    const kept = codec.givenRefusal(foreign.ok ? expect.unreachable("refused") : foreign.error);
    expect(kept, "the Error itself").toBe(thrown);
    expect(kept instanceof Error ? [kept.message, kept.cause, typeof kept.stack] : undefined).toStrictEqual(["a foreign refusal", "underneath", "string"]);
    // any other kind is read the same way, each field of its type
    const depth = { kind: "DepthExceeded", limit: 1 };
    const D = codec.leaf<string>(() => bad({ ok: false, error: depth }), (v) => codec.text.decode(v));
    const passed = codec.vector(D, 0, null).encode(["a"]);
    expect(passed, "a DepthExceeded, copied").toStrictEqual({ ok: false, error: { kind: "DepthExceeded", limit: 1 } });
    expect(codec.givenRefusal(passed.ok ? expect.unreachable("refused") : passed.error)).toBe(depth);
    // a hand-made codec passing a snapshot on keeps the first refusal as given
    const outer = codec.leaf<string>((s) => codec.vector(D, 0, null).encode([s]), (v) => codec.text.decode(v));
    const twice = codec.vector(outer, 0, null).encode(["a"]);
    expect(codec.givenRefusal(twice.ok ? expect.unreachable("refused") : twice.error), "the first refusal as given").toBe(depth);
    // the snapshot is frozen throughout: a nested field cannot be changed, so a snapshot passed on through another
    // encoder carries the payload read, still linked to the refusal as given
    const ranged = { kind: "TypeMismatch", reason: { kind: "IntegerRange", negative: false, bits: 9, lower: { kind: "Exact", value: 0n }, upper: { kind: "Exact", value: 255n } } };
    const pathed = {
      kind: "TypeMismatch",
      reason: { kind: "JsonDecoderRefusal", reason: { kind: "MissingField" }, path: { kind: "Path", segments: [{ kind: "Key", key: Preview.of("a") }, { kind: "Index", index: 1 }], depth: 2 } },
    };
    for (const original of [ranged, pathed]) {
      const leafOf = (error: unknown): Codec<string> => codec.leaf<string>(() => bad({ ok: false, error }), (v) => codec.text.decode(v));
      const first = codec.vector(leafOf(original), 0, null).encode(["a"]);
      const snap = first.ok ? expect.unreachable("refused") : first.error;
      const copy = JSON.parse(JSON.stringify(snap, (_, v: unknown) => (typeof v === "bigint" ? `${v.toString()}n` : v))) as unknown;
      const nested = snap.kind === "TypeMismatch" ? snap.reason : expect.unreachable("a TypeMismatch");
      expect(() => {
        if (nested.kind === "IntegerRange") (nested.upper as { value: bigint }).value = 1n;
        else if (nested.kind === "JsonDecoderRefusal") (nested.path as { depth: number }).depth = 99;
      }, "a nested field").toThrow(TypeError);
      expect(() => {
        if (nested.kind === "JsonDecoderRefusal" && nested.path.kind === "Path") (nested.path.segments as unknown[]).push({ kind: "Index", index: 7 });
        else (nested as { bits: number }).bits = 1;
      }, "a nested array or field").toThrow(TypeError);
      expect(JSON.parse(JSON.stringify(snap, (_, v: unknown) => (typeof v === "bigint" ? `${v.toString()}n` : v))), "unchanged").toStrictEqual(copy);
      // passed on through another hand-made encoder: the same payload, the first refusal as given still kept
      const second = codec.vector(leafOf(snap), 0, null).encode(["a"]);
      expect(second, "passed on").toStrictEqual(first);
      expect(codec.givenRefusal(second.ok ? expect.unreachable("refused") : second.error), "the refusal as given").toBe(original);
    }
    // the public helper copies a caller's reason by its declared fields alone, and freezes only the copy: an extra
    // getter never runs, an extra cycle is never followed, and an absent end is no end of the walk
    let calls = 0;
    const getter = Object.defineProperty({ kind: "ValueType", expected: "text" }, "extra", {
      enumerable: true,
      get: () => {
        calls++;
        return 1;
      },
    });
    expect(codec.typeMismatch(getter as never), "an extra getter").toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "ValueType", expected: "text" } } });
    expect(calls, "the getter never ran").toBe(0);
    expect(Object.isFrozen(getter), "the caller's object left as it was").toBe(false);
    const cyclic: Record<string, unknown> = { kind: "ValueType", expected: "text" };
    cyclic["self"] = cyclic;
    expect(codec.typeMismatch(cyclic as never), "an extra cycle, not followed").toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "ValueType", expected: "text" } } });
    const lower = { kind: "Exact", value: 0n };
    const bounded = codec.typeMismatch({ kind: "IntegerRange", negative: false, bits: 9, lower, upper: undefined } as never);
    expect(bounded, "an explicit undefined end, absent from the copy").toStrictEqual({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "IntegerRange", negative: false, bits: 9, lower: { kind: "Exact", value: 0n } } } });
    const copied = bounded.error.kind !== "TypeMismatch" || bounded.error.reason.kind !== "IntegerRange" ? expect.unreachable("a range") : bounded.error.reason;
    expect([Object.isFrozen(copied), Object.isFrozen(copied.lower), copied.lower === lower, Object.isFrozen(lower)], "the copy's lower end frozen, the caller's not").toStrictEqual([true, true, false, false]);
    expect(codec.typeMismatch({ kind: "ValueType", expected: "nothing" } as never), "no schema reason: the misused codec").toStrictEqual(encodeRefusal);
    expect(codec.typeMismatch("expected a string" as never), "text: the misused codec").toStrictEqual(encodeRefusal);
    // the walk over a tree this package built runs until its worklist is empty: an undefined part ends nothing
    const internal = mismatchOf({ kind: "IntegerRange", negative: false, bits: 9, lower: { kind: "Exact", value: 0n }, upper: undefined } as never);
    const tree = internal.reason.kind === "IntegerRange" ? internal.reason : expect.unreachable("a range");
    expect([Object.isFrozen(internal), Object.isFrozen(tree), Object.isFrozen(tree.lower)], "every part frozen, past the undefined end").toStrictEqual([true, true, true]);
    // a refusal this package made itself, not through a hand-made codec, has none
    const negative = codec.uint.encode(-1n);
    expect(codec.givenRefusal(negative.ok ? expect.unreachable("refused") : negative.error), "core's own refusal").toBeUndefined();
  });

  it("a Result is read once, its tag then its value or error, and passed on as given", () => {
    let reads = 0;
    const counted = (o: object): object =>
      new Proxy(o, {
        get: (t, k) => {
          reads++;
          return Reflect.get(t, k) as unknown;
        },
      });
    const L = codec.leaf<string>(
      (s) => bad(counted({ ok: true, value: expectOk(Value.text(s), "text") })),
      () => bad(counted({ ok: false, error: { path: [{ kind: "Key", key: Preview.of("k") }], reason: { kind: "NoMapAlternative", keys: 7 } } })),
    );
    const items = codec.vector(L, 0, null);
    expect(items.encode(["a"])).toEqual({ ok: true, value: expectOk(Value.array([textValue("a")]), "an array") });
    expect(reads, "ok, then value").toBe(2);
    expect(items.decode(expectOk(Value.array([textValue("a")]), "an array"))).toStrictEqual({
      ok: false,
      error: { path: [first, { kind: "Key", key: Preview.of("k") }], reason: { kind: "NoMapAlternative", keys: 7 } },
    });
    expect(reads, "ok, then error").toBe(4);
  });
});

describe("a reference that uses itself while it first resolves", () => {
  it("keeps the answer its inner resolution settled, for that use and every later one", () => {
    let calls = 0;
    const seen: unknown[] = [];
    const ref: Codec<unknown> = codec.defer((): Codec<unknown> => {
      calls++;
      if (calls === 1) {
        seen.push(ref.decode(int(3n)));
        return codec.text;
      }
      return codec.uint;
    });
    seen.push(ref.decode(int(3n)));
    seen.push(ref.decode(int(3n)));
    expect(seen, "the inner use, then two later ones").toEqual([{ ok: true, value: 3n }, { ok: true, value: 3n }, { ok: true, value: 3n }]);
    expect((ref.shape as CodecShape & { readonly kind: "defer" }).resolve(), "the inner answer").toBe(codec.uint);
    expect(calls).toBe(2);
  });
});
