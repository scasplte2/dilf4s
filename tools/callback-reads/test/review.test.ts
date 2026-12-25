import { Preview } from "@kd5ujc/dilf4s-core";
import { ALL_OPS, compile, parse } from "@kd5ujc/dilf4s-jlvm";
import { describe, expect, it } from "vitest";

import { readDocument } from "../src/document.ts";
import type { CallbackOp } from "../src/reads.ts";
import { disagreement, review } from "../src/review.ts";
import { computed, expectOk, path, reviewed } from "./support.ts";

const malformed = (reason: object): object => ({ kind: "Malformed", reason });

describe("the reads in a callback's body", () => {
  it.each<CallbackOp>(["map", "filter", "reduce", "all", "some", "none", "find", "count"])("%s: its body, and neither its collection nor its third argument", (op) => {
    const third = op === "some" || op === "reduce" ? ',{"var":"outside"}' : "";
    expect(reviewed(`{"${op}":[{"var":"votes"},{">":[{"var":"weight"},{"var":"$current.weight"}]}${third}]}`)).toEqual({
      programs: 1,
      sites: [{ location: [op, 1, ">", 0], read: path("weight"), around: [{ op, location: [] }] }],
      refusals: [],
      absent: [],
    });
  });

  it("count with one argument has no body", () => {
    expect(reviewed('{"count":[{"var":"votes"}]}')).toEqual({ programs: 1, sites: [], refusals: [], absent: [] });
  });

  it("no read outside a body, no $ name, nothing quoted, and no key of a map", () => {
    const text = '{"if":[{"var":"a"},{"map":[{"var":"xs"},{"cat":[{"var":"$index"},{"var":"$ordinal"},{"literal":{"var":"q"}},{"typeof":{"var":0,"b":1}}]}]},{"missing":["b"]}]}';
    expect(reviewed(text)).toEqual({ programs: 1, sites: [], refusals: [], absent: [] });
  });

  it("nested around: a nested collection is in the outer body", () => {
    const outer = { op: "map", location: [] };
    const inner = { op: "filter", location: ["map", 1] };
    expect(reviewed('{"map":[{"var":"orders"},{"filter":[{"var":"items"},{"==":[{"var":"id"},{"var":""}]}]}]}').sites).toEqual([
      { location: ["map", 1, "filter", 0], read: path("items"), around: [outer] },
      { location: ["map", 1, "filter", 1, "==", 0], read: path("id"), around: [outer, inner] },
      { location: ["map", 1, "filter", 1, "==", 1], read: { kind: "WholeData" }, around: [outer, inner] },
    ]);
  });

  it("a let in a callback: its bindings and its body, in either form, and no name", () => {
    const map = { op: "map", location: [] };
    const inLet = [map, { op: "let", location: ["map", 1] }];
    expect(reviewed('{"map":[[1],{"let":[[["count",{"var":"a"}],["b",{"var":"$count"}]],{"+":[{"var":"$b"},{"var":"c"}]}]}]}')).toEqual({
      programs: 1,
      sites: [
        { location: ["map", 1, "let", 0, 0, 1], read: path("a"), around: [map] },
        { location: ["map", 1, "let", 1, "+", 1], read: path("c"), around: inLet },
      ],
      refusals: [],
      absent: [],
    });
    // an object's bindings are bound in the order of their names
    expect(reviewed('{"map":[[1],{"let":[{"y":{"var":"b"},"x":{"var":"a"}},{"var":"$x"}]}]}').sites).toEqual([
      { location: ["map", 1, "let", 0, "x"], read: path("a"), around: [map] },
      { location: ["map", 1, "let", 0, "y"], read: path("b"), around: inLet },
    ]);
  });

  it("a let around a callback does not hide its reads", () => {
    expect(reviewed('{"let":[[["k",{"var":"key"}]],{"filter":[{"var":"xs"},{"==":[{"var":"id"},{"var":"$k"}]}]}]}').sites).toEqual([
      { location: ["let", 1, "filter", 1, "==", 0], read: path("id"), around: [{ op: "let", location: [] }, { op: "filter", location: ["let", 1] }] },
    ]);
  });

  it("computed paths: an expression, exact segments, and the reads that compute them", () => {
    const around = [{ op: "map", location: [] }];
    expect(reviewed('{"map":[[1],[{"var":{"cat":["a.",{"var":"k"}]}},{"var":[["var",{"var":"$index"},{"var":"n"}],0]}]]}')).toEqual({
      programs: 1,
      sites: [
        { location: ["map", 1, 0], read: computed, around },
        { location: ["map", 1, 0, "var", "cat", 1], read: path("k"), around },
        { location: ["map", 1, 1], read: computed, around },
        { location: ["map", 1, 1, "var", 0, 2], read: path("n"), around },
      ],
      refusals: [],
      absent: [],
    });
  });

  it("missing and missing_some: each written key, in every form, and keys that are computed", () => {
    const around = [{ op: "map", location: [] }];
    const text = '{"map":[[1],[{"missing":["a","b"]},{"missing":[["c"]]},{"missing":{"literal":["d"]}},{"missing_some":[{"var":"min"},["e",{"cat":[{"var":"f"}]}]]},{"missing":{"var":"$ks"}}]]}';
    expect(reviewed(text)).toEqual({
      programs: 1,
      sites: [
        { location: ["map", 1, 0, "missing", 0], read: { kind: "Key", op: "missing", key: "a" }, around },
        { location: ["map", 1, 0, "missing", 1], read: { kind: "Key", op: "missing", key: "b" }, around },
        { location: ["map", 1, 1, "missing", 0, 0], read: { kind: "Key", op: "missing", key: "c" }, around },
        { location: ["map", 1, 2, "missing", "literal", 0], read: { kind: "Key", op: "missing", key: "d" }, around },
        { location: ["map", 1, 3, "missing_some", 1, 0], read: { kind: "Key", op: "missing_some", key: "e" }, around },
        { location: ["map", 1, 3, "missing_some", 1, 1], read: { kind: "ComputedKeys", op: "missing_some" }, around },
        { location: ["map", 1, 3, "missing_some", 0], read: path("min"), around },
        { location: ["map", 1, 3, "missing_some", 1, 1, "cat", 0], read: path("f"), around },
        { location: ["map", 1, 4, "missing"], read: { kind: "ComputedKeys", op: "missing" }, around },
      ],
      refusals: [],
      absent: [],
    });
  });

  it("missing and missing_some: keys and reads at any depth, and quoted ones, which are no code", () => {
    const around = [{ op: "map", location: [] }];
    expect(reviewed('{"map":[[1],{"missing":[[[{"var":"x"},"y"]]]}]}')).toEqual({
      programs: 1,
      sites: [
        { location: ["map", 1, "missing", 0, 0, 0], read: { kind: "ComputedKeys", op: "missing" }, around },
        { location: ["map", 1, "missing", 0, 0, 1], read: { kind: "Key", op: "missing", key: "y" }, around },
        { location: ["map", 1, "missing", 0, 0, 0], read: path("x"), around },
      ],
      refusals: [],
      absent: [],
    });
    expect(reviewed('{"map":[[1],{"missing_some":[1,{"literal":[{"bad":1},["k"],["var","q"]]}]}]}')).toEqual({
      programs: 1,
      sites: [[1, 0, "k"], [2, 0, "var"], [2, 1, "q"]].map(([i, j, key]) => ({ location: ["map", 1, "missing_some", 1, "literal", i, j], read: { kind: "Key", op: "missing_some", key }, around })),
      refusals: [],
      absent: [],
    });
  });

  it("a path written as a number: the key the JLVM reads, and the text where it differs", () => {
    const read = (text: string): object[] => reviewed(`{"map":[[1],{"var":${text}}]}`).sites.map(({ read, written }) => ({ read, written }));
    expect(read("1e1")).toEqual([{ read: path("10"), written: "1e1" }]);
    expect(read("-0")).toEqual([{ read: path("0"), written: "-0" }]);
    expect(read("123456789012345678901234567890")).toEqual([{ read: path("123456789012345678901234567890"), written: undefined }]);
  });
});

describe("the reads outside a callback that changed too", () => {
  it("under a let: the whole data and computed paths, which metakit gave the let's names", () => {
    const around = [{ op: "let", location: [] }];
    expect(reviewed('{"let":[[["a",{"var":""}]],[{"var":""},{"var":{"cat":["a"]}},{"var":"b"},{"missing":["a"]}]]}')).toEqual({
      programs: 1,
      sites: [
        { location: ["let", 1, 0], read: { kind: "WholeData" }, around },
        { location: ["let", 1, 1], read: computed, around },
      ],
      refusals: [],
      absent: [],
    });
  });

  it("the whole data with a default, and a $ path with one that only the host can bind", () => {
    expect(reviewed('[{"var":["",7]},{"var":["$x.y",5]},{"var":["$x",null]},{"var":["$x",{"literal":null}]},{"let":[[["x",1]],{"var":["$x",5]}]},{"map":[[1],{"var":["$index",5]}]}]')).toEqual({
      programs: 6,
      sites: [
        { location: [0], read: { kind: "WholeData" }, around: [] },
        { location: [1], read: { kind: "HostName", path: "$x.y" }, around: [] },
      ],
      refusals: [],
      absent: [],
    });
  });
});

describe("programs the JLVM refuses", () => {
  it("BindingShadow: the program is refused once, and each of its reads is listed", () => {
    const around = [{ op: "reduce", location: [] }];
    const text = '{"reduce":[{"var":"xs"},{"+":[{"var":"accumulator"},{"var":"current.n"},{"var":"bonus"}]},0]}';
    expect(reviewed(text)).toEqual({
      programs: 1,
      sites: ["accumulator", "current.n", "bonus"].map((p, i) => ({ location: ["reduce", 1, "+", i], read: path(p), around })),
      refusals: [{ location: [], error: malformed({ kind: "BindingShadow", path: Preview.of("accumulator"), name: Preview.of("accumulator") }) }],
      absent: [],
    });
  });

  it("the parser's refusals: every part at fault, and the reads around and inside each", () => {
    const text = '{"filter":[{"var":"xs"},{"and":[{"noop":[{"var":"a"}]},{"wait":{"var":"b"}},{"var":["c",[1]]},{"var":"d..e"},{"var":"f"}]}]}';
    const at = (i: number): (string | number)[] => ["filter", 1, "and", i];
    const { sites, refusals } = reviewed(text);
    expect(sites.map((s) => [s.location, s.read])).toEqual([
      [[...at(0), "noop", 0], path("a")],
      [[...at(1), "wait"], path("b")],
      [at(2), path("c")],
      [at(3), path("d..e")],
      [at(4), path("f")],
    ]);
    expect(refusals).toEqual([
      { location: at(0), error: malformed({ kind: "RemovedOperation", op: "noop" }) },
      { location: at(1), error: malformed({ kind: "UnknownOperation", name: Preview.of("wait") }) },
      { location: at(2), error: malformed({ kind: "UnquotedDefault" }) },
      { location: at(3), error: malformed({ kind: "VarPath", refusal: { kind: "EmptyPathSegment", path: Preview.of("d..e") } }) },
    ]);
  });

  it("metakit's array calls: refused, and read as the calls they were", () => {
    expect(reviewed('["filter",["var","xs"],[">",["var","w"],1]]')).toEqual({
      programs: 1,
      sites: [{ location: [2, 1], read: path("w"), around: [{ op: "filter", location: [] }] }],
      refusals: [
        { location: [], error: malformed({ kind: "ArrayCall", call: { kind: "Operation", op: "filter", name: Preview.of("filter") } }) },
        { location: [1], error: malformed({ kind: "ArrayCall", call: { kind: "Variable" } }) },
        { location: [2], error: malformed({ kind: "ArrayCall", call: { kind: "Operation", op: ">", name: Preview.of(">") } }) },
        { location: [2, 1], error: malformed({ kind: "ArrayCall", call: { kind: "Variable" } }) },
      ],
      absent: [],
    });
  });
});

describe("scopes, as the JLVM compiles them", () => {
  const shadowed = (program: string): boolean => {
    const checked = compile(expectOk(parse(program), program));
    return !checked.ok && checked.error.kind === "Malformed" && checked.error.reason.kind === "BindingShadow";
  };
  /** `n` arguments, `x` the one at `i`. */
  const args = (n: number, i: number, x: string): string => Array.from({ length: n }, (_, j) => (j === i ? x : "[]")).join(",");

  it("every operation, with 0 to 5 arguments: a callback is where, and only where, its names are bound", { timeout: 60_000 }, () => {
    const callbacks: string[] = [];
    // a `let`'s first argument is its bindings, tested below
    for (const op of ALL_OPS.filter((o) => o !== "let")) {
      for (let n = 0; n <= 5; n++) {
        for (let i = 0; i < n; i++) {
          const bound = ["current", "index", "accumulator"].filter((name) => shadowed(`{"${op}":[${args(n, i, `{"var":"${name}"}`)}]}`));
          const text = `{"${op}":[${args(n, i, '[{"var":""},{"var":["$accumulator",1]}]')}]}`;
          const { sites } = reviewed(text);
          expect(sites.flatMap((s) => s.around.map((a) => a.op)), text).toEqual(bound.length > 0 ? [op, ...(bound.includes("accumulator") ? [] : [op])] : []);
          if (bound.length > 0) callbacks.push(`${op} ${i.toString()}/${n.toString()} ${bound.join(" ")}`);
        }
      }
    }
    const element = (op: string, n: number): string => `${op} 1/${n.toString()} current index`;
    expect(callbacks.sort()).toEqual(
      [...["all", "count", "filter", "find", "map", "none", "some"].map((op) => element(op, 2)), element("some", 3), "reduce 1/2 current index accumulator", "reduce 1/3 current index accumulator"].sort(),
    );
  });

  it("a let: a name is bound after its own expression, however it is written", () => {
    for (const name of ['"x"', '{"literal":"x"}']) {
      const at = (i: number, x: string): string => `{"let":[[["w",${i === 0 ? x : "1"}],[${name},${i === 1 ? x : "1"}],["y",${i === 2 ? x : "1"}]],${i === 3 ? x : "1"}]}`;
      const seen = [0, 1, 2, 3].map((i) => ({ bound: shadowed(at(i, '{"var":"x"}')), host: reviewed(at(i, '{"var":["$x",1]}')) }));
      expect(seen.map((s) => s.bound)).toEqual([false, false, true, true]);
      expect(seen.map((s) => [s.host.sites.length, s.host.refusals.length])).toEqual([[1, 0], [1, 0], [0, 0], [0, 0]]);
    }
  });

  it("a let's names are checked, each refusal with its place", () => {
    const unknown = (name: string): object => malformed({ kind: "UnknownOperation", name: Preview.of(name) });
    expect(reviewed('{"let":[[[{"badA":0},1],[{"badB":0},2]],0]}').refusals).toEqual([
      { location: ["let", 0, 0, 0], error: unknown("badA") },
      { location: ["let", 0, 1, 0], error: unknown("badB") },
    ]);
  });

  it("a refused expression is listed alone, at its place, wherever it is written", () => {
    const refused = ['{"object":1}', '{"object":"a"}', '{"object":[{"var":"$x"}]}', '{"object":null}', '{"bad":0}', '["map",1]', '{"var":true}'];
    const places: readonly (readonly [string, readonly (string | number)[]])[] = [
      ["@", []],
      ['{"+":[1,@]}', ["+", 1]],
      ['{"!":[@]}', ["!", 0]],
      ['{"map":[@,1]}', ["map", 0]],
      ['{"map":[[1],@]}', ["map", 1]],
      ['{"let":[[[@,0]],0]}', ["let", 0, 0, 0]],
      ['{"let":[[["a",@]],0]}', ["let", 0, 0, 1]],
      ['{"let":[[["a",1]],@]}', ["let", 1]],
      ['{"let":[{"a":@,"b":1},0]}', ["let", 0, "a"]],
      ['{"object":{"a":@}}', ["object", "a"]],
      ['{"a":@,"b":1}', ["a"]],
      ['{"cat":[[1,@]]}', ["cat", 0, 1]],
      ['{"var":[[@]]}', ["var", 0, 0]],
      ['{"var":[{"cat":["a",@]}]}', ["var", 0, "cat", 1]],
      ['{"missing":[{"cat":["a",@]}]}', ["missing", 0, "cat", 1]],
    ];
    for (const fragment of refused) {
      const read = parse(fragment);
      if (read.ok) throw new Error(`${fragment} is not refused`);
      for (const [program, location] of places) {
        expect(reviewed(program.replace("@", () => fragment)).refusals, `${fragment} in ${program}`).toEqual([{ location, error: read.error }]);
      }
    }
  });

  it("each of several refused names is listed", () => {
    expect(reviewed('{"let":[[[{"object":1},0],[{"badB":0},1]],0]}').refusals.map((r) => r.location)).toEqual([
      ["let", 0, 0, 0],
      ["let", 0, 1, 0],
    ]);
  });

  it("one key that starts with _ is a map, not an operation", () => {
    expect(reviewed('{"_meta":1}')).toEqual({ programs: 1, sites: [], refusals: [], absent: [] });
  });
});

describe("programs in a document", () => {
  const document = '{"initial":{"value":"open"},"transitions":[{"guard":{"some":[{"var":"xs"},{"var":"ok"}]},"note":["a","b"]},{"guard":true,"effect":{"wait":1}}]}';

  it("the whole file: each outermost call is a program, a one-key object of data included", () => {
    const { programs, sites, refusals } = reviewed(document);
    expect(programs).toBe(3);
    expect(sites.map((s) => s.location)).toEqual([["transitions", 0, "guard", "some", 1]]);
    expect(refusals).toEqual([
      { location: ["initial"], error: malformed({ kind: "UnknownOperation", name: Preview.of("value") }) },
      { location: ["transitions", 1, "effect"], error: malformed({ kind: "UnknownOperation", name: Preview.of("wait") }) },
    ]);
  });

  it("the members named: only their values", () => {
    const { programs, sites, refusals } = reviewed(document, "guard");
    expect([programs, sites.length, refusals]).toEqual([2, 1, []]);
    expect(reviewed(document, "guard", "effect").refusals.map((r) => r.location)).toEqual([["transitions", 1, "effect"]]);
  });

  const nested = `${"[".repeat(135)}true${"]".repeat(135)}`;
  const deep = { kind: "Limit", reason: { kind: "CanonicalDepth", max: 256 } };

  it("a member's value is a program whole, its bounds included", () => {
    expect(reviewed(`{"a":{"guard":${nested}}}`, "guard")).toEqual({ programs: 1, sites: [], refusals: [{ location: ["a", "guard"], error: deep }], absent: [] });
    expect(reviewed('{"guard":true}', "guard")).toEqual({ programs: 1, sites: [], refusals: [], absent: [] });
  });

  it("a document is checked whole too", () => {
    expect(reviewed(nested)).toEqual({ programs: 0, sites: [], refusals: [{ location: [], error: deep }], absent: [] });
  });

  it("a member inside another is a program of its own too, so no name hides another's reads", () => {
    const quoted = '{"guard":{"literal":{"effect":{"map":[[1],{"var":"x"}]}}}}';
    const site = { location: ["guard", "literal", "effect", "map", 1], read: path("x"), around: [{ op: "map", location: ["guard", "literal", "effect"] }] };
    expect(reviewed(quoted, "effect")).toEqual({ programs: 1, sites: [site], refusals: [], absent: [] });
    expect(reviewed(quoted, "guard", "effect")).toEqual({ programs: 2, sites: [site], refusals: [], absent: [] });
    // in the code of both, so listed for each
    const held = reviewed('{"guard":{"map":[[1],{"a":1,"guard":{"var":["",2]}}]}}', "guard");
    expect([held.programs, held.sites.map((s) => s.around.length)]).toEqual([2, [1, 0]]);
  });

  it("no member of that name is a refusal, not an empty review", () => {
    expect(review(expectOk(readDocument(document), "the document"), ["gaurd"])).toEqual({ ok: false, error: { kind: "NoSuchMember", names: ["gaurd"] } });
  });
});

it("a walk that differs from the parser's tree is a disagreement, in number too, whatever the order", () => {
  const a = { read: path("a"), around: ["map"] } as const;
  const b = { read: path("a"), around: ["map", "map"] } as const;
  expect(disagreement([a, b], [b, a])).toBeUndefined();
  expect(disagreement([a], [a, a])).toEqual({ kind: "Disagreement", unlisted: [a], unfounded: [] });
  expect(disagreement([a, b], [a])).toEqual({ kind: "Disagreement", unlisted: [], unfounded: [b] });
});
