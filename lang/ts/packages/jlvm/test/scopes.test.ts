/**
 * `$name` bindings, read as evaluation reads them: by their name's number, the innermost first at any depth (`let`s,
 * callbacks, the host's last). Each case pins its value or typed refusal and its gas exactly, as Rust's
 * `tests/scopes_and_paths.rs` pins them: what the walk over every enclosing scope gave. A value is compared by its
 * canonical encoding, a refusal as its typed error and its wire view's encoding.
 */
import { MapValue, Preview, Value, type Value as V } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import type { GasSchedule } from "../src/gas.js";
import { SCHEDULE_V6, parse, parseValue, type JlvmError } from "../src/index.js";
import { run } from "../src/machine.js";
import { ACCUMULATOR, compile, CURRENT, INDEX, type Node } from "../src/node.js";
import { expectOk, refused as refusedView, valued as valuedView, type Compared } from "./vectors.js";

/** Schedule v6's operation costs without its input and result charges, as Rust's test runs it. */
const S: GasSchedule = { ...SCHEDULE_V6, io: undefined };

const json = (text: string): V => expectOk(parseValue(text), text);
const text = (s: string): V => expectOk(Value.text(s), s);

/** An outcome as compared: the result's canonical encoding, the typed refusal if there is one, and the gas. */
interface Exact {
  readonly gasUsed: number;
  readonly result: Compared;
  readonly error: JlvmError | undefined;
}

function evaluated(program: string, env: readonly (readonly [string, V])[] = [], data = "null"): Exact {
  const checked = expectOk(compile(expectOk(parse(program), program.slice(0, 80))), program.slice(0, 80));
  const r = run(S, checked, json(data), expectOk(MapValue.of(env), "env"), 10_000_000, 0);
  const [result, error] = r.result.ok ? [valuedView(r.result.value), undefined] : [refusedView(r.result.error), r.result.error];
  return { gasUsed: r.used, result, error };
}

const valued = (result: string, gasUsed: number): Exact => ({ gasUsed, result: valuedView(json(result)), error: undefined });
const refused = (error: JlvmError, gasUsed: number): Exact => ({ gasUsed, result: refusedView(error), error });
const unbound = (name: string): JlvmError => ({ kind: "Malformed", reason: { kind: "UnboundBinding", name: Preview.of(name) } });

/** `k` nested `let`s around `body`, `x0` the outermost: `x{i}` is bound to `i`. */
const nestedLets = (k: number, body: string): string =>
  Array.from({ length: k }, (_, i) => k - 1 - i).reduce((b, i) => `{"let": [[["x${String(i)}", ${String(i)}]], ${b}]}`, body);

/** The numbers a `let` gives its names, in order, and its body. */
function letNode(n: Node | undefined): { readonly numbers: readonly number[]; readonly body: Node } {
  return n?.t === "bind" ? { numbers: n.bindings.bindings.map(([id]) => id), body: n.body } : expect.unreachable("a let");
}

/** The number a written `$name` reads by. */
const readNumber = (n: Node): number | undefined => (n.t === "read" && n.ref.bound ? n.name : expect.unreachable("a `$name`"));

describe("compiling a program numbers every name it binds", () => {
  const compiled = (program: string): Node => expectOk(compile(expectOk(parse(program), program)), program);

  it("numbers the callbacks' names first, and each let name once, in the order met", () => {
    const outer = letNode(compiled('{"let": [[["b", 1], ["a", 2]], {"let": [[["b", 3], ["current", 4], ["c", 5]], {"var": "$a"}]}]}'));
    const inner = letNode(outer.body);
    expect([CURRENT, INDEX, ACCUMULATOR]).toStrictEqual([0, 1, 2]);
    expect([outer.numbers, inner.numbers, readNumber(inner.body)]).toStrictEqual([[3, 4], [3, 0, 5], 4]);
  });

  it("numbers no other name, which only the host can bind", () => {
    expect(["$current", "$index", "$accumulator", "$x"].map((n) => readNumber(compiled(`{"var": "${n}"}`)))).toStrictEqual([0, 1, 2, undefined]);
  });
});

describe("a `$name`", () => {
  it("reads the outermost of 125 nested lets in a map body", () => {
    const reads = Array.from({ length: 16 }, () => '{"var": "$x0"}').join(", ");
    const row = `[${Array.from({ length: 16 }, () => "0").join(", ")}]`;
    expect(evaluated(nestedLets(125, `{"map": [[1, 2, 3], [${reads}]]}`))).toStrictEqual(valued(`[${row}, ${row}, ${row}]`, 13_826));
  });

  it("reads each of 125 nested lets' own value", () => {
    const reads = Array.from({ length: 125 }, (_, i) => `{"var": "$x${String(i)}"}`).join(", ");
    const expected = Array.from({ length: 125 }, (_, i) => String(i)).join(", ");
    expect(evaluated(nestedLets(125, `[${reads}]`))).toStrictEqual(valued(`[${expected}]`, 25_135));
  });

  it("reads its own binding through lets and callbacks nested in turn", () => {
    const body = '[{"var": "$y0"}, {"var": "$y39"}, {"var": "$current"}, {"var": "$index"}]';
    const program = Array.from({ length: 40 }, (_, i) => 39 - i).reduce((b, i) => `{"let": [[["y${String(i)}", ${String(i)}]], {"map": [[${String(i)}], ${b}]}]}`, body);
    const nested = Array.from({ length: 40 }).reduce<string>((b) => `[${b}]`, "[0, 39, 39, 0]");
    expect(evaluated(program)).toStrictEqual(valued(nested, 6_930));
  });

  it("of a let shadows a callback's current and index until the let ends", () => {
    const p = '{"map": [[10, 20], [{"let": [[["current", 1], ["index", 2]], [{"var": "$current"}, {"var": "$index"}]]}, {"var": "$current"}, {"var": "$index"}]]}';
    expect(evaluated(p)).toStrictEqual(valued("[[[1, 2], 10, 0], [[1, 2], 20, 1]]", 1_570));
  });

  it("of a callback shadows a let's current until its run ends", () => {
    const p = '{"let": [[["current", "outer"]], [{"map": [[1, 2], {"var": "$current"}]}, {"var": "$current"}]]}';
    expect(evaluated(p)).toStrictEqual(valued('[[1, 2], "outer"]', 664));
  });

  it("in a binding sees the bindings before it, not itself or those after", () => {
    const p = '{"let": [[["a", {"var": "$b"}], ["b", {"cat": [{"var": "$a"}, "!"]}], ["c", {"var": ["$c", "no c"]}]], [{"var": "$a"}, {"var": "$b"}, {"var": "$c"}]]}';
    expect(evaluated(p, [["b", text("host b")]])).toStrictEqual(valued('["host b", "host b!", "no c"]', 1_060));
    expect(evaluated(p, [["b", text("host b")], ["c", text("host c")]])).toStrictEqual(valued('["host b", "host b!", "host c"]', 1_060));
    expect(evaluated(p)).toStrictEqual(refused(unbound("b"), 202));
  });

  it("is the outer binding again once an inner let rebinding it ends", () => {
    const p = '{"let": [[["x", 1]], [{"let": [[["x", 2]], {"var": "$x"}]}, {"var": "$x"}, {"let": [[["x", 3]], {"var": "$x"}]}, {"var": "$x"}]]}';
    expect(evaluated(p)).toStrictEqual(valued("[2, 1, 3, 1]", 763));
  });

  it("never sees a sibling let binding the same name", () => {
    const p = '[{"let": [[["x", 1]], {"var": "$x"}]}, {"var": ["$x", "unbound"]}, {"let": [[["x", 2]], {"var": "$x"}]}, {"var": ["$x", "unbound"]}]';
    expect(evaluated(p)).toStrictEqual(valued('[1, "unbound", 2, "unbound"]', 712));
    expect(evaluated(p, [["x", text("host")]])).toStrictEqual(valued('[1, "host", 2, "host"]', 712));
  });

  it("read before any let binds its name is the host's", () => {
    const p = '[{"var": ["$y", "first"]}, {"let": [[["y", 1]], {"var": "$y"}]}, {"var": ["$y", "last"]}]';
    expect(evaluated(p)).toStrictEqual(valued('["first", 1, "last"]', 511));
    expect(evaluated(p, [["y", text("h")]])).toStrictEqual(valued('["h", 1, "h"]', 511));
  });

  it("of a let in a callback body is bound again at every run", () => {
    const p = '{"map": [[1, 2, 3], {"let": [[["d", {"*": [{"var": "$current"}, 2]}]], [{"var": "$d"}, {"var": "$index"}]]}]}';
    expect(evaluated(p)).toStrictEqual(valued("[[2, 0], [4, 1], [6, 2]]", 2_141));
  });

  it("reads reduce's accumulator through the callbacks and lets inside it", () => {
    const p = '{"reduce": [[1, 2], {"map": [[7], [{"var": "$accumulator"}, {"var": "$current"}, {"var": "$index"}]]}, "a"]}';
    expect(evaluated(p)).toStrictEqual(valued('[[[["a", 7, 0]], 7, 0]]', 1_288));
    const rebound = '{"reduce": [[1, 2], [{"let": [[["accumulator", 5]], {"var": "$accumulator"}]}, {"var": "$accumulator"}], 0]}';
    expect(evaluated(rebound)).toStrictEqual(valued("[5, [5, 0]]", 876));
  });

  it("of a callback name outside its callbacks is the host's", () => {
    expect(evaluated('{"map": [[1], {"var": ["$accumulator", "none"]}]}')).toStrictEqual(valued('["none"]', 246));
    expect(evaluated('{"map": [[1], {"var": "$accumulator"}]}', [["accumulator", json("5")]])).toStrictEqual(valued("[5]", 246));
    expect(evaluated('[{"var": ["$current", "none"]}, {"var": ["$index", "none"]}]')).toStrictEqual(valued('["none", "none"]', 310));
    expect(evaluated('{"var": "$current"}')).toStrictEqual(refused(unbound("current"), 139));
  });

  it("walks its path from the binding's value", () => {
    const p = '{"let": [[["o", {"var": "d"}]], [{"var": "$o.a.1"}, {"var": ["$o.b", 0]}]]}';
    expect(evaluated(p, [], '{"d": {"a": [5, 6]}}')).toStrictEqual(valued("[6, 0]", 799));
  });

  it("of a let that never runs is the host's", () => {
    const untaken = '{"if": [true, {"var": ["$x", "unbound"]}, {"let": [[["x", 1]], 0]}]}';
    expect(evaluated(untaken)).toStrictEqual(valued('"unbound"', 180));
    expect(evaluated(untaken, [["x", text("h")]])).toStrictEqual(valued('"h"', 180));
  });
});
