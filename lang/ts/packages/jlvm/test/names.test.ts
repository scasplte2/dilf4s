/**
 * What a name reads (jlvm.md sections 4.1 to 4.4): a plain path the data, inside a callback as outside it, and a `$`
 * path the innermost binding. No key of an element changes what a path reads. The gas is that of the operations, each
 * total summed from section 7's charges.
 */
import { MapValue, Preview, Value, type Value as V } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import type { GasSchedule } from "../src/gas.js";
import { evaluate, fromCanonical, Input, IO_CHARGES_V6, parse, parseValue, render, SCHEDULE_V6, type JlvmError } from "../src/index.js";
import { run } from "../src/machine.js";
import { compile } from "../src/node.js";
import { expectOk, valued } from "./vectors.js";

/** Schedule v6's operation costs without its input and result charges. */
const S: GasSchedule = { ...SCHEDULE_V6, io: undefined };

const json = (text: string): V => expectOk(parseValue(text), text);

/** The program gives `value` on `data`, using exactly `gas`; one gas less and it runs out. */
function gives(program: string, data: string, value: string, gas: number): void {
  const checked = expectOk(compile(expectOk(parse(program), program)), program);
  const at = (limit: number) => run(S, checked, json(data), undefined, limit, 0);
  const whole = at(1_000_000);
  expect([valued(expectOk(whole.result, program)), whole.used], program).toStrictEqual([valued(json(value)), gas]);
  const short = at(gas - 1);
  expect([short.result, short.used], `${program}, one gas short`).toStrictEqual([{ ok: false, error: { kind: "OutOfGas", required: gas, available: gas - 1 } }, gas - 1]);
}

/** The program is refused with `error` when it is compiled, its text and the data `null` charged and nothing else. */
function refuses(program: string, error: JlvmError): void {
  const o = expectOk(evaluate(expectOk(Input.text(program), program), expectOk(Input.text("null"), "null")), program);
  expect(o, program).toStrictEqual({ gasUsed: IO_CHARGES_V6.programByte * program.length + IO_CHARGES_V6.dataByte * 4, result: { ok: false, error } });
}

const shadow = (path: string, name: string): JlvmError => ({ kind: "Malformed", reason: { kind: "BindingShadow", path: Preview.of(path), name: Preview.of(name) } });

const segment = 70 + 69;
/** A map's search over `levels` levels. */
const search = (levels: number): number => 17 * levels;
const run1 = 18;

describe("a plain path in a callback", () => {
  it("reads the data's key, whatever the element's own is", () => {
    const data = '{"limit": 100, "orders": [{"amount": 50, "limit": 10}, {"amount": 150, "limit": 1000}]}';
    const body = 65 + (segment + 69 + search(3)) + (segment + search(3)) + 2;
    gives('{"filter": [{"var": "orders"}, {"<=": [{"var": "$current.amount"}, {"var": "limit"}]}]}', data, '[{"amount": 50, "limit": 10}]', 40 + (segment + search(3)) + 15 * 2 + 2 * (run1 + body));
  });

  it("reads the data's key where the element has none", () => {
    const body = 10 + 11 * 2 + (segment + search(3)) + (segment + 69 + search(2));
    gives('{"map": [{"var": "xs"}, [{"var": "note"}, {"var": "$current.note"}]]}', '{"note": "global", "xs": [{"a": 1}, {"note": "own"}]}', '[["global", null], ["global", "own"]]', 40 + (segment + search(3)) + 18 * 2 + 2 * (run1 + body));
  });

  it("is null where only the element has the key", () => {
    gives('{"map": [{"var": "xs"}, {"var": ["a", "none"]}]}', '{"xs": [{"a": 1}]}', '["none"]', 40 + (segment + search(2)) + 18 + run1 + segment + search(2));
  });

  it('of "" reads the whole data', () => {
    gives('{"map": [{"var": "xs"}, {"var": ""}]}', '{"xs": [1, 2]}', '[{"xs": [1, 2]}, {"xs": [1, 2]}]', 40 + (segment + search(2)) + 18 * 2 + 2 * (run1 + 70));
    gives('{"reduce": [{"var": "xs"}, {"var": ""}, 0]}', '{"xs": [1]}', '{"xs": [1]}', 40 + (segment + search(2)) + 8 + 10 + run1 + 70);
  });

  it("reads the data at any depth, and the outer element is read by the name a let gives it", () => {
    const data = '{"orders": [{"id": "a", "lines": [1, 2]}, {"id": "b", "lines": [3]}], "id": "all"}';
    const program =
      '{"map": [{"var": "orders"}, {"let": [[["order", {"var": "$current"}]], {"map": [{"var": "$order.lines"}, [{"var": "id"}, {"var": "$order.id"}, {"var": "$current"}, {"var": "$index"}]]}]}]}';
    const ofOrder = segment + 69 + search(3);
    const inner = run1 + (10 + 11 * 4) + (segment + search(3)) + ofOrder + 2 * segment;
    const outer = run1 + (30 + 11) + segment + 40 + ofOrder;
    gives(program, data, '[[["all", "a", 1, 0], ["all", "a", 2, 1]], [["all", "b", 3, 0]]]', 40 + (segment + search(3)) + 18 * 2 + 2 * outer + 18 * 3 + 3 * inner);
  });
});

describe("a computed path", () => {
  /** `cat`'s charges on `n` texts of `units` code units together: its base, the literals, and each text's weight, element and argument. */
  const cat = (n: number, units: number): number => 65 + 10 * n + (units + n) + 4 * n + 14 * n;

  it("that is text starting with $ is refused as ComputedBinding, before any other fault, whatever is bound or defaulted", () => {
    const env = expectOk(MapValue.of([["x", json("1")]]), "env");
    const refused = (program: string, path: string, gas: number): void => {
      const checked = expectOk(compile(expectOk(parse(program), program)), program);
      const o = run(S, checked, json('{"$x": 1}'), env, 1_000_000, 0);
      expect([o.result, o.used], program).toStrictEqual([{ ok: false, error: { kind: "Domain", op: "var", reason: { kind: "ComputedPath", refusal: { kind: "ComputedBinding", path: Preview.of(path) } } } }, gas]);
    };
    // the text's 6 a unit of weight is paid, and no access
    for (const rest of ["", "x", ".", "..x", "x..y", "nope", "current"]) refused(`{"var": {"cat": ["$", "${rest}"]}}`, `$${rest}`, cat(2, 1 + rest.length) + 6 * (rest.length + 2));
    refused('{"var": [{"cat": ["$", "x"]}, "default"]}', "$x", cat(2, 2) + 6 * 3);
    refused('{"let": [[["x", 2]], {"var": {"cat": ["$", "x"]}}]}', "$x", 30 + 11 + 10 + cat(2, 2) + 6 * 3);
    refused('{"map": [[1], {"var": {"cat": ["$", "index"]}}]}', "$index", 40 + (10 + 11 + 10) + 18 + run1 + cat(2, 6) + 6 * 7);
  });

  it("reads the data, a key starting with $ by the array form, and a callback's name as any other key", () => {
    const program = (path: string): string => `{"map": [[1], {"var": ${path}}]}`;
    const around = 40 + (10 + 11 + 10) + 18 + run1;
    gives(program('[["$x"]]'), '{"$x": 7}', "[7]", around + (10 + 11 + 10) + segment + search(2));
    gives(program('{"cat": ["cur", "rent"]}'), '{"current": 9}', "[9]", around + cat(2, 7) + 6 * 8 + segment + search(2));
    gives(program('{"cat": [""]}'), "7", "[7]", around + cat(1, 0) + 6 + 70);
  });
});

describe("a lookup in a callback", () => {
  it("looks its keys up in the data, never in the element", () => {
    // a key: its literal, its element, and split's 6 for each unit of its text's weight, one more than its length
    const key = (length: number): number => 10 + 20 + 6 * (length + 1);
    const body = 65 + 2 * key(1) + key(0) + 2 * (69 + search(3));
    gives('{"map": [{"var": "xs"}, {"missing": ["a", "b", ""]}]}', '{"a": 1, "xs": [{"b": 2}, {"b": 3}]}', '[["b"], ["b"]]', 40 + (segment + search(3)) + 18 * 2 + 2 * (run1 + body));
  });

  it("of missing_some counts the keys the data has", () => {
    // the minimum's literal, the keys' array and its two literals, then 20 for the minimum and
    // for each key, and 6 a unit of the keys' text
    const body = 80 + 10 + (10 + 11 * 2 + 10 * 2) + 20 * 3 + 6 * 2 * 2 + 2 * (69 + search(3));
    const program = (min: number): string => `{"map": [{"var": "xs"}, {"missing_some": [${min.toString()}, ["a", "b"]]}]}`;
    const gas = 40 + (segment + search(3)) + 18 + run1 + body;
    gives(program(1), '{"a": 1, "xs": [{"b": 2}]}', "[[]]", gas);
    gives(program(2), '{"a": 1, "xs": [{"b": 2}]}', '[["b"]]', gas);
  });

  it("reads a key that is a callback's name from the data, as it reads no binding", () => {
    gives('{"map": [[1], {"missing": ["current"]}]}', "null", '[["current"]]', 40 + (10 + 11 + 10) + 18 + run1 + 65 + 10 + 20 + 6 * 8 + 69);
  });
});

describe("a callback's names are bindings in scope of its body", () => {
  const callbacks = ["map", "filter", "all", "none", "find", "count", "some", "reduce"] as const;

  it("so a plain path headed by one is BindingShadow, in every callback", () => {
    for (const op of callbacks) {
      for (const name of op === "reduce" ? ["current", "index", "accumulator"] : ["current", "index"]) {
        refuses(`{"${op}": [[1], {"var": "${name}"}]}`, shadow(name, name));
        refuses(`{"${op}": [[1], {"!": [{"var": ["${name}.x", 0]}]}]}`, shadow(`${name}.x`, name));
      }
    }
  });

  it("accumulator only in reduce's: elsewhere it is the data's", () => {
    for (const op of callbacks.filter((o) => o !== "reduce")) expect(compile(expectOk(parse(`{"${op}": [[1], {"var": "accumulator"}]}`), op)).ok, op).toBe(true);
    refuses('{"reduce": [[1], {"map": [[1], {"var": "accumulator"}]}, 0]}', shadow("accumulator", "accumulator"));
    gives('{"map": [[1], {"var": "accumulator"}]}', '{"accumulator": 7}', "[7]", 40 + (10 + 11 + 10) + 18 + run1 + segment + search(2));
  });

  it("not in the collection, the quorum or the initial value, unless a callback encloses the whole", () => {
    const data = '{"current": [1], "index": 1, "accumulator": 5}';
    const read = segment + search(3);
    gives('{"map": [{"var": "current"}, {"var": "$current"}]}', data, "[1]", 40 + read + 18 + run1 + segment);
    gives('{"some": [{"var": "current"}, {"var": "$current"}, {"var": "index"}]}', data, "true", 40 + read + 8 + read + run1 + segment);
    gives('{"reduce": [{"var": "current"}, {"var": "$accumulator"}, {"var": "accumulator"}]}', data, "5", 40 + read + 8 + read + run1 + segment);
    refuses('{"map": [[1], {"map": [{"var": "current"}, 1]}]}', shadow("current", "current"));
    refuses('{"map": [[1], {"some": [[1], 1, {"var": "index"}]}]}', shadow("index", "index"));
    refuses('{"reduce": [[1], {"reduce": [[1], 1, {"var": "accumulator"}]}, 0]}', shadow("accumulator", "accumulator"));
  });

  it("and the data's key of that name is read by its exact segment", () => {
    gives('{"map": [[1], {"var": [["current"]]}]}', '{"current": 9}', "[9]", 40 + (10 + 11 + 10) + 18 + run1 + (10 + 11 + 10) + segment + search(2));
  });
});

describe("the aliases === and !==", () => {
  it("are == and !=: one program, one identity, one gas, and the operation's own name in a refusal", () => {
    for (const [alias, own, equal] of [["===", "==", true], ["!==", "!=", false]] as const) {
      const [a, o] = [`{"${alias}": [{"var": "x"}, 1]}`, `{"${own}": [{"var": "x"}, 1]}`].map((p) => expectOk(parse(p), p));
      if (a === undefined || o === undefined) return expect.unreachable("two programs");
      expect(Value.equals(a.canonical(), o.canonical()), alias).toBe(true);
      expect(expectOk(a.id(), alias)).toStrictEqual(expectOk(o.id(), own));
      expect(expectOk(render(a), alias)).toBe(expectOk(render(o), own));
      // each argument, an integer or a text, is a node (14) and its weight: 1, or 2 for a text of one character
      const gas = 50 + (segment + search(2)) + 10 + 14 * 2;
      for (const op of [alias, own]) {
        gives(`{"${op}": [{"var": "x"}, 1]}`, '{"x": 1}', String(equal), gas + 2);
        gives(`{"${op}": [{"var": "x"}, 1]}`, '{"x": "1"}', String(!equal), gas + 3);
      }
      const arity = `{"${alias}": [1]}`;
      const checked = expectOk(compile(expectOk(parse(arity), arity)), arity);
      expect(run(S, checked, Value.null, undefined, 1000, 0).result).toStrictEqual({ ok: false, error: { kind: "Arity", op: own, expected: { kind: "Exactly", count: 2 }, actual: 1 } });
    }
  });

  it("are no operations of the canonical form", () => {
    for (const alias of ["===", "!=="]) {
      const form = json(`{"jlvm": 1, "expr": {"op": "${alias}", "args": [{"lit": 1}, {"lit": 1}]}}`);
      const cause = { path: ["expr", "op"].map((k) => ({ kind: "Key", key: Preview.of(k) })), reason: { kind: "UnknownTextAlternative", actual: Preview.of(alias) } };
      expect(fromCanonical(form), alias).toStrictEqual({ ok: false, error: { kind: "Malformed", reason: { kind: "Decode", cause } } });
    }
  });
});
