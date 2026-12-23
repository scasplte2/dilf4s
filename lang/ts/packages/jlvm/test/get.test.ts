/**
 * `get` of an array and an integer index, beside `get` of a map (jlvm.md section 5.4): the element or the default, the
 * refusals in their order, and the gas, each total summed from section 7's charges.
 */
import type { Value as V, ValueKind } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import type { GasSchedule } from "../src/gas.js";
import { parse, parseValue, SCHEDULE_V5, type JlvmError } from "../src/index.js";
import { run } from "../src/machine.js";
import { compile } from "../src/node.js";
import { expectOk, valued } from "./vectors.js";

/** Schedule v5's operation costs without its input and result charges. */
const S: GasSchedule = { ...SCHEDULE_V5, io: undefined };

const json = (text: string): V => expectOk(parseValue(text), text);

function at(program: string, limit: number): ReturnType<typeof run> {
  const checked = expectOk(compile(expectOk(parse(program), program)), program);
  return run(S, checked, json(DATA), undefined, limit, 0);
}

const DATA = '{"xs": [10, null, "c"], "none": [], "m": {"0": "text zero", "a": 1}}';

const base = 40;
const literal = 10;
const segment = 69;
/** Reading a key of the data: the access, its segment, and a search of its 3 entries (3 levels). */
const read = 70 + segment + 17 * 3;
/** What the arguments and the operation's base cost, with a literal index. */
const called = base + read + literal;

/** The program gives `value` using exactly `gas`; one gas less and it runs out, asking for `gas`. */
function gives(program: string, value: string, gas: number): void {
  const whole = at(program, 1_000_000);
  expect([valued(expectOk(whole.result, program)), whole.used], program).toStrictEqual([valued(json(value)), gas]);
  const short = at(program, gas - 1);
  expect([short.result, short.used], `${program}, one gas short`).toStrictEqual([{ ok: false, error: { kind: "OutOfGas", required: gas, available: gas - 1 } }, gas - 1]);
}

/** The program is refused with `get`'s Type error, naming the kinds expected and found, after exactly `gas`. */
function refuses(program: string, kinds: readonly ValueKind[], actual: ValueKind, gas: number): void {
  const error: JlvmError = { kind: "Type", op: "get", reason: { kind: "Expected", expected: kinds, actual, role: { kind: "Argument" } } };
  const o = at(program, 1_000_000);
  expect([o.result, o.used], program).toStrictEqual([{ ok: false, error }, gas]);
}

describe("get of an array", () => {
  it("is the element at the index, counted from 0", () => {
    gives('{"get": [{"var": "xs"}, 0]}', "10", called + segment);
    gives('{"get": [{"var": "xs"}, 2]}', '"c"', called + segment);
    gives('{"get": [{"var": "xs"}, 2, "d"]}', '"c"', called + segment + literal);
  });

  it("is null, or the default, outside the array, however large the index", () => {
    // 2^64 and 2^64 + 2 would name elements if cut to 64 bits, and 2^53 + 1 is no exact number
    for (const i of ["3", "-1", "-3", "9007199254740993", "18446744073709551616", "18446744073709551618", "-18446744073709551616", `1${"0".repeat(400)}`]) {
      gives(`{"get": [{"var": "xs"}, ${i}]}`, "null", called + segment);
      gives(`{"get": [{"var": "xs"}, ${i}, "d"]}`, '"d"', called + segment + literal);
    }
  });

  it("is null, or the default, of an empty array", () => {
    for (const i of ["0", "-1"]) {
      gives(`{"get": [{"var": "none"}, ${i}]}`, "null", called + segment);
      gives(`{"get": [{"var": "none"}, ${i}, 7]}`, "7", called + segment + literal);
    }
  });

  it("replaces a null element with the default", () => {
    gives('{"get": [{"var": "xs"}, 1]}', "null", called + segment);
    gives('{"get": [{"var": "xs"}, 1, "d"]}', '"d"', called + segment + literal);
    gives('{"get": [{"var": "xs"}, 1, null]}', "null", called + segment + literal);
  });

  it("takes an integral number however it is written, a computed index and the alias", () => {
    gives('{"get": [{"var": "xs"}, 2.0]}', '"c"', called + segment);
    gives('{"getKey": [{"var": "xs"}, 0]}', "10", called + segment);
    gives('{"get": [{"var": "xs"}, {"length": [{"var": "none"}]}]}', "10", at('{"length": [{"var": "none"}]}', 1_000_000).used + base + read + segment);
  });

  it("refuses any index but an integer, for its base alone", () => {
    refuses('{"get": [{"var": "xs"}, 0.5]}', ["int"], "rational", called);
    refuses('{"get": [{"var": "xs"}, "0"]}', ["int"], "text", called);
    refuses('{"get": [{"var": "xs"}, null, "d"]}', ["int"], "null", called + literal);
    refuses('{"get": [{"var": "xs"}, true]}', ["int"], "bool", called);
  });
});

describe("get of anything else", () => {
  it("reads a map by text alone, paying its search", () => {
    // 2 entries: 3 levels
    gives('{"get": [{"var": "m"}, "0"]}', '"text zero"', called + 17 * 3);
    gives('{"get": [{"var": "m"}, "b", 7]}', "7", called + 17 * 3 + literal);
    refuses('{"get": [{"var": "m"}, 0]}', ["text"], "int", called);
  });

  it("refuses a first argument that is neither, whatever the second is", () => {
    for (const k of ["0", '"a"', "0.5", "null"]) {
      refuses(`{"get": ["xs", ${k}]}`, ["map", "array"], "text", base + 2 * literal);
      refuses(`{"get": [null, ${k}]}`, ["map", "array"], "null", base + 2 * literal);
    }
  });
});

describe("has, set and unset", () => {
  it("still take a map alone", () => {
    for (const [op, rest] of [["has", "0"], ["set", "0, 1"], ["unset", "0"]] as const) {
      expect(at(`{"${op}": [{"var": "xs"}, ${rest}]}`, 1_000_000).result, op).toStrictEqual({
        ok: false,
        error: { kind: "Type", op, reason: { kind: "Expected", expected: ["map"], actual: "array", role: { kind: "Argument" } } },
      });
    }
  });
});
