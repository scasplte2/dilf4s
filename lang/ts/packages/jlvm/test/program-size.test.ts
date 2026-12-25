/** The size and depth walk of a program (jlvm.md section 1): what it counts, where it stops, and which bound is met first. */
import { Value } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import { type Expr, Fields, MAX_PROGRAM_DEPTH, MAX_PROGRAM_SIZE, named, programOf } from "../src/ast.js";
import { expectOk } from "./vectors.js";

const text = (s: string): Value => expectOk(Value.text(s), "text");

const deep: Expr = Array.from({ length: MAX_PROGRAM_DEPTH + 1 }).reduce<Expr>((e) => ({ arr: [e] }), { lit: text("") });
const heavy: Expr = { lit: text("k".repeat(MAX_PROGRAM_SIZE)) };
const TOO_DEEP = { ok: false, error: { kind: "Limit", reason: { kind: "ProgramDepth", max: MAX_PROGRAM_DEPTH } } };
const TOO_LARGE = { ok: false, error: { kind: "Limit", reason: { kind: "ProgramSize", max: MAX_PROGRAM_SIZE } } };

describe("the size and depth walk", () => {
  it("counts names until the size bound, and reads no further", () => {
    expect(named(["ab", "c"], 1)).toBe(6);
    let read = 0;
    function* endless(): Generator<string> {
      for (;;) {
        read += 1;
        yield "k";
      }
    }
    expect(named(endless(), MAX_PROGRAM_SIZE)).toBe(MAX_PROGRAM_SIZE + 2);
    expect(read).toBe(2);
  });

  it("reads a parsed map's keys only until the size bound", () => {
    let read = 0;
    const long = "k".repeat(MAX_PROGRAM_SIZE);
    const entry = (key: string): readonly [string, Expr] =>
      Object.defineProperty<[string, Expr]>([key, {}], 0, {
        get: () => {
          read += 1;
          return key;
        },
      });
    const map = Fields.of(Array.from({ length: 1000 }, (_, i) => entry(i.toString().padStart(3, "0") + long)));
    read = 0;
    const size = named(map.keys(), 1);
    expect(size).toBeGreaterThan(MAX_PROGRAM_SIZE);
    expect(read).toBeLessThanOrEqual(2);
  });

  it("visits a node's children in order, so the first bound met is the one refused", () => {
    expect(programOf({ arr: [deep, heavy] })).toMatchObject(TOO_DEEP);
    expect(programOf({ arr: [heavy, deep] })).toMatchObject(TOO_LARGE);
    // a map's fields, in code-point order of their keys
    expect(programOf({ map: new Map([["b", heavy], ["a", deep]]) })).toMatchObject(TOO_DEEP);
    expect(programOf({ map: new Map([["b", deep], ["a", heavy]]) })).toMatchObject(TOO_LARGE);
  });

  it.each([
    ["", 1],
    ["ab.c", 6],
    ["$ab", 4],
    ["$ab.c", 6],
  ])("counts the path %j as its segments and name", (path, size) => {
    // `arr` is 1, and the literal its weight and 1: together one at the bound, and one past it
    const beside = (n: number): Expr => ({ arr: [{ var: path }, { lit: text("k".repeat(n)) }] });
    const empty = Number(text("").weight);
    const most = MAX_PROGRAM_SIZE - size - 2 - empty;
    expect(programOf(beside(most)).ok).toBe(true);
    expect(programOf(beside(most + 1))).toMatchObject(TOO_LARGE);
  });
});
