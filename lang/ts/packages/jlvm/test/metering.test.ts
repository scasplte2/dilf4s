/**
 * Denial-of-service regressions, ported from the reference's `MeteringSuite` and Rust's `tests/metering.rs`: every
 * unit of work is charged before it is done, bounded by the gas limit, and nothing hashes or recurses on
 * attacker-chosen input. Timed comparisons are replaced by what they guard that is deterministic: results, error
 * kinds, gas gaps, and equal gas for colliding and ordinary inputs. Cases that would take hours if the guard failed
 * (a whole walk of `2^40` units, a copy of every entry per update) finish within the suite's timeout.
 */
import { ArrayValue, MapValue, Preview, TextValue, Value, type Value as V } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import { base, compared, GAS_CAP, MAX_GAS_LIMIT, Searches, sized, units, UNPAID, type GasSchedule } from "../src/gas.js";
import { absent, run } from "../src/machine.js";
import { compile } from "../src/node.js";
import {
  DEFAULT_GAS_LIMIT,
  MAX_DEDUP_ELEMENTS,
  messageOf,
  parse,
  parseValue,
  SCHEDULE_V4,
  siteOf,
  toWire,
  type JlvmError,
  type Outcome,
} from "../src/index.js";
import { expectOk } from "./vectors.js";

/**
 * Schedule v4's operation costs without its input and result charges: these tests pin what the operations charge,
 * which the inputs' and the result's charges (io-charges.test.ts, and the vectors) only add to. No published schedule
 * is this one, so the machine runs it directly, after the program is compiled.
 */
const S: GasSchedule = { ...SCHEDULE_V4, io: undefined };

const t = (s: string): V => expectOk(Value.text(s), "text");
const int = (n: number | bigint): V => expectOk(Value.int(BigInt(n)), "an integer");
const arr = (vs: readonly V[]): V => expectOk(ArrayValue.of(vs), "an array");
const obj = (kvs: readonly (readonly [string, V])[]): V => expectOk(MapValue.of(kvs), "a map");
const json = (text: string): V => expectOk(parseValue(text), text);
const repeat = <T>(x: T, n: number): T[] => Array.from({ length: n }, () => x);

function evalLimit(program: string, data: V, gasLimit: number, env?: MapValue): Outcome {
  const root = compile(expectOk(parse(program), program.slice(0, 80)));
  if (!root.ok) return { gasUsed: 0, result: root, warnings: [] };
  const r = run(S, root.value, data, env, gasLimit, 0);
  return { gasUsed: r.used, result: r.result, warnings: r.warnings };
}

const evaluated = (program: string, data: V = Value.null): Outcome => evalLimit(program, data, DEFAULT_GAS_LIMIT);
const kind = (o: Outcome): string => (o.result.ok ? "value" : o.result.error.kind);
const valueOf = (o: Outcome): V => expectOk(o.result, "a value");

/** `2^k` distinct strings of length `2k` with one Java hash code: every combination of "Aa" and "BB". */
const combinations = (k: number, a: string, b: string): string[] => Array.from({ length: k }).reduce<string[]>((acc) => acc.flatMap((s) => [s + a, s + b]), [""]);
const colliding = (k: number): string[] => combinations(k, "Aa", "BB");
const control = (k: number): string[] => combinations(k, "Aa", "Ac");

describe("metering", { timeout: 120_000 }, () => {
  it("production dedup keys preserve unsigned bytes, Unicode and first occurrences", () => {
    const values = [json('"0x00"'), json('"0x7f"'), json('"0x80"'), json('"0xff"'), t("\u0000"), t("\u00ff"), t("\u0100"), t("\u{10000}")];
    const data = obj([["xs", arr([...values, ...[...values].reverse()])], ["ys", arr(values)]]);
    expect(evaluated('{"unique":{"var":"xs"}}', data).result).toEqual({ ok: true, value: arr(values) });
    expect(evaluated('{"intersect":[{"var":"xs"},{"var":"ys"}]}', data).result).toEqual({ ok: true, value: json("true") });
    expect(evaluated('{"intersect":[["0x00"],["0x80"]]}').result).toEqual({ ok: true, value: json("false") });
    expect(evaluated('{"intersect":[["ÿ"],["Ā"]]}').result).toEqual({ ok: true, value: json("false") });
  });

  it("join charges its output before building it", () => {
    const p = '{"join": [{"var": "xs"}, {"var": "sep"}]}';
    const fits = evaluated(p, obj([["xs", arr(repeat(Value.null, 1000))], ["sep", t("x".repeat(1000))]]));
    const out = Number(valueOf(fits).weight);
    expect(fits.gasUsed).toBeGreaterThanOrEqual(S.costs.join.perUnit * out);
    const oversized = evaluated(p, obj([["xs", arr(repeat(Value.null, 5000))], ["sep", t("x".repeat(5000))]]));
    expect(kind(oversized), "25 MB of separators is Limit").toBe("Limit");
    expect(oversized.gasUsed, "rejected before its output is charged").toBeLessThan(S.costs.join.perUnit * 4999 * 5000);
  });

  it("cat and join charge for rendering numbers", () => {
    const fifth = expectOk(Value.number(1n, 5n ** 1764n), "1/5^1764");
    const half = expectOk(Value.number(1n, 1n << 4095n), "1/2^4095");
    for (const [p, v] of [
      ['{"cat": {"var": "xs"}}', fifth],
      ['{"cat": {"var": "xs"}}', half],
      ['{"join": [{"var": "xs"}, ""]}', fifth],
    ] as const) {
      const o = evaluated(p, obj([["xs", arr(repeat(v, 20))]]));
      expect(o.gasUsed, "at least 1 gas per output character").toBeGreaterThanOrEqual(Number(valueOf(o).weight));
    }
    const cat = '{"cat": {"var": "xs"}}';
    const ints = evaluated(cat, obj([["xs", arr(Array.from({ length: 1000 }, (_, i) => int(i * 1_000_003)))]]));
    const words = evaluated(cat, obj([["xs", arr(repeat(t("w"), 1000))]]));
    expect(ints.gasUsed, "1000 rendered integers cost more than 1000 letters").toBeGreaterThan(words.gasUsed);
  });

  it("+ and * bound every intermediate", () => {
    expect(kind(evaluated('{"*": {"var": "xs"}}', obj([["xs", arr([...repeat(int(2), 10000), int(0)])]]))), "spread").toBe("Limit");
    expect(kind(evaluated(`{"*": [${repeat("2", 5000).join(", ")}, 0]}`)), "strict").toBe("Limit");
    expect(valueOf(evaluated(`{"+": [${repeat("1", 5000).join(", ")}, 0]}`))).toEqual(int(5000));
  });

  it("each step pays for its accumulator", () => {
    const o = evaluated('{"*": {"var": "xs"}}', obj([["xs", arr(repeat(int(2), 4000))]]));
    expect(Value.equals(valueOf(o), int(1n << 4000n))).toBe(true);
    const accumulators = Array.from({ length: 3999 }, (_, i) => 1 + Math.floor((i + 1) / 64)).reduce((a, b) => a + b, 0);
    expect(o.gasUsed).toBeGreaterThanOrEqual(S.costs["*"].perUnit * accumulators);
  });

  it("walks pay per node and per unit of weight, merkle_verify's claim alone per node", () => {
    const long = t("x".repeat(64_000));
    const texts = arr(repeat(long, 3));
    const rational = json("2.5");
    const record = obj([["owner", t("0".repeat(42))], ["amount", int(7)]]);
    // [value, nodes, weight]: a text is one node, a rational two, a map one per key; the rest is payload
    const sizes: readonly (readonly [V, number, number])[] = [
      [long, 1, 64_001],
      [texts, 4, 192_004],
      [rational, 2, 2],
      [record, 5, 58],
    ];
    for (const [v, n, w] of sizes) expect([units("Nodes", v), units("Weight", v)], `${n.toString()} nodes`).toEqual([n, w]);
    for (const op of ["==", "!=", "===", "!=="] as const) {
      expect(sized(S, op, [long, long]), op).toBe(2 * (14 * 1 + 64_001));
      expect(sized(S, op, [record, record]), op).toBe(2 * (14 * 5 + 58));
    }
    // in: 22 per node, 1 per unit of weight and 1 per element of each argument
    expect(sized(S, "in", [long, texts])).toBe(22 * 1 + 64_001 + 1 + (22 * 4 + 192_004 + 3));
    // unique and intersect: their per-element rate, 20 per node and 4 per unit of weight
    expect(sized(S, "unique", [texts])).toBe(711 * 3 + 20 * 4 + 4 * 192_004);
    expect(sized(S, "intersect", [texts, texts])).toBe(2 * (462 * 3 + 20 * 4 + 4 * 192_004));
    // merkle_verify: the head and the proof 5 + 8 per unit of weight, the claim (argument 1) 5 per node and 8 per unit
    const head = expectOk(Value.bytes(new Uint8Array(32)), "a head");
    expect(sized(S, "merkle_verify", [head, texts, record])).toBe(13 * 33 + (5 * 4 + 8 * 192_004) + 13 * 58);
    expect(base(S, "merkle_verify")).toBe(1000);
  });

  it("min and max pay 1 per unit of the accumulator's weight for each comparison after the first", () => {
    // a wide rational stays the accumulator (the largest for max, the smallest for min): each operand after it adds its
    // literal, its size charge and one comparison, which pays the operation's own rate on it and not <'s rational rate
    const wide = (sign: bigint): V => expectOk(Value.number(((1n << 4000n) + 1n) * sign, 3n), "a wide rational");
    const [largest, smallest] = [wide(1n), wide(-1n)];
    const data = obj([
      ["max", largest],
      ["min", smallest],
    ]);
    const run = (op: "min" | "max", ones: number): number => evaluated(`{"${op}": [{"var": "${op}"}${", 1".repeat(ones)}]}`, data).gasUsed;
    const step = (op: "min" | "max", acc: V): number => S.literal + sized(S, op, [int(1)]) + compared(S, op, acc);
    expect(compared(S, "max", largest)).toBe(Number(largest.weight));
    expect(compared(S, "min", smallest)).toBe(Number(smallest.weight));
    expect(compared(S, "max", largest)).toBe(sized(S, "<", [largest]) - 14 * Number(largest.weight));
    expect(run("max", 3) - run("max", 2)).toBe(step("max", largest));
    expect(run("min", 3) - run("min", 2)).toBe(step("min", smallest));
    expect(run("max", 1) - run("max", 0)).toBe(S.literal + sized(S, "max", [int(1)]));
  });

  it("unique and intersect cost the same for colliding strings", () => {
    // both within the default limit: intersect keys both arrays of 2^13 strings, each string one node and 27 units of
    // weight, about 9.7 million gas at schedule v4's rates (past the limit at schedule v2's 24 per unit of weight)
    const same = arr(colliding(13).map(t));
    const other = arr(control(13).map(t));
    const unique = '{"unique": {"var": "xs"}}';
    const intersect = '{"intersect": [{"var": "xs"}, {"var": "xs"}]}';
    const u = evaluated(unique, obj([["xs", same]]));
    expect(Value.equals(valueOf(u), same)).toBe(true);
    expect(u.gasUsed).toBe(evaluated(unique, obj([["xs", other]])).gasUsed);
    const i = evaluated(intersect, obj([["xs", same]]));
    expect(Value.equals(valueOf(i), json("true"))).toBe(true);
    expect(i.gasUsed).toBe(evaluated(intersect, obj([["xs", other]])).gasUsed);
  });

  it("an array past the dedup bound is refused from its length, before any element is keyed", () => {
    expect(MAX_DEDUP_ELEMENTS).toBe(2 ** 22);
    // an element whose key is refused from its weight (its encoding would pass the ceiling): keyed first, it would be
    // ValueEncoding, so DedupElements shows that no element was keyed
    const heavy = arr(repeat(arr(repeat(Value.null, 2 ** 20)), 2 ** 12));
    const zero = int(0);
    const over = arr([heavy, ...repeat(zero, MAX_DEDUP_ELEMENTS)]);
    const one = arr([zero]);
    // nulls, whose keys hold no bytes: an array at the bound keyed whole, as no shared vector does
    const nothing = arr([Value.null]);
    const atBound = arr(repeat(Value.null, MAX_DEDUP_ELEMENTS));
    const run = (p: string, data: readonly (readonly [string, V])[]) => evalLimit(p, obj(data), 2 ** 40).result;
    const failed = (p: string, data: readonly (readonly [string, V])[]): JlvmError => {
      const r = run(p, data);
      return r.ok ? expect.unreachable(`${p}: a value`) : r.error;
    };
    const refused = (e: JlvmError, op: "unique" | "intersect"): void => {
      expect(e).toStrictEqual({ kind: "Limit", reason: { kind: "DedupElements", op, max: MAX_DEDUP_ELEMENTS } });
    };
    const unique = '{"unique": {"var": "a"}}';
    const intersect = '{"intersect": [{"var": "a"}, {"var": "b"}]}';
    refused(failed(unique, [["a", over]]), "unique");
    // the second array holds a key that is refused: keyed before the first array's length, it would show
    refused(failed(intersect, [["a", over], ["b", arr([heavy])]]), "intersect");
    refused(failed(intersect, [["a", one], ["b", over]]), "intersect");
    refused(failed(intersect, [["a", over], ["b", over]]), "intersect");
    // the kinds come first, and null is the empty set
    const type = failed('{"intersect": [{"var": "a"}, "x"]}', [["a", over]]);
    expect(type).toStrictEqual({ kind: "Type", op: "intersect", reason: { kind: "Expected", expected: ["array"], actual: "text", role: { kind: "Argument" } } });
    expect(run('{"intersect": [{"var": "a"}, null]}', [["a", over]])).toEqual({ ok: true, value: json("false") });
    expect(run('{"intersect": [null, {"var": "b"}]}', [["b", over]])).toEqual({ ok: true, value: json("true") });
    // within the bound the heavy element is keyed, and refused
    const keyed = failed(unique, [["a", arr([heavy])]]);
    const ceiling = 2 ** 31 - 9;
    expect(keyed).toStrictEqual({ kind: "Limit", reason: { kind: "ValueEncoding", op: "unique", max: ceiling, cause: { kind: "TooLarge", limit: ceiling } } });
    // at the bound, unique's array and intersect's second are keyed whole
    expect(run(unique, [["a", atBound]])).toEqual({ ok: true, value: nothing });
    expect(run(intersect, [["a", nothing], ["b", atBound]])).toEqual({ ok: true, value: json("true") });
  });

  it("unique keeps first occurrences, and intersect is a subset test", () => {
    const run = (p: string): V => valueOf(evaluated(p));
    const same = (a: V, b: string): boolean => Value.equals(a, json(b));
    expect(same(run('{"unique": [[3, "a", 1, 3, [1], {"literal": {"k": 1}}, "a", 2, [1], {"literal": {"k": 1}}, null, 2, null]]}'), '[3, "a", 1, [1], {"k": 1}, 2, null]')).toBe(true);
    expect(same(run('{"unique": [[1, 2.5, 1, 2.5]]}'), "[1, 2.5]")).toBe(true);
    expect(same(run('{"intersect": [[2, [1], "x"], [[1], 1, 2, "x"]]}'), "true")).toBe(true);
    expect(same(run('{"intersect": [[2, [1, 2]], [[1], 1, 2]]}'), "false")).toBe(true);
  });

  it("lookups pay for the path text before resolving it", () => {
    const long = t(repeat("a", 50001).join("."));
    for (const p of ['{"missing_some": [0, [{"var": "p"}]]}', '{"missing": [{"var": "p"}]}']) {
      const gap = evaluated(p, obj([["p", long]])).gasUsed - evaluated(p, obj([["p", t("a")]])).gasUsed;
      expect(gap, p).toBeGreaterThanOrEqual(Number(long.weight));
    }
  });

  it("lookups bound what they return, never a key they read: one absent key past the result bound", () => {
    // as Scala and Rust: missing_some whose minimum is met returns [], whatever the keys weigh; missing returns them
    const data = obj([["ks", arr([t("a".repeat(2 ** 24))])]]);
    expect(evalLimit('{"missing_some": [0, {"var": "ks"}]}', data, 1e9).result).toEqual({ ok: true, value: json("[]") });
    expect(kind(evalLimit('{"missing_some": [1, {"var": "ks"}]}', data, 1e9))).toBe("Limit");
    expect(kind(evalLimit('{"missing": {"var": "ks"}}', data, 1e9))).toBe("Limit");
  });

  it("inside callbacks, missing pays for every frame", () => {
    const data = obj([["ks", arr(Array.from({ length: 50 }, (_, i) => t(`k${i.toString()}`)))]]);
    const gas = (p: string): number => evaluated(p, data).gasUsed;
    const frames = gas('{"map": [[1], {"map": [[1], {"missing": {"var": [["ks"]]}}]}]}') - gas('{"map": [[1], {"missing": {"var": [["ks"]]}}]}');
    const varFrame = gas('{"map": [[1], {"map": [[1], {"var": "k0"}]}]}') - gas('{"map": [[1], {"var": "k0"}]}');
    expect(frames - varFrame).toBeGreaterThanOrEqual(50 * S.perPathSegment - S.perPathSegment);
  });

  it("each frame a read searches pays for its first key's length", () => {
    // every frame's element holds a 96-character key the query shares all but its last character with
    const data = obj([["xs", arr([obj([[`${"k".repeat(95)}b`, t("v")]])])]]);
    const nested = (frames: number, key: string): string => Array.from({ length: frames }).reduce<string>((inner) => `{"map": [{"var": "xs"}, ${inner}]}`, `{"var": "${key}"}`);
    // a 96-character key counts 4 segments where a 1-character key counts 1: 3 more, once itself and once per frame;
    // and each frame's one-entry map is searched as `get` searches, over its 2 levels: `get`'s per-block rate for each
    const searched = 3 * (S.costs.get.search?.perBlock ?? 0) * 2;
    for (const frames of [1, 2, 3]) {
      const delta = evaluated(nested(frames, `${"k".repeat(95)}a`), data).gasUsed - evaluated(nested(frames, "a"), data).gasUsed;
      expect(delta, `${frames.toString()} frames`).toBe(3 * S.perPathSegment * (1 + frames) + searched * frames);
    }
  });

  it("a path pays for each map it is looked up in, and one gas short is refused by that search", () => {
    // get's search: 17 a level, and 1 more for each 128 UTF-16 units of the key, over ceil(log2(entries + 1)) + 1 levels
    const [read, segment] = [70, 69];
    const filled = (n: number, more: readonly (readonly [string, V])[]): V => obj([...Array.from({ length: n - more.length }, (_, i): readonly [string, V] => [`filler${i.toString()}`, int(0)]), ...more]);
    const costs = (p: string, data: V, cost: number): void => {
      const paid = evalLimit(p, data, cost);
      expect([paid.result.ok, paid.gasUsed], p).toEqual([true, cost]);
      const short = evalLimit(p, data, cost - 1);
      expect([short.result, short.gasUsed], p).toStrictEqual([{ ok: false, error: { kind: "OutOfGas", required: cost, available: cost - 1 } }, cost - 1]);
    };
    // 3, 1000 and 1 entries: 3, 11 and 2 levels
    const chain = filled(3, [["a", filled(1000, [["b", obj([["c", int(7)]])]])]]);
    costs('{"var": "a.b.c"}', chain, read + 3 * segment + 17 * (3 + 11 + 2));
    costs('{"var": "x.b.c"}', chain, read + 3 * segment + 17 * 3);
    const second = read + 3 * segment + 17 * (3 + 11);
    expect(evalLimit('{"var": "a.b.c"}', chain, second - 1).result, "the second map's search").toStrictEqual({ ok: false, error: { kind: "OutOfGas", required: second, available: second - 1 } });
    costs('{"var": "999.0"}', arr(repeat(arr([int(1)]), 1000)), read + 2 * segment);
    // 100 entries are 8 levels
    const keys: readonly (readonly [string, number, number])[] = [
      ["k".repeat(127), 4, 0],
      ["k".repeat(128), 5, 1],
      ["k".repeat(256), 9, 2],
      ["\u{1f600}".repeat(63), 4, 0],
      ["\u{1f600}".repeat(64), 5, 1],
      ["\u20ac".repeat(127), 4, 0],
    ];
    for (const [key, count, blocks] of keys) costs(`{"var": "${key}"}`, filled(100, []), read + segment * count + (17 + blocks) * 8);
    // missing and missing_some pay as var does: 1000 entries against 3 are 8 levels more, 100 against 1 are 6 more
    const small = filled(3, [["a", obj([["b", int(1)]])]]);
    const large = filled(1000, [["a", filled(100, [["b", int(1)]])]]);
    const gaps: readonly (readonly [string, number])[] = [
      ['{"var": "a.b"}', 8 + 6],
      ['{"missing": ["a.b", "z.b", ""]}', 8 + 6 + 8],
      ['{"missing_some": [1, ["a.b", "z.b"]]}', 8 + 6 + 8],
      ['{"missing": ["a.b", 1]}', 0],
      ['{"missing_some": ["1", ["a.b"]]}', 0],
      ['{"map": [[{"object": {"a": 1}}], {"var": "a"}]}', 8],
    ];
    for (const [p, levels] of gaps) expect(evaluated(p, large).gasUsed - evaluated(p, small).gasUsed, p).toBe(17 * levels);
  });

  it("a missing key pays for its segments as a written path does, before each of its searches", () => {
    const segment = 69;
    // the base, then per key a literal, its element, and split's rate for each unit of its text's weight
    const upTo = (...keys: string[]): number => keys.reduce((n, k) => n + 10 + 20 + S.costs.split.perUnit * Number(t(k).weight), 65);
    const lookup = (...keys: string[]): string => `{"missing": [${keys.map((k) => `"${k}"`).join(", ")}]}`;
    const refused = (p: string, data: V, limit: number, required: number): void => {
      const out = evalLimit(p, data, limit);
      expect([out.result, out.gasUsed], `${p} at ${limit.toString()}`).toStrictEqual([{ ok: false, error: { kind: "OutOfGas", required, available: limit } }, limit]);
    };
    const costs = (p: string, data: V, cost: number): void => {
      const paid = evalLimit(p, data, cost);
      expect([paid.result.ok, paid.gasUsed], p).toEqual([true, cost]);
      refused(p, data, cost - 1, cost);
    };
    // 3 and 1 entries: 3 and 2 levels
    const data = obj([["a", obj([["b", int(1)]])], ["k", int(0)], ["x", int(0)]]);
    const two = lookup("k", "a.b");
    const second = upTo("k", "a.b") + (segment + 17 * 3) + 2 * segment;
    costs(two, data, second + 17 * 3 + 17 * 2);
    // one gas short of the second key's segments, and none left for the search after them
    refused(two, data, second - 1, second);
    refused(two, data, second, second + 17 * 3);
    costs(lookup("999.0", "1000.0"), arr(repeat(arr([int(1)]), 1000)), upTo("999.0", "1000.0") + 4 * segment);
    // 1 for `z`, 3 for 64 units
    const long = `z.${"u".repeat(64)}`;
    costs(lookup(long), data, upTo(long) + 4 * segment + 17 * 3);
    costs(lookup("a.b", ""), data, upTo("a.b", "") + 2 * segment + 17 * (3 + 2));
    // in a callback, once an element, besides the frame's charge, which counts the whole text: 1 either way
    const xs = obj([["xs", arr([int(1), int(2)])]]);
    const inside = (key: string): number => evaluated(`{"map": [{"var": "xs"}, {"missing": ["${key}"]}]}`, xs).gasUsed;
    expect(inside("z.y.x") - inside("z")).toBe(2 * (2 * segment + S.costs.split.perUnit * Number(t("z.y.x").weight - t("z").weight)));
  });

  it("a lookup reads no key after the first charge the gas left cannot pay, and has no result", () => {
    const segment = S.perPathSegment;
    const keys = ["a", "b.c", "d.e.f.g"].map((k) => expectOk(TextValue.of(k), k));
    const lookup = (left: number): { readonly gone: unknown; readonly spent: number; readonly read: readonly string[] } => {
      const read: string[] = [];
      const searches = new Searches(S, left);
      const gone = absent(keys, (k) => {
        read.push(k.value);
        return searches.paySegments(segment, k.value.split(".").length) ? true : UNPAID;
      });
      return { gone, spent: searches.spent, read };
    };
    // the gas left, what the lookup needed, and how many keys it read
    const short: readonly (readonly [number, number, number])[] = [
      [segment - 1, segment, 1],
      [segment, 3 * segment, 2],
      [3 * segment - 1, 3 * segment, 2],
      [3 * segment, 7 * segment, 3],
      [7 * segment - 1, 7 * segment, 3],
    ];
    for (const [left, spent, count] of short) expect(lookup(left), left.toString()).toStrictEqual({ gone: UNPAID, spent, read: ["a", "b.c", "d.e.f.g"].slice(0, count) });
    expect(lookup(7 * segment)).toStrictEqual({ gone: keys, spent: 7 * segment, read: ["a", "b.c", "d.e.f.g"] });
  });

  it("an ambiguous read's path is rendered for its warning only once the read is paid for", () => {
    let joined = 0;
    class Counted extends Array<string> {
      override join(separator?: string): string {
        joined += 1;
        return super.join(separator);
      }
    }
    const checked = expectOk(compile(expectOk(parse('{"map": [{"var": "xs"}, {"var": "a.b"}]}'), "parses")), "compiles");
    const each = checked.root;
    if (each.t !== "each" || each.body.t !== "read") return expect.unreachable("a map of a read");
    const program = { ...checked, root: { ...each, body: { ...each.body, ref: { bound: false, path: Counted.from(["a", "b"]) } as const } } };
    const ab = obj([["b", int(1)]]);
    const data = obj([["a", ab], ["xs", arr([obj([["a", ab]])])]]);
    const whole = run(S, program, data, undefined, DEFAULT_GAS_LIMIT, 0);
    expect([whole.warnings, joined]).toStrictEqual([[{ kind: "AmbiguousPath", path: Preview.of("a.b") }], 1]);
    // the read's searches are the run's last charge
    const short = run(S, program, data, undefined, whole.used - 1, 0);
    expect([short.result, short.warnings, joined]).toStrictEqual([{ ok: false, error: { kind: "OutOfGas", required: whole.used, available: whole.used - 1 } }, [], 1]);
  });

  it("missing_some checks its minimum before its keys", () => {
    const refusal = (p: string): unknown => evaluated(p).result;
    expect(refusal('{"missing_some": ["1", [1]]}')).toStrictEqual({ ok: false, error: { kind: "Type", op: "missing_some", reason: { kind: "Expected", expected: ["int"], actual: "text", role: { kind: "Argument" } } } });
    expect(refusal('{"missing_some": [1, [1]]}')).toStrictEqual({ ok: false, error: { kind: "Type", op: "missing_some", reason: { kind: "Expected", expected: ["text"], actual: "int", role: { kind: "Key" } } } });
  });

  it("a computed array path needs only up to its first unpaid segment", () => {
    const p = '{"var": [["a", "b", "c"]]}';
    const segment = S.perPathSegment;
    // the array expression and its literals, then the access and each segment
    const first = 4 * S.literal + 3 * S.element + S.varAccess + segment;
    for (const [limit, required] of [[first - 1, first], [first, first + segment], [first + segment, first + 2 * segment]] as const) {
      expect(evalLimit(p, Value.null, limit).result).toStrictEqual({ ok: false, error: { kind: "OutOfGas", required, available: limit } });
    }
    expect(evalLimit(p, Value.null, first + 2 * segment).result).toStrictEqual({ ok: true, value: Value.null });
  });

  it("the gas a lookup needed is exact below 2^53 and saturates there, where Scala's and Rust's goes on", () => {
    const p = expectOk(compile(expectOk(parse('{"missing": ["a"]}'), "parses")), "compiles");
    const segment = S.perPathSegment;
    const besides = S.costs.missing.base + S.costs.missing.perUnit + S.costs.split.perUnit * Number(t("a").weight);
    // the lookup's result at `limit`, its key's segment charged with `left` of the limit left
    const at = (limit: number, left: number, perPathSegment = segment): unknown =>
      run({ ...S, literal: limit - left - besides, perPathSegment }, p, Value.null, undefined, limit, 0).result;
    const refused = (required: number, available: number): unknown => ({ ok: false, error: { kind: "OutOfGas", required, available } });
    expect([MAX_GAS_LIMIT, GAS_CAP]).toEqual([2 ** 53 - 1, 2 ** 53]);
    expect(at(MAX_GAS_LIMIT - 1, segment - 1), "exact: the largest limit").toStrictEqual(refused(MAX_GAS_LIMIT, MAX_GAS_LIMIT - 1));
    expect(at(MAX_GAS_LIMIT, segment - 1), "exact: the cap itself").toStrictEqual(refused(GAS_CAP, MAX_GAS_LIMIT));
    // by the exact sum 2^53 + 1, 2^53 + 68 and 2^54 - 1
    for (const [left, rate] of [[segment - 2, segment], [0, segment], [0, GAS_CAP]] as const) {
      expect(at(MAX_GAS_LIMIT, left, rate), "past the cap").toStrictEqual(refused(GAS_CAP, MAX_GAS_LIMIT));
    }
  });

  it("a computed path is charged by its size before it is parsed", () => {
    // a trailing '.' makes the path malformed: parsing it is the only way to find out
    const starved = evalLimit('{"var": {"var": "p"}}', obj([["p", t(`${repeat("a", 50001).join(".")}.`)]]), S.varAccess + S.perPathSegment + 15);
    expect(kind(starved)).toBe("OutOfGas");
  });

  it("integer path segments are bounded before they are rendered", () => {
    const p = '{"var": [["m", {"var": "i"}]]}';
    expect(valueOf(evaluated(p, obj([["m", obj([["-1", int(7)], ["12", int(8)]])], ["i", int(-1)]])))).toEqual(int(7));
    expect(valueOf(evaluated(p, obj([["m", obj([["12", int(8)]])], ["i", int(12)]])))).toEqual(int(8));
    const huge = evaluated(p, obj([["m", obj([["-1", int(7)]])], ["i", int((1n << 4095n) + 1n)]]));
    expect(huge.result).toMatchObject({ ok: false, error: { kind: "Domain", op: "var" } });
  });

  it("a computed array path pays for the length of its segments", () => {
    const p = '{"var": [[{"var": "k"}]]}';
    const gap = evaluated(p, obj([["k", t("k".repeat(50000))]])).gasUsed - evaluated(p, obj([["k", t("k")]])).gasUsed;
    expect(gap).toBeGreaterThanOrEqual(Math.floor(50000 / 32));
  });

  it("object literals evaluate with long keys", () => {
    const p = `{"count": [{"var": "xs"}, {"object": {"${"k".repeat(50000)}": 1}}]}`;
    expect(valueOf(evaluated(p, obj([["xs", arr(repeat(int(1), 1000))]])))).toEqual(int(1000));
  });

  const lets = (n: number, names: readonly string[]): string => `{"let": [[${names.slice(0, n).map((x) => `["${x}", 1]`).join(", ")}], {"var": "$${names[n - 1] ?? ""}"}]}`;

  it("let compiles thousands of bindings", () => {
    expect(valueOf(evaluated(lets(8000, Array.from({ length: 8000 }, (_, i) => `n${i.toString()}`))))).toEqual(int(1));
  });

  it("let and reads cost the same for colliding names", () => {
    const bound = evaluated(lets(1024, colliding(10)));
    expect(valueOf(bound)).toEqual(int(1));
    expect(bound.gasUsed).toBe(evaluated(lets(1024, control(10))).gasUsed);
  });

  it("a let pays for the length of its names", () => {
    const prefix = "n".repeat(100_000);
    const two = (p: string): string => `{"let": [[["${p}a", 1], ["${p}b", 2]], 3]}`;
    const gap = evaluated(two(prefix)).gasUsed - evaluated(two("")).gasUsed;
    expect(gap).toBeGreaterThanOrEqual(S.element * 2 * Math.floor((prefix.length + 1) / 32));
  });

  it("set, unset and merge update a large map in place", () => {
    // a host map of 100,000 entries updated 2,000 times: each update is O(log n) and shares the rest; rebuilding the
    // map per update would copy 200 million entries
    const m = obj(Array.from({ length: 100_000 }, (_, i) => [`k${i.toString()}`, int(i)] as const));
    const data = obj([["xs", arr(repeat(int(1), 2000))], ["m", m]]);
    const set = evaluated('{"length": {"reduce": [{"var": "xs"}, {"set": [{"var": "$accumulator"}, {"cat": ["n", {"var": "$index"}]}, 1]}, {"var": "m"}]}}', data);
    expect(valueOf(set)).toEqual(int(102_000));
    const unset = evaluated('{"length": {"reduce": [{"var": "xs"}, {"unset": [{"var": "$accumulator"}, {"cat": ["k", {"var": "$index"}]}]}, {"var": "m"}]}}', data);
    expect(valueOf(unset)).toEqual(int(98_000));
    const merged = evaluated('{"length": {"merge": [{"var": "m"}, {"object": {"k1": 2, "new": 3}}]}}', data);
    expect(valueOf(merged)).toEqual(int(100_001));
  });

  it("get, has, set and unset pay for long keys", () => {
    const long = "k".repeat(1 << 20);
    const build = '{"reduce": [{"var": "xs"}, {"set": [{"var": "$accumulator"}, {"var": "k"}, {"var": "$index"}]}, {"object": {}}]}';
    const lookup = '{"count": [{"var": "xs"}, {"get": [{"var": "m"}, {"var": "k"}]}]}';
    const data = (k: string): V => obj([["xs", arr(repeat(int(1), 50))], ["k", t(k)], ["m", obj([[k, int(1)]])]]);
    expect(evaluated(build, data(long)).result.ok).toBe(true);
    expect(valueOf(evaluated(lookup, data(long)))).toEqual(int(50));
    // every search pays per SearchBlock (128 units) of its key at each of its levels: 2 for a map of one entry
    const perBlock = S.costs.get.search?.perBlock ?? 0;
    expect(perBlock).toBeGreaterThan(0);
    const gap = evaluated(lookup, data(long)).gasUsed - evaluated(lookup, data("k")).gasUsed;
    expect(gap).toBe(50 * perBlock * ((1 << 20) / 128) * 2);
  });

  it("programs are bounded in size before compilation", () => {
    const isLimit = (text: string): boolean => {
      const r = parse(text);
      return !r.ok && r.error.kind === "Limit";
    };
    const nulls = (n: number): string => `[${repeat("null", n).join(",")}]`;
    expect(isLimit(nulls(1 << 18)), "one past the bound").toBe(true);
    expect(parse(nulls((1 << 18) / 4)).ok, "within the bound").toBe(true);
    const x = "x".repeat((1 << 18) + 1);
    expect(isLimit(`{"var": "${x}"}`), "a path segment counts its length").toBe(true);
    expect(isLimit(`{"var": "$${x}"}`), "a binding name counts its length").toBe(true);
    expect(isLimit(`{"var": "${repeat("y".repeat(1000), 300).join(".")}"}`), "a long path is bounded").toBe(true);
  });

  it("deep programs and data run on the explicit stack", () => {
    // 127 nested operations: each takes two canonical levels
    const p = Array.from({ length: 127 }).reduce<string>((inner) => `{"+": [${inner}, 1]}`, "1");
    expect(valueOf(evaluated(p))).toEqual(int(128));
    const deeper = parse(`{"+": [${p}, 1]}`);
    expect(deeper.ok ? "parsed" : deeper.error.kind, "128 nested operations exceed the canonical depth").toBe("Limit");
    // data 255 arrays deep, read whole and compared
    const d = Array.from({ length: 255 }).reduce<string>((inner) => `[${inner}]`, "1");
    expect(valueOf(evaluated('{"==": [{"var": "d"}, {"var": "d"}]}', json(`{"d": ${d}}`)))).toEqual(json("true"));
  });

  it("ambiguous paths warn once and never change gas", () => {
    const data = json('{"a": 1, "xs": [{"a": 2}]}');
    const plain = evaluated('{"map": [{"var": "xs"}, {"var": "a"}]}', data);
    expect(Value.equals(valueOf(plain), json("[2]"))).toBe(true);
    expect(plain.warnings).toHaveLength(1);
    expect(evaluated('{"map": [{"var": "xs"}, {"var": "$current.a"}]}', data).warnings).toEqual([]);
  });

  it("host bindings are shadowed by let and callbacks", () => {
    const env = expectOk(MapValue.of([["ordinal", int(5)]]), "env");
    const o = evalLimit('{"let": [[["x", {"var": "$ordinal"}]], {"map": [[10], {"+": [{"var": "$x"}, {"var": "$current"}]}]}]}', Value.null, DEFAULT_GAS_LIMIT, env);
    expect(Value.equals(valueOf(o), json("[15]"))).toBe(true);
    expect(kind(evaluated('{"var": "$nope"}'))).toBe("Malformed");
  });

  it("lower and upper change only ASCII letters", () => {
    const data = obj([["s", t("AzΣσİßé́é\u{10D50}\u{1D400}[`@{")]]);
    expect(valueOf(evaluated('{"lower": {"var": "s"}}', data))).toEqual(t("azΣσİßé́é\u{10D50}\u{1D400}[`@{"));
    expect(valueOf(evaluated('{"upper": {"var": "s"}}', data))).toEqual(t("AZΣσİßé́É\u{10D50}\u{1D400}[`@{"));
  });

  it("trim removes exactly the White_Space code points", () => {
    // U+FEFF is not White_Space (JavaScript's trim removes it); U+0085 is (JavaScript's trim keeps it)
    const data = obj([["s", t("\u0085　 a﻿  \t")]]);
    expect(valueOf(evaluated('{"trim": {"var": "s"}}', data))).toEqual(t("a﻿"));
  });

  it("charges are computed in constant time per argument and only as far as payable", () => {
    const big = t("k".repeat(1 << 20));
    const data = obj([["p", arr(repeat(big, 1000))], ["m", obj([["k", int(1)]])], ["k", big]]);
    expect(kind(evalLimit('{"var": {"var": "p"}}', data, 20))).toBe("OutOfGas");
    // 100 of them at a limit of 2^28: each segment is a 1 MiB key, priced by its blocks, 2^15 + 1 counts; and the two
    // reads search the data, the second for a key of 2^13 blocks
    const paid = evalLimit('{"var": {"var": "p"}}', obj([["p", arr(repeat(t("k".repeat(1 << 20)), 100))]]), 2 ** 28);
    expect(valueOf(paid)).toEqual(Value.null);
    expect(paid.gasUsed).toBe(2 * 70 + 69 + 17 * 2 + (17 + 2 ** 13) * 2 + 100 * 69 * (2 ** 15 + 1));
    for (const p of ['{"get": [{"var": "m"}, {"var": "k"}]}', '{"has": [{"var": "m"}, {"var": "k"}]}', '{"set": [{"var": "m"}, {"var": "k"}, 1]}', '{"unset": [{"var": "m"}, {"var": "k"}]}']) {
      expect(kind(evalLimit(p, data, 100)), p).toBe("OutOfGas");
    }
  });

  it("object literals with long common-prefix keys build without comparing them", () => {
    const prefix = "k".repeat(130_000);
    const o = evaluated(`{"map": [{"var": "xs"}, {"object": {"${prefix}a": 1, "${prefix}b": 2}}]}`, obj([["xs", arr(repeat(int(1), 60))]]));
    const maps = valueOf(o);
    expect(maps.kind === "array" ? maps.length : 0).toBe(60);
  });

  it("a starved charge copies nothing it has not paid for", () => {
    expect(kind(evalLimit('{"var": {"var": "p"}}', obj([["p", t("a".repeat(64 << 20))]]), 20))).toBe("OutOfGas");
    expect(kind(evalLimit('{"+": {"var": "xs"}}', obj([["xs", arr(repeat(int(1), 1_000_000))]]), 200))).toBe("OutOfGas");
    // the widest integers a value holds, far past the number bound: their bit lengths are cached
    const huge = int((1n << 33219n) - 1n);
    expect(kind(evaluated('{"abs": {"var": "n"}}', obj([["n", huge]])))).toBe("Limit");
    const negative = int(-(1n << 33219n));
    for (const p of ['{"abs": {"var": "n"}}', '{"pow": [{"var": "n"}, 2]}', '{"round": {"var": "n"}}']) expect(kind(evaluated(p, obj([["n", negative]]))), p).toBe("Limit");
  });

  it("a map to a large value shares it and stops at the weight bound", () => {
    const data = obj([["xs", arr(repeat(int(1), 10_000))], ["big", t("b".repeat(1 << 20))]]);
    const o = evaluated('{"map": [{"var": "xs"}, {"var": "big"}]}', data);
    expect(kind(o)).toBe("Limit");
    expect(o.gasUsed).toBeLessThan(2_000_000);
    const kept = evaluated('{"length": {"filter": [{"var": "xs"}, true]}}', obj([["xs", arr(repeat(t("b".repeat(1 << 20)), 15))]]));
    expect(valueOf(kept)).toEqual(int(15));
  });

  /** `[x, x]` nested `k` deep: `2^k` leaves in `k` allocations. */
  const doubling = (k: number): V => Array.from({ length: k }).reduce<V>((x) => arr([x, x]), t("leaf"));

  it("doubling data is charged by its logical weight before any walk", () => {
    for (const k of [40, 200]) {
      const d = doubling(k);
      expect(d.weight > 1n << 40n).toBe(true);
      const data = obj([["d", d], ["e", doubling(k)]]);
      for (const p of [
        '{"==": [{"var": "d"}, {"var": "e"}]}',
        '{"in": [1, {"var": "d"}]}',
        '{"unique": {"var": "d"}}',
        '{"intersect": [{"var": "d"}, {"var": "e"}]}',
        '{"flatten": {"var": "d"}}',
        '{"sha256": {"var": "d"}}',
        '{"cat": [{"var": "d"}, {"var": "e"}]}',
        '{"merge": [{"var": "d"}]}',
        '{"sigma_verify": [{"var": "d"}, "0x00", "0x00"]}',
      ]) {
        const o = evaluated(p, data);
        expect(kind(o), `k = ${k.toString()}: ${p}`).toBe("OutOfGas");
        expect(o.gasUsed).toBe(DEFAULT_GAS_LIMIT);
      }
      expect(kind(evaluated('[{"var": "d"}]', data)), "building a value from it is bounded at once").toBe("Limit");
      expect(valueOf(evaluated('{"var": "d"}', data))).toBe(d);
      expect(valueOf(evaluated('{"typeof": {"var": "d"}}', data))).toEqual(t("array"));
    }
  });

  it("a rational with no decimal form is named by its size, never its digits", () => {
    const third = expectOk(Value.number(10n ** 1000n + 1n, 3n), "a third");
    for (const p of ['{"cat": {"var": "xs"}}', '{"join": [{"var": "xs"}, ""]}']) {
      const o = evaluated(p, obj([["xs", arr([third])]]));
      const e = o.result.ok ? expect.unreachable("no decimal form") : o.result.error;
      expect(JSON.stringify(e)).not.toContain("0000000000");
      expect(messageOf(e)).toContain("a rational of 3322/2 bits");
      expect(toWire(e)).toStrictEqual({ kind: "Arithmetic", op: siteOf(e), reason: { kind: "NonTerminatingDecimal", negative: false, numeratorBits: 3322, denominatorBits: 2 } });
    }
  });

  it("a long ambiguous path warns with a preview", () => {
    const k = "x".repeat(4096);
    const o = evaluated(`{"map": [{"var": "items"}, {"var": "${k}"}]}`, obj([[k, int(1)], ["items", arr([obj([[k, int(2)]])])]]));
    expect(o.warnings).toHaveLength(1);
    expect(o.warnings[0]?.path.toString()).toBe(Preview.of(k).toString());
  });

  it("a refusal previews a huge name or path, never echoes it", () => {
    const huge = "q".repeat(1 << 20);
    for (const program of [`{"${huge}": 1}`, `{"var": "${huge}..x"}`, `{"var": "$.${huge}"}`, `{"let": [[["${huge}.x", 1]], 1]}`]) {
      const r = parse(program);
      expect(r.ok).toBe(false);
      expect(JSON.stringify(r.ok ? null : r.error).length).toBeLessThanOrEqual(2048);
    }
  });
});
