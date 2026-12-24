/** Random programs, the same each run: the walk must find what the parser's tree holds, and refuse what the JLVM does. */
import { compile, parse } from "@kd5ujc/dilf4s-jlvm";
import { expect, it } from "vitest";

import { bothReads, reviewed } from "./support.ts";

const SEED = 20261223;
const PROGRAMS = 4000;
const DOCUMENTS = 1000;

/** mulberry32 */
function random(seed: number): (n: number) => number {
  let state = seed;
  return (n) => {
    state = (state + 0x6d2b79f5) | 0;
    let t = Math.imul(state ^ (state >>> 15), 1 | state);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) % n;
  };
}

interface Generator {
  readonly program: () => string;
  /** A document of members named `guard` and `effect`, one often inside another. */
  readonly document: () => string;
}

/** Programs' text, built of every form that reads, holds or quotes, some of them wrongly. */
function generator(seed: number): Generator {
  const below = random(seed);
  const pick = <T>(first: T, ...rest: readonly T[]): T => [first, ...rest][below(rest.length + 1)] ?? first;
  /** One of the texts, the others never made. */
  const one = (first: () => string, ...rest: readonly (() => string)[]): string => pick(first, ...rest)();
  const list = (max: number, make: () => string): string => Array.from({ length: below(max + 1) }, make).join(",");
  const scalar = (): string => pick("null", "true", "0", "1", "2.5", '"a"', '"0xab"', '"0xAB"', '"map x"', '""');
  const path = (): string => pick('"a"', '"b.c"', '""', '"$current"', '"$index.a"', '"$accumulator"', '"$x"', '"$host"', '"a\\n1"', '"0xab"', "0", "-0", "1e1", "10.0", "current", "x").replace(/^(current|x)$/, '"$1"');
  const fallback = (): string => pick("7", "null", '{"literal":null}', '{"literal":[1]}', '"a"');
  const quoted = (): string => pick('{"bad":1}', '["var","a"]', '["k",["l"]]', '{"var":"a"}', "[]", '"k"', "3");
  const name = (): string => (below(12) === 0 ? pick('""', '"$x"', '"x.y"', '"0xab"', "1", '{"bad":0}', '{"var":"a"}', '["map",1]') : pick('"x"', '"y"', '"count"', '"map"', '{"literal":"x"}', '{"literal":"map"}'));

  const variable = (d: number): string => {
    const p = below(3) === 0 ? one(() => `[${list(3, () => expr(d - 1))}]`, () => expr(d - 1), () => '{"literal":"a.b"}') : path();
    return p.startsWith("[") ? `{"var":[${p}${pick("", `,${fallback()}`)}]}` : pick(`{"var":${p}}`, `{"var":[${p}]}`, `{"var":[${p},${fallback()}]}`);
  };
  const keys = (d: number): string => (d <= 0 ? pick('"a"', '"b.c"', '"0xab"', "1") : one(() => '"a"', () => `[${list(3, () => keys(d - 1))}]`, () => `{"literal":${quoted()}}`, () => expr(d - 1)));
  const lookup = (d: number): string => 
    one(
      () => `{"missing":[${list(3, () => keys(d - 1))}]}`,
      () => `{"missing":${keys(d - 1)}}`,
      () => `{"missing_some":[${expr(d - 1)},${keys(d - 1)}]}`,
      () => `{"missing_some":[${keys(d - 1)}]}`,
    );
  const callback = (d: number): string => {
    const op = pick("map", "filter", "reduce", "all", "some", "none", "find", "count");
    // two or three arguments mostly; `count` takes any number, and is a callback with two alone
    const n = below(op === "count" ? 4 : 25) === 0 ? pick(0, 1, 3, 4) : (op === "some" || op === "reduce") && below(2) === 0 ? 3 : 2;
    return `{"${op}":[${Array.from({ length: n }, () => expr(d - 1)).join(",")}]}`;
  };
  const binding = (d: number): string => {
    const x = (): string => expr(d - 1);
    const bindings = one(
      () => `[["x",${x()}],["y",${x()}]]`,
      () => `[[${name()},${x()}]]`,
      () => `[[${name()},${x()}],[${name()},${x()}]]`,
      () => `{"y":${x()},"x":${x()}}`,
      () => `{"object":{"x":${x()}}}`,
      () => "[]",
      () => `{"_z":${x()}}`,
    );
    const arity = below(30);
    return arity === 0 ? `{"let":[${bindings}]}` : arity === 1 ? `{"let":[${bindings},${x()},${x()}]}` : `{"let":[${bindings},${x()}]}`;
  };
  const other = (d: number): string => {
    const x = (): string => expr(d - 1);
    return one(
      () => `{"+":${x()}}`,
      () => `{"cat":[${list(3, x)}]}`,
      () => `{"if":[${x()},${x()},${x()}]}`,
      () => `{"object":{"${pick("a", "var", "map")}":${x()}}}`,
      () => `{"a":${x()},"map":${x()}}`,
      () => `{"_emit":${x()}}`,
      () => `{"literal":${quoted()}}`,
      () => `[${list(3, x)}]`,
      () => `{"!":${x()}}`,
      () => `{"size":[${x()}]}`,
    );
  };
  const wrong = (d: number): string =>
    one(
      () => `{"noop":[${expr(d - 1)}]}`,
      () => `{"wait":${expr(d - 1)}}`,
      () => `["map",${expr(d - 1)},${expr(d - 1)}]`,
      () => '{"var":"a..b"}',
      () => '{"var":["a",[1]]}',
      () => `{"map":[${expr(d - 1)}]}`,
    );
  const expr = (d: number): string => {
    if (d <= 0) return below(2) === 0 ? scalar() : variable(0);
    const kind = below(100);
    if (kind < 3) return wrong(d);
    if (kind < 25) return variable(d);
    if (kind < 45) return lookup(d);
    if (kind < 65) return callback(d);
    if (kind < 78) return binding(d);
    return kind < 95 ? other(d) : scalar();
  };
  const member = (d: number): string => {
    const inner = (): string => member(d - 1);
    const x = (): string => (d <= 0 ? expr(2) : one(() => expr(2), inner, () => `{"literal":${inner()}}`, () => `{"object":${inner()}}`, () => `{"map":[[1],${inner()}]}`, () => `[${inner()}]`));
    return one(() => `{"guard":${x()},"effect":${x()}}`, () => `{"guard":${x()},"a":1}`, () => `{"effect":${x()},"a":1}`, () => `{"effect":${x()}}`);
  };
  return { program: () => expr(5), document: () => `{"first":${member(3)},"guard":${expr(2)},"effect":${member(2)}}` };
}

it(`${PROGRAMS.toString()} generated programs`, { timeout: 120_000 }, () => {
  const { program: next } = generator(SEED);
  const seen = { parsed: 0, accepted: 0, reads: 0 };
  for (let i = 0; i < PROGRAMS; i++) {
    const text = next();
    const program = parse(text);
    const accepted = program.ok && compile(program.value).ok;
    const { refusals } = reviewed(text);
    expect(refusals.length === 0, text).toBe(accepted);
    expect(refusals.filter((r) => r.error.kind === "Disagreement"), text).toEqual([]);
    if (!program.ok) continue;
    const { walk, tree } = bothReads(text);
    expect(walk, text).toEqual(tree);
    seen.parsed += 1;
    seen.accepted += accepted ? 1 : 0;
    seen.reads += walk.length;
  }
  expect(seen).toEqual({ parsed: 3361, accepted: 2848, reads: 3605 });
});

it(`${DOCUMENTS.toString()} generated documents: naming two members finds what naming each does, and no more`, { timeout: 120_000 }, () => {
  const { document } = generator(SEED);
  const seen = { programs: 0, reads: 0, refusals: 0 };
  const texts = (found: readonly object[]): readonly string[] => found.map((f) => JSON.stringify(f)).sort();
  for (let i = 0; i < DOCUMENTS; i++) {
    const text = document();
    const [guard, effect, both] = [reviewed(text, "guard"), reviewed(text, "effect"), reviewed(text, "guard", "effect")];
    expect(both.programs, text).toBe(guard.programs + effect.programs);
    expect(texts(both.sites), text).toEqual(texts([...guard.sites, ...effect.sites]));
    expect(texts(both.refusals), text).toEqual(texts([...guard.refusals, ...effect.refusals]));
    seen.programs += both.programs;
    seen.reads += both.sites.length;
    seen.refusals += both.refusals.length;
  }
  expect(seen).toEqual({ programs: 11233, reads: 6621, refusals: 3417 });
});
