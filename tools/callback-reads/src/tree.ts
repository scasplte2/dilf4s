/** The reads of a program the JLVM parsed, from the parser's own tree: what the walk of its JSON must have found. */
import { models, toHex, type DecodeFailure, type Result, type Value } from "@kd5ujc/dilf4s-core";
import { compareCodePoints } from "@kd5ujc/dilf4s-core/internal";
import type { Program } from "@kd5ujc/dilf4s-jlvm";

import { callbackNames, hasCallback, listed, NOTHING, writtenRead, type Around, type LookupOp, type Read, type ScopeOp } from "./reads.ts";

type Expr = models.jlvm.JlvmExpr;
type Apply = models.jlvm.JlvmApply;
type Scoped = Around<ScopeOp>;

const isApply = (e: Expr): e is Apply => "op" in e;

/** A read and the scopes around it, without its place, which the tree does not keep. */
export interface Occurrence {
  readonly read: Read;
  readonly around: readonly ScopeOp[];
}

export function treeOf(program: Program): Result<Expr, DecodeFailure> {
  const decoded = models.jlvm.JlvmProgram.decode(program.canonical());
  return decoded.ok ? { ok: true, value: decoded.value.expr } : decoded;
}

const under = (around: Scoped, op: ScopeOp, names: readonly string[]): Scoped => ({ scopes: [...around.scopes, op], names: [...around.names, ...names] });

const occurs = (read: Read, defaulted: boolean, { scopes, names }: Scoped): readonly Occurrence[] => (listed(read, defaulted, scopes, names) ? [{ read, around: scopes }] : []);

export function treeReads(e: Expr, around: Scoped = NOTHING): readonly Occurrence[] {
  if ("var" in e) {
    const read = writtenRead(e.var, e.default !== undefined);
    return read === undefined ? [] : occurs(read, e.default !== undefined, around);
  }
  if ("path" in e) return [...occurs({ kind: "ComputedPath" }, false, around), ...treeReads(e.path, around)];
  if ("spread" in e) return treeReads(e.arg, around);
  if ("arr" in e) return e.arr.flatMap((x) => treeReads(x, around));
  if ("map" in e) return [...e.map.values()].flatMap((x) => treeReads(x, around));
  return isApply(e) ? applied(e, around) : [];
}

function applied({ op, args }: Apply, around: Scoped): readonly Occurrence[] {
  if (op === "map" || op === "filter" || op === "reduce" || op === "all" || op === "some" || op === "none" || op === "find" || op === "count") {
    return args.flatMap((x, i) => treeReads(x, i === 1 && hasCallback(op, args.length) ? under(around, op, callbackNames(op)) : around));
  }
  if (op === "missing") return args.flatMap((x) => keyReads(op, x, around));
  if (op === "missing_some") return args.flatMap((x, i) => (i === 0 && args.length > 1 ? treeReads(x, around) : keyReads(op, x, around)));
  if (op !== "let" || args.length !== 2) return args.flatMap((x) => treeReads(x, around));
  const [bindings, ...bodies] = args;
  const bound = bindings === undefined ? [] : pairsOf(bindings);
  const seeing = (n: number): Scoped => (n === 0 ? around : under(around, "let", bound.slice(0, n).flatMap(([name]) => name ?? [])));
  return [...bound.flatMap(([, xs], i) => xs.flatMap((x) => treeReads(x, seeing(i)))), ...bodies.flatMap((x) => treeReads(x, seeing(bound.length)))];
}

/** A `let`'s bindings, each a name and the expressions written for it, a pair's name included, in the order they are bound. */
function pairsOf(e: Expr): readonly (readonly [string | undefined, readonly Expr[]])[] {
  if ("map" in e) return [...e.map].sort(([a], [b]) => compareCodePoints(a, b)).map(([name, x]) => [name, [x]] as const);
  if (!("arr" in e)) return [[undefined, [e]]];
  return e.arr.map((pair) => {
    if (!("arr" in pair)) return [undefined, [pair]] as const;
    const [name] = pair.arr;
    return [name !== undefined && "lit" in name && name.lit.kind === "text" ? name.lit.value : undefined, pair.arr] as const;
  });
}

/** The reads of a lookup's argument: every key it writes, however deep, and every expression among them. */
function keyReads(op: LookupOp, e: Expr, around: Scoped): readonly Occurrence[] {
  if ("arr" in e) return e.arr.flatMap((x) => keyReads(op, x, around));
  if ("lit" in e) return writtenKeys(e.lit).flatMap((key) => occurs({ kind: "Key", op, key }, false, around));
  return Object.keys(e).length === 0 ? [] : [...occurs({ kind: "ComputedKeys", op }, false, around), ...treeReads(e, around)];
}

function writtenKeys(v: Value): readonly string[] {
  if (v.kind === "array") return v.items.flatMap(writtenKeys);
  if (v.kind === "text") return [v.value];
  const hex = v.kind === "bytes" ? toHex(v.bytes) : undefined;
  return hex?.ok === true ? [`0x${hex.value}`] : [];
}
