/**
 * Lists every read an older version could have given another value (`reads.ts`), with its place, for a person to review:
 * whether it means the data or was written for the element, a program's text does not say.
 *
 * The parser gives a program no positions and refuses one whole, so this walks the JSON the program is written in and
 * asks the JLVM what each name is and what it refuses. Where the JLVM parses a program, its tree decides: a walk that
 * found other reads than the tree holds is a {@link Disagreement}, a refusal, and never a shorter report.
 */
import type { DecodeFailure, Result, TypeMismatch } from "@kd5ujc/dilf4s-core";
import { compareCodePoints } from "@kd5ujc/dilf4s-core/internal";
import { compile, isForm, opNamed, parse, type JlvmError, type JlvmOp } from "@kd5ujc/dilf4s-jlvm";

import { isArray, isNumber, isObject, items, members, type Json, type Node, type RawNumber, type Step } from "./document.ts";
import { callbackNames, hasCallback, listed, NOTHING, writtenRead, type Around, type CallbackOp, type LookupOp, type Read, type ScopeOp } from "./reads.ts";
import { treeOf, treeReads, type Occurrence } from "./tree.ts";

/** A callback's body, or what a `let`'s names reach. */
export interface Scope {
  readonly op: ScopeOp;
  readonly location: readonly Step[];
}

/** A read, with the scopes around it, the innermost last. */
export interface Site {
  readonly location: readonly Step[];
  readonly read: Read;
  /** A numeric path as the text writes it, where that is not the key it reads. */
  readonly written?: string;
  readonly around: readonly Scope[];
}

/** The walk and the parser's tree found different reads: this tool's fault, so its list is not to be trusted. */
export interface Disagreement {
  readonly kind: "Disagreement";
  readonly unlisted: readonly Occurrence[];
  readonly unfounded: readonly Occurrence[];
}

/** A program's canonical form its own codec does not read: a fault of the SDK, never the program's. */
export interface NoTree {
  readonly kind: "NoTree";
  readonly cause: DecodeFailure;
}

export interface Refused {
  readonly location: readonly Step[];
  readonly error: JlvmError | TypeMismatch | Disagreement | NoTree;
}

export interface Review {
  readonly programs: number;
  readonly sites: readonly Site[];
  readonly refusals: readonly Refused[];
  /** The names asked for that no member of the document has. */
  readonly absent: readonly string[];
}

/** No member has a name the caller asked for, so nothing was reviewed. */
export interface NoSuchMember {
  readonly kind: "NoSuchMember";
  readonly names: readonly [string, ...string[]];
}

/** A call as it is written: `{"name": arguments}`, or metakit's `["name", arguments...]`, which the JLVM refuses. */
interface Call {
  readonly name: string;
  readonly args: readonly Node[];
  /** The value of a one-key object, before it is read as arguments. */
  readonly value: Node | undefined;
}

function callOf(node: Node): Call | undefined {
  const [first, second] = members(node);
  if (first !== undefined && second === undefined) {
    const [name, value] = first;
    return { name, value, args: isArray(value.json) ? items(value) : [value] };
  }
  const [head, ...args] = items(node);
  if (typeof head?.json !== "string") return undefined;
  return headsCall(head.json) ? { name: head.json, value: undefined, args } : undefined;
}

/** Whether an array headed by `name` is written as a call: the parser refuses it as one. */
function headsCall(name: string): boolean {
  const read = parsed([name]);
  return !read.ok && read.error.kind === "Malformed" && read.error.reason.kind === "ArrayCall";
}

interface Found {
  readonly node: Node;
  readonly read: Read;
  readonly defaulted?: boolean;
  readonly written?: string;
}

/** An expression a node holds, and the scope it opens for it. */
interface Part {
  readonly node: Node;
  readonly opens?: { readonly op: ScopeOp; readonly names: readonly string[] };
}

/** What a node reads itself, and the expressions it holds. */
interface Shape {
  readonly reads: readonly Found[];
  readonly parts: readonly Part[];
}

const holding = (nodes: readonly Node[]): Shape => ({ reads: [], parts: nodes.map((node) => ({ node })) });
const values = (node: Node): readonly Node[] => (isArray(node.json) ? items(node) : members(node).map(([, value]) => value));

function shapeOf(node: Node): Shape {
  const call = callOf(node);
  if (call === undefined) return holding(values(node));
  const { name, value, args } = call;
  if (value !== undefined) {
    if (name === "literal") return holding([]);
    if (name === "object") return holding(isObject(value.json) ? values(value) : [value]);
  }
  if (name === "var") return variable(node, args);
  const op = opNamed(name);
  // a name that is no operation, `_emit` and the like included, holds an expression
  return op === undefined ? holding(value === undefined ? args : [value]) : operation(op, args);
}

function variable(node: Node, [path, or]: readonly Node[]): Shape {
  if (path === undefined) return holding([]);
  if (typeof path.json === "string" || isNumber(path.json)) {
    const defaulted = or !== undefined && !isNull(or);
    const key = typeof path.json === "string" ? path.json : numericKey(path.json);
    const source = typeof path.json === "string" ? key : JSON.stringify(path.json);
    const read = writtenRead(key, defaulted);
    return { reads: read === undefined ? [] : [{ node, read, defaulted, ...(source === key ? {} : { written: source }) }], parts: [] };
  }
  const parts = isArray(path.json) ? items(path) : isObject(path.json) ? [path] : undefined;
  return parts === undefined ? holding([]) : { reads: [{ node, read: { kind: "ComputedPath" } }], parts: parts.map((part) => ({ node: part })) };
}

/** Whether a default is null, bare or quoted: none, to the JLVM. */
function isNull(node: Node): boolean {
  const call = callOf(node);
  return node.json === null || (call?.name === "literal" && call.value?.json === null);
}

/** The key the JLVM reads for a path written as a number, or the number's text when it refuses the path. */
function numericKey(path: RawNumber): string {
  const program = parsed({ var: path });
  const tree = program.ok ? treeOf(program.value) : undefined;
  return tree?.ok === true && "var" in tree.value ? tree.value.var : JSON.stringify(path);
}

function operation(op: JlvmOp, args: readonly Node[]): Shape {
  if (op === "count") return callback(op, args);
  if (!isForm(op)) return holding(args);
  switch (op) {
    case "map":
    case "filter":
    case "reduce":
    case "all":
    case "some":
    case "none":
    case "find":
      return callback(op, args);
    case "missing":
      return joined(args.map((arg) => keys(op, arg)));
    case "missing_some":
      // metakit takes the keys alone; the JLVM takes the minimum first
      return joined(args.map((arg, i) => (i === 0 && args.length > 1 ? holding([arg]) : keys(op, arg))));
    case "let":
      // any other number of arguments is refused, each of them read as an expression
      return args.length === 2 ? binding(args) : holding(args);
    case "if":
    case "and":
    case "or":
    case "default":
      return holding(args);
  }
}

const joined = (shapes: readonly Shape[]): Shape => ({ reads: shapes.flatMap((s) => s.reads), parts: shapes.flatMap((s) => s.parts) });

const callback = (op: CallbackOp, args: readonly Node[]): Shape => ({ reads: [], parts: args.map((node, i) => (i === 1 && hasCallback(op, args.length) ? { node, opens: { op, names: callbackNames(op) } } : { node })) });

/** A `let`: each binding sees the names before it, and the body all of them. */
function binding([first, ...bodies]: readonly Node[]): Shape {
  const bound = first === undefined ? [] : pairsOf(first);
  const seeing = (node: Node, n: number): Part => (n === 0 ? { node } : { node, opens: { op: "let", names: bound.slice(0, n).flatMap(([name]) => name ?? []) } });
  return { reads: [], parts: [...bound.flatMap(([, nodes], i) => nodes.map((node) => seeing(node, i))), ...bodies.map((body) => seeing(body, bound.length))] };
}

/** A `let`'s bindings, each a name and the expressions written for it, a pair's name included, in the order they are bound. */
function pairsOf(node: Node): readonly (readonly [string | undefined, readonly Node[]])[] {
  if (isArray(node.json)) {
    return items(node).map((pair) => {
      if (!isArray(pair.json)) return [undefined, [pair]] as const;
      const [name] = items(pair);
      return [name === undefined ? undefined : boundName(name), items(pair)] as const;
    });
  }
  const call = callOf(node);
  const map = call?.name === "object" && call.value !== undefined ? call.value : call === undefined || call.name.startsWith("_") ? node : undefined;
  if (map === undefined || !isObject(map.json)) return [[undefined, [node]]];
  return [...members(map)].sort(([a], [b]) => compareCodePoints(a, b)).map(([name, value]) => [name, [value]] as const);
}

/** The name a pair binds, bare or quoted, as the parser reads it; none when it is no text, and the `let` is refused. */
function boundName(node: Node): string | undefined {
  if (typeof node.json !== "string" && callOf(node)?.name !== "literal") return undefined;
  const program = parsed(node.json);
  const tree = program.ok ? treeOf(program.value) : undefined;
  return tree?.ok === true && "lit" in tree.value && tree.value.lit.kind === "text" ? tree.value.lit.value : undefined;
}

/** A lookup's argument: every key it writes, however deep, and every expression among them. */
function keys(op: LookupOp, arg: Node): Shape {
  const call = callOf(arg);
  if (call?.name === "literal" && call.value !== undefined) return { reads: writtenKeys(op, call.value), parts: [] };
  if (call !== undefined || isObject(arg.json)) return { reads: [{ node: arg, read: { kind: "ComputedKeys", op } }], parts: [{ node: arg }] };
  return isArray(arg.json) ? joined(items(arg).map((item) => keys(op, item))) : { reads: writtenKeys(op, arg), parts: [] };
}

/** The keys of a value that is quoted, or is text. */
const writtenKeys = (op: LookupOp, node: Node): readonly Found[] =>
  typeof node.json === "string" ? [{ node, read: { kind: "Key", op, key: node.json } }] : items(node).flatMap((item) => writtenKeys(op, item));

/** The reads listed under `root`: each node's own, then those of the expressions it holds. */
function sitesOf(node: Node, around: Around<Scope> = NOTHING): readonly Site[] {
  const { reads, parts } = shapeOf(node);
  const { scopes, names } = around;
  const ops = scopes.map((s) => s.op);
  const own = reads
    .filter(({ read, defaulted }) => listed(read, defaulted === true, ops, names))
    .map(({ node: { location }, read, written }): Site => ({ location, read, ...(written === undefined ? {} : { written }), around: scopes }));
  const inside = parts.flatMap(({ node: part, opens }) =>
    sitesOf(part, opens === undefined ? around : { scopes: [...scopes, { op: opens.op, location: node.location }], names: [...names, ...opens.names] }),
  );
  return [...own, ...inside];
}

/**
 * `node` with each expression it holds replaced by null: what is left is refused for its own fault alone. An object stays
 * one, a quoted null, as a node may be refused for holding anything else.
 */
function alone(node: Node, held: readonly Node[]): Json {
  if (held.some((part) => part.location.length === node.location.length)) return isObject(node.json) ? { literal: null } : null;
  const inside = (child: Node): Json => {
    const within = held.filter((part) => child.location.every((step, i) => part.location[i] === step));
    return within.length === 0 ? child.json : alone(child, within);
  };
  if (isArray(node.json)) return items(node).map(inside);
  return isObject(node.json) ? Object.fromEntries(members(node).map(([key, child]) => [key, inside(child)])) : node.json;
}

const parsed = (json: Json): ReturnType<typeof parse> => parse(JSON.stringify(json));

/** Each part of `node` the parser refuses for a fault of its own. */
function faults(node: Node): readonly Refused[] {
  const held = shapeOf(node).parts.map((part) => part.node);
  const own = parsed(alone(node, held));
  return [...(own.ok ? [] : [{ location: node.location, error: own.error }]), ...held.flatMap(faults)];
}

/** What is wrong with `node` read whole: the JLVM's refusal, and a walk that did not find the reads its tree holds. */
function whole(node: Node): readonly Refused[] {
  const program = parsed(node.json);
  if (!program.ok) return [{ location: node.location, error: program.error }];
  const tree = treeOf(program.value);
  const fault = tree.ok ? disagreement(sitesOf(node).map(({ read, around }) => ({ read, around: around.map((s) => s.op) })), treeReads(tree.value)) : ({ kind: "NoTree", cause: tree.error } as const);
  const checked = compile(program.value);
  return [...(checked.ok ? [] : [checked.error]), ...(fault === undefined ? [] : [fault])].map((error) => ({ location: node.location, error }));
}

/** How the reads of a walk differ from those of a tree, in number too, whatever their order. */
export function disagreement(walk: readonly Occurrence[], tree: readonly Occurrence[]): Disagreement | undefined {
  // JSON text tells any two occurrences apart, each field written in one order
  const text = ({ read, around }: Occurrence): string => JSON.stringify([Object.entries(read).sort(), around]);
  const without = (from: readonly Occurrence[], taken: readonly Occurrence[]): readonly Occurrence[] => {
    const left = new Map<string, number>();
    for (const o of taken) left.set(text(o), (left.get(text(o)) ?? 0) + 1);
    return from.filter((o) => {
      const n = left.get(text(o)) ?? 0;
      left.set(text(o), n - 1);
      return n <= 0;
    });
  };
  const unlisted = without(tree, walk);
  const unfounded = without(walk, tree);
  return unlisted.length + unfounded.length === 0 ? undefined : { kind: "Disagreement", unlisted, unfounded };
}

/** The faults of a call's parts, or, when they have none, of the whole call. */
function refusalsOf(call: Node): readonly Refused[] {
  const found = faults(call);
  return found.length > 0 ? found : whole(call);
}

/** The faults of a value's outermost calls, or, when they have none, of the whole value: its bounds, and its reads. */
function refusalsUnder(root: Node): readonly Refused[] {
  // most values have none, and one parse of the whole shows it
  const all = whole(root);
  if (all.length === 0) return [];
  const found = callsOf(root).flatMap(refusalsOf);
  return found.length > 0 ? found : all;
}

/** A value's outermost calls. An array, or an object of other than one key, only holds them. */
const callsOf = (node: Node): readonly Node[] => (callOf(node) === undefined ? values(node).flatMap(callsOf) : [node]);

/** Every member named one of `names`, one inside another's value included, so no name hides another's. */
const membersNamed = (node: Node, names: readonly string[]): readonly (readonly [string, Node])[] =>
  isArray(node.json)
    ? items(node).flatMap((item) => membersNamed(item, names))
    : members(node).flatMap(([key, value]) => [...(names.includes(key) ? [[key, value] as const] : []), ...membersNamed(value, names)]);

/**
 * Reviews a document, whose outermost calls are its programs, or, when `names` has any, each value of a member with one
 * of them, which is a program whole.
 */
export function review(document: Node, names: readonly string[]): Result<Review, NoSuchMember> {
  const [name, ...others] = names;
  const named = membersNamed(document, names);
  const roots = name === undefined ? [document] : named.map(([, value]) => value);
  if (name !== undefined && roots.length === 0) return { ok: false, error: { kind: "NoSuchMember", names: [name, ...others] } };
  const programs = name === undefined ? callsOf(document).length : roots.length;
  return { ok: true, value: { programs, sites: roots.flatMap((root) => sitesOf(root)), refusals: roots.flatMap(refusalsUnder), absent: names.filter((n) => !named.some(([key]) => key === n)) } };
}
