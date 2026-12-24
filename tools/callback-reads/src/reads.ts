/**
 * The reads the tool lists, and which places list them. A read is listed where an older version could have given it
 * another value than the data's: in a callback's body, or in the scope of a `let`, whose names metakit kept in the data.
 */
import type { FormOp } from "@kd5ujc/dilf4s-jlvm";

export type CallbackOp = Extract<FormOp, "map" | "filter" | "reduce" | "all" | "some" | "none" | "find"> | "count";
export type ScopeOp = CallbackOp | "let";
export type LookupOp = Extract<FormOp, "missing" | "missing_some">;

export type Read =
  /** The data at a written path, as the JLVM reads it. */
  | { readonly kind: "Path"; readonly path: string }
  /** The whole data, `{"var": ""}`. */
  | { readonly kind: "WholeData" }
  /** The data at a path the program computes, the exact-segment form included. */
  | { readonly kind: "ComputedPath" }
  | { readonly kind: "Key"; readonly op: LookupOp; readonly key: string }
  | { readonly kind: "ComputedKeys"; readonly op: LookupOp }
  /** A `$` path with a default, of a name the program does not bind: the default, unless the host binds the name. */
  | { readonly kind: "HostName"; readonly path: string };

/** What a written path reads; nothing worth listing for a `$` path with no default, which is refused if unbound. */
export function writtenRead(path: string, defaulted: boolean): Read | undefined {
  if (path === "") return { kind: "WholeData" };
  if (!path.startsWith("$")) return { kind: "Path", path };
  return defaulted ? { kind: "HostName", path } : undefined;
}

/** The scopes and the names around an expression, the innermost scope last. */
export interface Around<S> {
  readonly scopes: readonly S[];
  readonly names: readonly string[];
}

export const NOTHING: Around<never> = { scopes: [], names: [] };

/** Whether `op` with this many arguments has a callback, its second: any other number is refused, or for `count` counts values. */
export const hasCallback = (op: CallbackOp, args: number): boolean => args === 2 || (args === 3 && (op === "some" || op === "reduce"));

/** The names a callback binds in its body. */
export const callbackNames = (op: CallbackOp): readonly string[] => (op === "reduce" ? ["current", "index", "accumulator"] : ["current", "index"]);

/** Whether `read` is listed under the scopes `ops`. */
export function listed(read: Read, defaulted: boolean, ops: readonly ScopeOp[], names: readonly string[]): boolean {
  switch (read.kind) {
    case "Path":
    case "Key":
    case "ComputedKeys":
      // under a `let` alone, a path headed by one of its names is refused, and any other always read the data, as a key did
      return ops.some((op) => op !== "let");
    case "WholeData":
      // metakit gave null data for its default too
      return ops.length > 0 || defaulted;
    case "ComputedPath":
      return ops.length > 0;
    case "HostName":
      return !names.includes(read.path.slice(1).split(".", 1)[0] ?? "");
  }
}
