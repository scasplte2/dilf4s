/** A JSON document kept as written: its nulls, its one-key objects and the exact text of its numbers. */
import { json, type CanonicalError, type Result } from "@kd5ujc/dilf4s-core";

/** A JSON value. A number is held by the engine as its source text (`JSON.rawJSON`), so none is rounded. */
export type Json = null | boolean | string | RawNumber | readonly Json[] | JsonObject;

export interface JsonObject {
  readonly [key: string]: Json;
}

declare const RAW: unique symbol;
export interface RawNumber {
  readonly [RAW]: true;
}

/** `JSON.rawJSON` and the reviver's source text (Node 22), which TypeScript's ES2022 library does not declare. */
interface ExactJson {
  readonly rawJSON: (text: string) => RawNumber;
  readonly isRawJSON: (value: unknown) => value is RawNumber;
  readonly parse: (text: string, reviver: (key: string, value: Json | number, context: { readonly source: string }) => Json) => Json;
}
const exact = JSON as unknown as ExactJson;

export type Step = string | number;

/** A value in a document, with the keys and indexes that lead to it. */
export interface Node {
  readonly json: Json;
  readonly location: readonly Step[];
}

export const isNumber = (value: Json): value is RawNumber => exact.isRawJSON(value);
export const isArray = (value: Json): value is readonly Json[] => Array.isArray(value);
export const isObject = (value: Json): value is JsonObject => typeof value === "object" && value !== null && !isArray(value) && !isNumber(value);

/** The document `text` holds, as the JLVM's own JSON parser accepts it: no repeated key, at most 256 levels. */
export function readDocument(text: string): Result<Node, CanonicalError> {
  const checked = json.parse(text);
  if (!checked.ok) return checked;
  // text the strict parser accepted is JSON, so the engine's parser does not throw
  const value = exact.parse(text, (_, v, { source }) => (typeof v === "number" ? exact.rawJSON(source) : v));
  return { ok: true, value: { json: value, location: [] } };
}

export const items = (node: Node): readonly Node[] => (isArray(node.json) ? node.json.map((json, i) => ({ json, location: [...node.location, i] })) : []);

export const members = (node: Node): readonly (readonly [string, Node])[] =>
  isObject(node.json) ? Object.entries(node.json).map(([key, json]) => [key, { json, location: [...node.location, key] }] as const) : [];
