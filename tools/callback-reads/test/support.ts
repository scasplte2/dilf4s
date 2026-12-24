import { fileURLToPath } from "node:url";

import type { Result } from "@kd5ujc/dilf4s-core";
import { parse } from "@kd5ujc/dilf4s-jlvm";

import { readDocument } from "../src/document.ts";
import type { Read } from "../src/reads.ts";
import { review, type Review } from "../src/review.ts";
import { treeOf, treeReads, type Occurrence } from "../src/tree.ts";

export const repository = fileURLToPath(new URL("../../../", import.meta.url));

export function expectOk<T, E>(r: Result<T, E>, what: string): T {
  if (!r.ok) throw new Error(`${what} is refused`, { cause: r.error });
  return r.value;
}

export const reviewed = (text: string, ...names: readonly string[]): Review => expectOk(review(expectOk(readDocument(text), text), names), text);

export const path = (written: string): Read => ({ kind: "Path", path: written });
export const computed: Read = { kind: "ComputedPath" };

const text = (o: Occurrence): string => JSON.stringify(o);
const sorted = (found: readonly Occurrence[]): readonly Occurrence[] => [...found].sort((a, b) => (text(a) < text(b) ? -1 : text(a) > text(b) ? 1 : 0));

/** The reads listed for a program the JLVM parses, and those of the parser's tree, each in one order. */
export function bothReads(program: string): { readonly walk: readonly Occurrence[]; readonly tree: readonly Occurrence[] } {
  const walk = reviewed(program).sites.map(({ read, around }) => ({ read, around: around.map((s) => s.op) }));
  return { walk: sorted(walk), tree: sorted(treeReads(expectOk(treeOf(expectOk(parse(program), program)), program))) };
}
