/** The report's text: the only place a read or a refusal becomes text. */
import { describeFailure, describeSchemaReason, type CanonicalError } from "@kd5ujc/dilf4s-core";
import { messageOf } from "@kd5ujc/dilf4s-jlvm";

import type { Step } from "./document.ts";
import type { Read } from "./reads.ts";
import type { NoSuchMember, Refused, Review, Site } from "./review.ts";
import type { Occurrence } from "./tree.ts";

/** Why a file was not reviewed. */
export type FileRefusal =
  | { readonly kind: "Unreadable"; readonly cause: unknown }
  | { readonly kind: "NotUtf8" }
  | { readonly kind: "NotJson"; readonly cause: CanonicalError }
  | NoSuchMember;

const quoted = (text: string): string => JSON.stringify(text);

const IDENTIFIER = /^[A-Za-z_]\w*$/;

function stepText(step: Step): string {
  if (typeof step === "number") return `[${step.toString()}]`;
  return IDENTIFIER.test(step) ? `.${step}` : `[${quoted(step)}]`;
}

const place = (location: readonly Step[]): string => ["$", ...location.map(stepText)].join("");

function readText(read: Read): string {
  switch (read.kind) {
    case "Path":
      return `path ${quoted(read.path)}`;
    case "WholeData":
      return "the whole data";
    case "ComputedPath":
      return "computed path";
    case "Key":
      return `${read.op} key ${quoted(read.key)}`;
    case "ComputedKeys":
      return `${read.op} computed keys`;
    case "HostName":
      return `${quoted(read.path)} with a default, a name only the host can bind`;
  }
}

/** A read, then the scopes around it, the innermost first. */
function siteLine({ location, read, written, around }: Site): string {
  const scopes = [...around].reverse().map((s) => `in ${s.op} at ${place(s.location)}`);
  return `  read     ${place(location)}: ${[readText(read), ...(written === undefined ? [] : [`written ${written}`]), ...scopes].join(", ")}`;
}

const occurrences = (found: readonly Occurrence[]): string => (found.length === 0 ? "none" : found.map(({ read, around }) => [readText(read), ...around].join(" in ")).join("; "));

function refusalText({ error }: Refused): string {
  switch (error.kind) {
    case "TypeMismatch":
      return describeSchemaReason(error.reason);
    case "NoTree":
      return `a fault of the SDK, not the program: its canonical form does not decode: ${describeFailure(error.cause)}`;
    case "Disagreement":
      return `a fault of this tool, not the program: the reads above are not those the JLVM parsed; not listed: ${occurrences(error.unlisted)}; listed wrongly: ${occurrences(error.unfounded)}`;
    case "Malformed":
    case "Type":
    case "Arity":
    case "Arithmetic":
    case "Domain":
    case "Crypto":
    case "Limit":
    case "OutOfGas":
      return `${error.kind}: ${String(messageOf(error))}`;
  }
}

const refusedLine = (refused: Refused): string => `  refused  ${place(refused.location)}: ${refusalText(refused)}`;

export function reviewText(file: string, { programs, sites, refusals }: Review): string {
  const counts = `${file}: programs ${programs.toString()}, reads ${sites.length.toString()}, refusals ${refusals.length.toString()}`;
  return [counts, ...sites.map(siteLine), ...refusals.map(refusedLine), ""].join("\n");
}

function whyText(refusal: FileRefusal): string {
  switch (refusal.kind) {
    case "Unreadable":
      return `cannot be read: ${String(refusal.cause)}`;
    case "NotUtf8":
      return "is not UTF-8";
    case "NotJson":
      return `is not JSON the JLVM reads: ${describeFailure({ path: [], reason: { kind: "Canonical", cause: refusal.cause } })}`;
    case "NoSuchMember":
      return `has no member named ${refusal.names.map(quoted).join(" or ")}`;
  }
}

/** Names that no file reviewed has: one that could not be read may have them. */
export const absentText = ({ names }: NoSuchMember): string => `no reviewed file has a member named ${names.map(quoted).join(" or ")}\n`;

export const fileRefusalText = (file: string, refusal: FileRefusal): string => `${file}: ${whyText(refusal)}\n`;
