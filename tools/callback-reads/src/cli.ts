/** The command: its arguments, the files it reviews and its exit code, with the file system passed in. */
import { parseArgs } from "node:util";

import { decodeUtf8, type Result } from "@kd5ujc/dilf4s-core";

import { readDocument } from "./document.ts";
import { absentText, fileRefusalText, reviewText, type FileRefusal } from "./report.ts";
import { review, type Review } from "./review.ts";

export const USAGE = `Lists the reads of JLVM programs that an older version may have given another value, for a person to review
(docs/guides/jlvm.md, "Bringing over older programs").

usage: node --experimental-strip-types tools/callback-reads/src/main.ts [--member NAME]... FILE...

  --member NAME  review only the values of members named NAME, such as guard, each a program; may be repeated;
                 a name that no file has is refused

exit code: 0, nothing to review; 1, reads to review; 2, something was refused, with or without reads to review
`;

/** The exit codes: of a run's files, the highest is the run's. */
export const EXIT = { nothing: 0, reads: 1, refused: 2 } as const;
export type Exit = (typeof EXIT)[keyof typeof EXIT];

export type ReadFile = (path: string) => Promise<Result<Uint8Array, unknown>>;

export async function reviewFile(path: string, names: readonly string[], readFile: ReadFile): Promise<Result<Review, FileRefusal>> {
  const bytes = await readFile(path);
  if (!bytes.ok) return { ok: false, error: { kind: "Unreadable", cause: bytes.error } };
  const text = decodeUtf8(bytes.value);
  if (text === undefined) return { ok: false, error: { kind: "NotUtf8" } };
  const document = readDocument(text);
  return document.ok ? review(document.value, names) : { ok: false, error: { kind: "NotJson", cause: document.error } };
}

export function exitOf(reviewed: Result<Review, FileRefusal>): Exit {
  if (!reviewed.ok || reviewed.value.refusals.length > 0) return EXIT.refused;
  return reviewed.value.sites.length > 0 ? EXIT.reads : EXIT.nothing;
}

interface Asked {
  readonly names: readonly string[];
  readonly files: readonly string[];
}

/** What the arguments ask for, or nothing when they are not the command's. */
function asked(args: readonly string[]): Asked | undefined {
  const { tokens } = parseArgs({ args: [...args], options: { member: { type: "string", multiple: true } }, strict: false, allowPositionals: true, tokens: true });
  const names: string[] = [];
  const files: string[] = [];
  for (const token of tokens) {
    if (token.kind === "positional") files.push(token.value);
    else if (token.kind === "option") {
      if (token.name !== "member" || token.value === undefined) return undefined;
      names.push(token.value);
    }
  }
  return files.length === 0 ? undefined : { names, files };
}

/** Reviews the files `args` names, writing each one's report as it is made. */
export async function run(args: readonly string[], readFile: ReadFile, write: (text: string) => void): Promise<Exit> {
  const request = asked(args);
  if (request === undefined) {
    write(USAGE);
    return EXIT.refused;
  }
  let exit: Exit = EXIT.nothing;
  // the names no reviewed file has had yet; none is known absent before a file is reviewed
  let absent: readonly string[] | undefined;
  for (const file of request.files) {
    const reviewed = await reviewFile(file, request.names, readFile);
    write(reviewed.ok ? reviewText(file, reviewed.value) : fileRefusalText(file, reviewed.error));
    if (reviewed.ok) absent = (absent ?? request.names).filter((name) => reviewed.value.absent.includes(name));
    const own = exitOf(reviewed);
    if (own > exit) exit = own;
  }
  const [name, ...others] = absent ?? [];
  if (name === undefined) return exit;
  write(absentText({ kind: "NoSuchMember", names: [name, ...others] }));
  return EXIT.refused;
}
