import { Preview } from "@kd5ujc/dilf4s-core";
import { describe, expect, it } from "vitest";

import { EXIT, exitOf, reviewFile, run, USAGE, type ReadFile } from "../src/cli.ts";

const missing = new Error("no such file");
const files: ReadonlyMap<string, Uint8Array> = new Map(
  Object.entries({
    clean: '{"map":[{"var":"xs"},{"var":"$current.a"}]}',
    old: '{"map":[{"var":"xs"},{"var":"a"}]}',
    shadow: '{"map":[{"var":"xs"},{"var":"current"}]}',
    guarded: '{"guard":true}',
    both: '{"guard":true,"effect":1}',
    repeated: '{"a":1,"a":2}',
  }).map(([name, text]) => [name, new TextEncoder().encode(text)]),
);
const read: ReadFile = (name) => {
  const bytes = name === "latin1" ? Uint8Array.of(0x22, 0xe9, 0x22) : files.get(name);
  return Promise.resolve(bytes === undefined ? { ok: false, error: missing } : { ok: true, value: bytes });
};

async function ran(...args: readonly string[]): Promise<{ readonly exit: number; readonly text: string }> {
  const out: string[] = [];
  const exit = await run(args, read, (text) => out.push(text));
  return { exit, text: out.join("") };
}

describe("the command", () => {
  it("exits by the worst of its files, and reports each", async () => {
    expect(await ran("clean")).toEqual({ exit: EXIT.nothing, text: "clean: programs 1, reads 0, refusals 0\n" });
    expect(await ran("old", "clean")).toEqual({
      exit: EXIT.reads,
      text: 'old: programs 1, reads 1, refusals 0\n  read     $.map[1]: path "a", in map at $\nclean: programs 1, reads 0, refusals 0\n',
    });
    expect((await ran("shadow", "old")).exit).toBe(EXIT.refused);
    expect((await ran("absent", "old")).exit).toBe(EXIT.refused);
  });

  it("refuses arguments that are not its own", async () => {
    for (const args of [[], ["--member"], ["--membre", "guard", "old"]]) expect(await ran(...args)).toEqual({ exit: EXIT.refused, text: USAGE });
  });

  it("refuses a member's name that no file has, beside one that some file has", async () => {
    expect(await ran("--member", "guard", "--member", "efect", "guarded")).toEqual({
      exit: EXIT.refused,
      text: 'guarded: programs 1, reads 0, refusals 0\nno reviewed file has a member named "efect"\n',
    });
    // a name that only one of the files has
    expect((await ran("--member", "guard", "--member", "effect", "guarded", "both")).exit).toBe(EXIT.nothing);
    const guarded = await reviewFile("guarded", ["guard", "a", "b"], read);
    expect(guarded).toEqual({ ok: true, value: { programs: 1, sites: [], refusals: [], absent: ["a", "b"] } });
    // a file that could not be read may have the name, so it is not said to lack it
    const partly = await ran("--member", "guard", "--member", "effect", "absent", "guarded");
    expect(partly.exit).toBe(EXIT.refused);
    expect(partly.text).toContain('no reviewed file has a member named "effect"\n');
  });

  it("a file that cannot be reviewed is refused with its cause", async () => {
    const unreadable = await reviewFile("absent", [], read);
    expect(unreadable).toEqual({ ok: false, error: { kind: "Unreadable", cause: missing } });
    expect(exitOf(unreadable)).toBe(EXIT.refused);
    expect(await reviewFile("latin1", [], read)).toEqual({ ok: false, error: { kind: "NotUtf8" } });
    expect(await reviewFile("repeated", [], read)).toEqual({ ok: false, error: { kind: "NotJson", cause: { kind: "DuplicateKey", key: Preview.of("a") } } });
    expect(await reviewFile("old", ["guard"], read)).toEqual({ ok: false, error: { kind: "NoSuchMember", names: ["guard"] } });
  });
});
