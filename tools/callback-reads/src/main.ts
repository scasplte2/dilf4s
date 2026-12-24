import { readFile } from "node:fs/promises";

import { run, type ReadFile } from "./cli.ts";

const read: ReadFile = (path) =>
  readFile(path).then(
    (value) => ({ ok: true, value }),
    (error: unknown) => ({ ok: false, error }),
  );

process.exitCode = await run(process.argv.slice(2), read, (text) => process.stdout.write(text));
