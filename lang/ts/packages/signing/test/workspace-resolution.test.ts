import { describe, expect, it } from "vitest";

import * as signing from "@kd5ujc/dilf4s-signing";

import * as signingSource from "../src/index.js";

// a package imported by name is the module this checkout's sources give, never one reached through another checkout's
// node_modules (as a git worktree nested in that checkout would reach without its own install; vitest.config.ts)
describe("@kd5ujc/dilf4s-signing resolves to this checkout's sources", () => {
  it.each([
    ["@kd5ujc/dilf4s-signing", signing, signingSource],
  ] as const)("%s", (_, byName, bySource) => {
    expect(byName).toBe(bySource);
  });
});
