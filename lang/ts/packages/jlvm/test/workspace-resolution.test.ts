import { describe, expect, it } from "vitest";

import * as jlvm from "@kd5ujc/dilf4s-jlvm";

import * as jlvmSource from "../src/index.js";

// a package imported by name is the module this checkout's sources give, never one reached through another checkout's
// node_modules (as a git worktree nested in that checkout would reach without its own install; vitest.config.ts)
describe("@kd5ujc/dilf4s-jlvm resolves to this checkout's sources", () => {
  it.each([
    ["@kd5ujc/dilf4s-jlvm", jlvm, jlvmSource],
  ] as const)("%s", (_, byName, bySource) => {
    expect(byName).toBe(bySource);
  });
});
