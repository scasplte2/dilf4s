import { describe, expect, it } from "vitest";

import * as core from "@kd5ujc/dilf4s-core";
import * as coreInternal from "@kd5ujc/dilf4s-core/internal";

import * as coreSource from "../src/index.js";
import * as coreInternalSource from "../src/internal.js";

// a package imported by name is the module this checkout's sources give, never one reached through another checkout's
// node_modules (as a git worktree nested in that checkout would reach without its own install; vitest.config.ts)
describe("@kd5ujc/dilf4s-core resolves to this checkout's sources", () => {
  it.each([
    ["@kd5ujc/dilf4s-core", core, coreSource],
    ["@kd5ujc/dilf4s-core/internal", coreInternal, coreInternalSource],
  ] as const)("%s", (_, byName, bySource) => {
    expect(byName).toBe(bySource);
  });
});
