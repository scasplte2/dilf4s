import { fileURLToPath } from "node:url";

import { defineConfig } from "vitest/config";

const source = (path: string): string => fileURLToPath(new URL(path, import.meta.url));

export default defineConfig({
  // the workspace packages import each other's sources (the "source" export condition), so tests need no build; each
  // resolves to this checkout's sources by name, never through a node_modules link, which in a git worktree nested in
  // another checkout could be the outer checkout's
  resolve: {
    conditions: ["source"],
    alias: [
      { find: /^@kd5ujc\/dilf4s-core\/internal$/, replacement: source("packages/core/src/internal.ts") },
      { find: /^@kd5ujc\/dilf4s-core$/, replacement: source("packages/core/src/index.ts") },
      { find: /^@kd5ujc\/dilf4s-signing$/, replacement: source("packages/signing/src/index.ts") },
      { find: /^@kd5ujc\/dilf4s-proofs$/, replacement: source("packages/proofs/src/index.ts") },
      { find: /^@kd5ujc\/dilf4s-jlvm$/, replacement: source("packages/jlvm/src/index.ts") },
    ],
  },
  ssr: { resolve: { conditions: ["source"] } },
  test: {
    include: ["packages/*/test/**/*.test.ts", "../../tools/mcp/test/**/*.test.ts", "../../tools/callback-reads/test/**/*.test.ts"],
  },
});
