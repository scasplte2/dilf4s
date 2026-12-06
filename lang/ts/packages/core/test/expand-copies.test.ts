/**
 * expandMessageXmd checks every argument in O(1), from internal lengths, before it reads either array: the byte
 * boundary's two readers (`ownCopy` for the DST, `onePassView` for the message) record each argument they are given, so
 * a test counts the reads of one caller buffer exactly.
 */
import { describe, expect, it, vi } from "vitest";

import { expandMessageXmd } from "../src/index.js";

const { taken } = vi.hoisted(() => ({ taken: [] as unknown[] }));

vi.mock(import("../src/bytes.js"), async (original) => {
  const m = await original();
  return {
    ...m,
    ownCopy: (x: unknown, max: number) => {
      taken.push(x);
      return m.ownCopy(x, max);
    },
    onePassView: (x: unknown, max: number) => {
      taken.push(x);
      return m.onePassView(x, max);
    },
  };
});

/** How many times each of `of` was given to the byte boundary during `f`, and `f`'s result. */
function readsOf<T>(of: readonly Uint8Array[], f: () => T): { readonly result: T; readonly reads: readonly number[] } {
  taken.length = 0;
  const result = f();
  const seen = taken.splice(0);
  return { result, reads: of.map((b) => seen.filter((x) => x === b).length) };
}

describe("expandMessageXmd reads neither array before every check has passed", () => {
  const expansion = (refusal: string): unknown => ({ ok: false, error: { kind: "InvalidExpansion", refusal, algorithm: "SHA-256", limit: 8160 } });

  it("a length of another type or out of range, or an empty DST: neither the DST nor the message read", () => {
    const [message, dst] = [Uint8Array.of(1, 2, 3), Uint8Array.of(4, 5)];
    for (const [name, run, refusal] of [
      ["a length that is not a number", () => expandMessageXmd("SHA-256", message, dst, "32" as never), { ok: false, error: { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "number", position: 3 } } }],
      ["a length of 0", () => expandMessageXmd("SHA-256", message, dst, 0), expansion("outputLength")],
      ["a length past the limit", () => expandMessageXmd("SHA-256", message, dst, 8161), expansion("outputLength")],
    ] as const) {
      const { result, reads } = readsOf([message, dst], run);
      expect(result, `${name}: refused`).toStrictEqual(refusal);
      expect(reads, `${name}: neither read`).toEqual([0, 0]);
    }
    const empty = new Uint8Array(0);
    const { result, reads } = readsOf([message, empty], () => expandMessageXmd("SHA-256", message, empty, 32));
    expect(result, "an empty DST: refused").toStrictEqual(expansion("emptyDst"));
    expect(reads, "an empty DST: neither read").toEqual([0, 0]);
  });

  it("every check passed: each read once", () => {
    const [message, dst] = [Uint8Array.of(1, 2, 3), Uint8Array.of(4, 5)];
    const { result, reads } = readsOf([message, dst], () => expandMessageXmd("SHA-256", message, dst, 32));
    expect(result.ok, "expanded").toBe(true);
    expect(reads, "each read once").toEqual([1, 1]);
  });
});
