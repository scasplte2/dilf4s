/**
 * The byte boundary's two readers (`ownCopy`, a snapshot, and `onePassView`, a view read once) record each argument
 * they are given, so a test counts the reads of one caller buffer exactly: expandMessageXmd checks every argument in
 * O(1), from internal lengths, before it reads either array, and an update made on a stream while another runs takes
 * one snapshot of its data.
 */
import { sha256 } from "@noble/hashes/sha2.js";
import { describe, expect, it, vi } from "vitest";

import { expandMessageXmd, startHash } from "../src/index.js";

const { taken, viewed } = vi.hoisted(() => ({ taken: [] as unknown[], viewed: [] as unknown[] }));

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
      viewed.push(x);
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

describe("an update made on a stream while one of its updates runs", () => {
  it("takes one snapshot of its data, never a view and then a copy of it", () => {
    // as a caller can: noble's SHA-256 prototype given an update that makes another on the stream, once
    const proto = Object.getPrototypeOf(sha256.create()) as { update: (x: Uint8Array) => unknown };
    const original = proto.update;
    const s = startHash("SHA-256");
    if (!s.ok) throw new Error("a hash", { cause: s.error });
    const shared = new Uint8Array(new SharedArrayBuffer(3));
    shared.set([1, 2, 3]);
    const made: unknown[] = [];
    let once = true;
    Object.defineProperty(proto, "update", {
      configurable: true,
      writable: true,
      value: function (this: unknown, x: Uint8Array): unknown {
        const r: unknown = Reflect.apply(original, this, [x]);
        if (once) {
          once = false;
          made.push(s.value.update(shared));
        }
        return r;
      },
    });
    taken.length = 0;
    viewed.length = 0;
    const outer = s.value.update(Uint8Array.of(9));
    Reflect.deleteProperty(proto, "update");
    expect(Object.getPrototypeOf(sha256.create()) === proto && sha256.create().update === original, "noble's update restored").toBe(true);
    expect(outer, "the update: absorbed").toStrictEqual({ ok: true, value: s.value });
    expect(made, "the update made meanwhile: absorbed").toStrictEqual([{ ok: true, value: s.value }]);
    expect(taken.filter((x) => x === shared).length, "its shared memory read once").toBe(1);
    expect(viewed.filter((x) => x === shared).length, "through a snapshot, never a view").toBe(0);
    expect(s.value.digest(), "both, in order").toEqual(sha256(Uint8Array.of(9, 1, 2, 3)));
  });
});
