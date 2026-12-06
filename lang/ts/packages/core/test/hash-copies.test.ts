/**
 * Data a caller asks to hash reaches the hash function only as private copies, a bounded piece at a time: each byte of
 * the caller's memory is read once, by the copy, however the hash function reads its input (BLAKE2b reads a block's
 * words again in each round of its compression, so in-place input could change mid-compression).
 */
import { blake2b } from "@noble/hashes/blake2.js";
import { sha256, sha512 } from "@noble/hashes/sha2.js";
import { keccak_256, sha3_256, sha3_512 } from "@noble/hashes/sha3.js";
import { describe, expect, it, vi } from "vitest";

import { DomainTag, digest, expandMessageXmd, hashParts, startHash, TaggedHash, taggedHash, type HashAlgorithm, type Hashing } from "../src/index.js";

const { given, hooked, between } = vi.hoisted(() => {
  /** Every input each hash this module makes is given, in order: its memory, and its bytes when it was given. */
  const inputs: { readonly buffer: ArrayBufferLike; readonly bytes: Uint8Array }[] = [];
  /** Caller code a replaced `update` runs after each input, if any: as a caller replacing a method of noble's could. */
  const after: { run: ((x: Uint8Array) => void) | undefined } = { run: undefined };
  interface Updating {
    update(x: Uint8Array): unknown;
    clone(): Updating;
  }
  /** A hash `create` made, or a copy of one, its `update` recording what it is given. */
  const recording = (h: Updating): Updating =>
    Object.assign(Object.create(h) as Updating, {
      update(this: Updating, x: Uint8Array): unknown {
        inputs.push({ buffer: x.buffer, bytes: x.slice() });
        h.update(x);
        after.run?.(x);
        return this;
      },
      clone: (): Updating => recording(h.clone()),
    });
  /** noble's hash `f`, its `create` making recording hashes. */
  const hook = <F extends object>(f: F): F => {
    const create = Reflect.get(f, "create") as (...a: unknown[]) => Updating;
    return Object.assign((...a: unknown[]): unknown => Reflect.apply(f as (...x: unknown[]) => unknown, undefined, a), f, {
      create: (...a: unknown[]) => recording(Reflect.apply(create, f, a)),
    });
  };
  return { given: inputs, hooked: hook, between: after };
});

vi.mock(import("@noble/hashes/blake2.js"), async (original) => {
  const m = await original();
  return { ...m, blake2b: hooked(m.blake2b) };
});
vi.mock(import("@noble/hashes/sha2.js"), async (original) => {
  const m = await original();
  return { ...m, sha256: hooked(m.sha256), sha512: hooked(m.sha512) };
});
vi.mock(import("@noble/hashes/sha3.js"), async (original) => {
  const m = await original();
  return { ...m, sha3_256: hooked(m.sha3_256), sha3_512: hooked(m.sha3_512), keccak_256: hooked(m.keccak_256) };
});

/** Data past two pieces (64 KiB each), no two pieces alike (no period), so the copies are bounded, whole and in order. */
const data = ((): Uint8Array => {
  const out = new Uint8Array((1 << 17) + 1000);
  // xorshift32: no period anywhere near a piece's length
  for (let i = 0, x = 0x9e3779b9; i < out.length; i++) {
    x ^= x << 13;
    x ^= x >>> 17;
    x ^= x << 5;
    out[i] = x >>> 24;
  }
  return out;
})();

/** What the hashes were given during `f`, and the result. */
function during<T>(f: () => T): { readonly result: T; readonly inputs: readonly { readonly buffer: ArrayBufferLike; readonly bytes: Uint8Array }[] } {
  given.length = 0;
  const result = f();
  return { result, inputs: given.splice(0) };
}

/** noble's digest of `data` under `algorithm`, in one call (no `create`, so nothing is recorded). */
const oneShot = (algorithm: HashAlgorithm, data: Uint8Array): Uint8Array => {
  switch (algorithm) {
    case "SHA-256":
      return sha256(data);
    case "SHA-512":
      return sha512(data);
    case "SHA3-256":
      return sha3_256(data);
    case "SHA3-512":
      return sha3_512(data);
    case "Keccak-256":
      return keccak_256(data);
    case "BLAKE2b-256":
      return blake2b(data, { dkLen: 32 });
    case "BLAKE2b-512":
      return blake2b(data, { dkLen: 64 });
  }
};

/** The concatenation of `parts`. */
const joined = (parts: readonly Uint8Array[]): Uint8Array => {
  const out = new Uint8Array(parts.reduce((n, p) => n + p.length, 0));
  let at = 0;
  for (const p of parts) {
    out.set(p, at);
    at += p.length;
  }
  return out;
};

describe("data to hash reaches the hash function only as bounded private copies", () => {
  const algorithms: readonly HashAlgorithm[] = ["SHA-256", "SHA-512", "SHA3-256", "SHA3-512", "Keccak-256", "BLAKE2b-256", "BLAKE2b-512"];

  it("digest, hashParts and a Hashing's update: no input shares the caller's memory, each at most 64 KiB, the data whole and in order", () => {
    for (const algorithm of algorithms) {
      for (const [name, run] of [
        ["digest", () => digest(algorithm, data)],
        ["hashParts", () => hashParts(algorithm, [data])],
        [
          "update",
          () => {
            const s = startHash(algorithm);
            if (!s.ok) throw new Error("a hash", { cause: s.error });
            const u = s.value.update(data);
            if (!u.ok) throw new Error("absorbed", { cause: u.error });
            return u.value.digest();
          },
        ],
      ] as const) {
        const { result, inputs } = during<unknown>(run);
        expect(inputs.filter((x) => x.buffer === data.buffer).length, `${algorithm} ${name}: no input is a view of the caller's memory`).toBe(0);
        expect(
          inputs.map((x) => x.bytes.length),
          `${algorithm} ${name}: the pieces, each at most 64 KiB`,
        ).toEqual([1 << 16, 1 << 16, 1000]);
        expect(new Set(inputs.map((x) => x.buffer)).size, `${algorithm} ${name}: one private piece, reused`).toBe(1);
        const whole = joined(inputs.map((x) => x.bytes));
        expect(whole.length === data.length && whole.every((x, i) => x === data[i]), `${algorithm} ${name}: the data, whole and in order`).toBe(true);
        const got = result instanceof Uint8Array ? result : (result as { readonly ok: boolean; readonly value?: Uint8Array }).value;
        expect(got, `${algorithm} ${name}: the digest of the data, as noble gives it in one call`).toEqual(oneShot(algorithm, data));
      }
    }
  });

  it("expandMessageXmd and a tagged hash: the caller's message is never given in place", () => {
    const expanded = during(() => expandMessageXmd("SHA-256", data, new TextEncoder().encode("QUUX-V01-CS02-with-expander-SHA256-128"), 32));
    expect(expanded.result.ok, "expanded").toBe(true);
    expect(
      expanded.inputs.filter((x) => x.buffer === data.buffer).length,
      "expandMessageXmd: no input is a view of the caller's memory",
    ).toBe(0);
    const tag = DomainTag.of("dilf4s/test/v1");
    if (!tag.ok) throw new Error("a tag", { cause: tag.error });
    const tagged = TaggedHash.of("BLAKE2b-256", tag.value);
    if (!tagged.ok) throw new Error("a tagged hash", { cause: tagged.error });
    const hashed = during(() => tagged.value.hash(data));
    expect(hashed.result.ok, "hashed").toBe(true);
    expect(
      hashed.inputs.filter((x) => x.buffer === data.buffer).length,
      "a tagged hash: no input is a view of the caller's memory",
    ).toBe(0);
  });

  it("data detached between two pieces (by caller code a replaced update runs) is refused exactly, never hashed short", () => {
    const tag = DomainTag.of("dilf4s/test/v1");
    if (!tag.ok) throw new Error("a tag", { cause: tag.error });
    const tagged = TaggedHash.of("SHA-256", tag.value);
    if (!tagged.ok) throw new Error("a tagged hash", { cause: tagged.error });
    const notBytes = (position: number, element?: number): unknown => ({
      ok: false,
      error: { kind: "TypeMismatch", reason: element === undefined ? { kind: "ArgumentType", expected: "bytes", position } : { kind: "ArgumentType", expected: "bytes", position, element } },
    });
    /** `own` detached by the update of its first piece (the only input of 64 KiB): its second is never read. */
    const detachAfterFirstPiece = (own: Uint8Array): void => {
      between.run = (x) => {
        if (x.length !== 1 << 16) return;
        between.run = undefined;
        structuredClone(own.buffer, { transfer: [own.buffer as ArrayBuffer] });
      };
    };
    const cases: readonly (readonly [string, (d: Uint8Array) => unknown, unknown])[] = [
      ["digest", (d) => digest("SHA-256", d), notBytes(1)],
      ["hashParts", (d) => hashParts("SHA-256", [Uint8Array.of(1), d]), notBytes(1, 1)],
      ["expandMessageXmd", (d) => expandMessageXmd("SHA-256", d, Uint8Array.of(1), 32), notBytes(1)],
      ["a tagged hash", (d) => tagged.value.hash(d), notBytes(0)],
      ["taggedHash", (d) => taggedHash("SHA-256", tag.value, d), notBytes(2)],
    ];
    for (const [name, run, refusal] of cases) {
      const own = data.slice();
      detachAfterFirstPiece(own);
      expect(run(own), `${name}: refused`).toStrictEqual(refusal);
      expect(own.length, `${name}: the data was detached`).toBe(0);
    }
    const s = startHash("SHA-256");
    if (!s.ok) throw new Error("a hash", { cause: s.error });
    expect(s.value.update(Uint8Array.of(1, 2, 3)).ok, "absorbed").toBe(true);
    const before = s.value.digest();
    const own = data.slice();
    detachAfterFirstPiece(own);
    expect(s.value.update(own), "a Hashing's update: refused").toStrictEqual(notBytes(0));
    expect(s.value.digest(), "what was absorbed before it, as it was").toEqual(before);
    expect(s.value.digest(), "and as noble gives it").toEqual(sha256(Uint8Array.of(1, 2, 3)));
  });

  it("data detached while a prefix is hashed, before its first piece, is refused exactly, never hashed as empty", () => {
    const tag = DomainTag.of("dilf4s/test/v1");
    if (!tag.ok) throw new Error("a tag", { cause: tag.error });
    const tagged = TaggedHash.of("SHA-256", tag.value);
    if (!tagged.ok) throw new Error("a tagged hash", { cause: tagged.error });
    const notBytes = (position: number): unknown => ({ ok: false, error: { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "bytes", position } } });
    const cases: readonly (readonly [string, (d: Uint8Array) => unknown, unknown])[] = [
      // XMD's first update is its zero block, a tagged hash's the tag's hash (twice): both before the message
      ["expandMessageXmd", (d) => expandMessageXmd("SHA-256", d, Uint8Array.of(1), 32), notBytes(1)],
      ["a tagged hash", (d) => tagged.value.hash(d), notBytes(0)],
      ["taggedHash", (d) => taggedHash("SHA-256", tag.value, d), notBytes(2)],
    ];
    for (const [name, run, refusal] of cases) {
      for (const message of [Uint8Array.of(1, 2, 3), data]) {
        const own = message.slice();
        between.run = () => {
          between.run = undefined;
          structuredClone(own.buffer, { transfer: [own.buffer] });
        };
        const { result, inputs } = during(() => run(own));
        expect(result, `${name}, ${String(message.length)} bytes: refused`).toStrictEqual(refusal);
        expect(own.length, `${name}: the data was detached`).toBe(0);
        expect(inputs.filter((x) => x.bytes.length === Math.min(message.length, 1 << 16)).length, `${name}: none of the message was hashed`).toBe(0);
      }
    }
  });

  it("a piece the hash's caller code detaches is never written to again: a fresh one takes its place, the data whole", () => {
    for (const algorithm of algorithms) {
      between.run = (x) => {
        between.run = undefined;
        structuredClone(x.buffer, { transfer: [x.buffer as ArrayBuffer] });
      };
      const { result, inputs } = during(() => digest(algorithm, data));
      expect(result, `${algorithm}: the digest of the data, as noble gives it in one call`).toStrictEqual({ ok: true, value: oneShot(algorithm, data) });
      expect(
        inputs.map((x) => x.bytes.length),
        `${algorithm}: the pieces`,
      ).toEqual([1 << 16, 1 << 16, 1000]);
      const whole = joined(inputs.map((x) => x.bytes));
      expect(whole.length === data.length && whole.every((x, i) => x === data[i]), `${algorithm}: the data, whole and in order`).toBe(true);
    }
  });
});

describe("a Hashing stream updated by caller code while one of its updates runs", () => {
  const prior = Uint8Array.of(9);
  const inner = Uint8Array.of(7, 7);
  const notBytes = { ok: false, error: { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "bytes", position: 0 } } };
  const stream = (): Hashing => {
    const s = startHash("SHA-256");
    if (!s.ok) throw new Error("a hash", { cause: s.error });
    if (!s.value.update(prior).ok) throw new Error("absorbed");
    return s.value;
  };

  it("absorbs the update made meanwhile right after the one it overlaps: both acknowledged, neither lost or interleaved", () => {
    for (const outer of [Uint8Array.of(1, 2, 3), data]) {
      const s = stream();
      const made: unknown[] = [];
      const own = inner.slice();
      between.run = () => {
        between.run = undefined;
        made.push(s.update(own));
        // its data was copied when it was made
        own.fill(0);
      };
      expect(s.update(outer), `${String(outer.length)} bytes: absorbed`).toStrictEqual({ ok: true, value: s });
      expect(made, `${String(outer.length)} bytes: the update made meanwhile, absorbed`).toStrictEqual([{ ok: true, value: s }]);
      expect(s.digest(), `${String(outer.length)} bytes: both, the one made meanwhile after it`).toEqual(sha256(joined([prior, outer, inner])));
    }
  });

  it("keeps the update made meanwhile when the one it overlaps is refused", () => {
    const s = stream();
    const own = data.slice();
    const made: unknown[] = [];
    between.run = (x) => {
      if (x.length !== 1 << 16) return;
      between.run = undefined;
      made.push(s.update(inner));
      structuredClone(own.buffer, { transfer: [own.buffer] });
    };
    expect(s.update(own), "the detached data: refused").toStrictEqual(notBytes);
    expect(made, "the update made meanwhile, absorbed").toStrictEqual([{ ok: true, value: s }]);
    expect(s.digest(), "what was absorbed before, then the update made meanwhile").toEqual(sha256(joined([prior, inner])));
  });

  it("keeps the update made meanwhile when caller code throws out of the one it overlaps, and takes later updates as before", () => {
    const s = stream();
    const thrown = new Error("the caller's");
    between.run = (x) => {
      if (x.length !== 1 << 16) return;
      between.run = undefined;
      s.update(inner);
      throw thrown;
    };
    expect(() => s.update(data), "the caller's exception propagates").toThrow(thrown);
    expect(s.digest(), "what was absorbed before, then the update made meanwhile").toEqual(sha256(joined([prior, inner])));
    expect(s.update(Uint8Array.of(5)), "a later update").toStrictEqual({ ok: true, value: s });
    expect(s.digest(), "absorbed at once").toEqual(sha256(joined([prior, inner, Uint8Array.of(5)])));
  });

  it("absorbs every update made meanwhile when caller code throws out of absorbing one of them: the last exception thrown surfaces", () => {
    /** The exception `f` throws, itself. */
    const thrownBy = (f: () => unknown): unknown => {
      try {
        f();
      } catch (e) {
        return e;
      }
      return undefined;
    };
    const [a, b] = [Uint8Array.of(0xa1, 0xa1), Uint8Array.of(0xb2)];
    const isA = (x: Uint8Array): boolean => x.length === 2 && x[0] === 0xa1;
    for (const outerThrows of [false, true]) {
      const s = stream();
      const [fromOuter, fromA] = [new Error("the outer update's"), new Error("a's absorption")];
      const made: unknown[] = [];
      let outerSeen = false;
      between.run = (x) => {
        if (!outerSeen && x.length === 1 << 16) {
          outerSeen = true;
          made.push(s.update(a), s.update(b));
          if (outerThrows) throw fromOuter;
          return;
        }
        if (isA(x)) throw fromA;
      };
      const escaped = thrownBy(() => s.update(data));
      between.run = undefined;
      const name = outerThrows ? "the outer update and a's absorption both throw" : "a's absorption throws";
      expect(escaped, `${name}: the last exception thrown surfaces, itself`).toBe(fromA);
      expect(made, `${name}: both updates made meanwhile acknowledged`).toStrictEqual([
        { ok: true, value: s },
        { ok: true, value: s },
      ]);
      // a's one piece reached the hash before its caller code threw; the outer's three-piece copy was dropped when its
      // caller code threw, and kept when it did not
      const expected = outerThrows ? [prior, a, b] : [prior, data, a, b];
      expect(s.digest(), `${name}: b absorbed after a, nothing lost`).toEqual(sha256(joined(expected)));
      expect(s.update(Uint8Array.of(5)), `${name}: a later update`).toStrictEqual({ ok: true, value: s });
      expect(s.digest(), `${name}: absorbed at once`).toEqual(sha256(joined([...expected, Uint8Array.of(5)])));
    }
  });

  it("absorbs updates made while the updates made meanwhile are absorbed, in the order made", () => {
    const s = stream();
    const [second, third] = [Uint8Array.of(2), Uint8Array.of(3)];
    let made = 0;
    between.run = () => {
      made += 1;
      if (made === 1) s.update(second);
      if (made === 2) s.update(third);
      if (made === 2) between.run = undefined;
    };
    expect(s.update(Uint8Array.of(1)), "absorbed").toStrictEqual({ ok: true, value: s });
    expect(s.digest(), "each in the order made").toEqual(sha256(joined([prior, Uint8Array.of(1), second, third])));
  });
});
