/**
 * Data a caller asks to hash reaches the hash function only as private copies, a bounded piece at a time: each byte of
 * the caller's memory is read once, by the copy, however the hash function reads its input (BLAKE2b reads a block's
 * words again in each round of its compression, so in-place input could change mid-compression).
 */
import { blake2b } from "@noble/hashes/blake2.js";
import { sha256, sha512 } from "@noble/hashes/sha2.js";
import { keccak_256, sha3_256, sha3_512 } from "@noble/hashes/sha3.js";
import { describe, expect, it, vi } from "vitest";

import { DomainTag, digest, expandMessageXmd, hashParts, startHash, TaggedHash, type HashAlgorithm } from "../src/index.js";

const { given, hooked } = vi.hoisted(() => {
  /** Every input each hash this module makes is given, in order: its memory, and its bytes when it was given. */
  const inputs: { readonly buffer: ArrayBufferLike; readonly bytes: Uint8Array }[] = [];
  interface Updating {
    update(x: Uint8Array): unknown;
  }
  /** A hash `create` made, its `update` recording what it is given. */
  const recording = (h: Updating): Updating =>
    Object.assign(Object.create(h) as Updating, {
      update(this: Updating, x: Uint8Array): unknown {
        inputs.push({ buffer: x.buffer, bytes: x.slice() });
        h.update(x);
        return this;
      },
    });
  /** noble's hash `f`, its `create` making recording hashes. */
  const hook = <F extends object>(f: F): F => {
    const create = Reflect.get(f, "create") as (...a: unknown[]) => Updating;
    return Object.assign((...a: unknown[]): unknown => Reflect.apply(f as (...x: unknown[]) => unknown, undefined, a), f, {
      create: (...a: unknown[]) => recording(Reflect.apply(create, f, a)),
    });
  };
  return { given: inputs, hooked: hook };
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

/** Data past two pieces (64 KiB each), so the copies are bounded and in order. */
const data = Uint8Array.from({ length: (1 << 17) + 1000 }, (_, i) => (i * 31 + 7) & 0xff);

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
        expect(Math.max(...inputs.map((x) => x.bytes.length)), `${algorithm} ${name}: each piece at most 64 KiB`).toBe(1 << 16);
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
});
