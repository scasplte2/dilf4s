/**
 * A Hashing stream holds only the updates made meanwhile that it has not yet absorbed: each is released once absorbed,
 * however caller code a replaced method of the hash runs queues more of them or throws. Measured as the process's
 * array-buffer memory after a full collection, against a chain of updates many times the allowance.
 */
import v8 from "node:v8";
import vm from "node:vm";

import { sha256 } from "@noble/hashes/sha2.js";
import { afterEach, describe, expect, it, vi } from "vitest";

import { startHash, type Hashing } from "../src/index.js";

const { hooked, between } = vi.hoisted(() => {
  /** Caller code a replaced `update` runs after each input, if any; nothing it is given is kept. */
  const after: { run: ((x: Uint8Array) => void) | undefined } = { run: undefined };
  interface Updating {
    update(x: Uint8Array): unknown;
    clone(): Updating;
  }
  const calling = (h: Updating): Updating =>
    Object.assign(Object.create(h) as Updating, {
      update(this: Updating, x: Uint8Array): unknown {
        h.update(x);
        after.run?.(x);
        return this;
      },
      clone: (): Updating => calling(h.clone()),
    });
  const hook = <F extends object>(f: F): F => {
    const create = Reflect.get(f, "create") as (...a: unknown[]) => Updating;
    return Object.assign((...a: unknown[]): unknown => Reflect.apply(f as (...x: unknown[]) => unknown, undefined, a), f, {
      create: (...a: unknown[]) => calling(Reflect.apply(create, f, a)),
    });
  };
  return { hooked: hook, between: after };
});

vi.mock(import("@noble/hashes/sha2.js"), async (original) => {
  const m = await original();
  return { ...m, sha256: hooked(m.sha256) };
});

v8.setFlagsFromString("--expose-gc");
const collect = vm.runInNewContext("gc") as () => void;
/**
 * The array-buffer memory the process holds after full collections: V8 frees a buffer's memory after the collection
 * that finds it unreachable (its sweeper may run concurrently), so one more collection finishes that work.
 */
const held = (): number => {
  for (let i = 0; i < 3; i++) collect();
  return process.memoryUsage().arrayBuffers;
};

/** One piece each, 1024 of them: 64 MiB in all, four times the allowance. */
const PIECE = 1 << 16;
const COUNT = 1024;
const ALLOWANCE = 16 * 2 ** 20;
/** Each case hashes 64 MiB in JavaScript and collects in full several times. */
const TIMEOUT = 120_000;
const successor = (): Uint8Array => {
  const b = new Uint8Array(PIECE);
  b[0] = 0xab;
  return b;
};
const isSuccessor = (p: Uint8Array): boolean => p.length === PIECE && p[0] === 0xab;
const left = Uint8Array.of(0xc3, 0xc3, 0xc3);
const x = Uint8Array.of(0x01);

const stream = (): Hashing => {
  const s = startHash("SHA-256");
  if (!s.ok) throw new Error("a hash", { cause: s.error });
  return s.value;
};
const thrownBy = (f: () => unknown): unknown => {
  try {
    f();
  } catch (e) {
    return e;
  }
  return undefined;
};
/** SHA-256 of `head`, then `count` successors, then `tail`, with no caller code run. */
const expected = (head: readonly Uint8Array[], count: number, tail: readonly Uint8Array[] = []): Uint8Array => {
  between.run = undefined;
  const h = sha256.create();
  for (const part of head) h.update(part);
  for (let i = 0; i < count; i++) h.update(successor());
  for (const part of tail) h.update(part);
  return h.digest();
};

describe("a Hashing stream releases each update made meanwhile once it absorbs it", () => {
  // a case that fails leaves no hook, and so no stream or queue it reaches, to count in the next case's memory
  afterEach(() => {
    between.run = undefined;
  });

  it("a later update made meanwhile that keeps throwing holds itself only, not the ones absorbed before it", { timeout: TIMEOUT }, () => {
    const s = stream();
    const base = held();
    const thrown = new Error("the caller's");
    const blocker = new Uint8Array(PIECE).fill(0xbb);
    let queued = false;
    between.run = (p) => {
      if (!queued && p.length === 1 && p[0] === 0x01) {
        queued = true;
        for (let i = 0; i < COUNT; i++) s.update(successor());
        s.update(blocker);
      } else if (p.length === PIECE && p[0] === 0xbb) throw thrown;
    };
    expect(thrownBy(() => s.update(x)), "the caller's exception propagates, itself").toBe(thrown);
    expect(thrownBy(() => s.digest()), "and again, absorbing what is left").toBe(thrown);
    const after = held() - base;
    expect(after, `held after the throws: ${String(after)} bytes`).toBeLessThan(ALLOWANCE);
    between.run = undefined;
    expect(s.digest(), "the update, every successor, then the one that threw, once").toEqual(expected([x], COUNT, [blocker]));
  });

  for (const leftover of [false, true]) {
    const name = leftover ? "after a throw left an update queued" : "with nothing left queued";
    it(`a chain in which absorbing each update made meanwhile makes the next holds one at a time, ${name}`, { timeout: TIMEOUT }, () => {
      const s = stream();
      if (leftover) {
        const thrown = new Error("the caller's");
        between.run = (p) => {
          if (p.length !== PIECE) return;
          between.run = undefined;
          s.update(left);
          throw thrown;
        };
        expect(thrownBy(() => s.update(new Uint8Array(3 * PIECE))), "the caller's exception propagates, itself").toBe(thrown);
      }
      const base = held();
      let made = 0;
      let most = 0;
      const starts = (p: Uint8Array): boolean => (leftover ? p.length === 3 && p[0] === 0xc3 : p.length === 1 && p[0] === 0x01);
      between.run = (p) => {
        if (made >= COUNT || !(starts(p) || isSuccessor(p))) return;
        made += 1;
        s.update(successor());
        if (made % 256 === 0) most = Math.max(most, held() - base);
      };
      expect(s.update(x), "the update").toStrictEqual({ ok: true, value: s });
      expect(made, "every successor made").toBe(COUNT);
      expect(most, `the most held during the chain: ${String(most)} bytes`).toBeLessThan(ALLOWANCE);
      expect(s.digest(), "what was left, the update, then each successor in the order made").toEqual(expected(leftover ? [left, x] : [x], COUNT));
    });
  }
});

