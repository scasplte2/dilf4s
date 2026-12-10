// The sigma prover reads its own copy of the message (`docs/specs/sigma.md` section 7 hashes it twice: into the
// randomness key and into the root challenge). Node's asynchronous I/O can write a caller's unshared buffer from another
// thread between the two reads; here the write is made from inside the key's hash, so it lands between them every time,
// and every entry point must still prove the message as it was given. Core's copy is watched too: a call refused before
// step 1 copies neither the message nor the seed, a fixed-seed call copies them only once the secrets satisfy the
// proposition, and a drawing call copies the message, then draws and copies the seed, before step 1.
import { afterEach, describe, expect, it, vi } from "vitest";

import type * as Internal from "@kd5ujc/dilf4s-core/internal";
import { BytesValue, type HashAlgorithm, MapValue, TextValue, type Value } from "@kd5ujc/dilf4s-core";
import { secp256k1 } from "@noble/curves/secp256k1.js";

import { sigma } from "../src/index.js";
import { expectOk, hexOf, utf8 } from "./vectors.js";

/** What runs once the next randomness key is hashed: the caller's own write, in the test's order. */
const hook = vi.hoisted(() => ({ afterKey: undefined as (() => void) | undefined, keys: 0, events: [] as unknown[] }));

const KEY_DOMAIN = "dilf4s/sigma/prover/v2";

vi.mock("@kd5ujc/dilf4s-core/internal", async (importOriginal) => {
  const original = await importOriginal<typeof Internal>();
  const isKeyInput = (parts: readonly Uint8Array[]): boolean => parts[0] !== undefined && new TextDecoder().decode(parts[0]) === KEY_DOMAIN;
  return {
    ...original,
    hashPartsOf: (algorithm: HashAlgorithm, parts: readonly Uint8Array[]): Uint8Array => {
      const digest = original.hashPartsOf(algorithm, parts);
      if (isKeyInput(parts)) {
        hook.keys += 1;
        const write = hook.afterKey;
        hook.afterKey = undefined;
        write?.();
      }
      return digest;
    },
    ownCopy: (x: unknown, max: number): ReturnType<typeof original.ownCopy> => {
      hook.events.push(x);
      return original.ownCopy(x, max);
    },
  };
});

afterEach(() => {
  hook.afterKey = undefined;
  hook.keys = 0;
  hook.events = [];
});

const text = (s: string): Value => expectOk(TextValue.of(s), "text");
const bytes = (b: Uint8Array): Value => expectOk(BytesValue.of(b), "bytes");
const form = expectOk(MapValue.of([["type", text("dlog")], ["pk", bytes(secp256k1.Point.BASE.multiply(42n).toBytes(true))]]), "a dlog");
const proposition = expectOk(sigma.Proposition.fromValue(form), "a proposition");
const seed = new Uint8Array(32).fill(5);
const message = utf8("pay Bob");
const secrets = [Uint8Array.of(42)];
const given = (): Uint8Array => seed.slice();

type Prove = (message: Uint8Array) => ReturnType<typeof sigma.proveWithSeed>;
const entries: readonly (readonly [string, Prove])[] = [
  ["proveWithSeed", (m) => sigma.proveWithSeed(proposition, secrets, m, seed)],
  ["proveValueWithSeed", (m) => sigma.proveValueWithSeed(form, secrets, m, seed)],
  ["prove", (m) => sigma.prove(proposition, secrets, m, given)],
  ["proveValue", (m) => sigma.proveValue(form, secrets, m, given)],
];

describe("the prover hashes one snapshot of the message", () => {
  it.each(entries)("%s: a write to the caller's message after the key is hashed changes nothing proved", (name, prove) => {
    const control = hexOf(expectOk(sigma.proveWithSeed(proposition, secrets, utf8("pay Alice"), seed), "the control"));
    const message = utf8("pay Alice");
    hook.keys = 0;
    hook.afterKey = () => message.fill(0x21);
    const proof = expectOk(prove(message), name);
    expect(hook.keys, "one key hashed, the write made inside it").toBe(1);
    expect(hexOf(message), "the caller's message was written").toBe("21".repeat(message.length));
    expect(hexOf(proof), "the message as given").toBe(control);
    expect(sigma.verify(proposition, proof, utf8("pay Alice")), "the verifier accepts it for that message").toEqual({ ok: true, value: true });
  });
});

describe("what the prover copies, and when", () => {
  const DRAW = Symbol("the source called");
  /** What the source last gave. */
  let lastGiven: Uint8Array | undefined = undefined;
  const source = (n: number): Uint8Array => {
    hook.events.push(DRAW);
    lastGiven = new Uint8Array(n).fill(9);
    return lastGiven;
  };
  const noKey = expectOk(MapValue.of([["type", text("dlog")]]), "a dlog without its key");
  // a dlog weighs 15 plus its key's length: one over the bound
  const heavy = expectOk(MapValue.of([["type", text("dlog")], ["pk", bytes(new Uint8Array(Number(sigma.MAX_WEIGHT) - 14).fill(2))]]), "a heavy dlog");
  const unsatisfied = { ok: false, error: { kind: "UnsatisfiedProposition" } };
  const undecodable = { ok: false, error: { kind: "InvalidProposition", error: { kind: "InvalidProposition", reason: { kind: "Fields", proposition: "dlog", count: 1 } } } };
  const overweight = { ok: false, error: { kind: "InvalidProposition", error: { kind: "InvalidProposition", reason: { kind: "Weight", max: Number(sigma.MAX_WEIGHT) } } } };
  /** Whether `x` was given to core's copy, and how often. */
  const copies = (x: unknown): number => hook.events.filter((e) => e === x).length;

  it.each([
    ["proveWithSeed, secrets that satisfy nothing", () => sigma.proveWithSeed(proposition, [], message, seed), unsatisfied],
    ["proveValueWithSeed, a form that does not decode", () => sigma.proveValueWithSeed(noKey, secrets, message, seed), undecodable],
    ["proveValueWithSeed, a form over the weight bound", () => sigma.proveValueWithSeed(heavy, secrets, message, seed), overweight],
    ["proveValue, a form that does not decode", () => sigma.proveValue(noKey, secrets, message, source), undecodable],
    ["proveValue, a form over the weight bound", () => sigma.proveValue(heavy, secrets, message, source), overweight],
  ] as const)("%s: refused, the message and the seed never copied, nothing drawn", (name, call, refusal) => {
    expect(call(), name).toStrictEqual(refusal);
    expect([copies(message), copies(seed), copies(DRAW)], "the message, the seed, draws").toEqual([0, 0, 0]);
  });

  it.each([
    ["prove", () => sigma.prove(proposition, [], message, source)],
    ["proveValue", () => sigma.proveValue(form, [], message, source)],
  ] as const)("%s, secrets that satisfy nothing: refused after the message is copied and the seed drawn and copied, as Rust draws before it plans", (name, call) => {
    lastGiven = undefined;
    expect(call(), name).toStrictEqual(unsatisfied);
    const given = lastGiven;
    expect(given, "the source called").toBeDefined();
    expect(hook.events.filter((e) => e === message || e === DRAW || e === given), "the message copied, the draw, the seed copied").toEqual([message, DRAW, given]);
  });

  it("prove, a source a secret's getter revokes: refused, the message never copied, nothing drawn", () => {
    const { proxy, revoke } = Proxy.revocable(source, {});
    const revoking: unknown[] = [];
    Object.defineProperty(revoking, 0, {
      enumerable: true,
      get: () => {
        revoke();
        return secrets[0];
      },
    });
    expect(sigma.prove(proposition, revoking as never, message, proxy)).toStrictEqual({
      ok: false,
      error: { kind: "TypeMismatch", reason: { kind: "ArgumentType", expected: "randomness", position: 3 } },
    });
    expect([copies(message), copies(DRAW)], "the message, draws").toEqual([0, 0]);
  });

  it("a proof copies each secret, the message and the seed once; a drawing call copies the message before the source runs", () => {
    expectOk(sigma.proveWithSeed(proposition, secrets, message, seed), "proveWithSeed");
    expect([copies(secrets[0]), copies(message), copies(seed)], "proveWithSeed: the secret, the message, the seed").toEqual([1, 1, 1]);
    hook.events = [];
    expectOk(sigma.proveValueWithSeed(form, secrets, message, seed), "proveValueWithSeed");
    expect([copies(secrets[0]), copies(message), copies(seed)], "proveValueWithSeed: the secret, the message, the seed").toEqual([1, 1, 1]);
    for (const [name, call] of [
      ["prove", () => sigma.prove(proposition, secrets, message, source)],
      ["proveValue", () => sigma.proveValue(form, secrets, message, source)],
    ] as const) {
      hook.events = [];
      expectOk(call(), name);
      expect(copies(secrets[0]), `${name}: the secret copied once`).toBe(1);
      expect(hook.events.filter((e) => e === message || e === DRAW), `${name}: the message copied, then the draw`).toEqual([message, DRAW]);
    }
  });
});
