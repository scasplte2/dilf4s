// The sigma prover reads its own copy of the message (`docs/specs/sigma.md` section 7 hashes it twice: into the
// randomness key and into the root challenge). Node's asynchronous I/O can write a caller's unshared buffer from another
// thread between the two reads; here the write is made from inside the key's hash, so it lands between them every time,
// and every entry point must still prove the message as it was given.
import { afterEach, describe, expect, it, vi } from "vitest";

import type * as Internal from "@kd5ujc/dilf4s-core/internal";
import { BytesValue, type HashAlgorithm, MapValue, TextValue, type Value } from "@kd5ujc/dilf4s-core";
import { secp256k1 } from "@noble/curves/secp256k1.js";

import { sigma } from "../src/index.js";
import { expectOk, hexOf, utf8 } from "./vectors.js";

/** What runs once the next randomness key is hashed: the caller's own write, in the test's order. */
const hook = vi.hoisted(() => ({ afterKey: undefined as (() => void) | undefined, keys: 0 }));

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
  };
});

afterEach(() => {
  hook.afterKey = undefined;
  hook.keys = 0;
});

const text = (s: string): Value => expectOk(TextValue.of(s), "text");
const bytes = (b: Uint8Array): Value => expectOk(BytesValue.of(b), "bytes");
const form = expectOk(MapValue.of([["type", text("dlog")], ["pk", bytes(secp256k1.Point.BASE.multiply(42n).toBytes(true))]]), "a dlog");
const proposition = expectOk(sigma.Proposition.fromValue(form), "a proposition");
const seed = new Uint8Array(32).fill(5);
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
