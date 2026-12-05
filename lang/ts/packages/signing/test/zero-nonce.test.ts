/**
 * A zero nonce, which RFC 8032 allows and noble's Ed25519 signer refuses by throwing: SHA-512 is made to give zero for
 * exactly a nonce's input (a 32-byte prefix, then the message), which no input is known to reach. Ed25519's signer and
 * KES's leaves sign with the identity as `R`, and the signatures verify; nothing throws.
 */
import { describe, expect, test, vi } from "vitest";

/** The message whose nonce input SHA-512 gives zero for, when set. */
const state = vi.hoisted((): { zeroAfter: Uint8Array | undefined } => ({ zeroAfter: undefined }));

vi.mock(import("@noble/hashes/sha2.js"), async (original) => {
  const m = await original();
  // a nonce's input: 32 bytes of prefix, then the message
  const isNonceInput = (x: Uint8Array, message: Uint8Array): boolean => x.length === 32 + message.length && x.subarray(32).every((b, i) => b === message[i]);
  const sha512 = Object.assign((x: Uint8Array): Uint8Array => (state.zeroAfter !== undefined && isNonceInput(x, state.zeroAfter) ? new Uint8Array(64) : m.sha512(x)), m.sha512);
  return { ...m, sha512 };
});

import { ed25519 as noble } from "@noble/curves/ed25519.js";
import type { Result } from "@kd5ujc/dilf4s-core";

import { ed25519, KesSum } from "../src/index.js";
import { expandSeed, hashToScalar, L, Point, scalarBytes } from "../src/internal/edwards.js";

/** The value `r` holds, which must be one. */
function okOf<T>(r: Result<T, unknown>, what: string): T {
  if (!r.ok) throw new Error(`${what}: refused`);
  return r.value;
}

const seed = new Uint8Array(32).fill(9);
const message = new TextEncoder().encode("a nonce of zero");
const identity = Point.ZERO.toBytes();

describe("a zero nonce", () => {
  test("Ed25519 signs noble's signature for any other nonce, and for this one the identity as R, never a throw", () => {
    const pair = okOf(ed25519.fromSeed(seed), "a key pair");
    expect(okOf(ed25519.sign(pair.signing, message), "signed").bytes, "noble's own signature, byte for byte").toEqual(noble.sign(message, seed));
    state.zeroAfter = message;
    const signed = okOf(ed25519.sign(pair.signing, message), "signed with a zero nonce").bytes;
    state.zeroAfter = undefined;
    const { scalar } = expandSeed(seed);
    const k = hashToScalar(identity, pair.verifying.bytes, message);
    expect(signed.subarray(0, 32), "R: the identity").toEqual(identity);
    expect(signed.subarray(32), "S = k a mod L").toEqual(scalarBytes((k * scalar) % L));
    expect(ed25519.verify(pair.verifying, message, okOf(ed25519.signature(signed), "a signature")), "a signature that verifies").toStrictEqual({ ok: true, value: true });
  });

  test("a KES leaf signs with a zero nonce too, and its signature verifies", () => {
    const scheme = okOf(KesSum.of("SHA-256", 1), "a scheme");
    const key = okOf(scheme.generate(seed), "a key");
    state.zeroAfter = message;
    const signed = okOf(key.sign(message), "signed with a zero nonce");
    state.zeroAfter = undefined;
    // vk || R || S || witnesses
    expect(signed.subarray(32, 64), "the leaf's R: the identity").toEqual(identity);
    expect(scheme.verify(key.verifyingKey, 0, message, signed), "a signature that verifies").toStrictEqual({ ok: true, value: true });
  });
});
