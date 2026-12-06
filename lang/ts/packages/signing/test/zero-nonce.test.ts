/**
 * A zero nonce: its signature (the identity as `R`, `S = k a`) gives the secret scalar away, so Ed25519's signers and
 * KES's leaves refuse it, typed, before anything is multiplied. SHA-512 is made to give zero for exactly a nonce's
 * input (a 32-byte prefix, then the message), which no input is known to reach. And a message is signed as it was when
 * signing began, whatever the host's generator (which blinds the multiplications) does to it meanwhile.
 */
import { describe, expect, onTestFinished, test, vi } from "vitest";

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

import { CardanoSumKes, ed25519, ed25519Bip32, KesProduct, KesSum } from "../src/index.js";

/** The value `r` holds, which must be one. */
function okOf<T>(r: Result<T, unknown>, what: string): T {
  if (!r.ok) throw new Error(`${what}: refused`);
  return r.value;
}

const seed = new Uint8Array(32).fill(9);
const message = new TextEncoder().encode("a nonce of zero");
const ZERO_NONCE = { ok: false, error: { kind: "InvalidKey", reason: { kind: "ZeroNonce" } } };

/** `f` with SHA-512 giving zero for `message`'s nonce input, and SHA-512 as it is after. */
function withZeroNonce<T>(f: () => T): T {
  state.zeroAfter = message;
  onTestFinished(() => {
    state.zeroAfter = undefined;
  });
  return f();
}

describe("a zero nonce", () => {
  test("Ed25519 signs noble's signature for any other nonce, and refuses this one, typed, never a throw", () => {
    const pair = okOf(ed25519.fromSeed(seed), "a key pair");
    expect(okOf(ed25519.sign(pair.signing, message), "signed").bytes, "noble's own signature, byte for byte").toEqual(noble.sign(message, seed));
    expect(
      withZeroNonce(() => ed25519.sign(pair.signing, message)),
      "refused: its signature would give the key away",
    ).toStrictEqual(ZERO_NONCE);
  });

  test("Ed25519-BIP32 refuses it the same way", () => {
    const bytes = new Uint8Array(64).fill(0x10);
    const key = okOf(ed25519Bip32.signingKey(bytes), "an Ed25519-BIP32 key");
    expect(withZeroNonce(() => ed25519Bip32.sign(key, message))).toStrictEqual(ZERO_NONCE);
  });

  test("a KES leaf refuses it, in each composition", () => {
    const sum = okOf(okOf(KesSum.of("SHA-256", 1), "a sum scheme").generate(seed), "a sum key");
    const product = okOf(okOf(KesProduct.of("SHA-256", 1, 1), "a product scheme").generate(seed), "a product key");
    const cardano = okOf(okOf(CardanoSumKes.of(1), "a Cardano scheme").generate(seed), "a Cardano key");
    expect(withZeroNonce(() => sum.sign(message)), "sum").toStrictEqual(ZERO_NONCE);
    expect(withZeroNonce(() => product.sign(message)), "product").toStrictEqual(ZERO_NONCE);
    expect(withZeroNonce(() => cardano.sign(message)), "Cardano").toStrictEqual(ZERO_NONCE);
  });
});

describe("the message signed", () => {
  test("is the message as it was when signing began, though the host's generator changes it meanwhile", () => {
    const pair = okOf(ed25519.fromSeed(seed), "a key pair");
    const changing = new TextEncoder().encode("signed as it was");
    const expected = noble.sign(changing.slice(), seed);
    const host = globalThis.crypto;
    let asked = 0;
    vi.stubGlobal("crypto", {
      getRandomValues: (into: Uint8Array): Uint8Array => {
        asked += 1;
        // a new first byte each time asked, never the one it began with
        changing[0] = 0x80 + asked;
        return host.getRandomValues(into);
      },
    });
    onTestFinished(() => {
      vi.unstubAllGlobals();
    });
    const signed = okOf(ed25519.sign(pair.signing, changing), "signed").bytes;
    expect(asked, "the generator was asked while signing").toBeGreaterThan(0);
    expect(signed, "the signature of the message as it began").toEqual(expected);
  });
});
