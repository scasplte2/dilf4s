import { describe, expect, test, vi } from "vitest";

// noble's BIP-340 signer made to fail as a library can: what it throws is kept whole as the refusal's cause
const injected = vi.hoisted(() => new Error("the signer's own failure"));

vi.mock(import("@noble/curves/secp256k1.js"), async (original) => {
  const m = await original();
  const failing: typeof m.schnorr.sign = () => {
    throw injected;
  };
  const schnorr: typeof m.schnorr = Object.freeze({ ...m.schnorr, sign: failing });
  return { ...m, schnorr };
});

import { models } from "@kd5ujc/dilf4s-core";

import { bip340, Message32, taggedSchnorr } from "../src/index.js";
import { expectOk } from "./vectors.js";

describe("a signer's failure", () => {
  const seed = new Uint8Array(32).fill(7);

  test("BIP-340 and tagged Schnorr keep what noble threw, and the wire carries only the operation", () => {
    const m = expectOk(Message32.of(new Uint8Array(32)), "message");
    const std = expectOk(bip340.fromSeed(seed), "std");
    const tagged = expectOk(taggedSchnorr.fromSeed(seed), "tagged");
    const plain = expectOk(models.cryptoErrors.CryptoError.encode({ kind: "BackendFailure", operation: "secp256k1SignSchnorr" }), "plain");
    const refusals = [bip340.sign(std.signing, m, new Uint8Array(32)), taggedSchnorr.sign(tagged.signing, new Uint8Array(3), new Uint8Array(32))];
    for (const refusal of refusals) {
      expect(refusal).toEqual({ ok: false, error: { kind: "BackendFailure", operation: "secp256k1SignSchnorr", cause: injected } });
      if (refusal.ok || refusal.error.kind !== "BackendFailure") continue;
      expect("cause" in refusal.error ? refusal.error.cause : undefined, "the thrown value itself").toBe(injected);
      expect(expectOk(models.cryptoErrors.CryptoError.encode(refusal.error), "wire")).toEqual(plain);
    }
  });
});
