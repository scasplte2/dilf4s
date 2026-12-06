import { describe, expect, test, vi } from "vitest";

/** How the mocked nonce confirmation answers: BIP-340's own hash, a zero nonce, or a failure of its own. */
type Confirmation = "real" | "zero" | "throw";

// noble's BIP-340 signer made to fail as a library can, and BIP-340's nonce confirmation made to give zero or to fail:
// what the signer threw is kept whole as the refusal's cause either way, under the signer's tag
const state = vi.hoisted(() => {
  const confirmation: { mode: Confirmation } = { mode: "real" };
  return { confirmation, signer: new Error("the signer's own failure"), failed: new Error("the confirmation's own failure") };
});

vi.mock(import("@noble/curves/secp256k1.js"), async (original) => {
  const m = await original();
  const failing: typeof m.schnorr.sign = () => {
    throw state.signer;
  };
  const taggedHash: typeof m.schnorr.utils.taggedHash = (tag, ...messages) => {
    if (tag !== "BIP0340/nonce") return m.schnorr.utils.taggedHash(tag, ...messages);
    switch (state.confirmation.mode) {
      case "real":
        return m.schnorr.utils.taggedHash(tag, ...messages);
      case "zero":
        return new Uint8Array(32);
      case "throw":
        throw state.failed;
    }
  };
  const utils: typeof m.schnorr.utils = Object.freeze({ ...m.schnorr.utils, taggedHash });
  const schnorr: typeof m.schnorr = Object.freeze({ ...m.schnorr, sign: failing, utils });
  return { ...m, schnorr };
});

import { models, thrownCause } from "@kd5ujc/dilf4s-core";

import { bip340, Message32, taggedSchnorr, type SchnorrSignRefusal } from "../src/index.js";
import type { Result } from "@kd5ujc/dilf4s-core";
import { expectOk } from "./vectors.js";

describe("a signer's failure", () => {
  const seed = new Uint8Array(32).fill(7);
  const m = expectOk(Message32.of(new Uint8Array(32)), "message");
  const std = expectOk(bip340.fromSeed(seed), "std");
  const tagged = expectOk(taggedSchnorr.fromSeed(seed), "tagged");
  const signatures = (): readonly Result<unknown, SchnorrSignRefusal>[] => [
    bip340.sign(std.signing, m, new Uint8Array(32)),
    taggedSchnorr.sign(tagged.signing, new Uint8Array(3), new Uint8Array(32)),
  ];
  const encode = (e: models.cryptoErrors.CryptoError): unknown => expectOk(models.cryptoErrors.CryptoError.encode(e), "wire");
  /** The cause a refusal keeps: what the signer threw, under the signer's closed tag. */
  const signerCause = (): unknown => ({ call: "secp256k1SignSchnorr", thrown: state.signer });

  test("a nonzero nonce: the signer's BackendFailure, keeping what it threw; the wire carries only the operation", () => {
    state.confirmation.mode = "real";
    for (const refusal of signatures()) {
      expect(refusal).toStrictEqual({ ok: false, error: { kind: "BackendFailure", operation: "secp256k1SignSchnorr", cause: signerCause() } });
      if (refusal.ok || refusal.error.kind !== "BackendFailure") continue;
      expect(refusal.error.cause.thrown, "the thrown value itself").toBe(state.signer);
      expect(thrownCause(refusal.error), "the same cause, kept beside the refusal").toBe(refusal.error.cause);
      expect(encode(refusal.error)).toEqual(encode({ kind: "BackendFailure", operation: "secp256k1SignSchnorr" }));
    }
  });

  test("a confirmed zero nonce: ZeroNonce, keeping what the signer threw", () => {
    state.confirmation.mode = "zero";
    for (const refusal of signatures()) {
      expect(refusal).toStrictEqual({ ok: false, error: { kind: "InvalidKey", reason: { kind: "ZeroNonce" }, cause: signerCause() } });
      if (refusal.ok || refusal.error.kind !== "InvalidKey") continue;
      expect(refusal.error.cause.thrown, "the thrown value itself").toBe(state.signer);
      expect(thrownCause(refusal.error), "the same cause, kept beside the refusal").toBe(refusal.error.cause);
      expect(encode(refusal.error)).toEqual(encode({ kind: "InvalidKey", reason: { kind: "ZeroNonce" } }));
    }
    state.confirmation.mode = "real";
  });

  test("a confirmation that fails: the signer's BackendFailure stands, keeping what the signer threw and what the confirmation threw", () => {
    state.confirmation.mode = "throw";
    for (const refusal of signatures()) {
      expect(refusal).toStrictEqual({
        ok: false,
        error: { kind: "BackendFailure", operation: "secp256k1SignSchnorr", cause: signerCause(), confirmation: { call: "secp256k1Bip340Nonce", thrown: state.failed } },
      });
      if (refusal.ok || refusal.error.kind !== "BackendFailure") continue;
      expect(refusal.error.cause.thrown, "the signer's, as the cause").toBe(state.signer);
      expect(refusal.error.confirmation?.thrown, "the confirmation's, beside it").toBe(state.failed);
      expect(thrownCause(refusal.error), "the cause kept by identity is the signer's").toStrictEqual(signerCause());
    }
    state.confirmation.mode = "real";
  });
});
