import { describe, expect, test, vi } from "vitest";

// noble's BIP-340 signer made to fail as a library can, and BIP-340's nonce confirmation made to give zero or to fail:
// what the signer threw is kept whole as the refusal's cause either way
const state = vi.hoisted(() => ({
  nonce: "real",
  signer: new Error("the signer's own failure"),
  confirmation: new Error("the confirmation's own failure"),
}));

vi.mock(import("@noble/curves/secp256k1.js"), async (original) => {
  const m = await original();
  const failing: typeof m.schnorr.sign = () => {
    throw state.signer;
  };
  const taggedHash: typeof m.schnorr.utils.taggedHash = (tag, ...messages) => {
    if (tag !== "BIP0340/nonce" || state.nonce === "real") return m.schnorr.utils.taggedHash(tag, ...messages);
    if (state.nonce === "zero") return new Uint8Array(32);
    throw state.confirmation;
  };
  const utils: typeof m.schnorr.utils = Object.freeze({ ...m.schnorr.utils, taggedHash });
  const schnorr: typeof m.schnorr = Object.freeze({ ...m.schnorr, sign: failing, utils });
  return { ...m, schnorr };
});

import { models } from "@kd5ujc/dilf4s-core";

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

  test("a nonzero nonce: the signer's BackendFailure, keeping what it threw; the wire carries only the operation", () => {
    state.nonce = "real";
    for (const refusal of signatures()) {
      expect(refusal).toEqual({ ok: false, error: { kind: "BackendFailure", operation: "secp256k1SignSchnorr", cause: state.signer } });
      if (refusal.ok || refusal.error.kind !== "BackendFailure") continue;
      expect(refusal.error.cause, "the thrown value itself").toBe(state.signer);
      expect(encode(refusal.error)).toEqual(encode({ kind: "BackendFailure", operation: "secp256k1SignSchnorr" }));
    }
  });

  test("a confirmed zero nonce: ZeroNonce, keeping what the signer threw", () => {
    state.nonce = "zero";
    for (const refusal of signatures()) {
      expect(refusal).toEqual({ ok: false, error: { kind: "InvalidKey", reason: { kind: "ZeroNonce" }, cause: state.signer } });
      if (refusal.ok || refusal.error.kind !== "InvalidKey") continue;
      expect(refusal.error.cause, "the thrown value itself").toBe(state.signer);
      expect(encode(refusal.error)).toEqual(encode({ kind: "InvalidKey", reason: { kind: "ZeroNonce" } }));
    }
    state.nonce = "real";
  });

  test("a confirmation that fails: the signer's BackendFailure stands, keeping what the signer threw", () => {
    state.nonce = "throw";
    for (const refusal of signatures()) {
      expect(refusal).toEqual({ ok: false, error: { kind: "BackendFailure", operation: "secp256k1SignSchnorr", cause: state.signer } });
      if (refusal.ok || refusal.error.kind !== "BackendFailure") continue;
      expect(refusal.error.cause, "the signer's, not the confirmation's").toBe(state.signer);
    }
    state.nonce = "real";
  });
});
