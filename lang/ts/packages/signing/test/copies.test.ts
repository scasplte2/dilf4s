/**
 * A VRF's alpha, of any length, is copied only once every fixed-size check has passed: core's byte boundary (`ownCopy`,
 * through which every caller byte argument is copied) records each argument it is given, so a test counts the copies of
 * one caller buffer exactly, whatever the collector has freed since.
 */
import { describe, expect, it, vi } from "vitest";

import type { Result } from "@kd5ujc/dilf4s-core";
import type * as Internal from "@kd5ujc/dilf4s-core/internal";

import { ecvrfDraft03, ecvrfEll2, ecvrfTai, type Vrf, type VrfOutput, type VrfRefusal, type VrfSuiteName } from "../src/index.js";
import { bigToLE, concat } from "../src/internal/bytes.js";
import { L } from "../src/internal/edwards.js";
import { expectOk, h } from "./vectors.js";

const { taken } = vi.hoisted(() => ({ taken: [] as unknown[] }));

vi.mock("@kd5ujc/dilf4s-core/internal", async (original) => {
  const m = await original<typeof Internal>();
  return {
    ...m,
    ownCopy: (x: unknown, max: number) => {
      taken.push(x);
      return m.ownCopy(x, max);
    },
  };
});

/** How many times `of` was given to the byte boundary during `f`, and `f`'s result. */
function copiesOf<T>(of: Uint8Array, f: () => T): { readonly result: T; readonly copies: number } {
  taken.length = 0;
  const result = f();
  return { result, copies: taken.splice(0).filter((x) => x === of).length };
}

/** The output's bytes of a verification, or its refusal whole. */
const outcomeOf = (r: Result<VrfOutput<VrfSuiteName>, VrfRefusal>): Uint8Array | { readonly error: VrfRefusal } => (r.ok ? r.value.bytes : { error: r.error });

describe("a VRF's alpha is copied only once every fixed-size check has passed", () => {
  const identity = h("0100000000000000000000000000000000000000000000000000000000000000");
  const nonCanonical = h("edffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f");

  for (const v of [ecvrfTai, ecvrfEll2, ecvrfDraft03] as readonly Vrf<VrfSuiteName>[]) {
    it(`${v.name}: no copy for any refusal, one for a verification`, () => {
      const kp = expectOk(v.fromSeed(new Uint8Array(32).fill(9)), "a key pair");
      const alpha = Uint8Array.of(1, 2, 3);
      const proved = expectOk(v.prove(kp.signing, alpha), "a proof");
      const pi = proved.proof.bytes;
      const vk = kp.verifying.bytes;
      const malformed = (subject: string, expected: number, actual: number) => ({ error: { kind: "Malformed", subject, expected, actual: BigInt(actual) } });
      for (const [name, run, refusal] of [
        ["a short key", () => v.verifyBytes(vk.subarray(1), alpha, pi), malformed("publicKey", 32, 31)],
        ["a short proof", () => v.verifyBytes(vk, alpha, pi.subarray(1)), malformed("proof", 80, 79)],
        ["a small-order key", () => v.verifyBytes(identity, alpha, pi), { error: { kind: "SmallOrderPublicKey" } }],
        ["an invalid key", () => v.verifyBytes(nonCanonical, alpha, pi), { error: { kind: "InvalidPublicKey" } }],
        ["a non-canonical scalar", () => v.verifyBytes(vk, alpha, concat(pi.subarray(0, 48), bigToLE(L, 32))), { error: { kind: "NonCanonicalScalar" } }],
      ] as const) {
        const { result, copies } = copiesOf(alpha, run);
        expect(outcomeOf(result), `${name}: refused`).toStrictEqual(refusal);
        expect(copies, `${name}: alpha not copied`).toBe(0);
      }
      const verified = copiesOf(alpha, () => v.verifyBytes(vk, alpha, pi));
      expect(outcomeOf(verified.result), "verified: the proof's output").toStrictEqual(proved.output.bytes);
      expect(verified.copies, "alpha copied once").toBe(1);
      const typed = copiesOf(alpha, () => v.verify(kp.verifying, alpha, expectOk(v.proof(pi), "a proof")));
      expect(outcomeOf(typed.result), "verified through the typed form: the proof's output").toStrictEqual(proved.output.bytes);
      expect(typed.copies, "alpha copied once through the typed form").toBe(1);
    });
  }
});
