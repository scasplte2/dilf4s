/**
 * Schedule v2's charges for what an evaluation reads and what it returns (`IoCharges.scala`, jlvm.md section 7,
 * "Inputs and results"). Each is taken before the work it pays for, from a size known before that work. Provisional
 * until schedule v2 activates: priced from the hosted-runner calibration campaign of 2026-12-02, `resultByte` from
 * those of 2026-12-05, `inputRationalLimbs2` from those of 2026-12-10 and `programByte` from those of 2026-12-11.
 */
import { cbor, type Value } from "@kd5ujc/dilf4s-core";

import { GCD_LIMBS, plus, times } from "./gas.js";

/** The rates. Counts below 0 are 0, and amounts saturate at `GAS_CAP` (2^53), as every amount in this package does. */
export interface IoCharges {
  /** Per byte of the program as given (its text or canonical form): read, then compiled. */
  readonly programByte: number;
  /** Per byte of the data's encoding as given: read only. */
  readonly dataByte: number;
  /** Per unit of `(GCD_LIMBS + L(n) + L(d))^2` of each non-integer rational decoded, for its parts' encoded widths `n` and `d` in bytes, where `L(w)` is 0 for a part of at most 8 bytes and `ceil(w/8)` for a bignum's payload. */
  readonly inputRationalLimbs2: number;
  /** Per unit of each number literal's exponent magnitude, before it is converted. */
  readonly literalExponent: number;
  /** Per byte of the result's canonical encoding. */
  readonly resultByte: number;
}

/** Schedule v2's (`IoCharges.V2`): the highest JVM process's gas per unit in the hosted-runner campaign of 2026-12-02, `resultByte` in those of 2026-12-05, `inputRationalLimbs2` in those of 2026-12-10 and `programByte` (its highest converged process) in those of 2026-12-11, rounded up (the JVM is the higher backend for each). */
export const IO_CHARGES_V2: IoCharges = Object.freeze({ programByte: 200, dataByte: 49, inputRationalLimbs2: 5, literalExponent: 6, resultByte: 27 });

/** A program of `bytes` bytes, as text or canonical form. */
export const programCharge = (io: IoCharges, bytes: number): number => times(io.programByte, Math.max(0, bytes));

/** Data whose encoding is `bytes` bytes. */
export const dataCharge = (io: IoCharges, bytes: number): number => times(io.dataByte, Math.max(0, bytes));

/**
 * `L`, the limbs a rational's part counts from its encoded width of `bytes` bytes. A part of at most 8 bytes (below 0
 * too) is a value below 2^64 held in its CBOR head, and counts 0: `GCD_LIMBS`' fixed 8 pays for a gcd of such parts.
 * A wider part is a bignum's payload, in whole limbs of 8 rounded up: `8k + 1` to `8k + 8` bytes count `k + 1`, and a
 * canonical bignum has at least 9 bytes, so 2 limbs.
 */
const partLimbs = (bytes: number): number => (bytes <= 8 ? 0 : Math.ceil(bytes / 8));

/** A non-integer rational whose numerator's and denominator's payloads are `numerator` and `denominator` bytes. */
export function rationalCharge(io: IoCharges, numerator: number, denominator: number): number {
  const limbs = plus(plus(GCD_LIMBS, partLimbs(numerator)), partLimbs(denominator));
  return times(times(io.inputRationalLimbs2, limbs), limbs);
}

/** Number literals whose exponents' magnitudes total `magnitude`. */
export const exponentCharge = (io: IoCharges, magnitude: number): number => times(io.literalExponent, Math.max(0, magnitude));

/** A result whose canonical encoding is `bytes` bytes. */
export const resultCharge = (io: IoCharges, bytes: number): number => times(io.resultByte, Math.max(0, bytes));

/** The result charge (`IoCharges.resulted`): within the gas left, or the smallest charge over it. */
export type ResultCharge = { readonly t: "within"; readonly gas: number } | { readonly t: "over"; readonly gas: number };

/**
 * The result charge on `value` with `left` gas left: `within` when `value`'s encoding is at most the bytes `left` pays
 * for, and otherwise `over`, the smallest charge over `left`, one byte more than it pays for. The encoding is measured
 * only that far, so a shared structure that expands past it is not walked. A result's weight bound keeps its encoding
 * far below `cbor.MAX_ENCODED_BYTES`.
 */
export function resultedCharge(io: IoCharges, value: Value, left: number): ResultCharge {
  if (io.resultByte === 0) return { t: "within", gas: 0 };
  const payable = Math.floor(Math.max(0, left) / io.resultByte);
  const length = cbor.encodedLengthWithin(value, Math.min(payable, cbor.MAX_ENCODED_BYTES));
  if (length.ok) return { t: "within", gas: resultCharge(io, length.value) };
  switch (length.error.kind) {
    case "TooLarge":
      return { t: "over", gas: times(io.resultByte, payable + 1) };
    case "TypeMismatch":
      // unreachable: the machine's values are canonical and the limit a whole number; refused as over, never accepted
      return { t: "over", gas: times(io.resultByte, payable + 1) };
  }
}
