/**
 * The typed causes the proof families hold (`shared/schemas/proofs-errors.cddl`) that core does not already give: the
 * hash family's refusal of a digest of the wrong width (`hash.hash-error`'s `InvalidLength`). A codec's refusal of a value
 * that does not decode or encode as its model (`codec.decode-refusal`) is core's `codec.refusalOfModel`, its typed path
 * (the first 16 steps, keys and indexes apart) and the path's whole length. Internal: not exported from the package.
 */
import type { HashAlgorithm, models } from "@kd5ujc/dilf4s-core";

/** The hash family's refusal of a digest of `actual` bytes, where `algorithm` gives `expected`. */
export const invalidLength = (algorithm: HashAlgorithm, expected: number, actual: number): models.hashErrors.HashError => ({ kind: "InvalidLength", algorithm, expected, actual: BigInt(actual) });
