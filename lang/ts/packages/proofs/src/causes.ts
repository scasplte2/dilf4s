/**
 * The typed causes the proof families hold (`shared/schemas/proofs-errors.cddl`): a codec's refusal of a value that does
 * not decode or encode as its model (`codec.decode-refusal`), and the hash family's refusal of a digest of the wrong
 * width (`hash.hash-error`'s `InvalidLength`). Each is built here, once, from the typed refusal it carries.
 * Internal: not exported from the package.
 */
import type { codec, HashAlgorithm, models } from "@kd5ujc/dilf4s-core";

type DecodeRefusal = models.codecErrors.DecodeRefusal;

/** The most path steps a decode refusal holds; `depth` counts them all. */
const MAX_PATH = 16;

/**
 * A model's refusal as the families hold it: a value that is not canonical, or does not encode, is `Canonical` with its
 * cause; a canonical value not of the model's shape is `Decode` with its reason, the first {@link MAX_PATH} steps of its
 * path, and the path's length (a value over `MAX_PROOF_WEIGHT`, refused before it is decoded, is `OverWeight` at the
 * root, as the codec's `decodeWithin` refuses it).
 */
export function decodeRefusal(e: codec.ModelError): DecodeRefusal {
  switch (e.kind) {
    case "Canonical":
      return { kind: "Canonical", cause: e.error };
    case "Decode":
      // the segments are the failure's previews until DecodeFailure types them (a key and an index alike are a Key)
      return { kind: "Decode", reason: e.error.reason, path: e.error.path.slice(0, MAX_PATH).map((key) => ({ kind: "Key", key })), depth: e.error.path.length };
  }
}

/** The hash family's refusal of a digest of `actual` bytes, where `algorithm` gives `expected`. */
export const invalidLength = (algorithm: HashAlgorithm, expected: number, actual: number): models.hashErrors.HashError => ({ kind: "InvalidLength", algorithm, expected, actual });
