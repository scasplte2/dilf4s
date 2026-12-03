/**
 * BN254 (`alt_bn128`) group operations on exact-width bytes, byte-compatible with the EVM precompiles (EIP-196/197,
 * docs/specs/zk.md section 1), and Groth16 verification ({@link groth16}, section 2), on noble's curve arithmetic and
 * pairing, as the Rust SDK's `zk` module is on substrate-bn's:
 *
 * - **Field elements** are 32 bytes big-endian and must be below `p`; a value `>= p` is malformed, never reduced.
 * - **G1** is `x || y`, 64 bytes; `(0, 0)` is the identity; any other point must be on `y^2 = x^3 + 3`.
 * - **G2** is `x.imag || x.real || y.imag || y.real`, 128 bytes; all zeros is the identity; any other point must be on
 *   the twist and in the order-`r` subgroup.
 *
 * A wrong length or a non-canonical coordinate is `Malformed`; a point off the curve or twist, or outside the subgroup,
 * is `InvalidPoint`. Every point is checked here before noble sees it, so no noble call can throw on what it is given.
 * What is not a `Uint8Array` (or an array of pairs) is a `TypeMismatch`. **Public data only**: the arithmetic is variable
 * time.
 */
import { err, ok, type Result, type TypeMismatch } from "@kd5ujc/dilf4s-core";
import { readGuarded } from "@kd5ujc/dilf4s-core/internal";
import { bn254 } from "@noble/curves/bn254.js";

import { encodeG1, exact, g1Of, g2Of, G1_BYTES, G2_BYTES, measured, pairingIsOne, word, WORD_BYTES, wrongWidth, type G1Point, type G2Point, type ZkError } from "./bn254.js";
import { exactCopy, expectedAt, readArray, readPair } from "./check.js";

export { G1_BYTES, G2_BYTES, WORD_BYTES, type ZkError } from "./bn254.js";
export * as groth16 from "./groth16.js";

const R = bn254.fields.Fr.ORDER;

/**
 * `a + b` (EIP-196 `ECADD`): both widths, measured before either argument is copied, then each point decoded (zk.md
 * section 1), `a` then `b`.
 */
export function add(a: Uint8Array, b: Uint8Array): Result<Uint8Array, ZkError | TypeMismatch> {
  const widths = measured([[a, G1_BYTES, "g1Point"], [b, G1_BYTES, "g1Point"]]);
  if (!widths.ok) return widths;
  const x = exact(a, G1_BYTES, "g1Point");
  if (!x.ok) return x;
  const y = exact(b, G1_BYTES, "g1Point");
  if (!y.ok) return y;
  const p = g1Of(x.value);
  if (!p.ok) return p;
  const q = g1Of(y.value);
  return q.ok ? ok(encodeG1(p.value.add(q.value))) : q;
}

/**
 * `k * p` (EIP-196 `ECMUL`), for any 256-bit `k`: G1 has prime order `r`, so this is `(k mod r) * p`. Both widths are
 * measured before either argument is copied, and checked before the point is decoded (zk.md section 1).
 */
export function mul(p: Uint8Array, k: Uint8Array): Result<Uint8Array, ZkError | TypeMismatch> {
  const widths = measured([[p, G1_BYTES, "g1Point"], [k, WORD_BYTES, "scalar"]]);
  if (!widths.ok) return widths;
  const x = exact(p, G1_BYTES, "g1Point");
  if (!x.ok) return x;
  const scalar = exact(k, WORD_BYTES, "scalar");
  if (!scalar.ok) return scalar;
  const point = g1Of(x.value);
  if (!point.ok) return point;
  // reduced below r, as multiplyUnsafe requires; zero gives the identity
  return ok(encodeG1(point.value.multiplyUnsafe(word(scalar.value, 0) % R)));
}

/**
 * Whether the product of `e(g1, g2)` over the `[g1, g2]` pairs is one (EIP-197); no pairs is true. Every point is
 * decoded and checked, in order, before any pairing is computed. What is not an array of two-element arrays of
 * `Uint8Array`s is a `TypeMismatch`.
 */
export function pairing(pairs: readonly (readonly [Uint8Array, Uint8Array])[]): Result<boolean, ZkError | TypeMismatch> {
  const given = readArray(pairs, "an array of [g1, g2] pairs", (x, i) => {
    const pair = readPair(x);
    if (pair === undefined) return err(expectedAt("a [Uint8Array, Uint8Array] pair", i));
    // each read guarded (a Proxy's trap may revoke the pair) and, at its width, copied before the next read runs
    // caller code; at another width, only measured (nothing copied)
    const a = exactCopy(readGuarded(pair, 0), G1_BYTES);
    if (a === undefined) return err(expectedAt("a [Uint8Array, Uint8Array] pair", i));
    const b = exactCopy(readGuarded(pair, 1), G2_BYTES);
    return b === undefined ? err(expectedAt("a [Uint8Array, Uint8Array] pair", i)) : ok([a, b] as const);
  });
  if (!given.ok) return given;
  // every pair's widths, in order, before any point is decoded (zk.md section 1)
  const sized: (readonly [Uint8Array, Uint8Array])[] = [];
  for (const [a, b] of given.value) {
    if (typeof a === "number" || a.length !== G1_BYTES) return wrongWidth("g1Point", G1_BYTES, typeof a === "number" ? a : a.length);
    if (typeof b === "number" || b.length !== G2_BYTES) return wrongWidth("g2Point", G2_BYTES, typeof b === "number" ? b : b.length);
    sized.push([a, b]);
  }
  const points: (readonly [G1Point, G2Point])[] = [];
  for (const [a, b] of sized) {
    const g1 = g1Of(a);
    if (!g1.ok) return g1;
    const g2 = g2Of(b);
    if (!g2.ok) return g2;
    points.push([g1.value, g2.value]);
  }
  return ok(pairingIsOne(points));
}
