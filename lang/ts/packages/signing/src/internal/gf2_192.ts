/**
 * GF(2^192) modulo the pentanomial `x^192 + x^7 + x^2 + x + 1` (`docs/specs/sigma.md` section 1), in which a threshold
 * node splits its challenge among its children: Rust's `sigma/gf2_192.rs`. Bit `i` is the coefficient of `x^i`; the
 * 24-byte encoding is little-endian, so byte `j` holds bits `8j .. 8j+7` (Ergo's `GF2_192`).
 *
 * An element is six 32-bit words where Rust has three 64-bit ones: JavaScript's bitwise operators work on 32 bits, and
 * a `bigint` would allocate at every shift. The verifier only multiplies by a byte ({@link mulByte}), so a threshold of
 * `n` children over `n - k + 1` coefficients costs `n (n - k + 1)` byte multiplies of 8 steps each. The prover also
 * interpolates ({@link interpolate}), which needs the general multiply and one inverse per real threshold.
 */

/** An element: six 32-bit words, least significant first, each in `[0, 2^32)`. */
export type Gf2_192 = readonly [number, number, number, number, number, number];

/** The bytes of an element's encoding. */
export const BYTES = 24;

/** `x^7 + x^2 + x + 1`: `x^192` reduced. */
const PENTANOMIAL = 0x87;

export const ZERO: Gf2_192 = Object.freeze([0, 0, 0, 0, 0, 0] as const);

/** The 32-bit word of `bytes` from `at`, little-endian. */
const word = (bytes: Uint8Array, at: number): number =>
  ((bytes[at] ?? 0) | ((bytes[at + 1] ?? 0) << 8) | ((bytes[at + 2] ?? 0) << 16) | ((bytes[at + 3] ?? 0) << 24)) >>> 0;

/** The element encoded by the 24 little-endian bytes of `bytes` (which has exactly 24). */
export function fromBytes(bytes: Uint8Array): Gf2_192 {
  return [word(bytes, 0), word(bytes, 4), word(bytes, 8), word(bytes, 12), word(bytes, 16), word(bytes, 20)];
}

/** The 24-byte little-endian encoding. */
export function toBytes(e: Gf2_192): Uint8Array {
  const out = new Uint8Array(BYTES);
  e.forEach((w, i) => {
    out[4 * i] = w & 0xff;
    out[4 * i + 1] = (w >>> 8) & 0xff;
    out[4 * i + 2] = (w >>> 16) & 0xff;
    out[4 * i + 3] = w >>> 24;
  });
  return out;
}

/**
 * The element with value `b` (a byte): a point at which threshold children's challenges are evaluated, as a wide
 * element (evaluation itself multiplies by the byte with {@link mulByte}).
 */
export const fromByte = (b: number): Gf2_192 => [b & 0xff, 0, 0, 0, 0, 0];

/** Addition, which is subtraction: XOR. */
export function add([a0, a1, a2, a3, a4, a5]: Gf2_192, [b0, b1, b2, b3, b4, b5]: Gf2_192): Gf2_192 {
  return [(a0 ^ b0) >>> 0, (a1 ^ b1) >>> 0, (a2 ^ b2) >>> 0, (a3 ^ b3) >>> 0, (a4 ^ b4) >>> 0, (a5 ^ b5) >>> 0];
}

/** Bit `i` (`0..192`). */
export const bit = (e: Gf2_192, i: number): boolean => (((e[Math.floor(i / 32)] ?? 0) >>> (i % 32)) & 1) === 1;

/**
 * Shift-and-add over the 192 bits of `b`, from the highest: each step multiplies the accumulator by `x` (shifting left
 * one bit and folding `x^192` back in as `x^7 + x^2 + x + 1`, by mask) and adds `a` where `b` has a one, selected by
 * mask, not by branch. On six local words, allocating only the result: the prover's interpolation multiplies general
 * elements about `n^2 / 2` times for a threshold of `n` children. The tests check it against carry-less multiplication
 * of `bigint` polynomials.
 */
export function mul(a: Gf2_192, b: Gf2_192): Gf2_192 {
  const [a0, a1, a2, a3, a4, a5] = a;
  let [r0, r1, r2, r3, r4, r5] = ZERO;
  for (let w = 5; w >= 0; w--) {
    const bw = b[w] ?? 0;
    for (let i = 31; i >= 0; i--) {
      const mask = -((bw >>> i) & 1);
      const carry = r5 >>> 31;
      r5 = ((r5 << 1) | (r4 >>> 31)) ^ (a5 & mask);
      r4 = ((r4 << 1) | (r3 >>> 31)) ^ (a4 & mask);
      r3 = ((r3 << 1) | (r2 >>> 31)) ^ (a3 & mask);
      r2 = ((r2 << 1) | (r1 >>> 31)) ^ (a2 & mask);
      r1 = ((r1 << 1) | (r0 >>> 31)) ^ (a1 & mask);
      r0 = (r0 << 1) ^ (-carry & PENTANOMIAL) ^ (a0 & mask);
    }
  }
  return [r0 >>> 0, r1 >>> 0, r2 >>> 0, r3 >>> 0, r4 >>> 0, r5 >>> 0];
}

/**
 * The same shift-and-add over only the 8 bits of `b`: the general multiply's first 184 steps shift a zero
 * accumulator, so skipping them changes nothing. Always 8 steps, and each bit selects `a` by mask, not by branch, as in
 * Rust and Scala (where the prover multiplies values derived from its secrets). JavaScript gives no constant-time
 * guarantee, and the verifier multiplies only public data: challenges and the proof's coefficients.
 *
 * The steps of {@link mul} on six local words, allocating only the result: a fold over element tuples allocates three
 * per step and takes 15 times as long (the 65,025 byte multiplies of a 255-child threshold take about 25 ms here,
 * against 380 ms). The tests check it against {@link mul} at every byte.
 */
export function mulByte(a: Gf2_192, b: number): Gf2_192 {
  const [a0, a1, a2, a3, a4, a5] = a;
  let [r0, r1, r2, r3, r4, r5] = ZERO;
  for (let i = 7; i >= 0; i--) {
    const mask = -((b >>> i) & 1);
    // times x, each word from the old value of the word below it, then a masked by bit i
    const carry = r5 >>> 31;
    r5 = ((r5 << 1) | (r4 >>> 31)) ^ (a5 & mask);
    r4 = ((r4 << 1) | (r3 >>> 31)) ^ (a4 & mask);
    r3 = ((r3 << 1) | (r2 >>> 31)) ^ (a3 & mask);
    r2 = ((r2 << 1) | (r1 >>> 31)) ^ (a2 & mask);
    r1 = ((r1 << 1) | (r0 >>> 31)) ^ (a1 & mask);
    r0 = (r0 << 1) ^ (-carry & PENTANOMIAL) ^ (a0 & mask);
  }
  return [r0 >>> 0, r1 >>> 0, r2 >>> 0, r3 >>> 0, r4 >>> 0, r5 >>> 0];
}

/** The polynomial with these coefficients (lowest degree first) at the point `x` (a byte), by Horner's rule. */
export const evaluate = (coefficients: readonly Gf2_192[], x: number): Gf2_192 => coefficients.reduceRight((acc, c) => add(mulByte(acc, x), c), ZERO);

/** The element 1. */
export const ONE: Gf2_192 = Object.freeze([1, 0, 0, 0, 0, 0] as const);

/**
 * The inverse of a non-zero element, `a^(2^192 - 2)`: 190 steps of squaring and multiplying by `a` give
 * `a^(2^191 - 1)`, and one more squaring the rest. The exponent is fixed, so the steps are the same for every `a`. Zero
 * gives zero (the interpolation below inverts only products of non-zero elements).
 */
export function inverse(a: Gf2_192): Gf2_192 {
  let r = a;
  for (let i = 1; i < 191; i++) r = mul(mul(r, r), a);
  return mul(r, r);
}

/**
 * The coefficients (lowest degree first) of the polynomial of degree below `xs.length` through the points `(xs[j],
 * ys[j])`: Lagrange's, `Q = Σ_j w_j N(x) / (x + x_j)` with `N = Π_i (x + x_i)` and `w_j = y_j / Π_(i≠j) (x_j + x_i)`.
 * The points are distinct bytes (a threshold's evaluation points, and 0), so every difference is a non-zero byte and
 * `N`'s coefficients and the denominators take byte multiplies alone. The denominators are inverted together (one
 * {@link inverse}, by prefix products), and the quotient by `x + x_j` is folded into power sums:
 * `Q[t] = Σ_(s>t) N[s] · S[s-t-1]` with `S[u] = Σ_j w_j x_j^u`. For `m` points: about `2 m^2` byte multiplies and
 * `m^2 / 2` general ones. Points or values past the other's length count as missing (zero).
 */
export function interpolate(xs: readonly number[], ys: readonly Gf2_192[]): Gf2_192[] {
  const m = xs.length;
  // N = Π (x + x_i), m + 1 coefficients
  let n: Gf2_192[] = [ONE];
  for (const xi of xs) {
    const next: Gf2_192[] = [];
    for (let t = 0; t <= n.length; t++) next.push(add(n[t - 1] ?? ZERO, mulByte(n[t] ?? ZERO, xi)));
    n = next;
  }
  const denominators = xs.map((xj, j) => xs.reduce((d, xi, i) => (i === j ? d : mulByte(d, xj ^ xi)), ONE));
  // prefix products, one inverse of their whole, then each denominator's inverse from the back
  const prefix: Gf2_192[] = [];
  let product = ONE;
  for (const d of denominators) {
    product = mul(product, d);
    prefix.push(product);
  }
  let rest = inverse(product);
  const weights: Gf2_192[] = new Array<Gf2_192>(m).fill(ZERO);
  for (let j = m - 1; j >= 0; j--) {
    weights[j] = mul(ys[j] ?? ZERO, mul(rest, prefix[j - 1] ?? ONE));
    rest = mul(rest, denominators[j] ?? ONE);
  }
  const sums: Gf2_192[] = new Array<Gf2_192>(m).fill(ZERO);
  weights.forEach((w, j) => {
    let power = w;
    for (let u = 0; u < m; u++) {
      sums[u] = add(sums[u] ?? ZERO, power);
      power = mulByte(power, xs[j] ?? 0);
    }
  });
  return Array.from({ length: m }, (_, t) => {
    let q = ZERO;
    for (let s = t + 1; s <= m; s++) q = add(q, mul(n[s] ?? ZERO, sums[s - t - 1] ?? ZERO));
    return q;
  });
}
