//! GF(2^192) modulo the pentanomial `x^192 + x^7 + x^2 + x + 1` (`docs/specs/sigma.md` section 1), in which a
//! threshold node splits its challenge among its children. Bit `i` is the coefficient of `x^i`; the 24-byte encoding
//! is little-endian, so byte `j` holds bits `8j .. 8j+7` (Ergo's `GF2_192`).

/// `x^7 + x^2 + x + 1`: `x^192` reduced.
const PENTANOMIAL: u64 = 0x87;

/// An element: three 64-bit words, least significant first.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Gf2_192([u64; 3]);

impl Gf2_192 {
    /// Zero.
    pub(crate) const ZERO: Self = Self([0; 3]);

    /// The element encoded by 24 little-endian bytes.
    pub(crate) fn from_bytes(bytes: &[u8; 24]) -> Self {
        let mut words = [0u64; 3];
        for (word, chunk) in words.iter_mut().zip(bytes.as_chunks::<8>().0) {
            *word = u64::from_le_bytes(*chunk);
        }
        Self(words)
    }

    /// The 24-byte little-endian encoding.
    pub(crate) fn to_bytes(self) -> [u8; 24] {
        let mut out = [0u8; 24];
        for (chunk, word) in out.as_chunks_mut::<8>().0.iter_mut().zip(self.0) {
            *chunk = word.to_le_bytes();
        }
        out
    }

    /// The element with value `b`: a point at which threshold children's challenges are evaluated, as a wide element
    /// (evaluation itself multiplies by the byte with [`Self::mul_byte`]).
    #[cfg(test)]
    pub(crate) fn from_byte(b: u8) -> Self {
        Self([u64::from(b), 0, 0])
    }

    /// Addition, which is subtraction: XOR.
    pub(crate) fn add(self, that: Self) -> Self {
        let [a0, a1, a2] = self.0;
        let [b0, b1, b2] = that.0;
        Self([a0 ^ b0, a1 ^ b1, a2 ^ b2])
    }

    /// Multiplication by `x`: shift left one bit, folding `x^192` back in as `x^7 + x^2 + x + 1`.
    fn times_x(self) -> Self {
        let [w0, w1, w2] = self.0;
        let carry = w2.wrapping_shr(63);
        Self([
            w0.wrapping_shl(1) ^ (0u64.wrapping_sub(carry) & PENTANOMIAL),
            w1.wrapping_shl(1) | w0.wrapping_shr(63),
            w2.wrapping_shl(1) | w1.wrapping_shr(63),
        ])
    }

    /// Bit `i` (`0..192`).
    #[cfg(test)]
    fn bit(self, i: u32) -> bool {
        let [w0, w1, w2] = self.0;
        let word = match i / 64 {
            0 => w0,
            1 => w1,
            _ => w2,
        };
        word.wrapping_shr(i % 64) & 1 == 1
    }

    /// Shift-and-add over the bits of `that`, from the highest: each step multiplies the accumulator by `x`. The
    /// verifier only ever multiplies by a byte ([`Self::mul_byte`]); this is the reference that path is tested against.
    #[cfg(test)]
    pub(crate) fn mul(self, that: Self) -> Self {
        (0..192u32).rev().fold(Self::ZERO, |acc, i| {
            let shifted = acc.times_x();
            if that.bit(i) { shifted.add(self) } else { shifted }
        })
    }

    /// The bits of `self` where `mask` has ones: an all-ones mask keeps the element, a zero mask clears it.
    fn masked(self, mask: u64) -> Self {
        let [w0, w1, w2] = self.0;
        Self([w0 & mask, w1 & mask, w2 & mask])
    }

    /// The same shift-and-add over only the 8 bits of `b`: the general multiply's first 184 steps shift a zero
    /// accumulator, so skipping them changes nothing. Always 8 steps, and each bit selects `self` by mask, not by
    /// branch.
    pub(crate) fn mul_byte(self, b: u8) -> Self {
        (0..8u32).rev().fold(Self::ZERO, |acc, i| {
            let mask = 0u64.wrapping_sub(u64::from(b).wrapping_shr(i) & 1);
            acc.times_x().add(self.masked(mask))
        })
    }
}

/// The polynomial with these coefficients (lowest degree first) at the point `x`, by Horner's rule.
pub(crate) fn evaluate(coefficients: &[Gf2_192], x: u8) -> Gf2_192 {
    coefficients.iter().rev().fold(Gf2_192::ZERO, |acc, c| acc.mul_byte(x).add(*c))
}

// ---- the prover's arithmetic (`sign`): general multiplication, inversion and interpolation

#[cfg(feature = "sign")]
impl Gf2_192 {
    /// One.
    pub(crate) const ONE: Self = Self([1, 0, 0]);

    /// Shift-and-add over the 192 bits of `that`, from the highest: each step multiplies the accumulator by `x` and
    /// adds `self` where the bit is set, selected by mask, not by branch, as the prover multiplies values derived from
    /// its secrets.
    pub(crate) fn times(self, that: Self) -> Self {
        that.0.iter().rev().fold(Self::ZERO, |acc, word| {
            (0..64u32).rev().fold(acc, |acc, i| {
                let mask = 0u64.wrapping_sub(word.wrapping_shr(i) & 1);
                acc.times_x().add(self.masked(mask))
            })
        })
    }

    /// The multiplicative inverse, `self^(2^192 − 2)`; zero has none and maps to zero. `2^192 − 2` is
    /// `2 + 4 + ... + 2^191`, so the power is the product of the squares `self^(2^i)` for `i` from 1 to 191.
    pub(crate) fn inverse(self) -> Self {
        let (_, power) = (1..192).fold((self, Self::ONE), |(square, power), _| {
            let square = square.times(square);
            (square, power.times(square))
        });
        power
    }
}

/// The coefficients, lowest first, of the polynomial of degree at most `points.len()` through `(0, at_zero)` and each
/// `(x, y)` of `points`: `points.len() + 1` of them, leading zeros kept, as a proof writes them (`docs/specs/sigma.md`
/// section 5). The `x` must be distinct and nonzero (a threshold's evaluation points, `1..=n`), so no denominator below
/// is zero.
///
/// Lagrange's form `Σ_j y_j / d_j · M(X) / (X + x_j)`, with `M(X) = Π_l (X + x_l)` over every point and
/// `d_j = Π_(l ≠ j) (x_j + x_l)`: in characteristic 2, minus is plus. Each quotient `M(X) / (X + x_j)` is a synthetic
/// division, and each factor `X + x_l` and difference `x_j + x_l` is a byte, so only the weights and their sum take
/// full multiplies (quadratically many). The denominators are inverted together, with one inversion.
#[cfg(feature = "sign")]
pub(crate) fn interpolate(at_zero: Gf2_192, points: &[(u8, Gf2_192)]) -> alloc::vec::Vec<Gf2_192> {
    let all: alloc::vec::Vec<(u8, Gf2_192)> = core::iter::once((0, at_zero)).chain(points.iter().copied()).collect();
    let master = all.iter().fold(alloc::vec![Gf2_192::ONE], |m, (x, _)| times_monomial(&m, *x));
    let denominators: alloc::vec::Vec<Gf2_192> = all
        .iter()
        .map(|(xj, _)| all.iter().filter(|(xl, _)| xl != xj).fold(Gf2_192::ONE, |d, (xl, _)| d.mul_byte(xj ^ xl)))
        .collect();
    let mut out = alloc::vec![Gf2_192::ZERO; all.len()];
    for ((xj, yj), inverse) in all.iter().zip(invert_all(&denominators)) {
        let weight = yj.times(inverse);
        // the quotient's coefficients from the top: q_(t−1) = M_t + x_j·q_t
        let mut q = Gf2_192::ZERO;
        for (o, m) in out.iter_mut().zip(master.iter().skip(1)).rev() {
            q = m.add(q.mul_byte(*xj));
            *o = o.add(weight.times(q));
        }
    }
    out
}

/// `p(X)·(X + r)`, lowest coefficient first.
#[cfg(feature = "sign")]
fn times_monomial(p: &[Gf2_192], r: u8) -> alloc::vec::Vec<Gf2_192> {
    let shifted = core::iter::once(Gf2_192::ZERO).chain(p.iter().copied());
    let scaled = p.iter().map(|c| c.mul_byte(r)).chain(core::iter::once(Gf2_192::ZERO));
    shifted.zip(scaled).map(|(a, b)| a.add(b)).collect()
}

/// Every inverse with one inversion (Montgomery's trick): the running products, then back down from the inverse of
/// their total. A zero among the values zeroes every inverse.
#[cfg(feature = "sign")]
fn invert_all(values: &[Gf2_192]) -> alloc::vec::Vec<Gf2_192> {
    // the product of the values before each
    let before: alloc::vec::Vec<Gf2_192> = values
        .iter()
        .scan(Gf2_192::ONE, |product, v| {
            let previous = *product;
            *product = product.times(*v);
            Some(previous)
        })
        .collect();
    // walking down, `inverse` is that of the values up to and including the current one
    let mut inverse = values.iter().fold(Gf2_192::ONE, |product, v| product.times(*v)).inverse();
    let mut out = alloc::vec![Gf2_192::ZERO; values.len()];
    for ((o, v), b) in out.iter_mut().zip(values).zip(&before).rev() {
        *o = inverse.times(*b);
        inverse = inverse.times(*v);
    }
    out
}

#[cfg(test)]
mod tests {
    #![allow(clippy::unwrap_used, clippy::indexing_slicing, reason = "tests fail by panicking")]

    use alloc::vec::Vec;

    use super::{Gf2_192, evaluate};

    fn x_pow(n: usize) -> Gf2_192 {
        let x = Gf2_192::from_byte(2);
        (0..n).fold(Gf2_192::from_byte(1), |p, _| p.mul(x))
    }

    #[test]
    fn x_192_reduces_by_the_pentanomial() {
        assert_eq!(x_pow(192), Gf2_192::from_byte(0x87));
        assert_eq!(x_pow(191).to_bytes()[23], 0x80);
    }

    #[test]
    fn bytes_round_trip_little_endian() {
        let bytes: [u8; 24] = core::array::from_fn(|i| u8::try_from(i * 7 + 1).unwrap());
        let e = Gf2_192::from_bytes(&bytes);
        assert_eq!(e.to_bytes(), bytes);
        assert_eq!(e.0[0] & 0xff, 1);
    }

    #[test]
    fn multiplication_commutes_and_distributes() {
        let a = Gf2_192::from_bytes(&core::array::from_fn(|i| u8::try_from(i * 31 % 256).unwrap()));
        let b = Gf2_192::from_bytes(&core::array::from_fn(|i| u8::try_from((i * 17 + 3) % 256).unwrap()));
        let c = Gf2_192::from_bytes(&[0xa5; 24]);
        assert_eq!(a.mul(b), b.mul(a));
        assert_eq!(a.mul(b.add(c)), a.mul(b).add(a.mul(c)));
        assert_eq!(a.mul(b).mul(c), a.mul(b.mul(c)));
    }

    /// Zero, one, `x^191`, the whole top byte, all ones, and a mixed element: the high ones carry into the reduction.
    fn fixed_elements() -> [Gf2_192; 6] {
        let mut x191 = [0u8; 24];
        x191[23] = 0x80;
        let mut top = [0u8; 24];
        top[23] = 0xff;
        [
            Gf2_192::ZERO,
            Gf2_192::from_byte(1),
            Gf2_192::from_bytes(&x191),
            Gf2_192::from_bytes(&top),
            Gf2_192::from_bytes(&[0xff; 24]),
            Gf2_192::from_bytes(&core::array::from_fn(|i| u8::try_from(i).unwrap().wrapping_mul(31).wrapping_add(7))),
        ]
    }

    /// A deterministic stream of pseudo-random elements (xorshift64).
    fn pseudo_random(seed: u64, count: usize) -> Vec<Gf2_192> {
        let mut state = seed;
        (0..count)
            .map(|_| {
                let mut word = || {
                    state ^= state.wrapping_shl(13);
                    state ^= state.wrapping_shr(7);
                    state ^= state.wrapping_shl(17);
                    state
                };
                Gf2_192([word(), word(), word()])
            })
            .collect()
    }

    #[test]
    fn multiplying_by_a_byte_equals_the_general_multiply_at_every_byte() {
        for a in fixed_elements().into_iter().chain(pseudo_random(0x9e37_79b9_7f4a_7c15, 32)) {
            for b in 0..=u8::MAX {
                assert_eq!(a.mul_byte(b), a.mul(Gf2_192::from_byte(b)), "{a:?} * {b}");
            }
        }
    }

    #[test]
    fn horner_by_bytes_equals_horner_by_the_general_multiply_at_every_point() {
        for n in 0..=8 {
            let coefficients = pseudo_random(0x2545_f491_4f6c_dd1d ^ u64::try_from(n).unwrap(), n);
            for x in 0..=u8::MAX {
                let reference =
                    coefficients.iter().rev().fold(Gf2_192::ZERO, |acc, c| acc.mul(Gf2_192::from_byte(x)).add(*c));
                assert_eq!(evaluate(&coefficients, x), reference, "degree {n} at {x}");
            }
        }
    }

    #[test]
    fn horner_evaluates_lowest_coefficient_first() {
        let c0 = Gf2_192::from_bytes(&[1; 24]);
        let c1 = Gf2_192::from_bytes(&[2; 24]);
        // Q(x) = c0 + c1·x; at 0 it is c0, at 1 it is c0 + c1
        assert_eq!(evaluate(&[c0, c1], 0), c0);
        assert_eq!(evaluate(&[c0, c1], 1), c0.add(c1));
        assert_eq!(evaluate(&[c0, c1], 3), c0.add(c1.mul(Gf2_192::from_byte(3))));
    }

    /// The prover's multiply, masked, is the branching reference's at every pair, and inverts every nonzero element.
    #[cfg(feature = "sign")]
    #[test]
    fn the_masked_multiply_is_the_reference_and_inverts() {
        let one = Gf2_192::from_byte(1);
        let elements: Vec<Gf2_192> =
            fixed_elements().into_iter().chain(pseudo_random(0x6a09_e667_f3bc_c908, 24)).collect();
        for a in &elements {
            for b in &elements {
                assert_eq!(a.times(*b), a.mul(*b), "{a:?} * {b:?}");
            }
            let expected = if *a == Gf2_192::ZERO { Gf2_192::ZERO } else { one };
            assert_eq!(a.times(a.inverse()), expected, "{a:?} inverted");
        }
        assert_eq!(Gf2_192::ZERO.inverse(), Gf2_192::ZERO);
    }

    /// The polynomial passes through every point, has one coefficient more than there are points besides zero, and
    /// keeps a leading zero (through `(0, c)` and `(x, c)`, it is the constant `c`).
    #[cfg(feature = "sign")]
    #[test]
    fn interpolation_passes_through_every_point_with_its_coefficients_counted() {
        use super::interpolate;
        for (n, seed) in [(0usize, 1u64), (1, 2), (2, 3), (5, 4), (8, 5), (254, 6)] {
            let values = pseudo_random(seed, n + 1);
            // the last n of the points 1..=255, as a threshold's simulated children can be
            let points: Vec<(u8, Gf2_192)> = (0..n).map(|i| (u8::try_from(255 - i).unwrap(), values[i + 1])).collect();
            let q = interpolate(values[0], &points);
            assert_eq!(q.len(), n + 1, "{n} points: coefficients");
            assert_eq!(evaluate(&q, 0), values[0], "{n} points: at zero");
            for (x, y) in &points {
                assert_eq!(evaluate(&q, *x), *y, "{n} points: at {x}");
            }
        }
        let c = Gf2_192::from_bytes(&[0x5a; 24]);
        assert_eq!(interpolate(c, &[(3, c)]), [c, Gf2_192::ZERO]);
        assert_eq!(interpolate(c, &[]), [c]);
    }
}
