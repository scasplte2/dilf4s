//! BN254's fields, groups and pairing off the zkVM, on arkworks' `ark-bn254`: the arithmetic under [`super`], which
//! keeps every encoding, check, refusal and their order.
//!
//! It gives the names and shapes of the part of `substrate-bn` that [`super`] uses, so the SP1 guest builds the same
//! [`super`] on SP1's patch of that crate (`target_os = "zkvm"`), whose field arithmetic runs on SP1's precompiles.
//!
//! Each function gives what `substrate-bn`'s gives for every argument, those [`super`]'s checks keep from it included: a
//! refusal made here alone would hide, natively, that [`super`] had lost the check the guest needs. The tests below hold
//! each function to that; `tests/zk_backends.rs` compares the operations built on them.

use alloc::vec::Vec;
use core::ops::{Add, Mul, Neg};

use ark_bn254::{Bn254, G1Affine, G1Projective, G2Affine, G2Projective};
use ark_ec::pairing::{Pairing, PairingOutput};
use ark_ec::{AffineRepr, CurveGroup};
use ark_ff::{AdditiveGroup, BigInt, PrimeField, Zero};

use arith::U256;

pub mod arith {
    /// A 256-bit integer: its two 128-bit limbs, least significant first.
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub struct U256(pub [u128; 2]);
}

/// Why bytes are not a field element.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FieldError {
    /// They are not 32 bytes.
    Width,
    /// The integer they encode is not below the base field's modulus.
    NotCanonical,
}

/// Why coordinates are not a group element.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum GroupError {
    /// They do not satisfy the curve's equation.
    NotOnCurve,
    /// The point is on the curve but not of order `r`.
    NotInSubgroup,
}

/// Arkworks' four 64-bit limbs of `x`, least significant first.
fn limbs(U256([low, high]): U256) -> BigInt<4> {
    let mut out = [0u64; 4];
    let (low, high) = (low.to_le_bytes(), high.to_le_bytes());
    for (o, b) in out.iter_mut().zip(low.as_chunks::<8>().0.iter().chain(high.as_chunks::<8>().0)) {
        *o = u64::from_le_bytes(*b);
    }
    BigInt(out)
}

/// 32 bytes, or refused for their width.
fn word(bytes: &[u8]) -> Result<&[u8; 32], FieldError> {
    bytes.try_into().map_err(|_| FieldError::Width)
}

/// An element of the base field.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Fq(ark_bn254::Fq);

impl Fq {
    /// An element from 32 bytes big-endian, never reduced.
    pub fn from_slice(bytes: &[u8]) -> Result<Self, FieldError> {
        let mut out = [0u64; 4];
        for (o, b) in out.iter_mut().zip(word(bytes)?.as_chunks::<8>().0.iter().rev()) {
            *o = u64::from_be_bytes(*b);
        }
        ark_bn254::Fq::from_bigint(BigInt(out)).map(Self).ok_or(FieldError::NotCanonical)
    }

    pub fn is_zero(&self) -> bool {
        self.0.is_zero()
    }

    pub fn into_u256(self) -> U256 {
        let BigInt([a, b, c, d]) = self.0.into_bigint();
        let join = |low: u64, high: u64| u128::from(low) | (u128::from(high) << 64);
        U256([join(a, b), join(c, d)])
    }
}

impl Neg for Fq {
    type Output = Self;

    fn neg(self) -> Self {
        Self(-self.0)
    }
}

/// An element of the quadratic extension.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Fq2(ark_bn254::Fq2);

impl Fq2 {
    /// `real + imaginary * i`.
    pub fn new(real: Fq, imaginary: Fq) -> Self {
        Self(ark_bn254::Fq2::new(real.0, imaginary.0))
    }

    pub fn is_zero(&self) -> bool {
        self.0.is_zero()
    }
}

/// A scalar.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Fr(ark_bn254::Fr);

impl Fr {
    /// A scalar from 32 bytes big-endian, reduced modulo `r`: whether it is below `r` is the caller's to check.
    pub fn from_slice(bytes: &[u8]) -> Result<Self, FieldError> {
        word(bytes).map(|w| Self(ark_bn254::Fr::from_be_bytes_mod_order(w)))
    }

    /// The scalar a point is multiplied by for any 256-bit `k`: `k mod r`.
    pub fn new_mul_factor(k: U256) -> Self {
        let BigInt(k) = limbs(k);
        let mut bytes = [0u8; 32];
        for (o, b) in bytes.iter_mut().zip(k.iter().flat_map(|limb| limb.to_le_bytes())) {
            *o = b;
        }
        Self(ark_bn254::Fr::from_le_bytes_mod_order(&bytes))
    }
}

/// A group with its identity.
pub trait Group {
    fn zero() -> Self;
    fn is_zero(&self) -> bool;
}

/// A point of G1, the identity included: opaque, made by [`super::decode_g1`] and by addition.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct G1(G1Projective);

impl Group for G1 {
    fn zero() -> Self {
        Self(G1Projective::ZERO)
    }

    fn is_zero(&self) -> bool {
        self.0.is_zero()
    }
}

impl Add for G1 {
    type Output = Self;

    fn add(self, other: Self) -> Self {
        Self(self.0 + other.0)
    }
}

impl Mul<Fr> for G1 {
    type Output = Self;

    fn mul(self, k: Fr) -> Self {
        Self(self.0 * k.0)
    }
}

/// A point of G2, the identity included: opaque, made by [`super::decode_g2`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct G2(G2Projective);

impl Group for G2 {
    fn zero() -> Self {
        Self(G2Projective::ZERO)
    }

    fn is_zero(&self) -> bool {
        self.0.is_zero()
    }
}

/// A finite point of G1 by its coordinates.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct AffineG1(G1Affine);

impl AffineG1 {
    /// The point `(x, y)`, on the curve (G1 is the whole curve, so it is then in the group). `(0, 0)`, which arkworks
    /// takes for the identity, is off it.
    pub fn new(x: Fq, y: Fq) -> Result<Self, GroupError> {
        let p = G1Affine::new_unchecked(x.0, y.0);
        if !p.is_zero() && p.is_on_curve() { Ok(Self(p)) } else { Err(GroupError::NotOnCurve) }
    }

    /// `p`'s coordinates; the identity has none.
    pub fn from_jacobian(p: G1) -> Option<Self> {
        if p.is_zero() { None } else { Some(Self(p.0.into_affine())) }
    }

    pub fn x(&self) -> Fq {
        Fq(self.0.x)
    }

    pub fn y(&self) -> Fq {
        Fq(self.0.y)
    }
}

impl From<AffineG1> for G1 {
    fn from(p: AffineG1) -> Self {
        Self(p.0.into_group())
    }
}

/// A finite point of G2 by its coordinates.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct AffineG2(G2Affine);

impl AffineG2 {
    /// The point `(x, y)`, on the twist, then in the order-`r` subgroup. `(0, 0)`, which arkworks takes for the
    /// identity, is off the twist.
    pub fn new(x: Fq2, y: Fq2) -> Result<Self, GroupError> {
        let p = G2Affine::new_unchecked(x.0, y.0);
        if p.is_zero() || !p.is_on_curve() {
            Err(GroupError::NotOnCurve)
        } else if !p.is_in_correct_subgroup_assuming_on_curve() {
            Err(GroupError::NotInSubgroup)
        } else {
            Ok(Self(p))
        }
    }
}

impl From<AffineG2> for G2 {
    fn from(p: AffineG2) -> Self {
        Self(p.0.into_group())
    }
}

/// A value of the pairing.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Gt(PairingOutput<Bn254>);

impl Gt {
    /// The pairing's neutral value (arkworks writes the group additively).
    pub fn one() -> Self {
        Self(PairingOutput::ZERO)
    }
}

/// The product of `e(p, q)` over the pairs, by one final exponentiation.
pub fn pairing_batch(pairs: &[(G1, G2)]) -> Gt {
    let (ps, qs): (Vec<G1Affine>, Vec<G2Affine>) =
        pairs.iter().map(|(p, q)| (p.0.into_affine(), q.0.into_affine())).unzip();
    Gt(Bn254::multi_pairing(ps, qs))
}

#[cfg(test)]
mod tests {
    #![allow(clippy::arithmetic_side_effects, reason = "a test's counts, and group operations")]

    use ark_ff::BigInteger;

    use super::*;

    /// A finite point's coordinates, as [`U256`]'s limbs.
    type Coordinates = [[u128; 2]; 2];

    /// Every function [`super::super`] calls, over one backend's names, each giving values both backends share.
    macro_rules! backend {
        ($name:ident, $($path:tt)+) => {
            mod $name {
                use $($path)+::{AffineG1, AffineG2, Fq, Fq2, Fr, G1, G2, Group, Gt, arith::U256, pairing_batch};

                use super::{Coordinates, GroupError};

                fn fq(x: &[u8]) -> Fq {
                    Fq::from_slice(x).unwrap()
                }

                fn refusal(e: $($path)+::GroupError) -> GroupError {
                    match e {
                        $($path)+::GroupError::NotOnCurve => GroupError::NotOnCurve,
                        $($path)+::GroupError::NotInSubgroup => GroupError::NotInSubgroup,
                    }
                }

                fn coordinates(p: G1) -> Option<Coordinates> {
                    assert_eq!(p.is_zero(), AffineG1::from_jacobian(p).is_none());
                    AffineG1::from_jacobian(p).map(|a| [a.x().into_u256().0, a.y().into_u256().0])
                }

                /// The generator, or its negation.
                fn generator(negated: bool) -> G1 {
                    let (one, two) = ([&[0; 31][..], &[1]].concat(), [&[0; 31][..], &[2]].concat());
                    AffineG1::new(fq(&one), if negated { -fq(&two) } else { fq(&two) }).map(G1::from).unwrap()
                }

                /// A base field element, its negation, and whether it is zero, alone and in the extension.
                pub fn base(bytes: &[u8]) -> Option<([u128; 2], [u128; 2], [bool; 3])> {
                    Fq::from_slice(bytes).ok().map(|x| {
                        let zero = fq(&[0; 32]);
                        let zeros = [x.is_zero(), Fq2::new(x, zero).is_zero(), Fq2::new(zero, x).is_zero()];
                        (x.into_u256().0, (-x).into_u256().0, zeros)
                    })
                }

                /// The generator times a scalar's bytes, if they are taken.
                pub fn scalar(bytes: &[u8]) -> Option<Option<Coordinates>> {
                    Fr::from_slice(bytes).ok().map(|k| coordinates(generator(false) * k))
                }

                /// The generator times a scalar's limbs.
                pub fn factor(limbs: [u128; 2]) -> Option<Coordinates> {
                    coordinates(generator(false) * Fr::new_mul_factor(U256(limbs)))
                }

                pub fn g1(x: &[u8], y: &[u8]) -> Result<Option<Coordinates>, GroupError> {
                    AffineG1::new(fq(x), fq(y)).map(|p| coordinates(p.into())).map_err(refusal)
                }

                /// Whether the point `(x0 + x1 i, y0 + y1 i)` is the identity.
                pub fn g2([x0, x1, y0, y1]: [&[u8]; 4]) -> Result<bool, GroupError> {
                    let p = AffineG2::new(Fq2::new(fq(x0), fq(x1)), Fq2::new(fq(y0), fq(y1)));
                    p.map(|p| G2::from(p).is_zero()).map_err(refusal)
                }

                /// The identity, the generator and its negation.
                fn points() -> [G1; 3] {
                    [G1::zero(), generator(false), generator(true)]
                }

                pub fn sum(i: usize, j: usize) -> Option<Coordinates> {
                    coordinates(points()[i] + points()[j])
                }

                /// The identity times a scalar.
                pub fn of_identity(bytes: &[u8]) -> Option<Coordinates> {
                    coordinates(G1::zero() * Fr::from_slice(bytes).unwrap())
                }

                /// Whether the product is one of pairs of a point above and the identity or `h`.
                pub fn product(pairs: &[(usize, bool)], [x0, x1, y0, y1]: [&[u8]; 4]) -> bool {
                    let h = AffineG2::new(Fq2::new(fq(x0), fq(x1)), Fq2::new(fq(y0), fq(y1))).map(G2::from).unwrap();
                    assert!(G2::zero().is_zero());
                    let pairs: alloc::vec::Vec<_> =
                        pairs.iter().map(|(p, q)| (points()[*p], if *q { h } else { G2::zero() })).collect();
                    pairing_batch(&pairs) == Gt::one()
                }
            }
        };
    }

    backend!(arkworks, crate::zk::curve);
    backend!(substrate, bn);

    fn be(x: BigInt<4>) -> [u8; 32] {
        x.to_bytes_be().try_into().unwrap()
    }

    fn plus_one(mut x: BigInt<4>) -> [u8; 32] {
        assert!(!x.add_with_carry(&BigInt::from(1u64)));
        be(x)
    }

    fn less_one(mut x: BigInt<4>) -> [u8; 32] {
        assert!(!x.sub_with_borrow(&BigInt::from(1u64)));
        be(x)
    }

    /// Zero, one, both moduli and their neighbours, and the largest word.
    fn edges() -> [[u8; 32]; 9] {
        let (p, r) = (ark_bn254::Fq::MODULUS, ark_bn254::Fr::MODULUS);
        [[0; 32], be(BigInt::from(1u64)), less_one(r), be(r), plus_one(r), less_one(p), be(p), plus_one(p), [0xff; 32]]
    }

    fn generator_g2() -> [[u8; 32]; 4] {
        let (x, y) = G2Affine::generator().xy().unwrap();
        [x.c0, x.c1, y.c0, y.c1].map(|c| be(c.into_bigint()))
    }

    fn slices(words: &[[u8; 32]; 4]) -> [&[u8]; 4] {
        words.each_ref().map(<[u8; 32]>::as_slice)
    }

    #[test]
    fn field_elements_and_scalars() {
        let mut taken = [0; 2];
        for bytes in edges().iter().map(<[u8; 32]>::as_slice).chain([&[][..], &[0; 31], &[0; 33], &[0; 64]]) {
            assert_eq!(arkworks::base(bytes), substrate::base(bytes), "{bytes:?}");
            assert_eq!(arkworks::scalar(bytes), substrate::scalar(bytes), "{bytes:?}");
            taken[0] += u32::from(arkworks::base(bytes).is_some());
            taken[1] += u32::from(arkworks::scalar(bytes).is_some());
        }
        // a base field element is refused from `p`, and a scalar for its width alone
        assert_eq!(taken, [6, 9]);
        // a scalar at `r` is zero, one past it is one
        let [_, one, _, r, past, ..] = edges();
        assert_eq!(arkworks::scalar(&r), Some(None));
        assert_eq!(arkworks::scalar(&past), arkworks::scalar(&one));
        for bytes in edges() {
            let [high, low] = [0, 16].map(|i| u128::from_be_bytes(bytes[i..i + 16].try_into().unwrap()));
            assert_eq!(arkworks::factor([low, high]), substrate::factor([low, high]), "{bytes:?}");
            assert_eq!(Some(arkworks::factor([low, high])), arkworks::scalar(&bytes), "{bytes:?}");
            assert_eq!(arkworks::of_identity(&bytes), None);
            assert_eq!(substrate::of_identity(&bytes), None);
        }
    }

    #[test]
    fn field_refusals() {
        for width in [0, 31, 33, 64] {
            assert_eq!(Fq::from_slice(&[0; 64][..width]), Err(FieldError::Width), "{width}");
            assert_eq!(Fr::from_slice(&[0; 64][..width]), Err(FieldError::Width), "{width}");
        }
        for bytes in [be(ark_bn254::Fq::MODULUS), [0xff; 32]] {
            assert_eq!(Fq::from_slice(&bytes), Err(FieldError::NotCanonical), "{bytes:?}");
        }
    }

    #[test]
    fn finite_points() {
        let small = [0u64, 1, 2, 3].map(|n| be(BigInt::from(n)));
        let mut on = 0;
        for x in &small {
            for y in small.iter().chain([&less_one(ark_bn254::Fq::MODULUS)]) {
                let point = arkworks::g1(x, y);
                assert_eq!(point, substrate::g1(x, y), "{x:?} {y:?}");
                on += u32::from(point.is_ok());
            }
        }
        // `(1, 2)` alone of the 20; `(0, 0)` is no finite point
        assert_eq!(on, 1);
        assert_eq!(arkworks::g1(&small[0], &small[0]), Err(GroupError::NotOnCurve));

        let zero = [[0; 32]; 4];
        let generator = generator_g2();
        let mut off = generator;
        off[3] = small[1];
        // the least `x` whose point of the twist is outside the subgroup
        let outside = (0u64..)
            .find_map(|n| {
                G2Affine::get_point_from_x_unchecked(ark_bn254::Fq2::new(n.into(), ark_bn254::Fq::ZERO), false)
            })
            .and_then(|p| p.xy())
            .map(|(x, y)| [x.c0, x.c1, y.c0, y.c1].map(|c| be(c.into_bigint())))
            .unwrap();
        for (point, expected) in [
            (zero, Err(GroupError::NotOnCurve)),
            (generator, Ok(false)),
            (off, Err(GroupError::NotOnCurve)),
            (outside, Err(GroupError::NotInSubgroup)),
        ] {
            assert_eq!(arkworks::g2(slices(&point)), expected);
            assert_eq!(substrate::g2(slices(&point)), expected);
        }
    }

    #[test]
    fn sums_and_products() {
        for (i, j) in (0..3).flat_map(|i| (0..3).map(move |j| (i, j))) {
            assert_eq!(arkworks::sum(i, j), substrate::sum(i, j), "{i} + {j}");
        }
        let h = generator_g2();
        let pairs: Vec<(usize, bool)> = (0..3).flat_map(|p| [(p, false), (p, true)]).collect();
        let mut products: Vec<Vec<(usize, bool)>> = pairs.iter().map(|p| [*p].to_vec()).collect();
        products.extend(pairs.iter().flat_map(|p| pairs.iter().map(|q| [*p, *q].to_vec())));
        products.push(Vec::new());
        let mut ones = 0;
        for product in &products {
            let one = arkworks::product(product, slices(&h));
            assert_eq!(one, substrate::product(product, slices(&h)), "{product:?}");
            ones += u32::from(one);
        }
        // none; 4 single pairs hold an identity, as do both of 16 double ones; and `e(G, H) e(-G, H)`, either way about
        assert_eq!((products.len(), ones), (43, 1 + 4 + 16 + 2));
    }
}
