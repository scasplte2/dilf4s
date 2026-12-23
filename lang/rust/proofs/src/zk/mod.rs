//! BN254 (`alt_bn128`) group operations on exact-width bytes, byte-compatible with the EVM precompiles (EIP-196/197,
//! docs/specs/zk.md §1), and Groth16 verification ([`groth16`], §2).
//!
//! - **Field elements** are 32 bytes big-endian and must be below `p`; a value `>= p` is malformed, never reduced.
//! - **G1** is `x || y`, 64 bytes; `(0, 0)` is the identity; any other point must be on `y^2 = x^3 + 3`.
//! - **G2** is `x.imag || x.real || y.imag || y.real`, 128 bytes; all zeros is the identity; any other point must be on
//!   the twist and in the order-`r` subgroup.
//!
//! A wrong length or a non-canonical coordinate is [`ZkError::Malformed`]; a point off the curve or twist, or outside
//! the subgroup, is [`ZkError::InvalidPoint`]. **Public data only**: the arithmetic is variable time.

use alloc::vec::Vec;

#[cfg(target_os = "zkvm")]
use bn as curve;
use curve::{AffineG1, AffineG2, Fq, Fq2, Fr, Group, Gt};
/// A point of G1 or of G2, as [`decode_g1`] and [`decode_g2`] give it and [`encode_g1`] takes it.
///
/// These are this crate's names for them on every target, and no other crate's type natively: `decode_g1`, `decode_g2`
/// and `encode_g1` had `substrate-bn`'s own `G1` and `G2` in their signatures, and a caller that named those names these.
/// In the SP1 guest (`target_os = "zkvm"`) they are still the points of SP1's patch of that crate. Code for both targets
/// uses what both have: `Copy`, `Debug` and `Eq`, and `+` on `G1` alone.
pub use curve::{G1, G2};

#[cfg(not(target_os = "zkvm"))]
mod curve;
pub mod groth16;

/// A G1 point's width.
pub const G1_BYTES: usize = 64;
/// A G2 point's width.
pub const G2_BYTES: usize = 128;
/// A field element's or scalar's width.
pub const WORD_BYTES: usize = 32;

/// Why a BN254 operation refused its input: a wrong length or a coordinate not below `p` (`Malformed`), or a point off
/// the curve or twist, or a G2 point outside the order-`r` subgroup (`InvalidPoint`). Generated from
/// `shared/schemas/crypto-errors.cddl`.
pub use dilf4s_core::generated::crypto_errors::{
    ZkCoordinate, ZkEncoding, ZkError, ZkErrorKind, ZkGroup, ZkMalformedReason, ZkOperation, ZkPointReason,
};

/// A length as an error holds it.
pub(crate) fn width(n: usize) -> u64 {
    u64::try_from(n).unwrap_or(u64::MAX)
}

/// `Malformed`: `encoding` is `actual` bytes where it is `expected`.
fn wrong_width(encoding: ZkEncoding, expected: usize, actual: usize) -> ZkError {
    ZkError::Malformed {
        reason: ZkMalformedReason::Width { encoding, expected: width(expected), actual: width(actual) },
    }
}

const fn invalid(reason: ZkPointReason) -> ZkError {
    ZkError::InvalidPoint { reason }
}

fn exact<const N: usize>(bytes: &[u8], encoding: ZkEncoding) -> Result<&[u8; N], ZkError> {
    bytes.try_into().map_err(|_| wrong_width(encoding, N, bytes.len()))
}

/// An argument's width, from its length alone.
fn sized(actual: usize, expected: usize, encoding: ZkEncoding) -> Result<(), ZkError> {
    if actual == expected { Ok(()) } else { Err(wrong_width(encoding, expected, actual)) }
}

/// [`add`]'s widths from the arguments' lengths alone, in its order (zk.md section 1): a binding that copies its
/// arguments measures them with this first, so a refusal of a width copies nothing.
pub fn add_widths(a: usize, b: usize) -> Result<(), ZkError> {
    sized(a, G1_BYTES, ZkEncoding::G1Point).and_then(|()| sized(b, G1_BYTES, ZkEncoding::G1Point))
}

/// [`mul`]'s widths from the arguments' lengths alone, in its order: the point's, then the scalar's.
pub fn mul_widths(p: usize, k: usize) -> Result<(), ZkError> {
    sized(p, G1_BYTES, ZkEncoding::G1Point).and_then(|()| sized(k, WORD_BYTES, ZkEncoding::Scalar))
}

/// [`pairing`]'s widths from each pair's lengths alone, in its order: each pair's G1 point, then its G2 point.
pub fn pairing_widths(pairs: impl IntoIterator<Item = (usize, usize)>) -> Result<(), ZkError> {
    pairs.into_iter().try_for_each(|(a, b)| {
        sized(a, G1_BYTES, ZkEncoding::G1Point).and_then(|()| sized(b, G2_BYTES, ZkEncoding::G2Point))
    })
}

/// The four 32-byte words of a 128-byte G2 encoding, or the two of a 64-byte G1 encoding.
fn words<const N: usize, const W: usize>(bytes: &[u8; N]) -> [&[u8; WORD_BYTES]; W] {
    let mut out = [&[0u8; WORD_BYTES]; W];
    for (o, c) in out.iter_mut().zip(bytes.as_chunks::<WORD_BYTES>().0) {
        *o = c;
    }
    out
}

fn field(word: &[u8; WORD_BYTES], coordinate: ZkCoordinate) -> Result<Fq, ZkError> {
    Fq::from_slice(word).map_err(|_| ZkError::Malformed { reason: ZkMalformedReason::NonCanonical { coordinate } })
}

/// A field element's canonical 32 bytes, from its two 128-bit limbs (least significant first).
fn to_word(x: Fq) -> [u8; WORD_BYTES] {
    let curve::arith::U256([low, high]) = x.into_u256();
    let mut out = [0u8; WORD_BYTES];
    for (o, b) in out.iter_mut().zip(high.to_be_bytes().into_iter().chain(low.to_be_bytes())) {
        *o = b;
    }
    out
}

/// A G1 point from its 64 bytes.
pub fn decode_g1(bytes: &[u8]) -> Result<G1, ZkError> {
    g1_of(exact::<G1_BYTES>(bytes, ZkEncoding::G1Point)?)
}

/// A G1 point from bytes of its width: its coordinates canonical, then on the curve.
fn g1_of(bytes: &[u8; G1_BYTES]) -> Result<G1, ZkError> {
    let [x, y] = words::<G1_BYTES, 2>(bytes);
    let (x, y) = (field(x, ZkCoordinate::G1X)?, field(y, ZkCoordinate::G1Y)?);
    if x.is_zero() && y.is_zero() {
        Ok(G1::zero())
    } else {
        AffineG1::new(x, y).map(Into::into).map_err(|_| invalid(ZkPointReason::NotOnCurve { group: ZkGroup::G1 }))
    }
}

/// A G2 point from its 128 bytes (EIP-197 order).
pub fn decode_g2(bytes: &[u8]) -> Result<G2, ZkError> {
    g2_of(exact::<G2_BYTES>(bytes, ZkEncoding::G2Point)?)
}

/// A G2 point from bytes of its width: its coordinates canonical, then on the twist, then in the subgroup.
fn g2_of(bytes: &[u8; G2_BYTES]) -> Result<G2, ZkError> {
    let [xi, xr, yi, yr] = words::<G2_BYTES, 4>(bytes);
    let (xi, xr, yi, yr) = (
        field(xi, ZkCoordinate::G2XImag)?,
        field(xr, ZkCoordinate::G2XReal)?,
        field(yi, ZkCoordinate::G2YImag)?,
        field(yr, ZkCoordinate::G2YReal)?,
    );
    let (x, y) = (Fq2::new(xr, xi), Fq2::new(yr, yi));
    if x.is_zero() && y.is_zero() {
        Ok(G2::zero())
    } else {
        AffineG2::new(x, y).map(Into::into).map_err(|e| match e {
            curve::GroupError::NotOnCurve => invalid(ZkPointReason::NotOnCurve { group: ZkGroup::G2 }),
            curve::GroupError::NotInSubgroup => invalid(ZkPointReason::NotInSubgroup),
            // SP1's patch of the crate, which only the guest's workspace builds (for the zkVM), adds a refusal of its
            // precompiles' byte inputs that `AffineG2::new` never gives: its two field elements' only refusals are the
            // two above
            #[cfg(target_os = "zkvm")]
            curve::GroupError::InvalidInputLength => invalid(ZkPointReason::NotOnCurve { group: ZkGroup::G2 }),
        })
    }
}

/// A G1 point's 64 bytes; the identity is all zeros.
pub fn encode_g1(p: G1) -> [u8; G1_BYTES] {
    let mut out = [0u8; G1_BYTES];
    if let Some(a) = AffineG1::from_jacobian(p) {
        for (o, b) in out.iter_mut().zip(to_word(a.x()).into_iter().chain(to_word(a.y()))) {
            *o = b;
        }
    }
    out
}

/// `a + b`. Both widths are checked before either point is decoded (zk.md section 1).
pub fn add(a: &[u8], b: &[u8]) -> Result<[u8; G1_BYTES], ZkError> {
    let (a, b) = (exact::<G1_BYTES>(a, ZkEncoding::G1Point)?, exact::<G1_BYTES>(b, ZkEncoding::G1Point)?);
    let (p, q) = (g1_of(a)?, g1_of(b)?);
    Ok(encode_g1(p + q))
}

/// `k * p`, for any 256-bit `k` (G1 has prime order `r`, so this is `(k mod r) * p`). Both widths are checked before
/// the point is decoded (zk.md section 1).
pub fn mul(p: &[u8], k: &[u8]) -> Result<[u8; G1_BYTES], ZkError> {
    let (p, k) = (exact::<G1_BYTES>(p, ZkEncoding::G1Point)?, exact::<WORD_BYTES>(k, ZkEncoding::Scalar)?);
    let point = g1_of(p)?;
    Ok(encode_g1(point * Fr::new_mul_factor(scalar_of(k))))
}

/// A 32-byte big-endian scalar as the library's 256-bit integer (two 128-bit limbs, least significant first).
fn scalar_of(k: &[u8; WORD_BYTES]) -> curve::arith::U256 {
    let mut limbs = [0u128; 2];
    for (limb, half) in limbs.iter_mut().zip(k.as_chunks::<16>().0) {
        *limb = u128::from_be_bytes(*half);
    }
    let [high, low] = limbs;
    curve::arith::U256([low, high])
}

/// Whether the product of `e(g1, g2)` over the pairs is one; no pairs is true. Every pair's widths are checked, in
/// order, before any point is decoded; then every point is decoded and checked, in order, before any pairing is
/// computed (zk.md section 1).
pub fn pairing(pairs: &[(&[u8], &[u8])]) -> Result<bool, ZkError> {
    let sized = pairs
        .iter()
        .map(|(a, b)| Ok((exact::<G1_BYTES>(a, ZkEncoding::G1Point)?, exact::<G2_BYTES>(b, ZkEncoding::G2Point)?)))
        .collect::<Result<Vec<_>, ZkError>>()?;
    let points = sized.into_iter().map(|(a, b)| Ok((g1_of(a)?, g2_of(b)?))).collect::<Result<Vec<_>, ZkError>>()?;
    // e(O, Q) = e(P, O) = 1, so pairs with an identity drop out of the product
    let live: Vec<(G1, G2)> = points.into_iter().filter(|(p, q)| !p.is_zero() && !q.is_zero()).collect();
    Ok(live.is_empty() || curve::pairing_batch(&live) == Gt::one())
}
