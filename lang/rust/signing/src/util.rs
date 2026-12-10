//! Small byte helpers shared by the schemes: fixed-size splits, lengths, hashing.

use alloc::vec::Vec;

use dilf4s_core::hash::{Hasher, Sha256, Sha512};

use crate::error::{CryptoEncodingReason, CryptoError, CryptoKeyReason, CryptoSubject};

/// A size as an error holds it.
pub(crate) fn size(n: usize) -> u64 {
    u64::try_from(n).unwrap_or(u64::MAX)
}

/// `InvalidEncoding` of `subject`: `actual` bytes where it has `expected`.
pub(crate) fn width(subject: CryptoSubject, expected: usize, actual: usize) -> CryptoError {
    CryptoError::InvalidEncoding {
        subject,
        reason: CryptoEncodingReason::Width { expected: size(expected), actual: size(actual) },
    }
}

/// Exactly `N` bytes, or `InvalidEncoding` of `subject`.
pub(crate) fn exact<const N: usize>(subject: CryptoSubject, bytes: &[u8]) -> Result<[u8; N], CryptoError> {
    <[u8; N]>::try_from(bytes).map_err(|_| width(subject, N, bytes.len()))
}

/// `InvalidEncoding` of `subject` for the rule `reason`.
pub(crate) const fn malformed(subject: CryptoSubject, reason: CryptoEncodingReason) -> CryptoError {
    CryptoError::InvalidEncoding { subject, reason }
}

/// `InvalidKey` for the rule `reason`.
pub(crate) const fn invalid_key(reason: CryptoKeyReason) -> CryptoError {
    CryptoError::InvalidKey { reason }
}

/// The two 32-byte halves of 64 bytes.
pub(crate) fn halves(bytes: &[u8; 64]) -> ([u8; 32], [u8; 32]) {
    let (x, y) = bytes.split_at(32);
    let (mut a, mut b) = ([0u8; 32], [0u8; 32]);
    a.copy_from_slice(x);
    b.copy_from_slice(y);
    (a, b)
}

/// `a || b` as one array.
#[cfg(feature = "sign")]
pub(crate) fn join<const A: usize, const B: usize, const N: usize>(a: &[u8; A], b: &[u8; B]) -> [u8; N] {
    let mut out = [0u8; N];
    for (o, v) in out.iter_mut().zip(a.iter().chain(b.iter())) {
        *o = *v;
    }
    out
}

/// The concatenation of `parts`.
pub(crate) fn concat(parts: &[&[u8]]) -> Vec<u8> {
    let mut out = Vec::with_capacity(parts.iter().map(|p| p.len()).fold(0usize, usize::saturating_add));
    for p in parts {
        out.extend_from_slice(p);
    }
    out
}

pub(crate) fn sha512(parts: &[&[u8]]) -> [u8; 64] {
    Sha512::hash_parts(parts)
}

pub(crate) fn sha256(parts: &[&[u8]]) -> [u8; 32] {
    Sha256::hash_parts(parts)
}

/// `SHA-256(SHA-256(tag) || SHA-256(tag) || parts...)`, the BIP-340 tagged hash (`canonical-encoding.md` section 4).
pub(crate) fn tagged_sha256(tag: &[u8], parts: &[&[u8]]) -> [u8; 32] {
    let t = sha256(&[tag]);
    let mut all: Vec<&[u8]> = Vec::with_capacity(parts.len().saturating_add(2));
    all.push(&t);
    all.push(&t);
    all.extend_from_slice(parts);
    sha256(&all)
}

/// Whether the little-endian integer `a` is below the little-endian `bound` (variable time: public data only).
pub(crate) fn le_less_than(a: &[u8; 32], bound: &[u8; 32]) -> bool {
    a.iter().rev().cmp(bound.iter().rev()) == core::cmp::Ordering::Less
}

/// Whether the big-endian integer `a` is below the big-endian `bound` (variable time: public data only).
pub(crate) fn be_less_than(a: &[u8; 32], bound: &[u8; 32]) -> bool {
    a.as_slice() < bound.as_slice()
}

/// The field prime `p` of secp256k1, big-endian.
pub(crate) const SECP256K1_P: [u8; 32] = [
    0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
    0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xfe, 0xff, 0xff, 0xfc, 0x2f,
];

/// The order `L` of the ed25519 / ristretto255 prime-order group, little-endian.
pub(crate) const ED25519_L: [u8; 32] = [
    0xed, 0xd3, 0xf5, 0x5c, 0x1a, 0x63, 0x12, 0x58, 0xd6, 0x9c, 0xf7, 0xa2, 0xde, 0xf9, 0xde, 0x14, 0, 0, 0, 0, 0, 0,
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0x10,
];

/// `p = 2^255 - 19`, little-endian.
pub(crate) const ED25519_P: [u8; 32] = [
    0xed, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
    0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x7f,
];

/// The two `y` of the edwards25519 points with `x = 0`, `(0, 1)` and `(0, -1)`, little-endian.
pub(crate) const ED25519_X_ZERO_YS: [[u8; 32]; 2] = [
    [1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
    [
        0xec, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
        0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x7f,
    ],
];

/// Whether the `y` of an edwards25519 encoding (bit 255 cleared) is below `p`.
pub(crate) fn canonical_y(encoding: &[u8; 32]) -> bool {
    let mut y = *encoding;
    if let Some(last) = y.last_mut() {
        *last &= 0x7f;
    }
    le_less_than(&y, &ED25519_P)
}

/// Nonce hashes for the signers' zero-nonce seams: each reduces to zero mod L, which no input of SHA-512 is known to.
#[cfg(all(test, feature = "sign"))]
pub(crate) mod zero_nonce {
    use crate::error::{CryptoError, CryptoKeyReason};

    /// Zero itself.
    pub(crate) const fn zero(_: &[&[u8]]) -> [u8; 64] {
        [0; 64]
    }

    /// L, little-endian: not zero, but zero once reduced mod L, as every signer reduces its nonce.
    pub(crate) const fn order(_: &[&[u8]]) -> [u8; 64] {
        [
            0xed, 0xd3, 0xf5, 0x5c, 0x1a, 0x63, 0x12, 0x58, 0xd6, 0x9c, 0xf7, 0xa2, 0xde, 0xf9, 0xde, 0x14, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0x10, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0,
        ]
    }

    /// One: the smallest nonce, which signs.
    pub(crate) fn one(_: &[&[u8]]) -> [u8; 64] {
        let mut out = [0u8; 64];
        if let Some(first) = out.first_mut() {
            *first = 1;
        }
        out
    }

    /// Every signer's refusal of a zero nonce.
    pub(crate) const REFUSAL: CryptoError = CryptoError::InvalidKey { reason: CryptoKeyReason::ZeroNonce };
}
