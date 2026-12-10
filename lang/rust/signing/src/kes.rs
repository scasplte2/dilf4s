//! Key-evolving signatures (`kes.md`): the dilf4s sum and product compositions over any hash with at least 32 bytes
//! of output ([`KesSum`], [`KesProduct`]), and Cardano's `SumKES Blake2b_256` ([`CardanoSumKes`]).
//!
//! Verification returns `bool`; malformed sizes and out-of-range periods are [`KesError`]s. Key generation,
//! evolution, signing and loading need the `sign` feature; an operation that signs with a leaf refuses as
//! `KesRefusal` (the scheme's own refusal, or the leaf signer's).

use alloc::vec::Vec;

use dilf4s_core::hash::HashAlgorithm;

use crate::ed25519;
use crate::error::{KesError, KesMalformedReason, KesSubject};

#[cfg(feature = "sign")]
const SEED_TAG: &str = "dilf4s/kes/seed/v1";
const LEAF_TAG: &str = "dilf4s/kes/leaf/v1";
const NODE_TAG: &str = "dilf4s/kes/node/v1";
const PRODUCT_TAG: &str = "dilf4s/kes/product/v1";

/// The largest sum-tree height (and super + sub height of a product).
pub const MAX_HEIGHT: u32 = dilf4s_core::generated::limits::as_u32::KES_MAX_HEIGHT;

/// `taggedHash_H(tag, parts...) = H(H(tag) || H(tag) || parts...)` (`canonical-encoding.md` section 4).
fn tagged(hash: HashAlgorithm, tag: &str, parts: &[&[u8]]) -> Vec<u8> {
    let t = hash.digest(tag.as_bytes());
    let mut all: Vec<&[u8]> = Vec::with_capacity(parts.len().saturating_add(2));
    all.push(&t);
    all.push(&t);
    all.extend_from_slice(parts);
    hash.hash_parts(&all)
}

/// `2^(d-1)`, the periods of each half of a height-`d` tree (`d >= 1`).
fn half(d: u32) -> u64 {
    1u64.checked_shl(d.saturating_sub(1)).unwrap_or(0)
}

/// `2^h`.
fn periods(h: u32) -> u64 {
    1u64.checked_shl(h).unwrap_or(0)
}

fn bit(period: u64, level: u32) -> bool {
    period.checked_shr(level).is_some_and(|p| p & 1 == 1)
}

/// A length as an error holds it.
fn width(n: usize) -> u64 {
    u64::try_from(n).unwrap_or(u64::MAX)
}

/// `Malformed`: `subject` is `actual` bytes where these parameters' is `expected`.
fn malformed(subject: KesSubject, expected: usize, actual: usize) -> KesError {
    KesError::Malformed {
        reason: KesMalformedReason::Width { subject, expected: width(expected), actual: width(actual) },
    }
}

/// A caller's period (a signed 64-bit integer, the reference's `Long`) within `[first, total)`, as the key's, or
/// `PeriodOutOfRange` naming it as given.
fn period_in(period: i64, first: u64, total: u64) -> Result<u64, KesError> {
    u64::try_from(period).ok().filter(|p| *p >= first && *p < total).ok_or(KesError::PeriodOutOfRange {
        period,
        first,
        total,
    })
}

/// A caller's period within `[0, total)`.
fn check_period(period: i64, total: u64) -> Result<u64, KesError> {
    period_in(period, 0, total)
}

/// The Merkle-tree algorithms over one hash, shared by the sum and product compositions.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Ops {
    hash: HashAlgorithm,
}

impl Ops {
    fn n(self) -> usize {
        self.hash.output_size()
    }

    fn leaf(self, vk: &[u8]) -> Vec<u8> {
        tagged(self.hash, LEAF_TAG, &[vk])
    }

    fn node(self, l: &[u8], r: &[u8]) -> Vec<u8> {
        tagged(self.hash, NODE_TAG, &[l, r])
    }

    fn product_message(self, sub_root: &[u8]) -> Vec<u8> {
        tagged(self.hash, PRODUCT_TAG, &[sub_root])
    }

    fn signature_length(self, d: u32) -> usize {
        self.n().saturating_mul(usize::try_from(d).unwrap_or(usize::MAX)).saturating_add(96)
    }

    /// `vk_leaf || sig || w_0 .. w_{h-1}` against the root at `period`.
    fn verify(self, root: &[u8], d: u32, period: u64, message: &[u8], signature: &[u8]) -> bool {
        if signature.len() != self.signature_length(d) || period >= periods(d) {
            return false;
        }
        let (head, witnesses) = signature.split_at(96);
        let (vk, leaf_sig) = head.split_at(32);
        let computed = witnesses.chunks(self.n()).zip(0u32..).fold(self.leaf(vk), |acc, (w, level)| {
            if bit(period, level) { self.node(w, &acc) } else { self.node(&acc, w) }
        });
        computed == root && ed25519::verify_bytes(vk, message, leaf_sig) == Ok(true)
    }
}

fn hash_ok(hash: HashAlgorithm) -> Result<(), KesError> {
    if hash.output_size() >= 32 {
        Ok(())
    } else {
        Err(KesError::Malformed {
            reason: KesMalformedReason::HashOutput { output_size: width(hash.output_size()), minimum: 32 },
        })
    }
}

/// The dilf4s sum composition over a hash: `2^height` periods, signatures `vk || Ed25519 sig || Merkle path`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct KesSum {
    ops: Ops,
    height: u32,
}

impl KesSum {
    /// The composition of `height` (at most 30) over `hash` (at least 32 bytes of output).
    pub fn new(hash: HashAlgorithm, height: u32) -> Result<Self, KesError> {
        hash_ok(hash)?;
        if height > MAX_HEIGHT {
            return Err(KesError::Malformed {
                reason: KesMalformedReason::Height { actual: i64::from(height), max: MAX_HEIGHT },
            });
        }
        Ok(Self { ops: Ops { hash }, height })
    }

    /// The height.
    pub const fn height(&self) -> u32 {
        self.height
    }

    /// `2^height`.
    pub fn total_periods(&self) -> u64 {
        periods(self.height)
    }

    /// The verifying key length (the hash's output size).
    pub fn verifying_key_length(&self) -> usize {
        self.ops.n()
    }

    /// `96 + n h`.
    pub fn signature_length(&self) -> usize {
        self.ops.signature_length(self.height)
    }

    /// `64 + (32 + 2n) h`.
    pub fn key_length(&self) -> usize {
        encoded_length(self.ops, self.height)
    }

    /// Verification of `signature` on `message` at `period` under the root `vk`.
    pub fn verify(&self, vk: &[u8], period: i64, message: &[u8], signature: &[u8]) -> Result<bool, KesError> {
        if vk.len() != self.ops.n() {
            return Err(malformed(KesSubject::VerifyingKey, self.ops.n(), vk.len()));
        }
        if signature.len() != self.signature_length() {
            return Err(malformed(KesSubject::Signature, self.signature_length(), signature.len()));
        }
        let period = check_period(period, self.total_periods())?;
        Ok(self.ops.verify(vk, self.height, period, message, signature))
    }
}

fn encoded_length(ops: Ops, d: u32) -> usize {
    ops.n()
        .saturating_mul(2)
        .saturating_add(32)
        .saturating_mul(usize::try_from(d).unwrap_or(usize::MAX))
        .saturating_add(64)
}

/// The dilf4s product composition: a super sum tree of height `hs` certifies `2^hs` successive sub trees of height
/// `hb`, for `2^(hs + hb)` periods. Signatures are `superSig || subRoot || subSig`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct KesProduct {
    ops: Ops,
    super_height: u32,
    sub_height: u32,
}

impl KesProduct {
    /// The composition of a super tree of `super_height` and sub trees of `sub_height` (summing to at most 30) over
    /// `hash` (at least 32 bytes of output).
    pub fn new(hash: HashAlgorithm, super_height: u32, sub_height: u32) -> Result<Self, KesError> {
        hash_ok(hash)?;
        if super_height.saturating_add(sub_height) > MAX_HEIGHT {
            return Err(KesError::Malformed {
                reason: KesMalformedReason::Heights {
                    super_height: i64::from(super_height),
                    sub_height: i64::from(sub_height),
                    max: MAX_HEIGHT,
                },
            });
        }
        Ok(Self { ops: Ops { hash }, super_height, sub_height })
    }

    /// `2^(hs + hb)`.
    pub fn total_periods(&self) -> u64 {
        periods(self.super_height.saturating_add(self.sub_height))
    }

    fn sub_periods(&self) -> u64 {
        periods(self.sub_height)
    }

    /// The verifying key length (the hash's output size).
    pub fn verifying_key_length(&self) -> usize {
        self.ops.n()
    }

    /// `superSig || subRoot || subSig`.
    pub fn signature_length(&self) -> usize {
        self.ops
            .signature_length(self.super_height)
            .saturating_add(self.ops.n())
            .saturating_add(self.ops.signature_length(self.sub_height))
    }

    /// `super tree || sub tree || chain seed (32) || superSig`.
    pub fn key_length(&self) -> usize {
        encoded_length(self.ops, self.super_height)
            .saturating_add(encoded_length(self.ops, self.sub_height))
            .saturating_add(32)
            .saturating_add(self.ops.signature_length(self.super_height))
    }

    /// Verification: `superSig` over `productHash(subRoot)` at `t_sup` under `vk`, then `subSig` over the message at
    /// `t_sub` under `subRoot`.
    pub fn verify(&self, vk: &[u8], period: i64, message: &[u8], signature: &[u8]) -> Result<bool, KesError> {
        if vk.len() != self.ops.n() {
            return Err(malformed(KesSubject::VerifyingKey, self.ops.n(), vk.len()));
        }
        if signature.len() != self.signature_length() {
            return Err(malformed(KesSubject::Signature, self.signature_length(), signature.len()));
        }
        let period = check_period(period, self.total_periods())?;
        let (super_sig, rest) = signature.split_at(self.ops.signature_length(self.super_height));
        let (sub_root, sub_sig) = rest.split_at(self.ops.n());
        let t_sup = period.checked_shr(self.sub_height).unwrap_or(0);
        let t_sub = period.checked_rem(self.sub_periods()).unwrap_or(0);
        Ok(self.ops.verify(vk, self.super_height, t_sup, &self.ops.product_message(sub_root), super_sig)
            && self.ops.verify(sub_root, self.sub_height, t_sub, message, sub_sig))
    }
}

/// Cardano's `SumKES Blake2b_256 (... (SingleKES Ed25519DSIGN))` of depth 0 to 7 (`Sum6KES` is the Praos hot key).
/// Leaves verify under libsodium's Ed25519 rule, as cardano-node does.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CardanoSumKes {
    depth: u32,
}

/// `Blake2b-256`.
fn blake(parts: &[&[u8]]) -> Vec<u8> {
    HashAlgorithm::Blake2b256.hash_parts(parts)
}

impl CardanoSumKes {
    /// `Sum6KES`, the Praos hot key: 64 periods, 448-byte signatures and 608-byte keys.
    pub const SUM6: Self = Self { depth: 6 };

    /// The greatest depth: `Sum7KES`.
    pub const MAX_DEPTH: u32 = dilf4s_core::generated::limits::as_u32::CARDANO_KES_MAX_DEPTH;

    /// `SumKES` of `depth` 0 to [`Self::MAX_DEPTH`].
    pub fn new(depth: u32) -> Result<Self, KesError> {
        if depth <= Self::MAX_DEPTH {
            Ok(Self { depth })
        } else {
            Err(KesError::Malformed {
                reason: KesMalformedReason::Depth { actual: i64::from(depth), max: Self::MAX_DEPTH },
            })
        }
    }

    /// The depth.
    pub const fn depth(&self) -> u32 {
        self.depth
    }

    /// `2^depth`.
    pub fn total_periods(&self) -> u64 {
        periods(self.depth)
    }

    /// `64 + 64 d`.
    pub fn signature_length(&self) -> usize {
        cardano_sig_len(self.depth)
    }

    /// `32 + 96 d`.
    pub fn signing_key_length(&self) -> usize {
        cardano_sk_len(self.depth)
    }

    /// Verification of `signature` by the root key `vk` at `period` (`verifyKES`).
    pub fn verify(&self, vk: &[u8], period: i64, message: &[u8], signature: &[u8]) -> Result<bool, KesError> {
        if vk.len() != 32 {
            return Err(malformed(KesSubject::VerifyingKey, 32, vk.len()));
        }
        if signature.len() != self.signature_length() {
            return Err(malformed(KesSubject::Signature, self.signature_length(), signature.len()));
        }
        let period = check_period(period, self.total_periods())?;
        Ok(cardano_verify(vk, self.depth, period, message, signature))
    }
}

fn cardano_sig_len(d: u32) -> usize {
    usize::try_from(d).unwrap_or(usize::MAX).saturating_mul(64).saturating_add(64)
}

fn cardano_sk_len(d: u32) -> usize {
    usize::try_from(d).unwrap_or(usize::MAX).saturating_mul(96).saturating_add(32)
}

/// `sigma || vk0 || vk1`, recursively; the leaf under libsodium's rule.
fn cardano_verify(vk: &[u8], d: u32, period: u64, message: &[u8], signature: &[u8]) -> bool {
    let Some(d1) = d.checked_sub(1) else {
        return ed25519::verify_libsodium_bytes(vk, message, signature) == Ok(true);
    };
    let Some((inner, vks)) = signature.split_at_checked(signature.len().saturating_sub(64)) else {
        return false;
    };
    let Some((vk0, vk1)) = vks.split_at_checked(32) else {
        return false;
    };
    let h = half(d);
    blake(&[vk0, vk1]) == vk
        && if period < h {
            cardano_verify(vk0, d1, period, message, inner)
        } else {
            cardano_verify(vk1, d1, period.wrapping_sub(h), message, inner)
        }
}

#[cfg(feature = "sign")]
pub use signing::{CardanoKey, KesRefusal, ProductKey, SumKey};

#[cfg(feature = "sign")]
mod signing {
    use alloc::boxed::Box;
    use alloc::vec::Vec;
    use core::cmp::Ordering;
    use core::fmt;

    use zeroize::{Zeroize, ZeroizeOnDrop, Zeroizing};

    use super::{
        CardanoSumKes, KesProduct, KesSum, Ops, SEED_TAG, blake, cardano_sk_len, check_period, encoded_length, half,
        malformed, period_in, tagged,
    };
    use crate::ed25519;
    use crate::error::{CryptoError, KesError, KesInconsistency, KesKeyPart, KesSubject, KesTree};

    const ZERO32: [u8; 32] = [0; 32];

    /// The refusal of a KES operation that signs with a leaf (signing; a product's generation and evolution, which
    /// certify a sub tree): the scheme's own, or a leaf signer's. A leaf is an Ed25519 key, whose one refusal is
    /// `InvalidKey` of reason `ZeroNonce` (a nonce of zero, whose signature would give the leaf key away), which no
    /// input is known to reach.
    #[derive(Clone, Debug, PartialEq, Eq)]
    pub enum KesRefusal {
        /// The scheme's own refusal.
        Kes(KesError),
        /// The refusal of a leaf's Ed25519 signer.
        Leaf(CryptoError),
    }

    impl From<KesError> for KesRefusal {
        fn from(e: KesError) -> Self {
            Self::Kes(e)
        }
    }

    impl fmt::Display for KesRefusal {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Kes(e) => fmt::Display::fmt(e, f),
                Self::Leaf(e) => fmt::Display::fmt(e, f),
            }
        }
    }

    impl core::error::Error for KesRefusal {
        fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
            match self {
                Self::Kes(e) => Some(e),
                Self::Leaf(e) => Some(e),
            }
        }
    }

    /// A leaf's signer: Ed25519 by the leaf's seed ([`leaf_sign`]), or, in a test, one whose nonce is zero.
    type LeafSigner = fn(&[u8; 32], &[u8]) -> Result<[u8; 64], CryptoError>;

    const fn inconsistent(reason: KesInconsistency) -> KesError {
        KesError::InconsistentKey { reason }
    }

    /// No input reaches it: the whole key's width is checked before any part is read.
    const fn truncated(part: KesKeyPart) -> KesError {
        inconsistent(KesInconsistency::Truncated { part })
    }

    /// The leaf of `tree` a signature needs is erased.
    const fn erased_leaf(tree: KesTree) -> KesError {
        inconsistent(KesInconsistency::ErasedLeaf { tree })
    }

    fn seed32(seed: &[u8]) -> Result<Zeroizing<[u8; 32]>, KesError> {
        seed.try_into().map(Zeroizing::new).map_err(|_| malformed(KesSubject::Seed, 32, seed.len()))
    }

    fn leaf_vk(seed: &[u8; 32]) -> [u8; 32] {
        // any 32 bytes are an Ed25519 seed
        ed25519::SigningKey::from_bytes(seed).map_or([0; 32], |sk| *sk.verifying_key().as_bytes())
    }

    /// Ed25519's signature by a leaf's seed (any 32 bytes are a seed), or its refusal of a zero nonce.
    fn leaf_sign(seed: &[u8; 32], message: &[u8]) -> Result<[u8; 64], CryptoError> {
        leaf_sign_with(crate::util::sha512, seed, message)
    }

    /// [`leaf_sign`] with `nonce_hash` in SHA-512's place for the nonce: the seam a test makes give zero.
    fn leaf_sign_with(
        nonce_hash: ed25519::NonceHash,
        seed: &[u8; 32],
        message: &[u8],
    ) -> Result<[u8; 64], CryptoError> {
        ed25519::SigningKey::from_bytes(seed)?.sign_with(nonce_hash, message).map(|s| *s.as_bytes())
    }

    /// A sum-tree signing key: the active subtree, the right subtree's seed while it is pending, and both roots. A
    /// leaf's seed is `None` once erased.
    #[derive(Clone, Zeroize, ZeroizeOnDrop)]
    enum Tree {
        Leaf { seed: Option<[u8; 32]>, vk: [u8; 32] },
        Node { active: Box<Tree>, right_seed: Option<[u8; 32]>, left: Vec<u8>, right: Vec<u8> },
    }

    impl Ops {
        /// `(seedHash(00 || r)[0:32], seedHash(01 || r)[0:32])`.
        fn expand(self, seed: &[u8]) -> (Zeroizing<[u8; 32]>, Zeroizing<[u8; 32]>) {
            let first = |b: u8| {
                let h = Zeroizing::new(tagged(self.hash, SEED_TAG, &[&[b], seed]));
                let mut out = Zeroizing::new([0u8; 32]);
                for (o, v) in out.iter_mut().zip(h.iter()) {
                    *o = *v;
                }
                out
            };
            (first(0), first(1))
        }

        fn root(self, t: &Tree) -> Vec<u8> {
            match t {
                Tree::Leaf { vk, .. } => self.leaf(vk),
                Tree::Node { left, right, .. } => self.node(left, right),
            }
        }

        fn generate(self, seed: &[u8; 32], d: u32) -> Tree {
            match d.checked_sub(1) {
                None => Tree::Leaf { seed: Some(*seed), vk: leaf_vk(seed) },
                Some(d1) => {
                    let (r0, r1) = self.expand(seed);
                    let sub = self.generate(&r0, d1);
                    let right = self.root(&self.generate(&r1, d1));
                    Tree::Node { left: self.root(&sub), active: Box::new(sub), right_seed: Some(*r1), right }
                }
            }
        }

        /// The tree for `period + 1`; activating a right half regenerates it from its seed, checked against the root.
        fn evolve(self, t: &Tree, d: u32, period: u64) -> Result<Tree, KesError> {
            match t {
                Tree::Leaf { .. } => Err(KesError::Exhausted { period }),
                Tree::Node { active, right_seed, left, right } => {
                    let h = half(d);
                    let d1 = d.saturating_sub(1);
                    let next = period.saturating_add(1);
                    let (active, right_seed) = match next.cmp(&h) {
                        Ordering::Less => (self.evolve(active, d1, period)?, *right_seed),
                        Ordering::Equal => (
                            right_seed
                                .as_ref()
                                .map(|s| self.generate(s, d1))
                                .filter(|sub| self.root(sub) == *right)
                                .ok_or(inconsistent(KesInconsistency::RightSeed { height: d }))?,
                            None,
                        ),
                        Ordering::Greater => (self.evolve(active, d1, period.wrapping_sub(h))?, None),
                    };
                    Ok(Tree::Node { active: Box::new(active), right_seed, left: left.clone(), right: right.clone() })
                }
            }
        }

        /// A tree of height `d` at `period`: the period says which right seeds are used (zero), and `erased` whether
        /// the leaf must be erased, and in which tree; every stored root is checked against its subtree.
        fn decode(self, b: &[u8], d: u32, period: u64, erased: Option<KesTree>) -> Result<Tree, KesError> {
            let Some(d1) = d.checked_sub(1) else {
                let (seed, vk) = b.split_at_checked(32).ok_or(truncated(KesKeyPart::Leaf))?;
                let seed: [u8; 32] = seed.try_into().map_err(|_| truncated(KesKeyPart::Leaf))?;
                let vk: [u8; 32] = vk.try_into().map_err(|_| truncated(KesKeyPart::Leaf))?;
                return match (erased, seed == ZERO32) {
                    (Some(_), true) => Ok(Tree::Leaf { seed: None, vk }),
                    (Some(tree), false) => Err(inconsistent(KesInconsistency::LeafNotErased { tree })),
                    // an active leaf is checked against its key, never by its bytes: a zero seed is a valid seed
                    (None, _) if leaf_vk(&seed) == vk => Ok(Tree::Leaf { seed: Some(seed), vk }),
                    (None, _) => Err(inconsistent(KesInconsistency::LeafKey)),
                };
            };
            let h = half(d);
            let n = self.n();
            let (inner, rest) = b.split_at_checked(encoded_length(self, d1)).ok_or(truncated(KesKeyPart::Node))?;
            let (seed, rest) = rest.split_at_checked(32).ok_or(truncated(KesKeyPart::Node))?;
            let (l, r) = rest.split_at_checked(n).ok_or(truncated(KesKeyPart::Node))?;
            let active = self.decode(inner, d1, period.checked_rem(h).unwrap_or(0), erased)?;
            let pending = period < h;
            if pending == (seed == ZERO32) {
                return Err(inconsistent(KesInconsistency::RightSeedState { period, height: d }));
            }
            if self.root(&active) != if pending { l } else { r } {
                return Err(inconsistent(KesInconsistency::ActiveSubtree { height: d }));
            }
            let right_seed = if pending { seed.try_into().ok() } else { None };
            Ok(Tree::Node { active: Box::new(active), right_seed, left: l.to_vec(), right: r.to_vec() })
        }
    }

    /// `vk || sig || witnesses (bottom-up)`, `None` if the active leaf is erased, or the leaf signer's refusal.
    fn sign_tree(
        leaf: LeafSigner,
        t: &Tree,
        d: u32,
        period: u64,
        message: &[u8],
    ) -> Result<Option<Vec<u8>>, CryptoError> {
        match t {
            Tree::Leaf { seed, vk } => {
                seed.as_ref().map(|s| leaf(s, message).map(|sig| crate::util::concat(&[vk, &sig]))).transpose()
            }
            Tree::Node { active, left, right, .. } => {
                let h = half(d);
                let signed = sign_tree(leaf, active, d.saturating_sub(1), period.checked_rem(h).unwrap_or(0), message)?;
                Ok(signed.map(|mut sig| {
                    sig.extend_from_slice(if period < h { right } else { left });
                    sig
                }))
            }
        }
    }

    /// [`sign_tree`]'s signature, its leaf signer's refusal, or `erased` if the active leaf is erased.
    fn signed_by(
        leaf: LeafSigner,
        t: &Tree,
        d: u32,
        period: u64,
        message: &[u8],
        erased: KesTree,
    ) -> Result<Vec<u8>, KesRefusal> {
        sign_tree(leaf, t, d, period, message).map_err(KesRefusal::Leaf)?.ok_or(KesRefusal::Kes(erased_leaf(erased)))
    }

    /// Leaf: `seed (zeros once erased) || vk`; node: `active || rightSeed (zeros once used) || left || right`.
    fn encode_tree(t: &Tree, out: &mut Vec<u8>) {
        match t {
            Tree::Leaf { seed, vk } => {
                out.extend_from_slice(seed.as_ref().unwrap_or(&ZERO32));
                out.extend_from_slice(vk);
            }
            Tree::Node { active, right_seed, left, right } => {
                encode_tree(active, out);
                out.extend_from_slice(right_seed.as_ref().unwrap_or(&ZERO32));
                out.extend_from_slice(left);
                out.extend_from_slice(right);
            }
        }
    }

    fn erase_active_leaf(t: &Tree) -> Tree {
        match t {
            Tree::Leaf { vk, .. } => Tree::Leaf { seed: None, vk: *vk },
            Tree::Node { active, right_seed, left, right } => Tree::Node {
                active: Box::new(erase_active_leaf(active)),
                right_seed: *right_seed,
                left: left.clone(),
                right: right.clone(),
            },
        }
    }

    /// A [`KesSum`] signing key at its period, bound to the scheme that made or loaded it: every operation on it is
    /// that scheme's, whichever scheme it is passed to (as Scala's path-dependent keys and TypeScript's keys are).
    #[derive(Clone)]
    pub struct SumKey {
        scheme: KesSum,
        tree: Tree,
        period: u64,
    }

    impl SumKey {
        /// The key's period.
        pub const fn period(&self) -> u64 {
            self.period
        }
    }

    impl fmt::Debug for SumKey {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "SumKey(period={}, <redacted>)", self.period)
        }
    }

    fn rewrite_exhausted(e: KesError, period: u64) -> KesError {
        match e {
            KesError::Exhausted { .. } => KesError::Exhausted { period },
            other => other,
        }
    }

    impl KesSum {
        /// The period-0 key for a 32-byte seed.
        pub fn generate(&self, seed: &[u8]) -> Result<SumKey, KesError> {
            Ok(SumKey { scheme: *self, tree: self.ops.generate(&*seed32(seed)?, self.height), period: 0 })
        }

        /// The key's canonical encoding (`64 + (32 + 2n) h` bytes, under the key's own scheme).
        pub fn key_bytes(&self, key: &SumKey) -> Zeroizing<Vec<u8>> {
            let mut out = Zeroizing::new(Vec::with_capacity(key.scheme.key_length()));
            encode_tree(&key.tree, &mut out);
            out
        }

        /// Loads an encoded key at `period`, checking every leaf, seed state and stored root.
        pub fn load(&self, raw: &[u8], period: i64) -> Result<SumKey, KesError> {
            if raw.len() != self.key_length() {
                return Err(malformed(KesSubject::SigningKey, self.key_length(), raw.len()));
            }
            let period = check_period(period, self.total_periods())?;
            Ok(SumKey { scheme: *self, tree: self.ops.decode(raw, self.height, period, None)?, period })
        }

        /// The root: fixed for the key's lifetime.
        pub fn verifying_key(&self, key: &SumKey) -> Vec<u8> {
            key.scheme.ops.root(&key.tree)
        }

        /// The signature on `message` at the key's period; an erased leaf is `InconsistentKey`, and a zero nonce
        /// the leaf's refusal.
        pub fn sign(&self, key: &SumKey, message: &[u8]) -> Result<Vec<u8>, KesRefusal> {
            key.scheme.sign_with(leaf_sign, key, message)
        }

        /// [`Self::sign`] with `leaf`, `self` being the key's own scheme.
        fn sign_with(self, leaf: LeafSigner, key: &SumKey, message: &[u8]) -> Result<Vec<u8>, KesRefusal> {
            signed_by(leaf, &key.tree, self.height, key.period, message, KesTree::Sum)
        }

        /// The key for the next period; the last period is `Exhausted`.
        pub fn evolve(&self, key: &SumKey) -> Result<SumKey, KesError> {
            let this = key.scheme;
            let tree =
                this.ops.evolve(&key.tree, this.height, key.period).map_err(|e| rewrite_exhausted(e, key.period))?;
            Ok(SumKey { scheme: this, tree, period: key.period.saturating_add(1) })
        }

        /// The key at `target` (at or after the key's period), evolving one period at a time.
        pub fn evolve_to(&self, key: &SumKey, target: i64) -> Result<SumKey, KesError> {
            let this = key.scheme;
            let target = period_in(target, key.period, this.total_periods())?;
            let mut k = key.clone();
            while k.period < target {
                k = this.evolve(&k)?;
            }
            Ok(k)
        }
    }

    /// A [`KesProduct`] signing key: the super tree (active leaf erased), the sub tree, the next chain seed and the
    /// super signature on the sub root.
    /// It is bound to the scheme that made or loaded it, as a [`SumKey`] is.
    #[derive(Clone)]
    pub struct ProductKey {
        scheme: KesProduct,
        super_tree: Tree,
        sub_tree: Tree,
        next_seed: Zeroizing<[u8; 32]>,
        super_sig: Vec<u8>,
        period: u64,
    }

    impl ProductKey {
        /// The key's period.
        pub const fn period(&self) -> u64 {
            self.period
        }
    }

    impl fmt::Debug for ProductKey {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "ProductKey(period={}, <redacted>)", self.period)
        }
    }

    impl KesProduct {
        /// Certifies a fresh sub tree from a chain seed with the super tree at `super_period`, then erases the
        /// super leaf.
        fn certify(
            &self,
            leaf: LeafSigner,
            super_tree: &Tree,
            super_period: u64,
            chain_seed: &[u8; 32],
            period: u64,
        ) -> Result<ProductKey, KesRefusal> {
            let (sub_seed, next) = self.ops.expand(chain_seed);
            let sub = self.ops.generate(&sub_seed, self.sub_height);
            let message = self.ops.product_message(&self.ops.root(&sub));
            let sig = signed_by(leaf, super_tree, self.super_height, super_period, &message, KesTree::Super)?;
            Ok(ProductKey {
                scheme: *self,
                super_tree: erase_active_leaf(super_tree),
                sub_tree: sub,
                next_seed: next,
                super_sig: sig,
                period,
            })
        }

        /// The period-0 key for a 32-byte seed; the super leaf's refusal of a zero nonce is the leaf's.
        pub fn generate(&self, seed: &[u8]) -> Result<ProductKey, KesRefusal> {
            self.generate_with(leaf_sign, seed)
        }

        fn generate_with(&self, leaf: LeafSigner, seed: &[u8]) -> Result<ProductKey, KesRefusal> {
            let (super_seed, chain) = self.ops.expand(&*seed32(seed)?);
            self.certify(leaf, &self.ops.generate(&super_seed, self.super_height), 0, &chain, 0)
        }

        /// The key's encoding: `super tree || sub tree || chain seed || superSig`.
        pub fn key_bytes(&self, key: &ProductKey) -> Zeroizing<Vec<u8>> {
            let mut out = Zeroizing::new(Vec::with_capacity(key.scheme.key_length()));
            encode_tree(&key.super_tree, &mut out);
            encode_tree(&key.sub_tree, &mut out);
            out.extend_from_slice(&*key.next_seed);
            out.extend_from_slice(&key.super_sig);
            out
        }

        /// The super tree's root: fixed for the key's lifetime.
        pub fn verifying_key(&self, key: &ProductKey) -> Vec<u8> {
            key.scheme.ops.root(&key.super_tree)
        }

        /// `superSig || subRoot || subSig`; an erased leaf is `InconsistentKey`, and a zero nonce the leaf's
        /// refusal.
        pub fn sign(&self, key: &ProductKey, message: &[u8]) -> Result<Vec<u8>, KesRefusal> {
            key.scheme.sign_with(leaf_sign, key, message)
        }

        /// [`Self::sign`] with `leaf`, `self` being the key's own scheme.
        fn sign_with(&self, leaf: LeafSigner, key: &ProductKey, message: &[u8]) -> Result<Vec<u8>, KesRefusal> {
            let t_sub = key.period.checked_rem(self.sub_periods()).unwrap_or(0);
            let sub = signed_by(leaf, &key.sub_tree, self.sub_height, t_sub, message, KesTree::Sub)?;
            Ok(super::super::util::concat(&[&key.super_sig, &self.ops.root(&key.sub_tree), &sub]))
        }

        /// The key for the next period: the sub tree evolves, or at its end the super tree evolves and certifies the
        /// next sub tree, whose super leaf's refusal of a zero nonce is the leaf's.
        pub fn evolve(&self, key: &ProductKey) -> Result<ProductKey, KesRefusal> {
            key.scheme.evolve_with(leaf_sign, key)
        }

        /// [`Self::evolve`] with `leaf`, `self` being the key's own scheme.
        fn evolve_with(&self, leaf: LeafSigner, key: &ProductKey) -> Result<ProductKey, KesRefusal> {
            let t_sup = key.period.checked_shr(self.sub_height).unwrap_or(0);
            let t_sub = key.period.checked_rem(self.sub_periods()).unwrap_or(0);
            let next = key.period.saturating_add(1);
            if t_sub.saturating_add(1) < self.sub_periods() {
                let sub = self.ops.evolve(&key.sub_tree, self.sub_height, t_sub)?;
                Ok(ProductKey { sub_tree: sub, period: next, ..key.clone() })
            } else {
                let sup = self
                    .ops
                    .evolve(&key.super_tree, self.super_height, t_sup)
                    .map_err(|e| rewrite_exhausted(e, key.period))?;
                self.certify(leaf, &sup, t_sup.saturating_add(1), &key.next_seed, next)
            }
        }

        /// Loads an encoded key at `period`; also checks that `superSig` certifies the sub tree.
        pub fn load(&self, raw: &[u8], period: i64) -> Result<ProductKey, KesError> {
            if raw.len() != self.key_length() {
                return Err(malformed(KesSubject::SigningKey, self.key_length(), raw.len()));
            }
            let period = check_period(period, self.total_periods())?;
            let t_sup = period.checked_shr(self.sub_height).unwrap_or(0);
            let t_sub = period.checked_rem(self.sub_periods()).unwrap_or(0);
            let (sup_raw, rest) = raw.split_at(encoded_length(self.ops, self.super_height));
            let (sub_raw, rest) = rest.split_at(encoded_length(self.ops, self.sub_height));
            let (next, sig) = rest.split_at(32);
            let sup = self.ops.decode(sup_raw, self.super_height, t_sup, Some(KesTree::Super))?;
            let sub = self.ops.decode(sub_raw, self.sub_height, t_sub, None)?;
            if !self.ops.verify(
                &self.ops.root(&sup),
                self.super_height,
                t_sup,
                &self.ops.product_message(&self.ops.root(&sub)),
                sig,
            ) {
                return Err(inconsistent(KesInconsistency::UncertifiedSubtree));
            }
            let next_seed = Zeroizing::new(next.try_into().map_err(|_| truncated(KesKeyPart::ChainSeed))?);
            Ok(ProductKey { scheme: *self, super_tree: sup, sub_tree: sub, next_seed, super_sig: sig.to_vec(), period })
        }

        /// The key at `target` (at or after the key's period), evolving one period at a time.
        pub fn evolve_to(&self, key: &ProductKey, target: i64) -> Result<ProductKey, KesRefusal> {
            let this = key.scheme;
            let target = period_in(target, key.period, this.total_periods())?;
            let mut k = key.clone();
            while k.period < target {
                k = this.evolve(&k)?;
            }
            Ok(k)
        }
    }

    /// A [`CardanoSumKes`] signing key (cardano-base's raw `kes.skey` payload) at its period, bound to the scheme that
    /// made or loaded it, as a [`SumKey`] is: its raw key is always of that scheme's depth.
    #[derive(Clone)]
    pub struct CardanoKey {
        scheme: CardanoSumKes,
        tree: Zeroizing<Vec<u8>>,
        period: u64,
    }

    impl CardanoKey {
        /// The key's period.
        pub const fn period(&self) -> u64 {
            self.period
        }

        /// The raw key: `sk || r1 || vk0 || vk1`, recursively, with `r1` zeroed once used.
        pub fn to_bytes(&self) -> Zeroizing<Vec<u8>> {
            self.tree.clone()
        }
    }

    impl fmt::Debug for CardanoKey {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "CardanoKey(period={}, <redacted>)", self.period)
        }
    }

    /// A key's inner key, `r1`, `vk0` and `vk1`.
    type Parts<'a> = (&'a [u8], &'a [u8], &'a [u8], &'a [u8]);

    /// The parts of a depth-`d` key: the inner key, `r1`, `vk0`, `vk1`.
    fn parts(sk: &[u8], d1: u32) -> Option<Parts<'_>> {
        let (inner, rest) = sk.split_at_checked(cardano_sk_len(d1))?;
        let (r1, rest) = rest.split_at_checked(32)?;
        let (vk0, vk1) = rest.split_at_checked(32)?;
        Some((inner, r1, vk0, vk1))
    }

    fn cardano_vk(sk: &[u8], d: u32) -> Vec<u8> {
        match d.checked_sub(1) {
            None => sk.try_into().map_or_else(|_| Vec::new(), |seed: [u8; 32]| leaf_vk(&seed).to_vec()),
            Some(d1) => parts(sk, d1).map_or_else(Vec::new, |(_, _, vk0, vk1)| blake(&[vk0, vk1])),
        }
    }

    fn cardano_gen(seed: &[u8], d: u32) -> Zeroizing<Vec<u8>> {
        match d.checked_sub(1) {
            None => Zeroizing::new(seed.to_vec()),
            Some(d1) => {
                let r0 = Zeroizing::new(blake(&[&[1], seed]));
                let r1 = Zeroizing::new(blake(&[&[2], seed]));
                let sk0 = cardano_gen(&r0, d1);
                let vk0 = cardano_vk(&sk0, d1);
                let vk1 = cardano_vk(&cardano_gen(&r1, d1), d1);
                let mut out = sk0;
                out.extend_from_slice(&r1);
                out.extend_from_slice(&vk0);
                out.extend_from_slice(&vk1);
                out
            }
        }
    }

    fn cardano_sign(leaf: LeafSigner, sk: &[u8], d: u32, t: u64, message: &[u8]) -> Result<Vec<u8>, CryptoError> {
        match d.checked_sub(1) {
            None => sk
                .try_into()
                .map_or_else(|_| Ok(Vec::new()), |seed: [u8; 32]| leaf(&seed, message).map(|sig| sig.to_vec())),
            Some(d1) => {
                let Some((inner, _, vk0, vk1)) = parts(sk, d1) else {
                    return Ok(Vec::new());
                };
                let h = half(d);
                let mut sig = cardano_sign(leaf, inner, d1, if t < h { t } else { t.wrapping_sub(h) }, message)?;
                sig.extend_from_slice(vk0);
                sig.extend_from_slice(vk1);
                Ok(sig)
            }
        }
    }

    /// `updateKES`: `None` at the last period; activating a right half regenerates it from `r1`, checked against
    /// `vk1`.
    fn cardano_update(sk: &[u8], d: u32, t: u64) -> Result<Option<Zeroizing<Vec<u8>>>, KesError> {
        let Some(d1) = d.checked_sub(1) else {
            return Ok(None);
        };
        let (inner, r1, vk0, vk1) = parts(sk, d1).ok_or(truncated(KesKeyPart::Node))?;
        let h = half(d);
        let next = t.saturating_add(1);
        let rebuild = |inner: Zeroizing<Vec<u8>>, r1: &[u8]| {
            let mut out = inner;
            out.extend_from_slice(r1);
            out.extend_from_slice(vk0);
            out.extend_from_slice(vk1);
            out
        };
        match next.cmp(&h) {
            Ordering::Less => Ok(cardano_update(inner, d1, t)?.map(|i| rebuild(i, r1))),
            Ordering::Equal => {
                let right = cardano_gen(r1, d1);
                if cardano_vk(&right, d1) != vk1 {
                    return Err(inconsistent(KesInconsistency::RightSeed { height: d }));
                }
                Ok(Some(rebuild(right, &ZERO32)))
            }
            Ordering::Greater => Ok(cardano_update(inner, d1, t.wrapping_sub(h))?.map(|i| rebuild(i, r1))),
        }
    }

    /// Load-time consistency at `t`: `r1` is zero exactly once used, and each active subtree's vk is the stored one.
    fn cardano_check(sk: &[u8], d: u32, t: u64) -> Result<(), KesError> {
        let Some(d1) = d.checked_sub(1) else {
            return Ok(());
        };
        let (inner, r1, vk0, vk1) = parts(sk, d1).ok_or(truncated(KesKeyPart::Node))?;
        let h = half(d);
        if (t >= h) != (r1 == ZERO32) {
            return Err(inconsistent(KesInconsistency::RightSeedState { period: t, height: d }));
        }
        if cardano_vk(inner, d1) != if t < h { vk0 } else { vk1 } {
            return Err(inconsistent(KesInconsistency::ActiveSubtree { height: d }));
        }
        cardano_check(inner, d1, t.checked_rem(h).unwrap_or(0))
    }

    impl CardanoSumKes {
        /// The period-0 key for a 32-byte seed (`genKeyKES`).
        pub fn generate(&self, seed: &[u8]) -> Result<CardanoKey, KesError> {
            Ok(CardanoKey { scheme: *self, tree: cardano_gen(&*seed32(seed)?, self.depth), period: 0 })
        }

        /// Loads a raw key at the period the caller knows it to be at.
        pub fn load(&self, raw: &[u8], period: i64) -> Result<CardanoKey, KesError> {
            if raw.len() != self.signing_key_length() {
                return Err(malformed(KesSubject::SigningKey, self.signing_key_length(), raw.len()));
            }
            let period = check_period(period, self.total_periods())?;
            cardano_check(raw, self.depth, period)?;
            Ok(CardanoKey { scheme: *self, tree: Zeroizing::new(raw.to_vec()), period })
        }

        /// The root verifying key.
        pub fn verifying_key(&self, key: &CardanoKey) -> Vec<u8> {
            cardano_vk(&key.tree, key.scheme.depth)
        }

        /// The signature at the key's period; a zero nonce is the leaf's refusal.
        pub fn sign(&self, key: &CardanoKey, message: &[u8]) -> Result<Vec<u8>, KesRefusal> {
            key.scheme.sign_with(leaf_sign, key, message)
        }

        /// [`Self::sign`] with `leaf`, `self` being the key's own scheme.
        fn sign_with(self, leaf: LeafSigner, key: &CardanoKey, message: &[u8]) -> Result<Vec<u8>, KesRefusal> {
            cardano_sign(leaf, &key.tree, self.depth, key.period, message).map_err(KesRefusal::Leaf)
        }

        /// The key for the next period (`updateKES`); the last period is `Exhausted`.
        pub fn evolve(&self, key: &CardanoKey) -> Result<CardanoKey, KesError> {
            cardano_update(&key.tree, key.scheme.depth, key.period)?
                .map(|tree| CardanoKey { scheme: key.scheme, tree, period: key.period.saturating_add(1) })
                .ok_or(KesError::Exhausted { period: key.period })
        }

        /// The key at `target` (at or after the key's period), evolving one period at a time.
        pub fn evolve_to(&self, key: &CardanoKey, target: i64) -> Result<CardanoKey, KesError> {
            let this = key.scheme;
            let target = period_in(target, key.period, this.total_periods())?;
            let mut k = key.clone();
            while k.period < target {
                k = this.evolve(&k)?;
            }
            Ok(k)
        }
    }

    #[allow(dead_code, reason = "keeps the zeroize import used in every configuration")]
    fn _zeroize(mut b: [u8; 32]) {
        b.zeroize();
    }

    /// Each composition gives its leaf's refusal of a zero nonce, exactly, wherever it signs with a leaf: through the
    /// leaf-signer seam, a leaf whose nonce hash is zero (the Ed25519 signer's own seam).
    #[cfg(test)]
    mod zero_nonce {
        #![allow(clippy::unwrap_used, reason = "tests")]

        use dilf4s_core::hash::HashAlgorithm;

        use super::{CardanoSumKes, CryptoError, KesProduct, KesRefusal, KesSum, leaf_sign, leaf_sign_with};
        use crate::util::zero_nonce::{REFUSAL, zero};

        /// A leaf whose nonce is zero.
        fn zero_leaf(seed: &[u8; 32], message: &[u8]) -> Result<[u8; 64], CryptoError> {
            leaf_sign_with(zero, seed, message)
        }

        const LEAF: KesRefusal = KesRefusal::Leaf(REFUSAL);

        #[test]
        fn a_sum_signature_gives_its_leaf_s_refusal() {
            let kes = KesSum::new(HashAlgorithm::Sha256, 2).unwrap();
            let key = kes.generate(&[3; 32]).unwrap();
            assert_eq!(kes.sign_with(zero_leaf, &key, b"m"), Err(LEAF));
            assert_eq!(kes.sign_with(leaf_sign, &key, b"m"), kes.sign(&key, b"m"), "the seam with the leaf's signer");
        }

        #[test]
        fn a_product_s_generation_signature_and_certifying_evolution_give_their_leaf_s_refusal() {
            let kes = KesProduct::new(HashAlgorithm::Sha256, 1, 1).unwrap();
            // generation certifies the first sub tree with the super tree's first leaf
            assert_eq!(kes.generate_with(zero_leaf, &[3; 32]).map(|k| k.period()), Err(LEAF));
            let key = kes.generate(&[3; 32]).unwrap();
            assert_eq!(kes.sign_with(zero_leaf, &key, b"m"), Err(LEAF));
            assert_eq!(kes.sign_with(leaf_sign, &key, b"m"), kes.sign(&key, b"m"), "the seam with the leaf's signer");
            // within a sub tree, evolving signs nothing
            let next = kes.evolve_with(zero_leaf, &key).unwrap();
            assert_eq!(next.period(), 1);
            // at the sub tree's end, the super tree evolves and certifies the next sub tree
            assert_eq!(kes.evolve_with(zero_leaf, &next).map(|k| k.period()), Err(LEAF));
            assert_eq!(kes.evolve(&next).map(|k| k.period()), Ok(2));
        }

        #[test]
        fn a_cardano_signature_gives_its_leaf_s_refusal() {
            let kes = CardanoSumKes::new(2).unwrap();
            let key = kes.generate(&[3; 32]).unwrap();
            assert_eq!(kes.sign_with(zero_leaf, &key, b"m"), Err(LEAF));
            assert_eq!(kes.sign_with(leaf_sign, &key, b"m"), kes.sign(&key, b"m"), "the seam with the leaf's signer");
        }
    }

    /// A key is bound to the scheme that made it: passed to a scheme of another height, depth or hash, every operation
    /// on it is its own scheme's, exactly, and none reads it under the other's layout.
    #[cfg(test)]
    mod bound_keys {
        #![allow(clippy::unwrap_used, reason = "tests")]

        use dilf4s_core::hash::HashAlgorithm;

        use super::{CardanoKey, CardanoSumKes, KesProduct, KesSum};

        #[test]
        fn a_sum_key_under_another_scheme_is_its_own_scheme_s() {
            let own = KesSum::new(HashAlgorithm::Sha256, 1).unwrap();
            for other in [
                KesSum::new(HashAlgorithm::Sha256, 0).unwrap(),
                KesSum::new(HashAlgorithm::Sha256, 2).unwrap(),
                KesSum::new(HashAlgorithm::Sha3_256, 1).unwrap(),
            ] {
                let key = own.generate(&[7; 32]).unwrap();
                assert_eq!(other.verifying_key(&key), own.verifying_key(&key), "verifying key under {other:?}");
                assert_eq!(*other.key_bytes(&key), *own.key_bytes(&key), "key bytes under {other:?}");
                let signature = other.sign(&key, b"m").unwrap();
                assert_eq!(Ok(&signature), own.sign(&key, b"m").as_ref(), "signature under {other:?}");
                assert_eq!(own.verify(&own.verifying_key(&key), 0, b"m", &signature), Ok(true), "verified: {other:?}");
                let next = other.evolve(&key).unwrap();
                assert_eq!(*own.key_bytes(&next), *own.key_bytes(&own.evolve(&key).unwrap()), "evolve under {other:?}");
                assert_eq!(other.evolve(&next).map(|k| k.period()), Err(super::KesError::Exhausted { period: 1 }));
                assert_eq!(other.evolve_to(&key, 1).map(|k| k.period()), Ok(1), "evolve_to under {other:?}");
            }
        }

        #[test]
        fn a_product_key_under_another_scheme_is_its_own_scheme_s() {
            let own = KesProduct::new(HashAlgorithm::Sha256, 1, 1).unwrap();
            for other in [
                KesProduct::new(HashAlgorithm::Sha256, 0, 1).unwrap(),
                KesProduct::new(HashAlgorithm::Sha256, 2, 1).unwrap(),
                KesProduct::new(HashAlgorithm::Sha3_256, 1, 1).unwrap(),
            ] {
                let key = own.generate(&[7; 32]).unwrap();
                assert_eq!(other.verifying_key(&key), own.verifying_key(&key), "verifying key under {other:?}");
                assert_eq!(*other.key_bytes(&key), *own.key_bytes(&key), "key bytes under {other:?}");
                let vk = own.verifying_key(&key);
                let signature = other.sign(&key, b"m").unwrap();
                assert_eq!(Ok(&signature), own.sign(&key, b"m").as_ref(), "signature under {other:?}");
                assert_eq!(own.verify(&vk, 0, b"m", &signature), Ok(true), "verified: {other:?}");
                // within the sub tree, then across it: the super tree certifying the next sub tree
                let next = other.evolve(&key).unwrap();
                assert_eq!(*own.key_bytes(&next), *own.key_bytes(&own.evolve(&key).unwrap()), "evolve under {other:?}");
                let crossed = other.evolve(&next).unwrap();
                assert_eq!(*own.key_bytes(&crossed), *own.key_bytes(&own.evolve(&next).unwrap()), "across: {other:?}");
                let last = other.evolve_to(&key, 3).unwrap();
                assert_eq!(*own.key_bytes(&last), *own.key_bytes(&own.evolve_to(&key, 3).unwrap()), "under {other:?}");
                let signature = other.sign(&last, b"m").unwrap();
                assert_eq!(Ok(&signature), own.sign(&last, b"m").as_ref(), "last signature under {other:?}");
                assert_eq!(own.verify(&vk, 3, b"m", &signature), Ok(true), "the last verified: {other:?}");
            }
        }

        #[test]
        fn a_cardano_key_under_another_depth_is_its_own_depth_s() {
            for (made, used) in [(3, 2), (2, 3), (0, 1), (1, 0)] {
                let (own, other) = (CardanoSumKes::new(made).unwrap(), CardanoSumKes::new(used).unwrap());
                let key = own.generate(&[7; 32]).unwrap();
                assert_eq!(other.verifying_key(&key), own.verifying_key(&key), "verifying key: {made} under {used}");
                assert_eq!(other.sign(&key, b"m"), own.sign(&key, b"m"), "signature: {made} under {used}");
                let (theirs, ours) = (other.evolve(&key), own.evolve(&key));
                assert_eq!(
                    theirs.as_ref().map(CardanoKey::to_bytes),
                    ours.as_ref().map(CardanoKey::to_bytes),
                    "evolve"
                );
                let (theirs, ours) = (other.evolve_to(&key, 1), own.evolve_to(&key, 1));
                assert_eq!(theirs.map(|k| k.to_bytes()), ours.map(|k| k.to_bytes()), "evolve_to: {made} under {used}");
                let signature = other.sign(&key, b"m").unwrap();
                assert_eq!(own.verify(&own.verifying_key(&key), 0, b"m", &signature), Ok(true), "{made} under {used}");
            }
        }
    }
}
