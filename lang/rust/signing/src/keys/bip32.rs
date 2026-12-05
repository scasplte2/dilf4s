//! BIP32 for secp256k1 (`signing.md` section 2.3): private derivation (`CKDpriv`) and public derivation (`CKDpub`).
//!
//! An index whose `I[0:32] >= n` (`TweakRange`), or whose derived key is zero or the identity (`ZeroKey`), is
//! `InvalidDerivation`; the caller moves to the next index.

use k256::elliptic_curve::Group;
use k256::elliptic_curve::PrimeField as _;
use k256::{FieldBytes, ProjectivePoint, Scalar};
use zeroize::Zeroizing;

use super::path::ChildIndex;
use super::{ExtendedKey, hmac_sha512, split_i};
use crate::ecdsa::secp256k1::{SigningKey, VerifyingKey};
use crate::error::{DerivationReason, KeyError};
use crate::util::size;

const fn invalid(reason: DerivationReason) -> KeyError {
    KeyError::InvalidDerivation { reason }
}

/// `parse256(I_L)`, which must be below `n` (`TweakRange`).
fn tweak(il: &[u8; 32]) -> Result<Zeroizing<Scalar>, KeyError> {
    Option::<Scalar>::from(Scalar::from_repr(FieldBytes::from(*il)))
        .map(Zeroizing::new)
        .ok_or(invalid(DerivationReason::TweakRange))
}

/// The master key: `I = HMAC-SHA512("Bitcoin seed", seed)` for a seed of 16 to 64 bytes. Its key `I[0:32]` must be
/// below `n` (`TweakRange`) and non-zero (`ZeroKey`).
pub fn master(seed: &[u8]) -> Result<ExtendedKey<SigningKey>, KeyError> {
    if !(16..=64).contains(&seed.len()) {
        return Err(invalid(DerivationReason::SeedLength { actual: size(seed.len()) }));
    }
    let (il, chain_code) = split_i(&hmac_sha512(b"Bitcoin seed", &[seed]));
    tweak(&il)?;
    // below n, so only zero is refused
    let key = SigningKey::from_bytes(&*il).map_err(|_| invalid(DerivationReason::ZeroKey))?;
    Ok(ExtendedKey { key, chain_code })
}

/// `CKDpriv`: hardened data `00 || k || BE32(i)`, normal data `serP(K) || BE32(i)`; `k' = I_L + k mod n`.
pub fn child(parent: &ExtendedKey<SigningKey>, index: ChildIndex) -> Result<ExtendedKey<SigningKey>, KeyError> {
    let k = parent.key.to_bytes();
    let i = if index.is_hardened() {
        hmac_sha512(&parent.chain_code, &[&[0], &*k, &index.be32()])
    } else {
        hmac_sha512(&parent.chain_code, &[parent.key.verifying_key().as_bytes(), &index.be32()])
    };
    let (il, chain_code) = split_i(&i);
    let sum = Zeroizing::new(*tweak(&il)? + **parent.key.scalar());
    let bytes: Zeroizing<[u8; 32]> = Zeroizing::new(sum.to_repr().into());
    // a sum mod n, so only zero is refused
    let key = SigningKey::from_bytes(&*bytes).map_err(|_| invalid(DerivationReason::ZeroKey))?;
    Ok(ExtendedKey { key, chain_code })
}

/// The key at `path` from `seed`.
pub fn derive(seed: &[u8], path: &[ChildIndex]) -> Result<ExtendedKey<SigningKey>, KeyError> {
    path.iter().try_fold(master(seed)?, |key, i| child(&key, *i))
}

/// `CKDpub` (soft indices only): `I = HMAC-SHA512(cc, serP(K) || BE32(i))`, `K' = K + [I_L]G`. Returns the child key
/// and chain code.
pub fn public_child(
    key: &VerifyingKey,
    chain_code: &[u8; 32],
    index: ChildIndex,
) -> Result<(VerifyingKey, [u8; 32]), KeyError> {
    if index.is_hardened() {
        return Err(invalid(DerivationReason::PrivateKeyRequired));
    }
    let i = hmac_sha512(chain_code, &[key.as_bytes(), &index.be32()]);
    let (il, child_code) = split_i(&i);
    let point = ProjectivePoint::from(*key.as_affine()) + <ProjectivePoint as Group>::generator() * *tweak(&il)?;
    let child = VerifyingKey::from_affine(point.to_affine()).ok_or(invalid(DerivationReason::ZeroKey))?;
    Ok((child, child_code))
}
