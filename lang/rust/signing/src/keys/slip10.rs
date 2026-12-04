//! SLIP-10 for Ed25519 (`signing.md` section 2.2): hardened derivation only; each key is an RFC 8032 seed.

use super::path::ChildIndex;
use super::{ExtendedKey, hmac_sha512, split_i};
use crate::ed25519::SigningKey;
use crate::error::{DerivationReason, KeyError};
use crate::util::size;

fn extended(i: &[u8; 64]) -> Result<ExtendedKey<SigningKey>, KeyError> {
    let (key, chain_code) = split_i(i);
    // any 32 bytes are an Ed25519 seed: the scheme's refusal is kept whole, though no derivation reaches one
    let key = SigningKey::from_bytes(&*key)
        .map_err(|error| KeyError::InvalidDerivation { reason: DerivationReason::Crypto { error } })?;
    Ok(ExtendedKey { key, chain_code })
}

/// The master key: `I = HMAC-SHA512("ed25519 seed", seed)` for a seed of 16 to 64 bytes.
pub fn master(seed: &[u8]) -> Result<ExtendedKey<SigningKey>, KeyError> {
    if !(16..=64).contains(&seed.len()) {
        return Err(KeyError::InvalidDerivation { reason: DerivationReason::SeedLength { actual: size(seed.len()) } });
    }
    extended(&hmac_sha512(b"ed25519 seed", &[seed]))
}

/// A hardened child: `I = HMAC-SHA512(cc, 00 || k || BE32(i))`. Soft indices are `InvalidDerivation`.
pub fn child(parent: &ExtendedKey<SigningKey>, index: ChildIndex) -> Result<ExtendedKey<SigningKey>, KeyError> {
    if !index.is_hardened() {
        return Err(KeyError::InvalidDerivation { reason: DerivationReason::HardenedOnly });
    }
    extended(&hmac_sha512(&parent.chain_code, &[&[0], parent.key.as_bytes(), &index.be32()]))
}

/// The key at `path` from `seed`.
pub fn derive(seed: &[u8], path: &[ChildIndex]) -> Result<ExtendedKey<SigningKey>, KeyError> {
    path.iter().try_fold(master(seed)?, |key, i| child(&key, *i))
}
