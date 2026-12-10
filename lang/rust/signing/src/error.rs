//! Typed errors, generated from `shared/schemas/crypto-errors.cddl` (`dilf4s_core::generated::crypto_errors`): each
//! family is an enum whose variants are the Scala reference's cases, its `kind()` the family's kind enum, which the
//! conformance vectors use. A kind added to the schema is a variant here.

use core::fmt;

pub use dilf4s_core::generated::crypto_errors::{
    CryptoBackendOperation, CryptoEncodingReason, CryptoError, CryptoErrorKind, CryptoKeyReason, CryptoSubject,
    DerivationReason, EcrecoverError, EcrecoverKeyFault, KesError, KesErrorKind, KeyError, KeyErrorKind,
    MnemonicReason, PassphraseReason, PathRefusal, SigmaError, SigmaErrorKind, SigmaProverError, SigmaProverErrorKind,
    SigningScheme, VrfError, VrfErrorKind, WordListReason,
};
pub use dilf4s_core::generated::crypto_errors::{
    GroupDecodeReason, KesInconsistency, KesKeyPart, KesMalformedReason, KesSubject, KesTree, SigmaPointRole,
    SigmaPropositionReason, SigmaPropositionType, VrfHashToCurveReason, VrfSubject,
};

/// A derivation path [`crate::keys::path::parse`] refuses: the narrow error of a parse, which converts into
/// [`KeyError::InvalidPath`] so `?` works in a function returning [`KeyError`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PathError {
    /// The first rule the path breaks.
    pub refusal: PathRefusal,
    /// The segment that breaks it, by position (0 is the first after `m`); none for `MissingMaster` and `TooDeep`.
    pub segment: Option<u64>,
    /// The segment's number of digits, for `TooManyDigits` only.
    pub digits: Option<u64>,
}

impl PathError {
    /// The kind, as [`KeyError::kind`] gives it.
    pub const fn kind(&self) -> KeyErrorKind {
        KeyErrorKind::InvalidPath
    }
}

impl fmt::Display for PathError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // as `KeyError::InvalidPath` renders it
        fmt::Display::fmt(&KeyError::from(*self), f)
    }
}

impl core::error::Error for PathError {}

impl From<PathError> for KeyError {
    fn from(e: PathError) -> Self {
        Self::InvalidPath { refusal: e.refusal, segment: e.segment, digits: e.digits }
    }
}

/// Why an entry point that draws from the caller's generator ([`rand_core::CryptoRng`]) made nothing: the generator
/// failed, or the operation refused. The generator is read through `try_fill_bytes`, so its failure is this value,
/// holding the generator's own error, never a panic.
#[cfg(feature = "sign")]
#[derive(Debug)]
pub enum RngError<E> {
    /// The generator's failure, as it gave it; nothing was made.
    Randomness(rand_core::Error),
    /// The operation's refusal.
    Refused(E),
}

#[cfg(feature = "sign")]
impl<E> From<E> for RngError<E> {
    fn from(e: E) -> Self {
        Self::Refused(e)
    }
}

#[cfg(feature = "sign")]
impl<E: core::error::Error + 'static> core::error::Error for RngError<E> {
    /// The operation's refusal; none for the generator's failure, as `rand_core`'s error is an error only with its
    /// `std` feature, which this crate leaves off (the variant holds it).
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Refused(e) => Some(e),
            Self::Randomness(_) => None,
        }
    }
}

#[cfg(feature = "sign")]
impl<E: fmt::Display> fmt::Display for RngError<E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Randomness(e) => write!(f, "the random number generator failed: {e}"),
            Self::Refused(e) => fmt::Display::fmt(e, f),
        }
    }
}
