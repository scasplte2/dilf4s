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
