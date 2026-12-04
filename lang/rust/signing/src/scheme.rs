//! One verification interface over every signature scheme, by type ([`Scheme`]) or by name ([`SchemeId`]).
//!
//! Decoding is the malformed check (a typed [`CryptoError`]); `verify` on decoded values is the validity check
//! (`bool`). The bytes-level form refuses a call with several faults for the first in `conformance.md` section 5's
//! order: the key's, the message's and the signature's widths in argument order, then the key's rules (its point),
//! then the signature's.

use crate::error::{CryptoError, CryptoSubject, SigningScheme};
use crate::util::width;
use crate::{bls, ecdsa, ed25519, ristretto255, schnorr};

/// A fixed-width encoding: the subject a refusal of another width names, and the width.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Encoding {
    /// What the bytes are read as.
    pub subject: CryptoSubject,
    /// Their only width.
    pub width: usize,
}

impl Encoding {
    /// A length measured against the width, or `InvalidEncoding` of the subject.
    pub fn measure(&self, length: usize) -> Result<(), CryptoError> {
        if length == self.width { Ok(()) } else { Err(width(self.subject.clone(), self.width, length)) }
    }
}

/// A signature scheme's decoders and verifier.
pub trait Scheme {
    /// The scheme's name, as `signing.md` and the vectors spell it.
    const NAME: &'static str;
    /// The verifying key's encoding, which [`Scheme::verifying_key`] measures first.
    const VERIFYING_KEY: Encoding;
    /// The signature's encoding, which [`Scheme::signature`] measures first.
    const SIGNATURE: Encoding;
    /// The message's encoding, where the scheme fixes its width (BIP-340's 32 bytes), which [`Scheme::message`]
    /// measures; `None` for a message of any length.
    const MESSAGE: Option<Encoding>;
    /// A decoded, valid verifying key.
    type VerifyingKey;
    /// A decoded signature.
    type Signature;
    /// The message type: bytes, or exactly 32 bytes for BIP-340.
    type Message: ?Sized;

    /// Decodes a verifying key.
    fn verifying_key(bytes: &[u8]) -> Result<Self::VerifyingKey, CryptoError>;
    /// Decodes a signature.
    fn signature(bytes: &[u8]) -> Result<Self::Signature, CryptoError>;
    /// Views bytes as a message: measured only, as no scheme reads a message's bytes to check them.
    fn message(bytes: &[u8]) -> Result<&Self::Message, CryptoError>;
    /// Verifies decoded values.
    fn verify(key: &Self::VerifyingKey, message: &Self::Message, signature: &Self::Signature) -> bool;

    /// The key's, the message's and the signature's lengths measured in argument order: the refusals
    /// [`Scheme::verify_bytes`] gives first, so a caller holding buffers it would copy can refuse them uncopied.
    fn measure(key: usize, message: usize, signature: usize) -> Result<(), CryptoError> {
        Self::VERIFYING_KEY.measure(key)?;
        if let Some(m) = &Self::MESSAGE {
            m.measure(message)?;
        }
        Self::SIGNATURE.measure(signature)
    }

    /// Measures the key, the message and the signature, in argument order, then decodes the key, then the signature,
    /// and verifies (`conformance.md` section 5): so a key that is no point with a signature of another width is
    /// refused for the signature's width.
    fn verify_bytes(key: &[u8], message: &[u8], signature: &[u8]) -> Result<bool, CryptoError> {
        Self::measure(key.len(), message.len(), signature.len())?;
        let message = Self::message(message)?;
        let key = Self::verifying_key(key)?;
        let signature = Self::signature(signature)?;
        Ok(Self::verify(&key, message, &signature))
    }
}

/// The fixed-width encodings of a scheme's verifying keys and signatures, as the scheme its refusals name reads them.
const fn encodings(scheme: SigningScheme, key: usize, signature: usize) -> (Encoding, Encoding) {
    (
        Encoding { subject: CryptoSubject::VerifyingKey { scheme }, width: key },
        Encoding { subject: CryptoSubject::Signature { scheme }, width: signature },
    )
}

macro_rules! scheme {
    ($(#[$doc:meta])* $ty:ident, $name:literal, $encodings:expr, $vk:ty, $sig:ty, $verify:path) => {
        $(#[$doc])*
        #[derive(Clone, Copy, Debug, PartialEq, Eq)]
        pub enum $ty {}

        impl Scheme for $ty {
            const NAME: &'static str = $name;
            const VERIFYING_KEY: Encoding = $encodings.0;
            const SIGNATURE: Encoding = $encodings.1;
            const MESSAGE: Option<Encoding> = None;
            type VerifyingKey = $vk;
            type Signature = $sig;
            type Message = [u8];

            fn verifying_key(bytes: &[u8]) -> Result<$vk, CryptoError> {
                <$vk>::from_bytes(bytes)
            }
            fn signature(bytes: &[u8]) -> Result<$sig, CryptoError> {
                <$sig>::from_bytes(bytes)
            }
            fn message(bytes: &[u8]) -> Result<&[u8], CryptoError> {
                Ok(bytes)
            }
            fn verify(key: &$vk, message: &[u8], signature: &$sig) -> bool {
                $verify(key, message, signature)
            }
        }
    };
}

/// Ed25519's encodings, which its strict and libsodium rules and Ed25519-BIP32's signatures share.
const ED25519: (Encoding, Encoding) =
    encodings(SigningScheme::Ed25519, ed25519::VERIFYING_KEY_LENGTH, ed25519::SIGNATURE_LENGTH);

scheme!(
    /// Ed25519 with ZIP-215 verification (Ed25519-BIP32 signatures verify under it too).
    Ed25519, "Ed25519", ED25519, ed25519::VerifyingKey, ed25519::Signature, ed25519::verify
);
scheme!(
    /// Ed25519 with RFC 8032 strict verification.
    Ed25519Strict, "Ed25519-strict", ED25519, ed25519::VerifyingKey, ed25519::Signature, ed25519::verify_strict
);
scheme!(
    /// Ed25519 with libsodium's verification rule.
    Ed25519Libsodium, "Ed25519-libsodium", ED25519, ed25519::VerifyingKey, ed25519::Signature, ed25519::verify_libsodium
);
scheme!(
    /// P-256 ECDSA.
    P256Ecdsa, "P-256-ECDSA", encodings(SigningScheme::P256Ecdsa, ecdsa::p256::VERIFYING_KEY_LENGTH, ecdsa::p256::SIGNATURE_LENGTH),
    ecdsa::p256::VerifyingKey, ecdsa::p256::Signature, ecdsa::p256::verify
);
scheme!(
    /// secp256k1 ECDSA.
    Secp256k1Ecdsa, "secp256k1-ECDSA",
    encodings(SigningScheme::Secp256k1Ecdsa, ecdsa::secp256k1::VERIFYING_KEY_LENGTH, ecdsa::secp256k1::SIGNATURE_LENGTH),
    ecdsa::secp256k1::VerifyingKey, ecdsa::secp256k1::Signature,
    ecdsa::secp256k1::verify
);
scheme!(
    /// dilf4s tagged Schnorr over secp256k1.
    TaggedSchnorr, "secp256k1-tagged-Schnorr",
    encodings(SigningScheme::Secp256k1TaggedSchnorr, schnorr::tagged::VERIFYING_KEY_LENGTH, schnorr::tagged::SIGNATURE_LENGTH),
    schnorr::tagged::VerifyingKey, schnorr::tagged::Signature,
    schnorr::tagged::verify
);
scheme!(
    /// ristretto255 Schnorr (FROST ciphersuite).
    Ristretto255Schnorr, "ristretto255-Schnorr",
    encodings(SigningScheme::Ristretto255Schnorr, ristretto255::VERIFYING_KEY_LENGTH, ristretto255::SIGNATURE_LENGTH),
    ristretto255::VerifyingKey, ristretto255::Signature,
    ristretto255::verify
);
scheme!(
    /// BLS12-381 with the proof-of-possession ciphersuite.
    BlsPop, "BLS12-381-PoP", encodings(SigningScheme::Bls12381Pop, bls::VERIFYING_KEY_LENGTH, bls::SIGNATURE_LENGTH),
    bls::VerifyingKey, bls::Signature, bls::verify
);

/// BIP-340's encodings.
const BIP340: (Encoding, Encoding) =
    encodings(SigningScheme::Bip340, schnorr::bip340::VERIFYING_KEY_LENGTH, schnorr::bip340::SIGNATURE_LENGTH);

/// Standard BIP-340 over exactly 32-byte messages.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Bip340 {}

impl Scheme for Bip340 {
    const NAME: &'static str = "BIP-340";
    const VERIFYING_KEY: Encoding = BIP340.0;
    const SIGNATURE: Encoding = BIP340.1;
    const MESSAGE: Option<Encoding> = Some(Encoding { subject: CryptoSubject::Bip340Message, width: 32 });
    type VerifyingKey = schnorr::bip340::VerifyingKey;
    type Signature = schnorr::bip340::Signature;
    type Message = [u8; 32];

    fn verifying_key(bytes: &[u8]) -> Result<Self::VerifyingKey, CryptoError> {
        Self::VerifyingKey::from_bytes(bytes)
    }
    fn signature(bytes: &[u8]) -> Result<Self::Signature, CryptoError> {
        Self::Signature::from_bytes(bytes)
    }
    fn message(bytes: &[u8]) -> Result<&[u8; 32], CryptoError> {
        <&[u8; 32]>::try_from(bytes).map_err(|_| width(CryptoSubject::Bip340Message, 32, bytes.len()))
    }
    fn verify(key: &Self::VerifyingKey, message: &[u8; 32], signature: &Self::Signature) -> bool {
        schnorr::bip340::verify(key, message, signature)
    }
}

/// A scheme chosen at run time by name.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SchemeId {
    /// [`Ed25519`] (ZIP-215); Ed25519-BIP32 signatures verify under it too.
    Ed25519,
    /// [`Ed25519Strict`].
    Ed25519Strict,
    /// [`Ed25519Libsodium`].
    Ed25519Libsodium,
    /// [`P256Ecdsa`].
    P256Ecdsa,
    /// [`Secp256k1Ecdsa`].
    Secp256k1Ecdsa,
    /// [`Bip340`].
    Bip340,
    /// [`TaggedSchnorr`].
    TaggedSchnorr,
    /// [`Ristretto255Schnorr`].
    Ristretto255Schnorr,
    /// [`BlsPop`].
    BlsPop,
}

impl SchemeId {
    /// Every scheme.
    pub const ALL: [Self; 9] = [
        Self::Ed25519,
        Self::Ed25519Strict,
        Self::Ed25519Libsodium,
        Self::P256Ecdsa,
        Self::Secp256k1Ecdsa,
        Self::Bip340,
        Self::TaggedSchnorr,
        Self::Ristretto255Schnorr,
        Self::BlsPop,
    ];

    /// The name `signing.md` and the vectors use.
    pub const fn name(self) -> &'static str {
        match self {
            Self::Ed25519 => Ed25519::NAME,
            Self::Ed25519Strict => Ed25519Strict::NAME,
            Self::Ed25519Libsodium => Ed25519Libsodium::NAME,
            Self::P256Ecdsa => P256Ecdsa::NAME,
            Self::Secp256k1Ecdsa => Secp256k1Ecdsa::NAME,
            Self::Bip340 => Bip340::NAME,
            Self::TaggedSchnorr => TaggedSchnorr::NAME,
            Self::Ristretto255Schnorr => Ristretto255Schnorr::NAME,
            Self::BlsPop => BlsPop::NAME,
        }
    }

    /// The scheme with this name.
    pub fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|s| s.name() == name)
    }

    /// The lengths measured as [`Scheme::measure`] measures them: the refusals [`SchemeId::verify_bytes`] gives first.
    pub fn measure(self, key: usize, message: usize, signature: usize) -> Result<(), CryptoError> {
        match self {
            Self::Ed25519 => Ed25519::measure(key, message, signature),
            Self::Ed25519Strict => Ed25519Strict::measure(key, message, signature),
            Self::Ed25519Libsodium => Ed25519Libsodium::measure(key, message, signature),
            Self::P256Ecdsa => P256Ecdsa::measure(key, message, signature),
            Self::Secp256k1Ecdsa => Secp256k1Ecdsa::measure(key, message, signature),
            Self::Bip340 => Bip340::measure(key, message, signature),
            Self::TaggedSchnorr => TaggedSchnorr::measure(key, message, signature),
            Self::Ristretto255Schnorr => Ristretto255Schnorr::measure(key, message, signature),
            Self::BlsPop => BlsPop::measure(key, message, signature),
        }
    }

    /// Bytes-level verification ([`Scheme::verify_bytes`]): every width in argument order, then the key, then the
    /// signature.
    pub fn verify_bytes(self, key: &[u8], message: &[u8], signature: &[u8]) -> Result<bool, CryptoError> {
        match self {
            Self::Ed25519 => Ed25519::verify_bytes(key, message, signature),
            Self::Ed25519Strict => Ed25519Strict::verify_bytes(key, message, signature),
            Self::Ed25519Libsodium => Ed25519Libsodium::verify_bytes(key, message, signature),
            Self::P256Ecdsa => P256Ecdsa::verify_bytes(key, message, signature),
            Self::Secp256k1Ecdsa => Secp256k1Ecdsa::verify_bytes(key, message, signature),
            Self::Bip340 => Bip340::verify_bytes(key, message, signature),
            Self::TaggedSchnorr => TaggedSchnorr::verify_bytes(key, message, signature),
            Self::Ristretto255Schnorr => Ristretto255Schnorr::verify_bytes(key, message, signature),
            Self::BlsPop => BlsPop::verify_bytes(key, message, signature),
        }
    }
}
