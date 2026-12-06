//! Both directions between typed data and the canonical data model, with the same shape checks: an encoder refuses
//! every value its decoder would reject, so a schema-described type never encodes to bytes outside its schema. This is
//! the runtime of the models generated from `shared/schemas` (see [`crate::generated`]).

use alloc::boxed::Box;
use alloc::collections::BTreeMap;
use alloc::string::String;
use alloc::vec::Vec;
use core::fmt;
use core::marker::PhantomData;

pub use num_bigint::BigInt;
use num_bigint::Sign;

pub use crate::error::{
    CanonicalError, CodecMisuse, DecodeFailure, DecodeReason, PathSegment, SchemaReason, ValueKind,
};
use crate::error::{DecodeRefusal, HostType, ProfilePattern, bound, ceilinged, size};
pub use crate::preview::Preview;
/// How many levels of a recursive model [`core::fmt::Debug`] shows, as of a [`Value`]: the generated walks elide deeper
/// ones as `…`, so formatting recurses at most this deep.
pub use crate::value::DEBUG_DEPTH;
pub use crate::value::Value;
use crate::value::{MAX_DEPTH, Map, magnitude_bits};
use crate::{cbor, json};

/// Encodes `Target` to a canonical value and decodes it back.
pub trait Codec {
    /// The typed value.
    type Target;

    /// The canonical value of `value`, or why `value` is outside the schema.
    fn encode(&self, value: &Self::Target) -> Result<Value, CanonicalError>;

    /// [`Codec::encode`] for a value at nesting level `depth` (0 at the root). Containers refuse to go past
    /// [`MAX_DEPTH`] before descending, so a deeply nested model is a typed
    /// [`CanonicalError::DepthExceeded`], never a stack overflow. Scalars ignore the depth.
    fn encode_at(&self, value: &Self::Target, depth: usize) -> Result<Value, CanonicalError> {
        let _ = depth;
        self.encode(value)
    }

    /// The typed value of `value`, or why it does not fit the schema, and where.
    fn decode(&self, value: &Value) -> Result<Self::Target, DecodeFailure>;

    /// [`Codec::decode`], if `value` weighs at most `max_weight`: a heavier value is refused in O(1), from its cached
    /// weight, before any of it is read or copied. The codec's own [`Codec::misuse`] is refused first.
    fn decode_within(&self, value: &Value, max_weight: u64) -> Result<Self::Target, DecodeFailure> {
        if let Some(m) = self.misuse() {
            return Err(misuse_refusal(m));
        }
        within_weight(value, max_weight)?;
        self.decode(value)
    }

    /// The codec's misuse, known from how it was built, never from a value: size bounds outside
    /// `0 <= lo <= hi <= `[`cbor::MAX_ENCODED_BYTES`] ([`size_bounds`], conformance.md section 6), its own or a part's.
    /// A codec built from a misused part is misused as it is, so no empty array or map hides it, and each of
    /// [`Codec::encode`], [`Codec::decode`] and [`Codec::decode_within`] refuses it before reading any value. `None`
    /// for a codec with neither bounds nor parts.
    fn misuse(&self) -> Option<CodecMisuse> {
        None
    }
}

/// `Ok` if `value` weighs at most `max_weight`, read from its cached weight in O(1).
fn within_weight(value: &Value, max_weight: u64) -> Result<(), DecodeFailure> {
    if value.weight() > max_weight {
        return Err(over_weight(max_weight));
    }
    Ok(())
}

/// [`Codec::decode_within`]'s refusal of a value heavier than `max_weight`: a constructor that takes a model's typed
/// parts, and bounds them by the weight of the value they encode, refuses them with the same failure.
pub const fn over_weight(max_weight: u64) -> DecodeFailure {
    DecodeFailure::new(DecodeReason::OverWeight { limit: max_weight })
}

/// A type generated from a schema rule: a record, an enumeration or a choice.
pub trait Model: Sized {
    /// The canonical value of `self` at nesting level `depth` (see [`Codec::encode_at`]).
    fn to_value_at(&self, depth: usize) -> Result<Value, CanonicalError>;

    /// The canonical value of `self`.
    fn to_value(&self) -> Result<Value, CanonicalError> {
        self.to_value_at(0)
    }

    /// The typed value of `value`. O([`Value::weight`]) for the parts it decodes: decoding copies shared parts out
    /// (see [`crate::value`]), so decode a caller's value with [`Model::from_value_within`].
    fn from_value(value: &Value) -> Result<Self, DecodeFailure>;

    /// [`Model::from_value`], if `value` weighs at most `max_weight`: a heavier value is refused in O(1), from its
    /// cached weight, before any of it is read or copied.
    fn from_value_within(value: &Value, max_weight: u64) -> Result<Self, DecodeFailure> {
        within_weight(value, max_weight)?;
        Self::from_value(value)
    }

    /// The canonical CBOR of `self`: O(the weight of [`Model::to_value`]), as [`cbor::encode`], whose ceiling it keeps
    /// (a model holding caller values, `any`, may share parts).
    fn to_cbor(&self) -> Result<Vec<u8>, ToCborError> {
        let value = self.to_value().map_err(ToCborError::Canonical)?;
        cbor::encode(&value).map_err(ToCborError::TooLarge)
    }

    /// The typed value of canonical CBOR.
    fn from_cbor(bytes: &[u8]) -> Result<Self, ModelError> {
        let value = cbor::decode(bytes).map_err(ModelError::Canonical)?;
        Self::from_value(&value).map_err(ModelError::Decode)
    }

    /// The typed value of JSON text (canonical-encoding.md section 3).
    fn from_json(text: &str) -> Result<Self, ModelError> {
        let value = json::parse(text).map_err(ModelError::Canonical)?;
        Self::from_value(&value).map_err(ModelError::Decode)
    }
}

/// Why a model has no canonical CBOR ([`Model::to_cbor`]): its value is outside its schema, or its encoding is past the
/// codec ceiling.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ToCborError {
    /// [`Model::to_value`]'s refusal.
    Canonical(CanonicalError),
    /// [`cbor::encode`]'s refusal: the encoding is longer than [`cbor::MAX_ENCODED_BYTES`].
    TooLarge(cbor::TooLarge),
}

impl fmt::Display for ToCborError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Canonical(e) => e.fmt(f),
            Self::TooLarge(e) => e.fmt(f),
        }
    }
}

impl core::error::Error for ToCborError {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Canonical(e) => Some(e),
            Self::TooLarge(e) => Some(e),
        }
    }
}

/// Why bytes or text are not a model: not canonical, or not the model's shape. Its wire form is the generated
/// [`DecodeRefusal`] ([`ModelError::wire`]), which keeps a decode failure's first [`MAX_WIRE_PATH`] path segments.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ModelError {
    /// Not a canonical encoding or JSON text.
    Canonical(CanonicalError),
    /// A canonical value of the wrong shape.
    Decode(DecodeFailure),
}

/// The most path segments a decode refusal's wire form keeps (`decode-refusal` in `codec-errors.cddl`).
pub const MAX_WIRE_PATH: usize = 16;

impl ModelError {
    /// This refusal's wire form: the canonical refusal, or the decode failure's reason, its path's first
    /// [`MAX_WIRE_PATH`] segments and its whole depth.
    pub fn wire(&self) -> DecodeRefusal {
        match self {
            Self::Canonical(cause) => DecodeRefusal::Canonical { cause: cause.clone() },
            Self::Decode(failure) => failure.wire(),
        }
    }
}

impl From<ModelError> for DecodeRefusal {
    /// [`ModelError::wire`], moving the refusal.
    fn from(e: ModelError) -> Self {
        match e {
            ModelError::Canonical(cause) => DecodeRefusal::Canonical { cause },
            ModelError::Decode(failure) => failure.into(),
        }
    }
}

impl fmt::Display for ModelError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Canonical(e) => e.fmt(f),
            Self::Decode(e) => e.fmt(f),
        }
    }
}

impl core::error::Error for ModelError {}

/// An encoder's refusal of a value outside its schema.
const fn mismatch(reason: SchemaReason) -> CanonicalError {
    CanonicalError::TypeMismatch { reason }
}

/// Whether `n` is a size a refusal holds: at most 2^63 - 1, a 64-bit size on the wire (conformance.md section 6).
fn wire_size(n: usize) -> bool {
    u64::try_from(n).is_ok_and(|n| n <= i64::MAX.unsigned_abs())
}

/// Whether `lo` and `hi` are a schema's size bounds: `0 <= lo <= hi <= `[`cbor::MAX_ENCODED_BYTES`] (`hi` unbounded when
/// `None`, `lo` then at most the ceiling), conformance.md section 6. Any other is the codec's own misuse, refused before
/// any value is read, as in every SDK.
fn size_bounds(lo: usize, hi: Option<usize>) -> bool {
    hi.is_none_or(|hi| hi <= cbor::MAX_ENCODED_BYTES) && lo <= hi.unwrap_or(cbor::MAX_ENCODED_BYTES)
}

/// `SchemaSizeBounds`, unless `lo` and `hi` are a schema's size bounds ([`size_bounds`]).
fn bounds_misuse(lo: usize, hi: Option<usize>) -> Option<CodecMisuse> {
    (!size_bounds(lo, hi)).then_some(CodecMisuse::SchemaSizeBounds)
}

/// An encoder's refusal of its codec's misuse ([`Codec::misuse`]).
const fn misused(misuse: CodecMisuse) -> CanonicalError {
    mismatch(SchemaReason::Misuse { misuse })
}

/// A decoder's refusal of its codec's misuse ([`Codec::misuse`]).
const fn misuse_refusal(misuse: CodecMisuse) -> DecodeFailure {
    DecodeFailure::new(DecodeReason::Misuse { misuse })
}

/// A value's kind, as a refusal names it.
pub const fn kind_of_value(value: &Value) -> ValueKind {
    match value {
        Value::Null => ValueKind::Null,
        Value::Bool(_) => ValueKind::Bool,
        Value::Int(_) => ValueKind::Int,
        Value::Rational(_) => ValueKind::Rational,
        Value::Text(_) => ValueKind::Text,
        Value::Bytes(_) => ValueKind::Bytes,
        Value::Array(_) => ValueKind::Array,
        Value::Map(_) => ValueKind::Map,
    }
}

/// The refusal of a value of another kind than the schema's, as a generated decoder refuses it.
pub fn expected(what: ValueKind, value: &Value) -> DecodeFailure {
    DecodeFailure::new(DecodeReason::ExpectedType { expected: alloc::vec![what], actual: kind_of_value(value) })
}

/// The refusal of an integer outside `lo..=hi`, by its sign and bit length.
fn outside(n: &BigInt, lo: Option<BigInt>, hi: Option<BigInt>) -> DecodeFailure {
    DecodeFailure::new(DecodeReason::IntegerRange {
        negative: n.sign() == Sign::Minus,
        bits: magnitude_bits(n),
        lower: lo.map(bound),
        upper: hi.map(bound),
    })
}

/// The refusal of a length outside `lo..=hi` (size bounds, [`size_bounds`]), as `reason` builds it.
fn length(n: usize, lo: usize, hi: Option<usize>, reason: fn(u64, u32, Option<u32>) -> DecodeReason) -> DecodeFailure {
    DecodeFailure::new(reason(size(n), ceilinged(lo), hi.map(ceilinged)))
}

/// Any canonical value, unchanged (CDDL `any`).
#[derive(Clone, Copy, Debug)]
pub struct Any;

impl Codec for Any {
    type Target = Value;
    fn encode(&self, value: &Value) -> Result<Value, CanonicalError> {
        Ok(value.clone())
    }
    fn decode(&self, value: &Value) -> Result<Value, DecodeFailure> {
        Ok(value.clone())
    }
}

/// `bool`.
#[derive(Clone, Copy, Debug)]
pub struct Bool;

impl Codec for Bool {
    type Target = bool;
    fn encode(&self, value: &bool) -> Result<Value, CanonicalError> {
        Ok(Value::Bool(*value))
    }
    fn decode(&self, value: &Value) -> Result<bool, DecodeFailure> {
        match value {
            Value::Bool(b) => Ok(*b),
            other => Err(expected(ValueKind::Bool, other)),
        }
    }
}

/// A bound of a big-integer range, as a sign and big-endian magnitude so that it can be a constant.
#[derive(Clone, Copy, Debug)]
pub struct BigBound {
    /// Whether the bound is negative.
    pub negative: bool,
    /// Its big-endian magnitude.
    pub magnitude: &'static [u8],
}

impl BigBound {
    fn value(self) -> BigInt {
        BigInt::from_bytes_be(if self.negative { Sign::Minus } else { Sign::Plus }, self.magnitude)
    }
}

/// An integer in `lo..=hi`, either side unbounded when `None` (CDDL `int`, `uint`, `nint` and wide ranges).
#[derive(Clone, Copy, Debug)]
pub struct BigIntIn {
    /// The least value, if bounded.
    pub lo: Option<BigBound>,
    /// The greatest value, if bounded.
    pub hi: Option<BigBound>,
}

// CDDL integers follow RFC 8610: major type 0 (`uint`), major type 1 (`nint`), or either (`int`). A wider integer must
// be an explicit range in the schema.

/// CDDL `uint`: 0..2^64-1, as a `u64`.
pub const UINT: U64In = U64In { lo: 0, hi: u64::MAX };
/// CDDL `int`: -2^64..2^64-1, as an `i128` (the narrowest native type holding both major types).
pub const INT: I128In = I128In { lo: -18_446_744_073_709_551_616, hi: 18_446_744_073_709_551_615 };
/// CDDL `nint`: -2^64..-1, as an `i128`.
pub const NINT: I128In = I128In { lo: -18_446_744_073_709_551_616, hi: -1 };

impl BigIntIn {
    fn within(&self, n: &BigInt) -> bool {
        self.lo.is_none_or(|lo| *n >= lo.value()) && self.hi.is_none_or(|hi| *n <= hi.value())
    }
}

impl Codec for BigIntIn {
    type Target = BigInt;
    fn encode(&self, value: &BigInt) -> Result<Value, CanonicalError> {
        if self.within(value) {
            Ok(Value::integer(value.clone())?)
        } else {
            Err(mismatch(SchemaReason::IntegerRange {
                negative: value.sign() == Sign::Minus,
                bits: magnitude_bits(value),
                lower: self.lo.map(|b| bound(b.value())),
                upper: self.hi.map(|b| bound(b.value())),
            }))
        }
    }
    fn decode(&self, value: &Value) -> Result<BigInt, DecodeFailure> {
        match value {
            Value::Int(n) if self.within(n) => Ok(n.as_bigint().clone()),
            Value::Int(n) => Err(outside(n.as_bigint(), self.lo.map(BigBound::value), self.hi.map(BigBound::value))),
            other => Err(expected(ValueKind::Int, other)),
        }
    }
}

macro_rules! native_range {
    ($(#[$doc:meta])* $name:ident, $t:ty) => {
        $(#[$doc])*
        #[derive(Clone, Copy, Debug)]
        pub struct $name {
            /// The least value.
            pub lo: $t,
            /// The greatest value.
            pub hi: $t,
        }

        impl Codec for $name {
            type Target = $t;
            fn encode(&self, value: &$t) -> Result<Value, CanonicalError> {
                if (self.lo..=self.hi).contains(value) {
                    Ok(Value::int(*value))
                } else {
                    let value = BigInt::from(*value);
                    Err(mismatch(SchemaReason::IntegerRange {
                        negative: value.sign() == Sign::Minus,
                        bits: magnitude_bits(&value),
                        lower: Some(bound(BigInt::from(self.lo))),
                        upper: Some(bound(BigInt::from(self.hi))),
                    }))
                }
            }
            fn decode(&self, value: &Value) -> Result<$t, DecodeFailure> {
                match value {
                    Value::Int(n) => <$t>::try_from(n)
                        .ok()
                        .filter(|v| (self.lo..=self.hi).contains(v))
                        .ok_or_else(|| outside(n.as_bigint(), Some(BigInt::from(self.lo)), Some(BigInt::from(self.hi)))),
                    other => Err(expected(ValueKind::Int, other)),
                }
            }
        }
    };
}

native_range!(
    /// An integer range within `u32`.
    U32In, u32
);
native_range!(
    /// An integer range within `u64`.
    U64In, u64
);
native_range!(
    /// An integer range within `i32`.
    I32In, i32
);
native_range!(
    /// An integer range within `i64`.
    I64In, i64
);
native_range!(
    /// An integer range within `i128`.
    I128In, i128
);

/// A byte string of any length.
#[derive(Clone, Copy, Debug)]
pub struct Bytes;

impl Codec for Bytes {
    type Target = Vec<u8>;
    fn encode(&self, value: &Vec<u8>) -> Result<Value, CanonicalError> {
        Ok(Value::bytes(value.as_slice()))
    }
    fn decode(&self, value: &Value) -> Result<Vec<u8>, DecodeFailure> {
        match value {
            Value::Bytes(b) => Ok(b.to_vec()),
            other => Err(expected(ValueKind::Bytes, other)),
        }
    }
}

/// A byte string of `lo` to `hi` bytes (CDDL `bytes .size (lo..hi)`).
/// Bounds other than `0 <= lo <= hi <= `[`cbor::MAX_ENCODED_BYTES`] ([`size_bounds`]) make a codec that refuses every
/// value as its misuse (`SchemaSizeBounds`), before reading it.
#[derive(Clone, Copy, Debug)]
pub struct SizedBytes {
    /// The least length.
    pub lo: usize,
    /// The greatest length, if bounded.
    pub hi: Option<usize>,
}

impl SizedBytes {
    fn fits(&self, n: usize) -> bool {
        n >= self.lo && self.hi.is_none_or(|hi| n <= hi)
    }
}

impl Codec for SizedBytes {
    type Target = Vec<u8>;
    fn misuse(&self) -> Option<CodecMisuse> {
        bounds_misuse(self.lo, self.hi)
    }
    fn encode(&self, value: &Vec<u8>) -> Result<Value, CanonicalError> {
        if let Some(m) = self.misuse() {
            return Err(misused(m));
        }
        if self.fits(value.len()) {
            Ok(Value::bytes(value.as_slice()))
        } else {
            Err(mismatch(SchemaReason::ByteLength {
                actual: size(value.len()),
                lower: ceilinged(self.lo),
                upper: self.hi.map(ceilinged),
            }))
        }
    }
    fn decode(&self, value: &Value) -> Result<Vec<u8>, DecodeFailure> {
        if let Some(m) = self.misuse() {
            return Err(misuse_refusal(m));
        }
        match value {
            Value::Bytes(b) if self.fits(b.len()) => Ok(b.to_vec()),
            Value::Bytes(b) => Err(length(b.len(), self.lo, self.hi, |actual, lower, upper| {
                DecodeReason::ByteLength { actual, lower, upper }
            })),
            other => Err(expected(ValueKind::Bytes, other)),
        }
    }
}

/// A byte string of exactly `N` bytes (CDDL `bytes .size N`), held as an array. Its size bounds are `N` and `N`, so an
/// `N` past [`cbor::MAX_ENCODED_BYTES`] is its misuse (`SchemaSizeBounds`, [`size_bounds`]), refused before any value
/// is read, as every other codec's bounds are (and the generator refuses such a schema).
#[derive(Clone, Copy, Debug)]
pub struct FixedBytes<const N: usize>;

impl<const N: usize> Codec for FixedBytes<N> {
    type Target = [u8; N];
    fn misuse(&self) -> Option<CodecMisuse> {
        bounds_misuse(N, Some(N))
    }
    fn encode(&self, value: &[u8; N]) -> Result<Value, CanonicalError> {
        if let Some(m) = self.misuse() {
            return Err(misused(m));
        }
        Ok(Value::bytes(value.as_slice()))
    }
    fn decode(&self, value: &Value) -> Result<[u8; N], DecodeFailure> {
        if let Some(m) = self.misuse() {
            return Err(misuse_refusal(m));
        }
        match value {
            Value::Bytes(b) => <[u8; N]>::try_from(&**b).map_err(|_| {
                length(b.len(), N, Some(N), |actual, lower, upper| DecodeReason::ByteLength { actual, lower, upper })
            }),
            other => Err(expected(ValueKind::Bytes, other)),
        }
    }
}

/// Text of any length.
#[derive(Clone, Copy, Debug)]
pub struct Text;

impl Codec for Text {
    type Target = String;
    fn encode(&self, value: &String) -> Result<Value, CanonicalError> {
        Ok(Value::text(value.as_str()))
    }
    fn decode(&self, value: &Value) -> Result<String, DecodeFailure> {
        match value {
            Value::Text(t) => Ok(String::from(t.as_str())),
            other => Err(expected(ValueKind::Text, other)),
        }
    }
}

/// Text whose UTF-8 encoding is `lo` to `hi` bytes long (RFC 8610 `.size` on a text string counts bytes).
/// Bounds other than `0 <= lo <= hi <= `[`cbor::MAX_ENCODED_BYTES`] ([`size_bounds`]) make a codec that refuses every
/// value as its misuse (`SchemaSizeBounds`), before reading it.
#[derive(Clone, Copy, Debug)]
pub struct SizedText {
    /// The least length in bytes.
    pub lo: usize,
    /// The greatest length in bytes, if bounded.
    pub hi: Option<usize>,
}

impl Codec for SizedText {
    type Target = String;
    fn misuse(&self) -> Option<CodecMisuse> {
        bounds_misuse(self.lo, self.hi)
    }
    fn encode(&self, value: &String) -> Result<Value, CanonicalError> {
        if let Some(m) = self.misuse() {
            return Err(misused(m));
        }
        let n = value.len();
        if n >= self.lo && self.hi.is_none_or(|hi| n <= hi) {
            Ok(Value::text(value.as_str()))
        } else {
            Err(mismatch(SchemaReason::TextLength {
                actual: size(n),
                lower: ceilinged(self.lo),
                upper: self.hi.map(ceilinged),
            }))
        }
    }
    fn decode(&self, value: &Value) -> Result<String, DecodeFailure> {
        if let Some(m) = self.misuse() {
            return Err(misuse_refusal(m));
        }
        match value {
            Value::Text(t) if t.len() >= self.lo && self.hi.is_none_or(|hi| t.len() <= hi) => {
                Ok(String::from(t.as_str()))
            }
            Value::Text(t) => Err(length(t.len(), self.lo, self.hi, |actual, lower, upper| DecodeReason::TextLength {
                actual,
                lower,
                upper,
            })),
            other => Err(expected(ValueKind::Text, other)),
        }
    }
}

/// The `.regexp` patterns the schemas use. A generator accepts only these, so every SDK checks them identically
/// without a regular-expression engine.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TextPattern {
    /// `([0-9a-f]{2})*`: lowercase hex of whole bytes.
    Hex,
    /// `0x([0-9a-f]{2})*`: the same, `0x`-prefixed.
    Hex0x,
    /// `0|[1-9][0-9]*`: a non-negative decimal with no leading zero.
    Decimal,
    /// `[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*`: a versioned-trie state key's grammar (versioned-trie.md
    /// section 2), without the length limits the domain checks.
    StateKey,
}

impl TextPattern {
    /// The pattern as written in the schema.
    pub const fn source(self) -> &'static str {
        match self {
            Self::Hex => "([0-9a-f]{2})*",
            Self::Hex0x => "0x([0-9a-f]{2})*",
            Self::Decimal => "0|[1-9][0-9]*",
            Self::StateKey => "[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*",
        }
    }

    /// The pattern as a refusal names it.
    pub const fn profile(self) -> ProfilePattern {
        match self {
            Self::Hex => ProfilePattern::Hex,
            Self::Hex0x => ProfilePattern::Hex0x,
            Self::Decimal => ProfilePattern::Decimal,
            Self::StateKey => ProfilePattern::StateKey,
        }
    }

    /// Whether the whole of `text` matches.
    pub fn matches(self, text: &str) -> bool {
        let lower_hex =
            |s: &str| s.len().is_multiple_of(2) && s.bytes().all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b));
        match self {
            Self::Hex => lower_hex(text),
            Self::Hex0x => text.strip_prefix("0x").is_some_and(lower_hex),
            Self::Decimal => {
                text == "0" || (!text.starts_with('0') && !text.is_empty() && text.bytes().all(|b| b.is_ascii_digit()))
            }
            // every `/`-separated segment: [a-z0-9] then [a-z0-9._-]*
            Self::StateKey => text.split('/').all(|segment| {
                !segment.is_empty()
                    && segment.bytes().enumerate().all(|(i, b)| {
                        b.is_ascii_lowercase() || b.is_ascii_digit() || (i > 0 && matches!(b, b'.' | b'_' | b'-'))
                    })
            }),
        }
    }
}

/// Text matching a [`TextPattern`] (CDDL `text .regexp`).
#[derive(Clone, Copy, Debug)]
pub struct Matching(pub TextPattern);

impl Codec for Matching {
    type Target = String;
    fn encode(&self, value: &String) -> Result<Value, CanonicalError> {
        if self.0.matches(value) {
            Ok(Value::text(value.as_str()))
        } else {
            Err(mismatch(SchemaReason::PatternMismatch { pattern: self.0.profile(), actual: Preview::of(value) }))
        }
    }
    fn decode(&self, value: &Value) -> Result<String, DecodeFailure> {
        match value {
            Value::Text(t) if self.0.matches(t) => Ok(String::from(t.as_str())),
            Value::Text(t) => Err(DecodeFailure::new(DecodeReason::PatternMismatch {
                pattern: self.0.profile(),
                actual: Preview::of(t),
            })),
            other => Err(expected(ValueKind::Text, other)),
        }
    }
}

/// Text of `lo` to `hi` UTF-8 bytes matching `pattern` (`(text .size (lo..hi)) .regexp "pattern"`): the size first,
/// so a text past it is refused by its length before the pattern reads it.
#[derive(Clone, Copy, Debug)]
pub struct SizedMatching {
    /// The pattern.
    pub pattern: TextPattern,
    /// The least length in bytes.
    pub lo: usize,
    /// The greatest length in bytes, if bounded.
    pub hi: Option<usize>,
}

impl Codec for SizedMatching {
    type Target = String;
    fn misuse(&self) -> Option<CodecMisuse> {
        bounds_misuse(self.lo, self.hi)
    }
    fn encode(&self, value: &String) -> Result<Value, CanonicalError> {
        SizedText { lo: self.lo, hi: self.hi }.encode(value)?;
        Matching(self.pattern).encode(value)
    }
    fn decode(&self, value: &Value) -> Result<String, DecodeFailure> {
        SizedText { lo: self.lo, hi: self.hi }.decode(value)?;
        Matching(self.pattern).decode(value)
    }
}

/// Exactly the text `.0`; the typed value carries nothing, so a record leaves the field out.
#[derive(Clone, Copy, Debug)]
pub struct LiteralText(pub &'static str);

impl Codec for LiteralText {
    type Target = ();
    fn encode(&self, (): &()) -> Result<Value, CanonicalError> {
        Ok(Value::text(self.0))
    }
    fn decode(&self, value: &Value) -> Result<(), DecodeFailure> {
        match value {
            Value::Text(t) if t == self.0 => Ok(()),
            Value::Text(t) => Err(DecodeFailure::new(DecodeReason::TextLiteral {
                expected: Preview::of(self.0),
                actual: Preview::of(t),
            })),
            other => Err(expected(ValueKind::Text, other)),
        }
    }
}

/// Exactly the integer `.0`; the typed value carries nothing, so a record leaves the field out.
#[derive(Clone, Copy, Debug)]
pub struct LiteralInt(pub i64);

impl Codec for LiteralInt {
    type Target = ();
    fn encode(&self, (): &()) -> Result<Value, CanonicalError> {
        Ok(Value::int(self.0))
    }
    fn decode(&self, value: &Value) -> Result<(), DecodeFailure> {
        match value {
            Value::Int(n) if **n == BigInt::from(self.0) => Ok(()),
            Value::Int(n) => Err(DecodeFailure::new(DecodeReason::IntegerLiteral {
                expected: bound(BigInt::from(self.0)),
                negative: n.as_bigint().sign() == Sign::Minus,
                actual_bits: magnitude_bits(n.as_bigint()),
            })),
            other => Err(expected(ValueKind::Int, other)),
        }
    }
}

/// The most values an array can hold: its layout, `size_of::<Value>()` bytes each, never passes `isize::MAX` bytes.
pub const MAX_VALUES: usize = isize::MAX.unsigned_abs() / core::mem::size_of::<Value>();

/// The most values an encoded array reserves before its first element is encoded; past it, it grows as they are built.
const RESERVED_VALUES: usize = 1 << 10;

/// A homogeneous array of `min` to `max` elements.
/// Bounds other than `0 <= min <= max <= `[`cbor::MAX_ENCODED_BYTES`] ([`size_bounds`]), or a misused element
/// ([`Codec::misuse`]), make a codec that refuses every value as its misuse (`SchemaSizeBounds`), before reading it. An array of a zero-sized type may be any length in
/// no memory: encoding refuses one past 2^63 - 1 as `ValueType` (`Int64`), checked before its length against the bounds,
/// and then, unbounded, one longer than any array of values whose encoding is within the ceiling (each element is at
/// least a byte) as `ValueType` (`Array`), each before any element is encoded.
#[derive(Clone, Copy, Debug)]
pub struct VecOf<C> {
    /// The element codec.
    pub element: C,
    /// The least number of elements.
    pub min: usize,
    /// The greatest number of elements, if bounded.
    pub max: Option<usize>,
}

impl<C: Codec> VecOf<C> {
    fn fits(&self, n: usize) -> bool {
        n >= self.min && self.max.is_none_or(|m| n <= m)
    }
}

impl<C: Codec> Codec for VecOf<C> {
    type Target = Vec<C::Target>;
    fn encode(&self, value: &Vec<C::Target>) -> Result<Value, CanonicalError> {
        self.encode_at(value, 0)
    }
    fn misuse(&self) -> Option<CodecMisuse> {
        bounds_misuse(self.min, self.max).or_else(|| self.element.misuse())
    }
    fn encode_at(&self, value: &Vec<C::Target>, depth: usize) -> Result<Value, CanonicalError> {
        if let Some(m) = self.misuse() {
            return Err(misused(m));
        }
        let inner = nested(depth)?;
        // an array of a zero-sized type may have any length in no memory: one past 2^63 - 1 is no 64-bit size, refused
        // before a refusal could report it or its elements are built
        if !wire_size(value.len()) {
            return Err(mismatch(SchemaReason::ValueType { expected: HostType::Int64 }));
        }
        if !self.fits(value.len()) {
            return Err(mismatch(SchemaReason::ArrayLength {
                actual: size(value.len()),
                lower: ceilinged(self.min),
                upper: self.max.map(ceilinged),
            }));
        }
        // a zero-sized type's array may be any length in no memory: one longer than an encoding within the ceiling
        // holds (its head, then at least a byte per element), or than any array of values can be, is refused before an
        // element is encoded, never a capacity overflow or a value no encoding could hold. The values grow as they are
        // built, from at most RESERVED_VALUES, so an element's refusal comes before any large allocation
        if value.len() > MAX_VALUES || !cbor::shortest_fits(value.len()) {
            return Err(mismatch(SchemaReason::ValueType { expected: HostType::Array }));
        }
        let mut items = Vec::with_capacity(value.len().min(RESERVED_VALUES));
        for x in value {
            let item = self.element.encode_at(x, inner)?;
            // each element is encoded before the values grow for it, and they grow at most to the array's length,
            // which MAX_VALUES bounds, so a growth's layout never overflows (Vec's own doubling could pass it)
            if items.len() == items.capacity() {
                items.reserve_exact(items.len().min(value.len().saturating_sub(items.len())));
            }
            items.push(item);
        }
        Value::array(items)
    }
    fn decode(&self, value: &Value) -> Result<Vec<C::Target>, DecodeFailure> {
        if let Some(m) = self.misuse() {
            return Err(misuse_refusal(m));
        }
        match value {
            Value::Array(a) if self.fits(a.items().len()) => {
                a.items().iter().enumerate().map(|(i, v)| self.element.decode(v).map_err(|e| e.at_index(i))).collect()
            }
            Value::Array(a) => Err(length(a.items().len(), self.min, self.max, |actual, lower, upper| {
                DecodeReason::ArrayLength { actual, lower, upper }
            })),
            other => Err(expected(ValueKind::Array, other)),
        }
    }
}

/// A map with arbitrary text keys and values of one type (CDDL `{ * text => T }`). A misused value codec
/// ([`Codec::misuse`]) is its misuse, refused before any value is read.
#[derive(Clone, Copy, Debug)]
pub struct TextMapOf<C>(pub C);

impl<C: Codec> Codec for TextMapOf<C> {
    type Target = BTreeMap<String, C::Target>;
    fn encode(&self, value: &BTreeMap<String, C::Target>) -> Result<Value, CanonicalError> {
        self.encode_at(value, 0)
    }
    fn misuse(&self) -> Option<CodecMisuse> {
        self.0.misuse()
    }
    fn encode_at(&self, value: &BTreeMap<String, C::Target>, depth: usize) -> Result<Value, CanonicalError> {
        if let Some(m) = self.misuse() {
            return Err(misused(m));
        }
        let inner = nested(depth)?;
        let entries = value
            .iter()
            .map(|(k, v)| self.0.encode_at(v, inner).map(|e| (k.clone(), e)))
            .collect::<Result<Vec<_>, _>>()?;
        Value::map(entries)
    }
    fn decode(&self, value: &Value) -> Result<BTreeMap<String, C::Target>, DecodeFailure> {
        if let Some(m) = self.misuse() {
            return Err(misuse_refusal(m));
        }
        match value {
            Value::Map(m) => m
                .entries()
                .map(|(k, v)| self.0.decode(v).map(|d| (String::from(k.as_str()), d)).map_err(|e| e.at_key(k.as_str())))
                .collect(),
            other => Err(expected(ValueKind::Map, other)),
        }
    }
}

/// A generated [`Model`] type.
pub struct ModelOf<T>(PhantomData<fn() -> T>);

impl<T> ModelOf<T> {
    /// The codec of `T`.
    pub const NEW: Self = Self(PhantomData);
}

impl<T> Clone for ModelOf<T> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<T> Copy for ModelOf<T> {}

impl<T> fmt::Debug for ModelOf<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("ModelOf")
    }
}

impl<T: Model> Codec for ModelOf<T> {
    type Target = T;
    fn encode(&self, value: &T) -> Result<Value, CanonicalError> {
        value.to_value()
    }
    fn encode_at(&self, value: &T, depth: usize) -> Result<Value, CanonicalError> {
        value.to_value_at(depth)
    }
    fn decode(&self, value: &Value) -> Result<T, DecodeFailure> {
        T::from_value(value)
    }
}

/// A boxed value, for fields that make a type recursive.
#[derive(Clone, Copy, Debug)]
pub struct Boxed<C>(pub C);

impl<C: Codec> Codec for Boxed<C> {
    type Target = Box<C::Target>;
    fn misuse(&self) -> Option<CodecMisuse> {
        self.0.misuse()
    }
    fn encode(&self, value: &Box<C::Target>) -> Result<Value, CanonicalError> {
        self.0.encode(value)
    }
    fn encode_at(&self, value: &Box<C::Target>, depth: usize) -> Result<Value, CanonicalError> {
        self.0.encode_at(value, depth)
    }
    fn decode(&self, value: &Value) -> Result<Box<C::Target>, DecodeFailure> {
        self.0.decode(value).map(Box::new)
    }
}

// ------------------------------------------------------------------------------------------------ records

/// The nesting level inside a container at `depth`, if a container fits there.
pub fn nested(depth: usize) -> Result<usize, CanonicalError> {
    if depth >= MAX_DEPTH {
        Err(CanonicalError::DepthExceeded { limit: crate::error::size(MAX_DEPTH) })
    } else {
        Ok(depth.saturating_add(1))
    }
}

/// One entry of an encoded record, its value at nesting level `depth`.
pub fn field<C: Codec>(
    key: &str,
    codec: &C,
    value: &C::Target,
    depth: usize,
) -> Result<Option<(String, Value)>, CanonicalError> {
    codec.encode_at(value, depth).map(|v| Some((String::from(key), v)))
}

/// One optional entry: `None` (an absent field) is left out, never written as null. A misused codec
/// ([`Codec::misuse`]) is refused first, so an absent field never hides it.
pub fn optional_field<C: Codec>(
    key: &str,
    codec: &C,
    value: Option<&C::Target>,
    depth: usize,
) -> Result<Option<(String, Value)>, CanonicalError> {
    if let Some(m) = codec.misuse() {
        return Err(misused(m));
    }
    value.map_or(Ok(None), |v| field(key, codec, v, depth))
}

/// The map of a record's entries.
pub fn record(entries: impl IntoIterator<Item = Option<(String, Value)>>) -> Result<Value, CanonicalError> {
    Value::map(entries.into_iter().flatten())
}

/// The entries of a record being decoded: a map with no keys beyond those allowed.
pub struct Fields<'a>(&'a Map);

impl<'a> Fields<'a> {
    /// The fields of `value`, which must be a map whose keys are all in `allowed`. A refusal counts the unknown keys and
    /// previews the first in canonical order, in one pass; it never lists them.
    pub fn of(value: &'a Value, allowed: &[&str]) -> Result<Self, DecodeFailure> {
        match value {
            Value::Map(m) => {
                let mut unknown = m.entries().map(|(k, _)| k.as_str()).filter(|k| !allowed.contains(k));
                match unknown.next() {
                    None => Ok(Self(m)),
                    Some(first) => {
                        let count = size(unknown.count().saturating_add(1));
                        Err(DecodeFailure::new(DecodeReason::UnknownKeys { count, first: Preview::of(first) }))
                    }
                }
            }
            other => Err(expected(ValueKind::Map, other)),
        }
    }

    /// The value at `key`, which must be present. A misused codec ([`Codec::misuse`]) is refused at `key` before the
    /// key is looked up, so an absent field never hides it.
    pub fn required<C: Codec>(&self, key: &str, codec: &C) -> Result<C::Target, DecodeFailure> {
        misused_at(key, codec)?;
        codec.decode(self.value(key)?).map_err(|e| e.at_key(key))
    }

    /// The canonical value at `key`, which must be present, borrowed: a decoder that checks it in place reads it here.
    pub fn value(&self, key: &str) -> Result<&'a Value, DecodeFailure> {
        self.0.get(key).ok_or_else(|| missing(key))
    }

    /// The value at `key`, if present. A misused codec is refused at `key` first, as [`Fields::required`] refuses it.
    pub fn optional<C: Codec>(&self, key: &str, codec: &C) -> Result<Option<C::Target>, DecodeFailure> {
        misused_at(key, codec)?;
        self.0.get(key).map(|v| codec.decode(v).map_err(|e| e.at_key(key))).transpose()
    }
}

/// A field codec's misuse, refused at its key, as a value it is given would be.
fn misused_at<C: Codec>(key: &str, codec: &C) -> Result<(), DecodeFailure> {
    codec.misuse().map_or(Ok(()), |m| Err(misuse_refusal(m).at_key(key)))
}

/// The refusal of a map without the key `key`, as a generated decoder refuses it.
pub fn missing(key: &str) -> DecodeFailure {
    DecodeFailure::new(DecodeReason::MissingKey { key: Preview::of(key) })
}

/// The alternative of a choice that `value` fits, as its index: a record (numbered first, in order) whose required
/// keys are all present and which allows every key present, or one of the text literals (numbered after the records).
/// The generator only accepts choices where at most one record fits, and only indices of the alternatives given are
/// returned, so a generated decoder's last alternative takes every index past the others. Its refusals are
/// [`select`]'s.
pub fn select_alternative(
    value: &Value,
    records: &[(&[&str], &[&str])],
    texts: &[&str],
) -> Result<usize, DecodeFailure> {
    if records.is_empty() && texts.is_empty() {
        return Err(no_alternatives());
    }
    match value {
        Value::Map(m) if !records.is_empty() => {
            records.iter().position(|(required, all)| fits(m, required, all)).ok_or_else(|| no_record(m))
        }
        Value::Text(t) if !texts.is_empty() => {
            texts.iter().position(|x| x == t).map(|i| records.len().saturating_add(i)).ok_or_else(|| no_text(t))
        }
        other => Err(wrong_kind(other, !records.is_empty(), !texts.is_empty())),
    }
}

/// The tag of the alternative of a choice that `value` fits, as [`select_alternative`] chooses it, with the same
/// refusals: a hand-written decoder that mirrors a generated one matches on its own closed tags, never on an index.
/// A map when the choice has records, a text when it has texts: a value of any other kind (a map with no records to
/// fit, a text with no texts to be) is `ExpectedType`, expecting the kinds the choice has; a map that fits no record
/// is `NoMapAlternative`, and a text that is none of the texts `UnknownTextAlternative`. A choice of no alternatives
/// is the codec's misuse, refused before the value is read.
pub fn select<T: Copy>(
    value: &Value,
    records: &[(&[&str], &[&str], T)],
    texts: &[(&str, T)],
) -> Result<T, DecodeFailure> {
    if records.is_empty() && texts.is_empty() {
        return Err(no_alternatives());
    }
    match value {
        Value::Map(m) if !records.is_empty() => records
            .iter()
            .find(|(required, all, _)| fits(m, required, all))
            .map(|(_, _, tag)| *tag)
            .ok_or_else(|| no_record(m)),
        Value::Text(t) if !texts.is_empty() => {
            texts.iter().find(|(x, _)| *x == t.as_str()).map(|(_, tag)| *tag).ok_or_else(|| no_text(t))
        }
        other => Err(wrong_kind(other, !records.is_empty(), !texts.is_empty())),
    }
}

/// The refusal of a choice, or a family, of no alternatives: a schema no generator emits, so the codec's misuse.
const fn no_alternatives() -> DecodeFailure {
    DecodeFailure::new(DecodeReason::Misuse { misuse: CodecMisuse::SchemaNames })
}

/// A family or an enumeration of no cases: the codec's own fault, the same tag in every SDK, before any value is read.
const fn no_cases() -> DecodeFailure {
    DecodeFailure::new(DecodeReason::Misuse { misuse: CodecMisuse::SchemaCases })
}

/// Whether a map fits a record alternative: every required key present, and no key outside the allowed ones. The
/// schema's keys are looked up in the map, and the map's checked against the schema's: nothing is copied.
fn fits(m: &Map, required: &[&str], all: &[&str]) -> bool {
    required.iter().all(|r| m.get(r).is_some()) && m.entries().all(|(k, _)| all.contains(&k.as_str()))
}

/// A choice's refusal of a map no record alternative fits.
fn no_record(m: &Map) -> DecodeFailure {
    DecodeFailure::new(DecodeReason::NoMapAlternative { keys: size(m.entries().len()) })
}

/// A choice's refusal of a text that is none of its text alternatives.
fn no_text(t: &str) -> DecodeFailure {
    DecodeFailure::new(DecodeReason::UnknownTextAlternative { actual: Preview::of(t) })
}

/// A choice's refusal of a value of a kind it has no alternative of: it expects a map when it has records, then a
/// text when it has texts.
fn wrong_kind(value: &Value, records: bool, texts: bool) -> DecodeFailure {
    let expected =
        [(records, ValueKind::Map), (texts, ValueKind::Text)].into_iter().filter(|(has, _)| *has).map(|(_, k)| k);
    DecodeFailure::new(DecodeReason::ExpectedType { expected: expected.collect(), actual: kind_of_value(value) })
}

/// An error family's kind, by its index in `kinds`, checked cheapest first: a map, holding `"kind"`, a text, one of
/// `kinds` (compared, never hashed). The kind decides which keys the rest of the map may hold, so it is read before
/// them. A family of no kinds is the codec's misuse, refused before the value is read.
pub fn kind_of(value: &Value, kinds: &[&str]) -> Result<usize, DecodeFailure> {
    if kinds.is_empty() {
        return Err(no_cases());
    }
    let Value::Map(m) = value else { return Err(expected(ValueKind::Map, value)) };
    match m.get("kind").ok_or_else(|| missing("kind"))? {
        Value::Text(t) => kinds.iter().position(|k| k == t).ok_or_else(|| {
            DecodeFailure::new(DecodeReason::UnknownTextAlternative { actual: Preview::of(t) }).at_key("kind")
        }),
        other => Err(expected(ValueKind::Text, other).at_key("kind")),
    }
}

/// The case of an enumeration a value is, by the index of its wire integer in `wires`, compared without a range check
/// first, so an integer of any width is compared: an integer that is none of them is refused by the enumeration's type
/// name and its bit length, never its digits. Only indices of `wires` are returned, so a generated decoder's last case
/// takes every index past the others.
pub fn enum_case(value: &Value, wires: &[i128], name: &str) -> Result<usize, DecodeFailure> {
    if wires.is_empty() {
        return Err(no_cases());
    }
    let Value::Int(n) = value else { return Err(expected(ValueKind::Int, value)) };
    // an integer wider than `i128` is no wire: it is compared by failing to convert, never range-checked first
    let held = i128::try_from(n).ok();
    wires.iter().position(|w| held == Some(*w)).ok_or_else(|| {
        DecodeFailure::new(DecodeReason::UnknownEnumInteger {
            enum_name: Preview::of(name),
            negative: n.as_bigint().sign() == Sign::Minus,
            actual_bits: magnitude_bits(n.as_bigint()),
        })
    })
}

/// A [`Preview`] by its normative fields, `{"head": text, "length": uint}` (docs/specs/conformance.md section 8):
/// decoded only as [`Preview::of`] could have built it, its length at most [`crate::preview::MAX_DECODED_LENGTH`].
/// It is the only way to build a decoded preview.
#[derive(Clone, Copy, Debug)]
pub struct Previewed;

/// A decoded preview's length.
const PREVIEW_LENGTH: U64In = U64In { lo: 0, hi: crate::preview::MAX_DECODED_LENGTH };

impl Codec for Previewed {
    type Target = Preview;
    fn encode(&self, value: &Preview) -> Result<Value, CanonicalError> {
        self.encode_at(value, 0)
    }
    fn encode_at(&self, value: &Preview, depth: usize) -> Result<Value, CanonicalError> {
        nested(depth)?;
        record([
            Some((String::from("head"), Value::text(value.head()))),
            Some((String::from("length"), PREVIEW_LENGTH.encode(&value.length())?)),
        ])
    }
    /// The head is read in place and copied only once [`Preview::decoded`]'s checks pass, so a long head is never
    /// copied whole.
    fn decode(&self, value: &Value) -> Result<Preview, DecodeFailure> {
        let fields = Fields::of(value, &["head", "length"])?;
        let head = match fields.value("head")? {
            Value::Text(t) => t.as_str(),
            other => return Err(expected(ValueKind::Text, other).at_key("head")),
        };
        let length = fields.required("length", &PREVIEW_LENGTH)?;
        Preview::decoded(head, length).map_err(|refusal| DecodeFailure::new(DecodeReason::InvalidPreview { refusal }))
    }
}
