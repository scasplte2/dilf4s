//! A refused integer is named by its size: its digits would be work no caller pays for.

#![allow(clippy::unwrap_used, clippy::arithmetic_side_effects, reason = "tests fail by panicking")]

use dilf4s_core::codec::{BigBound, BigIntIn, Codec, INT, LiteralInt};
use dilf4s_core::error::{DecodeReason, IntegerBound, SchemaReason};
use dilf4s_core::{BigInt, CanonicalError, Value};

fn huge() -> BigInt {
    BigInt::from(1u8) << 1_000_000u32
}

/// The widest integer a value holds (`MAX_INTEGER_BITS`).
fn widest() -> Value {
    Value::integer((BigInt::from(1u8) << dilf4s_core::MAX_INTEGER_BITS) - 1u8).unwrap()
}

#[test]
fn native_range_refusal_names_the_size() {
    let failure = INT.decode(&widest()).unwrap_err();
    assert_eq!(
        failure.reason,
        DecodeReason::IntegerRange {
            bits: 33219,
            lower: Some(IntegerBound::Exact { value: -(BigInt::from(1u8) << 64u32) }),
            upper: Some(IntegerBound::Exact { value: (BigInt::from(1u8) << 64u32) - 1u8 }),
        }
    );
    assert_eq!(
        failure.to_string(),
        "<root>: integer of 33219 bits outside -18446744073709551616..18446744073709551615"
    );
}

#[test]
fn big_range_refusals_name_the_size() {
    let codec = BigIntIn {
        lo: Some(BigBound { negative: false, magnitude: &[] }),
        hi: Some(BigBound { negative: false, magnitude: &[1] }),
    };
    let failure = codec.decode(&widest()).unwrap_err();
    assert_eq!(
        failure.reason,
        DecodeReason::IntegerRange {
            bits: 33219,
            lower: Some(IntegerBound::Exact { value: BigInt::from(0u8) }),
            upper: Some(IntegerBound::Exact { value: BigInt::from(1u8) }),
        }
    );
    assert_eq!(failure.to_string(), "<root>: integer of 33219 bits outside 0..1");
    assert_eq!(
        codec.encode(&huge()).unwrap_err(),
        CanonicalError::TypeMismatch {
            reason: SchemaReason::IntegerRange {
                bits: 1_000_001,
                lower: Some(IntegerBound::Exact { value: BigInt::from(0u8) }),
                upper: Some(IntegerBound::Exact { value: BigInt::from(1u8) }),
            }
        }
    );
}

#[test]
fn literal_refusal_names_the_size() {
    let failure = LiteralInt(7).decode(&widest()).unwrap_err();
    assert_eq!(
        failure.reason,
        DecodeReason::IntegerLiteral { expected: IntegerBound::Exact { value: BigInt::from(7u8) }, actual_bits: 33219 }
    );
    assert_eq!(failure.to_string(), "<root>: expected 7, got an integer of 33219 bits");
}

#[test]
fn a_range_end_past_128_bits_is_held_by_its_sign_and_width() {
    let wide = BigBound { negative: false, magnitude: &[1; 17] };
    let failure = BigIntIn { lo: Some(wide), hi: None }.decode(&Value::int(1)).unwrap_err();
    assert_eq!(
        failure.reason,
        DecodeReason::IntegerRange {
            bits: 1,
            lower: Some(IntegerBound::Wide { negative: false, bits: 129 }),
            upper: None
        }
    );
    assert_eq!(failure.to_string(), "<root>: integer of 1 bits outside <129-bit integer>..");
    let failure = BigIntIn { lo: None, hi: Some(BigBound { negative: true, magnitude: &[1; 17] }) }
        .decode(&Value::int(1))
        .unwrap_err();
    assert_eq!(
        failure.reason,
        DecodeReason::IntegerRange {
            bits: 1,
            lower: None,
            upper: Some(IntegerBound::Wide { negative: true, bits: 129 })
        }
    );
    assert_eq!(failure.to_string(), "<root>: integer of 1 bits outside ..-<129-bit integer>");
}
