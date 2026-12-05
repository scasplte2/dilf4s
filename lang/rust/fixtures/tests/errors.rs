//! An error family: struct and unit variants, `kind()`, `Display`, `Error` and its codec; a choice naming its kinds
//! round-trips; a family of one kind.

#![allow(clippy::expect_used, clippy::unreachable, reason = "tests fail by panicking")]

use dilf4s_core::codec::Model;
use dilf4s_core::error::{DecodeReason, PathSegment};
use dilf4s_core::{DecodeFailure, Preview, Value, json};
use dilf4s_fixtures::generated::fixture_errors::{Failure, FailureKind, Notice, NoticeKind, Outcome, Why};

#[test]
fn each_variant_gives_its_kind_and_renders_its_fields() {
    let broken = Failure::Broken { what: "abcd".into(), size: 3, limit: Some(32) };
    let refused = Failure::Refused { why: Why::Late, r#type: "7".into() };
    assert_eq!(broken.kind(), FailureKind::Broken);
    assert_eq!(Failure::Gone.kind(), FailureKind::Gone);
    assert_eq!(refused.kind(), FailureKind::Refused);
    assert_eq!(broken.to_string(), "Broken (what: abcd, size: 3, limit: Some(32))");
    assert_eq!(Failure::Gone.to_string(), "Gone");
    assert_eq!(refused.to_string(), "Refused (why: late, type: 7)", "a choice of texts renders its wire text");
    let _: &dyn core::error::Error = &broken;
}

#[test]
fn a_preview_field_holds_the_core_preview_and_renders_bounded() {
    let long = "x".repeat(1 << 20);
    let unknown = Failure::Unknown { name: Preview::of(&long) };
    assert_eq!(unknown.kind(), FailureKind::Unknown);
    let Failure::Unknown { name } = &unknown else { unreachable!("built as Unknown") };
    assert_eq!((name.head().len(), name.length()), (32, 1 << 20));
    let shown = unknown.to_string();
    assert_eq!(shown, format!("Unknown (name: \"{}\"… (UTF-8 length {}))", "x".repeat(32), 1 << 20));
}

#[test]
fn a_choice_naming_the_kinds_holds_each_and_round_trips() {
    assert_eq!(Outcome::ALL.len(), 1 + FailureKind::ALL.len());
    for o in Outcome::ALL.into_iter().chain([Outcome::FailureKind(Failure::Gone.kind())]) {
        let bytes = o.to_cbor().expect("encodes");
        assert_eq!(Outcome::from_cbor(&bytes), Ok(o));
    }
    let kind = FailureKind::Refused.to_cbor().expect("encodes");
    assert_eq!(
        Outcome::from_cbor(&kind),
        Ok(Outcome::FailureKind(FailureKind::Refused)),
        "a kind's text is the outcome's"
    );
}

#[test]
fn each_kind_encodes_as_its_kind_and_fields_and_reads_back() {
    let cases = [
        (
            Failure::Broken { what: "abcd".into(), size: 3, limit: Some(32) },
            r#"{"kind":"Broken","what":"abcd","size":3,"limit":32}"#,
        ),
        (Failure::Broken { what: String::new(), size: 0, limit: None }, r#"{"kind":"Broken","what":"","size":0}"#),
        (Failure::Gone, r#"{"kind":"Gone"}"#),
        (Failure::Refused { why: Why::Early, r#type: "0".into() }, r#"{"kind":"Refused","why":"early","type":"0"}"#),
        (
            Failure::Unknown { name: Preview::of(&"n".repeat(33)) },
            &format!(r#"{{"kind":"Unknown","name":{{"head":"{}","length":33}}}}"#, "n".repeat(32)),
        ),
    ];
    for (failure, text) in cases {
        let value = failure.to_value().expect("encodes");
        assert_eq!(value, json::parse(text).expect("canonical JSON"), "{failure}");
        assert_eq!(Failure::from_value(&value), Ok(failure.clone()), "{text}");
        assert_eq!(Failure::from_cbor(&failure.to_cbor().expect("encodes")), Ok(failure), "{text} through CBOR");
    }
}

#[test]
fn a_kind_outside_the_schema_is_refused_by_its_shape() {
    let refusal = |text: &str| Failure::from_value(&json::parse(text).expect("canonical JSON")).expect_err(text);
    assert_eq!(
        refusal(r#"{"kind":"Broken","what":"abcd","size":3,"limit":1025}"#).path,
        vec![PathSegment::Key { key: Preview::of("limit") }],
        "a field outside its range, under its key"
    );
    assert_eq!(
        refusal(r#"{"kind":"Gone","size":3}"#),
        DecodeFailure::new(DecodeReason::UnknownKeys { count: 1, first: Preview::of("size") }),
        "a field another kind has"
    );
    assert_eq!(
        refusal(r#"{"kind":"Missing"}"#),
        DecodeFailure::new(DecodeReason::UnknownTextAlternative { actual: Preview::of("Missing") }).at_key("kind")
    );
    assert!(Failure::from_value(&Value::Null).is_err(), "not a map");
    assert_eq!(
        refusal(r#"{"kind":"Broken","what":"key","size":3}"#).path,
        vec![PathSegment::Key { key: Preview::of("what") }],
        "a pattern's field holds no other text"
    );
}

#[test]
fn each_kind_is_at_its_index_in_all() {
    for (i, k) in FailureKind::ALL.into_iter().enumerate() {
        assert_eq!(k.index(), i, "{k}");
    }
    assert_eq!(NoticeKind::ALL.map(NoticeKind::index), [0]);
}

#[test]
fn a_family_of_one_kind_is_its_one_variant_with_a_kind_of_one() {
    let only = Notice::Only { n: 2 };
    assert_eq!(only.kind(), NoticeKind::Only);
    assert_eq!(NoticeKind::ALL, [NoticeKind::Only]);
    assert_eq!(only.to_string(), "Only (n: 2)");
    let value = only.to_value().expect("encodes");
    assert_eq!(value, json::parse(r#"{"kind":"Only","n":2}"#).expect("canonical JSON"));
    assert_eq!(Notice::from_value(&value), Ok(only));
    assert_eq!(
        Notice::from_value(&json::parse(r#"{"kind":"Other","n":2}"#).expect("canonical JSON")),
        Err(DecodeFailure::new(DecodeReason::UnknownTextAlternative { actual: Preview::of("Other") }).at_key("kind")),
        "a kind it does not have, under its key"
    );
    assert_eq!(
        NoticeKind::from_value(&json::parse(r#""Only""#).expect("canonical JSON")),
        Ok(NoticeKind::Only),
        "its kinds, a closed choice of one"
    );
}
