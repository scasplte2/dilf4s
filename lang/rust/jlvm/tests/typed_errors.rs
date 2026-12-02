//! The evaluator's and the proved call's errors are typed (AGENTS.md): every failure is a closed reason with structured
//! payloads and its typed cause, and a message exists only as a reason's `Display`. The source guard refuses the
//! string-valued error shapes in `src/` and in the proved call (`zk/cases/src/call.rs`); the cases below assert exact
//! reasons, payloads and retained causes.

#![allow(clippy::panic, reason = "tests fail by panicking")]

extern crate alloc;

use alloc::collections::BTreeMap;
use core::error::Error as _;
use std::path::{Path, PathBuf};

use dilf4s_core::Preview;
use dilf4s_core::generated::codec_errors::NotJson;
use dilf4s_jlvm::{
    ArgumentCount, ArithmeticReason, Config, CryptoCause, CryptoReason, DomainReason, Gas, GasLimit, GasSchedule, Jlvm,
    JlvmError, JlvmErrorView, LimitReason, MalformedReason, Native, Op, RemovedOp, Role, Site, TypeReason, Value,
    ValueKind, parse,
};

/// Whitespace-free spellings of a string-valued error: a `String` error channel or payload, or an error built from
/// text chosen where it is raised.
const FORBIDDEN: &[&str] = &[
    ",String>",
    "Err(format!",
    "Err(alloc::format!",
    "Err(String::from",
    "Err(String::new",
    "map_err(|e|format!",
    "map_err(|e|alloc::format!",
    "map_err(|e|e.to_string())",
    "map_err(|_|format!",
    "map_err(|_|alloc::format!",
    "message:String",
    "reason:String",
    "implInto<String>",
    ",String,>",
    "::String>",
    "::String,>",
    ",&'staticstr>",
    ",&'staticstr,>",
    ",&str>",
    ",&str,>",
    "(&'staticstr)",
];

fn sources() -> Vec<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files: Vec<PathBuf> = std::fs::read_dir(root.join("src"))
        .unwrap_or_else(|e| panic!("src: {e}"))
        .map(|entry| entry.unwrap_or_else(|e| panic!("src: {e}")).path())
        .filter(|p| p.extension().is_some_and(|x| x == "rs"))
        .collect();
    files.push(root.join("../zk/cases/src/call.rs"));
    files.sort();
    files
}

#[test]
fn no_string_valued_error_remains() {
    let files = sources();
    assert_eq!(files.len(), 16, "the fifteen evaluator sources and the proved call: {files:?}");
    let mut found = Vec::new();
    for file in &files {
        let text = std::fs::read_to_string(file).unwrap_or_else(|e| panic!("{}: {e}", file.display()));
        // the code without comments and without whitespace, so a signature split across lines is one spelling
        let squeezed: String = text
            .lines()
            .map(|line| line.split("//").next().unwrap_or_default())
            .flat_map(str::chars)
            .filter(|c| !c.is_whitespace())
            .collect();
        for pattern in FORBIDDEN {
            if squeezed.contains(pattern) {
                found.push(format!("{}: {pattern}", file.display()));
            }
        }
    }
    assert!(found.is_empty(), "string-valued errors:\n{}", found.join("\n"));
}

fn run(source: &str) -> JlvmError {
    let program = parse(source).unwrap_or_else(|e| panic!("{source}: {e}"));
    let jlvm = Jlvm::new(Native::new().unwrap_or_else(|e| panic!("{e:?}")));
    match jlvm.evaluate(&program, &Value::Null, &BTreeMap::new(), &Config::default()).result {
        Err(e) => e,
        Ok(v) => panic!("{source}: accepted as {v:?}"),
    }
}

#[test]
fn each_kind_carries_its_typed_reason() {
    assert_eq!(
        run(r#"{"upper": [1]}"#),
        JlvmError::Type {
            op: Site::JlvmOp(Op::Upper),
            reason: TypeReason::Expected { expected: &[ValueKind::Text], actual: ValueKind::Int, role: Role::Argument },
        }
    );
    assert_eq!(
        run(r#"{"upper": [1, 2]}"#),
        JlvmError::Arity { op: Site::JlvmOp(Op::Upper), expected: ArgumentCount::Exactly(1), actual: 2 }
    );
    assert_eq!(
        run(r#"{"split": ["a", ""]}"#),
        JlvmError::Domain { op: Site::JlvmOp(Op::Split), reason: DomainReason::EmptySeparator }
    );
    assert_eq!(
        run(r#"{"bn254_add": [{"unhex": "0x00"}, {"unhex": "0x00"}]}"#),
        JlvmError::Crypto {
            op: Site::JlvmOp(Op::Bn254Add),
            reason: CryptoReason::ByteWidth { role: Role::A, expected: 64, actual: 1 },
        }
    );
    assert_eq!(
        parse(r#"{"noop": []}"#).map(drop),
        Err(JlvmError::Malformed(MalformedReason::RemovedOperation(RemovedOp::Noop)))
    );
    assert_eq!(
        dilf4s_jlvm::Compiled::new(parse(r#"{"let": [[["a", 1], ["a", 2]], 0]}"#).unwrap_or_else(|e| panic!("{e}")))
            .map(drop),
        Err(JlvmError::Malformed(MalformedReason::DuplicateBinding))
    );
}

#[test]
fn a_crypto_refusal_keeps_its_cause_as_the_source() {
    let e = run(r#"{"ed25519_verify": [{"unhex": "0x01"}, {"unhex": "0x"}, {"unhex": "0x00"}]}"#);
    let JlvmError::Crypto { op, reason: CryptoReason::Refused { cause, role } } = &e else {
        panic!("not a refusal: {e:?}")
    };
    assert_eq!((*op, *role), (Site::JlvmOp(Op::Ed25519Verify), Role::Argument));
    let CryptoCause::Signing { error } = cause else { panic!("not a signing refusal: {cause:?}") };
    assert_eq!(
        *error,
        dilf4s_signing::CryptoError::InvalidEncoding {
            what: String::from("Ed25519 verifying key"),
            reason: String::from("expected 32 bytes, got 1"),
        }
    );
    assert_eq!(e.cause(), Some(cause), "the normative cause is the refusal's");
    let source = e.source().unwrap_or_else(|| panic!("no source: {e:?}"));
    assert_eq!(
        source.downcast_ref::<dilf4s_signing::CryptoError>(),
        Some(error),
        "the source is the family's own error"
    );
}

#[test]
fn a_computed_path_keeps_its_parse_error() {
    let e = run(r#"{"var": {"cat": ["a..b"]}}"#);
    let JlvmError::Domain { op: Site::Var, reason: DomainReason::ComputedPath(inner) } = &e else {
        panic!("not a computed path's refusal: {e:?}")
    };
    assert_eq!(**inner, JlvmError::Malformed(MalformedReason::EmptyPathSegment(Preview::of("a..b"))));
    let source = e.source().unwrap_or_else(|| panic!("no source: {e:?}"));
    assert_eq!(source.downcast_ref::<JlvmError>(), Some(&**inner));
}

#[test]
fn a_gas_limit_past_the_largest_keeps_the_limit_asked_for() {
    let max = GasLimit::MAX.0.value();
    let program = parse(r#"{"+": [1, 2]}"#).unwrap_or_else(|e| panic!("{e}"));
    let jlvm = Jlvm::new(Native::new().unwrap_or_else(|e| panic!("{e:?}")));
    // a Gas holds at most i64::MAX, so that is the widest limit a caller can ask for
    for requested in [max + 1, i64::MAX.unsigned_abs()] {
        let config = Config { limit: GasLimit(Gas::new(requested)), schedule: GasSchedule::LATEST };
        let o = jlvm.evaluate(&program, &Value::Null, &BTreeMap::new(), &config);
        assert_eq!(o.result, Err(JlvmError::Limit(LimitReason::GasRange { requested, max })), "{requested}");
    }
}

#[test]
fn a_non_terminating_rational_keeps_its_sizes_and_the_renderer_refusal() {
    assert_eq!(
        run(r#"{"cat": [{"/": [1, 3]}]}"#),
        JlvmError::Arithmetic {
            op: Site::JlvmOp(Op::Cat),
            reason: ArithmeticReason::NonTerminatingDecimal {
                numerator_bits: 1,
                denominator_bits: 2,
                cause: NotJson::NonTerminatingRational,
            },
        }
    );
}

#[test]
fn the_view_renders_the_reason_and_keeps_the_normative_fields() {
    let e = JlvmError::Limit(LimitReason::GasRange { requested: 1 << 53, max: (1 << 53) - 1 });
    assert_eq!(e.view(), JlvmErrorView::Limit { message: String::from("a gas limit of 54 bits is over 2^53 - 1") });
    let e = run(r#"{"upper": [1]}"#);
    assert_eq!(
        e.view(),
        JlvmErrorView::Type { op: Site::JlvmOp(Op::Upper), message: String::from("argument: expected text, got int") }
    );
}
