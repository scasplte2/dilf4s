//! The surface's aliases (jlvm.md section 1) parse to their operations' own names, as the reference's `Ops.named`
//! reads them: the generated `Op::from_wire` takes own names only, so the parser asks `OpClass::from_name`.

#![allow(clippy::panic, reason = "tests fail by panicking")]

extern crate alloc;

use alloc::collections::BTreeMap;

use dilf4s_core::Preview;
use dilf4s_jlvm::{
    ArgumentCount, CallName, Config, Jlvm, JlvmError, MalformedReason, Native, Op, OpClass, Site, Value, parse,
};

#[test]
fn each_alias_parses_as_its_operation() {
    let m = r#"{"var": "m"}"#;
    for (alias, own, args) in [
        ("getKey", "get", format!("[{m}, \"k\"]")),
        ("setKey", "set", format!("[{m}, \"k\", 1]")),
        ("deleteKey", "unset", format!("[{m}, \"k\"]")),
        ("size", "length", String::from("[{\"var\": \"xs\"}]")),
        ("===", "==", format!("[{m}, 1]")),
        ("!==", "!=", format!("[{m}, 1]")),
    ] {
        let a = parse(&format!("{{\"{alias}\": {args}}}")).unwrap_or_else(|e| panic!("{alias}: {e}"));
        let b = parse(&format!("{{\"{own}\": {args}}}")).unwrap_or_else(|e| panic!("{own}: {e}"));
        assert_eq!(a, b, "{alias} is {own}");
        assert_eq!(Op::from_name(alias).map(Op::wire), Some(own));
        assert_eq!(Op::from_wire(alias), None, "the canonical form names {own}, never {alias}");
    }
}

/// An alias evaluates as its operation: its value, its gas and its refusals, whose site is the operation.
#[test]
fn the_equality_aliases_evaluate_as_their_operations() {
    let jlvm = Jlvm::new(Native::new().unwrap_or_else(|e| panic!("{e:?}")));
    let run = |text: &str| {
        let p = parse(text).unwrap_or_else(|e| panic!("{text}: {e}"));
        jlvm.evaluate(&p, &Value::Null, &BTreeMap::new(), &Config::default())
    };
    for (alias, own, op, equal) in [("===", "==", Op::Eq, true), ("!==", "!=", Op::Ne, false)] {
        for (args, are_equal) in [("[1, 1]", true), (r#"["1", 1]"#, false), ("[null, null]", true)] {
            let o = run(&format!(r#"{{"{alias}": {args}}}"#));
            assert_eq!(o.result, Ok(Value::Bool(are_equal == equal)), "{alias} {args}");
            assert_eq!(o, run(&format!(r#"{{"{own}": {args}}}"#)), "{alias} {args} is {own}'s outcome");
        }
        let arity = JlvmError::Arity { op: Site::JlvmOp(op), expected: ArgumentCount::Exactly(2), actual: 1 };
        assert_eq!(run(&format!(r#"{{"{alias}": [1]}}"#)).result, Err(arity), "{alias} of one argument");
        let headed = parse(&format!(r#"["{alias}", 1, 1]"#));
        let call = CallName::Operation(op, Preview::of(alias));
        assert_eq!(headed, Err(JlvmError::Malformed(MalformedReason::ArrayCall(call))), "an array headed by {alias}");
    }
}
