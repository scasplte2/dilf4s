//! `$name` bindings and computed paths, read as evaluation reads them: a binding by its name's number, the innermost
//! first at any depth (`let`s, callbacks, the host's last), and a computed array path as its own values, never rendered
//! to be walked; and `get` of an array, which reads it as a path does. Each case pins its value or typed refusal and its
//! gas exactly.

#![allow(clippy::panic, reason = "tests fail by panicking")]

extern crate alloc;

use alloc::collections::BTreeMap;
use std::sync::OnceLock;

use dilf4s_core::{BigInt, Preview};
use dilf4s_jlvm::{
    ArgumentCount, Config, DomainReason, Gas, GasLimit, GasSchedule, Jlvm, JlvmError, MalformedReason, Native, Op,
    Outcome, PathRefusal, Role, Site, TypeReason, Value, ValueKind, parse, parse_value,
};

/// Schedule v5's operation costs without its input and result charges.
const S: GasSchedule = {
    let mut s = GasSchedule::V5;
    s.io = None;
    s
};

fn jlvm() -> &'static Jlvm<Native> {
    static JLVM: OnceLock<Jlvm<Native>> = OnceLock::new();
    JLVM.get_or_init(|| Jlvm::new(Native::new().unwrap_or_else(|e| panic!("{e:?}"))))
}

fn value(text: &str) -> Value {
    parse_value(text).unwrap_or_else(|e| panic!("{text}: {e}"))
}

fn eval_with(program: &str, data: &Value, env: &[(&str, Value)]) -> Outcome {
    let p = parse(program).unwrap_or_else(|e| panic!("{program}: {e}"));
    let env: BTreeMap<String, Value> = env.iter().map(|(k, v)| (String::from(*k), v.clone())).collect();
    jlvm().evaluate(&p, data, &env, &Config { limit: GasLimit::DEFAULT, schedule: S })
}

/// The outcome, exactly: the value or refusal, and the gas.
#[track_caller]
fn assert_outcome(o: &Outcome, result: &Result<Value, JlvmError>, gas: u64) {
    assert_eq!(&o.result, result, "result");
    assert_eq!(o.gas_used, Gas::new(gas), "gas");
}

#[track_caller]
fn check(program: &str, data: &str, env: &[(&str, Value)], result: &str, gas: u64) {
    assert_outcome(&eval_with(program, &value(data), env), &Ok(value(result)), gas);
}

#[track_caller]
fn refused(program: &str, data: &str, env: &[(&str, Value)], error: &JlvmError, gas: u64) {
    assert_outcome(&eval_with(program, &value(data), env), &Err(error.clone()), gas);
}

fn unbound(name: &str) -> JlvmError {
    JlvmError::Malformed(MalformedReason::UnboundBinding(Preview::of(name)))
}

fn segment_type(actual: ValueKind) -> JlvmError {
    JlvmError::Type {
        op: Site::Var,
        reason: TypeReason::Expected { expected: &[ValueKind::Text, ValueKind::Int], actual, role: Role::Segment },
    }
}

const SEGMENT_WIDTH: JlvmError = JlvmError::Domain { op: Site::Var, reason: DomainReason::PathSegmentWidth };

fn text(s: &str) -> Value {
    Value::text(s)
}

/// `k` nested `let`s around `body`, `x0` the outermost: `x{i}` is bound to `i`.
fn nested_lets(k: usize, body: &str) -> String {
    (0..k).rev().fold(String::from(body), |b, i| format!(r#"{{"let": [[["x{i}", {i}]], {b}]}}"#))
}

// ---- `$name`

#[test]
fn the_outermost_of_125_nested_lets_is_read_in_a_map_body() {
    let reads = vec![r#"{"var": "$x0"}"#; 16].join(", ");
    let program = nested_lets(125, &format!(r#"{{"map": [[1, 2, 3], [{reads}]]}}"#));
    let row = format!("[{}]", vec!["0"; 16].join(", "));
    check(&program, "null", &[], &format!("[{row}, {row}, {row}]"), 13_826);
}

#[test]
fn every_one_of_125_nested_lets_reads_its_own_value() {
    let reads: Vec<String> = (0..125).map(|i| format!(r#"{{"var": "$x{i}"}}"#)).collect();
    let program = nested_lets(125, &format!("[{}]", reads.join(", ")));
    let expected: Vec<String> = (0..125).map(|i| i.to_string()).collect();
    check(&program, "null", &[], &format!("[{}]", expected.join(", ")), 25_135);
}

#[test]
fn lets_and_callbacks_nested_in_turn_each_read_their_own_bindings() {
    // a let, then a map, 40 times: each map binds `$current` to its level, each let `y{i}` to its level too
    let program = (0..40).rev().fold(
        String::from(r#"[{"var": "$y0"}, {"var": "$y39"}, {"var": "$current"}, {"var": "$index"}, {"var": "$y20"}]"#),
        |b, i| format!(r#"{{"let": [[["y{i}", {i}]], {{"map": [[{i}], {b}]}}]}}"#),
    );
    let inner = "[0, 39, 39, 0, 20]";
    let nested = (0..40).fold(String::from(inner), |b, _| format!("[{b}]"));
    check(&program, "null", &[], &nested, 7_080);
}

#[test]
fn a_let_shadows_a_callbacks_current_and_index_until_it_ends() {
    check(
        r#"{"map": [[10, 20], [{"let": [[["current", 1], ["index", 2]], [{"var": "$current"}, {"var": "$index"}]]}, {"var": "$current"}, {"var": "$index"}]]}"#,
        "null",
        &[],
        "[[[1, 2], 10, 0], [[1, 2], 20, 1]]",
        1_570,
    );
}

#[test]
fn a_callback_shadows_a_lets_current_until_its_run_ends() {
    check(
        r#"{"let": [[["current", "outer"]], [{"map": [[1, 2], {"var": "$current"}]}, {"var": "$current"}]]}"#,
        "null",
        &[],
        r#"[[1, 2], "outer"]"#,
        664,
    );
}

#[test]
fn a_binding_sees_the_bindings_before_it_and_not_itself_or_those_after() {
    let program = r#"{"let": [[["a", {"var": "$b"}], ["b", {"cat": [{"var": "$a"}, "!"]}], ["c", {"var": ["$c", "no c"]}]], [{"var": "$a"}, {"var": "$b"}, {"var": "$c"}]]}"#;
    check(program, "null", &[("b", text("host b"))], r#"["host b", "host b!", "no c"]"#, 1_060);
    check(
        program,
        "null",
        &[("b", text("host b")), ("c", text("host c"))],
        r#"["host b", "host b!", "host c"]"#,
        1_060,
    );
    refused(program, "null", &[], &unbound("b"), 202);
}

#[test]
fn an_inner_let_that_rebinds_a_name_ends_and_the_outer_binding_is_back() {
    check(
        r#"{"let": [[["x", 1]], [{"let": [[["x", 2]], {"var": "$x"}]}, {"var": "$x"}, {"let": [[["x", 3]], {"var": "$x"}]}, {"var": "$x"}]]}"#,
        "null",
        &[],
        "[2, 1, 3, 1]",
        763,
    );
}

#[test]
fn sibling_lets_binding_one_name_never_see_each_other() {
    let program = r#"[{"let": [[["x", 1]], {"var": "$x"}]}, {"var": ["$x", "unbound"]}, {"let": [[["x", 2]], {"var": "$x"}]}, {"var": ["$x", "unbound"]}]"#;
    check(program, "null", &[], r#"[1, "unbound", 2, "unbound"]"#, 712);
    check(program, "null", &[("x", text("host"))], r#"[1, "host", 2, "host"]"#, 712);
}

#[test]
fn a_read_before_any_let_binds_its_name_is_the_hosts() {
    let program = r#"[{"var": ["$y", "first"]}, {"let": [[["y", 1]], {"var": "$y"}]}, {"var": ["$y", "last"]}]"#;
    check(program, "null", &[], r#"["first", 1, "last"]"#, 511);
    check(program, "null", &[("y", text("h"))], r#"["h", 1, "h"]"#, 511);
}

#[test]
fn a_let_in_a_callback_body_is_bound_again_at_every_run() {
    check(
        r#"{"map": [[1, 2, 3], {"let": [[["d", {"*": [{"var": "$current"}, 2]}]], [{"var": "$d"}, {"var": "$index"}]]}]}"#,
        "null",
        &[],
        "[[2, 0], [4, 1], [6, 2]]",
        2_141,
    );
}

#[test]
fn reduce_binds_its_accumulator_through_the_callbacks_inside_it() {
    check(
        r#"{"reduce": [[1, 2], {"map": [[7], [{"var": "$accumulator"}, {"var": "$current"}, {"var": "$index"}]]}, "a"]}"#,
        "null",
        &[],
        r#"[[[["a", 7, 0]], 7, 0]]"#,
        1_288,
    );
    // a let rebinding the accumulator inside the body, and the reduce's accumulator again after it
    check(
        r#"{"reduce": [[1, 2], [{"let": [[["accumulator", 5]], {"var": "$accumulator"}]}, {"var": "$accumulator"}], 0]}"#,
        "null",
        &[],
        "[5, [5, 0]]",
        876,
    );
}

#[test]
fn callback_names_outside_their_callbacks_are_the_hosts() {
    check(r#"{"map": [[1], {"var": ["$accumulator", "none"]}]}"#, "null", &[], r#"["none"]"#, 246);
    check(r#"{"map": [[1], {"var": "$accumulator"}]}"#, "null", &[("accumulator", Value::int(5))], "[5]", 246);
    check(r#"[{"var": ["$current", "none"]}, {"var": ["$index", "none"]}]"#, "null", &[], r#"["none", "none"]"#, 310);
    refused(r#"{"var": "$current"}"#, "null", &[], &unbound("current"), 139);
    check(r#"{"var": "$current"}"#, "null", &[("current", Value::Null)], "null", 139);
}

#[test]
fn a_bindings_path_is_walked_from_its_value() {
    check(
        r#"{"let": [[["o", {"var": "d"}]], [{"var": "$o.a.1"}, {"var": ["$o.b", 0]}]]}"#,
        r#"{"d": {"a": [5, 6]}}"#,
        &[],
        "[6, 0]",
        799,
    );
}

fn computed_binding(path: &str) -> JlvmError {
    JlvmError::Domain {
        op: Site::Var,
        reason: DomainReason::ComputedPath(PathRefusal::ComputedBinding(Preview::of(path))),
    }
}

/// Computed text starting with `$` is refused whether the name is bound by a `let`, a callback or the host, or by
/// nothing, whatever the default, after the charges for the text alone.
#[test]
fn a_computed_text_path_names_no_binding() {
    let host = [("x", text("h"))];
    let computed = r#"{"var": {"cat": ["$", "x"]}}"#;
    refused(computed, r#"{"$x": 1}"#, &host, &computed_binding("$x"), 143);
    refused(computed, "null", &[], &computed_binding("$x"), 143);
    refused(r#"{"var": [{"cat": ["$", "x"]}, "default"]}"#, "null", &host, &computed_binding("$x"), 143);
    refused(&format!(r#"{{"let": [[["x", 1]], {computed}]}}"#), "null", &[], &computed_binding("$x"), 194);
    let current = r#"{"map": [[5], {"var": {"cat": ["$", "current"]}}]}"#;
    refused(current, "null", &[], &computed_binding("$current"), 292);
    // before any other fault of the path
    refused(r#"{"var": {"cat": ["$"]}}"#, "null", &[], &computed_binding("$"), 107);
    refused(r#"{"var": {"cat": ["$..a"]}}"#, "null", &[], &computed_binding("$..a"), 128);
    // a refusal is not reached when the text's own charge cannot be paid
    let starved = {
        let p = parse(r#"{"var": {"cat": ["$"]}}"#).unwrap_or_else(|e| panic!("{e}"));
        let config = Config { limit: GasLimit(Gas::new(106)), schedule: S };
        jlvm().evaluate(&p, &Value::Null, &BTreeMap::new(), &config)
    };
    assert_outcome(&starved, &Err(JlvmError::OutOfGas { required: 107, available: 106 }), 106);
}

#[test]
fn a_computed_text_path_reads_the_data_in_a_callback_too() {
    let program = r#"{"map": [{"var": "xs"}, {"var": {"cat": ["a", ".b"]}}]}"#;
    check(program, r#"{"xs": [{"a": {"b": 1}}], "a": {"b": 2}}"#, &[], "[2]", 709);
    // a computed name without `$` is a key of the data, never the binding
    check(r#"{"map": [[5], {"var": {"cat": ["current"]}}]}"#, r#"{"current": 7}"#, &[], "[7]", 429);
}

#[test]
fn a_data_key_starting_with_a_dollar_is_read_with_the_array_form() {
    let data = r#"{"$x": 1, "$": 2, "a": {"$x": 3}}"#;
    let host = [("x", text("h"))];
    check(r#"{"var": [["$x"]]}"#, data, &host, "1", 221);
    check(r#"{"var": [["$"]]}"#, data, &host, "2", 221);
    check(r#"{"var": [[{"cat": ["$", "x"]}]]}"#, data, &host, "1", 336);
    // a later segment names no binding, written or computed
    check(r#"{"var": "a.$x"}"#, data, &host, "3", 293);
    check(r#"{"var": {"cat": ["a.$x"]}}"#, data, &host, "3", 421);
}

// ---- computed array paths

/// `depth` nested one-element arrays, or one-key maps of `k`, around `1`.
fn chain(depth: usize, maps: bool) -> String {
    (0..depth).fold(String::from("1"), |x, _| if maps { format!(r#"{{"k": {x}}}"#) } else { format!("[{x}]") })
}

/// `["c", s, s, ...]`, `depth` times `s`.
fn path_down(depth: usize, s: &str) -> String {
    format!(r#"["c", {}]"#, vec![s; depth].join(", "))
}

#[test]
fn computed_paths_walk_240_nested_arrays_and_maps() {
    let read = r#"{"var": [{"var": "p"}]}"#;
    let arrays = chain(240, false);
    let maps = chain(240, true);
    check(read, &format!(r#"{{"c": {arrays}, "p": {}}}"#, path_down(240, "0")), &[], "1", 16_940);
    check(read, &format!(r#"{{"c": {arrays}, "p": {}}}"#, path_down(240, r#""0""#)), &[], "1", 16_940);
    check(read, &format!(r#"{{"c": {maps}, "p": {}}}"#, path_down(240, r#""k""#)), &[], "1", 25_100);
    // one segment past the end of the chain, and one short of it
    check(read, &format!(r#"{{"c": {arrays}, "p": {}}}"#, path_down(241, "0")), &[], "null", 17_009);
    check(read, &format!(r#"{{"c": {maps}, "p": {}}}"#, path_down(239, r#""k""#)), &[], r#"{"k": 1}"#, 24_997);
}

#[test]
fn an_integer_segment_indexes_an_array_from_0_to_999999999() {
    let read = |i: &str| format!(r#"{{"var": [["a", {i}]]}}"#);
    let data = r#"{"a": [10, 11]}"#;
    check(&read("0"), data, &[], "10", 294);
    check(&read("1"), data, &[], "11", 294);
    for absent in ["2", "-1", "999999999", "1000000000", "9223372036854775807", "-9223372036854775808"] {
        check(&read(absent), data, &[], "null", 294);
    }
}

#[test]
fn a_text_segment_indexes_an_array_only_as_a_decimal_without_leading_zeros() {
    let read = |i: &str| format!(r#"{{"var": [["a", "{i}"]]}}"#);
    let data = r#"{"a": [10, 11]}"#;
    check(&read("1"), data, &[], "11", 294);
    for absent in ["01", "00", "-0", "+1", " 1", "1.0", "", "999999999", "1000000000"] {
        check(&read(absent), data, &[], "null", 294);
    }
}

#[test]
fn an_integer_segment_is_its_decimal_key_in_a_map_up_to_twenty_characters() {
    let data =
        r#"{"m": {"-1": "a", "0": "b", "9223372036854775807": "max", "-9223372036854775808": "min", "01": "lead"}}"#;
    let read = |i: &str| format!(r#"{{"var": [["m", {i}]]}}"#);
    check(&read("-1"), data, &[], r#""a""#, 362);
    check(&read("0"), data, &[], r#""b""#, 362);
    check(&read("9223372036854775807"), data, &[], r#""max""#, 362);
    check(&read("-9223372036854775808"), data, &[], r#""min""#, 362);
    check(&read("1"), data, &[], "null", 362);
}

#[test]
fn an_integer_segment_wider_than_64_bits_is_refused() {
    let data = |i: &BigInt| {
        let mut m = BTreeMap::new();
        m.insert(String::from("i"), Value::integer(i.clone()).unwrap_or_else(|e| panic!("{e}")));
        Value::map(m).unwrap_or_else(|e| panic!("{e}"))
    };
    let read = r#"{"var": [["a", {"var": "i"}]]}"#;
    let past = BigInt::from(i64::MAX) + 1;
    let below = BigInt::from(i64::MIN) - 1;
    assert_outcome(&eval_with(read, &data(&past), &[]), &Err(SEGMENT_WIDTH), 423);
    assert_outcome(&eval_with(read, &data(&below), &[]), &Err(SEGMENT_WIDTH), 423);
}

#[test]
fn the_first_value_that_is_no_segment_is_refused_whatever_the_walk_met() {
    let wide = "18446744073709551616";
    // the first key is absent, so the walk has stopped before either refusal
    refused(&format!(r#"{{"var": [["x", true, {wide}]]}}"#), "{}", &[], &segment_type(ValueKind::Bool), 350);
    refused(&format!(r#"{{"var": [["x", {wide}, true]]}}"#), "{}", &[], &SEGMENT_WIDTH, 350);
    // the walk has reached a number
    refused(r#"{"var": [["a", null]]}"#, r#"{"a": 5}"#, &[], &segment_type(ValueKind::Null), 260);
    refused(r#"{"var": [[1.5]]}"#, "{}", &[], &segment_type(ValueKind::Rational), 170);
    refused(r#"{"var": [[{"var": "m"}]]}"#, r#"{"m": {}}"#, &[], &segment_type(ValueKind::Map), 333);
    refused(r#"{"var": [[{"var": "m"}]]}"#, r#"{"m": []}"#, &[], &segment_type(ValueKind::Array), 333);
}

#[test]
fn a_10000_segment_path_whose_first_key_is_absent_checks_every_segment() {
    let zeros = vec!["0"; 9999].join(", ");
    let read = r#"{"var": [{"var": "p"}]}"#;
    check(read, &format!(r#"{{"p": ["x", {zeros}]}}"#), &[], "null", 690_277);
    refused(read, &format!(r#"{{"p": ["x", {zeros}, false]}}"#), &[], &segment_type(ValueKind::Bool), 690_312);
}

#[test]
fn the_empty_computed_path_reads_the_data() {
    check(r#"{"var": [[]]}"#, r#"{"a": 1}"#, &[], r#"{"a": 1}"#, 80);
    check(r#"{"map": [[1, 2], {"var": [[]]}]}"#, r#"{"a": 1}"#, &[], r#"[{"a": 1}, {"a": 1}]"#, 324);
    check(r#"{"reduce": [[1, 2], {"var": [[]]}, 0]}"#, r#"{"a": 1}"#, &[], r#"{"a": 1}"#, 314);
}

#[test]
fn a_computed_array_path_in_a_callback_reads_the_data() {
    let program = r#"{"map": [{"var": "xs"}, {"var": [[5, 0]]}]}"#;
    check(program, r#"{"xs": [{"5": [9]}]}"#, &[], "[null]", 543);
    check(program, r#"{"xs": [{"5": [9]}], "5": [1]}"#, &[], "[1]", 577);
    // the exact-segment form of a callback's name is a key of the data, never the binding
    let named = r#"{"reduce": [[1, 2], [{"var": [["current"]]}, {"var": [["accumulator"]]}], 0]}"#;
    check(named, "{}", &[], "[null, null]", 966);
    check(named, r#"{"current": "c", "accumulator": "a"}"#, &[], r#"["c", "a"]"#, 1102);
}

#[test]
fn missing_reads_its_keys_as_written_paths() {
    check(
        r#"{"missing": ["a", "a.b", "a..b", "", "c.0", "c.1", "x"]}"#,
        r#"{"a": {"b": 1, "": {"b": 2}}, "c": [5]}"#,
        &[],
        r#"["c.1", "x"]"#,
        849 + 11 * 69, // the keys' 1 + 2 + 3 + 0 + 2 + 2 + 1 segments
    );
}

// ---- plain paths in callbacks

#[test]
fn a_key_the_element_and_the_data_have_is_the_datas() {
    let data = r#"{"limit": 10, "xs": [{"limit": 99}, {"limit": 1}]}"#;
    check(r#"{"map": [{"var": "xs"}, {"var": "limit"}]}"#, data, &[], "[10, 10]", 682);
    check(r#"{"map": [{"var": "xs"}, {"var": "$current.limit"}]}"#, data, &[], "[99, 1]", 786);
    check(
        r#"{"filter": [{"var": "xs"}, {"<": [{"var": "$current.limit"}, {"var": "limit"}]}]}"#,
        data,
        &[],
        r#"[{"limit": 1}]"#,
        1294,
    );
    check(
        r#"{"reduce": [{"var": "xs"}, {"+": [{"var": "$accumulator"}, {"var": "limit"}]}, 0]}"#,
        data,
        &[],
        "20",
        1206,
    );
}

#[test]
fn a_key_missing_from_the_element_or_from_the_data_is_looked_up_in_the_data_alone() {
    check(r#"{"map": [{"var": "xs"}, {"var": "limit"}]}"#, r#"{"limit": 10, "xs": [{}, 5]}"#, &[], "[10, 10]", 682);
    let element_only = r#"{"xs": [{"limit": 99}]}"#;
    check(r#"{"map": [{"var": "xs"}, {"var": "limit"}]}"#, element_only, &[], "[null]", 422);
    check(r#"{"map": [{"var": "xs"}, {"var": ["limit", 7]}]}"#, element_only, &[], "[7]", 422);
}

#[test]
fn the_empty_path_in_a_callback_is_the_whole_data() {
    check(r#"{"map": [[1, 2], {"var": ""}]}"#, r#"{"a": 1}"#, &[], r#"[{"a": 1}, {"a": 1}]"#, 304);
    check(r#"{"reduce": [[1, 2], {"var": ""}, 0]}"#, r#"{"a": 1}"#, &[], r#"{"a": 1}"#, 294);
}

#[test]
fn a_nested_callback_reads_the_outer_element_bound_by_a_let() {
    let data = r#"{"rate": 2, "orders": [{"id": "a", "lines": [1, 2]}, {"id": "b", "lines": [3]}]}"#;
    check(
        r#"{"map": [{"var": "orders"}, {"let": [[["order", {"var": "$current"}]], {"map": [{"var": "$order.lines"}, [{"var": "$order.id"}, {"var": "$current"}, {"var": "$index"}, {"var": "rate"}]]}]}]}"#,
        data,
        &[],
        r#"[[["a", 1, 0, 2], ["a", 2, 1, 2]], [["b", 3, 0, 2]]]"#,
        3711,
    );
}

/// A read costs the same at any depth of callbacks, whatever keys the elements hold: a callback adds only its own
/// charges (40 for `map`, 10 + 11 for its array, 10 + 11 + 10 for the element, 18 an element, 18 for the run).
#[test]
fn a_read_costs_the_same_inside_callbacks() {
    let data = r#"{"a": 1}"#;
    for read in [r#"{"var": "a"}"#, r#"{"var": ""}"#, r#"{"var": [["a"]]}"#, r#"{"missing": ["a", ""]}"#] {
        let outside = eval_with(read, &value(data), &[]).gas_used.value();
        let once = eval_with(&format!(r#"{{"map": [[{{"object": {{"a": 2}}}}], {read}]}}"#), &value(data), &[]);
        let twice = eval_with(
            &format!(r#"{{"map": [[{{"object": {{"a": 2}}}}], {{"map": [[{{"object": {{"a": 2}}}}], {read}]}}]}}"#),
            &value(data),
            &[],
        );
        let callback = 40 + (10 + 11) + (10 + 11 + 10) + 18 + 18;
        assert_eq!(once.gas_used.value(), outside + callback, "{read} in one callback");
        assert_eq!(twice.gas_used.value(), outside + 2 * callback, "{read} in two callbacks");
    }
}

#[test]
fn missing_in_a_callback_reads_the_data() {
    check(
        r#"{"map": [{"var": "xs"}, {"missing": ["k", "", "z", "y"]}]}"#,
        r#"{"xs": [{"k": 1}, {}], "z": 1}"#,
        &[],
        r#"[["k", "y"], ["k", "y"]]"#,
        1476,
    );
    check(
        r#"{"map": [{"var": "xs"}, {"missing_some": [1, ["k", "y"]]}]}"#,
        r#"{"xs": [{"k": 1}]}"#,
        &[],
        r#"[["k", "y"]]"#,
        681,
    );
    // "" is the data, so it is missing exactly when the data is null, whatever the element is
    check(r#"{"map": [[1], {"missing": [""]}]}"#, "null", &[], r#"[[""]]"#, 208);
    check(r#"{"map": [[null], {"missing": [""]}]}"#, "1", &[], "[[]]", 208);
}

fn shadow(path: &str, name: &str) -> JlvmError {
    JlvmError::Malformed(MalformedReason::BindingShadow { path: Preview::of(path), name: Preview::of(name) })
}

/// `op` over `over` with `body`; `reduce` from 0, so that its body runs.
fn callback(op: Op, over: &str, body: &str) -> String {
    let init = if op == Op::Reduce { ", 0" } else { "" };
    format!(r#"{{"{op}": [{over}, {body}{init}]}}"#)
}

/// Each callback's names are bindings in its body alone: a plain path they head is refused there, before anything runs,
/// and reads the data in the collection, in an initial value or quorum, and in an exact-segment path.
#[test]
fn a_plain_path_headed_by_a_callbacks_name_is_refused_in_its_body_only() {
    const NAMES: [&str; 3] = ["current", "index", "accumulator"];
    let data = r#"{"current": [1], "index": [1], "accumulator": [1]}"#;
    // what each gives over [1] when its body reads the data's [1]
    for (op, bound, given) in [
        (Op::Map, 2, "[[1]]"),
        (Op::Filter, 2, "[1]"),
        (Op::All, 2, "true"),
        (Op::Some, 2, "true"),
        (Op::None, 2, "false"),
        (Op::Find, 2, "1"),
        (Op::Count, 2, "1"),
        (Op::Reduce, 3, "[1]"),
    ] {
        let init = if op == Op::Reduce { 10 } else { 0 };
        // the operation, one element and one run; then the array [1], and a read of one key of the three
        let form = S.base(op).plus(S.per_unit(op)).value() + init + 18;
        let (one, read) = (10 + 11 + 10, 70 + 69 + 17 * 3);
        for (i, name) in NAMES.into_iter().enumerate() {
            let plain = callback(op, "[1]", &format!(r#"{{"var": "{name}"}}"#));
            if i < bound {
                refused(&plain, data, &[], &shadow(name, name), 0);
                let longer = callback(op, "[1]", &format!(r#"{{"var": "{name}.0"}}"#));
                refused(&longer, data, &[], &shadow(&format!("{name}.0"), name), 0);
            } else {
                check(&plain, data, &[], given, form + one + read);
            }
            // the exact-segment form is the data's, its array expression 10 + 11 + 10
            let exact = callback(op, "[1]", &format!(r#"{{"var": [["{name}"]]}}"#));
            check(&exact, data, &[], given, form + one + 31 + read);
            let over = callback(op, &format!(r#"{{"var": "{name}"}}"#), r#"{"var": [["index"]]}"#);
            check(&over, data, &[], given, form + read + 31 + read);
        }
    }
    // after the body, the names are free again
    check(r#"[{"map": [[1], 0]}, {"var": "current"}]"#, data, &[], "[[0], [1]]", 339);
    check(r#"{"reduce": [[], 0, {"var": "accumulator"}]}"#, data, &[], "[1]", 240);
    check(r#"{"some": [[1], true, {"var": "index.0"}]}"#, data, &[], "true", 366);
    // a nested reduce ends its accumulator's scope, not the outer callback's names
    let nested = r#"{"map": [[1], [{"reduce": [[1], 0, 0]}, {"var": "accumulator"}, {"var": "index"}]]}"#;
    refused(nested, data, &[], &shadow("index", "index"), 0);
    // a callback nested in the body keeps the outer one's names in scope, in its collection and in its body
    for (path, inner) in [
        ("accumulator", r#"{"map": [[1], {"var": "accumulator"}]}"#),
        ("accumulator", r#"{"map": [{"var": "accumulator"}, 1]}"#),
        ("accumulator.0", r#"{"map": [[1], {"filter": [[1], {"var": "accumulator.0"}]}]}"#),
    ] {
        refused(&format!(r#"{{"reduce": [[1], {inner}, 0]}}"#), data, &[], &shadow(path, "accumulator"), 0);
    }
    // a let in the body that binds the name ends, and the callback's name is still in scope
    let rebound = r#"{"map": [[1], [{"let": [[["current", 2]], 0]}, {"var": "current.x"}]]}"#;
    refused(rebound, data, &[], &shadow("current.x", "current"), 0);
}

// ---- get of an array

fn get_type(expected: &'static [ValueKind], actual: ValueKind) -> JlvmError {
    JlvmError::Type {
        op: Site::JlvmOp(Op::Get),
        reason: TypeReason::Expected { expected, actual, role: Role::Argument },
    }
}

const XS: &str = r#"{"xs": [10, null, 30]}"#;

/// The read of `xs` is 139 and its search 34, the index 10, `get`'s base 40 and its step 69: 292; a default, 10 more.
#[test]
fn get_reads_the_element_an_integer_index_names() {
    check(r#"{"get": [{"var": "xs"}, 0]}"#, XS, &[], "10", 292);
    check(r#"{"get": [{"var": "xs"}, 2]}"#, XS, &[], "30", 292);
    check(r#"{"getKey": [{"var": "xs"}, 2]}"#, XS, &[], "30", 292);
    // a number is an integer by its value, not its spelling
    check(r#"{"get": [{"var": "xs"}, 2.0]}"#, XS, &[], "30", 292);
    check(r#"{"get": [{"var": "xs"}, 0, "d"]}"#, XS, &[], "10", 302);
}

#[test]
fn get_of_an_index_outside_the_array_is_null_or_the_default_at_the_same_charge() {
    let outside = [
        "3",
        "-1",
        "-3",
        "2147483648",
        "4294967296",
        "9223372036854775807",
        "9223372036854775808",
        "-9223372036854775808",
        "-9223372036854775809",
        "18446744073709551615",
        "18446744073709551616",
        "-18446744073709551616",
        "340282366920938463463374607431768211456",
        "1000000000",
        "1e9000",
        "-1e9000",
    ];
    for i in outside {
        check(&format!(r#"{{"get": [{{"var": "xs"}}, {i}]}}"#), XS, &[], "null", 292);
        check(&format!(r#"{{"get": [{{"var": "xs"}}, {i}, "d"]}}"#), XS, &[], r#""d""#, 302);
    }
    for i in ["0", "-1", "18446744073709551616"] {
        check(&format!(r#"{{"get": [{{"var": "xs"}}, {i}]}}"#), r#"{"xs": []}"#, &[], "null", 292);
        check(&format!(r#"{{"get": [{{"var": "xs"}}, {i}, "d"]}}"#), r#"{"xs": []}"#, &[], r#""d""#, 302);
    }
}

#[test]
fn a_default_replaces_a_null_element_as_an_absent_one() {
    check(r#"{"get": [{"var": "xs"}, 1]}"#, XS, &[], "null", 292);
    check(r#"{"get": [{"var": "xs"}, 1, "d"]}"#, XS, &[], r#""d""#, 302);
    // only null is replaced
    check(r#"{"get": [{"var": "xs"}, 0, "d"]}"#, r#"{"xs": [false]}"#, &[], "false", 302);
}

/// Each is refused at the charge without the step: 223.
#[test]
fn an_index_that_is_no_integer_is_refused_without_the_step() {
    let int: &[ValueKind] = &[ValueKind::Int];
    for (k, actual) in [
        ("0.5", ValueKind::Rational),
        (r#""0""#, ValueKind::Text),
        ("null", ValueKind::Null),
        ("true", ValueKind::Bool),
    ] {
        refused(&format!(r#"{{"get": [{{"var": "xs"}}, {k}]}}"#), XS, &[], &get_type(int, actual), 223);
    }
    // a map takes text alone, an array's index or not
    let text: &[ValueKind] = &[ValueKind::Text];
    refused(r#"{"get": [{"var": "m"}, 0]}"#, r#"{"m": {"0": 1}}"#, &[], &get_type(text, ValueKind::Int), 223);
}

#[test]
fn get_checks_what_it_reads_before_the_index() {
    let either: &[ValueKind] = &[ValueKind::Map, ValueKind::Array];
    for (from, actual) in [(r#""ab""#, ValueKind::Text), ("null", ValueKind::Null), ("7", ValueKind::Int)] {
        // an index an array takes, a key a map takes, and what neither does
        for k in ["0", r#""a""#, "true"] {
            refused(&format!(r#"{{"get": [{from}, {k}]}}"#), "null", &[], &get_type(either, actual), 60);
        }
    }
}

#[test]
fn a_get_one_gas_short_of_its_step_is_out_of_gas() {
    let p = parse(r#"{"get": [{"var": "xs"}, 3]}"#).unwrap_or_else(|e| panic!("{e}"));
    let run = |limit| {
        let config = Config { limit: GasLimit(Gas::new(limit)), schedule: S };
        jlvm().evaluate(&p, &value(XS), &BTreeMap::new(), &config)
    };
    assert_outcome(&run(292), &Ok(Value::Null), 292);
    assert_outcome(&run(291), &Err(JlvmError::OutOfGas { required: 292, available: 291 }), 291);
}

/// The step is charged on the first two arguments, as a map's search is, before the count is refused.
#[test]
fn get_of_too_many_or_too_few_arguments_is_arity() {
    let arity = |actual| JlvmError::Arity { op: Site::JlvmOp(Op::Get), expected: ArgumentCount::Between(2, 3), actual };
    refused(r#"{"get": [{"var": "xs"}]}"#, XS, &[], &arity(1), 213);
    refused(r#"{"get": [{"var": "xs"}, 0, 1, 2]}"#, XS, &[], &arity(4), 312);
}

#[test]
fn has_set_and_unset_take_no_array() {
    for (op, rest, gas) in [(Op::Has, "", 223), (Op::Set, ", 1", 253), (Op::Unset, "", 243)] {
        let error = JlvmError::Type {
            op: Site::JlvmOp(op),
            reason: TypeReason::Expected {
                expected: &[ValueKind::Map],
                actual: ValueKind::Array,
                role: Role::Argument,
            },
        };
        refused(&format!(r#"{{"{}": [{{"var": "xs"}}, 0{rest}]}}"#, op.wire()), XS, &[], &error, gas);
    }
}
