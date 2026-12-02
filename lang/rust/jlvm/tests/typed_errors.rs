//! The evaluator's and the proved call's errors are typed (AGENTS.md): every failure is a closed reason with structured
//! payloads and its typed cause, and a message exists only as a reason's `Display`. The source guard refuses the
//! string-valued error shapes in `src/` and in the proved call (`zk/cases/src/call.rs`); the cases below assert exact
//! reasons, payloads and retained causes.

#![allow(clippy::panic, reason = "tests fail by panicking")]

extern crate alloc;

use alloc::collections::{BTreeMap, BTreeSet};
use core::error::Error as _;
use std::path::{Path, PathBuf};

use dilf4s_core::Preview;
use dilf4s_core::generated::codec_errors::NotJson;
use dilf4s_core::generated::proofs_errors::PoseidonMerkleError;
use dilf4s_jlvm::{
    ArgumentCount, ArithmeticReason, Config, CryptoCause, CryptoReason, DomainReason, Gas, GasLimit, GasSchedule, Jlvm,
    JlvmError, JlvmErrorView, LimitReason, MalformedReason, Native, Op, RemovedOp, Role, Site, TypeReason, Value,
    ValueKind, parse,
};

/// Spellings, after `normalize`, of an error carried or built as text: a text payload or constructor argument, or an
/// error built from text chosen where it is raised. A `Result` whose error position is text is found by `channels`.
const FORBIDDEN: &[&str] = &[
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
    "impl Into<String>",
    "(&'static str)",
];

/// How a type names text: an owned `String`, a borrowed `str`, or an alias of either.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Text {
    Owned,
    Borrowed,
    Alias,
}

/// A string-valued error the guard refuses.
#[derive(Debug, PartialEq, Eq)]
enum StringError {
    /// a `Result` whose error type, as written, is text
    Channel { written: String, text: Text },
    /// a `FORBIDDEN` spelling
    Spelling(&'static str),
}

fn word(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

fn after_word(code: &str, at: usize) -> bool {
    code.get(..at).and_then(|before| before.chars().next_back()).is_some_and(word)
}

/// The code without comments (line, and block comments however nested), its whitespace dropped except one space
/// between two word characters: a signature split across lines has one spelling, and `&'a str` keeps its lifetime
/// apart from its type. A comment separates as whitespace does.
fn normalize(text: &str) -> String {
    let mut code = String::new();
    let mut chars = text.chars().peekable();
    let mut gap = true;
    let mut line = false;
    let mut block = 0_usize;
    while let Some(c) = chars.next() {
        let next = chars.peek().copied();
        if line {
            line = c != '\n';
            continue;
        }
        match (block, c, next) {
            (0, '/', Some('/')) => line = true,
            (_, '/', Some('*')) => {
                chars.next();
                block = block.saturating_add(1);
            }
            (1.., '*', Some('/')) => {
                chars.next();
                block = block.saturating_sub(1);
            }
            (1.., _, _) => {}
            (0, _, _) if c.is_whitespace() => {}
            (0, _, _) => {
                if gap && word(c) && code.chars().next_back().is_some_and(word) {
                    code.push(' ');
                }
                gap = false;
                code.push(c);
                continue;
            }
        }
        gap = true;
    }
    code
}

/// The top-level arguments of the generic list that `rest` continues after its `<`.
fn generic_args(rest: &str) -> Vec<&str> {
    let mut args = Vec::new();
    let mut depth = 0_usize;
    let mut start = 0;
    let mut previous = None;
    for (at, c) in rest.char_indices() {
        match c {
            '>' if previous == Some('-') => {}
            '<' | '(' | '[' => depth = depth.saturating_add(1),
            '>' | ')' | ']' if depth > 0 => depth = depth.saturating_sub(1),
            '>' | ')' | ']' => {
                args.extend(rest.get(start..at));
                return args;
            }
            ',' if depth == 0 => {
                args.extend(rest.get(start..at));
                start = at.saturating_add(1);
            }
            _ => {}
        }
        previous = Some(c);
    }
    args
}

/// Whether a type, as written, is text; a reference is classified by its referent and a path by its last segment.
fn text(written: &str, aliases: &BTreeSet<String>) -> Option<Text> {
    let referent = written.strip_prefix('&').map_or(written, |r| {
        let r = r.strip_prefix('\'').map_or(r, |l| l.split_once(' ').map_or(l, |(_, t)| t));
        r.strip_prefix("mut ").unwrap_or(r)
    });
    let last = referent.rsplit("::").next().unwrap_or(referent);
    match last {
        "String" => Some(Text::Owned),
        "str" => Some(Text::Borrowed),
        _ if aliases.contains(last.split('<').next().unwrap_or(last)) => Some(Text::Alias),
        _ => None,
    }
}

/// Every `type Name<..> = T;` in normalized code, as `(Name, T)`.
fn declarations(code: &str) -> impl Iterator<Item = (&str, &str)> {
    code.match_indices("type ").filter(|(at, _)| !after_word(code, *at)).filter_map(|(at, keyword)| {
        let (head, tail) = code.get(at.saturating_add(keyword.len())..)?.split_once('=')?;
        let name = head.split('<').next()?;
        name.chars().all(word).then_some((name, tail.split(';').next()?))
    })
}

/// The names a code declares itself: its type aliases and its `struct`, `enum`, `union` and `trait` items.
fn declared(code: &str) -> BTreeSet<&str> {
    let nominal = ["struct ", "enum ", "union ", "trait "].into_iter().flat_map(|keyword| {
        code.match_indices(keyword)
            .filter(|(at, _)| !after_word(code, *at))
            .filter_map(|(at, keyword)| code.get(at.saturating_add(keyword.len())..)?.split(|c: char| !word(c)).next())
    });
    nominal.chain(declarations(code).map(|(name, _)| name)).collect()
}

/// `base` and every declared name whose type is text under it, followed through aliases of aliases.
fn resolve(declared: &[(&str, &str)], base: &BTreeSet<String>) -> BTreeSet<String> {
    let mut aliases = base.clone();
    loop {
        let found: BTreeSet<String> = declared
            .iter()
            .filter(|(_, written)| text(written, &aliases).is_some())
            .map(|(name, _)| (*name).to_owned())
            .chain(base.iter().cloned())
            .collect();
        if found == aliases {
            return aliases;
        }
        aliases = found;
    }
}

/// The names declared for text anywhere in the crate's codes: what a code may import.
fn text_aliases<'c>(codes: impl IntoIterator<Item = &'c str>) -> BTreeSet<String> {
    let declared: Vec<(&str, &str)> = codes.into_iter().flat_map(declarations).collect();
    resolve(&declared, &BTreeSet::new())
}

/// The text aliases in scope in one code: the crate's, less every name the code declares itself (its own `Error`
/// shadows another module's), plus the code's own aliases of text.
fn scope(code: &str, crate_aliases: &BTreeSet<String>) -> BTreeSet<String> {
    let own = declared(code);
    let inherited = crate_aliases.iter().filter(|name| !own.contains(name.as_str())).cloned().collect();
    resolve(&declarations(code).collect::<Vec<_>>(), &inherited)
}

/// The text error position of every `Result<T, E>` in normalized code.
fn channels<'c>(code: &'c str, aliases: &'c BTreeSet<String>) -> impl Iterator<Item = StringError> + 'c {
    code.match_indices("Result<").filter(|(at, _)| !after_word(code, *at)).filter_map(move |(at, keyword)| {
        let written = *generic_args(code.get(at.saturating_add(keyword.len())..)?).get(1)?;
        text(written, aliases).map(|text| StringError::Channel { written: written.to_owned(), text })
    })
}

fn string_errors(code: &str, aliases: &BTreeSet<String>) -> Vec<StringError> {
    let spellings = FORBIDDEN.iter().copied().filter(|spelling| code.contains(spelling)).map(StringError::Spelling);
    channels(code, aliases).chain(spellings).collect()
}

/// The guard over a crate's sources: each source's findings, in order.
fn guard<'s>(sources: impl IntoIterator<Item = &'s str>) -> Vec<Vec<StringError>> {
    let codes: Vec<String> = sources.into_iter().map(normalize).collect();
    let crate_aliases = text_aliases(codes.iter().map(String::as_str));
    codes.iter().map(|code| string_errors(code, &scope(code, &crate_aliases))).collect()
}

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
    assert_eq!(files.len(), 17, "the sixteen evaluator sources and the proved call: {files:?}");
    let texts: Vec<String> = files
        .iter()
        .map(|file| std::fs::read_to_string(file).unwrap_or_else(|e| panic!("{}: {e}", file.display())))
        .collect();
    let found: Vec<(&PathBuf, Vec<StringError>)> =
        files.iter().zip(guard(texts.iter().map(String::as_str))).filter(|(_, errors)| !errors.is_empty()).collect();
    assert!(found.is_empty(), "string-valued errors: {found:#?}");
}

/// The guard applied to one source on its own.
fn scan(source: &str) -> Vec<StringError> {
    guard([source]).into_iter().flatten().collect()
}

fn channel(written: &str, text: Text) -> StringError {
    StringError::Channel { written: written.to_owned(), text }
}

#[test]
fn the_guard_refuses_text_in_a_results_error_position() {
    assert_eq!(scan("fn f() -> Result<u8, alloc::string::String> {}"), [channel("alloc::string::String", Text::Owned)]);
    assert_eq!(scan("fn f() -> Result<u8, &'static str,> {}"), [channel("&'static str", Text::Borrowed)]);
    assert_eq!(
        scan("fn f() -> core::result::Result<\n    u8,\n    String, // why\n> {}"),
        [channel("String", Text::Owned)]
    );
    assert_eq!(scan("fn f<'a>() -> Result<u8, &'a mut str> {}"), [channel("&'a mut str", Text::Borrowed)]);
    assert_eq!(scan("fn f() -> Result<Vec<u8>, &str> {}"), [channel("&str", Text::Borrowed)]);
    assert_eq!(
        scan("type Msg = std::string::String;\ntype Note<'a> = &'a Msg;\nfn f() -> Result<u8, Note<'static>> {}"),
        [channel("Note<'static>", Text::Alias)]
    );
    assert_eq!(
        scan(
            "impl TryFrom<u8> for X {\n    type Error = String;\n    fn try_from(v: u8) -> Result<Self, Self::Error> {}\n}"
        ),
        [channel("Self::Error", Text::Alias)]
    );
    assert_eq!(scan("fn f() -> Result<(), /* diagnostic */ String> {}"), [channel("String", Text::Owned)]);
    assert_eq!(scan("fn f() -> Result<(), &/* a /* b */ c */str> {}"), [channel("&str", Text::Borrowed)]);
    assert_eq!(scan("fn f() -> Result<u8, E> { Err(format!(\"{x}\")) }"), [StringError::Spelling("Err(format!")]);
    assert_eq!(scan("enum E {\n    Bad(&'static str),\n}"), [StringError::Spelling("(&'static str)")]);
    assert_eq!(scan("fn bad(why: impl Into<String>) -> E {}"), [StringError::Spelling("impl Into<String>")]);
}

#[test]
fn the_guard_accepts_text_as_data() {
    for source in [
        "fn f() -> Option<alloc::string::String> {}",
        "fn f() -> Result<Vec<alloc::string::String>, JlvmError> {}",
        "fn f() -> Result<String, JlvmError> {}",
        "fn f() -> Result<(String, &'static str), JlvmError> {}",
        "fn f() -> Result<fn(&str) -> String, JlvmError> {}",
        "fn f() -> BTreeMap<u32, String> {}",
        "fn f() -> std::io::Result<String> {}",
        "type Name = String;\nfn f() -> Result<Name, JlvmError> {}",
        "/* fn f() -> Result<u8, String> {} */\nfn f() -> u8 {}",
        "/* outer /* inner */ Result<u8, String> */\nfn f() -> u8 {}",
    ] {
        assert_eq!(scan(source), Vec::<StringError>::new(), "{source}");
    }
}

#[test]
fn an_alias_is_in_scope_where_it_is_declared_or_imported_and_a_local_type_shadows_it() {
    assert_eq!(
        guard([
            "type Error = String;\nfn f() -> Result<(), Error> {}",
            "enum Error {\n    A,\n}\nfn g() -> Result<(), Error> {}",
            "struct Error;\nfn g() -> Result<(), self::Error> {}",
            "type Error = crate::Typed;\nfn g() -> Result<(), Error> {}",
            "use crate::a::Error;\nfn h() -> Result<(), Error> {}",
        ]),
        [vec![channel("Error", Text::Alias)], vec![], vec![], vec![], vec![channel("Error", Text::Alias)],]
    );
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
    for requested in [max.saturating_add(1), i64::MAX.unsigned_abs()] {
        let config = Config { limit: GasLimit(Gas::new(requested)), schedule: GasSchedule::LATEST };
        let o = jlvm.evaluate(&program, &Value::Null, &BTreeMap::new(), &config);
        assert_eq!(o.result, Err(JlvmError::Limit(LimitReason::GasRange { requested, max })), "{requested}");
    }
}

#[test]
fn pmt_verify_refuses_its_depth_and_path_length_with_scalas_roles() {
    let zero = format!("0x{}", "00".repeat(32));
    let pmt = |rest: &str| run(&format!(r#"{{"pmt_verify": ["{zero}", "{zero}", 0, ["{zero}"]{rest}]}}"#));
    let op = Site::JlvmOp(Op::PmtVerify);
    let refused = |error, role| JlvmError::Crypto {
        op,
        reason: CryptoReason::Refused { cause: CryptoCause::PoseidonMerkle { error }, role },
    };
    assert_eq!(pmt(""), JlvmError::Arity { op, expected: ArgumentCount::Exactly(5), actual: 4 });
    assert_eq!(pmt(", 1, 1"), JlvmError::Arity { op, expected: ArgumentCount::Exactly(5), actual: 6 });
    assert_eq!(
        pmt(r#", "1""#),
        JlvmError::Type {
            op,
            reason: TypeReason::Expected { expected: &[ValueKind::Int], actual: ValueKind::Text, role: Role::Depth },
        }
    );
    assert_eq!(pmt(", 0"), refused(PoseidonMerkleError::Depth { depth: 0 }, Role::Depth));
    assert_eq!(pmt(", 257"), refused(PoseidonMerkleError::Depth { depth: 257 }, Role::Depth));
    assert_eq!(pmt(", -1"), refused(PoseidonMerkleError::Depth { depth: -1 }, Role::Depth));
    assert_eq!(
        pmt(", 2"),
        refused(PoseidonMerkleError::DepthMismatch { expected: 2, actual: 1 }, Role::Siblings),
        "the program's depth is expected, the path's length is actual"
    );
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
