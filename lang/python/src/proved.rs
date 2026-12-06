//! A proved call's statement and its check (docs/specs/zk-jlvm.md sections 2 and 3) for `dilf4s.jlvm`: the Rust SDK's
//! `dilf4s_jlvm::proved`, its statement and refusals as the dataclasses of `dilf4s._proved_types`.

use alloc::collections::{BTreeMap, BTreeSet};
use alloc::string::String;
use dilf4s_core::cbor::TooLarge;
use dilf4s_core::codec::ToCborError;

use dilf4s_core::error::{DecodeRefusal, EncodeError, HostType};
use dilf4s_core::generated::zk_jlvm::{ZkJlvmCause, ZkJlvmError, ZkJlvmOutcome, ZkJlvmStatement};
use dilf4s_core::{Preview, Value};
use dilf4s_jlvm::GasLimit;
use dilf4s_jlvm::proved::{self, Call, CheckRefusal, Mismatch, NoStatement, Undecodable};
use pyo3::prelude::*;
use pyo3::types::{PyDict, PyInt, PyString};

use crate::boundary::{
    Answer, At, Fail, Fault, Module, at, bytes, bytes_len, call, instance, is_int, py_bool, py_bytes, py_none, py_u64,
    text,
};
use crate::errors::{Refusal, preview};
use crate::jlvm::{jlvm, program_arg};
use crate::value::PyValue;

/// A schema text (a kind, a site) as its wire text: the generated `Display` of a choice of texts writes each
/// alternative's text as the schema writes it, so this cannot fail.
fn wire<'py, M: core::fmt::Display>(py: Python<'py>, m: &M) -> Bound<'py, PyAny> {
    PyString::new(py, &alloc::string::ToString::to_string(m)).into_any()
}

fn proved<'py>(py: Python<'py>, name: &str, fields: &[(&str, Bound<'py, PyAny>)]) -> Result<Bound<'py, PyAny>, Fault> {
    Ok(instance(py, Module::ProvedTypes, name, fields)?)
}

fn too_large(py: Python<'_>, e: TooLarge) -> Result<Bound<'_, PyAny>, Fault> {
    EncodeError::from(e).py(py)
}

fn cause<'py>(py: Python<'py>, c: &ZkJlvmCause) -> Result<Bound<'py, PyAny>, Fault> {
    match c {
        ZkJlvmCause::ZkJlvmSigningCause(x) => proved(py, "SigningCause", &[("signing", wire(py, &x.signing))]),
        ZkJlvmCause::ZkJlvmSigmaCause(x) => proved(py, "SigmaCause", &[("sigma", wire(py, &x.sigma))]),
        ZkJlvmCause::ZkJlvmZkCause(x) => proved(py, "ZkCause", &[("zk", wire(py, &x.zk))]),
        ZkJlvmCause::ZkJlvmGroth16Cause(x) => proved(py, "Groth16Cause", &[("groth16", wire(py, &x.groth16))]),
        ZkJlvmCause::ZkJlvmVrfCause(x) => proved(py, "VrfCause", &[("vrf", wire(py, &x.vrf))]),
        ZkJlvmCause::ZkJlvmHashCause(x) => proved(py, "HashCause", &[("hash", wire(py, &x.hash))]),
        ZkJlvmCause::ZkJlvmMerkleCause(x) => proved(py, "MerkleCause", &[("merkle", wire(py, &x.merkle))]),
        ZkJlvmCause::ZkJlvmTrieCause(x) => proved(py, "TrieCause", &[("trie", wire(py, &x.trie))]),
        ZkJlvmCause::ZkJlvmPoseidonCause(x) => proved(py, "PoseidonCause", &[("poseidon", wire(py, &x.poseidon))]),
        ZkJlvmCause::ZkJlvmPoseidonMerkleCause(x) => {
            proved(py, "PoseidonMerkleCause", &[("poseidon_merkle", wire(py, &x.poseidon_merkle))])
        }
    }
}

fn failed<'py>(py: Python<'py>, e: &ZkJlvmError) -> Result<Bound<'py, PyAny>, Fault> {
    let op = e.op.as_ref().map_or_else(|| py_none(py), |s| wire(py, s));
    let c = e.cause.as_ref().map(|c| cause(py, c)).transpose()?.unwrap_or_else(|| py_none(py));
    proved(py, "Failed", &[("error", wire(py, &e.error)), ("op", op), ("cause", c)])
}

fn outcome<'py>(py: Python<'py>, o: &ZkJlvmOutcome) -> Result<Bound<'py, PyAny>, Fault> {
    match o {
        ZkJlvmOutcome::ZkJlvmResult(r) => proved(py, "Returned", &[("result", py_bytes(py, &r.result))]),
        ZkJlvmOutcome::ZkJlvmError(e) => failed(py, e),
    }
}

fn statement<'py>(py: Python<'py>, s: &ZkJlvmStatement) -> Result<Bound<'py, PyAny>, Fault> {
    proved(
        py,
        "Statement",
        &[
            ("language", py_u64(py, s.language)?),
            ("schedule", py_u64(py, s.schedule)?),
            ("program", py_bytes(py, &s.program)),
            ("input", py_bytes(py, &s.input)),
            ("bindings", py_bytes(py, &s.bindings)),
            ("gas_limit", py_u64(py, s.gas_limit)?),
            ("gas_used", py_u64(py, s.gas_used)?),
            ("outcome", outcome(py, &s.outcome)?),
        ],
    )
}

fn no_statement<'py>(py: Python<'py>, e: &NoStatement) -> Result<Bound<'py, PyAny>, Fault> {
    match e {
        NoStatement::Program(cause) => proved(py, "ProgramUnencodable", &[("cause", cause.py(py)?)]),
        NoStatement::Input(cause) => proved(py, "InputTooLarge", &[("cause", too_large(py, *cause)?)]),
        NoStatement::BindingName { name, cause } => {
            proved(py, "BindingNameTooLarge", &[("name", preview(py, name)?), ("cause", too_large(py, *cause)?)])
        }
        NoStatement::BindingValue { name, cause } => {
            proved(py, "BindingValueTooLarge", &[("name", preview(py, name)?), ("cause", too_large(py, *cause)?)])
        }
        NoStatement::Result(cause) => proved(py, "ResultTooLarge", &[("cause", too_large(py, *cause)?)]),
    }
}

fn undecodable<'py>(py: Python<'py>, e: &Undecodable) -> Result<Bound<'py, PyAny>, Fault> {
    match e {
        Undecodable::Cbor(cause) => proved(py, "NotCbor", &[("cause", cause.py(py)?)]),
        Undecodable::Statement(cause) => {
            proved(py, "NotStatement", &[("cause", DecodeRefusal::from(cause.clone()).py(py)?)])
        }
        Undecodable::Encode(ToCborError::Canonical(cause)) => proved(py, "NotEncodable", &[("cause", cause.py(py)?)]),
        Undecodable::Encode(ToCborError::TooLarge(cause)) => {
            proved(py, "NotEncodable", &[("cause", too_large(py, *cause)?)])
        }
        Undecodable::NotCanonical => proved(py, "NotCanonical", &[]),
        Undecodable::ErrorRecord(record) => proved(py, "NotAnErrorRecord", &[("record", failed(py, record)?)]),
    }
}

fn mismatch<'py>(py: Python<'py>, m: &Mismatch) -> Result<Bound<'py, PyAny>, Fault> {
    let ints = |name: &str, e: u64, c: u64| -> Result<Bound<'py, PyAny>, Fault> {
        proved(py, name, &[("expected", py_u64(py, e)?), ("committed", py_u64(py, c)?)])
    };
    let digests = |name: &str, e: &[u8; 32], c: &[u8; 32]| -> Result<Bound<'py, PyAny>, Fault> {
        proved(py, name, &[("expected", py_bytes(py, e)), ("committed", py_bytes(py, c))])
    };
    match m {
        Mismatch::Language { expected, committed } => ints("LanguageMismatch", *expected, *committed),
        Mismatch::Schedule { expected, committed } => ints("ScheduleMismatch", *expected, *committed),
        Mismatch::Program { expected, committed } => digests("ProgramMismatch", expected, committed),
        Mismatch::Input { expected, committed } => digests("InputMismatch", expected, committed),
        Mismatch::Bindings { expected, committed } => digests("BindingsMismatch", expected, committed),
        Mismatch::GasLimit { expected, committed } => ints("GasLimitMismatch", *expected, *committed),
        Mismatch::GasUsed { expected, committed } => ints("GasUsedMismatch", *expected, *committed),
        Mismatch::Outcome { expected, committed } => proved(
            py,
            "OutcomeMismatch",
            &[("expected", outcome(py, expected)?), ("committed", outcome(py, committed)?)],
        ),
    }
}

fn check_refusal<'py>(py: Python<'py>, e: &CheckRefusal) -> Result<Bound<'py, PyAny>, Fault> {
    match e {
        CheckRefusal::PublicValues(cause) => proved(py, "PublicValuesRefused", &[("cause", undecodable(py, cause)?)]),
        CheckRefusal::NoStatement(cause) => proved(py, "NoStatementRefused", &[("cause", no_statement(py, cause)?)]),
        CheckRefusal::Mismatch(m) => proved(py, "StatementMismatch", &[("mismatch", mismatch(py, m)?)]),
    }
}

fn refused(r: Result<Bound<'_, PyAny>, Fault>) -> Fail<'_> {
    match r {
        Ok(e) => Fail::Refused(e),
        Err(f) => Fail::Internal(f),
    }
}

/// Why the binding has no call for the guest before the Rust SDK reads one: what only a host argument can be.
enum Unread {
    /// The gas limit is not a 64-bit unsigned integer: its sign and its magnitude's bit length, never its digits.
    GasLimit { negative: bool, bits: u64 },
    /// The bindings name a binding twice: a dict holds two keys that are the same text apart only when a `str`
    /// subclass's own `__eq__` or `__hash__` tells them apart. The guest refuses a call that names a binding twice.
    DuplicateBinding(Preview),
}

fn unread<'py>(py: Python<'py>, u: &Unread) -> Result<Bound<'py, PyAny>, Fault> {
    match u {
        Unread::GasLimit { negative, bits } => {
            proved(py, "GasLimitOutOfRange", &[("negative", py_bool(py, *negative)), ("bits", py_u64(py, *bits)?)])
        }
        Unread::DuplicateBinding(name) => proved(py, "DuplicateBinding", &[("name", preview(py, name)?)]),
    }
}

/// The gas limit's type: `None` (the default) or an int, else a `TypeMismatch` (`integer`), in O(1).
fn gas_type<'py>(obj: Option<&Bound<'py, PyAny>>, place: At) -> Result<Option<Bound<'py, PyAny>>, Fail<'py>> {
    match obj.filter(|g| !g.is_none()) {
        None => Ok(None),
        Some(g) if !is_int(g) => Err(place.refused(HostType::Integer)),
        Some(g) => Ok(Some(g.clone())),
    }
}

/// A gas limit of its type ([`gas_type`]) read as the guest reads it: its sign and its magnitude's bit length from
/// `int`'s own methods (never a subclass's), and [`Unread::GasLimit`] outside 0 to 2**64 - 1.
fn gas_limit<'py>(g: Option<&Bound<'py, PyAny>>) -> Result<Result<u64, Unread>, Fail<'py>> {
    let Some(g) = g else { return Ok(Ok(GasLimit::DEFAULT.0.value())) };
    let int_type = g.py().get_type::<PyInt>();
    let negative: bool = int_type.getattr("__lt__")?.call1((g, 0))?.extract()?;
    let bits: u64 = int_type.getattr("bit_length")?.call1((g,))?.extract()?;
    if negative || bits > u64::from(u64::BITS) {
        return Ok(Err(Unread::GasLimit { negative, bits }));
    }
    Ok(Ok(g.extract::<u64>()?))
}

/// The bindings' type: `None` or a `dict`, else a `TypeMismatch` (`bindings`), in O(1), nothing read.
fn bindings_type<'py>(bindings: Option<&Bound<'py, PyAny>>, place: At) -> Result<(), Fail<'py>> {
    match bindings.filter(|b| !b.is_none()) {
        Some(b) if b.cast::<PyDict>().is_err() => Err(place.refused(HostType::Bindings)),
        _ => Ok(()),
    }
}

/// The bindings, in the dict's order. Every entry's type first, each in O(1) as the dict's iterator gives it and
/// nothing converted: a `str` name and a `Value` (else a `TypeMismatch`, `bindings`, and nothing past it taken). Then the names, in order, each read as text (a `str` no Rust text holds
/// is no binding name: a `TypeMismatch`, `bindings`) up to the first found again ([`Unread::DuplicateBinding`]),
/// compared and never hashed. Only then is a name or a value copied.
fn env<'py>(
    bindings: Option<&Bound<'py, PyAny>>,
    place: At,
) -> Result<Result<BTreeMap<String, Value>, Unread>, Fail<'py>> {
    let Some(b) = bindings.filter(|b| !b.is_none()) else { return Ok(Ok(BTreeMap::new())) };
    let not_bindings = || place.refused(HostType::Bindings);
    // each entry checked as the dict's iterator gives it, none past the first not of its type taken
    let held = b
        .cast::<PyDict>()
        .map_err(|_| not_bindings())?
        .iter()
        .map(|(k, v)| match (k.cast_into::<PyString>(), v.cast_into::<PyValue>()) {
            (Ok(k), Ok(v)) => Ok((k.into_any(), v)),
            _ => Err(not_bindings()),
        })
        .collect::<Result<Vec<_>, Fail<'py>>>()?;
    let mut names = Vec::with_capacity(held.len());
    let mut seen = BTreeSet::new();
    for (k, _) in &held {
        let name = text(k, HostType::Bindings, place)?.ok_or_else(not_bindings)?;
        if !seen.insert(name) {
            return Ok(Err(Unread::DuplicateBinding(Preview::of(name))));
        }
        names.push(name);
    }
    Ok(Ok(names.into_iter().zip(&held).map(|(name, (_, v))| (String::from(name), v.get().0.clone())).collect()))
}

#[pyfunction]
#[pyo3(signature = (program, data, bindings = None, gas_limit = None))]
fn jlvm_statement(
    program: &Bound<'_, PyAny>,
    data: &Bound<'_, PyAny>,
    bindings: Option<&Bound<'_, PyAny>>,
    gas_limit: Option<&Bound<'_, PyAny>>,
) -> PyResult<Py<PyAny>> {
    let py = program.py();
    call(py, || -> Answer<'_> {
        // every argument's type, each in O(1) and in parameter order; then the gas limit's range; then the bindings
        // read; only then is anything copied
        let p = program_arg(program, at(0))?;
        let d = data.cast::<PyValue>().map_err(|_| at(1).refused(HostType::Value))?;
        bindings_type(bindings, at(2))?;
        let g = gas_type(gas_limit, at(3))?;
        let limit = self::gas_limit(g.as_ref())?.map_err(|u| refused(unread(py, &u)))?;
        let env = env(bindings, at(2))?.map_err(|u| refused(unread(py, &u)))?;
        let c = Call { program: p.clone(), data: d.get().0.clone(), env, gas_limit: limit };
        let jlvm = jlvm()?;
        let s = py.detach(|| proved::statement(jlvm, &c)).map_err(|e| refused(no_statement(py, &e)))?;
        Ok(statement(py, &s)?)
    })
}

#[pyfunction]
fn jlvm_decode_statement(public_values: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = public_values.py();
    call(py, || -> Answer<'_> {
        let b = bytes(public_values, at(0))?;
        let s = py.detach(|| proved::decode_statement(&b)).map_err(|e| refused(undecodable(py, &e)))?;
        Ok(statement(py, &s)?)
    })
}

#[pyfunction]
#[pyo3(signature = (program, data, public_values, bindings = None, gas_limit = None))]
fn jlvm_check_statement(
    program: &Bound<'_, PyAny>,
    data: &Bound<'_, PyAny>,
    public_values: &Bound<'_, PyAny>,
    bindings: Option<&Bound<'_, PyAny>>,
    gas_limit: Option<&Bound<'_, PyAny>>,
) -> PyResult<Py<PyAny>> {
    let py = program.py();
    call(py, || -> Answer<'_> {
        // every argument's type, each in O(1) and in parameter order (the public values measured, never copied); then
        // the gas limit's range; then the bindings read; only then is anything copied
        let no_statement =
            |u: Unread| refused(unread(py, &u).and_then(|e| proved(py, "NoStatementRefused", &[("cause", e)])));
        let p = program_arg(program, at(0))?;
        let d = data.cast::<PyValue>().map_err(|_| at(1).refused(HostType::Value))?;
        bytes_len(public_values, at(2))?;
        bindings_type(bindings, at(3))?;
        let g = gas_type(gas_limit, at(4))?;
        let limit = self::gas_limit(g.as_ref())?.map_err(no_statement)?;
        let env = env(bindings, at(3))?.map_err(no_statement)?;
        let b = bytes(public_values, at(2))?;
        let c = Call { program: p.clone(), data: d.get().0.clone(), env, gas_limit: limit };
        let jlvm = jlvm()?;
        let s = py.detach(|| proved::check_statement(jlvm, &c, &b)).map_err(|e| refused(check_refusal(py, &e)))?;
        Ok(statement(py, &s)?)
    })
}

pub(crate) fn register(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_function(wrap_pyfunction!(jlvm_statement, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_decode_statement, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_check_statement, m)?)?;
    m.add("JLVM_INPUT_TAG", proved::INPUT_TAG)?;
    m.add("JLVM_BINDING_TAG", proved::BINDING_TAG)?;
    m.add("JLVM_BINDINGS_TAG", proved::BINDINGS_TAG)?;
    m.add("JLVM_RESULT_TAG", proved::RESULT_TAG)?;
    Ok(())
}
