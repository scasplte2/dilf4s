//! A proved call's statement and its check (docs/specs/zk-jlvm.md sections 2 and 3) for `dilf4s.jlvm`: the Rust SDK's
//! `dilf4s_jlvm::proved`, its statement and refusals as the dataclasses of `dilf4s._proved_types`.

use dilf4s_core::cbor::TooLarge;
use dilf4s_core::codec::{Model, ToCborError};
use dilf4s_core::error::{DecodeRefusal, EncodeError, HostType};
use dilf4s_core::generated::zk_jlvm::{ZkJlvmCause, ZkJlvmOutcome, ZkJlvmStatement};
use dilf4s_jlvm::GasLimit;
use dilf4s_jlvm::proved::{self, Call, CheckRefusal, Mismatch, NoStatement, Undecodable};
use pyo3::prelude::*;

use crate::boundary::{
    Answer, At, Fail, Fault, Module, at, bytes, call, instance, is_int, py_bytes, py_none, py_u64, value,
};
use crate::errors::{Refusal, preview};
use crate::jlvm::{bindings_arg, jlvm, program_arg};
use crate::value::to_python;

/// A schema text (a kind, a site) as its wire text.
fn wire<'py, M: Model>(py: Python<'py>, m: &M) -> Result<Bound<'py, PyAny>, Fault> {
    Ok(to_python(py, &m.to_value().map_err(Fault::Unencoded)?)?)
}

fn proved<'py>(py: Python<'py>, name: &str, fields: &[(&str, Bound<'py, PyAny>)]) -> Result<Bound<'py, PyAny>, Fault> {
    Ok(instance(py, Module::ProvedTypes, name, fields)?)
}

fn too_large(py: Python<'_>, e: TooLarge) -> Result<Bound<'_, PyAny>, Fault> {
    EncodeError::from(e).py(py)
}

fn cause<'py>(py: Python<'py>, c: &ZkJlvmCause) -> Result<Bound<'py, PyAny>, Fault> {
    match c {
        ZkJlvmCause::ZkJlvmSigningCause(x) => proved(py, "SigningCause", &[("signing", wire(py, &x.signing)?)]),
        ZkJlvmCause::ZkJlvmSigmaCause(x) => proved(py, "SigmaCause", &[("sigma", wire(py, &x.sigma)?)]),
        ZkJlvmCause::ZkJlvmZkCause(x) => proved(py, "ZkCause", &[("zk", wire(py, &x.zk)?)]),
        ZkJlvmCause::ZkJlvmGroth16Cause(x) => proved(py, "Groth16Cause", &[("groth16", wire(py, &x.groth16)?)]),
        ZkJlvmCause::ZkJlvmVrfCause(x) => proved(py, "VrfCause", &[("vrf", wire(py, &x.vrf)?)]),
        ZkJlvmCause::ZkJlvmHashCause(x) => proved(py, "HashCause", &[("hash", wire(py, &x.hash)?)]),
        ZkJlvmCause::ZkJlvmMerkleCause(x) => proved(py, "MerkleCause", &[("merkle", wire(py, &x.merkle)?)]),
        ZkJlvmCause::ZkJlvmTrieCause(x) => proved(py, "TrieCause", &[("trie", wire(py, &x.trie)?)]),
        ZkJlvmCause::ZkJlvmPoseidonCause(x) => proved(py, "PoseidonCause", &[("poseidon", wire(py, &x.poseidon)?)]),
        ZkJlvmCause::ZkJlvmPoseidonMerkleCause(x) => {
            proved(py, "PoseidonMerkleCause", &[("poseidon_merkle", wire(py, &x.poseidon_merkle)?)])
        }
    }
}

fn outcome<'py>(py: Python<'py>, o: &ZkJlvmOutcome) -> Result<Bound<'py, PyAny>, Fault> {
    match o {
        ZkJlvmOutcome::ZkJlvmResult(r) => proved(py, "Returned", &[("result", py_bytes(py, &r.result))]),
        ZkJlvmOutcome::ZkJlvmError(e) => {
            let op = e.op.as_ref().map(|s| wire(py, s)).transpose()?.unwrap_or_else(|| py_none(py));
            let c = e.cause.as_ref().map(|c| cause(py, c)).transpose()?.unwrap_or_else(|| py_none(py));
            proved(py, "Failed", &[("error", wire(py, &e.error)?), ("op", op), ("cause", c)])
        }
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

/// A gas limit: the default when `None`, an int (else a `TypeMismatch`, `integer`), and `Err` of an int outside 0 to
/// 2**64 - 1, the guest's 64-bit unsigned integer.
fn gas_limit<'py>(obj: Option<&Bound<'py, PyAny>>, place: At) -> Result<Result<u64, Bound<'py, PyAny>>, Fail<'py>> {
    match obj.filter(|g| !g.is_none()) {
        None => Ok(Ok(GasLimit::DEFAULT.0.value())),
        Some(g) if !is_int(g) => Err(place.refused(HostType::Integer)),
        Some(g) => Ok(g.extract::<u64>().map_err(|_| g.clone())),
    }
}

fn out_of_range<'py>(py: Python<'py>, requested: Bound<'py, PyAny>) -> Result<Bound<'py, PyAny>, Fault> {
    proved(py, "GasLimitOutOfRange", &[("requested", requested)])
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
        let p = program_arg(program, at(0))?.clone();
        let data = value(data, at(1))?;
        let env = bindings_arg(bindings, at(2))?;
        let limit = self::gas_limit(gas_limit, at(3))?.map_err(|n| refused(out_of_range(py, n)))?;
        let c = Call { program: p, data, env, gas_limit: limit };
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
        let p = program_arg(program, at(0))?.clone();
        let data = value(data, at(1))?;
        let b = bytes(public_values, at(2))?;
        let env = bindings_arg(bindings, at(3))?;
        let limit = self::gas_limit(gas_limit, at(4))?.map_err(|n| {
            refused(out_of_range(py, n).and_then(|e| proved(py, "NoStatementRefused", &[("cause", e)])))
        })?;
        let c = Call { program: p, data, env, gas_limit: limit };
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
