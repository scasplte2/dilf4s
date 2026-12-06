//! `dilf4s.jlvm`: the JLVM (dilf4s-jlvm) over its native cryptographic backend.
//!
//! Evaluation releases the GIL: it reads only Rust values (the program, the data and the bindings, all `Send + Sync`
//! and immutable), so other Python threads run meanwhile and none can change what it reads.

use alloc::borrow::Cow;
use alloc::collections::BTreeMap;
use alloc::string::String;
use alloc::vec::Vec;
use std::sync::OnceLock;

use dilf4s_core::error::HostType;
use dilf4s_core::hash::HashAlgorithm;
use dilf4s_jlvm::{
    Compiled, Config, CryptoFailure, Gas, GasLimit, GasSchedule, Jlvm, JlvmError, MalformedReason, Native, Outcome,
    Program, Value, Warning, decode, from_canonical, parse, parse_value, render,
};
use pyo3::prelude::*;
use pyo3::pyclass::CompareOp;
use pyo3::types::{PyDict, PyString};

use crate::boundary::{
    Answer, At, Fail, Fault, Module, at, bytes, call, distinct_names, first_not_text, gas_limit_arg, instance,
    json_text, of_kind, py_bool, py_bytes, py_str, py_tuple, py_u64, value,
};
use crate::core_api::as_algorithm;
use crate::errors::{Refusal, preview};
use crate::value::{PyValue, py_value};

static JLVM: OnceLock<Result<Jlvm<Native>, CryptoFailure>> = OnceLock::new();

/// The evaluator, built once (its backend decodes SP1's Groth16 verifying key).
pub(crate) fn jlvm() -> Result<&'static Jlvm<Native>, Fault> {
    JLVM.get_or_init(|| Native::new().map(Jlvm::new)).as_ref().map_err(Fault::JlvmBackend)
}

/// A JLVM program: language version 1, bounded, with one canonical form.
#[pyclass(frozen, module = "dilf4s._native", name = "Program")]
pub(crate) struct PyProgram(Program);

/// A program whose special forms are checked, ready to evaluate any number of times.
#[pyclass(frozen, module = "dilf4s._native", name = "Compiled")]
pub(crate) struct PyCompiled(Compiled);

fn py_program(py: Python<'_>, p: Program) -> PyResult<Bound<'_, PyAny>> {
    Bound::new(py, PyProgram(p)).map(Bound::into_any)
}

fn refuse<'py>(py: Python<'py>, e: &JlvmError) -> Fail<'py> {
    e.refuse(py)
}

/// Program or data text. A surrogate code point (which no Rust text holds) is refused where it stands, as the
/// reference's strict parser refuses it (`json_text`): in a string, `UnpairedSurrogate`; elsewhere a syntax error at its
/// offset; each `Malformed` with that canonical refusal, as any other refusal of the parser is.
fn source<'a, 'py>(obj: &'a Bound<'py, PyAny>, place: At) -> Result<Cow<'a, str>, Fail<'py>> {
    json_text(obj, place)
}

#[pymethods]
impl PyProgram {
    /// The canonical form (`shared/schemas/jlvm.cddl`).
    fn canonical(&self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        call(py, || Ok(py_value(py, self.0.canonical().map_err(|e| refuse(py, &e))?)?))
    }

    /// The canonical CBOR.
    fn encode(&self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        call(py, || Ok(py_bytes(py, &self.0.encode().map_err(|e| refuse(py, &e))?)))
    }

    /// The identity: the tagged hash (`dilf4s/jlvm/program/v1`) of the canonical CBOR, SHA-256 unless named.
    #[pyo3(signature = (algorithm = None))]
    fn id(&self, py: Python<'_>, algorithm: Option<&Bound<'_, PyAny>>) -> PyResult<Py<PyAny>> {
        call(py, || {
            let a = algorithm.map_or(Ok(HashAlgorithm::Sha256), |a| as_algorithm(a, at(0)))?;
            Ok(py_bytes(py, &self.0.id(a).map_err(|e| refuse(py, &e))?))
        })
    }

    fn __richcmp__(&self, other: &Bound<'_, PyAny>, op: CompareOp) -> Py<PyAny> {
        let py = other.py();
        match (other.cast::<Self>(), op) {
            (Ok(o), CompareOp::Eq) => py_bool(py, self.0 == o.get().0).unbind(),
            (Ok(o), CompareOp::Ne) => py_bool(py, self.0 != o.get().0).unbind(),
            _ => py.NotImplemented(),
        }
    }

    /// The first 8 bytes of the identity: O(the program's size), which is bounded.
    fn __hash__(&self) -> u64 {
        let id = self.0.id(HashAlgorithm::Sha256).unwrap_or_default();
        id.get(..8).and_then(|b| <[u8; 8]>::try_from(b).ok()).map_or(0, u64::from_le_bytes) >> 1
    }

    fn __repr__(&self) -> String {
        let id = self.0.id(HashAlgorithm::Sha256).map(|b| dilf4s_core::hex::encode(&b)).unwrap_or_default();
        alloc::format!("Program(id={id})")
    }
}

#[pymethods]
impl PyCompiled {
    /// The program.
    #[getter]
    fn program<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyAny>> {
        py_program(py, self.0.program().clone())
    }
}

/// Parses a program from its JSON surface text.
#[pyfunction]
fn jlvm_parse(source_text: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = source_text.py();
    call(py, || Ok(py_program(py, parse(&source(source_text, at(0))?).map_err(|e| refuse(py, &e))?)?))
}

/// Parses input data or a host binding from JSON surface text: the strict parser, then `0x`-hex strings as bytes.
#[pyfunction]
fn jlvm_parse_value(source_text: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = source_text.py();
    call(py, || Ok(py_value(py, parse_value(&source(source_text, at(0))?).map_err(|e| refuse(py, &e))?)?))
}

/// The program a canonical form (a value) denotes, its refusals in the normative order.
#[pyfunction]
fn jlvm_from_canonical(form: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = form.py();
    call(py, || {
        let v = value(form, at(0))?;
        Ok(py_program(py, py.detach(|| from_canonical(&v)).map_err(|e| refuse(py, &e))?)?)
    })
}

/// The program a canonical CBOR encoding denotes.
#[pyfunction]
fn jlvm_decode(data: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = data.py();
    call(py, || {
        let b = bytes(data, at(0))?;
        Ok(py_program(py, py.detach(|| decode(&b)).map_err(|e| refuse(py, &e))?)?)
    })
}

/// The program's surface text (jlvm.md section 1): `parse` reads it back as the same program, and rendering that is a
/// fixed point. A literal holding `0x`-hex text is `Malformed` `HexTextSurface`; one with no JSON rendering (a
/// non-terminating rational) is `Malformed` `Render`, with core's refusal of its rendering. The GIL is released while
/// it runs.
#[pyfunction]
fn jlvm_render(program: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = program.py();
    call(py, || {
        let p = &program.cast::<PyProgram>().map_err(|_| at(0).refused(HostType::Program))?.get().0;
        Ok(py_str(py, &py.detach(|| render(p)).map_err(|e| refuse(py, &e))?))
    })
}

/// Checks a program's special forms, once, for any number of evaluations.
#[pyfunction]
fn jlvm_compile(program: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = program.py();
    call(py, || {
        let p = program.cast::<PyProgram>().map_err(|_| at(0).refused(HostType::Program))?;
        let c = Compiled::new(p.get().0.clone()).map_err(|e| refuse(py, &e))?;
        Ok(Bound::new(py, PyCompiled(c))?.into_any())
    })
}

/// What to evaluate: a program, compiled on the way, or one compiled already.
enum Target<'a> {
    Program(&'a Program),
    Compiled(&'a Compiled),
}

/// `Ok(value)` or `Err(error)` as a field of a Python object.
fn result<'py>(py: Python<'py>, r: &Result<Value, JlvmError>) -> Result<Bound<'py, PyAny>, Fault> {
    Ok(match r {
        Ok(v) => instance(py, Module::Result, "Ok", &[("value", py_value(py, v.clone())?)])?,
        Err(e) => instance(py, Module::Result, "Err", &[("error", e.py(py)?)])?,
    })
}

/// A warning as its generated family's dataclass (`dilf4s.errors.jlvm_warning`), found by its kind's position.
fn warning<'py>(py: Python<'py>, w: &Warning) -> PyResult<Bound<'py, PyAny>> {
    let k = w.kind().index();
    match w {
        Warning::AmbiguousPath { path } => of_kind(py, Module::JlvmWarning, k, &[("path", preview(py, path)?)]),
    }
}

fn outcome<'py>(py: Python<'py>, o: &Outcome) -> Result<Bound<'py, PyAny>, Fault> {
    let warnings = o.warnings.iter().map(|w| warning(py, w)).collect::<PyResult<Vec<_>>>()?;
    Ok(instance(
        py,
        Module::JlvmTypes,
        "Outcome",
        &[
            ("gas_used", py_u64(py, o.gas_used.value())?),
            ("result", result(py, &o.result)?),
            ("warnings", py_tuple(py, warnings)?),
        ],
    )?)
}

/// A host binding as the dict gives it: its `str` name and its `Value`, neither read.
pub(crate) type Held<'py> = (Bound<'py, PyString>, Bound<'py, PyValue>);

/// The host bindings at `place` as the dict gives them: `None` (none), or a dict of `str` names to `Value`s, each entry's
/// type checked in O(1) as the dict's iterator gives it and nothing converted (else a `TypeMismatch`, `bindings`, and
/// nothing past it taken).
pub(crate) fn bindings_held<'py>(bindings: Option<&Bound<'py, PyAny>>, place: At) -> Result<Vec<Held<'py>>, Fail<'py>> {
    let Some(b) = bindings.filter(|b| !b.is_none()) else { return Ok(Vec::new()) };
    let not_bindings = || place.refused(HostType::Bindings);
    b.cast::<PyDict>()
        .map_err(|_| not_bindings())?
        .iter()
        .map(|(k, v)| match (k.cast_into::<PyString>(), v.cast_into::<PyValue>()) {
            (Ok(k), Ok(v)) => Ok((k, v)),
            _ => Err(not_bindings()),
        })
        .collect()
}

/// The bindings' type: `None` or a `dict`, else a `TypeMismatch` (`bindings`), in O(1), nothing read.
pub(crate) fn bindings_type<'py>(bindings: Option<&Bound<'py, PyAny>>, place: At) -> Result<(), Fail<'py>> {
    match bindings.filter(|b| !b.is_none()) {
        Some(b) if b.cast::<PyDict>().is_err() => Err(place.refused(HostType::Bindings)),
        _ => Ok(()),
    }
}

/// An evaluation refused before it compiles or runs: no gas used.
fn refused_outcome(e: JlvmError) -> Outcome {
    Outcome { gas_used: Gas::new(0), result: Err(e), warnings: Vec::new() }
}

/// Why the bindings' names refuse an evaluation (jlvm.md section 4.1), after the limit and before the program is
/// compiled: a name given twice (`Malformed` `DuplicateBinding`), found as the names are read, in the dict's order, none
/// past it read; then a name that is not text, the first in code-point order (`Malformed` `BindingName`, previewed).
/// Else the bindings by name, none merged.
fn host_env(held: &[Held<'_>]) -> PyResult<Result<BTreeMap<String, Value>, JlvmError>> {
    let Ok(names) = distinct_names(held.iter().map(|(k, _)| k))? else {
        return Ok(Err(JlvmError::Malformed(MalformedReason::DuplicateBinding)));
    };
    if let Some(n) = first_not_text(&names) {
        return Ok(Err(JlvmError::Malformed(MalformedReason::BindingName(n.preview()))));
    }
    Ok(Ok(names
        .iter()
        .zip(held)
        .filter_map(|(n, (_, v))| n.text().map(|t| (String::from(t), v.get().0.clone())))
        .collect()))
}

/// The program at `place` (else a `TypeMismatch`, `program`).
pub(crate) fn program_arg<'a, 'py>(program: &'a Bound<'py, PyAny>, place: At) -> Result<&'a Program, Fail<'py>> {
    Ok(&program.cast::<PyProgram>().map_err(|_| place.refused(HostType::Program))?.get().0)
}

/// Evaluates a program (or a compiled one) against `data` (a `Value`), with host `bindings` (a `dict` of names to
/// `Value`s, read as `$name`) and a gas limit (2**24 unless given), on the latest gas schedule. The outcome is the gas
/// used, whether it succeeded or failed (the whole limit when out of gas), the value or the error, and the warnings.
/// Every argument's type is checked first, each in O(1) and in parameter order, then the limit, then the bindings'
/// entries, each as the dict's iterator gives it, then their names. Refused before the program is compiled, with no gas
/// used: a limit outside 0 to the maximum (`Limit`), then a name the bindings give twice (`Malformed`
/// `DuplicateBinding`), then a name that is not text (`Malformed` `BindingName`). A program that does not compile uses
/// no gas. The GIL is released while it runs.
#[pyfunction]
#[pyo3(signature = (program, data, bindings = None, gas_limit = None))]
fn jlvm_evaluate(
    program: &Bound<'_, PyAny>,
    data: &Bound<'_, PyAny>,
    bindings: Option<&Bound<'_, PyAny>>,
    gas_limit: Option<&Bound<'_, PyAny>>,
) -> PyResult<Py<PyAny>> {
    let py = program.py();
    call(py, || -> Answer<'_> {
        let p = program.cast::<PyProgram>().ok();
        let c = program.cast::<PyCompiled>().ok();
        let target = match (&p, &c) {
            (Some(p), _) => Target::Program(&p.get().0),
            (None, Some(c)) => Target::Compiled(&c.get().0),
            (None, None) => return Err(at(0).refused(HostType::ProgramOrCompiled)),
        };
        let d = data.cast::<PyValue>().map_err(|_| at(1).refused(HostType::Value))?;
        bindings_type(bindings, at(2))?;
        let limit = match gas_limit.filter(|g| !g.is_none()).map(|g| gas_limit_arg(g, at(3))).transpose()? {
            None => GasLimit::DEFAULT.0.value(),
            Some(Ok(limit)) => limit,
            // a limit Rust's u64 cannot hold is refused as one past 2**53 - 1 is: Limit, with no gas used
            Some(Err(reason)) => return Ok(outcome(py, &refused_outcome(JlvmError::Limit(reason)))?),
        };
        // then the entries' types, then the names, each read once: a dict holds no name twice, nor a name that is not
        // text, that the Rust SDK's bindings could hold
        let held = bindings_held(bindings, at(2))?;
        let env = match host_env(&held)? {
            Ok(env) => env,
            Err(e) => return Ok(outcome(py, &refused_outcome(e))?),
        };
        let data = d.get().0.clone();
        let config = Config { limit: GasLimit(Gas::new(limit)), schedule: GasSchedule::LATEST };
        let jlvm = jlvm()?;
        let o = py.detach(|| match target {
            Target::Program(p) => jlvm.evaluate(p, &data, &env, &config),
            Target::Compiled(c) => jlvm.evaluate_compiled(c, &data, &env, &config),
        });
        Ok(outcome(py, &o)?)
    })
}

pub(crate) fn register(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_class::<PyProgram>()?;
    m.add_class::<PyCompiled>()?;
    m.add_function(wrap_pyfunction!(jlvm_parse, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_parse_value, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_from_canonical, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_decode, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_render, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_compile, m)?)?;
    m.add_function(wrap_pyfunction!(jlvm_evaluate, m)?)?;
    m.add("JLVM_VERSION", dilf4s_jlvm::VERSION)?;
    m.add("JLVM_GAS_SCHEDULE", GasSchedule::LATEST.version)?;
    m.add("JLVM_DEFAULT_GAS_LIMIT", GasLimit::DEFAULT.0.value())?;
    m.add("JLVM_MAX_GAS_LIMIT", GasLimit::MAX.0.value())?;
    m.add("JLVM_MAX_WARNINGS", dilf4s_jlvm::MAX_WARNINGS)?;
    m.add("JLVM_PROGRAM_TAG", dilf4s_jlvm::PROGRAM_TAG)?;
    Ok(())
}
