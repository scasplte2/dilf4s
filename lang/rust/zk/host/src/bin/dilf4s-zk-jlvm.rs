//! The JLVM call guest from the command line (`README.md`, "Proving a JLVM call"):
//!
//! ```text
//! dilf4s-zk-jlvm vkey
//! dilf4s-zk-jlvm execute (--case NAME | --call FILE)
//! dilf4s-zk-jlvm prove (--case NAME | --call FILE) --mode core|compressed|groth16 --out DIR [--cpu]
//! dilf4s-zk-jlvm vector [--proof NAME=FILE]... [--check]
//! ```
//!
//! A call is a row of `zk_jlvm_v1.json` by name (`--case`), or a JSON file `{"program": text, "data": text, "env":
//! {name: text}, "gasLimit": n}`, each text JLVM surface as `jlvm_v1.json` holds it; the host parses the texts and
//! writes the guest's stdin in canonical form (`Call::of_surface`). `prove` uses the CUDA prover when
//! built with the `cuda` feature, unless `--cpu`; `vector` rewrites `shared/vectors/zk_jlvm_v1.json`, taking each
//! `--proof` file (`proof-groth16.bin` from `prove`) for the call it names, or with `--check` only compares.

#![allow(clippy::print_stdout, clippy::print_stderr, reason = "a command-line tool reports by printing")]

use core::fmt;
use std::path::PathBuf;
use std::process::ExitCode;

use dilf4s_core::{CanonicalError, Value};
use dilf4s_zk_cases::call::{Call, Undecodable, Unparsed, decode_statement};
use dilf4s_zk_host::prove::{self, Backend, Mode, ProveError, WriteError};
use dilf4s_zk_host::vector::VectorError;
use dilf4s_zk_host::{Foreign, GuestError, execute_call, guest_key, vector};
use sp1_sdk::{SP1Proof, SP1ProofWithPublicValues};

/// A flag that takes a value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Flag {
    /// `--case NAME`.
    Case,
    /// `--call FILE`.
    Call,
    /// `--mode core|compressed|groth16`.
    Mode,
    /// `--out DIR`.
    Out,
    /// `--proof NAME=FILE`.
    Proof,
}

impl Flag {
    const fn text(self) -> &'static str {
        match self {
            Self::Case => "--case",
            Self::Call => "--call",
            Self::Mode => "--mode",
            Self::Out => "--out",
            Self::Proof => "--proof",
        }
    }

    const fn usage(self) -> &'static str {
        match self {
            Self::Case => "--case NAME",
            Self::Call => "--call FILE",
            Self::Mode => "--mode core|compressed|groth16",
            Self::Out => "--out DIR",
            Self::Proof => "--proof NAME=FILE",
        }
    }
}

/// A command line that is not one of the four commands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Usage {
    /// No command, or another word.
    Command,
    /// A flag with no value, or a value it does not take.
    Value(Flag),
    /// Not exactly one of `--case` and `--call`.
    OneCall,
}

/// A text field of a call file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CallField {
    /// `program`.
    Program,
    /// `data`.
    Data,
}

impl CallField {
    const fn key(self) -> &'static str {
        match self {
            Self::Program => "program",
            Self::Data => "data",
        }
    }
}

/// Why a call file is not a call.
#[derive(Debug)]
enum CallFileError {
    /// It could not be read.
    Read(std::io::Error),
    /// It is not JSON text the data model holds.
    Json(CanonicalError),
    /// It is not a JSON object.
    NotAnObject,
    /// It has no text `program` or `data`.
    Text(CallField),
    /// Its `env` is not an object.
    Env,
    /// A binding's value is not text.
    Binding(String),
    /// It has no `gasLimit` from 0 to 2^64 - 1.
    GasLimit,
    /// Its texts are not a call (boxed, as `Failed::Statement`: large and rare).
    NotACall(Box<Unparsed>),
}

impl fmt::Display for CallFileError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Read(e) => write!(f, "{e}"),
            Self::Json(e) => write!(f, "{e}"),
            Self::NotAnObject => f.write_str("not a JSON object"),
            Self::Text(field) => write!(f, "the call file has no text {}", field.key()),
            Self::Env => f.write_str("env is not an object"),
            Self::Binding(name) => write!(f, "binding {name}"),
            Self::GasLimit => f.write_str("no gasLimit"),
            Self::NotACall(e) => write!(f, "not a call: {e}"),
        }
    }
}

/// Why the command failed.
#[derive(Debug)]
enum Failed {
    /// The command line.
    Usage(Usage),
    /// The call file.
    CallFile {
        /// Its path.
        path: String,
        /// Why.
        cause: CallFileError,
    },
    /// The vectors.
    Vector(VectorError),
    /// The guest.
    Guest(GuestError),
    /// Proving.
    Prove(ProveError),
    /// Writing the proof's files.
    Write(WriteError),
    /// The guest refuses the call: it exited with this code.
    Refused(u64),
    /// The guest's public values are not a statement.
    Statement(Box<Undecodable>),
    /// The proof's public values differ from the execution's.
    PublicValues,
    /// A `--proof` file that SP1 cannot load.
    Load {
        /// The file.
        file: String,
        /// SP1's error.
        cause: Foreign,
    },
    /// A `--proof` file that is not a real Groth16 proof (an empty one is SP1's mock).
    NotGroth16(String),
    /// `--check`: the committed file is not what it must be.
    Stale(PathBuf),
    /// The vector file could not be written.
    WriteVector {
        /// The file.
        path: PathBuf,
        /// Why.
        cause: std::io::Error,
    },
}

impl fmt::Display for Failed {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Usage(Usage::Command) => {
                f.write_str("usage: dilf4s-zk-jlvm vkey | execute | prove | vector (see the source's header)")
            }
            Self::Usage(Usage::Value(flag)) => write!(f, "{}", flag.usage()),
            Self::Usage(Usage::OneCall) => {
                write!(f, "give exactly one of {} and {}", Flag::Case.usage(), Flag::Call.usage())
            }
            Self::CallFile { path, cause } => write!(f, "{path}: {cause}"),
            Self::Vector(e) => write!(f, "{e}"),
            Self::Guest(e) => write!(f, "{e}"),
            Self::Prove(e) => write!(f, "{e}"),
            Self::Write(e) => write!(f, "{e}"),
            Self::Refused(code) => write!(f, "the guest refuses the call (exit code {code})"),
            Self::Statement(e) => write!(f, "{e}"),
            Self::PublicValues => f.write_str("the proof's public values differ from the execution's"),
            Self::Load { file, cause } => write!(f, "{file}: {cause}"),
            Self::NotGroth16(file) => write!(f, "{file}: not a real Groth16 proof"),
            Self::Stale(path) => write!(f, "{} is stale", path.display()),
            Self::WriteVector { path, cause } => write!(f, "{}: {cause}", path.display()),
        }
    }
}

impl From<VectorError> for Failed {
    fn from(e: VectorError) -> Self {
        Self::Vector(e)
    }
}

impl From<GuestError> for Failed {
    fn from(e: GuestError) -> Self {
        Self::Guest(e)
    }
}

fn text(m: &dilf4s_core::value::Map, field: CallField) -> Result<String, CallFileError> {
    m.get(field.key()).and_then(Value::as_str).map(String::from).ok_or(CallFileError::Text(field))
}

fn call_file(path: &str) -> Result<Call, CallFileError> {
    let body = std::fs::read_to_string(path).map_err(CallFileError::Read)?;
    let Value::Map(m) = dilf4s_core::json::parse(&body).map_err(CallFileError::Json)? else {
        return Err(CallFileError::NotAnObject);
    };
    let env = match m.get("env") {
        None => Vec::new(),
        Some(Value::Map(env)) => env
            .entries()
            .map(|(k, v)| {
                v.as_str().map(|t| (k.to_string(), t.to_string())).ok_or_else(|| CallFileError::Binding(k.to_string()))
            })
            .collect::<Result<_, _>>()?,
        Some(_) => return Err(CallFileError::Env),
    };
    let gas_limit =
        m.get("gasLimit").and_then(Value::as_int).and_then(|n| u64::try_from(n).ok()).ok_or(CallFileError::GasLimit)?;
    Call::of_surface(&text(&m, CallField::Program)?, &text(&m, CallField::Data)?, &env, gas_limit)
        .map_err(|e| CallFileError::NotACall(Box::new(e)))
}

/// The value following `flag`, if `flag` is present.
fn flag(args: &[String], flag: Flag) -> Result<Option<&str>, Failed> {
    match args.iter().position(|a| a == flag.text()) {
        None => Ok(None),
        Some(i) => args.get(i.saturating_add(1)).map(|v| Some(v.as_str())).ok_or(Failed::Usage(Usage::Value(flag))),
    }
}

fn the_call(args: &[String]) -> Result<Call, Failed> {
    match (flag(args, Flag::Case)?, flag(args, Flag::Call)?) {
        (Some(name), None) => Ok(vector::call(name)?),
        (None, Some(path)) => call_file(path).map_err(|cause| Failed::CallFile { path: path.into(), cause }),
        (Some(_), Some(_)) | (None, None) => Err(Failed::Usage(Usage::OneCall)),
    }
}

async fn execute(args: &[String]) -> Result<(), Failed> {
    let call = the_call(args)?;
    let run = execute_call(&call).await?;
    println!("exit code {}, {} cycles, gas {:?}", run.exit_code, run.cycles(), run.report.gas());
    if run.exit_code == 0 {
        let s = decode_statement(&run.public_values).map_err(|e| Failed::Statement(Box::new(e)))?;
        println!("statement {:?}", vector::statement_hex(&s));
        println!("public values {}", dilf4s_core::hex::encode(&run.public_values));
    }
    Ok(())
}

async fn prove(args: &[String]) -> Result<(), Failed> {
    let call = the_call(args)?;
    let mode = flag(args, Flag::Mode)?.and_then(Mode::from_name).ok_or(Failed::Usage(Usage::Value(Flag::Mode)))?;
    let out = PathBuf::from(flag(args, Flag::Out)?.ok_or(Failed::Usage(Usage::Value(Flag::Out)))?);
    let backend =
        if cfg!(feature = "cuda") && !args.iter().any(|a| a == "--cpu") { Backend::Cuda } else { Backend::Cpu };
    let executed = execute_call(&call).await?;
    if executed.exit_code != 0 {
        return Err(Failed::Refused(executed.exit_code));
    }
    println!(
        "proving {} ({} cycles in execute mode) with the {} prover",
        mode.name(),
        executed.cycles(),
        backend.name()
    );
    let proved = prove::prove(&call, mode, backend).await.map_err(Failed::Prove)?;
    if proved.proof.public_values.as_slice() != executed.public_values.as_slice() {
        return Err(Failed::PublicValues);
    }
    prove::write(&out, mode, &proved).map_err(Failed::Write)?;
    println!("vkey {}, written to {}", proved.key.vkey, out.display());
    Ok(())
}

async fn write_vector(args: &[String]) -> Result<(), Failed> {
    let key = guest_key().await?;
    let mut proofs = Vec::new();
    for (i, a) in args.iter().enumerate() {
        if a != Flag::Proof.text() {
            continue;
        }
        let spec = args.get(i.saturating_add(1)).ok_or(Failed::Usage(Usage::Value(Flag::Proof)))?;
        let (name, file) = spec.split_once('=').ok_or(Failed::Usage(Usage::Value(Flag::Proof)))?;
        let proof =
            SP1ProofWithPublicValues::load(file).map_err(|e| Failed::Load { file: file.into(), cause: e.into() })?;
        // bytes() panics on any other kind of proof, and an empty Groth16 proof is SP1's mock
        let real = matches!(&proof.proof, SP1Proof::Groth16(p) if !p.encoded_proof.is_empty());
        if !real {
            return Err(Failed::NotGroth16(file.into()));
        }
        proofs.push((name.to_string(), proof.bytes()));
    }
    let committed = vector::committed()?;
    let expected = vector::expected(&key, committed.as_ref(), &proofs)?;
    let text = vector::render(&expected)?;
    let path = vector::path();
    if args.iter().any(|a| a == "--check") {
        // an absent file is stale; any other read failure keeps its cause
        return match std::fs::read_to_string(&path) {
            Ok(now) if now == text => Ok(()),
            Ok(_) => Err(Failed::Stale(path)),
            Err(cause) if cause.kind() == std::io::ErrorKind::NotFound => Err(Failed::Stale(path)),
            Err(cause) => Err(Failed::Vector(vector::VectorError::Read { path, cause })),
        };
    }
    if let Err(cause) = std::fs::write(&path, text) {
        return Err(Failed::WriteVector { path, cause });
    }
    let proved = expected.calls.iter().filter(|c| c.proof_bytes.is_some()).count();
    println!("{}: {} calls, {proved} proved, vkey {}", path.display(), expected.calls.len(), key.vkey);
    Ok(())
}

/// A command, by its word.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Command {
    /// `vkey`.
    Vkey,
    /// `execute`.
    Execute,
    /// `prove`.
    Prove,
    /// `vector`.
    Vector,
}

impl Command {
    fn of(word: &str) -> Option<Self> {
        match word {
            "vkey" => Some(Self::Vkey),
            "execute" => Some(Self::Execute),
            "prove" => Some(Self::Prove),
            "vector" => Some(Self::Vector),
            _ => None,
        }
    }
}

async fn run(args: &[String]) -> Result<(), Failed> {
    let rest = args.get(1..).unwrap_or_default();
    match args.first().and_then(|w| Command::of(w)).ok_or(Failed::Usage(Usage::Command))? {
        Command::Vkey => {
            let k = guest_key().await?;
            println!("vkey {}\nelf sha256 {}", k.vkey, k.elf_sha256);
            Ok(())
        }
        Command::Execute => execute(rest).await,
        Command::Prove => prove(rest).await,
        Command::Vector => write_vector(rest).await,
    }
}

#[tokio::main]
async fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    match run(&args).await {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("{e}");
            ExitCode::FAILURE
        }
    }
}
