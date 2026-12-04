//! Proving a JLVM call with the guest `dilf4s-zk-jlvm-call` on a local prover: the CPU prover, or, with the `cuda`
//! feature, the CUDA prover. Never a network prover: the `network` feature of `sp1-sdk` is not enabled.
//!
//! In sp1-sdk v6.10.0 a proof's mode is chosen on the request (`ProveRequest::core`, `compressed`, `groth16` in
//! `src/prover/prove.rs`), and each request proves from the start: a Groth16 proof is the core proof, compressed,
//! shrunk, wrapped and then proved in gnark (`sp1-prover` `worker/prover/recursion.rs`, `run_groth16`), all in one
//! request. On the CUDA prover the whole request runs in `sp1-gpu-server` (`sp1-cuda` `client.rs`,
//! `Request::ProveWithMode`). On the CPU prover the gnark step runs in Docker, or natively with the `native-gnark`
//! feature (`sp1-recursion-gnark-ffi` `src/ffi/`).

use core::fmt;
use std::path::{Path, PathBuf};

use sp1_sdk::{
    HashableKey as _, ProveRequest as _, Prover, ProverClient, ProvingKey as _, SP1ProofWithPublicValues,
    SP1VerificationError,
};

use dilf4s_zk_cases::call::Call;

use crate::{Foreign, GuestKey, JLVM_CALL, elf_sha256, stdin};

/// What to prove.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Mode {
    /// The core (STARK) proof.
    Core,
    /// The core proof compressed to one recursive proof.
    Compressed,
    /// The compressed proof wrapped in Groth16 over BN254: what `groth16_verify` checks.
    Groth16,
}

impl Mode {
    /// The mode by its name: `core`, `compressed` or `groth16`.
    pub fn from_name(name: &str) -> Option<Self> {
        match name {
            "core" => Some(Self::Core),
            "compressed" => Some(Self::Compressed),
            "groth16" => Some(Self::Groth16),
            _ => None,
        }
    }

    /// The name.
    pub const fn name(self) -> &'static str {
        match self {
            Self::Core => "core",
            Self::Compressed => "compressed",
            Self::Groth16 => "groth16",
        }
    }
}

/// Which local prover.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Backend {
    /// The CPU prover.
    Cpu,
    /// The CUDA prover (`sp1-gpu-server`), with the `cuda` feature.
    Cuda,
}

impl Backend {
    /// The prover's name.
    pub const fn name(self) -> &'static str {
        match self {
            Self::Cpu => "CPU",
            Self::Cuda => "CUDA",
        }
    }
}

/// Why a call was not proved.
#[derive(Debug)]
pub enum ProveError {
    /// The prover's setup of the guest failed.
    Setup {
        /// The prover.
        backend: Backend,
        /// Its error.
        cause: Foreign,
    },
    /// Proving failed.
    Prove {
        /// The prover.
        backend: Backend,
        /// The mode.
        mode: Mode,
        /// Its error.
        cause: Foreign,
    },
    /// SP1's own verifier rejects the proof it made.
    Rejected(SP1VerificationError),
    /// The CUDA prover, in a build without the `cuda` feature.
    NoCuda,
}

impl fmt::Display for ProveError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Setup { backend, cause } => write!(f, "setup on the {} prover: {cause}", backend.name()),
            Self::Prove { backend, mode, cause } => {
                write!(f, "prove ({}) on the {} prover: {cause}", mode.name(), backend.name())
            }
            Self::Rejected(e) => write!(f, "SP1 rejects its own proof: {e}"),
            Self::NoCuda => f.write_str("the CUDA prover needs the `cuda` feature"),
        }
    }
}

impl core::error::Error for ProveError {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Setup { cause, .. } | Self::Prove { cause, .. } => Some(cause.as_ref()),
            Self::Rejected(e) => Some(e),
            Self::NoCuda => None,
        }
    }
}

/// Why a proof's files were not written.
#[derive(Debug)]
pub enum WriteError {
    /// A directory or file could not be written.
    Io {
        /// Its path.
        path: PathBuf,
        /// Why.
        cause: std::io::Error,
    },
    /// SP1 could not save the proof.
    Save {
        /// The file.
        path: PathBuf,
        /// SP1's error.
        cause: Foreign,
    },
}

impl fmt::Display for WriteError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io { path, cause } => write!(f, "{}: {cause}", path.display()),
            Self::Save { path, cause } => write!(f, "save {}: {cause}", path.display()),
        }
    }
}

impl core::error::Error for WriteError {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Io { cause, .. } => Some(cause),
            Self::Save { cause, .. } => Some(cause.as_ref()),
        }
    }
}

/// A proof, the key it was made under, and SP1's own verification of it.
pub struct Proved {
    /// The proof with its public values.
    pub proof: SP1ProofWithPublicValues,
    /// The guest's key.
    pub key: GuestKey,
}

async fn run<P: Prover>(client: &P, backend: Backend, call: &Call, mode: Mode) -> Result<Proved, ProveError>
where
    P::Error: core::error::Error + Send + Sync + 'static,
{
    let pk = client.setup(JLVM_CALL).await.map_err(|e| ProveError::Setup { backend, cause: Box::new(e) })?;
    let request = client.prove(&pk, stdin(call));
    let request = match mode {
        Mode::Core => request.core(),
        Mode::Compressed => request.compressed(),
        Mode::Groth16 => request.groth16(),
    };
    let proof = request.await.map_err(|e| ProveError::Prove { backend, mode, cause: Box::new(e) })?;
    client.verify(&proof, pk.verifying_key(), None).map_err(ProveError::Rejected)?;
    Ok(Proved { proof, key: GuestKey { vkey: pk.verifying_key().bytes32(), elf_sha256: elf_sha256(&JLVM_CALL) } })
}

/// Proves `call` in `mode` on `backend`, and checks the proof with SP1's verifier.
pub async fn prove(call: &Call, mode: Mode, backend: Backend) -> Result<Proved, ProveError> {
    match backend {
        Backend::Cpu => run(&ProverClient::builder().cpu().build().await, backend, call, mode).await,
        #[cfg(feature = "cuda")]
        Backend::Cuda => run(&ProverClient::builder().cuda().build().await, backend, call, mode).await,
        #[cfg(not(feature = "cuda"))]
        Backend::Cuda => Err(ProveError::NoCuda),
    }
}

/// Writes a proof's files into `dir`: `proof-<mode>.bin` (SP1's own encoding, `SP1ProofWithPublicValues::save`),
/// `public-values.hex`, `vkey.txt` (`programVKey`), `elf-sha256.txt`, and for Groth16 `proof-bytes.hex` (what
/// `groth16_verify` takes, `SP1ProofWithPublicValues::bytes`).
pub fn write(dir: &Path, mode: Mode, proved: &Proved) -> Result<(), WriteError> {
    let put = |name: &str, text: String| {
        let path = dir.join(name);
        std::fs::write(&path, text).map_err(|cause| WriteError::Io { path, cause })
    };
    std::fs::create_dir_all(dir).map_err(|cause| WriteError::Io { path: dir.to_path_buf(), cause })?;
    let path = dir.join(format!("proof-{}.bin", mode.name()));
    proved.proof.save(&path).map_err(|e| WriteError::Save { path, cause: e.into() })?;
    put("public-values.hex", format!("{}\n", dilf4s_core::hex::encode(proved.proof.public_values.as_slice())))?;
    put("vkey.txt", format!("{}\n", proved.key.vkey))?;
    put("elf-sha256.txt", format!("{}\n", proved.key.elf_sha256))?;
    if mode == Mode::Groth16 {
        put("proof-bytes.hex", format!("{}\n", dilf4s_core::hex::encode(&proved.proof.bytes())))?;
    }
    Ok(())
}
