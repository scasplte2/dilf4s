//! Runs the dilf4s SP1 guests: the vector harness in execute mode (no proving), and the JLVM call guest
//! (`docs/specs/zk-jlvm.md`) in execute mode, for its verifying key, or proved ([`prove`]).

pub mod prove;
pub mod vector;

use core::fmt;

use dilf4s_core::hash::{HashError, Hasher as _, Sha256};
use dilf4s_zk_cases::call::Call;
use dilf4s_zk_cases::{Request, Response};
use sp1_core_executor::ExecutionError;
use sp1_sdk::{Elf, ExecutionReport, HashableKey as _, ProverClient, ProvingKey as _, SP1Stdin, include_elf};

/// A foreign library's error with no closed type of its own (SP1's `anyhow` errors), kept whole as a cause.
pub type Foreign = Box<dyn core::error::Error + Send + Sync + 'static>;

/// Why a guest did not run, or could not be keyed.
#[derive(Debug)]
pub enum GuestError {
    /// SP1's executor failed.
    Execute(ExecutionError),
    /// The vector harness exited with this code, not 0.
    Exit(u64),
    /// SP1's setup of the JLVM call guest failed (the light prover's error).
    Setup(Foreign),
}

impl fmt::Display for GuestError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Execute(e) => write!(f, "execute: {e}"),
            Self::Exit(code) => write!(f, "the guest exited with {code}"),
            Self::Setup(e) => write!(f, "setup: {e}"),
        }
    }
}

impl core::error::Error for GuestError {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Execute(e) => Some(e),
            Self::Setup(e) => Some(e.as_ref()),
            Self::Exit(_) => None,
        }
    }
}

/// The vector harness, built for `riscv64im-succinct-zkvm-elf` with the SP1 patches.
pub const GUEST: Elf = include_elf!("dilf4s-zk-guest");

/// The JLVM call guest: one call in, its statement's canonical CBOR committed as the public values.
pub const JLVM_CALL: Elf = include_elf!("dilf4s-zk-jlvm-call");

/// Executes the guest on `request`. A guest that panics or exits non-zero is an error.
///
/// The report has SP1's gas (its proving-cost estimate, precompile rows included). Gas is set explicitly: without it,
/// SP1 6.10.0's executor leaves the report's instruction and syscall counts at zero.
pub async fn execute(request: &Request) -> Result<(Response, ExecutionReport), GuestError> {
    use sp1_sdk::Prover as _;
    let client = ProverClient::builder().light().build().await;
    let mut stdin = SP1Stdin::new();
    stdin.write(request);
    let (mut public_values, report) =
        client.execute(GUEST, stdin).calculate_gas(true).await.map_err(GuestError::Execute)?;
    if report.exit_code != 0 {
        return Err(GuestError::Exit(report.exit_code));
    }
    Ok((public_values.read::<Response>(), report))
}

/// The JLVM call guest's stdin for `call`.
pub fn stdin(call: &Call) -> SP1Stdin {
    let mut stdin = SP1Stdin::new();
    stdin.write(call);
    stdin
}

/// What one execution of the JLVM call guest gave: its exit code, its public values and SP1's report.
#[derive(Debug)]
pub struct Executed {
    /// The exit code: 0, or the guest's refusal (1: a call with no statement).
    pub exit_code: u64,
    /// The public values: the statement's canonical CBOR, or nothing.
    pub public_values: Vec<u8>,
    /// SP1's report.
    pub report: ExecutionReport,
}

impl Executed {
    /// The cycles: instructions plus syscalls.
    pub fn cycles(&self) -> u64 {
        self.report.total_instruction_count().saturating_add(self.report.total_syscall_count())
    }
}

/// Executes the JLVM call guest on `call` (execute mode: nothing is proved).
pub async fn execute_call(call: &Call) -> Result<Executed, GuestError> {
    use sp1_sdk::Prover as _;
    let client = ProverClient::builder().light().build().await;
    let (public_values, report) =
        client.execute(JLVM_CALL, stdin(call)).calculate_gas(true).await.map_err(GuestError::Execute)?;
    Ok(Executed { exit_code: report.exit_code, public_values: public_values.to_vec(), report })
}

/// The JLVM call guest's key: its SP1 verifying-key hash, as SP1's `bytes32` gives it (`0x` and 64 hex digits; the
/// `programVKey` of an SP1 Groth16 proof), and its ELF's SHA-256.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GuestKey {
    /// The verifying-key hash, `0x`-prefixed hex.
    pub vkey: String,
    /// The ELF's SHA-256, hex.
    pub elf_sha256: String,
}

impl GuestKey {
    /// The verifying-key hash's 32 bytes.
    pub fn vkey_bytes(&self) -> Result<Vec<u8>, HashError> {
        let digits = self.vkey.strip_prefix("0x").unwrap_or(&self.vkey);
        dilf4s_core::hex::decode(digits)
    }
}

/// The ELF's SHA-256, hex.
pub fn elf_sha256(elf: &Elf) -> String {
    dilf4s_core::hex::encode(&Sha256::hash_parts(&[elf.as_ref()]))
}

/// The JLVM call guest's key, from SP1's setup on the light prover: a preprocessing commitment, no proving.
pub async fn guest_key() -> Result<GuestKey, GuestError> {
    use sp1_sdk::Prover as _;
    let client = ProverClient::builder().light().build().await;
    let pk = client.setup(JLVM_CALL).await.map_err(|e| GuestError::Setup(e.into()))?;
    Ok(GuestKey { vkey: pk.verifying_key().bytes32(), elf_sha256: elf_sha256(&JLVM_CALL) })
}
