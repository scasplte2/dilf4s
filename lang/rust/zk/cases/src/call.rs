//! One JLVM call and the statement the SP1 guest `dilf4s-zk-jlvm-call` commits for it (`docs/specs/zk-jlvm.md`,
//! `shared/schemas/zk-jlvm.cddl`). The guest and the host compute it with this same code.

use alloc::boxed::Box;
use alloc::collections::BTreeMap;
use alloc::string::String;
use alloc::vec::Vec;
use core::fmt;

use dilf4s_core::cbor::TooLarge;
use dilf4s_core::codec::{Model as _, ToCborError};
use dilf4s_core::commitment::committable;
use dilf4s_core::generated::zk_jlvm::{
    ZkJlvmCause, ZkJlvmError as ErrorRecord, ZkJlvmGroth16Cause, ZkJlvmHashCause, ZkJlvmMerkleCause, ZkJlvmOutcome,
    ZkJlvmPoseidonCause, ZkJlvmPoseidonMerkleCause, ZkJlvmResult, ZkJlvmSigmaCause, ZkJlvmSigningCause,
    ZkJlvmStatement, ZkJlvmTrieCause, ZkJlvmVrfCause, ZkJlvmZkCause,
};
use dilf4s_core::hash::{DomainTag, HashAlgorithm, HashError, Sha256, TaggedHash};
use dilf4s_core::{CanonicalError, DecodeFailure, cbor};
use dilf4s_jlvm::{
    Config, CryptoCause, CryptoFailure, ErrorSite as _, GasLimit, GasSchedule, Jlvm, JlvmError, Native, Program,
    VERSION, Value, decode, parse, parse_value,
};
use serde::{Deserialize, Serialize};

/// The tag of the input data's digest.
pub const INPUT_TAG: &str = "dilf4s/zk/jlvm/input/v1";
/// The tag of one host binding's digest.
pub const BINDING_TAG: &str = "dilf4s/zk/jlvm/binding/v1";
/// The tag of the host bindings' digest.
pub const BINDINGS_TAG: &str = "dilf4s/zk/jlvm/bindings/v1";
/// The tag of a result value's digest.
pub const RESULT_TAG: &str = "dilf4s/zk/jlvm/result/v1";

/// One JLVM call, as the guest reads it (`docs/specs/zk-jlvm.md` section 1): the program's canonical form and the
/// input data and each host binding's value, each as its canonical CBOR, and the gas limit. It runs under the latest
/// gas schedule. [`Call::of_surface`] makes one from JSON surface texts, as `jlvm_v2.json` holds them.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct Call {
    /// The program's canonical CBOR (jlvm.md section 1).
    #[serde(with = "bytes")]
    pub program: Vec<u8>,
    /// The input data's canonical CBOR.
    #[serde(with = "bytes")]
    pub data: Vec<u8>,
    /// The host bindings, in order and never merged.
    pub env: Vec<Binding>,
    /// The gas limit.
    pub gas_limit: u64,
}

/// One host binding of a [`Call`]: its name and its value's canonical CBOR.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq)]
pub struct Binding {
    /// The name.
    pub name: String,
    /// The value's canonical CBOR.
    #[serde(with = "bytes")]
    pub value: Vec<u8>,
}

/// A byte string as serde's bytes, not a sequence of `u8`: SP1's stdin (bincode) writes a length and the bytes either
/// way, and reads bytes in one copy rather than one element at a time.
mod bytes {
    use alloc::vec::Vec;
    use core::fmt;

    use serde::de::{Error, Visitor};
    use serde::{Deserializer, Serializer};

    pub(super) fn serialize<S: Serializer>(b: &[u8], s: S) -> Result<S::Ok, S::Error> {
        s.serialize_bytes(b)
    }

    struct Bytes;

    impl Visitor<'_> for Bytes {
        type Value = Vec<u8>;

        fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            f.write_str("bytes")
        }

        fn visit_bytes<E: Error>(self, b: &[u8]) -> Result<Vec<u8>, E> {
            Ok(b.to_vec())
        }

        fn visit_byte_buf<E: Error>(self, b: Vec<u8>) -> Result<Vec<u8>, E> {
            Ok(b)
        }
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<Vec<u8>, D::Error> {
        d.deserialize_byte_buf(Bytes)
    }
}

/// Why surface texts are not a call: the program, the input data or a binding's value does not parse.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Unparsed {
    /// The program does not parse.
    Program(JlvmError),
    /// The input data does not parse.
    Data(JlvmError),
    /// A binding's value does not parse.
    // boxed: a JLVM error holding a typed decode failure is large
    Binding(String, Box<JlvmError>),
    /// The input data's encoding passes the encoding ceiling.
    DataEncoding(TooLarge),
    /// A binding value's encoding passes the encoding ceiling.
    BindingEncoding(String, TooLarge),
}

impl fmt::Display for Unparsed {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Program(e) => write!(f, "the program does not parse: {e}"),
            Self::Data(e) => write!(f, "the input data does not parse: {e}"),
            Self::Binding(name, e) => write!(f, "binding {name:?} does not parse: {e}"),
            Self::DataEncoding(e) => write!(f, "the input data: {e}"),
            Self::BindingEncoding(name, e) => write!(f, "binding {name:?}: {e}"),
        }
    }
}

impl core::error::Error for Unparsed {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Program(e) | Self::Data(e) => Some(e),
            Self::Binding(_, e) => Some(e.as_ref()),
            Self::DataEncoding(e) | Self::BindingEncoding(_, e) => Some(e),
        }
    }
}

impl Call {
    /// The call surface texts write (the program, the input data and each binding's value, as `jlvm_v2.json` holds
    /// them), parsed as the conformance vectors are run and written in canonical form. The bindings keep their order,
    /// a name given twice included: the guest refuses that call.
    pub fn of_surface(program: &str, data: &str, env: &[(String, String)], gas_limit: u64) -> Result<Self, Unparsed> {
        let program = parse(program).and_then(|p| p.encode()).map_err(Unparsed::Program)?;
        let data = parse_value(data).map_err(Unparsed::Data)?;
        let data = cbor::encode(&data).map_err(Unparsed::DataEncoding)?;
        let env = env
            .iter()
            .map(|(name, text)| {
                let value = parse_value(text).map_err(|e| Unparsed::Binding(name.clone(), Box::new(e)))?;
                let value = cbor::encode(&value).map_err(|e| Unparsed::BindingEncoding(name.clone(), e))?;
                Ok(Binding { name: name.clone(), value })
            })
            .collect::<Result<_, _>>()?;
        Ok(Self { program, data, env, gas_limit })
    }
}

/// Why a call has no statement: an input that does not decode, or a binding named twice. The guest then exits with a
/// non-zero code, so no proof of it verifies.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Rejected {
    /// The program's bytes are not a program's canonical form (`dilf4s_jlvm::decode`).
    Program(JlvmError),
    /// The input data's bytes are not canonical CBOR.
    Data(CanonicalError),
    /// A binding's bytes are not canonical CBOR.
    Binding(String, CanonicalError),
    /// A binding is named twice.
    Duplicate(String),
    /// A digest's tag is not a domain tag.
    Tag(HashError),
    /// A digest of other than 32 bytes, of this many.
    DigestWidth(usize),
    /// The program's identity could not be computed.
    ProgramId(JlvmError),
    /// A digested value's commitment, or a binding name's encoding, passes the encoding ceiling.
    TooLarge(TooLarge),
}

impl fmt::Display for Rejected {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Program(e) => write!(f, "the program is not a program's canonical form: {e}"),
            Self::Data(e) => write!(f, "the input data is not canonical CBOR: {e}"),
            Self::Binding(name, e) => write!(f, "binding {name:?} is not canonical CBOR: {e}"),
            Self::Duplicate(name) => write!(f, "binding {name:?} is named twice"),
            Self::Tag(e) => write!(f, "a digest's tag: {e}"),
            Self::DigestWidth(n) => write!(f, "a digest of {n} bytes"),
            Self::ProgramId(e) => write!(f, "the program's identity: {e}"),
            Self::TooLarge(e) => write!(f, "a digested value: {e}"),
        }
    }
}

impl core::error::Error for Rejected {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Program(e) | Self::ProgramId(e) => Some(e),
            Self::Data(e) | Self::Binding(_, e) => Some(e),
            Self::Tag(e) => Some(e),
            Self::TooLarge(e) => Some(e),
            Self::Duplicate(_) | Self::DigestWidth(_) => None,
        }
    }
}

/// The decoded call: the program, the data and the bindings by name.
struct Decoded {
    program: Program,
    data: Value,
    env: BTreeMap<String, Value>,
}

fn decode_call(call: &Call) -> Result<Decoded, Rejected> {
    // each binding's name against the ceiling first, from its length: O(1) each, before any of the call is decoded or a
    // name is copied
    for Binding { name, .. } in &call.env {
        cbor::encodable_text(name).map_err(Rejected::TooLarge)?;
    }
    let program = decode(&call.program).map_err(Rejected::Program)?;
    let data = cbor::decode(&call.data).map_err(Rejected::Data)?;
    let mut env = BTreeMap::new();
    for Binding { name, value } in &call.env {
        let value = cbor::decode(value).map_err(|e| Rejected::Binding(name.clone(), e))?;
        if env.insert(name.clone(), value).is_some() {
            return Err(Rejected::Duplicate(name.clone()));
        }
    }
    Ok(Decoded { program, data, env })
}

fn domain_tag(tag: &str) -> Result<DomainTag, Rejected> {
    DomainTag::new(tag).map_err(Rejected::Tag)
}

fn word(bytes: &[u8]) -> Result<[u8; 32], Rejected> {
    bytes.try_into().map_err(|_| Rejected::DigestWidth(bytes.len()))
}

/// `taggedHash_SHA-256(tag, commit(value))`, the commitment streamed into the hash. A commitment past the ceiling is
/// refused before anything is hashed, the tag included.
pub fn value_digest(tag: &str, value: &Value) -> Result<[u8; 32], Rejected> {
    let tag = domain_tag(tag)?;
    let c = committable(value).map_err(Rejected::TooLarge)?;
    let mut h = TaggedHash::<Sha256>::new(tag).start();
    c.stream_into(&mut h);
    word(h.finish().as_bytes())
}

/// The host bindings' digest: [`BINDINGS_TAG`] over each binding's [`BINDING_TAG`] digest of `cbor(name) ||
/// commit(value)`, in name order. A map would drop a binding to null, which differs from an unbound name. Every name's
/// encoding (from its length) and every commitment is checked against the ceiling before anything is hashed, the tags
/// included; each name is then streamed from where it is, never copied or encoded whole.
pub fn bindings_digest(env: &BTreeMap<String, Value>) -> Result<[u8; 32], Rejected> {
    let entry_tag = domain_tag(BINDING_TAG)?;
    let all_tag = domain_tag(BINDINGS_TAG)?;
    let checked = env
        .iter()
        .map(|(name, value)| Ok((cbor::encodable_text(name)?, committable(value)?)))
        .collect::<Result<Vec<_>, _>>()
        .map_err(Rejected::TooLarge)?;
    let entry = TaggedHash::<Sha256>::new(entry_tag);
    let mut h = TaggedHash::<Sha256>::new(all_tag).start();
    for (name, value) in checked {
        let mut b = entry.start();
        name.stream_into(&mut b);
        value.stream_into(&mut b);
        h.update(b.finish().as_bytes());
    }
    word(h.finish().as_bytes())
}

/// A `Crypto` error's committed cause: its family and that family's kind.
pub fn committed_cause(c: &CryptoCause) -> ZkJlvmCause {
    match c {
        CryptoCause::Signing { error } => ZkJlvmCause::ZkJlvmSigningCause(ZkJlvmSigningCause { signing: error.kind() }),
        CryptoCause::Sigma { error } => ZkJlvmCause::ZkJlvmSigmaCause(ZkJlvmSigmaCause { sigma: error.kind() }),
        CryptoCause::Zk { error } => ZkJlvmCause::ZkJlvmZkCause(ZkJlvmZkCause { zk: error.kind() }),
        CryptoCause::Groth16 { error } => ZkJlvmCause::ZkJlvmGroth16Cause(ZkJlvmGroth16Cause { groth16: error.kind() }),
        CryptoCause::Vrf { error } => ZkJlvmCause::ZkJlvmVrfCause(ZkJlvmVrfCause { vrf: error.kind() }),
        CryptoCause::Hash { error } => ZkJlvmCause::ZkJlvmHashCause(ZkJlvmHashCause { hash: error.kind() }),
        CryptoCause::Merkle { error } => ZkJlvmCause::ZkJlvmMerkleCause(ZkJlvmMerkleCause { merkle: error.kind() }),
        CryptoCause::Trie { error } => ZkJlvmCause::ZkJlvmTrieCause(ZkJlvmTrieCause { trie: error.kind() }),
        CryptoCause::Poseidon { error } => {
            ZkJlvmCause::ZkJlvmPoseidonCause(ZkJlvmPoseidonCause { poseidon: error.kind() })
        }
        CryptoCause::PoseidonMerkle { error } => {
            ZkJlvmCause::ZkJlvmPoseidonMerkleCause(ZkJlvmPoseidonMerkleCause { poseidon_merkle: error.kind() })
        }
    }
}

/// The statement's error record (zk-jlvm.md): the error's kind, its `op`, and a `Crypto` error's cause by its family
/// and kind. Never its reason, which is normative in the vectors but not committed.
pub fn error_record(e: &JlvmError) -> ErrorRecord {
    ErrorRecord { error: e.kind(), op: e.site(), cause: e.cause().map(committed_cause) }
}

/// Evaluates `call` and builds its statement. `Err` only for a call that has none ([`Rejected`]); an evaluation that
/// fails is a statement of that failure.
pub fn statement(jlvm: &Jlvm<Native>, call: &Call) -> Result<ZkJlvmStatement, Rejected> {
    let Decoded { program, data, env } = decode_call(call)?;
    let id = program.id(HashAlgorithm::Sha256).map_err(Rejected::ProgramId)?;
    let schedule = GasSchedule::LATEST;
    let config = Config { limit: GasLimit(dilf4s_jlvm::Gas::new(call.gas_limit)), schedule };
    // the input's commitments first: a call whose input has none has no statement, and is never run
    let input = value_digest(INPUT_TAG, &data)?;
    let bindings = bindings_digest(&env)?;
    let outcome = jlvm.evaluate(&program, &data, &env, &config);
    let outcome_record = match &outcome.result {
        Ok(v) => ZkJlvmOutcome::ZkJlvmResult(ZkJlvmResult { result: value_digest(RESULT_TAG, v)? }),
        Err(e) => ZkJlvmOutcome::ZkJlvmError(error_record(e)),
    };
    Ok(ZkJlvmStatement {
        language: u64::from(VERSION),
        schedule: u64::from(schedule.version),
        program: word(&id)?,
        input,
        bindings,
        gas_limit: call.gas_limit,
        gas_used: outcome.gas_used.value(),
        outcome: outcome_record,
    })
}

/// The statement's canonical CBOR: what the guest commits as its public values.
pub fn public_values(s: &ZkJlvmStatement) -> Result<Vec<u8>, ToCborError> {
    s.to_cbor()
}

/// Why public values are not a statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Undecodable {
    /// They are not canonical CBOR.
    Cbor(CanonicalError),
    /// They are not a `zk-jlvm-statement`.
    Statement(DecodeFailure),
    /// The decoded statement cannot be encoded again.
    Encode(ToCborError),
    /// They are not the decoded statement's canonical encoding.
    NotCanonical,
}

impl fmt::Display for Undecodable {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Cbor(e) => write!(f, "the public values are not canonical CBOR: {e}"),
            Self::Statement(e) => write!(f, "the public values are not a statement: {e}"),
            Self::Encode(e) => write!(f, "the statement does not encode: {e}"),
            Self::NotCanonical => f.write_str("the public values are not the statement's canonical encoding"),
        }
    }
}

impl core::error::Error for Undecodable {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            Self::Cbor(e) => Some(e),
            Self::Encode(e) => Some(e),
            Self::Statement(e) => Some(e),
            Self::NotCanonical => None,
        }
    }
}

/// Public values decoded as a statement: canonical CBOR of exactly one `zk-jlvm-statement`, nothing before or after.
pub fn decode_statement(bytes: &[u8]) -> Result<ZkJlvmStatement, Undecodable> {
    let value = cbor::decode(bytes).map_err(Undecodable::Cbor)?;
    let statement = ZkJlvmStatement::from_value(&value).map_err(Undecodable::Statement)?;
    // one encoding per statement: anything the decoder tolerates that the encoder would not write is refused
    let again = public_values(&statement).map_err(Undecodable::Encode)?;
    if again.as_slice() == bytes { Ok(statement) } else { Err(Undecodable::NotCanonical) }
}

/// The JLVM the statement evaluates with; `Err` when the backend cannot start (its Groth16 verifying key).
pub fn jlvm() -> Result<Jlvm<Native>, CryptoFailure> {
    Native::new().map(Jlvm::new)
}
