//! `dilf4s.proofs`' versioned tries (dilf4s-proofs `versioned`, docs/specs/versioned-trie.md): state keys and
//! namespaces, heads, deltas, snapshot chunks, the proof verifiers and replicas.
//!
//! The Rust types are generic over the version key and the hash; here both are chosen at run time. Each configuration
//! is one Rust `VersionedTrie<K, H>` behind a trait object ([`Vt`]), whose methods take and give plain bytes, values
//! and versions ([`Ver`]: an `int` for an unsigned-long key, `bytes` for a bytes key), so the generic code is written
//! once and the dispatch happens when the trie is made. A version of the other key's type is a `TypeMismatch`.

use alloc::boxed::Box;
use alloc::string::String;
use alloc::sync::Arc;
use alloc::vec::Vec;

use dilf4s_core::Value;
use dilf4s_core::codec::Model as _;
use dilf4s_core::error::HostType;
use dilf4s_core::generated::versioned_trie as w;
use dilf4s_core::hash::{Digest, HashAlgorithm, Hasher};
use dilf4s_proofs::versioned::{
    BytesKey, Delta, Head, Replica, SnapshotBudget, SnapshotChunk, SnapshotError, SnapshotReader, SnapshotResource,
    StateKey, StateKeyError, StateNamespace, U64Key, VersionKey, VersionedTrie, VersionedTrieError, VersionedTrieProof,
    check_value,
};
use pyo3::prelude::*;

use crate::boundary::{
    At, Fail, Fault, Module, Reads, at, bytes, bytes_len, call, instance, items, items_lazily, name, py_bool, py_bytes,
    py_none, py_str, py_tuple, py_u64, tuple_of, u64_arg, value,
};
use crate::core_api::as_algorithm;
use crate::errors::Refusal;
use crate::proofs::with_hasher;
use crate::value::py_value;

/// What reading claimed versions keeps: whether one of the wrong width was met, the versions met so far (by identity),
/// and the one zero version every claim after the wrong one shares.
#[derive(Default)]
struct Claims {
    past_bad: bool,
    seen: alloc::collections::BTreeMap<usize, Ver>,
    zero: Option<Ver>,
}

/// A version, as Python holds it.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Ver {
    Int(u64),
    Bytes(Arc<[u8]>),
}

/// A head with its parts as bytes.
#[derive(Clone)]
struct HeadN {
    version: Ver,
    state_root: Vec<u8>,
    history_root: Vec<u8>,
}

/// A failure at the type-erased boundary: the family's refusal, or a version of the other key's type, which no call
/// gives (each reads its versions as its trie's key's: [`PyVersionedTrie::ver`]).
enum VtFail {
    Vt(VersionedTrieError),
    ForeignVersion,
}

impl From<VersionedTrieError> for VtFail {
    fn from(e: VersionedTrieError) -> Self {
        Self::Vt(e)
    }
}

/// Over the reader's budget is the family's `TooLarge` with the budget's limit.
impl From<SnapshotError> for VtFail {
    fn from(e: SnapshotError) -> Self {
        Self::Vt(e.into_wire())
    }
}

impl From<StateKeyError> for VtFail {
    fn from(e: StateKeyError) -> Self {
        Self::Vt(VersionedTrieError::from(e))
    }
}

type R<T> = Result<T, VtFail>;

fn fail<'py>(py: Python<'py>) -> impl Fn(VtFail) -> Fail<'py> {
    move |e| match e {
        VtFail::Vt(v) => v.refuse(py),
        VtFail::ForeignVersion => Fail::Internal(Fault::ForeignVersion),
    }
}

/// A version key's versions in and out of [`Ver`].
trait Versions: VersionKey + Clone + Send + Sync + 'static
where
    Self::Version: Send + Sync,
{
    fn to_ver(v: &Self::Version) -> Ver;
    fn from_ver(v: &Ver) -> R<Self::Version>;
    /// Whether `v` is of this key's kind, refused as [`Versions::from_ver`] refuses it, without making it.
    fn kind_of(v: &Ver) -> R<()>;
}

impl Versions for U64Key {
    fn to_ver(v: &u64) -> Ver {
        Ver::Int(*v)
    }

    fn from_ver(v: &Ver) -> R<u64> {
        match v {
            Ver::Int(n) => Ok(*n),
            Ver::Bytes(_) => Err(VtFail::ForeignVersion),
        }
    }

    fn kind_of(v: &Ver) -> R<()> {
        Self::from_ver(v).map(drop)
    }
}

impl Versions for BytesKey {
    fn to_ver(v: &Vec<u8>) -> Ver {
        Ver::Bytes(Arc::from(v.as_slice()))
    }

    fn from_ver(v: &Ver) -> R<Vec<u8>> {
        match v {
            Ver::Bytes(b) => Ok(b.to_vec()),
            Ver::Int(_) => Err(VtFail::ForeignVersion),
        }
    }
    fn kind_of(v: &Ver) -> R<()> {
        match v {
            Ver::Bytes(_) => Ok(()),
            Ver::Int(_) => Err(VtFail::ForeignVersion),
        }
    }
}

fn digest<H: Hasher>(b: &[u8]) -> R<Digest<H>> {
    Digest::<H>::from_slice(b).map_err(|_| {
        VtFail::Vt(VersionedTrieError::Malformed {
            reason: alloc::format!("a digest is {} bytes, got {}", H::OUTPUT_SIZE, b.len()),
        })
    })
}

/// A caller's trusted root: a digest of `H`, or `Malformed` naming the root, parsed before the proof is decoded.
fn root_digest<H: Hasher>(b: &[u8]) -> R<Digest<H>> {
    Digest::<H>::from_slice(b).map_err(|_| {
        VtFail::Vt(VersionedTrieError::Malformed {
            reason: alloc::format!("root: a digest is {} bytes, got {}", H::OUTPUT_SIZE, b.len()),
        })
    })
}

fn state_key(text: &str) -> R<StateKey> {
    Ok(StateKey::parse(text)?)
}

/// What a checked state proof shows; each answer re-checks the proof (it was checked when made, so it holds).
trait State: Send + Sync {
    fn lookup(&self, key: &str) -> R<Option<Vec<u8>>>;
    fn holds(&self, key: &str, value: Option<&Value>) -> R<bool>;
    fn namespace(&self, ns: &str) -> R<Vec<(String, Vec<u8>)>>;
    fn range(&self, from: &str, until: Option<&str>) -> R<Vec<(String, Vec<u8>)>>;
}

/// A replica, behind the boundary.
trait Copy_: Send + Sync {
    fn head(&self) -> Option<HeadN>;
    fn root(&self) -> R<Option<Vec<u8>>>;
    fn get(&self, key: &str) -> R<Option<Value>>;
    fn entries(&self) -> Vec<(String, Value)>;
    fn len(&self) -> usize;
    fn apply(&self, delta: &Value) -> R<Box<dyn Copy_>>;
}

/// A delta, with its parts as Python reads them.
struct DeltaN {
    parent: Option<HeadN>,
    head: HeadN,
    upserts: Vec<(String, Value)>,
    removes: Vec<String>,
}

/// A snapshot chunk, with its parts as Python reads them.
enum ChunkN {
    Head(HeadN),
    State(Vec<(String, Value)>),
    History(Vec<(Ver, Vec<u8>)>),
}

/// A versioned trie's configuration, behind the boundary.
trait Vt: Send + Sync {
    fn algorithm(&self) -> HashAlgorithm;
    fn empty_state_root(&self) -> Vec<u8>;
    fn vkey(&self, v: &Ver) -> R<Vec<u8>>;
    fn value_hash(&self, v: &Value) -> Vec<u8>;
    fn bytes_hash(&self, b: &[u8]) -> Vec<u8>;
    fn decode_head(&self, v: &Value) -> R<HeadN>;
    fn encode_head(&self, h: &HeadN) -> R<Value>;
    fn root(&self, h: &HeadN) -> R<Vec<u8>>;
    fn decode_delta(&self, v: &Value) -> R<DeltaN>;
    fn decode_chunk(&self, b: &[u8]) -> R<ChunkN>;
    fn decode_proof(&self, v: &Value) -> R<HeadN>;
    fn verify_head(&self, root: &[u8], proof: &Value) -> R<HeadN>;
    fn verify_state(&self, root: &[u8], proof: &Value, at: Option<&Ver>) -> R<Box<dyn State>>;
    fn verify_version(&self, root: &[u8], proof: &Value, u: &Ver) -> R<Option<Vec<u8>>>;
    fn verify_versions(
        &self,
        root: &[u8],
        proof: &Value,
        from: &Ver,
        until: Option<&Ver>,
        claimed: &[(Ver, &[u8])],
    ) -> R<bool>;
    fn verify_as_of(&self, root: &[u8], proof: &Value, t: &Ver) -> R<Option<(Ver, Vec<u8>)>>;
    fn empty_replica(&self) -> Box<dyn Copy_>;
    fn restore(&self, trusted: &HeadN, budget: SnapshotBudget) -> R<Box<dyn Restoring + '_>>;
}

/// A snapshot read chunk by chunk: each chunk's bytes are decoded and checked before the next is read, and the
/// entries are kept only by the reader, which ends in a replica whose roots it has rebuilt.
trait Restoring: Send {
    /// Refuses a chunk of `len` bytes over the wire limit, before it is read.
    fn admit(&self, len: usize) -> R<()>;
    fn feed(&mut self, chunk: &[u8]) -> R<()>;
    fn finish(self: Box<Self>) -> R<Box<dyn Copy_>>;
}

struct Reading<'a, K: Versions, H: Hasher>
where
    K::Version: Send + Sync,
{
    vt: &'a VersionedTrie<K, H>,
    reader: SnapshotReader<'a, K, H>,
}

impl<K: Versions, H: Hasher + Send + Sync + 'static> Restoring for Reading<'_, K, H>
where
    K::Version: Send + Sync,
    H::Output: Send + Sync,
{
    fn admit(&self, len: usize) -> R<()> {
        Ok(self.vt.check_chunk_len(len)?)
    }

    fn feed(&mut self, chunk: &[u8]) -> R<()> {
        Ok(self.reader.feed(self.vt.decode_chunk(chunk)?)?)
    }

    fn finish(self: Box<Self>) -> R<Box<dyn Copy_>> {
        Ok(Box::new(Kept(self.reader.finish()?)))
    }
}

struct Typed<K: Versions, H: Hasher>(VersionedTrie<K, H>)
where
    K::Version: Send + Sync;

fn head_n<K: Versions, H: Hasher>(h: &Head<K::Version, H>) -> HeadN
where
    K::Version: Send + Sync,
{
    HeadN {
        version: K::to_ver(&h.version),
        state_root: h.state_root.as_bytes().to_vec(),
        history_root: h.history_root.as_bytes().to_vec(),
    }
}

fn head_t<K: Versions, H: Hasher>(h: &HeadN) -> R<Head<K::Version, H>>
where
    K::Version: Send + Sync,
{
    Ok(Head {
        version: K::from_ver(&h.version)?,
        state_root: digest(&h.state_root)?,
        history_root: digest(&h.history_root)?,
    })
}

fn listed<H: Hasher>(es: Vec<(StateKey, Digest<H>)>) -> Vec<(String, Vec<u8>)> {
    es.into_iter().map(|(k, h)| (String::from(k.as_str()), h.as_bytes().to_vec())).collect()
}

/// A state proof and the configuration that checked it.
struct CheckedState<K: Versions, H: Hasher>
where
    K::Version: Send + Sync,
{
    vt: VersionedTrie<K, H>,
    root: Digest<H>,
    proof: VersionedTrieProof<K::Version, H>,
    at: Option<K::Version>,
}

impl<K: Versions, H: Hasher + Send + Sync + 'static> CheckedState<K, H>
where
    K::Version: Send + Sync,
    H::Output: Send + Sync,
{
    fn with<T>(&self, f: impl FnOnce(&dilf4s_proofs::versioned::VerifiedState<'_, H>) -> R<T>) -> R<T> {
        let s = match &self.at {
            None => self.vt.verify_state(&self.root, &self.proof)?,
            Some(u) => self.vt.verify_historical_key(&self.root, &self.proof, u)?,
        };
        f(&s)
    }
}

impl<K: Versions, H: Hasher + Send + Sync + 'static> State for CheckedState<K, H>
where
    K::Version: Send + Sync,
    H::Output: Send + Sync,
{
    fn lookup(&self, key: &str) -> R<Option<Vec<u8>>> {
        let k = state_key(key)?;
        self.with(|s| Ok(s.lookup(&k)?.map(|h| h.as_bytes().to_vec())))
    }

    fn holds(&self, key: &str, value: Option<&Value>) -> R<bool> {
        let k = state_key(key)?;
        self.with(|s| Ok(s.holds(&k, value)?))
    }

    fn namespace(&self, ns: &str) -> R<Vec<(String, Vec<u8>)>> {
        let n = StateNamespace::parse(ns)?;
        self.with(|s| Ok(listed(s.namespace(&n)?)))
    }

    fn range(&self, from: &str, until: Option<&str>) -> R<Vec<(String, Vec<u8>)>> {
        let f = state_key(from)?;
        let u = until.map(state_key).transpose()?;
        self.with(|s| Ok(listed(s.range(&f, u.as_ref())?)))
    }
}

struct Kept<K: Versions, H: Hasher>(Replica<K, H>)
where
    K::Version: Send + Sync;

impl<K: Versions, H: Hasher + Send + Sync + 'static> Copy_ for Kept<K, H>
where
    K::Version: Send + Sync,
    H::Output: Send + Sync,
{
    fn head(&self) -> Option<HeadN> {
        self.0.head().map(head_n::<K, H>)
    }

    fn root(&self) -> R<Option<Vec<u8>>> {
        Ok(self.0.root()?.map(|d| d.as_bytes().to_vec()))
    }

    fn get(&self, key: &str) -> R<Option<Value>> {
        Ok(self.0.get(&state_key(key)?).cloned())
    }

    fn entries(&self) -> Vec<(String, Value)> {
        self.0.entries().map(|(k, v)| (String::from(k.as_str()), v.clone())).collect()
    }

    fn len(&self) -> usize {
        self.0.len()
    }

    fn apply(&self, delta: &Value) -> R<Box<dyn Copy_>> {
        let d = self.0.versioned_trie().decode_delta(delta)?;
        // the replica Python holds never changes: the delta applies to a copy, which shares the rest
        let mut next = self.0.clone();
        next.apply_delta(&d)?;
        Ok(Box::new(Self(next)))
    }
}

impl<K: Versions, H: Hasher + Send + Sync + 'static> Vt for Typed<K, H>
where
    K::Version: Send + Sync,
    H::Output: Send + Sync,
{
    fn algorithm(&self) -> HashAlgorithm {
        H::ALGORITHM
    }

    fn empty_state_root(&self) -> Vec<u8> {
        self.0.hashing().empty().as_bytes().to_vec()
    }

    fn vkey(&self, v: &Ver) -> R<Vec<u8>> {
        Ok(self.0.vkey(&K::from_ver(v)?)?)
    }

    fn value_hash(&self, v: &Value) -> Vec<u8> {
        self.0.value_hash(v).as_bytes().to_vec()
    }

    fn bytes_hash(&self, b: &[u8]) -> Vec<u8> {
        self.0.bytes_hash(b).as_bytes().to_vec()
    }

    fn decode_head(&self, v: &Value) -> R<HeadN> {
        let wire = w::VersionedTrieHead::from_value(v)
            .map_err(|e| VersionedTrieError::Malformed { reason: alloc::format!("{e}") })?;
        Ok(head_n::<K, H>(&self.0.head_from_wire(&wire)?))
    }

    fn encode_head(&self, h: &HeadN) -> R<Value> {
        let wire = self.0.head_to_wire(&head_t::<K, H>(h)?)?;
        Ok(wire.to_value().map_err(|e| VersionedTrieError::Malformed { reason: alloc::format!("{e}") })?)
    }

    fn root(&self, h: &HeadN) -> R<Vec<u8>> {
        Ok(self.0.root(&head_t::<K, H>(h)?)?.as_bytes().to_vec())
    }

    fn decode_delta(&self, v: &Value) -> R<DeltaN> {
        let d: Delta<K::Version, H> = self.0.decode_delta(v)?;
        Ok(DeltaN {
            parent: d.parent.as_ref().map(head_n::<K, H>),
            head: head_n::<K, H>(&d.head),
            upserts: d.upserts.into_iter().map(|(k, v)| (String::from(k.as_str()), v)).collect(),
            removes: d.removes.iter().map(|k| String::from(k.as_str())).collect(),
        })
    }

    fn decode_chunk(&self, b: &[u8]) -> R<ChunkN> {
        Ok(match self.0.decode_chunk(b)? {
            SnapshotChunk::Head(h) => ChunkN::Head(head_n::<K, H>(&h)),
            SnapshotChunk::State(es) => {
                ChunkN::State(es.into_iter().map(|(k, v)| (String::from(k.as_str()), v)).collect())
            }
            SnapshotChunk::History(vs) => {
                ChunkN::History(vs.iter().map(|(u, s)| (K::to_ver(u), s.as_bytes().to_vec())).collect())
            }
        })
    }

    fn decode_proof(&self, v: &Value) -> R<HeadN> {
        Ok(head_n::<K, H>(&self.0.decode_proof(v)?.head))
    }

    fn verify_head(&self, root: &[u8], proof: &Value) -> R<HeadN> {
        // cheap checks first: the caller's root, then the proof
        let r = root_digest::<H>(root)?;
        let p = self.0.decode_proof(proof)?;
        Ok(head_n::<K, H>(&self.0.verify_head(&r, &p)?))
    }

    fn verify_state(&self, root: &[u8], proof: &Value, at: Option<&Ver>) -> R<Box<dyn State>> {
        // cheap checks first: the caller's root and version, then the proof
        let r = root_digest::<H>(root)?;
        let u = at.map(K::from_ver).transpose()?;
        let p = self.0.decode_proof(proof)?;
        // checked now, so a refusal is the call's; the answers re-check it
        match &u {
            None => self.0.verify_state(&r, &p).map(drop)?,
            Some(u) => self.0.verify_historical_key(&r, &p, u).map(drop)?,
        }
        Ok(Box::new(CheckedState { vt: self.0.clone(), root: r, proof: p, at: u }))
    }

    fn verify_version(&self, root: &[u8], proof: &Value, u: &Ver) -> R<Option<Vec<u8>>> {
        // cheap checks first: the caller's root and version, then the proof
        let (r, u) = (root_digest::<H>(root)?, K::from_ver(u)?);
        let p = self.0.decode_proof(proof)?;
        let found = self.0.verify_version(&r, &p, &u)?;
        Ok(found.map(|d| d.as_bytes().to_vec()))
    }

    fn verify_versions(
        &self,
        root: &[u8],
        proof: &Value,
        from: &Ver,
        until: Option<&Ver>,
        claimed: &[(Ver, &[u8])],
    ) -> R<bool> {
        // cheap checks first: the caller's root and bounds, then the proof
        let r = root_digest::<H>(root)?;
        let (f, u) = (K::from_ver(from)?, until.map(K::from_ver).transpose()?);
        let p = self.0.decode_proof(proof)?;
        // the claims checked in order (each version's kind, each state root's width) without owning a version; Rust then
        // binds the proof and reads its history and range before it reads a claim, so those checks are
        // made first with no claims (refusing as Rust would), and the claims' versions are owned only past them
        let roots = claimed.iter().map(|(v, s)| K::kind_of(v).and_then(|()| digest::<H>(s))).collect::<R<Vec<_>>>()?;
        self.0.verify_versions(&r, &p, &f, u.as_ref(), &[])?;
        // Rust next reads each claim's version key, in order, refusing the first that has none: each distinct version
        // (a shared one met again is the same version) is checked so first, owned one at a time, so a claim refused
        // there costs no copy of the others; only claims that all pass are owned together
        let (mut ints, mut shared) = (alloc::collections::BTreeSet::new(), alloc::collections::BTreeSet::new());
        for (v, _) in claimed {
            let fresh = match v {
                Ver::Int(n) => ints.insert(*n),
                Ver::Bytes(b) => shared.insert(Arc::as_ptr(b).cast::<u8>().addr()),
            };
            if fresh {
                self.0.vkey(&K::from_ver(v)?)?;
            }
        }
        let cs = claimed.iter().zip(roots).map(|((v, _), s)| Ok((K::from_ver(v)?, s))).collect::<R<Vec<_>>>()?;
        Ok(self.0.verify_versions(&r, &p, &f, u.as_ref(), &cs)?)
    }

    fn verify_as_of(&self, root: &[u8], proof: &Value, t: &Ver) -> R<Option<(Ver, Vec<u8>)>> {
        // cheap checks first: the caller's root and version, then the proof
        let (r, t) = (root_digest::<H>(root)?, K::from_ver(t)?);
        let p = self.0.decode_proof(proof)?;
        let found = self.0.verify_as_of(&r, &p, &t)?;
        Ok(found.map(|(v, s)| (K::to_ver(&v), s.as_bytes().to_vec())))
    }

    fn empty_replica(&self) -> Box<dyn Copy_> {
        Box::new(Kept(Replica::empty(self.0.clone())))
    }

    fn restore(&self, trusted: &HeadN, budget: SnapshotBudget) -> R<Box<dyn Restoring + '_>> {
        let head = head_t::<K, H>(trusted)?;
        Ok(Box::new(Reading { vt: &self.0, reader: self.0.snapshot_reader(head, budget) }))
    }
}

// ------------------------------------------------------------------------------------------------ Python

#[derive(Clone, Copy)]
enum KeyKind {
    UnsignedLong(U64Key),
    Bytes(BytesKey),
}

/// How a version becomes a history-trie key: `unsigned_long(w)` (an `int`, `w` bytes big-endian, `1..8`) or
/// `bytes(w)` (versions that are `w`-byte keys already, `1..1024`).
#[pyclass(frozen, module = "dilf4s._native", name = "VersionKey")]
pub(crate) struct PyVersionKey(KeyKind);

#[pymethods]
impl PyVersionKey {
    /// Non-negative integers in `width` bytes (8 unless given), the largest `2**(8 * width) - 1`, capped at `2**63 - 1`.
    #[staticmethod]
    #[pyo3(signature = (width = None))]
    fn unsigned_long(py: Python<'_>, width: Option<&Bound<'_, PyAny>>) -> PyResult<Py<PyAny>> {
        call(py, || {
            let w = width.filter(|w| !w.is_none()).map_or(Ok(8), |w| u64_arg(w, at(0)))?;
            let w = u8::try_from(w).unwrap_or(u8::MAX);
            let key = U64Key::new(w).map_err(|e| e.refuse(py))?;
            Ok(Bound::new(py, Self(KeyKind::UnsignedLong(key)))?.into_any())
        })
    }

    /// Versions that are `width`-byte keys.
    #[staticmethod]
    fn bytes(width: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = width.py();
        call(py, || {
            let w = u16::try_from(u64_arg(width, at(0))?).unwrap_or(u16::MAX);
            let key = BytesKey::new(w).map_err(|e| e.refuse(py))?;
            Ok(Bound::new(py, Self(KeyKind::Bytes(key)))?.into_any())
        })
    }

    /// `unsignedLong` or `bytes`.
    #[getter]
    const fn kind(&self) -> &'static str {
        match self.0 {
            KeyKind::UnsignedLong(_) => "unsignedLong",
            KeyKind::Bytes(_) => "bytes",
        }
    }

    /// The width in bytes.
    #[getter]
    fn width(&self) -> u16 {
        match self.0 {
            KeyKind::UnsignedLong(k) => k.width(),
            KeyKind::Bytes(k) => k.width(),
        }
    }
}

/// A versioned trie's configuration: the version key and the hash.
#[pyclass(frozen, module = "dilf4s._native", name = "VersionedTrie")]
pub(crate) struct PyVersionedTrie {
    vt: Arc<dyn Vt>,
    kind: KeyKind,
}

/// A state proof checked against a trusted root (`verify_state`, `verify_historical_key`).
#[pyclass(frozen, module = "dilf4s._native", name = "VerifiedState")]
pub(crate) struct PyVerifiedState(Box<dyn State>);

/// A replica: a versioned trie's whole state and history, kept in memory and following deltas. Frozen: applying a
/// delta gives a new replica, which shares what the delta does not change.
#[pyclass(frozen, module = "dilf4s._native", name = "Replica")]
pub(crate) struct PyReplica(Box<dyn Copy_>);

fn vt_of<'a, 'py>(obj: &'a Bound<'py, PyAny>, place: At) -> Result<&'a PyVersionedTrie, Fail<'py>> {
    obj.cast::<PyVersionedTrie>().map(Bound::get).map_err(|_| place.refused(HostType::VersionedTrie))
}

/// A `TypeMismatch` of a part of an argument as one of the whole argument, `expected` at `place`.
fn whole(f: Fail<'_>, expected: HostType, place: At) -> Fail<'_> {
    match f {
        Fail::Mismatch(_) => place.refused(expected),
        other => other,
    }
}

impl PyVersionedTrie {
    /// A version argument of this trie's key type: an int from 0 to 2**64 - 1, or bytes.
    fn ver<'py>(&self, obj: &Bound<'py, PyAny>, place: At) -> Result<Ver, Fail<'py>> {
        match self.kind {
            KeyKind::UnsignedLong(_) => Ok(Ver::Int(u64_arg(obj, place)?)),
            KeyKind::Bytes(_) => Ok(Ver::Bytes(Arc::from(bytes(obj, place)?.as_ref()))),
        }
    }

    /// A claimed version, as [`Self::ver`] reads it, except after a bytes version of the wrong width. Rust checks the
    /// claims in order and refuses at the first such, by its length: that one is copied, once, and the ones after it,
    /// which no check reaches, stand in as zero versions of the width. Many references to one large version then cost
    /// it once, never its size times the count.
    fn claimed_ver<'py>(&self, obj: &Bound<'py, PyAny>, claims: &mut Claims, place: At) -> Result<Ver, Fail<'py>> {
        let KeyKind::Bytes(k) = &self.kind else {
            return self.ver(obj, place);
        };
        let width = usize::from(k.width());
        let n = bytes_len(obj, place)?;
        if claims.past_bad {
            return Ok(claims.zero.get_or_insert_with(|| Ver::Bytes(Arc::from(alloc::vec![0; width]))).clone());
        }
        claims.past_bad = n != width;
        // a version met again is shared: its bytes are copied once, however many claims name it, and none is owned
        // apart until the proof has decoded (the trie converts the claims after it)
        let at = obj.as_ptr().addr();
        if let Some(v) = claims.seen.get(&at) {
            return Ok(v.clone());
        }
        let v = self.ver(obj, place)?;
        claims.seen.insert(at, v.clone());
        Ok(v)
    }

    /// A `VersionedHead` argument, exactly that class (its fields are read by their slots): one whose version is not
    /// of this trie's key type, or whose roots are not bytes, is not one (`versionedHead`, the whole argument).
    fn head_arg<'py>(&self, obj: &Bound<'py, PyAny>, place: At) -> Result<HeadN, Fail<'py>> {
        let py = obj.py();
        let class = crate::boundary::class(py, Module::ProofTypes, "VersionedHead")?;
        if !obj.get_type().is(&class) {
            return Err(place.refused(HostType::VersionedHead));
        }
        let head = |f| whole(f, HostType::VersionedHead, place);
        Ok(HeadN {
            version: self.ver(&obj.getattr("version")?, place).map_err(head)?,
            state_root: bytes(&obj.getattr("state_root")?, place).map_err(head)?.into_owned(),
            history_root: bytes(&obj.getattr("history_root")?, place).map_err(head)?.into_owned(),
        })
    }
}

fn py_ver<'py>(py: Python<'py>, v: &Ver) -> PyResult<Bound<'py, PyAny>> {
    match v {
        Ver::Int(n) => py_u64(py, *n),
        Ver::Bytes(b) => Ok(py_bytes(py, b)),
    }
}

fn py_head<'py>(py: Python<'py>, h: &HeadN) -> PyResult<Bound<'py, PyAny>> {
    instance(
        py,
        Module::ProofTypes,
        "VersionedHead",
        &[
            ("version", py_ver(py, &h.version)?),
            ("state_root", py_bytes(py, &h.state_root)),
            ("history_root", py_bytes(py, &h.history_root)),
        ],
    )
}

fn py_entries<'py>(py: Python<'py>, es: &[(String, Value)]) -> PyResult<Bound<'py, PyAny>> {
    let pairs = es
        .iter()
        .map(|(k, v)| py_tuple(py, vec![py_str(py, k), py_value(py, v.clone())?]))
        .collect::<PyResult<Vec<_>>>()?;
    py_tuple(py, pairs)
}

fn py_listing<'py>(py: Python<'py>, es: &[(String, Vec<u8>)]) -> PyResult<Bound<'py, PyAny>> {
    let pairs =
        es.iter().map(|(k, h)| py_tuple(py, vec![py_str(py, k), py_bytes(py, h)])).collect::<PyResult<Vec<_>>>()?;
    py_tuple(py, pairs)
}

fn make(kind: KeyKind, alg: HashAlgorithm) -> Result<Arc<dyn Vt>, VersionedTrieError> {
    Ok(match kind {
        KeyKind::UnsignedLong(k) => {
            with_hasher!(alg, H => { let vt: Arc<dyn Vt> = Arc::new(Typed(VersionedTrie::<U64Key, H>::new(k)?)); vt })
        }
        KeyKind::Bytes(k) => {
            with_hasher!(alg, H => { let vt: Arc<dyn Vt> = Arc::new(Typed(VersionedTrie::<BytesKey, H>::new(k)?)); vt })
        }
    })
}

#[pymethods]
impl PyVersionedTrie {
    /// The configuration for a version key, over SHA-256 unless a hash is named.
    #[staticmethod]
    #[pyo3(signature = (version_key, algorithm = None))]
    fn of(version_key: &Bound<'_, PyAny>, algorithm: Option<&Bound<'_, PyAny>>) -> PyResult<Py<PyAny>> {
        let py = version_key.py();
        call(py, || {
            let kind = version_key
                .cast::<PyVersionKey>()
                .map(|k| k.get().0)
                .map_err(|_| at(0).refused(HostType::VersionKey))?;
            let alg =
                algorithm.filter(|a| !a.is_none()).map_or(Ok(HashAlgorithm::Sha256), |a| as_algorithm(a, at(1)))?;
            let vt = make(kind, alg).map_err(|e| e.refuse(py))?;
            Ok(Bound::new(py, Self { vt, kind })?.into_any())
        })
    }

    /// The hash algorithm.
    #[getter]
    fn algorithm(&self) -> &'static str {
        self.vt.algorithm().name()
    }

    /// The version key.
    #[getter]
    fn version_key<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyAny>> {
        Bound::new(py, PyVersionKey(self.kind)).map(Bound::into_any)
    }

    /// The root of an empty state trie.
    #[getter]
    fn empty_state_root<'py>(&self, py: Python<'py>) -> Bound<'py, PyAny> {
        py_bytes(py, &self.vt.empty_state_root())
    }

    /// `vkey(v)`: a version's history-trie key.
    fn vkey(&self, version: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = version.py();
        call(py, || Ok(py_bytes(py, &self.vt.vkey(&self.ver(version, at(0))?).map_err(fail(py))?)))
    }

    /// The hash a trie commits for a value: `valueHash(commit(v))`.
    fn value_hash(&self, value: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = value.py();
        call(py, || {
            let v = crate::boundary::value(value, at(0))?;
            Ok(py_bytes(py, &py.detach(|| self.vt.value_hash(&v))))
        })
    }

    /// The hash a trie commits for a byte string (top slots and history entries).
    fn bytes_hash(&self, b: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = b.py();
        call(py, || Ok(py_bytes(py, &self.vt.bytes_hash(&bytes(b, at(0))?))))
    }

    /// A value every wire format can carry under `key`: at most `MAX_VALUE_DEPTH` deep and `MAX_VALUE_BYTES` long.
    #[allow(clippy::unused_self, reason = "a check of every configuration alike, kept beside the others it precedes")]
    fn check_value(&self, key: &Bound<'_, PyAny>, value: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = key.py();
        call(py, || {
            let k = state_key(&name(key, HostType::StateKey, at(0))?).map_err(fail(py))?;
            let v = crate::boundary::value(value, at(1))?;
            py.detach(|| check_value(&k, &v)).map_err(|e| e.refuse(py))?;
            Ok(py_none(py))
        })
    }

    /// A head from its wire record (a value).
    fn decode_head(&self, form: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = form.py();
        call(py, || Ok(py_head(py, &self.vt.decode_head(&value(form, at(0))?).map_err(fail(py))?)?))
    }

    /// A head's wire record.
    fn encode_head(&self, head: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = head.py();
        call(py, || Ok(py_value(py, self.vt.encode_head(&self.head_arg(head, at(0))?).map_err(fail(py))?)?))
    }

    /// The commitment root of a head: its top trie's root.
    fn root(&self, head: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = head.py();
        call(py, || Ok(py_bytes(py, &self.vt.root(&self.head_arg(head, at(0))?).map_err(fail(py))?)))
    }

    /// A delta from its canonical form: the parent head (none for the first commit), the new head, the upserts and the
    /// removes.
    fn decode_delta(&self, form: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = form.py();
        call(py, || {
            let d = self.vt.decode_delta(&value(form, at(0))?).map_err(fail(py))?;
            let parent = d.parent.as_ref().map_or_else(|| Ok(py_none(py)), |h| py_head(py, h))?;
            let removes = py_tuple(py, d.removes.iter().map(|k| py_str(py, k)).collect())?;
            Ok(instance(
                py,
                Module::ProofTypes,
                "Delta",
                &[
                    ("parent", parent),
                    ("head", py_head(py, &d.head)?),
                    ("upserts", py_entries(py, &d.upserts)?),
                    ("removes", removes),
                ],
            )?)
        })
    }

    /// A snapshot chunk from its CBOR: `HeadChunk`, `StateChunk` or `HistoryChunk`.
    fn decode_chunk(&self, data: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = data.py();
        call(py, || {
            let c = self.vt.decode_chunk(&bytes(data, at(0))?).map_err(fail(py))?;
            Ok(match c {
                ChunkN::Head(h) => instance(py, Module::ProofTypes, "HeadChunk", &[("head", py_head(py, &h)?)])?,
                ChunkN::State(es) => {
                    instance(py, Module::ProofTypes, "StateChunk", &[("entries", py_entries(py, &es)?)])?
                }
                ChunkN::History(vs) => {
                    let pairs = vs
                        .iter()
                        .map(|(v, s)| py_tuple(py, vec![py_ver(py, v)?, py_bytes(py, s)]))
                        .collect::<PyResult<Vec<_>>>()?;
                    instance(py, Module::ProofTypes, "HistoryChunk", &[("versions", py_tuple(py, pairs)?)])?
                }
            })
        })
    }

    /// Decodes a proof (its canonical form), giving the head it claims; a proof heavier than `MAX_PROOF_WEIGHT` is
    /// `Malformed` before it is decoded.
    fn decode_proof(&self, form: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = form.py();
        call(py, || {
            let v = value(form, at(0))?;
            Ok(py_head(py, &py.detach(|| self.vt.decode_proof(&v)).map_err(fail(py))?)?)
        })
    }

    /// Rule 7: the head the proof binds to `root`, with the head invariant.
    fn verify_head(&self, root: &Bound<'_, PyAny>, proof: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = root.py();
        call(py, || {
            let (r, p) = (bytes(root, at(0))?, value(proof, at(1))?);
            Ok(py_head(py, &py.detach(|| self.vt.verify_head(&r, &p)).map_err(fail(py))?)?)
        })
    }

    /// Rule 2: a proof about the current state, checked against the head's state root.
    fn verify_state(&self, root: &Bound<'_, PyAny>, proof: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = root.py();
        call(py, || {
            let (r, p) = (bytes(root, at(0))?, value(proof, at(1))?);
            let s = py.detach(|| self.vt.verify_state(&r, &p, None)).map_err(fail(py))?;
            Ok(Bound::new(py, PyVerifiedState(s))?.into_any())
        })
    }

    /// Rule 4: a proof about the state at version `at`.
    fn verify_historical_key(
        &self,
        root: &Bound<'_, PyAny>,
        proof: &Bound<'_, PyAny>,
        at: &Bound<'_, PyAny>,
    ) -> PyResult<Py<PyAny>> {
        let py = root.py();
        call(py, || {
            // the version argument is named `at`, as the spec names it
            let arg = crate::boundary::at;
            let (r, p, u) = (bytes(root, arg(0))?, value(proof, arg(1))?, self.ver(at, arg(2))?);
            let s = py.detach(|| self.vt.verify_state(&r, &p, Some(&u))).map_err(fail(py))?;
            Ok(Bound::new(py, PyVerifiedState(s))?.into_any())
        })
    }

    /// Rule 3: version `at`'s state root if the history committed it, `None` if it provably never did.
    fn verify_version(
        &self,
        root: &Bound<'_, PyAny>,
        proof: &Bound<'_, PyAny>,
        at: &Bound<'_, PyAny>,
    ) -> PyResult<Py<PyAny>> {
        let py = root.py();
        call(py, || {
            // the version argument is named `at`, as the spec names it
            let arg = crate::boundary::at;
            let (r, p, u) = (bytes(root, arg(0))?, value(proof, arg(1))?, self.ver(at, arg(2))?);
            let found = py.detach(|| self.vt.verify_version(&r, &p, &u)).map_err(fail(py))?;
            Ok(found.map_or_else(|| py_none(py), |s| py_bytes(py, &s)))
        })
    }

    /// Rule 5: `claimed` (`(version, state_root)` pairs) is exactly the committed versions in `[start, until)`.
    #[pyo3(signature = (root, proof, start, until, claimed))]
    fn verify_versions(
        &self,
        root: &Bound<'_, PyAny>,
        proof: &Bound<'_, PyAny>,
        start: &Bound<'_, PyAny>,
        until: &Bound<'_, PyAny>,
        claimed: &Bound<'_, PyAny>,
    ) -> PyResult<Py<PyAny>> {
        let py = root.py();
        call(py, || {
            let (r, p, f) = (bytes(root, at(0))?, value(proof, at(1))?, self.ver(start, at(2))?);
            let u = if until.is_none() { None } else { Some(self.ver(until, at(3))?) };
            let mut claims = Claims::default();
            // a claim that is not a (version, state root) pair of this trie's version type and bytes is refused by its
            // place among them (`versionRoot`)
            let checked = items(claimed, at(4))?
                .iter()
                .enumerate()
                .map(|(i, c)| {
                    let claim = at(4).element(i);
                    let [v, s] = tuple_of::<2>(c, HostType::VersionRoot, claim)?;
                    let not_claim = |f| whole(f, HostType::VersionRoot, claim);
                    let ver = self.claimed_ver(&v, &mut claims, claim).map_err(not_claim)?;
                    bytes_len(&s, claim).map_err(not_claim)?;
                    Ok((ver, s))
                })
                .collect::<Result<Vec<_>, Fail<'_>>>()?;
            // the state roots read once each (a shared buffer once in all)
            let (vers, roots): (Vec<Ver>, Vec<Bound<'_, PyAny>>) = checked.into_iter().unzip();
            let mut reads = Reads::default();
            let held = roots.iter().map(|s| reads.read(s, at(4))).collect::<Result<Vec<_>, _>>()?;
            let cs: Vec<(Ver, &[u8])> = vers.into_iter().zip(&held).map(|(v, s)| (v, reads.get(s))).collect();
            let verdict = py.detach(|| self.vt.verify_versions(&r, &p, &f, u.as_ref(), &cs)).map_err(fail(py))?;
            Ok(py_bool(py, verdict))
        })
    }

    /// Rule 6: the latest committed version at or before `at`, with its state root, or `None`.
    fn verify_as_of(
        &self,
        root: &Bound<'_, PyAny>,
        proof: &Bound<'_, PyAny>,
        at: &Bound<'_, PyAny>,
    ) -> PyResult<Py<PyAny>> {
        let py = root.py();
        call(py, || {
            // the version argument is named `at`, as the spec names it
            let arg = crate::boundary::at;
            let (r, p, t) = (bytes(root, arg(0))?, value(proof, arg(1))?, self.ver(at, arg(2))?);
            match py.detach(|| self.vt.verify_as_of(&r, &p, &t)).map_err(fail(py))? {
                None => Ok(py_none(py)),
                Some((v, s)) => Ok(py_tuple(py, vec![py_ver(py, &v)?, py_bytes(py, &s)])?),
            }
        })
    }
}

fn key_text<'py>(obj: &Bound<'py, PyAny>, expected: HostType, place: At) -> Result<String, Fail<'py>> {
    Ok(name(obj, expected, place)?.into_owned())
}

#[pymethods]
impl PyVerifiedState {
    /// The key's value hash, or `None` if it is proven absent; `NotCovered` if the proof does not reach it.
    fn lookup(&self, key: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = key.py();
        call(py, || {
            let k = key_text(key, HostType::StateKey, at(0))?;
            let found = py.detach(|| self.0.lookup(&k)).map_err(fail(py))?;
            Ok(found.map_or_else(|| py_none(py), |h| py_bytes(py, &h)))
        })
    }

    /// Whether the key holds the value (`None`, or a null value: is absent).
    #[pyo3(signature = (key, claimed = None))]
    fn holds(&self, key: &Bound<'_, PyAny>, claimed: Option<&Bound<'_, PyAny>>) -> PyResult<Py<PyAny>> {
        let py = key.py();
        call(py, || {
            let k = key_text(key, HostType::StateKey, at(0))?;
            let v = claimed.filter(|c| !c.is_none()).map(|c| value(c, at(1))).transpose()?;
            Ok(py_bool(py, py.detach(|| self.0.holds(&k, v.as_ref())).map_err(fail(py))?))
        })
    }

    /// Every `(key, valueHash)` under a namespace, in key order.
    fn namespace(&self, ns: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = ns.py();
        call(py, || {
            let n = key_text(ns, HostType::StateNamespace, at(0))?;
            Ok(py_listing(py, &py.detach(|| self.0.namespace(&n)).map_err(fail(py))?)?)
        })
    }

    /// Every `(key, valueHash)` in `[start, until)` (`until` `None` is unbounded), in key order.
    #[pyo3(signature = (start, until = None))]
    fn range(&self, start: &Bound<'_, PyAny>, until: Option<&Bound<'_, PyAny>>) -> PyResult<Py<PyAny>> {
        let py = start.py();
        call(py, || {
            let f = key_text(start, HostType::StateKey, at(0))?;
            let u = until.filter(|u| !u.is_none()).map(|u| key_text(u, HostType::StateKey, at(1))).transpose()?;
            Ok(py_listing(py, &py.detach(|| self.0.range(&f, u.as_deref())).map_err(fail(py))?)?)
        })
    }
}

/// A reader budget from two ints (the arguments at `items_at` and `bytes_at`), each from 0 to 2**53 - 1
/// (versioned-trie.md section 7): anything else is a `TypeMismatch` (`safeSize`).
fn budget_arg<'py>(
    max_items: &Bound<'py, PyAny>,
    items_at: At,
    max_bytes: &Bound<'py, PyAny>,
    bytes_at: At,
) -> Result<SnapshotBudget, Fail<'py>> {
    let out_of_range = |r: SnapshotResource| match r {
        SnapshotResource::Items => items_at.refused(HostType::SafeSize),
        SnapshotResource::Bytes => bytes_at.refused(HostType::SafeSize),
    };
    let items = u64_arg(max_items, items_at).map_err(|_| out_of_range(SnapshotResource::Items))?;
    let bytes = u64_arg(max_bytes, bytes_at).map_err(|_| out_of_range(SnapshotResource::Bytes))?;
    SnapshotBudget::new(items, bytes).map_err(|e| out_of_range(e.resource))
}

#[pymethods]
impl PyReplica {
    /// An empty replica, before the first commit.
    #[staticmethod]
    fn empty(vt: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = vt.py();
        call(py, || Ok(Bound::new(py, Self(vt_of(vt, at(0))?.vt.empty_replica()))?.into_any()))
    }

    /// A replica restored from snapshot chunks (their CBOR, in order: a list, a tuple, or an iterator such as a
    /// generator streaming them), every check of the snapshot reader against `trusted` within a budget of `max_items`
    /// items and `max_bytes` bytes, and both roots rebuilt. Each chunk is read, decoded and checked before the next is
    /// taken; none is kept but by the reader, and none is taken after a refusal. An exception an iterator raises is
    /// raised from this call unchanged, never a refusal, except `StopIteration` (or a subclass): the iterator protocol
    /// reads it as the end of the chunks, and a snapshot not complete by then is refused.
    #[staticmethod]
    fn restore(
        vt: &Bound<'_, PyAny>,
        trusted: &Bound<'_, PyAny>,
        chunks: &Bound<'_, PyAny>,
        max_items: &Bound<'_, PyAny>,
        max_bytes: &Bound<'_, PyAny>,
    ) -> PyResult<Py<PyAny>> {
        let py = vt.py();
        call(py, || {
            let t = vt_of(vt, at(0))?;
            let budget = budget_arg(max_items, at(3), max_bytes, at(4))?;
            let head = t.head_arg(trusted, at(1))?;
            let objs = items_lazily(chunks, at(2))?;
            let mut reader = t.vt.restore(&head, budget).map_err(fail(py))?;
            for (i, c) in objs.enumerate() {
                let c = c?;
                // measured before it is copied, and a fresh read each: a chunk's copy, if it needs one, is dropped
                // once it is fed; no item after a refused one is reached
                reader.admit(bytes_len(&c, at(2).element(i))?).map_err(fail(py))?;
                let mut reads = Reads::default();
                let chunk = reads.read(&c, at(2).element(i))?;
                let b = reads.get(&chunk);
                py.detach(|| reader.feed(b)).map_err(fail(py))?;
            }
            let r = py.detach(|| reader.finish()).map_err(fail(py))?;
            Ok(Bound::new(py, Self(r))?.into_any())
        })
    }

    /// The head, if anything was committed.
    #[getter]
    fn head<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyAny>> {
        self.0.head().map_or_else(|| Ok(py_none(py)), |h| py_head(py, &h))
    }

    /// The commitment root of the head, if anything was committed.
    fn root(&self, py: Python<'_>) -> PyResult<Py<PyAny>> {
        call(py, || Ok(self.0.root().map_err(fail(py))?.map_or_else(|| py_none(py), |r| py_bytes(py, &r))))
    }

    /// The value at `key`, if present.
    fn get(&self, key: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = key.py();
        call(py, || {
            let found = self.0.get(&key_text(key, HostType::StateKey, at(0))?).map_err(fail(py))?;
            Ok(found.map_or_else(|| Ok(py_none(py)), |v| py_value(py, v))?)
        })
    }

    /// Every entry, in key order.
    fn entries<'py>(&self, py: Python<'py>) -> PyResult<Bound<'py, PyAny>> {
        py_entries(py, &self.0.entries())
    }

    fn __len__(&self) -> usize {
        self.0.len()
    }

    /// The replica after a delta (its canonical form): every check of versioned-trie.md section 7, both roots
    /// recomputed. This replica is unchanged.
    fn apply_delta(&self, delta: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
        let py = delta.py();
        call(py, || {
            let d = value(delta, at(0))?;
            let next = py.detach(|| self.0.apply(&d)).map_err(fail(py))?;
            Ok(Bound::new(py, Self(next))?.into_any())
        })
    }
}

/// A state key (versioned-trie.md section 2), checked: its text.
#[pyfunction]
fn state_key_parse(text: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = text.py();
    call(py, || {
        let k = StateKey::parse(&name(text, HostType::Text, at(0))?).map_err(|e| e.refuse(py))?;
        Ok(py_str(py, k.as_str()))
    })
}

/// A state key from its trie key (UTF-8 bytes): too long, then not UTF-8, then the grammar.
#[pyfunction]
fn state_key_from_bytes(data: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = data.py();
    call(py, || {
        let k = StateKey::from_bytes(&bytes(data, at(0))?).map_err(|e| e.refuse(py))?;
        Ok(py_str(py, k.as_str()))
    })
}

/// A state namespace, checked: a key that leaves room for one more segment.
#[pyfunction]
fn state_namespace_parse(text: &Bound<'_, PyAny>) -> PyResult<Py<PyAny>> {
    let py = text.py();
    call(py, || {
        let n = StateNamespace::parse(&name(text, HostType::Text, at(0))?).map_err(|e| e.refuse(py))?;
        Ok(py_str(py, n.as_str()))
    })
}

pub(crate) fn register(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_class::<PyVersionKey>()?;
    m.add_class::<PyVersionedTrie>()?;
    m.add_class::<PyVerifiedState>()?;
    m.add_class::<PyReplica>()?;
    m.add_function(wrap_pyfunction!(state_key_parse, m)?)?;
    m.add_function(wrap_pyfunction!(state_key_from_bytes, m)?)?;
    m.add_function(wrap_pyfunction!(state_namespace_parse, m)?)?;
    m.add("VERSIONED_MAX_VALUE_BYTES", dilf4s_proofs::versioned::MAX_VALUE_BYTES)?;
    m.add("VERSIONED_MAX_VALUE_DEPTH", dilf4s_proofs::versioned::MAX_VALUE_DEPTH)?;
    m.add("VERSIONED_MAX_CHUNK_ENTRIES", dilf4s_proofs::versioned::MAX_CHUNK_ENTRIES)?;
    m.add("VERSIONED_MAX_CHUNK_BYTES", dilf4s_proofs::versioned::MAX_CHUNK_BYTES)?;
    Ok(())
}
