//! Snapshots (docs/specs/versioned-trie.md §7): chunks decoded from canonical CBOR, and a reader that checks them one
//! by one against a head the caller already trusts, within the caller's budget, and ends in a replica whose roots it
//! has rebuilt: no entry is observable before both roots match the trusted head.

use alloc::string::String;
use alloc::vec::Vec;

use dilf4s_core::Preview;
use dilf4s_core::cbor;
use dilf4s_core::codec::Model;
use dilf4s_core::generated::versioned_trie as w;
use dilf4s_core::hash::{Digest, Hasher};
use dilf4s_core::value::Value;

use super::{
    Head, MAX_CHUNK_BYTES, MAX_CHUNK_ENTRIES, MAX_VALUE_BYTES, Replica, StateKey, VersionKey, VersionedTrie,
    VersionedTrieError, check_value, malformed,
};

/// One chunk of a snapshot stream.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SnapshotChunk<V, H: Hasher> {
    /// The head, first.
    Head(Head<V, H>),
    /// Current entries, in strictly increasing key order across all state chunks.
    State(Vec<(StateKey, Value)>),
    /// Committed versions with their state roots, strictly increasing, ending with the head version.
    History(Vec<(V, Digest<H>)>),
}

/// A whole versioned trie as a snapshot carries it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Snapshot<V, H: Hasher> {
    /// The head.
    pub head: Head<V, H>,
    /// Every current entry, in key order.
    pub entries: Vec<(StateKey, Value)>,
    /// Every committed version with its state root, in order.
    pub history: Vec<(V, Digest<H>)>,
}

/// What a snapshot budget limits.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SnapshotResource {
    /// State entries plus history entries.
    Items,
    /// Each state entry's key and canonical CBOR value, plus each history entry's version key and state root.
    Bytes,
}

impl SnapshotResource {
    const fn what(self) -> &'static str {
        match self {
            Self::Items => "a snapshot's items",
            Self::Bytes => "a snapshot's bytes",
        }
    }
}

/// A receiver's budget for one snapshot (docs/specs/versioned-trie.md §7): totals over the state and the history
/// together, each limit from 0 to [`SnapshotBudget::MAX_LIMIT`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SnapshotBudget {
    items: u64,
    bytes: u64,
}

/// A budget limit over [`SnapshotBudget::MAX_LIMIT`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SnapshotBudgetOutOfRange {
    /// Which limit.
    pub resource: SnapshotResource,
    /// The limit asked for.
    pub requested: u64,
}

impl SnapshotBudget {
    /// The largest limit: 2^53 − 1, which every implementation holds exactly.
    pub const MAX_LIMIT: u64 = (1 << 53) - 1;

    /// A budget of at most `items` items and `bytes` bytes.
    pub const fn new(items: u64, bytes: u64) -> Result<Self, SnapshotBudgetOutOfRange> {
        if items > Self::MAX_LIMIT {
            Err(SnapshotBudgetOutOfRange { resource: SnapshotResource::Items, requested: items })
        } else if bytes > Self::MAX_LIMIT {
            Err(SnapshotBudgetOutOfRange { resource: SnapshotResource::Bytes, requested: bytes })
        } else {
            Ok(Self { items, bytes })
        }
    }

    /// The item limit.
    pub const fn items(&self) -> u64 {
        self.items
    }

    /// The byte limit.
    pub const fn bytes(&self) -> u64 {
        self.bytes
    }
}

/// A snapshot refused while it is read: over the reader's budget, or by a rule of the versioned trie.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SnapshotError {
    /// A chunk would take a total over its limit; nothing in it was kept.
    OverBudget {
        /// Which total.
        resource: SnapshotResource,
        /// The budget's limit.
        limit: u64,
        /// The total the chunk would reach.
        reached: u64,
    },
    /// A rule of the snapshot, or a root the entries do not rebuild.
    Refused(VersionedTrieError),
}

impl From<VersionedTrieError> for SnapshotError {
    fn from(e: VersionedTrieError) -> Self {
        Self::Refused(e)
    }
}

impl SnapshotError {
    /// The refusal in the shared family: over budget is `TooLarge` with the budget's limit.
    pub fn into_wire(self) -> VersionedTrieError {
        match self {
            Self::OverBudget { resource, limit, .. } => {
                VersionedTrieError::TooLarge { what: String::from(resource.what()), limit }
            }
            Self::Refused(e) => e,
        }
    }
}

impl core::fmt::Display for SnapshotError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            Self::OverBudget { resource, limit, reached } => {
                write!(f, "{} would reach {reached}, over the budget's {limit}", resource.what())
            }
            Self::Refused(e) => write!(f, "{e}"),
        }
    }
}

/// A chunk's charge against the budget, refused when it would take the total over the limit.
fn charge(resource: SnapshotResource, total: u64, amount: u64, limit: u64) -> Result<u64, SnapshotError> {
    match total.checked_add(amount) {
        Some(reached) if reached <= limit => Ok(reached),
        reached => Err(SnapshotError::OverBudget { resource, limit, reached: reached.unwrap_or(u64::MAX) }),
    }
}

/// A length as a budget amount (lengths here are far below `u64::MAX`).
fn len64(n: usize) -> u64 {
    u64::try_from(n).unwrap_or(u64::MAX)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Stage {
    Head,
    State,
    History,
    Done,
}

/// Checks a snapshot chunk by chunk against a trusted head within a budget, refusing it at the first chunk that
/// breaks a rule or would pass the budget. A refused chunk leaves the reader unchanged. The roots, which need every
/// entry, are checked by [`SnapshotReader::finish`], which alone gives the entries, as a replica.
pub struct SnapshotReader<'a, K: VersionKey, H: Hasher> {
    vt: &'a VersionedTrie<K, H>,
    trusted: Head<K::Version, H>,
    budget: SnapshotBudget,
    items: u64,
    bytes: u64,
    stage: Stage,
    last_key: Option<Vec<u8>>,
    last_version: Option<Vec<u8>>,
    entries: Vec<(StateKey, Value)>,
    history: Vec<(K::Version, Digest<H>)>,
}

fn refuse<T>(reason: &str) -> Result<T, SnapshotError> {
    Err(SnapshotError::Refused(malformed(alloc::format!("snapshot: {reason}"))))
}

fn sized(n: usize, what: &str) -> Result<(), SnapshotError> {
    if (1..=MAX_CHUNK_ENTRIES).contains(&n) {
        Ok(())
    } else {
        refuse(&alloc::format!("a {what} chunk holds 1..{MAX_CHUNK_ENTRIES} items, not {n}"))
    }
}

/// Keys in strictly increasing order, each named by `show` when one does not follow: a state key by a preview of its
/// hex, a version by its key's full hex ([`super::version_hex`], bounded by the width).
fn increasing(
    previous: Option<&Vec<u8>>,
    keys: &[Vec<u8>],
    what: &str,
    show: fn(&[u8]) -> String,
) -> Result<(), SnapshotError> {
    let mut last = previous;
    for k in keys {
        if let Some(a) = last
            && a >= k
        {
            return refuse(&alloc::format!("{what} {} does not follow {}", show(k), show(a)));
        }
        last = Some(k);
    }
    Ok(())
}

impl<K: VersionKey, H: Hasher> VersionedTrie<K, H> {
    /// Refuses a snapshot chunk of `len` bytes over `MAX_CHUNK_BYTES`, as [`Self::decode_chunk`] does, so a caller
    /// can refuse it before reading or copying it.
    pub fn check_chunk_len(&self, len: usize) -> Result<(), VersionedTrieError> {
        if u64::try_from(len).is_ok_and(|n| n <= MAX_CHUNK_BYTES) {
            Ok(())
        } else {
            Err(VersionedTrieError::TooLarge {
                what: alloc::string::String::from("a snapshot chunk"),
                limit: MAX_CHUNK_BYTES,
            })
        }
    }

    /// A snapshot chunk from canonical CBOR, refused by size before it is decoded. Order is the reader's to check.
    pub fn decode_chunk(&self, bytes: &[u8]) -> Result<SnapshotChunk<K::Version, H>, VersionedTrieError> {
        self.check_chunk_len(bytes.len())?;
        let value = cbor::decode(bytes).map_err(malformed)?;
        Ok(match w::VersionedTrieSnapshotChunk::from_value(&value).map_err(malformed)? {
            w::VersionedTrieSnapshotChunk::VersionedTrieSnapshotHead(h) => {
                SnapshotChunk::Head(self.head_from_wire(&h.head)?)
            }
            w::VersionedTrieSnapshotChunk::VersionedTrieSnapshotState(s) => {
                SnapshotChunk::State(s.state.into_iter().map(|u| Ok((StateKey::parse(&u.k)?, u.v))).collect::<Result<
                    _,
                    VersionedTrieError,
                >>(
                )?)
            }
            w::VersionedTrieSnapshotChunk::VersionedTrieSnapshotHistory(h) => SnapshotChunk::History(
                h.history
                    .iter()
                    .map(|x| Ok((self.key.decode(&x.v)?, Digest::<H>::from_slice(&x.s).map_err(malformed)?)))
                    .collect::<Result<_, VersionedTrieError>>()?,
            ),
        })
    }

    /// A reader of a snapshot of `trusted`, within `budget`.
    pub fn snapshot_reader(&self, trusted: Head<K::Version, H>, budget: SnapshotBudget) -> SnapshotReader<'_, K, H> {
        SnapshotReader {
            vt: self,
            trusted,
            budget,
            items: 0,
            bytes: 0,
            stage: Stage::Head,
            last_key: None,
            last_version: None,
            entries: Vec::new(),
            history: Vec::new(),
        }
    }

    /// Reads a whole chunk sequence against a trusted head, taking each chunk only once the one before it is checked:
    /// every check of [`SnapshotReader`], then completeness and both roots.
    pub fn read_snapshot(
        &self,
        trusted: Head<K::Version, H>,
        budget: SnapshotBudget,
        chunks: impl IntoIterator<Item = SnapshotChunk<K::Version, H>>,
    ) -> Result<Replica<K, H>, SnapshotError>
    where
        K: Clone,
    {
        let mut reader = self.snapshot_reader(trusted, budget);
        for c in chunks {
            reader.feed(c)?;
        }
        reader.finish()
    }
}

impl<K: VersionKey, H: Hasher> SnapshotReader<'_, K, H> {
    /// Checks and takes the next chunk: its item count, the item total, its other rules, then the byte total.
    pub fn feed(&mut self, chunk: SnapshotChunk<K::Version, H>) -> Result<(), SnapshotError> {
        match (self.stage, chunk) {
            (Stage::Head, SnapshotChunk::Head(head)) => {
                if head == self.trusted {
                    self.stage = Stage::State;
                    Ok(())
                } else {
                    refuse("its head is not the trusted head")
                }
            }
            (Stage::Head, _) => refuse("it starts with its head"),
            (_, SnapshotChunk::Head(_)) => refuse("it has one head"),
            (Stage::State, SnapshotChunk::State(es)) => {
                sized(es.len(), "state")?;
                let items = charge(SnapshotResource::Items, self.items, len64(es.len()), self.budget.items)?;
                let max = usize::try_from(MAX_VALUE_BYTES).unwrap_or(usize::MAX);
                let mut amount = 0u64;
                for (k, v) in &es {
                    if *v == Value::Null {
                        return refuse(&alloc::format!("{} is null", k.preview().short()));
                    }
                    check_value(k, v)?;
                    // within MAX_VALUE_BYTES, which check_value has just shown
                    let len = cbor::encoded_len_within(v, max).map_or(u64::MAX, len64);
                    amount = amount.saturating_add(len64(k.as_bytes().len())).saturating_add(len);
                }
                let keys: Vec<Vec<u8>> = es.iter().map(|(k, _)| k.as_bytes().to_vec()).collect();
                increasing(self.last_key.as_ref(), &keys, "key", |k| {
                    alloc::string::ToString::to_string(&Preview::of(&dilf4s_core::hex::encode(k)).short())
                })?;
                let bytes = charge(SnapshotResource::Bytes, self.bytes, amount, self.budget.bytes)?;
                if let Some(k) = keys.last() {
                    self.last_key = Some(k.clone());
                }
                self.items = items;
                self.bytes = bytes;
                self.entries.extend(es);
                Ok(())
            }
            (Stage::Done, _) => refuse("nothing follows the head version"),
            (Stage::History, SnapshotChunk::State(_)) => refuse("state entries precede the history"),
            (_, SnapshotChunk::History(vs)) => {
                sized(vs.len(), "history")?;
                let items = charge(SnapshotResource::Items, self.items, len64(vs.len()), self.budget.items)?;
                let keys = vs.iter().map(|(u, _)| self.vt.vkey(u)).collect::<Result<Vec<_>, _>>()?;
                let hk = self.vt.vkey(&self.trusted.version)?;
                increasing(self.last_version.as_ref(), &keys, "version", super::version_hex)?;
                let mut amount = 0u64;
                for (k, (_, s)) in keys.iter().zip(&vs) {
                    if *k > hk {
                        return refuse(&alloc::format!("version {} is after the head", super::version_hex(k)));
                    }
                    if *k == hk && *s != self.trusted.state_root {
                        return refuse("the head version has another state root");
                    }
                    amount = amount.saturating_add(len64(k.len())).saturating_add(len64(s.as_bytes().len()));
                }
                let bytes = charge(SnapshotResource::Bytes, self.bytes, amount, self.budget.bytes)?;
                self.items = items;
                self.bytes = bytes;
                let last = keys.last().cloned();
                self.stage = if last.as_ref() == Some(&hk) { Stage::Done } else { Stage::History };
                if last.is_some() {
                    self.last_version = last;
                }
                self.history.extend(vs);
                Ok(())
            }
        }
    }

    /// The replica, once the history has reached the head version and the entries and versions rebuild the trusted
    /// state root and history root.
    pub fn finish(self) -> Result<Replica<K, H>, SnapshotError>
    where
        K: Clone,
    {
        if self.stage == Stage::Done {
            Ok(Replica::rebuild(self.vt.clone(), self.trusted, self.entries, &self.history)?)
        } else {
            refuse("it ends before the head version")
        }
    }
}
