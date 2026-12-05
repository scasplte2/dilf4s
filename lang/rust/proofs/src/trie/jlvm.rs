//! The JLVM's trie operations (docs/specs/jlvm.md §6): `trie_verify`, `trie_prefix_verify` and `trie_range_verify`.
//!
//! A proof of another trie (a root mismatch) or of other contents is `false`. Malformed input (a root of the wrong
//! length, an undecodable proof, a key invalid for the mode, a structurally invalid proof) is an error, and so is a
//! proof that does not reach the query (`TrieError::NotCovered`): it establishes neither answer.
//!
//! Cheap checks first (docs/specs/conformance.md, decoding order): each caller argument's own shape, in parameter
//! order, before the proof is decoded or anything is hashed. The root's width comes first (`Encoding`, naming the
//! root), then the key or the claimed entries (`InvalidKey`, `Encoding` for a null value), then the claimed values'
//! weight together (`TooLarge`, bounded by [`crate::MAX_PROOF_WEIGHT`]); then the proof's decoding, bounded by the same
//! weight (`Encoding`); then its structure and root. So the work is bounded whatever the arguments share
//! (docs/specs/conformance.md section 5).

use dilf4s_core::hash::{Digest, Hasher};
use dilf4s_core::value::Value;

use super::{
    KeyMode, Listing, Lookup, TrieDigestSubject, TrieEncodingReason, TrieError, TrieHashing, TrieProof, TrieQuery,
};

/// A caller's trusted root: a digest of `H`, or `Encoding` naming the root with the hash's expected and actual widths.
/// Every trie verifier parses it first, before any other argument and before the proof is decoded.
pub fn root_of<H: Hasher>(bytes: &[u8]) -> Result<Digest<H>, TrieError> {
    Digest::<H>::from_slice(bytes)
        .map_err(|error| TrieEncodingReason::InvalidDigest { subject: TrieDigestSubject::Root, error }.into())
}

/// The claims' weight, checked before any is hashed.
fn within(values: impl IntoIterator<Item = u64>) -> Result<(), TrieError> {
    if crate::claims_within(values) { Ok(()) } else { Err(TrieError::TooLarge { limit: crate::MAX_PROOF_WEIGHT }) }
}

/// Claimed entries checked: each value non-null, then its key valid for the mode; then the values together within
/// [`crate::MAX_PROOF_WEIGHT`]. None is hashed: [`listing_of`] commits them once the proof has verified.
fn check_claims(mode: KeyMode, entries: &[(&[u8], &Value)]) -> Result<(), TrieError> {
    // the entry's shape (a value) before its key, as Scala and TypeScript check them
    for (k, v) in entries {
        if **v == Value::Null {
            return Err(TrieEncodingReason::NullEntryValue.into());
        }
        mode.check_key(k)?;
    }
    within(entries.iter().map(|(_, v)| v.weight()))
}

/// Checked entries as a listing, each value committed by `commit(v)`: after the proof's weight and structure have passed
/// (cheap checks first).
fn listing_of<H: Hasher>(hashing: &TrieHashing<H>, entries: &[(&[u8], &Value)]) -> Listing<H> {
    entries.iter().map(|(k, v)| (k.to_vec(), hashing.value_of(v))).collect()
}

/// A listing's verdict, or `NotCovered` naming the query it was asked.
fn listing(matched: Option<bool>, query: TrieQuery) -> Result<bool, TrieError> {
    matched.ok_or(TrieError::NotCovered { query })
}

/// `trie_verify [mode, root, key, value, proof]`: `key` holds `value` (committed by `commit(v)`); a `Value::Null`
/// value claims absence.
pub fn trie_verify<H: Hasher>(
    hashing: &TrieHashing<H>,
    mode: KeyMode,
    root_bytes: &[u8],
    key: &[u8],
    value: &Value,
    proof: &Value,
) -> Result<bool, TrieError> {
    let r = root_of::<H>(root_bytes)?;
    let path = mode.path(key)?;
    within((*value != Value::Null).then(|| value.weight()))?;
    let p = TrieProof::<H>::from_value(proof)?;
    let Some(v) = p.verify(hashing, mode, &r)? else { return Ok(false) };
    match v.lookup_bits(&path) {
        Lookup::Present(h) => Ok(*value != Value::Null && hashing.value_of(value) == h),
        Lookup::Absent => Ok(*value == Value::Null),
        Lookup::NotCovered => Err(TrieError::NotCovered { query: TrieQuery::Key }),
    }
}

/// `trie_prefix_verify [mode, root, prefix, entries, proof]`: `entries` (in key order) are exactly the trie's entries
/// under `prefix`.
pub fn trie_prefix_verify<H: Hasher>(
    hashing: &TrieHashing<H>,
    mode: KeyMode,
    root_bytes: &[u8],
    prefix: &[u8],
    entries: &[(&[u8], &Value)],
    proof: &Value,
) -> Result<bool, TrieError> {
    let r = root_of::<H>(root_bytes)?;
    check_claims(mode, entries)?;
    let p = TrieProof::<H>::from_value(proof)?;
    let Some(v) = p.verify(hashing, mode, &r)? else { return Ok(false) };
    listing(v.lists_prefix(prefix, &listing_of(hashing, entries)), TrieQuery::Prefix)
}

/// `trie_range_verify [mode, root, from, until, entries, proof]`: `entries` (in key order) are exactly the trie's
/// entries in `[from, until)`; no `until` is unbounded.
pub fn trie_range_verify<H: Hasher>(
    hashing: &TrieHashing<H>,
    mode: KeyMode,
    root_bytes: &[u8],
    from: &[u8],
    until: Option<&[u8]>,
    entries: &[(&[u8], &Value)],
    proof: &Value,
) -> Result<bool, TrieError> {
    let r = root_of::<H>(root_bytes)?;
    check_claims(mode, entries)?;
    let p = TrieProof::<H>::from_value(proof)?;
    let Some(v) = p.verify(hashing, mode, &r)? else { return Ok(false) };
    listing(v.lists_range(from, until, &listing_of(hashing, entries)), TrieQuery::Range)
}
