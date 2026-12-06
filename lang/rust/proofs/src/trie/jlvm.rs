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
    VerifiedProof,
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

/// One claimed entry's own check, by its key's length: its value non-null (`Encoding` `NullEntryValue`), then the key's
/// length against the mode (`InvalidKey`). A binding runs it on each measured key, in order, before it copies the key.
pub fn check_claim(mode: KeyMode, key_len: usize, value: &Value) -> Result<(), TrieError> {
    // the entry's shape (a value) before its key, as Scala and TypeScript check them
    if *value == Value::Null {
        return Err(TrieEncodingReason::NullEntryValue.into());
    }
    mode.check_len(key_len)
}

/// Claimed entries checked: each by [`check_claim`]; then the values together within [`crate::MAX_PROOF_WEIGHT`].
/// None is hashed: [`listing_of`] commits them once the proof has verified.
fn check_claims(mode: KeyMode, entries: &[(&[u8], &Value)]) -> Result<(), TrieError> {
    for (k, v) in entries {
        check_claim(mode, k.len(), v)?;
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

/// A listing's claims checked against its decoded proof, before the proof's structure and root are checked and before
/// the query is read: the steps [`trie_prefix_verify`] and [`trie_range_verify`] take first, in their order (the root's
/// width, each claim, the claims' weight, then the proof's decoding). A binding reads (copies) the prefix or bounds
/// only once [`ListingClaims::verified`] has verified the proof.
pub struct ListingClaims<'e, H: Hasher> {
    root: Digest<H>,
    proof: TrieProof<H>,
    entries: &'e [(&'e [u8], &'e Value)],
}

impl<'e, H: Hasher> ListingClaims<'e, H> {
    /// The root's width, the claims ([`check_claim`], then their weight together), then the proof's decoding.
    pub fn check(
        mode: KeyMode,
        root_bytes: &[u8],
        entries: &'e [(&'e [u8], &'e Value)],
        proof: &Value,
    ) -> Result<Self, TrieError> {
        let root = root_of::<H>(root_bytes)?;
        check_claims(mode, entries)?;
        let proof = TrieProof::<H>::from_value(proof)?;
        Ok(Self { root, proof, entries })
    }

    /// The proof's structure and root checked, then the claims committed by `commit(v)`: `None` for a proof of another
    /// trie (`false`, whatever the query).
    pub fn verified(
        &self,
        hashing: &TrieHashing<H>,
        mode: KeyMode,
    ) -> Result<Option<VerifiedListing<'_, H>>, TrieError> {
        Ok(self
            .proof
            .verify(hashing, mode, &self.root)?
            .map(|proof| VerifiedListing { proof, claimed: listing_of(hashing, self.entries) }))
    }
}

/// Checked claims against a verified proof: whether they are exactly its entries under a prefix or in a range.
pub struct VerifiedListing<'a, H: Hasher> {
    proof: VerifiedProof<'a, H>,
    claimed: Listing<H>,
}

impl<H: Hasher> VerifiedListing<'_, H> {
    /// Whether the claims, in key order, are exactly the entries under `prefix`; `NotCovered` if a stub lies inside it.
    pub fn prefix(&self, prefix: &[u8]) -> Result<bool, TrieError> {
        listing(self.proof.lists_prefix(prefix, &self.claimed), TrieQuery::Prefix)
    }

    /// Whether the claims, in key order, are exactly the entries in `[from, until)`; `NotCovered` if a stub lies inside.
    pub fn range(&self, from: &[u8], until: Option<&[u8]>) -> Result<bool, TrieError> {
        listing(self.proof.lists_range(from, until, &self.claimed), TrieQuery::Range)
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
    let claims = ListingClaims::<H>::check(mode, root_bytes, entries, proof)?;
    claims.verified(hashing, mode)?.map_or(Ok(false), |v| v.prefix(prefix))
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
    let claims = ListingClaims::<H>::check(mode, root_bytes, entries, proof)?;
    claims.verified(hashing, mode)?.map_or(Ok(false), |v| v.range(from, until))
}
