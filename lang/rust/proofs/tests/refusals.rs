//! `shared/vectors/refusals_v1.json` (docs/specs/conformance.md): every case run as section 6 of the spec defines its
//! check, and its outcome compared with the vector's: "accepted", or the refusal's kind and normative fields. Every
//! refusal row's native refusal is also exactly the reference's, typed reasons included, by the row's name.

#![allow(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::std_instead_of_alloc,
    clippy::std_instead_of_core,
    clippy::too_many_lines,
    reason = "tests fail by panicking, and run with std"
)]
#![allow(
    clippy::result_large_err,
    reason = "helpers return the generated VersionedTrieError by value, as the verifiers do"
)]

#[path = "../../core/tests/common/mod.rs"]
mod common;

use std::collections::{BTreeMap, BTreeSet};

use common::{Step, build, bytes, load};
use dilf4s_core::Preview;
use dilf4s_core::codec::{BigInt, DecodeReason, Model, ValueKind};
use dilf4s_core::generated::codec_errors::{DecodeRefusal, IntegerBound, StateKeyError};
use dilf4s_core::generated::refusal_vectors::{
    BuiltStep, BuiltValue, MerkleRefusal, PoseidonRefusal, RefusalCase, RefusalCheck, RefusalMode, RefusalOutcome,
    RefusalVectors, TrieRefusal, VtCause, VtKeyCause, VtRefusal, VtTrieCause,
};
use dilf4s_core::generated::versioned_trie as w;
use dilf4s_core::generated::versioned_trie_vectors::{VersionedTrieVectors, VtVersionError};
use dilf4s_core::generated::{merkle_vectors::MerkleVectors, trie_vectors::TrieVectors};
use dilf4s_core::hash::{Digest, HashAlgorithm, HashError, Sha256};
use dilf4s_core::value::Value;
use dilf4s_proofs::MAX_PROOF_WEIGHT;
use dilf4s_proofs::merkle::{
    self, ConsistencyProof, InclusionProof, MerkleDigestSubject, MerkleEncodingReason, MerkleError, MerkleErrorKind,
    MerkleProofForm, MerkleProofReason, Tagged, TreeHead,
};
use dilf4s_proofs::poseidon::merkle::{
    PoseidonEncodingReason, PoseidonMerkleError, PoseidonMerkleErrorKind, PoseidonMerkleProof,
};
use dilf4s_proofs::trie::{
    self, KeyMode, Lookup, TrieDigestSubject, TrieEncodingReason, TrieError, TrieErrorKind, TrieHashing, TrieKeyMode,
    TrieKeyReason, TrieProof, TrieProofReason, TrieQuery,
};
use dilf4s_proofs::versioned::{
    MAX_CHUNK_BYTES, MAX_VALUE_BYTES, MAX_VALUE_DEPTH, Replica, StateKey, TrustedRoot, U64Key, VersionRefusal,
    VersionedTrie, VersionedTrieError, VersionedTrieErrorKind, VtDigestSubject, VtLimitSubject, VtMalformedReason,
    VtProofQuery, VtRootComponent, check_value,
};

type H = Sha256;
type Vt = VersionedTrie<U64Key, H>;

/// A case's native refusal: its family's typed error.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Refused {
    Merkle(MerkleError),
    Trie(TrieError),
    Poseidon(PoseidonMerkleError),
    Versioned(VersionedTrieError),
}

/// A decode cause with its path cleared: the decode path is pinned after `DecodeFailure`'s path is typed (lane L1).
fn clear_path(cause: &mut DecodeRefusal) {
    if let DecodeRefusal::Decode { path, .. } = cause {
        path.clear();
    }
}

impl Refused {
    /// The refusal as the vectors record it: its family and that family's kind, and its normative fields.
    fn outcome(&self) -> RefusalOutcome {
        match self {
            Self::Merkle(e) => {
                let limit = match e {
                    MerkleError::TooLarge { limit } => Some(*limit),
                    _ => None,
                };
                RefusalOutcome::MerkleRefusal(MerkleRefusal { merkle: e.kind(), limit })
            }
            Self::Trie(e) => {
                let limit = match e {
                    TrieError::TooLarge { limit } => Some(*limit),
                    _ => None,
                };
                RefusalOutcome::TrieRefusal(TrieRefusal { trie: e.kind(), limit })
            }
            Self::Poseidon(e) => {
                let depth = match e {
                    PoseidonMerkleError::Position { depth, .. } => Some(*depth),
                    _ => None,
                };
                RefusalOutcome::PoseidonRefusal(PoseidonRefusal { poseidon_merkle: e.kind(), depth })
            }
            Self::Versioned(e) => vt_outcome(e),
        }
    }

    /// The refusal with its decode cause's path cleared, so a row holding one compares the cause's reason, its depth
    /// and the outer kinds: the decode path is pinned after `DecodeFailure`'s path is typed (lane L1).
    fn pathless(mut self) -> Self {
        match &mut self {
            Self::Merkle(MerkleError::Encoding { reason: MerkleEncodingReason::Value { cause } })
            | Self::Trie(TrieError::Encoding { reason: TrieEncodingReason::Value { cause } })
            | Self::Poseidon(PoseidonMerkleError::Encoding { reason: PoseidonEncodingReason::Value { cause } })
            | Self::Versioned(
                VersionedTrieError::Malformed { reason: VtMalformedReason::Value { cause } }
                | VersionedTrieError::Trie { error: TrieError::Encoding { reason: TrieEncodingReason::Value { cause } } },
            ) => clear_path(cause),
            _ => {}
        }
        self
    }
}

fn vt_outcome(e: &VersionedTrieError) -> RefusalOutcome {
    let (limit, depth) = match e {
        VersionedTrieError::TooLarge { limit, .. } => (Some(*limit), None),
        VersionedTrieError::TooDeep { depth, limit, .. } => (Some(*limit), Some(*depth)),
        _ => (None, None),
    };
    let cause = match e {
        VersionedTrieError::Trie { error } => Some(VtCause::VtTrieCause(VtTrieCause { trie: error.kind() })),
        VersionedTrieError::Key { error } => {
            let segment = match error {
                StateKeyError::InvalidSegment { segment, .. } | StateKeyError::SegmentTooLong { segment, .. } => {
                    Some(*segment)
                }
                _ => None,
            };
            Some(VtCause::VtKeyCause(VtKeyCause { state_key: error.kind(), segment }))
        }
        _ => None,
    };
    let component = match e {
        VersionedTrieError::RootMismatch { component, .. } => Some(*component),
        _ => None,
    };
    RefusalOutcome::VtRefusal(VtRefusal { versioned_trie: e.kind(), cause, limit, depth, component })
}

fn mode_of(m: Option<&RefusalMode>) -> KeyMode {
    match m.expect("a mode") {
        RefusalMode::RefusalFixedMode(m) => KeyMode::fixed(m.fixed),
        RefusalMode::RefusalVariableMode(m) => KeyMode::variable(m.variable),
    }
    .unwrap()
}

fn built(b: &BuiltValue) -> Value {
    let steps: Vec<Step<'_>> = b
        .steps
        .iter()
        .flatten()
        .map(|s| match s {
            BuiltStep::BuiltWrap(w) => Step::Wrap { template: &w.template, times: w.times },
            BuiltStep::BuiltCopies(c) => Step::Copies(c.copies),
        })
        .collect();
    build(&b.leaf, &steps)
}

/// A caller's versioned-trie root, parsed before the proof is decoded: one of the wrong width is the family's
/// `Malformed`, naming the root.
fn vt_root(hex: Option<&String>) -> Result<Digest<H>, VersionedTrieError> {
    Digest::from_slice(&bytes(hex.expect("a root"))).map_err(|error| VersionedTrieError::Malformed {
        reason: VtMalformedReason::InvalidDigest { subject: VtDigestSubject::Root, error },
    })
}

/// A caller's Merkle digest, parsed before the proof is decoded: one of the wrong width is the family's `Encoding`,
/// naming it, as `merkle-verify`'s head is.
fn merkle_digest(hex: Option<&String>, subject: MerkleDigestSubject) -> Result<Digest<H>, MerkleError> {
    merkle::digest_of(&bytes(hex.expect("a digest")), subject)
}

/// `vt-commit`: the weight of the delta it would serve at version 1 (no parent; the head's version key and roots at
/// their widths), checked first, then each value as a commit checks it, as the store refuses before writing.
fn commit(c: &RefusalCase) -> Option<Refused> {
    let upserts: Vec<w::VersionedTrieUpsert> = c
        .batch
        .iter()
        .flatten()
        .map(|u| w::VersionedTrieUpsert { k: u.state_key.clone(), v: built(&u.value) })
        .collect();
    let check = |u: &w::VersionedTrieUpsert| check_value(&StateKey::parse(&u.k).unwrap(), &u.v).err();
    // what each value's depth and weight alone refuse, then the delta's weight, then each value's measured length
    let refused = upserts
        .iter()
        .filter(|u| u.v.depth() > MAX_VALUE_DEPTH || u.v.weight() > MAX_VALUE_BYTES)
        .find_map(check)
        .or_else(|| {
            let head = w::VersionedTrieHead { v: 1u64.to_be_bytes().to_vec(), s: vec![0; 32], h: vec![0; 32] };
            let delta = w::VersionedTrieDelta { parent: None, head, upserts: upserts.clone(), removes: vec![] }
                .to_value()
                .unwrap();
            (delta.weight() > MAX_PROOF_WEIGHT)
                .then_some(VersionedTrieError::TooLarge { subject: VtLimitSubject::Delta, limit: MAX_PROOF_WEIGHT })
        })
        .or_else(|| upserts.iter().find_map(check));
    refused.map(Refused::Versioned)
}

/// The case's native refusal, by its check (conformance.md section 6): the first refusal, or `None`.
fn run(vt: &Vt, c: &RefusalCase) -> Option<Refused> {
    let input = || built(c.input.as_ref().expect("an input"));
    let state_key = || StateKey::parse(c.state_key.as_deref().expect("a state key")).unwrap();
    let versioned = |r: Result<(), VersionedTrieError>| r.err().map(Refused::Versioned);
    match c.check {
        RefusalCheck::VtValue => versioned(check_value(&state_key(), &input())),
        RefusalCheck::VtChunk => {
            let chunk =
                c.chunk.as_deref().map_or_else(|| vec![0u8; usize::try_from(c.zeros.expect("zeros")).unwrap()], bytes);
            versioned(vt.decode_chunk(&chunk).map(drop))
        }
        RefusalCheck::VtDelta => versioned(vt.decode_delta(&input()).map(drop)),
        RefusalCheck::VtProof => versioned(vt.decode_proof(&input()).map(drop)),
        // cheap checks first: the caller's root is parsed before the proof is decoded, a wrong width `Malformed`
        RefusalCheck::VtState => versioned(vt_root(c.root.as_ref()).and_then(|root| {
            let p = vt.decode_proof(&input())?;
            vt.verify_state(&root, &p).and_then(|s| s.lookup(&state_key())).map(drop)
        })),
        RefusalCheck::VtHistorical => versioned(vt_root(c.root.as_ref()).and_then(|root| {
            let p = vt.decode_proof(&input())?;
            let at = c.at.expect("at");
            vt.verify_historical_key(&root, &p, &at).and_then(|s| s.lookup(&state_key())).map(drop)
        })),
        RefusalCheck::VtReplica => {
            let mut replica = Replica::empty(vt.clone());
            versioned(
                c.inputs
                    .iter()
                    .flatten()
                    .try_for_each(|d| vt.decode_delta(&built(d)).and_then(|d| replica.apply_delta(&d))),
            )
        }
        // cheap checks first: the caller's digests are parsed before the proof is decoded, a wrong width `Encoding`
        RefusalCheck::MerkleInclusion => {
            let tagged = Tagged::<H>::new();
            merkle_digest(c.root.as_ref(), MerkleDigestSubject::Root)
                .and_then(|root| Ok((root, merkle_digest(c.leaf_hash.as_ref(), MerkleDigestSubject::LeafHash)?)))
                .and_then(|(root, leaf_hash)| {
                    let p = InclusionProof::<H>::from_value(&input())?;
                    merkle::check_inclusion(&tagged, &root, &leaf_hash, &p)
                })
                .err()
                .map(Refused::Merkle)
        }
        RefusalCheck::MerkleConsistency => {
            let tagged = Tagged::<H>::new();
            merkle_digest(c.old_root.as_ref(), MerkleDigestSubject::OldRoot)
                .and_then(|old| Ok((old, merkle_digest(c.root.as_ref(), MerkleDigestSubject::NewRoot)?)))
                .and_then(|(old_root, root)| {
                    let p = ConsistencyProof::<H>::from_value(&input())?;
                    merkle::check_consistency(&tagged, &old_root, &root, &p)
                })
                .err()
                .map(Refused::Merkle)
        }
        RefusalCheck::TrieLookup => {
            let mode = mode_of(c.mode.as_ref());
            let key = bytes(c.key.as_ref().expect("a key"));
            let hashing = TrieHashing::<H>::new();
            let answer = trie::root_of::<H>(&bytes(c.root.as_ref().expect("a root"))).and_then(|root| {
                let p = TrieProof::<H>::from_value(&input())?;
                let verified = p.check(&hashing, mode, &root)?;
                mode.path(&key)?;
                match verified.lookup(&key) {
                    Lookup::NotCovered => Err(TrieError::NotCovered { query: TrieQuery::Key }),
                    Lookup::Present(_) | Lookup::Absent => Ok(()),
                }
            });
            answer.err().map(Refused::Trie)
        }
        RefusalCheck::PoseidonProof => PoseidonMerkleProof::from_value(&input()).err().map(Refused::Poseidon),
        RefusalCheck::VtCommit => commit(c),
        RefusalCheck::MerkleVerify => {
            // the trusted head is parsed by the caller, before the claim: a root of the wrong length is Encoding,
            // naming the root
            let leaf = built(c.claim.as_ref().expect("a leaf"));
            merkle_digest(c.root.as_ref(), MerkleDigestSubject::Root)
                .and_then(|root| {
                    let head = TreeHead::<H> { root, size: c.size.expect("a size") };
                    merkle::merkle_verify(&Tagged::<H>::new(), &head, &leaf, &input())
                })
                .err()
                .map(Refused::Merkle)
        }
        RefusalCheck::TrieVerify => {
            let claim = c.claim.as_ref().map_or(Value::Null, built);
            let key = bytes(c.key.as_ref().expect("a key"));
            let root = bytes(c.root.as_ref().expect("a root"));
            trie::trie_verify(&TrieHashing::<H>::new(), mode_of(c.mode.as_ref()), &root, &key, &claim, &input())
                .err()
                .map(Refused::Trie)
        }
        RefusalCheck::TriePrefixVerify => {
            let entries: Vec<(Vec<u8>, Value)> =
                c.entries.iter().flatten().map(|e| (bytes(&e.key), built(&e.value))).collect();
            let claimed: Vec<(&[u8], &Value)> = entries.iter().map(|(k, v)| (k.as_slice(), v)).collect();
            let prefix = bytes(c.prefix.as_ref().expect("a prefix"));
            let root = bytes(c.root.as_ref().expect("a root"));
            trie::trie_prefix_verify(
                &TrieHashing::<H>::new(),
                mode_of(c.mode.as_ref()),
                &root,
                &prefix,
                &claimed,
                &input(),
            )
            .err()
            .map(Refused::Trie)
        }
    }
}

/// A SHA-256 digest of `actual` bytes, where 32 are expected.
fn width(actual: u64) -> HashError {
    HashError::InvalidLength { algorithm: HashAlgorithm::Sha256, expected: 32, actual }
}

/// A decoder's refusal, at `depth` steps from the root (its path is pinned after `DecodeFailure`'s path is typed).
fn decode(reason: DecodeReason, depth: u64) -> DecodeRefusal {
    DecodeRefusal::Decode { reason, path: Vec::new(), depth }
}

/// The weight cap's refusal, before the input is decoded: at the root.
fn over_weight() -> DecodeRefusal {
    decode(DecodeReason::OverWeight { limit: MAX_PROOF_WEIGHT }, 0)
}

/// The reference's native refusal of every refusal row (`RefusalVectors.scala`: the `expected` and `versioned` results
/// it holds, and the store's, the value checks' and the snapshot reader's refusals it gives), projected to the wire
/// family, by the row's name. The roots a mismatch names are the corpus's own: a row's trusted root, and the root the
/// accepted row of the same proof holds.
fn expected_refusals(cases: &[RefusalCase]) -> BTreeMap<&'static str, Refused> {
    let root_of = |name: &str| cases.iter().find(|c| c.name == name).and_then(|c| c.root.clone()).expect(name);
    let max_version = (1u64 << 63) - 1;
    let version_2_63 = || {
        Refused::Versioned(VersionedTrieError::InvalidVersion {
            reason: VersionRefusal::EncodedRange { bits: 64, maximum: max_version },
        })
    };
    let vt_malformed = |reason| Refused::Versioned(VersionedTrieError::Malformed { reason });
    let vt_value = |cause| vt_malformed(VtMalformedReason::Value { cause });
    let value_of_a1 = || VtLimitSubject::StateValue { key: Preview::of("a/1") };
    let value_too_large =
        || Refused::Versioned(VersionedTrieError::TooLarge { subject: value_of_a1(), limit: MAX_VALUE_BYTES });
    let trailing = || {
        Refused::Versioned(VersionedTrieError::Trie {
            error: TrieError::Encoding { reason: TrieEncodingReason::TrailingRecords },
        })
    };
    let merkle = |e| Refused::Merkle(e);
    let merkle_digest = |subject, actual| {
        merkle(MerkleError::Encoding { reason: MerkleEncodingReason::InvalidDigest { subject, error: width(actual) } })
    };
    let merkle_over = || merkle(MerkleError::Encoding { reason: MerkleEncodingReason::Value { cause: over_weight() } });
    let path_short = || merkle(MerkleProofReason::PathTooShort { proof: MerkleProofForm::Inclusion }.into());
    let trie = |e| Refused::Trie(e);
    let trie_root = |actual| {
        trie(TrieError::Encoding {
            reason: TrieEncodingReason::InvalidDigest { subject: TrieDigestSubject::Root, error: width(actual) },
        })
    };
    let trie_too_large = || trie(TrieError::TooLarge { limit: MAX_PROOF_WEIGHT });
    let two_byte_key = || trie(TrieError::InvalidKey { reason: TrieKeyReason::FixedLength { bytes: 1, actual: 2 } });
    let not_an_array =
        || decode(DecodeReason::ExpectedType { expected: vec![ValueKind::Array], actual: ValueKind::Int }, 1);
    BTreeMap::from([
        ("value: 2^20 + 1 bytes, measured to the limit (weight 327,681)", value_too_large()),
        ("value: weight 2^21 - 1, refused by weight alone", value_too_large()),
        ("value: a saturated weight (70 doublings)", value_too_large()),
        (
            "value: 254 levels deep",
            Refused::Versioned(VersionedTrieError::TooDeep { subject: value_of_a1(), depth: 254, limit: 253 }),
        ),
        // the size passes, and the first zero byte is a whole item: the rest trails it
        (
            "chunk: 2^22 zero bytes pass the size check and do not decode",
            vt_value(DecodeRefusal::Canonical {
                cause: dilf4s_core::codec::CanonicalError::TrailingBytes { offset: 1 },
            }),
        ),
        (
            "chunk: 2^22 + 1 zero bytes, refused by size",
            Refused::Versioned(VersionedTrieError::TooLarge {
                subject: VtLimitSubject::SnapshotChunk,
                limit: MAX_CHUNK_BYTES,
            }),
        ),
        ("delta: weight 2^24 + 1, refused before decoding", vt_value(over_weight())),
        ("delta: a saturated weight, refused before decoding", vt_value(over_weight())),
        (
            "delta: a key the schema pattern accepts but the grammar refuses (a 65-byte segment)",
            Refused::Versioned(VersionedTrieError::Key {
                error: StateKeyError::SegmentTooLong { key: Preview::of(&"x".repeat(65)), segment: 0, limit: 64 },
            }),
        ),
        ("proof precedence: head version 2^63, and a trailing top record: the head first", version_2_63()),
        ("proof precedence: a trailing top record, and an at version 2^63: the top first", trailing()),
        ("proof precedence: an at version 2^63, and a trailing history record: at first", version_2_63()),
        ("proof precedence: head version 2^63, and a 31-byte state root in the head: v first", version_2_63()),
        (
            "delta precedence: a 31-byte parent root, and head version 2^63: the parent first",
            vt_malformed(VtMalformedReason::InvalidDigest { subject: VtDigestSubject::Encoded, error: width(31) }),
        ),
        (
            "delta precedence: head version 2^63, and an upserted key the grammar refuses: the head first",
            version_2_63(),
        ),
        // the shape against the meaning: the schema's refusal at the field, its path pinned after DecodeFailure's path
        // is typed
        (
            "proof precedence: head version 2^63, and a top that is not an array: the shape first",
            vt_value(not_an_array()),
        ),
        (
            "delta precedence: head version 2^63, and upserts that are not an array: the shape first",
            vt_value(not_an_array()),
        ),
        (
            "chunk precedence: a history version 2^63 with a state root that is not bytes: the shape first",
            vt_value(decode(
                DecodeReason::ExpectedType { expected: vec![ValueKind::Bytes], actual: ValueKind::Int },
                3,
            )),
        ),
        ("chunk precedence: a history version 2^63 with a 31-byte state root: v first", version_2_63()),
        ("proof: a top trie with a trailing record", trailing()),
        ("proof: an at version no version key decodes (2^63)", version_2_63()),
        ("proof: a saturated weight, refused before decoding", vt_value(over_weight())),
        (
            "state: against another root",
            Refused::Versioned(VersionedTrieError::RootMismatch {
                component: VtRootComponent::Root,
                expected: Some(TrustedRoot::Digest { hex: root_of("state: against another root") }),
                computed: Some(root_of("state: a/1 at the head")),
            }),
        ),
        (
            "state: precedence: an at version 2^63, against a 31-byte root: the root first",
            vt_malformed(VtMalformedReason::InvalidDigest { subject: VtDigestSubject::Root, error: width(31) }),
        ),
        (
            "state: a/2, behind a stub of a proof of a/1",
            Refused::Versioned(VersionedTrieError::NotCovered { query: VtProofQuery::Key { key: Preview::of("a/2") } }),
        ),
        (
            "historical: version 3 was never committed",
            Refused::Versioned(VersionedTrieError::UnknownVersion { version: "0000000000000003".into() }),
        ),
        (
            "replica: the first delta, then version 1 again",
            Refused::Versioned(VersionedTrieError::VersionNotIncreasing {
                head: "0000000000000001".into(),
                next: "0000000000000001".into(),
            }),
        ),
        (
            "merkle inclusion: against another root",
            merkle(MerkleError::RootMismatch {
                expected: root_of("merkle inclusion: against another root"),
                computed: root_of("merkle inclusion: leaf 0 of 3"),
            }),
        ),
        ("merkle inclusion: a path one digest short", path_short()),
        ("merkle inclusion: precedence: a path one digest short, against another root: the path first", path_short()),
        (
            "merkle inclusion: precedence: an index not below the size, and a 31-byte path digest: the path first",
            merkle_digest(MerkleDigestSubject::Path { index: 0 }, 31),
        ),
        (
            "merkle inclusion: precedence: a path one digest short, against a 31-byte root: the root first",
            merkle_digest(MerkleDigestSubject::Root, 31),
        ),
        (
            "merkle inclusion: precedence: an index not below the size, and a 31-byte leaf hash: the leaf hash first",
            merkle_digest(MerkleDigestSubject::LeafHash, 31),
        ),
        (
            "merkle inclusion: precedence: a proof over the weight cap, against a 33-byte root: the root first",
            merkle_digest(MerkleDigestSubject::Root, 33),
        ),
        ("merkle inclusion: a path of 508400 digests, over the weight cap", merkle_over()),
        ("merkle consistency: a saturated weight", merkle_over()),
        (
            "merkle consistency: precedence: a 31-byte old root, and sizes 3 to 1: the old root first",
            merkle_digest(MerkleDigestSubject::OldRoot, 31),
        ),
        (
            "merkle consistency: precedence: a 31-byte old root, and a 33-byte new root: the old root first",
            merkle_digest(MerkleDigestSubject::OldRoot, 31),
        ),
        (
            "merkle consistency: precedence: a 33-byte new root, and a saturated weight: the root first",
            merkle_digest(MerkleDigestSubject::NewRoot, 33),
        ),
        (
            "trie: against another root",
            trie(TrieError::RootMismatch {
                expected: root_of("trie: against another root"),
                computed: root_of("trie: key 0x01"),
            }),
        ),
        ("trie: key 0x02, behind a stub", trie(TrieError::NotCovered { query: TrieQuery::Key })),
        ("trie: a two-byte key in a fixed(1) trie", two_byte_key()),
        (
            "trie: a saturated weight",
            trie(TrieError::Encoding { reason: TrieEncodingReason::Value { cause: over_weight() } }),
        ),
        (
            "trie: precedence: a proof invalid for the mode, against another root: the structure first",
            trie(TrieError::InvalidProof {
                reason: TrieProofReason::LeafEnd { bit: 8, mode: TrieKeyMode::Fixed { bytes: 2 } },
            }),
        ),
        ("trie: precedence: a proof invalid for the mode, against a 31-byte root: the root first", trie_root(31)),
        ("trie: precedence: a saturated weight, against a 33-byte root: the root first", trie_root(33)),
        (
            "poseidon: position 4 of depth 2",
            Refused::Poseidon(PoseidonMerkleError::Position { position_bits: 3, depth: 2 }),
        ),
        // a sibling of r is outside the schema's field element, at siblings[1]: its path is pinned after
        // DecodeFailure's path is typed
        (
            "poseidon: precedence: a sibling not below r, and position 4 of depth 2: the siblings first",
            Refused::Poseidon(PoseidonMerkleError::Encoding {
                reason: PoseidonEncodingReason::Value {
                    cause: decode(
                        DecodeReason::IntegerRange {
                            bits: 254,
                            lower: Some(IntegerBound::Exact { value: BigInt::from(0) }),
                            upper: Some(IntegerBound::Wide { negative: false, bits: 254 }),
                        },
                        2,
                    ),
                },
            }),
        ),
        (
            "poseidon: a saturated weight",
            Refused::Poseidon(PoseidonMerkleError::Encoding {
                reason: PoseidonEncodingReason::Value { cause: over_weight() },
            }),
        ),
        (
            "trie prefix verify: an entry with an empty key and a null value: the null is refused first",
            trie(TrieError::Encoding { reason: TrieEncodingReason::NullEntryValue }),
        ),
        (
            "merkle verify: a leaf of weight 2^24 + 1, refused before it is hashed",
            merkle(MerkleError::TooLarge { limit: MAX_PROOF_WEIGHT }),
        ),
        ("merkle verify: a leaf of saturated weight", merkle(MerkleError::TooLarge { limit: MAX_PROOF_WEIGHT })),
        (
            "merkle verify: a leaf over the cap with a 31-byte root: the head is checked first",
            merkle_digest(MerkleDigestSubject::Root, 31),
        ),
        (
            "merkle verify: a leaf over the cap with a 33-byte root: the head is checked first",
            merkle_digest(MerkleDigestSubject::Root, 33),
        ),
        ("trie verify: a value of weight 2^24 + 1, refused before it is hashed", trie_too_large()),
        ("trie verify: precedence: a claim over the cap with a 31-byte root: the root first", trie_root(31)),
        ("trie verify: a 31-byte root, with no claim to refuse first", trie_root(31)),
        ("trie verify: precedence: a claim over the cap with a 33-byte root: the root first", trie_root(33)),
        ("trie verify: a 33-byte root, with no claim to refuse first", trie_root(33)),
        (
            "trie verify: precedence: a two-byte key in a fixed(1) trie, with a 31-byte root: the root first",
            trie_root(31),
        ),
        (
            "trie verify: precedence: a two-byte key in a fixed(1) trie, and a claim over the cap: the key first",
            two_byte_key(),
        ),
        ("trie verify: precedence: a saturated weight, against a 31-byte root: the root first", trie_root(31)),
        ("trie prefix verify: values of 2^23 and 2^23 + 1, each under the cap, together over it", trie_too_large()),
        (
            "trie prefix verify: precedence: values together over the cap, against a 31-byte root: the root first",
            trie_root(31),
        ),
        (
            "trie prefix verify: precedence: an entry with a null value, against a 33-byte root: the root first",
            trie_root(33),
        ),
        (
            "commit: a batch whose delta would weigh 2^24 + 1, refused before anything is written",
            Refused::Versioned(VersionedTrieError::TooLarge {
                subject: VtLimitSubject::Delta,
                limit: MAX_PROOF_WEIGHT,
            }),
        ),
    ])
}

#[test]
fn every_refusal_case_gives_its_kind_and_normative_fields() {
    let v: RefusalVectors = load("refusals_v1.json");
    let vt = Vt::new(U64Key::new(8).unwrap()).unwrap();
    assert_eq!(v.cases.len(), 80, "refusal cases");
    let expected = expected_refusals(&v.cases);
    let refusals: BTreeSet<&str> =
        v.cases.iter().filter(|c| c.outcome != RefusalOutcome::Accepted).map(|c| c.name.as_str()).collect();
    assert_eq!(refusals, expected.keys().copied().collect(), "every refusal row has its native refusal, and no other");
    assert_eq!(
        v.cases.iter().filter(|c| c.outcome != RefusalOutcome::Accepted).count(),
        expected.len(),
        "no refusal row repeats a name"
    );
    for c in &v.cases {
        let start = std::time::Instant::now();
        let refused = run(&vt, c);
        assert!(start.elapsed().as_secs() < 20, "{}: took {:?}", c.name, start.elapsed());
        let outcome = refused.as_ref().map_or(RefusalOutcome::Accepted, Refused::outcome);
        assert_eq!(outcome, c.outcome, "{}: the row's kind and normative fields", c.name);
        assert_eq!(refused.map(Refused::pathless), expected.get(c.name.as_str()).cloned(), "{}", c.name);
    }
}

/// The kinds no input reaches through this SDK's verifiers (conformance.md section 6), each with its reason.
const EXEMPT_VT: [VersionedTrieErrorKind; 5] = [
    VersionedTrieErrorKind::Empty,
    VersionedTrieErrorKind::VersionConflict,
    VersionedTrieErrorKind::CommitRewrite,
    VersionedTrieErrorKind::NotRetained,
    VersionedTrieErrorKind::Store,
];
const EXEMPT_TRIE: [TrieErrorKind; 2] = [TrieErrorKind::MissingNode, TrieErrorKind::InvalidNode];
/// `DepthMismatch` is a verifier's, which `poseidon-proof` (a decoding) never reaches: `jlvm_v1.json`'s `pmt_verify`
/// rows pin it.
const EXEMPT_POSEIDON: [PoseidonMerkleErrorKind; 3] =
    [PoseidonMerkleErrorKind::Depth, PoseidonMerkleErrorKind::OccupiedPosition, PoseidonMerkleErrorKind::DepthMismatch];

/// The gate of conformance.md section 6, total over each family's generated kinds (`ALL`): every kind has a row in
/// `refusals_v1.json`, the malformed sections of `merkle_v1.json` and `trie_v1.json`, or `versioned_trie_v1.json`'s
/// version errors, or is exempt; no exempt kind has one; and every row is of its check's family.
#[test]
fn every_kind_of_the_proof_families_has_a_row_or_is_exempt() {
    let v: RefusalVectors = load("refusals_v1.json");
    let m: MerkleVectors = load("merkle_v1.json");
    let t: TrieVectors = load("trie_v1.json");
    let vtv: VersionedTrieVectors = load("versioned_trie_v1.json");
    let (mut vts, mut merkles, mut tries, mut poseidons) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
    for c in &v.cases {
        let check = c.check.to_string();
        match &c.outcome {
            RefusalOutcome::VtRefusal(r) => {
                assert!(check.starts_with("vt-"), "{}: a {check} row is a versioned-trie refusal", c.name);
                vts.push(r.versioned_trie);
                if let Some(VtCause::VtTrieCause(cause)) = &r.cause {
                    tries.push(cause.trie);
                }
            }
            RefusalOutcome::MerkleRefusal(r) => {
                assert!(check.starts_with("merkle-"), "{}: a {check} row is a Merkle refusal", c.name);
                merkles.push(r.merkle);
            }
            RefusalOutcome::TrieRefusal(r) => {
                assert!(check.starts_with("trie-"), "{}: a {check} row is a trie refusal", c.name);
                tries.push(r.trie);
            }
            RefusalOutcome::PoseidonRefusal(r) => {
                assert!(check.starts_with("poseidon-"), "{}: a {check} row is a Poseidon refusal", c.name);
                poseidons.push(r.poseidon_merkle);
            }
            RefusalOutcome::Accepted => {}
        }
    }
    merkles.extend(m.malformed.iter().map(|r| r.error));
    tries.extend(t.malformed.iter().map(|r| r.error));
    vts.extend(vtv.version_errors.iter().map(|r| match &r.outcome {
        VtVersionError::VtVersionNotIncreasing(_) => VersionedTrieErrorKind::VersionNotIncreasing,
        VtVersionError::VtUnknownVersion(_) => VersionedTrieErrorKind::UnknownVersion,
        VtVersionError::VtInvalidVersion(_) => VersionedTrieErrorKind::InvalidVersion,
    }));
    for k in VersionedTrieErrorKind::ALL {
        assert_ne!(vts.contains(&k), EXEMPT_VT.contains(&k), "versioned trie {k}: a row exactly when not exempt");
    }
    for k in MerkleErrorKind::ALL {
        assert!(merkles.contains(&k), "Merkle {k} has no row");
    }
    for k in TrieErrorKind::ALL {
        assert_ne!(tries.contains(&k), EXEMPT_TRIE.contains(&k), "trie {k}: a row exactly when not exempt");
    }
    for k in PoseidonMerkleErrorKind::ALL {
        assert_ne!(poseidons.contains(&k), EXEMPT_POSEIDON.contains(&k), "Poseidon {k}: a row exactly when not exempt");
    }
}
