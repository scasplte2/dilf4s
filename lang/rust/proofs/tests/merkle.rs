//! `shared/vectors/merkle_v1.json` under both profiles, and malformed and invalid proofs.

#![allow(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::arithmetic_side_effects,
    clippy::std_instead_of_alloc,
    clippy::std_instead_of_core,
    clippy::as_conversions,
    clippy::cast_possible_truncation,
    clippy::many_single_char_names,
    reason = "tests fail by panicking, and run with std"
)]

#[path = "../../core/tests/common/mod.rs"]
mod common;

use std::collections::{BTreeMap, BTreeSet};

use common::{bytes, load};
use dilf4s_core::Preview;
use dilf4s_core::cbor;
use dilf4s_core::codec::{BigInt, DecodeReason, ValueKind};
use dilf4s_core::commitment::value_commitment;
use dilf4s_core::generated::codec_errors::{DecodeRefusal, IntegerBound};
use dilf4s_core::generated::merkle_vectors::{MerkleProofKind, MerkleVectors};
use dilf4s_core::hash::{Digest, DomainTag, HashAlgorithm, HashError, Sha256, TaggedHash};
use dilf4s_core::value::Value;
use dilf4s_proofs::merkle::{
    self, ConsistencyProof, InclusionProof, MerkleDigestSubject, MerkleEncodingReason, MerkleError, MerkleHashing,
    MerkleHead, MerkleProofForm, MerkleProofReason, Rfc6962, Tagged, TreeHead, merkle_consistency_verify,
    merkle_verify, verify_consistency, verify_inclusion,
};

type H = Sha256;

fn d(hex: &str) -> Digest<H> {
    Digest::from_slice(&bytes(hex)).unwrap()
}

fn value(text: &str) -> Value {
    cbor::decode(&bytes(text)).unwrap()
}

/// `Encoding`, of the reason.
fn encoding(reason: MerkleEncodingReason) -> MerkleError {
    MerkleError::Encoding { reason }
}

/// A digest of `actual` bytes for `subject`, where SHA-256's 32 are expected.
fn digest_width(subject: MerkleDigestSubject, actual: u64) -> MerkleError {
    let error = HashError::InvalidLength { algorithm: HashAlgorithm::Sha256, expected: 32, actual };
    encoding(MerkleEncodingReason::InvalidDigest { subject, error })
}

/// A proof that does not decode, by the decoder's reason, at `depth` steps from the root.
fn undecodable(reason: DecodeReason, depth: u64) -> MerkleError {
    encoding(MerkleEncodingReason::Value { cause: DecodeRefusal::Decode { reason, path: Vec::new(), depth } })
}

/// The error with its decode cause's path cleared, so the reason and the outer kinds are compared: the decode path is
/// pinned after `DecodeFailure`'s path is typed (lane L1).
fn pathless(mut e: MerkleError) -> MerkleError {
    if let MerkleError::Encoding { reason: MerkleEncodingReason::Value { cause: DecodeRefusal::Decode { path, .. } } } =
        &mut e
    {
        path.clear();
    }
    e
}

/// A head's size past the tree-index range, `2^63` or more: 64 bits.
fn head_size(head: MerkleHead) -> MerkleError {
    encoding(MerkleEncodingReason::HeadSize { head, negative: false, bits: 64 })
}

/// The tagged profile's leaf hash of raw bytes, as the vectors' opaque leaves use it (`MerkleHashing.leaf`). The
/// library has no such API; core's tagged hash computes it here.
fn raw_tagged_leaf(data: &[u8]) -> Digest<H> {
    TaggedHash::<H>::new(DomainTag::new(merkle::LEAF_TAG).unwrap()).hash(data)
}

/// RFC 9162 §2.1.3.1 audit path, from levels of node hashes.
fn audit_path<M: MerkleHashing<H>>(profile: &M, leaves: &[Digest<H>], index: usize) -> Vec<Digest<H>> {
    let mut levels = vec![leaves.to_vec()];
    while levels.last().unwrap().len() > 1 {
        let next = levels
            .last()
            .unwrap()
            .chunks(2)
            .map(|p| if p.len() == 2 { profile.node_hash(&p[0], &p[1]) } else { p[0].clone() })
            .collect();
        levels.push(next);
    }
    let mut path = Vec::new();
    let mut i = index;
    for level in &levels[..levels.len() - 1] {
        if i % 2 == 1 {
            path.push(level[i - 1].clone());
        } else if i + 1 < level.len() {
            path.push(level[i + 1].clone());
        }
        i /= 2;
    }
    path
}

#[test]
fn tags_are_domain_tags_and_match_core() {
    for tag in [merkle::LEAF_TAG, merkle::NODE_TAG, merkle::EMPTY_TAG] {
        DomainTag::new(tag).unwrap();
    }
    let t = Tagged::<H>::new();
    let empty = TaggedHash::<H>::new(DomainTag::new(merkle::EMPTY_TAG).unwrap()).hash(&[]);
    assert_eq!(t.empty_hash(), empty);
    let (a, b) = (d(&"11".repeat(32)), d(&"22".repeat(32)));
    let node =
        TaggedHash::<H>::new(DomainTag::new(merkle::NODE_TAG).unwrap()).hash(&[a.as_bytes(), b.as_bytes()].concat());
    assert_eq!(t.node_hash(&a, &b), node);
}

#[test]
fn vectors_under_both_profiles() {
    let v: MerkleVectors = load("merkle_v1.json");
    let tagged = Tagged::<H>::new();
    let rfc = Rfc6962::<H>::new();
    let leaves: Vec<Vec<u8>> = v.leaves.iter().map(|l| bytes(l)).collect();
    let leaf_hashes: Vec<Digest<H>> = v.leaf_hashes.iter().map(|h| d(h)).collect();
    let rfc_hashes: Vec<Digest<H>> = leaves.iter().map(|l| rfc.leaf_hash(l)).collect();
    for (l, h) in leaves.iter().zip(&leaf_hashes) {
        assert_eq!(&raw_tagged_leaf(l), h, "leaf hash of {}", dilf4s_core::hex::encode(l));
    }
    let (mut inclusions, mut consistencies) = (0, 0);
    for t in &v.trees {
        let n = t.size as usize;
        assert_eq!(merkle::root(&tagged, &leaf_hashes[..n]), d(&t.root), "tagged root of size {n}");
        assert_eq!(merkle::root(&rfc, &rfc_hashes[..n]), d(&t.rfc6962_root), "rfc6962 root of size {n}");
        let tagged_head = TreeHead { root: d(&t.root), size: t.size };
        let rfc_head = TreeHead { root: d(&t.rfc6962_root), size: t.size };
        assert_eq!(t.inclusion.len(), n);
        assert_eq!(t.rfc6962_inclusion.len(), n);
        for i in 0..n {
            let p = InclusionProof::<H>::from_value(&value(&t.inclusion[i])).unwrap();
            assert_eq!((p.index(), p.size()), (i as u64, t.size));
            assert!(verify_inclusion(&tagged, &tagged_head.root, &leaf_hashes[i], &p).unwrap(), "tagged {i} of {n}");
            assert_eq!(p.to_value().unwrap(), value(&t.inclusion[i]), "re-encoding");
            let rp = value(&t.rfc6962_inclusion[i]);
            assert!(merkle_verify(&rfc, &rfc_head, leaves[i].as_slice(), &rp).unwrap(), "rfc6962 {i} of {n}");
            // another leaf, and the other profile's head, are false
            let other = (i + 1) % n;
            if leaves[other] != leaves[i] {
                assert!(!merkle_verify(&rfc, &rfc_head, leaves[other].as_slice(), &rp).unwrap());
            }
            assert!(!verify_inclusion(&tagged, &rfc_head.root, &leaf_hashes[i], &p).unwrap());
            inclusions += 2;
        }
        assert_eq!(t.consistency.len(), n + 1);
        assert_eq!(t.rfc6962_consistency.len(), n + 1);
        for m in 0..=n {
            let old = &v.trees[m];
            let p = ConsistencyProof::<H>::from_value(&value(&t.consistency[m])).unwrap();
            assert!(verify_consistency(&tagged, &d(&old.root), &d(&t.root), &p).unwrap(), "tagged {m} -> {n}");
            let old_head = TreeHead { root: d(&old.rfc6962_root), size: old.size };
            let rp = value(&t.rfc6962_consistency[m]);
            assert!(merkle_consistency_verify(&rfc, &old_head, &rfc_head, &rp).unwrap(), "rfc6962 {m} -> {n}");
            if m > 0 && m < n {
                // the wrong old root is false
                assert!(!verify_consistency(&tagged, &d(&t.root), &d(&t.root), &p).unwrap());
            }
            consistencies += 2;
        }
    }
    eprintln!("merkle: {} trees, {inclusions} inclusion and {consistencies} consistency checks", v.trees.len());
}

#[test]
fn value_commitments() {
    let v: MerkleVectors = load("merkle_v1.json");
    let tagged = Tagged::<H>::new();
    for c in &v.value_commitments {
        let x = value(&c.cbor);
        assert_eq!(dilf4s_core::hex::encode(&value_commitment(&x)), c.commitment);
        assert_eq!(tagged.leaf_hash(&x), d(&c.leaf_hash));
    }
    eprintln!("merkle: {} value commitments", v.value_commitments.len());
}

#[test]
fn value_leaves_through_the_jlvm_helper() {
    let tagged = Tagged::<H>::new();
    let values: Vec<Value> =
        vec![Value::bytes(vec![0x61, 0x61]), Value::text("a"), Value::int(7), Value::Null, Value::bytes(vec![])];
    let hashes: Vec<Digest<H>> = values.iter().map(|x| tagged.leaf_hash(x)).collect();
    let head = TreeHead { root: merkle::root(&tagged, &hashes), size: values.len() as u64 };
    for (i, x) in values.iter().enumerate() {
        let p = InclusionProof::new(i as u64, head.size, audit_path(&tagged, &hashes, i)).unwrap().to_value().unwrap();
        assert!(merkle_verify(&tagged, &head, x, &p).unwrap());
        // the bytes 0x6161 never verify the text "a", whose CBOR is 0x6161
        if i == 0 {
            assert!(!merkle_verify(&tagged, &head, &Value::text("a"), &p).unwrap());
        }
        // a head of another size is false, even with the right root
        let wrong = TreeHead { root: head.root.clone(), size: head.size + 1 };
        assert!(!merkle_verify(&tagged, &wrong, x, &p).unwrap());
    }
}

fn first_tree_with_size(v: &MerkleVectors, n: u64) -> &dilf4s_core::generated::merkle_vectors::MerkleVectorTree {
    v.trees.iter().find(|t| t.size == n).unwrap()
}

#[test]
fn tampered_and_malformed_proofs() {
    let v: MerkleVectors = load("merkle_v1.json");
    let tagged = Tagged::<H>::new();
    let t = first_tree_with_size(&v, 7);
    let leaf = d(&v.leaf_hashes[3]);
    let good = InclusionProof::<H>::from_value(&value(&t.inclusion[3])).unwrap();
    let root = d(&t.root);

    // a flipped path byte, a dropped element and an extra element are well formed but false
    let mut path = good.path().to_vec();
    let mut b = path[0].as_bytes().to_vec();
    b[0] ^= 1;
    path[0] = Digest::from_slice(&b).unwrap();
    let flipped = InclusionProof::new(3, 7, path).unwrap();
    assert!(!verify_inclusion(&tagged, &root, &leaf, &flipped).unwrap());
    assert!(matches!(merkle::check_inclusion(&tagged, &root, &leaf, &flipped), Err(MerkleError::RootMismatch { .. })));
    let short = InclusionProof::new(3, 7, good.path()[1..].to_vec()).unwrap();
    assert_eq!(
        merkle::check_inclusion(&tagged, &root, &leaf, &short),
        Err(MerkleProofReason::PathTooShort { proof: MerkleProofForm::Inclusion }.into())
    );
    assert!(!verify_inclusion(&tagged, &root, &leaf, &short).unwrap());
    let mut longer = good.path().to_vec();
    longer.push(leaf.clone());
    let long = InclusionProof::new(3, 7, longer).unwrap();
    assert_eq!(
        merkle::check_inclusion(&tagged, &root, &leaf, &long),
        Err(MerkleProofReason::PathTooLong { proof: MerkleProofForm::Inclusion }.into())
    );
    assert!(!verify_inclusion(&tagged, &root, &leaf, &long).unwrap());

    // malformed: index outside the tree, a digest of the wrong length, the wrong shape
    let mut m = match value(&t.inclusion[3]) {
        Value::Map(m) => m.into_entries(),
        _ => panic!(),
    };
    for (k, x) in &mut m {
        if k == "index" {
            *x = Value::int(7);
        }
    }
    let out_of_range = Value::map(m.clone()).unwrap();
    let outside = MerkleError::IndexOutOfRange { index: 7, size: 7 };
    assert_eq!(InclusionProof::<H>::from_value(&out_of_range).map(drop), Err(outside.clone()));
    let head = TreeHead { root: root.clone(), size: 7 };
    assert_eq!(merkle_verify(&Rfc6962::<H>::new(), &head, &[][..], &out_of_range), Err(outside));
    for (k, x) in &mut m {
        if k == "index" {
            *x = Value::int(3);
        }
        if k == "path" {
            *x = Value::array(vec![Value::bytes(vec![0; 31])]).unwrap();
        }
    }
    assert_eq!(
        InclusionProof::<H>::from_value(&Value::map(m).unwrap()),
        Err(digest_width(MerkleDigestSubject::Path { index: 0 }, 31))
    );
    assert_eq!(
        InclusionProof::<H>::from_value(&Value::int(1)),
        Err(undecodable(DecodeReason::ExpectedType { expected: vec![ValueKind::Map], actual: ValueKind::Int }, 0))
    );
    assert_eq!(InclusionProof::<H>::new(0, 0, vec![]), Err(MerkleError::IndexOutOfRange { index: 0, size: 0 }));
    // the first path digest of the wrong width, by its index
    let mut widths = good.path().iter().map(|p| Value::bytes(p.as_bytes().to_vec())).collect::<Vec<_>>();
    widths[1] = Value::bytes(vec![0; 33]);
    widths[2] = Value::bytes(vec![0; 31]);
    let wide = Value::map([
        ("index".into(), Value::int(3)),
        ("size".into(), Value::int(7)),
        ("path".into(), Value::array(widths).unwrap()),
    ])
    .unwrap();
    assert_eq!(InclusionProof::<H>::from_value(&wide), Err(digest_width(MerkleDigestSubject::Path { index: 1 }, 33)));
    // the caller's digests, each named
    assert_eq!(
        merkle::digest_of::<H>(&[0; 31], MerkleDigestSubject::Root),
        Err(digest_width(MerkleDigestSubject::Root, 31))
    );
    assert_eq!(merkle::digest_of::<H>(root.as_bytes(), MerkleDigestSubject::LeafHash), Ok(root.clone()));

    // consistency: old > new is InvalidSizes at decode (as Scala); the empty-tree rules; a wrong-size head is false
    let c = value(&t.consistency[3]);
    let mut cm = match &c {
        Value::Map(m) => m.clone().into_entries(),
        _ => panic!(),
    };
    for (k, x) in &mut cm {
        if k == "old" {
            *x = Value::int(8);
        }
    }
    assert_eq!(
        ConsistencyProof::<H>::from_value(&Value::map(cm).unwrap()),
        Err(MerkleError::InvalidSizes { old_size: 8, new_size: 7 })
    );
    let zero = ConsistencyProof::<H>::new(0, 7, vec![]).unwrap();
    assert!(verify_consistency(&tagged, &tagged.empty_hash(), &root, &zero).unwrap());
    assert!(!verify_consistency(&tagged, &root, &root, &zero).unwrap());
    let old = first_tree_with_size(&v, 3);
    let old_head = TreeHead { root: d(&old.root), size: 3 };
    let wrong_new = TreeHead { root: root.clone(), size: 8 };
    assert!(merkle_consistency_verify(&tagged, &old_head, &TreeHead { root: root.clone(), size: 7 }, &c).unwrap());
    assert!(!merkle_consistency_verify(&tagged, &old_head, &wrong_new, &c).unwrap());
}

/// The rules of RFC 9162 section 2.1.4.2, each by its reason.
#[test]
fn consistency_rules_each_have_their_reason() {
    let v: MerkleVectors = load("merkle_v1.json");
    let tagged = Tagged::<H>::new();
    let t = first_tree_with_size(&v, 7);
    let root = d(&t.root);
    let zero = ConsistencyProof::<H>::new(0, 7, vec![]).unwrap();
    let check =
        |old: &Digest<H>, new: &Digest<H>, p: &ConsistencyProof<H>| merkle::check_consistency(&tagged, old, new, p);
    let refused = |reason: MerkleProofReason| Err(MerkleError::InvalidProof { reason });
    assert_eq!(check(&root, &root, &zero), refused(MerkleProofReason::EmptyOldTree), "size 0, another old root");
    let from_zero = ConsistencyProof::<H>::new(0, 7, vec![root.clone()]).unwrap();
    assert_eq!(check(&tagged.empty_hash(), &root, &from_zero), refused(MerkleProofReason::EmptyOldTree), "with a path");
    let equal = ConsistencyProof::<H>::new(7, 7, vec![]).unwrap();
    assert_eq!(check(&root, &root, &equal), Ok(()));
    assert_eq!(check(&root, &tagged.empty_hash(), &equal), refused(MerkleProofReason::EqualSizes), "other roots");
    let equal_path = ConsistencyProof::<H>::new(7, 7, vec![root.clone()]).unwrap();
    assert_eq!(check(&root, &root, &equal_path), refused(MerkleProofReason::EqualSizes), "with a path");
    let old = first_tree_with_size(&v, 3);
    let no_path = ConsistencyProof::<H>::new(3, 7, vec![]).unwrap();
    assert_eq!(check(&d(&old.root), &root, &no_path), refused(MerkleProofReason::EmptyPath));
    let good_c = ConsistencyProof::<H>::from_value(&value(&t.consistency[3])).unwrap();
    assert_eq!(check(&d(&old.root), &root, &good_c), Ok(()));
    let short_c = ConsistencyProof::<H>::new(3, 7, good_c.path()[..good_c.path().len() - 1].to_vec()).unwrap();
    assert_eq!(
        check(&d(&old.root), &root, &short_c),
        refused(MerkleProofReason::PathTooShort { proof: MerkleProofForm::Consistency })
    );
    let mut long_path = good_c.path().to_vec();
    long_path.push(root.clone());
    let long_c = ConsistencyProof::<H>::new(3, 7, long_path).unwrap();
    assert_eq!(
        check(&d(&old.root), &root, &long_c),
        refused(MerkleProofReason::PathTooLong { proof: MerkleProofForm::Consistency })
    );
}

/// A head's JLVM form, `{"root": bytes, "size": n}`, refused in order: its shape, its root's width (named as the head's
/// root), then its size's range (by its sign and bit length).
#[test]
fn heads_decode_from_values() {
    let head = |root: Value, size: Value| Value::map([("root".into(), root), ("size".into(), size)]).unwrap();
    let root = vec![7u8; 32];
    let ok = head(Value::bytes(root.clone()), Value::int(5));
    for h in MerkleHead::ALL {
        let parsed = TreeHead::<H>::from_value(&ok, h).unwrap();
        assert_eq!((parsed.root.as_bytes(), parsed.size), (root.as_slice(), 5), "{h}");
        let shape = Err(encoding(MerkleEncodingReason::HeadShape { head: h }));
        let extra = Value::map([
            ("root".into(), Value::bytes(vec![0; 31])),
            ("size".into(), Value::int(-1)),
            ("x".into(), Value::int(1)),
        ])
        .unwrap();
        let missing = Value::map([("root".into(), Value::bytes(root.clone()))]).unwrap();
        for (form, what) in [
            (Value::int(1), "not a map"),
            (extra, "a third key, before the root's width"),
            (missing, "no size"),
            (head(Value::text("r"), Value::int(5)), "a root that is not bytes"),
            (head(Value::bytes(root.clone()), Value::text("5")), "a size that is not an integer"),
        ] {
            assert_eq!(TreeHead::<H>::from_value(&form, h), shape, "{h}: {what}");
        }
        let width = Err(digest_width(merkle::head_root(h), 31));
        let short = head(Value::bytes(vec![0; 31]), Value::int(-1));
        assert_eq!(TreeHead::<H>::from_value(&short, h), width, "{h}: the root before the size");
        let size = |negative, bits| Err(encoding(MerkleEncodingReason::HeadSize { head: h, negative, bits }));
        let sized =
            |n: BigInt| TreeHead::<H>::from_value(&head(Value::bytes(root.clone()), Value::integer(n).unwrap()), h);
        assert_eq!(sized(BigInt::from(-1)), size(true, 1), "{h}: -1");
        assert_eq!(sized(BigInt::from(1u64 << 63)), size(false, 64), "{h}: 2^63");
        assert_eq!(sized(BigInt::from(1u128 << 64)), size(false, 65), "{h}: 2^64");
        assert_eq!(sized(BigInt::from(i64::MAX)).map(|t| t.size), Ok(i64::MAX.unsigned_abs()), "{h}: 2^63 - 1");
    }
    assert_eq!(merkle::head_root(MerkleHead::OldHead), MerkleDigestSubject::OldRoot);
    assert_eq!(merkle::head_root(MerkleHead::NewHead), MerkleDigestSubject::NewRoot);
}

/// Every `malformed` row: the decoder refuses it exactly as the reference does (`MerkleVectors.scala`), with the kind
/// the vectors record.
#[test]
fn malformed_vectors() {
    let v: MerkleVectors = load("merkle_v1.json");
    // a tree index or size outside 0..2^63 - 1 is the schema's refusal at its field, by the integer's bit length; the
    // decode path is pinned after DecodeFailure's path is typed (lane L1)
    let tree_index = |bits| {
        let bound = |n: i64| Some(IntegerBound::Exact { value: BigInt::from(n) });
        undecodable(DecodeReason::IntegerRange { bits, lower: bound(0), upper: bound(i64::MAX) }, 1)
    };
    let path_digest = |actual| digest_width(MerkleDigestSubject::Path { index: 0 }, actual);
    let expected: BTreeMap<&str, MerkleError> = BTreeMap::from([
        ("index-equals-size", MerkleError::IndexOutOfRange { index: 3, size: 3 }),
        ("index-above-size", MerkleError::IndexOutOfRange { index: 9, size: 3 }),
        ("empty-tree", MerkleError::IndexOutOfRange { index: 0, size: 0 }),
        ("short-digest", path_digest(31)),
        ("negative-index", tree_index(0)),
        ("index-2-63", tree_index(64)),
        ("missing-size", undecodable(DecodeReason::MissingKey { key: Preview::of("size") }, 0)),
        ("old-above-new", MerkleError::InvalidSizes { old_size: 5, new_size: 3 }),
        ("old-above-empty", MerkleError::InvalidSizes { old_size: 1, new_size: 0 }),
        ("long-digest", path_digest(33)),
        ("negative-old", tree_index(0)),
        ("extra-field", undecodable(DecodeReason::UnknownKeys { count: 1, first: Preview::of("x") }, 0)),
    ]);
    assert_eq!(
        v.malformed.iter().map(|c| c.name.as_str()).collect::<BTreeSet<_>>(),
        expected.keys().copied().collect(),
        "every malformed row has its refusal, and no other"
    );
    assert_eq!(v.malformed.len(), expected.len(), "no row repeats a name");
    for c in &v.malformed {
        let proof = value(&c.cbor);
        let refused = match c.kind {
            MerkleProofKind::Inclusion => InclusionProof::<H>::from_value(&proof).map(|_| ()),
            MerkleProofKind::Consistency => ConsistencyProof::<H>::from_value(&proof).map(|_| ()),
        }
        .map_err(pathless);
        assert_eq!(refused, Err(expected[c.name.as_str()].clone()), "{}", c.name);
        assert_eq!(refused.map_err(|e| e.kind()), Err(c.error), "{}: the row's kind", c.name);
    }
}

/// `merkle_verify` checks the head first: a size past 2^63 - 1 is `Encoding`, whatever the leaf weighs.
#[test]
fn merkle_verify_checks_the_head_before_the_claim() {
    let tagged = Tagged::<H>::new();
    let head = TreeHead::<H> { root: tagged.empty_hash(), size: 1 << 63 };
    let small = Value::int(1);
    let heavy = (0..30).fold(Value::Null, |v, _| Value::array(vec![v.clone(), v]).unwrap());
    for leaf in [&small, &heavy] {
        assert_eq!(merkle::merkle_verify(&tagged, &head, leaf, &Value::Null), Err(head_size(MerkleHead::Head)));
    }
    let widest = TreeHead::<H> { root: tagged.empty_hash(), size: u64::MAX };
    assert_eq!(merkle::merkle_verify(&tagged, &widest, &small, &Value::Null), Err(head_size(MerkleHead::Head)));
    let ok_head = TreeHead::<H> { root: tagged.empty_hash(), size: 0 };
    assert_eq!(
        merkle::merkle_verify(&tagged, &ok_head, &heavy, &Value::Null),
        Err(MerkleError::TooLarge { limit: dilf4s_proofs::MAX_PROOF_WEIGHT })
    );
}

/// The constructors take the schema's `tree-index` range (sizes up to 2^63 - 1), as Scala's `Long` and TypeScript's
/// `of` do: a size past it is the constructor's own kind, never a proof its encoder would then refuse.
#[test]
fn constructors_refuse_sizes_past_2_63_minus_1() {
    let max = (1u64 << 63) - 1;
    let inclusion = |index, size| InclusionProof::<H>::new(index, size, Vec::new()).map(drop);
    let consistency = |old, new| ConsistencyProof::<H>::new(old, new, Vec::new()).map(drop);
    let outside = |index: u64, size: u64| Err(MerkleError::IndexOutOfRange { index: index.into(), size: size.into() });
    let sizes = |old: u64, new: u64| Err(MerkleError::InvalidSizes { old_size: old.into(), new_size: new.into() });
    assert!(inclusion(max - 1, max).is_ok());
    assert_eq!(inclusion(max, 1 << 63), outside(max, 1 << 63));
    assert_eq!(inclusion(0, u64::MAX), outside(0, u64::MAX));
    assert!(consistency(max, max).is_ok());
    assert!(consistency(0, max).is_ok());
    assert_eq!(consistency(0, 1 << 63), sizes(0, 1 << 63));
    assert_eq!(consistency(1 << 63, u64::MAX), sizes(1 << 63, u64::MAX));
    // every proof a constructor accepts encodes
    assert!(InclusionProof::<H>::new(max - 1, max, Vec::new()).unwrap().to_value().is_ok());
    assert!(ConsistencyProof::<H>::new(max, max, Vec::new()).unwrap().to_value().is_ok());
}

/// Cheap checks first: a head's size past the tree-index range is refused before the proof is decoded, as every SDK does.
#[test]
fn consistency_heads_are_checked_before_the_proof() {
    let tagged = Tagged::<H>::new();
    let root = merkle::root(&tagged, &[]);
    let wide = TreeHead { root: root.clone(), size: 1 << 63 };
    let empty = TreeHead { root, size: 0 };
    // a proof of sizes 0 to 0 that decodes, one with sizes 3 to 1 (InvalidSizes, were it decoded first), and one that
    // does not decode: the head answers first each time
    let p = ConsistencyProof::<H>::new(0, 0, vec![]).unwrap().to_value().unwrap();
    let backwards = Value::map([
        (String::from("old"), Value::int(3)),
        (String::from("new"), Value::int(1)),
        (String::from("path"), Value::array(vec![]).unwrap()),
    ])
    .unwrap();
    assert_eq!(
        merkle_consistency_verify(&tagged, &empty, &empty, &backwards),
        Err(MerkleError::InvalidSizes { old_size: 3, new_size: 1 }),
        "the backwards proof, with heads in range"
    );
    for proof in [&p, &backwards, &Value::int(1)] {
        assert_eq!(merkle_consistency_verify(&tagged, &wide, &empty, proof), Err(head_size(MerkleHead::OldHead)));
        assert_eq!(merkle_consistency_verify(&tagged, &empty, &wide, proof), Err(head_size(MerkleHead::NewHead)));
        assert_eq!(
            merkle_consistency_verify(&tagged, &wide, &wide, proof),
            Err(head_size(MerkleHead::OldHead)),
            "the old head first"
        );
    }
}
