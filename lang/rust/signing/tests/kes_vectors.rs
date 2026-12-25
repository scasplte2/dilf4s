//! `shared/vectors/kes_v2.json` (every period of each construction: key encodings, signatures, loading, evolution
//! and verification) and the Cardano Sum6 KES reference data in `docs/test-vectors/kes/cardano`.

#![allow(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::indexing_slicing,
    clippy::arithmetic_side_effects,
    clippy::std_instead_of_alloc,
    clippy::std_instead_of_core,
    clippy::as_conversions,
    clippy::many_single_char_names,
    clippy::items_after_statements,
    clippy::doc_markdown,
    clippy::panic_in_result_fn,
    clippy::unnecessary_wraps,
    reason = "tests fail by panicking, and run with std"
)]

#[path = "../../core/tests/common/mod.rs"]
mod common;

use std::path::PathBuf;

use common::{bytes, load};
use dilf4s_core::hash::HashAlgorithm;
use dilf4s_core::hex;
use dilf4s_signing::error::{KesMalformedReason, KesSubject};
use dilf4s_signing::kes::{CardanoSumKes, KesProduct, KesSum};
use dilf4s_signing::{KesError, KesErrorKind};
use dilf4s_vectors::generated::kes_vectors::{
    KesCheck, KesConstruction, KesFailure, KesOutcome, KesParameters, KesRefusal, KesVector, KesVectors,
};

enum Kes {
    Sum(KesSum),
    Product(KesProduct),
    Cardano(CardanoSumKes),
}

/// The scheme of a construction and its parameters, or its refusal.
fn scheme_of(construction: KesConstruction, parameters: &KesParameters) -> Result<Kes, KesError> {
    let height = |h: u64| u32::try_from(h).unwrap();
    match (construction, parameters) {
        (KesConstruction::Dilf4sSum, KesParameters::KesSumParameters(p)) => {
            KesSum::new(HashAlgorithm::from_name(&p.hash).unwrap(), height(p.height)).map(Kes::Sum)
        }
        (KesConstruction::Dilf4sProduct, KesParameters::KesProductParameters(p)) => {
            KesProduct::new(HashAlgorithm::from_name(&p.hash).unwrap(), height(p.super_height), height(p.sub_height))
                .map(Kes::Product)
        }
        (KesConstruction::CardanoSum, KesParameters::KesCardanoParameters(p)) => {
            CardanoSumKes::new(height(p.depth)).map(Kes::Cardano)
        }
        other => panic!("unexpected construction {other:?}"),
    }
}

fn scheme(v: &KesVector) -> Kes {
    scheme_of(v.construction, &v.parameters).unwrap()
}

/// The schema's outcome of a refusal: the whole error, as the vectors pin it.
fn kes_outcome(e: &KesError) -> KesOutcome {
    KesOutcome::KesFailure(KesFailure { error: e.clone() })
}

/// The outcome of a key operation: a refusal is the scheme's own, as no input reaches a leaf signer's (a zero nonce),
/// which no vector can record.
#[cfg(feature = "sign")]
fn outcome<T, E: Into<dilf4s_signing::kes::KesRefusal>>(r: Result<T, E>) -> KesOutcome {
    match r.map_err(Into::into) {
        Ok(_) => KesOutcome::Accepted,
        Err(dilf4s_signing::kes::KesRefusal::Kes(e)) => kes_outcome(&e),
        Err(dilf4s_signing::kes::KesRefusal::Leaf(e)) => panic!("no vector reaches a leaf signer's refusal: {e:?}"),
    }
}

/// What a `refusals` row's call gives, or `None` for a key operation without the `sign` feature.
fn refusal_outcome(c: &KesRefusal) -> Option<KesOutcome> {
    let field = |f: &Option<String>| bytes(f.as_deref().unwrap_or_default());
    let kes = match scheme_of(c.construction, &c.parameters) {
        Err(e) => return Some(kes_outcome(&e)),
        Ok(kes) => kes,
    };
    let period = c.period.unwrap_or_default();
    match c.check {
        KesCheck::Parameters => Some(KesOutcome::Accepted),
        KesCheck::Verify => Some(
            verify(&kes, &field(&c.verifying_key), period, &field(&c.message), &field(&c.signature))
                .map_or_else(|e| kes_outcome(&e), |ok| if ok { KesOutcome::Accepted } else { KesOutcome::Rejected }),
        ),
        KesCheck::Generate | KesCheck::Load | KesCheck::Evolve => {
            keyed(&kes, c.check, &field(&c.seed), &field(&c.key), period)
        }
    }
}

/// Generating, loading or evolving a key, which needs the `sign` feature.
#[cfg(feature = "sign")]
fn keyed(kes: &Kes, check: KesCheck, seed: &[u8], key: &[u8], period: i64) -> Option<KesOutcome> {
    Some(match (kes, check) {
        (Kes::Sum(k), KesCheck::Generate) => outcome(k.generate(seed)),
        (Kes::Sum(k), KesCheck::Load) => outcome(k.load(key, period)),
        (Kes::Sum(k), _) => outcome(k.load(key, period).and_then(|key| k.evolve(&key))),
        (Kes::Product(k), KesCheck::Generate) => outcome(k.generate(seed)),
        (Kes::Product(k), KesCheck::Load) => outcome(k.load(key, period)),
        (Kes::Product(k), _) => outcome(k.load(key, period).map_err(Into::into).and_then(|key| k.evolve(&key))),
        (Kes::Cardano(k), KesCheck::Generate) => outcome(k.generate(seed)),
        (Kes::Cardano(k), KesCheck::Load) => outcome(k.load(key, period)),
        (Kes::Cardano(k), _) => outcome(k.load(key, period).and_then(|key| k.evolve(&key))),
    })
}

#[cfg(not(feature = "sign"))]
const fn keyed(_: &Kes, _: KesCheck, _: &[u8], _: &[u8], _: i64) -> Option<KesOutcome> {
    None
}

/// Every `refusals` row gives its outcome: parameter checks and verification always, and key generation, loading and
/// evolution with the `sign` feature. Issue #92's parameters are among them: heights that wrap when added as 32-bit
/// integers.
#[test]
fn refusals_whole() {
    let v: KesVectors = load("kes_v2.json");
    let mut checked = 0;
    let failures: Vec<String> = v
        .refusals
        .iter()
        .filter_map(|c| {
            let actual = refusal_outcome(c)?;
            checked += 1;
            (actual != c.outcome).then(|| {
                format!("{:?} {:?} {}: expected {:?}, got {actual:?}", c.construction, c.check, c.name, c.outcome)
            })
        })
        .collect();
    assert!(failures.is_empty(), "{}", failures.join("\n"));
    assert_eq!(checked, if cfg!(feature = "sign") { 70 } else { 39 }, "refusal rows");
    assert_eq!(v.refusals.len(), 70, "refusal rows in the file");
}

/// The coverage gate (conformance.md section 6) for `KesError`: every outcome of the schema has a row. The outcomes are
/// both results and every `KesErrorKind`, and the SDK's `KesError` is generated with those kinds, so a kind added to
/// the schema is a variant here, and needs a row.
#[test]
fn every_kes_error_kind_has_a_row() {
    let v: KesVectors = load("kes_v2.json");
    let kind = |o: &KesOutcome| match o {
        KesOutcome::KesFailure(KesFailure { error }) => Some(error.kind()),
        KesOutcome::Accepted | KesOutcome::Rejected => None,
    };
    for k in KesErrorKind::ALL {
        assert!(v.refusals.iter().any(|c| kind(&c.outcome) == Some(k)), "no refusals row has a {k:?} outcome");
    }
    for result in [KesOutcome::Accepted, KesOutcome::Rejected] {
        assert!(v.refusals.iter().any(|c| c.outcome == result), "no refusals row has outcome {result:?}");
    }
}

/// A key's period (or a count of periods) as the API takes a period: the caller's signed integer.
fn signed(period: u64) -> i64 {
    i64::try_from(period).unwrap()
}

fn verify(kes: &Kes, vk: &[u8], period: i64, message: &[u8], signature: &[u8]) -> Result<bool, KesError> {
    match kes {
        Kes::Sum(k) => k.verify(vk, period, message, signature),
        Kes::Product(k) => k.verify(vk, period, message, signature),
        Kes::Cardano(k) => k.verify(vk, period, message, signature),
    }
}

fn total(kes: &Kes) -> i64 {
    signed(match kes {
        Kes::Sum(k) => k.total_periods(),
        Kes::Product(k) => k.total_periods(),
        Kes::Cardano(k) => k.total_periods(),
    })
}

#[test]
fn every_period_verifies_and_nowhere_else() {
    let v: KesVectors = load("kes_v2.json");
    let mut count = 0;
    for vector in &v.vectors {
        let kes = scheme(vector);
        let (vk, message) = (bytes(&vector.verifying_key), bytes(&vector.message));
        assert_eq!(signed(vector.periods.len() as u64), total(&kes));
        for p in &vector.periods {
            let sig = bytes(&p.signature);
            assert_eq!(
                verify(&kes, &vk, p.period, &message, &sig),
                Ok(true),
                "{:?} period {}",
                vector.construction,
                p.period
            );
            for other in (0..total(&kes)).filter(|o| *o != p.period) {
                assert_eq!(verify(&kes, &vk, other, &message, &sig), Ok(false), "other period {other}");
            }
            let mut wrong = message.clone();
            wrong.push(0);
            assert_eq!(verify(&kes, &vk, p.period, &wrong, &sig), Ok(false));
            assert!(matches!(verify(&kes, &vk, total(&kes), &message, &sig), Err(KesError::PeriodOutOfRange { .. })));
            assert!(matches!(verify(&kes, &vk[1..], p.period, &message, &sig), Err(KesError::Malformed { .. })));
            assert!(matches!(verify(&kes, &vk, p.period, &message, &sig[1..]), Err(KesError::Malformed { .. })));
            count += 1;
        }
    }
    assert_eq!(count, 4 + 2 + 8 + 4);
}

#[cfg(feature = "sign")]
#[test]
fn keys_signatures_loading_and_evolution_byte_for_byte() {
    let v: KesVectors = load("kes_v2.json");
    for vector in &v.vectors {
        let (seed, message) = (bytes(&vector.seed), bytes(&vector.message));
        let last = vector.periods.last().unwrap().period;
        match scheme(vector) {
            Kes::Sum(k) => {
                let mut key = k.generate(&seed).unwrap();
                assert_eq!(hex::encode(&k.verifying_key(&key)), vector.verifying_key);
                for p in &vector.periods {
                    assert_eq!(signed(key.period()), p.period);
                    assert_eq!(hex::encode(&k.key_bytes(&key)), p.key, "sum key at {}", p.period);
                    assert_eq!(hex::encode(&k.sign(&key, &message).unwrap()), p.signature, "sum sig at {}", p.period);
                    let loaded = k.load(&bytes(&p.key), p.period).unwrap();
                    assert_eq!(hex::encode(&k.sign(&loaded, &message).unwrap()), p.signature);
                    assert_eq!(k.verifying_key(&loaded), k.verifying_key(&key));
                    if p.period != last {
                        assert!(k.load(&bytes(&p.key), p.period + 1).is_err(), "loads only at its period");
                        key = k.evolve(&key).unwrap();
                    }
                }
                assert_eq!(k.evolve(&key).unwrap_err(), KesError::Exhausted { period: u64::try_from(last).unwrap() });
            }
            Kes::Product(k) => {
                let mut key = k.generate(&seed).unwrap();
                assert_eq!(hex::encode(&k.verifying_key(&key)), vector.verifying_key);
                for p in &vector.periods {
                    assert_eq!(signed(key.period()), p.period);
                    assert_eq!(hex::encode(&k.key_bytes(&key)), p.key, "product key at {}", p.period);
                    assert_eq!(
                        hex::encode(&k.sign(&key, &message).unwrap()),
                        p.signature,
                        "product sig at {}",
                        p.period
                    );
                    let loaded = k.load(&bytes(&p.key), p.period).unwrap();
                    assert_eq!(hex::encode(&k.sign(&loaded, &message).unwrap()), p.signature);
                    if p.period != last {
                        assert!(k.load(&bytes(&p.key), p.period + 1).is_err(), "loads only at its period");
                        key = k.evolve(&key).unwrap();
                    }
                }
                assert_eq!(
                    k.evolve(&key).unwrap_err(),
                    dilf4s_signing::kes::KesRefusal::Kes(KesError::Exhausted { period: u64::try_from(last).unwrap() })
                );
            }
            Kes::Cardano(k) => {
                let mut key = k.generate(&seed).unwrap();
                assert_eq!(hex::encode(&k.verifying_key(&key)), vector.verifying_key);
                for p in &vector.periods {
                    assert_eq!(signed(key.period()), p.period);
                    assert_eq!(hex::encode(&key.to_bytes()), p.key, "cardano key at {}", p.period);
                    assert_eq!(
                        hex::encode(&k.sign(&key, &message).unwrap()),
                        p.signature,
                        "cardano sig at {}",
                        p.period
                    );
                    let loaded = k.load(&bytes(&p.key), p.period).unwrap();
                    assert_eq!(hex::encode(&k.sign(&loaded, &message).unwrap()), p.signature);
                    if p.period != last {
                        assert!(k.load(&bytes(&p.key), p.period + 1).is_err(), "loads only at its period");
                        key = k.evolve(&key).unwrap();
                    }
                }
                assert_eq!(k.evolve(&key).unwrap_err(), KesError::Exhausted { period: u64::try_from(last).unwrap() });
            }
        }
    }
}

// ------------------------------------------------------------------ Cardano reference data

fn cardano(name: &str) -> Vec<Vec<String>> {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../../docs/test-vectors/kes/cardano").join(name);
    std::fs::read_to_string(path).unwrap().lines().map(|l| l.split('\t').map(String::from).collect()).collect()
}

#[test]
fn cardano_fixture_sums() {
    let rows = cardano("SHA256SUMS");
    assert_eq!(rows.len(), 3);
    for row in rows {
        let (sum, name) = row[0].split_once("  ").unwrap();
        let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../../docs/test-vectors/kes/cardano").join(name);
        assert_eq!(hex::encode(&HashAlgorithm::Sha256.digest(&std::fs::read(path).unwrap())), sum, "{name}");
    }
}

#[cfg(feature = "sign")]
#[test]
fn cardano_cli_key_gen_kes() {
    let depth5 = CardanoSumKes::new(5).unwrap();
    let rows = cardano("keygen.tsv");
    assert_eq!(rows.len(), 3);
    for r in rows {
        let key = depth5.generate(&bytes(&r[1])).unwrap();
        assert_eq!(hex::encode(&depth5.verifying_key(&key)), r[2], "{}", r[0]);
        let vk = HashAlgorithm::Blake2b256.digest(&[bytes(&r[3]), bytes(&r[2])].concat());
        assert_eq!(hex::encode(&vk), r[4], "{}", r[0]);
    }
}

fn flip(b: &mut [u8], at: &str, bit: &str) {
    let (at, bit): (usize, u32) = (at.parse().unwrap(), bit.parse().unwrap());
    b[at] ^= 1 << bit;
}

/// Rebuilds a mutated input from its case name, as the corpus README describes.
fn mutate(original: &[String], recipe: &str) -> (Vec<u8>, u64, Vec<u8>, Vec<u8>) {
    let (mut root, mut period, mut msg, mut sig) =
        (bytes(&original[1]), original[2].parse::<u64>().unwrap(), bytes(&original[3]), bytes(&original[4]));
    let parts: Vec<&str> = recipe.split('/').collect();
    match parts.as_slice() {
        ["period", p] => period = p.parse().unwrap(),
        ["root", "xor", o, b] => flip(&mut root, o, b),
        ["signature", "xor", o, b] => flip(&mut sig, o, b),
        ["message", "xor", o, b] => flip(&mut msg, o, b),
        ["signature", "swap-pair", d] => {
            let off = 64 + 64 * (d.parse::<usize>().unwrap() - 1);
            let (a, b) = (sig[off..off + 32].to_vec(), sig[off + 32..off + 64].to_vec());
            sig[off..off + 32].copy_from_slice(&b);
            sig[off + 32..off + 64].copy_from_slice(&a);
        }
        ["message", "empty"] => msg.clear(),
        ["message", "truncate-last"] => {
            msg.pop();
        }
        ["message", "append-zero"] => msg.push(0),
        ["original"] => {}
        other => panic!("unknown recipe {other:?}"),
    }
    (root, period, msg, sig)
}

#[test]
fn cardano_sum6_observations() {
    let originals: std::collections::HashMap<String, Vec<String>> =
        cardano("originals.tsv").into_iter().map(|r| (r[0].clone(), r)).collect();
    let observations = cardano("observations.tsv");
    assert_eq!(observations.len(), 17_336);
    assert_eq!(observations.iter().filter(|o| o[2] == "VERIFIED").count(), 4);
    let mismatches: Vec<String> = observations
        .iter()
        .filter_map(|o| {
            let (root, period, msg, sig) = mutate(&originals[&o[0]], &o[1]);
            let verdict = if CardanoSumKes::SUM6.verify(&root, signed(period), &msg, &sig) == Ok(true) {
                "VERIFIED"
            } else {
                "REJECTED"
            };
            (verdict != o[2]).then(|| format!("{} {}: expected {}, got {verdict}", o[0], o[1], o[2]))
        })
        .collect();
    assert!(
        mismatches.is_empty(),
        "{} mismatches:\n{}",
        mismatches.len(),
        mismatches.iter().take(10).cloned().collect::<Vec<_>>().join("\n")
    );
}

#[cfg(feature = "sign")]
#[test]
fn cardano_keys_load_at_their_period_and_layouts_match() {
    let sum6 = CardanoSumKes::SUM6;
    let k0 = sum6.generate(&[1; 32]).unwrap();
    let k40 = sum6.evolve_to(&k0, 40).unwrap();
    let reloaded = sum6.load(&k40.to_bytes(), 40).unwrap();
    assert_eq!(k0.to_bytes().len(), 608);
    assert_eq!(sum6.signature_length(), 448);
    assert_eq!(sum6.sign(&k40, &[1]), sum6.sign(&reloaded, &[1]));
    assert_eq!(&k40.to_bytes()[512..544], &[0u8; 32]);
    assert!(!format!("{k0:?}").contains(&hex::encode(&k0.to_bytes()[..8])), "redacted");

    let k31 = sum6.evolve_to(&k0, 31).unwrap();
    let mut bad_r1 = k31.to_bytes().to_vec();
    bad_r1[512] ^= 1;
    assert!(sum6.load(&k0.to_bytes(), 32).is_err(), "period-0 key as period 32");
    assert!(sum6.load(&k0.to_bytes(), 1).is_err(), "period-0 key as period 1");
    assert!(sum6.load(&sum6.evolve(&k31).unwrap().to_bytes(), 31).is_err(), "period-32 key as period 31");
    assert!(matches!(sum6.load(&bad_r1, 31).and_then(|k| sum6.evolve(&k)), Err(KesError::InconsistentKey { .. })));
    assert_eq!(
        sum6.load(&k0.to_bytes(), 64).unwrap_err(),
        KesError::PeriodOutOfRange { period: 64, first: 0, total: 64 }
    );
    // a negative period is the caller's integer as given, as the reference's Long is
    assert_eq!(
        sum6.load(&k0.to_bytes(), -1).unwrap_err(),
        KesError::PeriodOutOfRange { period: -1, first: 0, total: 64 }
    );
    assert_eq!(
        sum6.verify(&[0; 32], i64::MIN, &[], &[0; 448]),
        Err(KesError::PeriodOutOfRange { period: i64::MIN, first: 0, total: 64 })
    );
    // evolving forward, the first period allowed is the key's own
    assert_eq!(sum6.evolve_to(&k40, 39).unwrap_err(), KesError::PeriodOutOfRange { period: 39, first: 40, total: 64 });
    assert_eq!(sum6.evolve_to(&k40, 64).unwrap_err(), KesError::PeriodOutOfRange { period: 64, first: 40, total: 64 });
    assert!(sum6.generate(&[0; 31]).is_err());
    assert!(CardanoSumKes::new(8).is_err());
}

#[test]
#[cfg(feature = "sign")]
fn a_zero_seed_leaf_loads_because_active_leaves_are_checked_against_their_key() {
    let kes = KesSum::new(HashAlgorithm::Blake2b256, 0).unwrap();
    let k = kes.generate(&[0; 32]).unwrap();
    let loaded = kes.load(&kes.key_bytes(&k), 0).unwrap();
    assert_eq!(*kes.key_bytes(&loaded), *kes.key_bytes(&k));
    let sig = kes.sign(&loaded, b"beef").unwrap();
    assert_eq!(kes.verify(&kes.verifying_key(&k), 0, b"beef", &sig), Ok(true));
}

#[test]
fn parameters_are_checked() {
    let malformed = |reason| Err(KesError::Malformed { reason });
    assert_eq!(
        KesSum::new(HashAlgorithm::Blake2b256, 31).map(|_| ()),
        malformed(KesMalformedReason::Height { actual: 31, max: 30 })
    );
    assert_eq!(
        KesProduct::new(HashAlgorithm::Sha256, 20, 11).map(|_| ()),
        malformed(KesMalformedReason::Heights { super_height: 20, sub_height: 11, max: 30 })
    );
    assert_eq!(CardanoSumKes::new(8).map(|_| ()), malformed(KesMalformedReason::Depth { actual: 8, max: 7 }));
    assert!(KesSum::new(HashAlgorithm::Sha3_512, 30).is_ok());
    let sum = KesSum::new(HashAlgorithm::Blake2b256, 1).unwrap();
    assert_eq!(
        sum.verify(&[0; 31], 0, b"", &[]).map(|_| ()),
        malformed(KesMalformedReason::Width { subject: KesSubject::VerifyingKey, expected: 32, actual: 31 })
    );
}
