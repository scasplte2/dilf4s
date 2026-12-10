//! The signing side of `shared/vectors/signing_v2.json`: each scheme's keys and signatures (re-signed byte for byte,
//! and verified), proofs of possession, and every key derivation. The verdicts are in `verification_vectors.rs`.

#![cfg(feature = "sign")]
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
    reason = "tests fail by panicking, and run with std"
)]

#[path = "../../core/tests/common/mod.rs"]
mod common;

use common::{bytes, load};
use dilf4s_core::generated::signing_vectors::{
    CryptoRefusal, KeyCheck, KeyDecodingResult, KeyPart, KeyRefusal, SigningVectors,
};
use dilf4s_core::hex;
use dilf4s_signing::keys::{bip32, bip39, icarus, path, slip10};
use dilf4s_signing::{
    CryptoError, KeyError, KeyErrorKind, SchemeId, bls, ecdsa, ed25519, ed25519_bip32, ristretto255, schnorr,
};

/// Checks every case, collecting failures so one run reports all of them; returns the number of cases.
fn run<T>(cases: &[T], check: impl Fn(&T) -> Result<(), String>) -> usize {
    let failures: Vec<String> = cases.iter().filter_map(|c| check(c).err()).collect();
    assert!(failures.is_empty(), "{} of {} cases failed:\n{}", failures.len(), cases.len(), failures.join("\n"));
    cases.len()
}

fn same(what: &str, expected: &str, actual: &str) -> Result<(), String> {
    if expected == actual { Ok(()) } else { Err(format!("{what}: expected {expected}, got {actual}")) }
}

fn ensure(what: &str, ok: bool) -> Result<(), String> {
    if ok { Ok(()) } else { Err(format!("{what}: failed")) }
}

/// One key of one scheme: the derived key pair, then every signature re-signed and verified.
fn check_key(
    scheme: &str,
    key: &dilf4s_core::generated::signing_vectors::SigningKey,
    aux: &[u8; 32],
) -> Result<(), String> {
    let seed = bytes(&key.seed);
    let id = SchemeId::from_name(scheme).ok_or_else(|| format!("unknown scheme {scheme}"))?;
    // (signing key, verifying key, signer)
    type Signer = Box<dyn Fn(&[u8]) -> Vec<u8>>;
    let (sk, vk, sign): (Vec<u8>, Vec<u8>, Signer) = match scheme {
        "Ed25519" => {
            let (sk, vk) = ed25519::from_seed(&seed).map_err(|e| e.to_string())?;
            (sk.as_bytes().to_vec(), vk.as_bytes().to_vec(), Box::new(move |m| sk.sign(m).unwrap().as_bytes().to_vec()))
        }
        "P-256-ECDSA" => {
            let (sk, vk) = ecdsa::p256::from_seed(&seed).map_err(|e| e.to_string())?;
            (sk.to_bytes().to_vec(), vk.as_bytes().to_vec(), Box::new(move |m| sk.sign(m).unwrap().as_bytes().to_vec()))
        }
        "secp256k1-ECDSA" => {
            let (sk, vk) = ecdsa::secp256k1::from_seed(&seed).map_err(|e| e.to_string())?;
            (sk.to_bytes().to_vec(), vk.as_bytes().to_vec(), Box::new(move |m| sk.sign(m).unwrap().as_bytes().to_vec()))
        }
        "BIP-340" => {
            let (sk, vk) = schnorr::bip340::from_seed(&seed).map_err(|e| e.to_string())?;
            let aux = *aux;
            (
                sk.as_bytes().to_vec(),
                vk.as_bytes().to_vec(),
                Box::new(move |m| sk.sign(m.try_into().unwrap(), &aux).unwrap().as_bytes().to_vec()),
            )
        }
        "secp256k1-tagged-Schnorr" => {
            let (sk, vk) = schnorr::tagged::from_seed(&seed).map_err(|e| e.to_string())?;
            let aux = *aux;
            (
                sk.as_bytes().to_vec(),
                vk.as_bytes().to_vec(),
                Box::new(move |m| sk.sign(m, &aux).unwrap().as_bytes().to_vec()),
            )
        }
        "ristretto255-Schnorr" => {
            let (sk, vk) = ristretto255::from_seed(&seed).map_err(|e| e.to_string())?;
            let aux = *aux;
            (
                sk.to_bytes().to_vec(),
                vk.as_bytes().to_vec(),
                Box::new(move |m| sk.sign(m, &aux).unwrap().as_bytes().to_vec()),
            )
        }
        "BLS12-381-PoP" => {
            let (sk, vk) = bls::from_seed(&seed).map_err(|e| e.to_string())?;
            (sk.as_bytes().to_vec(), vk.as_bytes().to_vec(), Box::new(move |m| sk.sign(m).as_bytes().to_vec()))
        }
        other => return Err(format!("unexpected scheme {other}")),
    };
    same(&format!("{scheme} signing key"), &key.signing_key, &hex::encode(&sk))?;
    same(&format!("{scheme} verifying key"), &key.verifying_key, &hex::encode(&vk))?;
    for s in &key.signatures {
        let m = bytes(&s.message);
        same(&format!("{scheme} signature on {}", s.message), &s.signature, &hex::encode(&sign(&m)))?;
        ensure(
            &format!("{scheme} verifies {}", s.message),
            id.verify_bytes(&vk, &m, &bytes(&s.signature)) == Ok(true),
        )?;
    }
    Ok(())
}

#[test]
fn every_scheme_signs_and_verifies_byte_for_byte() {
    let v: SigningVectors = load("signing_v2.json");
    let aux: [u8; 32] = bytes(&v.randomness).try_into().unwrap();
    let mut count = 0;
    for scheme in &v.signing {
        count += run(&scheme.keys, |k| check_key(&scheme.scheme, k, &aux));
    }
    assert_eq!(count, 21, "7 schemes x 3 keys");
}

#[test]
fn ristretto255_nonces_are_bound_to_the_message() {
    // one key and one randomness: the hedged nonce gives each message its own commitment R
    let v: SigningVectors = load("signing_v2.json");
    let aux: [u8; 32] = bytes(&v.randomness).try_into().unwrap();
    let scheme =
        v.signing.iter().find(|s| SchemeId::from_name(&s.scheme) == Some(SchemeId::Ristretto255Schnorr)).unwrap();
    for key in &scheme.keys {
        let (sk, _) = ristretto255::from_seed(&bytes(&key.seed)).unwrap();
        let rs: std::collections::BTreeSet<[u8; 32]> = key
            .signatures
            .iter()
            .map(|s| sk.sign(&bytes(&s.message), &aux).unwrap().as_bytes()[..32].try_into().unwrap())
            .collect();
        assert_eq!(rs.len(), key.signatures.len(), "ristretto255: a distinct R per message under {}", key.seed);
    }
    assert_eq!(scheme.keys.iter().map(|k| k.signatures.len()).collect::<Vec<_>>(), [3, 3, 3]);
}

#[test]
fn bls_proofs_of_possession() {
    let v: SigningVectors = load("signing_v2.json");
    let n = run(&v.bls_pop, |p| {
        let sk = bls::SigningKey::from_bytes(&bytes(&p.signing_key)).map_err(|e| e.to_string())?;
        let vk = sk.verifying_key();
        same("PoP verifying key", &p.verifying_key, &hex::encode(vk.as_bytes()))?;
        let proof = sk.pop_prove();
        same("PoP", &p.proof, &hex::encode(proof.as_bytes()))?;
        ensure("PopVerify", bls::pop_verify(&vk, &proof))?;
        ensure("a PoP is not a message signature", !bls::verify(&vk, vk.as_bytes(), &proof))
    });
    assert_eq!(n, 3);
}

#[test]
fn bip39_mnemonics_and_seeds() {
    let v: SigningVectors = load("signing_v2.json");
    let english = bip39::WordList::english();
    let n = run(&v.bip39, |c| {
        let entropy = bytes(&c.entropy);
        let mnemonic = bip39::to_mnemonic(&entropy, &english).map_err(|e| e.to_string())?;
        same("mnemonic", &c.mnemonic, &mnemonic.phrase())?;
        let (parsed, back) = bip39::to_entropy(&c.mnemonic, &english).map_err(|e| e.to_string())?;
        same("entropy", &c.entropy, &hex::encode(back.expose()))?;
        let seed = bip39::seed(&parsed, &c.passphrase).map_err(|e| e.to_string())?;
        same("seed", &c.seed, &hex::encode(seed.expose()))
    });
    assert_eq!(n, 7, "bip39 rows");
}

#[test]
fn slip10_bip32_and_icarus_derivations() {
    let v: SigningVectors = load("signing_v2.json");

    let s = &v.slip10_ed25519;
    let master = slip10::master(&bytes(&s.seed)).unwrap();
    assert_eq!(hex::encode(master.key.as_bytes()), s.master.key);
    assert_eq!(hex::encode(&master.chain_code), s.master.chain_code);
    let child = slip10::derive(&bytes(&s.seed), &path::parse(&s.path).unwrap()).unwrap();
    assert_eq!(hex::encode(child.key.as_bytes()), s.child.key);
    assert_eq!(hex::encode(&child.chain_code), s.child.chain_code);

    let b = &v.bip32_secp256k1;
    let master = bip32::master(&bytes(&b.seed)).unwrap();
    assert_eq!(hex::encode(&*master.key.to_bytes()), b.master.key);
    assert_eq!(hex::encode(&master.chain_code), b.master.chain_code);
    let child = bip32::derive(&bytes(&b.seed), &path::parse(&b.path).unwrap()).unwrap();
    assert_eq!(hex::encode(&*child.key.to_bytes()), b.child.key);
    assert_eq!(hex::encode(&child.chain_code), b.child.chain_code);
    assert_eq!(hex::encode(child.key.verifying_key().as_bytes()), b.verifying_key);

    let p = &b.public_derivation;
    let parent = bip32::derive(&bytes(&b.seed), &path::parse(&p.parent_path).unwrap()).unwrap();
    assert_eq!(hex::encode(parent.key.verifying_key().as_bytes()), p.parent_verifying_key);
    assert_eq!(hex::encode(&parent.chain_code), p.parent_chain_code);
    let mut vk = ecdsa::secp256k1::VerifyingKey::from_bytes(&bytes(&p.parent_verifying_key)).unwrap();
    let mut cc: [u8; 32] = bytes(&p.parent_chain_code).try_into().unwrap();
    for index in path::parse(&p.path).unwrap() {
        (vk, cc) = bip32::public_child(&vk, &cc, index).unwrap();
    }
    assert_eq!(hex::encode(vk.as_bytes()), p.verifying_key);
    assert_eq!(hex::encode(&cc), p.chain_code);
    assert_eq!(p.verifying_key, b.verifying_key, "CKDpub reaches the private path's key");

    let i = &v.ed25519_bip32;
    let root = icarus::from_entropy(&bytes(&i.entropy), &i.passphrase).unwrap();
    assert_eq!(hex::encode(&*root.key.to_bytes()), i.root.key);
    assert_eq!(hex::encode(&root.chain_code), i.root.chain_code);
    let account = icarus::derive(&root, &path::parse(&i.account_path).unwrap()).unwrap();
    assert_eq!(hex::encode(&*account.key.to_bytes()), i.account.key);
    assert_eq!(hex::encode(&account.chain_code), i.account.chain_code);
    assert_eq!(hex::encode(account.key.verifying_key().as_bytes()), i.account_verifying_key);
    let address = icarus::derive(&account, &path::parse(&i.address_path).unwrap()).unwrap();
    assert_eq!(hex::encode(&*address.key.to_bytes()), i.address.key);
    assert_eq!(hex::encode(&address.chain_code), i.address.chain_code);
    let address_vk = address.key.verifying_key();
    assert_eq!(hex::encode(address_vk.as_bytes()), i.address_verifying_key);

    // public derivation from the account reaches the same address key
    let mut pk = account.key.verifying_key();
    let mut cc = account.chain_code;
    for index in path::parse(&i.address_path).unwrap() {
        (pk, cc) = icarus::public_child(&pk, &cc, index).unwrap();
    }
    assert_eq!(pk, address_vk);
    assert_eq!(cc, address.chain_code);

    let n = run(&i.signatures, |s| {
        let m = bytes(&s.message);
        let sig = address.key.sign(&m).unwrap();
        same("Icarus signature", &s.signature, &hex::encode(sig.as_bytes()))?;
        ensure("Icarus signature verifies", ed25519::verify(&address_vk, &m, &sig))
    });
    assert_eq!(n, 3);
}

/// Decodes a signing key of the named scheme.
fn signing_key_decodes(scheme: &str, b: &[u8]) -> Option<Result<(), CryptoError>> {
    Some(match scheme {
        "Ed25519" => ed25519::SigningKey::from_bytes(b).map(|_| ()),
        "Ed25519-BIP32" => ed25519_bip32::SigningKey::from_bytes(b).map(|_| ()),
        "P-256-ECDSA" => ecdsa::p256::SigningKey::from_bytes(b).map(|_| ()),
        "secp256k1-ECDSA" => ecdsa::secp256k1::SigningKey::from_bytes(b).map(|_| ()),
        "BIP-340" => schnorr::bip340::SigningKey::from_bytes(b).map(|_| ()),
        "secp256k1-tagged-Schnorr" => schnorr::tagged::SigningKey::from_bytes(b).map(|_| ()),
        "ristretto255-Schnorr" => ristretto255::SigningKey::from_bytes(b).map(|_| ()),
        "BLS12-381-PoP" => bls::SigningKey::from_bytes(b).map(|_| ()),
        _ => return None,
    })
}

/// Every `keyDecoding` row for a signing key, its whole error: a wrong length is `InvalidEncoding`, an out-of-range
/// scalar (or an unclamped `kL`) `InvalidKey`, each with its reason.
#[test]
fn signing_key_decoding() {
    let v: SigningVectors = load("signing_v2.json");
    let rows: Vec<_> = v.key_decoding.iter().filter(|c| c.part == KeyPart::SigningKey).collect();
    let n = run(&rows, |c| {
        let actual = signing_key_decodes(&c.scheme, &bytes(&c.bytes))
            .ok_or_else(|| format!("unknown scheme {}", c.scheme))?
            .map_or_else(
                |error| KeyDecodingResult::CryptoRefusal(CryptoRefusal { error }),
                |()| KeyDecodingResult::Accepted,
            );
        if actual == c.result {
            Ok(())
        } else {
            Err(format!("{} {}: expected {:?}, got {actual:?}", c.scheme, c.name, c.result))
        }
    });
    assert_eq!(n, 48, "signing-key rows");
}

/// What a `keyRefusals` row's call gives: `Ok` when it is accepted, else the error.
fn key_call(c: &KeyRefusal) -> Result<(), KeyError> {
    let field = |f: &Option<String>| f.clone().unwrap_or_default();
    let english = bip39::WordList::english();
    let parsed = || path::parse(&field(&c.path));
    match c.check {
        KeyCheck::Bip39Entropy => bip39::to_mnemonic(&bytes(&field(&c.entropy)), &english).map(|_| ()),
        KeyCheck::Bip39Phrase => bip39::to_entropy(&field(&c.phrase), &english).map(|_| ()),
        KeyCheck::Bip39Seed => bip39::to_entropy(&field(&c.phrase), &english)
            .and_then(|(m, _)| bip39::seed(&m, &field(&c.passphrase)))
            .map(|_| ()),
        KeyCheck::WordList => bip39::WordList::new(c.words.clone().unwrap_or_default(), ' ').map(|_| ()),
        KeyCheck::Slip10 => slip10::derive(&bytes(&field(&c.seed)), &parsed()?).map(|_| ()),
        KeyCheck::Bip32 => bip32::derive(&bytes(&field(&c.seed)), &parsed()?).map(|_| ()),
        KeyCheck::Bip32Public => {
            let mut vk = ecdsa::secp256k1::VerifyingKey::from_bytes(&bytes(&field(&c.verifying_key))).unwrap();
            let mut cc: [u8; 32] = bytes(&field(&c.chain_code)).try_into().unwrap();
            for index in parsed()? {
                (vk, cc) = bip32::public_child(&vk, &cc, index)?;
            }
            Ok(())
        }
        KeyCheck::IcarusPublic => {
            let mut vk = ed25519::VerifyingKey::from_bytes(&bytes(&field(&c.verifying_key))).unwrap();
            let mut cc: [u8; 32] = bytes(&field(&c.chain_code)).try_into().unwrap();
            for index in parsed()? {
                (vk, cc) = icarus::public_child(&vk, &cc, index)?;
            }
            Ok(())
        }
    }
}

/// Every `keyRefusals` row is refused with its whole error.
#[test]
fn key_derivation_refusals() {
    let v: SigningVectors = load("signing_v2.json");
    let n = run(&v.key_refusals, |c| match key_call(c) {
        Ok(()) => Err(format!("{:?} {}: accepted, expected {:?}", c.check, c.name, c.error)),
        Err(e) if e == c.error => Ok(()),
        Err(e) => Err(format!("{:?} {}: expected {:?}, got {e:?}", c.check, c.name, c.error)),
    });
    assert_eq!(n, 23, "key refusal rows");
}

/// The coverage gate (conformance.md section 6) for `KeyError`: every kind of the schema has a `keyRefusals` row, but
/// `InvalidPath`, which has `paths` rows. The SDK's `KeyError` is generated with those kinds, so a kind added to the
/// schema is a variant here, and needs a row.
#[test]
fn every_key_error_kind_has_a_row() {
    let v: SigningVectors = load("signing_v2.json");
    for kind in KeyErrorKind::ALL.into_iter().filter(|k| *k != KeyErrorKind::InvalidPath) {
        assert!(v.key_refusals.iter().any(|c| c.error.kind() == kind), "no keyRefusals row pins {kind:?}");
    }
    assert!(
        v.paths
            .iter()
            .any(|c| !matches!(c.result, dilf4s_core::generated::signing_vectors::PathResult::PathIndices(_))),
        "the paths rows pin InvalidPath"
    );
}

/// EIP-2333's published test cases: each seed's master key, and its child at the case's index.
#[test]
fn eip2333_test_cases() {
    let v: SigningVectors = load("signing_v2.json");
    assert_eq!(v.eip2333.cases.len(), 4, "EIP-2333's test cases 0 to 3");
    for (i, c) in v.eip2333.cases.iter().enumerate() {
        let master = bls::derive_master_sk(&bytes(&c.seed)).unwrap();
        assert_eq!(hex::encode(master.as_bytes()), c.master_key, "test case {i}: master key");
        let child = bls::derive_child_sk(&master, c.child_index).unwrap();
        assert_eq!(hex::encode(child.as_bytes()), c.child_key, "test case {i}: child key");
    }
}

/// A seed shorter than 32 bytes is refused with its whole error. A child index outside [0, 2^32) is not a `u32`, so
/// this SDK cannot be given one: each such row is accounted for by its index and its recorded refusal, as an exact set.
#[test]
fn eip2333_refusals() {
    let v: SigningVectors = load("signing_v2.json");
    assert_eq!(v.eip2333.master_refusals.len(), 2, "master-key refusals");
    for r in &v.eip2333.master_refusals {
        assert_eq!(bls::derive_master_sk(&bytes(&r.seed)).err(), Some(r.error.clone()), "{}", r.name);
    }
    let unrepresentable: Vec<(i64, CryptoError)> =
        v.eip2333.child_refusals.iter().map(|r| (r.child_index, r.error.clone())).collect();
    let index_refusal = CryptoError::InvalidKey { reason: dilf4s_signing::CryptoKeyReason::Eip2333Index };
    assert_eq!(
        unrepresentable,
        [(-1, index_refusal.clone()), (1 << 32, index_refusal.clone()), ((1 << 53) - 1, index_refusal)],
        "the child refusals, all 3 of them, none of whose indices is a u32"
    );
    assert!(v.eip2333.child_refusals.iter().all(|r| u32::try_from(r.child_index).is_err()));
}
