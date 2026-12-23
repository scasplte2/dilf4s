//! The native BN254 arithmetic (arkworks) against the SP1 guest's crate, `substrate-bn`: every operation of `zk` and
//! Groth16 on constructed inputs, each result compared whole, outputs and typed refusals alike.
//!
//! The [`reference`] side is `docs/specs/zk.md` sections 1 and 2 written again on `substrate-bn`, from the spec's order of
//! checks and not from `src/zk`, so it also checks that order. Each class of inputs states the outcome it must have
//! wherever that is known without either backend, and its exact number of cases. The inputs are the same in every run.

#![allow(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::panic_in_result_fn,
    clippy::arithmetic_side_effects,
    clippy::many_single_char_names,
    clippy::indexing_slicing,
    clippy::std_instead_of_alloc,
    clippy::std_instead_of_core,
    reason = "tests fail by panicking, and run with std"
)]

use ark_bn254::{Fq, Fq2, Fr, G1Affine, G1Projective, G2Affine, G2Projective};
use ark_ec::{AffineRepr, CurveGroup, PrimeGroup};
use ark_ff::{AdditiveGroup, BigInteger, Field, PrimeField, Zero};
use dilf4s_proofs::zk::groth16::{
    Groth16Coordinate, Groth16Error, Groth16InvalidReason, Groth16KeyPoint, Groth16MalformedReason, Groth16ProofPoint,
    Groth16Subject, VerifyingKey, verify,
};
use dilf4s_proofs::zk::{self, ZkCoordinate, ZkEncoding, ZkError, ZkGroup, ZkMalformedReason, ZkPointReason};

/// zk.md sections 1 and 2 on `substrate-bn`.
mod reference {
    use ark_ff::PrimeField;
    use bn::{AffineG1, AffineG2, Fq, Fq2, Fr, G1, G2, Group, GroupError, Gt, pairing_batch};

    use super::{
        Groth16Coordinate, Groth16Error, Groth16InvalidReason, Groth16KeyPoint, Groth16MalformedReason,
        Groth16ProofPoint, Groth16Subject, Key, ZkCoordinate, ZkEncoding, ZkError, ZkGroup, invalid, key_identity,
        malformed, non_canonical, off_curve, width, wrong_width,
    };

    fn coordinate(bytes: &[u8], coordinate: ZkCoordinate) -> Result<Fq, ZkError> {
        Fq::from_slice(bytes).map_err(|_| non_canonical(coordinate))
    }

    fn g1(b: &[u8]) -> Result<G1, ZkError> {
        let (x, y) = (coordinate(&b[..32], ZkCoordinate::G1X)?, coordinate(&b[32..], ZkCoordinate::G1Y)?);
        if b.iter().all(|b| *b == 0) {
            return Ok(G1::zero());
        }
        AffineG1::new(x, y).map(G1::from).map_err(|_| off_curve(ZkGroup::G1))
    }

    fn g2(b: &[u8]) -> Result<G2, ZkError> {
        let xi = coordinate(&b[..32], ZkCoordinate::G2XImag)?;
        let xr = coordinate(&b[32..64], ZkCoordinate::G2XReal)?;
        let yi = coordinate(&b[64..96], ZkCoordinate::G2YImag)?;
        let yr = coordinate(&b[96..], ZkCoordinate::G2YReal)?;
        if b.iter().all(|b| *b == 0) {
            return Ok(G2::zero());
        }
        AffineG2::new(Fq2::new(xr, xi), Fq2::new(yr, yi)).map(G2::from).map_err(|e| match e {
            GroupError::NotOnCurve => off_curve(ZkGroup::G2),
            GroupError::NotInSubgroup => super::not_in_subgroup(),
        })
    }

    fn encode(p: G1) -> [u8; 64] {
        let mut out = [0; 64];
        if let Some(a) = AffineG1::from_jacobian(p) {
            a.x().to_big_endian(&mut out[..32]).unwrap();
            a.y().to_big_endian(&mut out[32..]).unwrap();
        }
        out
    }

    fn one(pairs: &[(G1, G2)]) -> bool {
        pairing_batch(pairs) == Gt::one()
    }

    pub fn add(a: &[u8], b: &[u8]) -> Result<[u8; 64], ZkError> {
        width(ZkEncoding::G1Point, 64, a)?;
        width(ZkEncoding::G1Point, 64, b)?;
        let a = g1(a)?;
        Ok(encode(a + g1(b)?))
    }

    pub fn mul(p: &[u8], k: &[u8]) -> Result<[u8; 64], ZkError> {
        width(ZkEncoding::G1Point, 64, p)?;
        width(ZkEncoding::Scalar, 32, k)?;
        let p = g1(p)?;
        // k mod r, by the crate's 512-bit reduction
        let mut wide = [0; 64];
        wide[32..].copy_from_slice(k);
        Ok(encode(p * Fr::interpret(&wide)))
    }

    pub fn pairing(pairs: &[(&[u8], &[u8])]) -> Result<bool, ZkError> {
        for (p, q) in pairs {
            width(ZkEncoding::G1Point, 64, p)?;
            width(ZkEncoding::G2Point, 128, q)?;
        }
        let points = pairs.iter().map(|(p, q)| Ok((g1(p)?, g2(q)?))).collect::<Result<Vec<_>, ZkError>>()?;
        Ok(one(&points))
    }

    fn curve(e: ZkError) -> Groth16Error {
        match e {
            ZkError::Malformed { reason } => malformed(Groth16MalformedReason::Curve { reason }),
            ZkError::InvalidPoint { reason } => invalid(Groth16InvalidReason::Curve { reason }),
        }
    }

    /// The key: its points' widths, in field order, that `IC` is not empty, then each point valid and finite, in field
    /// order; then the proof, in zk.md section 2's order.
    pub fn groth16(key: &Key, proof: &[u8], inputs: &[[u8; 32]]) -> Result<(), Groth16Error> {
        let sized = |subject, index, expected, bytes: &[u8]| {
            let actual = u64::try_from(bytes.len()).unwrap();
            if actual == expected { Ok(()) } else { Err(wrong_width(subject, index, expected, actual)) }
        };
        sized(Groth16Subject::Alpha, None, 64, &key.alpha)?;
        sized(Groth16Subject::Beta, None, 128, &key.beta)?;
        sized(Groth16Subject::Gamma, None, 128, &key.gamma)?;
        sized(Groth16Subject::Delta, None, 128, &key.delta)?;
        for (i, bytes) in (0u64..).zip(&key.ic) {
            sized(Groth16Subject::Ic, Some(i), 64, bytes)?;
        }
        if key.ic.is_empty() {
            return Err(malformed(Groth16MalformedReason::EmptyIc));
        }
        let finite = |bytes: &[u8], point, index| {
            if bytes.iter().all(|b| *b == 0) { Err(key_identity(point, index)) } else { Ok(()) }
        };
        let alpha = g1(&key.alpha).map_err(curve)?;
        finite(&key.alpha, Groth16KeyPoint::Alpha, None)?;
        let mut g2s = Vec::new();
        for (bytes, point) in [
            (&key.beta, Groth16KeyPoint::Beta),
            (&key.gamma, Groth16KeyPoint::Gamma),
            (&key.delta, Groth16KeyPoint::Delta),
        ] {
            g2s.push(g2(bytes).map_err(curve)?);
            finite(bytes, point, None)?;
        }
        let mut ic = Vec::new();
        for (i, bytes) in (0u64..).zip(&key.ic) {
            ic.push(g1(bytes).map_err(curve)?);
            finite(bytes, Groth16KeyPoint::Ic, Some(i))?;
        }
        sized(Groth16Subject::Proof, None, 256, proof)?;
        let (a, b, c) = (&proof[..64], &proof[64..192], &proof[192..]);
        for (bytes, point) in [(a, Groth16ProofPoint::A), (b, Groth16ProofPoint::B), (c, Groth16ProofPoint::C)] {
            if bytes.iter().all(|b| *b == 0) {
                return Err(invalid(Groth16InvalidReason::Identity { point }));
            }
        }
        for (bytes, coordinate) in [(&a[..32], Groth16Coordinate::AX), (&a[32..], Groth16Coordinate::AY)] {
            Fq::from_slice(bytes).map_err(|_| malformed(Groth16MalformedReason::NonCanonical { coordinate }))?;
        }
        let (expected, actual) = (u64::try_from(key.ic.len()).unwrap() - 1, u64::try_from(inputs.len()).unwrap());
        if expected != actual {
            return Err(malformed(Groth16MalformedReason::InputCount { expected, actual }));
        }
        let mut scalars = Vec::new();
        for (index, x) in (0u64..).zip(inputs) {
            // the crate's `Fr::from_slice` reduces a scalar at or past `r` where its `Fq::from_slice` refuses
            if *x >= super::near(ark_bn254::Fr::MODULUS, 0) {
                return Err(invalid(Groth16InvalidReason::InputNotInField { index }));
            }
            scalars.push(Fr::from_slice(x).unwrap());
        }
        let (a, b, c) = (g1(a).map_err(curve)?, g2(b).map_err(curve)?, g1(c).map_err(curve)?);
        let l = scalars.iter().zip(&ic[1..]).fold(ic[0], |l, (x, p)| l + *p * *x);
        if one(&[(-a, b), (alpha, g2s[0]), (l, g2s[1]), (c, g2s[2])]) {
            Ok(())
        } else {
            Err(Groth16Error::PairingCheckFailed)
        }
    }
}

fn non_canonical(coordinate: ZkCoordinate) -> ZkError {
    ZkError::Malformed { reason: ZkMalformedReason::NonCanonical { coordinate } }
}

fn off_curve(group: ZkGroup) -> ZkError {
    ZkError::InvalidPoint { reason: ZkPointReason::NotOnCurve { group } }
}

fn not_in_subgroup() -> ZkError {
    ZkError::InvalidPoint { reason: ZkPointReason::NotInSubgroup }
}

fn width(encoding: ZkEncoding, expected: u64, bytes: &[u8]) -> Result<(), ZkError> {
    let actual = u64::try_from(bytes.len()).unwrap();
    if actual == expected {
        Ok(())
    } else {
        Err(ZkError::Malformed { reason: ZkMalformedReason::Width { encoding, expected, actual } })
    }
}

fn malformed(reason: Groth16MalformedReason) -> Groth16Error {
    Groth16Error::Malformed { reason }
}

fn invalid(reason: Groth16InvalidReason) -> Groth16Error {
    Groth16Error::InvalidProof { reason }
}

/// Stated here, not by the crate's own function for it, which the refusals compared with it come from.
fn wrong_width(subject: Groth16Subject, index: Option<u64>, expected: u64, actual: u64) -> Groth16Error {
    malformed(Groth16MalformedReason::Width { subject, index, expected, actual })
}

fn key_identity(point: Groth16KeyPoint, index: Option<u64>) -> Groth16Error {
    malformed(Groth16MalformedReason::KeyIdentity { point, index })
}

/// The inputs' source: SHA-256 of a class's name and a counter, so a class's inputs do not depend on another's.
struct Draw {
    class: &'static str,
    counter: u64,
}

impl Draw {
    fn of(class: &'static str) -> Self {
        Self { class, counter: 0 }
    }

    fn bytes(&mut self) -> [u8; 32] {
        use dilf4s_core::hash::{Hasher, Sha256};
        self.counter += 1;
        Sha256::hash_parts(&[self.class.as_bytes(), &self.counter.to_be_bytes()])
    }

    fn fr(&mut self) -> Fr {
        Fr::from_be_bytes_mod_order(&self.bytes())
    }

    fn fq(&mut self) -> Fq {
        Fq::from_be_bytes_mod_order(&self.bytes())
    }

    fn g1(&mut self) -> G1Affine {
        g1(self.fr())
    }

    fn g2(&mut self) -> G2Affine {
        g2(self.fr())
    }

    /// A point of the whole twist, whose order is `r` times the cofactor: almost never in the subgroup.
    fn twist(&mut self) -> G2Affine {
        loop {
            let (x, greatest) = (Fq2::new(self.fq(), self.fq()), self.bytes()[0] & 1 == 1);
            if let Some(p) = G2Affine::get_point_from_x_unchecked(x, greatest) {
                return p;
            }
        }
    }
}

fn g1(k: Fr) -> G1Affine {
    (G1Projective::generator() * k).into_affine()
}

fn g2(k: Fr) -> G2Affine {
    (G2Projective::generator() * k).into_affine()
}

fn word(x: impl PrimeField) -> [u8; 32] {
    x.into_bigint().to_bytes_be().try_into().unwrap()
}

fn e1(p: G1Affine) -> Vec<u8> {
    p.xy().map_or_else(|| vec![0; 64], |(x, y)| [word(x), word(y)].concat())
}

fn e2(p: G2Affine) -> Vec<u8> {
    p.xy().map_or_else(|| vec![0; 128], |(x, y)| [word(x.c1), word(x.c0), word(y.c1), word(y.c0)].concat())
}

/// `n + delta`, 32 bytes big-endian, for `n` a modulus.
fn near(n: impl BigInteger, delta: i8) -> [u8; 32] {
    let one = num_bigint::BigUint::from(1u8);
    let n = num_bigint::BigUint::from_bytes_be(&n.to_bytes_be());
    let n = match delta {
        -1 => n - one,
        0 => n,
        _ => n + one,
    };
    n.to_bytes_be().try_into().unwrap()
}

/// Both backends' outcome for a pairing, which must be the same.
fn pairing(pairs: &[(Vec<u8>, Vec<u8>)], what: &str) -> Result<bool, ZkError> {
    let pairs: Vec<(&[u8], &[u8])> = pairs.iter().map(|(p, q)| (p.as_slice(), q.as_slice())).collect();
    let native = zk::pairing(&pairs);
    assert_eq!(native, reference::pairing(&pairs), "{what}");
    native
}

#[test]
fn additions() {
    let mut d = Draw::of("additions");
    let mut cases = 0;
    let mut check = |a: &[u8], b: &[u8], expected: Result<G1Affine, ZkError>, what: &str| {
        let native = zk::add(a, b);
        assert_eq!(native, reference::add(a, b), "{what}");
        assert_eq!(native.map(|p| p.to_vec()), expected.map(e1), "{what}");
        cases += 1;
    };
    let o = G1Affine::zero();
    for _ in 0..16 {
        let (j, k) = (d.fr(), d.fr());
        let (p, q) = (g1(j), g1(k));
        check(&e1(p), &e1(q), Ok(g1(j + k)), "two points");
        check(&e1(p), &e1(p), Ok(g1(j.double())), "a point and itself");
        check(&e1(p), &e1(-p), Ok(o), "a point and its negation");
        check(&e1(p), &e1(o), Ok(p), "a point and the identity");
        check(&e1(o), &e1(p), Ok(p), "the identity and a point");
    }
    check(&e1(o), &e1(o), Ok(o), "two identities");
    let (p, off) = (e1(d.g1()), [word(d.fq()), word(d.fq())].concat());
    let long = [p.as_slice(), &[0]].concat();
    let wide = |bytes: &[u8]| width(ZkEncoding::G1Point, 64, bytes).map(|()| o);
    check(&off, &p, Err(off_curve(ZkGroup::G1)), "the first off the curve");
    check(&p, &off, Err(off_curve(ZkGroup::G1)), "the second off the curve");
    check(&p[..63], &off, wide(&p[..63]), "the first short, the second off the curve");
    check(&off, &long, wide(&long), "the first off the curve, the second long");
    assert_eq!(cases, 85);
}

#[test]
fn multiplications() {
    let mut d = Draw::of("multiplications");
    let mut cases = 0;
    let mut check = |p: &[u8], k: &[u8], expected: Result<G1Affine, ZkError>, what: &str| {
        let native = zk::mul(p, k);
        assert_eq!(native, reference::mul(p, k), "{what}");
        assert_eq!(native.map(|p| p.to_vec()), expected.map(e1), "{what}");
        cases += 1;
    };
    let o = G1Affine::zero();
    let mut scalars = vec![[0; 32], [0xff; 32], near(Fr::MODULUS, -1), near(Fr::MODULUS, 0), near(Fr::MODULUS, 1)];
    // each bit alone in every seventh place, the limbs' edges, and scalars of any 256 bits
    for bit in (0..256).step_by(7).chain([63, 64, 127, 128, 191, 192, 255]) {
        let mut k = [0; 32];
        k[31 - bit / 8] = 1 << (bit % 8);
        scalars.push(k);
    }
    scalars.extend((0..16).map(|_| d.bytes()));
    for k in &scalars {
        let j = d.fr();
        check(&e1(g1(j)), k, Ok(g1(j * Fr::from_be_bytes_mod_order(k))), "a point and a scalar");
    }
    let (off, k) = ([word(d.fq()), word(d.fq())].concat(), d.bytes());
    check(&e1(o), &k, Ok(o), "the identity");
    check(&off, &k, Err(off_curve(ZkGroup::G1)), "a point off the curve");
    check(&off[..63], &k[..31], width(ZkEncoding::G1Point, 64, &off[..63]).map(|()| o), "both short");
    check(&off, &k[..31], width(ZkEncoding::Scalar, 32, &k[..31]).map(|()| o), "a short scalar, off the curve");
    assert_eq!(cases, 69);
}

/// Each coordinate of a pair in turn replaced by a value at or past `p`, or below it and so off the curve; then single
/// bits flipped, whose outcome is only that the backends agree and refuse.
#[test]
fn coordinates() {
    let mut d = Draw::of("coordinates");
    let p = Fq::MODULUS;
    let names = [
        ZkCoordinate::G1X,
        ZkCoordinate::G1Y,
        ZkCoordinate::G2XImag,
        ZkCoordinate::G2XReal,
        ZkCoordinate::G2YImag,
        ZkCoordinate::G2YReal,
    ];
    let mut cases = 0;
    for (i, name) in names.into_iter().enumerate() {
        let group = if i < 2 { ZkGroup::G1 } else { ZkGroup::G2 };
        for (value, expected) in [
            ([0; 32], off_curve(group)),
            (near(p, -1), off_curve(group)),
            (word(d.fq()), off_curve(group)),
            (near(p, 0), non_canonical(name)),
            (near(p, 1), non_canonical(name)),
            ([0xff; 32], non_canonical(name)),
        ] {
            let mut pair = [e1(d.g1()), e2(d.g2())].concat();
            pair[i * 32..(i + 1) * 32].copy_from_slice(&value);
            let (p, q) = pair.split_at(64);
            assert_eq!(pairing(&[(p.to_vec(), q.to_vec())], "a coordinate replaced"), Err(expected), "{name:?}");
            cases += 1;
        }
    }
    assert_eq!(cases, 36);
    let (mut malformed, mut off) = (0, 0);
    for bit in (0..1536).step_by(17) {
        let mut pair = [e1(d.g1()), e2(d.g2())].concat();
        pair[bit / 8] ^= 0x80 >> (bit % 8);
        let (p, q) = pair.split_at(64);
        match pairing(&[(p.to_vec(), q.to_vec())], "a bit flipped") {
            Err(ZkError::Malformed { .. }) => malformed += 1,
            Err(ZkError::InvalidPoint { .. }) => off += 1,
            Ok(value) => panic!("bit {bit} flipped still gives two points, and {value}"),
        }
    }
    assert_eq!((malformed, off), (1, 90), "a coordinate past `p`, and points off their curves");
}

/// Points of the twist outside the subgroup. arkworks tests membership by an endomorphism and substrate-bn by
/// multiplying by `r`; the points of small order, alone and added to a point of the subgroup, are where a wrong test would
/// most likely pass one.
#[test]
fn twist_points() {
    let mut d = Draw::of("twist points");
    // the twist's order is r (2p - r), and these are the cofactor's three smallest primes
    let big = |n: &[u8]| num_bigint::BigUint::from_bytes_be(n);
    let cofactor = big(&Fq::MODULUS.to_bytes_be()) * 2u8 - big(&Fr::MODULUS.to_bytes_be());
    let times = |q: G2Affine, n: &num_bigint::BigUint| q.mul_bigint(n.to_u64_digits()).into_affine();
    let p = e1(d.g1());
    let mut cases = 0;
    let mut refused = |q: G2Affine, what: &str| {
        cases += 1;
        assert!(!q.is_zero() && q.is_on_curve(), "{what}: a finite point of the twist");
        assert_eq!(pairing(&[(p.clone(), e2(q))], what), Err(not_in_subgroup()), "{what}");
    };
    for _ in 0..12 {
        refused(d.twist(), "any point of the twist");
        refused(times(d.twist(), &big(&Fr::MODULUS.to_bytes_be())), "a point of the cofactor's order");
    }
    for prime in [10_069u64, 5_864_401, 1_875_725_156_269] {
        assert_eq!(&cofactor % prime, num_bigint::BigUint::ZERO, "{prime} divides the cofactor");
        let clear = big(&Fr::MODULUS.to_bytes_be()) * (&cofactor / prime);
        for _ in 0..4 {
            let small = times(d.twist(), &clear);
            assert!(small.mul_bigint([prime]).is_zero(), "of order {prime}");
            refused(small, "a point of small order");
            refused((small + d.g2()).into_affine(), "a point of small order added to one of the subgroup");
        }
    }
    // cleared of the cofactor, a point of the twist is one of the subgroup
    for _ in 0..4 {
        cases += 1;
        let q = times(d.twist(), &cofactor);
        assert_eq!(pairing(&[(p.clone(), e2(q))], "a cleared point"), Ok(false));
    }
    assert_eq!(cases, 52);
}

#[test]
fn pairings() {
    let mut d = Draw::of("pairings");
    let mut cases = 0;
    let mut pairing = |pairs: &[(Vec<u8>, Vec<u8>)], what: &str| {
        cases += 1;
        pairing(pairs, what)
    };
    let (o1, o2) = (e1(G1Affine::zero()), e2(G2Affine::zero()));
    // e(aG, bH) e(-abG, H) = 1, and not with ab one off
    for _ in 0..8 {
        let (a, b) = (d.fr(), d.fr());
        for (c, holds) in [(a * b, true), (a * b + Fr::ONE, false)] {
            let pairs = [(e1(g1(a)), e2(g2(b))), (e1(g1(-c)), e2(g2(Fr::ONE)))];
            assert_eq!(pairing(&pairs, "two pairs"), Ok(holds));
        }
    }
    // products of n pairs, n past the four that arkworks multiplies together, with an identity on each side among them
    for n in [1u8, 3, 4, 5, 9] {
        let scalars: Vec<(Fr, Fr)> = (0..n).map(|_| (d.fr(), d.fr())).collect();
        let sum: Fr = scalars.iter().map(|(a, b)| *a * b).sum();
        let mut pairs: Vec<_> = scalars.iter().map(|(a, b)| (e1(g1(*a)), e2(g2(*b)))).collect();
        assert_eq!(pairing(&pairs, "pairs"), Ok(false), "{n} pairs");
        pairs.insert(0, (o1.clone(), e2(d.g2())));
        pairs.push((e1(d.g1()), o2.clone()));
        pairs.push((e1(g1(-sum)), e2(g2(Fr::ONE))));
        assert_eq!(pairing(&pairs, "pairs and their inverse"), Ok(true), "{n} pairs");
    }
    // the identity: a pair with one is worth one, whatever its other point, which is still checked
    let (p, q, twist) = (e1(d.g1()), e2(d.g2()), e2(d.twist()));
    let off = [word(d.fq()), word(d.fq())].concat();
    for (pairs, expected) in [
        (vec![], Ok(true)),
        (vec![(o1.clone(), o2.clone())], Ok(true)),
        (vec![(p.clone(), o2.clone())], Ok(true)),
        (vec![(o1.clone(), q.clone())], Ok(true)),
        (vec![(p.clone(), o2.clone()), (p.clone(), q.clone())], Ok(false)),
        (vec![(o1.clone(), twist.clone())], Err(not_in_subgroup())),
        (vec![(off.clone(), o2.clone())], Err(off_curve(ZkGroup::G1))),
        // the first fault in order: every width, then each point whole
        (vec![(p.clone(), twist.clone()), (off.clone(), q.clone())], Err(not_in_subgroup())),
        (vec![(off.clone(), twist)], Err(off_curve(ZkGroup::G1))),
        (vec![(off, q.clone()), (p, q[..127].to_vec())], width(ZkEncoding::G2Point, 128, &q[..127]).map(|()| true)),
    ] {
        assert_eq!(pairing(&pairs, "identities and faults"), expected);
    }
    assert_eq!(cases, 36);
}

/// A Groth16 key's points, of any width.
#[derive(Clone)]
struct Key {
    alpha: Vec<u8>,
    beta: Vec<u8>,
    gamma: Vec<u8>,
    delta: Vec<u8>,
    ic: Vec<Vec<u8>>,
}

/// Both backends' outcome of building the key and verifying the proof, which must be the same.
fn groth16(key: &Key, proof: &[u8], inputs: &[[u8; 32]], what: &str) -> Result<(), Groth16Error> {
    let native = VerifyingKey::from_slices(&key.alpha, &key.beta, &key.gamma, &key.delta, &key.ic)
        .and_then(|vk| verify(&vk, proof, inputs));
    assert_eq!(native, reference::groth16(key, proof, inputs), "{what}");
    native
}

/// Keys whose discrete logarithms are known, so a proof can be made for any inputs; then a key and proof spoiled in one
/// place, and in two whose refusals differ, where the first in zk.md section 2's order is the refusal.
#[test]
#[allow(clippy::too_many_lines, reason = "one key and one proof, and tables of what spoils them")]
fn groth16_proofs() {
    let mut d = Draw::of("groth16");
    let mut cases = 0;
    let mut check = |key: &Key, proof: &[u8], inputs: &[[u8; 32]], expected: Result<(), Groth16Error>, what: &str| {
        assert_eq!(groth16(key, proof, inputs, what), expected, "{what}");
        cases += 1;
    };
    // from no public input to three: a proof that holds, then its inputs, C and A each changed
    for n in 0..4u8 {
        let (alpha, beta, gamma, delta) = (d.fr(), d.fr(), d.fr(), d.fr());
        let ic: Vec<Fr> = (0..=n).map(|_| d.fr()).collect();
        let x: Vec<Fr> = (0..n).map(|_| d.fr()).collect();
        let key = Key {
            alpha: e1(g1(alpha)),
            beta: e2(g2(beta)),
            gamma: e2(g2(gamma)),
            delta: e2(g2(delta)),
            ic: ic.iter().map(|k| e1(g1(*k))).collect(),
        };
        let l = x.iter().zip(&ic[1..]).fold(ic[0], |l, (x, k)| l + *x * k);
        let (a, b) = (d.fr(), d.fr());
        let c = (a * b - alpha * beta - l * gamma) * delta.inverse().unwrap();
        let proof = |a: Fr, b: Fr, c: Fr| [e1(g1(a)), e2(g2(b)), e1(g1(c))].concat();
        let (good, inputs) = (proof(a, b, c), x.iter().map(|x| word(*x)).collect::<Vec<_>>());
        let failed = || Err(Groth16Error::PairingCheckFailed);
        check(&key, &good, &inputs, Ok(()), "a proof that holds");
        check(&key, &proof(a, b, c + Fr::ONE), &inputs, failed(), "another C");
        check(&key, &proof(-a, b, c), &inputs, failed(), "A negated");
        if let Some((last, rest)) = x.split_last() {
            let other: Vec<_> = rest.iter().chain([&(*last + Fr::ONE)]).map(|x| word(*x)).collect();
            check(&key, &good, &other, failed(), "another input");
        }
        if n != 2 {
            continue;
        }
        // one fault at a time, in the order they are met
        let spoiled = |at: usize, bytes: &[u8]| {
            let mut proof = good.clone();
            proof[at..at + bytes.len()].copy_from_slice(bytes);
            proof
        };
        let p = near(Fq::MODULUS, 0);
        let (random, twist) = (word(d.fq()), e2(d.twist()));
        let identity = |point| Err(invalid(Groth16InvalidReason::Identity { point }));
        let a_faulty = |coordinate| Err(malformed(Groth16MalformedReason::NonCanonical { coordinate }));
        let malformed_point = |coordinate| {
            Err(malformed(Groth16MalformedReason::Curve { reason: ZkMalformedReason::NonCanonical { coordinate } }))
        };
        let invalid_point = |reason| Err(invalid(Groth16InvalidReason::Curve { reason }));
        let off = |group| invalid_point(ZkPointReason::NotOnCurve { group });
        for (proof, expected, what) in [
            (
                good[..255].to_vec(),
                Err(Groth16Error::Malformed {
                    reason: Groth16MalformedReason::Width {
                        subject: Groth16Subject::Proof,
                        index: None,
                        expected: 256,
                        actual: 255,
                    },
                }),
                "a short proof",
            ),
            (spoiled(0, &[0; 64]), identity(Groth16ProofPoint::A), "A the identity"),
            (spoiled(64, &[0; 128]), identity(Groth16ProofPoint::B), "B the identity"),
            (spoiled(192, &[0; 64]), identity(Groth16ProofPoint::C), "C the identity"),
            (spoiled(0, &p), a_faulty(Groth16Coordinate::AX), "A's x at p"),
            (spoiled(32, &p), a_faulty(Groth16Coordinate::AY), "A's y at p"),
            (spoiled(0, &random), off(ZkGroup::G1), "A off the curve"),
            (spoiled(64, &p), malformed_point(ZkCoordinate::G2XImag), "B's x at p"),
            (spoiled(160, &p), malformed_point(ZkCoordinate::G2YReal), "B's y at p"),
            (spoiled(64, &random), off(ZkGroup::G2), "B off the twist"),
            (spoiled(64, &twist), invalid_point(ZkPointReason::NotInSubgroup), "B outside the subgroup"),
            (spoiled(192, &p), malformed_point(ZkCoordinate::G1X), "C's x at p"),
            (spoiled(224, &random), off(ZkGroup::G1), "C off the curve"),
        ] {
            check(&key, &proof, &inputs, expected, what);
        }
        let count = |actual| Err(malformed(Groth16MalformedReason::InputCount { expected: 2, actual }));
        check(&key, &good, &inputs[..1], count(1), "an input too few");
        check(&key, &good, &[inputs[0], inputs[1], inputs[0]], count(3), "an input too many");
        let not_in_field = |index| Err(invalid(Groth16InvalidReason::InputNotInField { index }));
        check(&key, &good, &[near(Fr::MODULUS, 0), inputs[1]], not_in_field(0), "the first input r");
        check(&key, &good, &[inputs[0], [0xff; 32]], not_in_field(1), "the second input past r");
        check(&key, &good, &[near(Fr::MODULUS, -1), inputs[1]], failed(), "the first input r - 1");
        for (key, expected, what) in [
            (Key { alpha: vec![0; 64], ..key.clone() }, Err(key_identity(Groth16KeyPoint::Alpha, None)), "alpha"),
            (Key { gamma: vec![0; 128], ..key.clone() }, Err(key_identity(Groth16KeyPoint::Gamma, None)), "gamma"),
            (Key { delta: twist.clone(), ..key.clone() }, invalid_point(ZkPointReason::NotInSubgroup), "delta"),
            (
                Key { ic: vec![key.ic[0].clone(), vec![0; 64], key.ic[2].clone()], ..key.clone() },
                Err(key_identity(Groth16KeyPoint::Ic, Some(1))),
                "IC_1",
            ),
        ] {
            check(&key, &good, &inputs, expected, what);
        }

        // two faults of the proof or its inputs, each pair across a boundary of the order or within a step
        let both = |faults: &[(usize, &[u8])]| {
            let mut proof = good.clone();
            for (at, bytes) in faults {
                proof[*at..*at + bytes.len()].copy_from_slice(bytes);
            }
            proof
        };
        let (o1, o2) = ([0u8; 64], [0u8; 128]);
        let (few, r) = (&inputs[..1], near(Fr::MODULUS, 0));
        let short_identity = both(&[(0, &o1)])[..255].to_vec();
        for (proof, inputs, expected, what) in [
            (
                short_identity,
                &inputs[..],
                Err(wrong_width(Groth16Subject::Proof, None, 256, 255)),
                "a short proof, A the identity",
            ),
            (both(&[(0, &o1), (64, &o2)]), &inputs, identity(Groth16ProofPoint::A), "A and B the identity"),
            (both(&[(64, &o2), (192, &o1)]), &inputs, identity(Groth16ProofPoint::B), "B and C the identity"),
            (both(&[(0, &p), (192, &o1)]), &inputs, identity(Groth16ProofPoint::C), "A's x at p, C the identity"),
            (both(&[(0, &p), (32, &p)]), &inputs, a_faulty(Groth16Coordinate::AX), "A's x and y at p"),
            (both(&[(32, &p)]), few, a_faulty(Groth16Coordinate::AY), "A's y at p, an input too few"),
            (good.clone(), &[r][..], count(1), "an input too few, and it r"),
            (good.clone(), &[r, r], not_in_field(0), "both inputs r"),
            (both(&[(0, &random)]), &[inputs[0], r], not_in_field(1), "A off the curve, an input r"),
            (both(&[(64, &p)]), &[r, inputs[1]], not_in_field(0), "B's x at p, an input r"),
            (both(&[(0, &random), (64, &p)]), &inputs, off(ZkGroup::G1), "A off the curve, B's x at p"),
            (
                both(&[(64, &random), (160, &p)]),
                &inputs,
                malformed_point(ZkCoordinate::G2YReal),
                "B off the twist by its x, its y at p",
            ),
            (both(&[(64, &random), (192, &p)]), &inputs, off(ZkGroup::G2), "B off the twist, C's x at p"),
            (
                both(&[(64, &twist), (224, &random)]),
                &inputs,
                invalid_point(ZkPointReason::NotInSubgroup),
                "B outside the subgroup, C off the curve",
            ),
            (
                both(&[(192, &random), (224, &p)]),
                &inputs,
                malformed_point(ZkCoordinate::G1Y),
                "C off the curve by its x, its y at p",
            ),
        ] {
            check(&key, &proof, inputs, expected, what);
        }

        // the key: each width, `IC` empty, and two faults, a proof's or an input's after every one of the key's
        let short = |n: usize| vec![0u8; n];
        let ic = |i: usize, bytes: Vec<u8>| {
            let mut ic = key.ic.clone();
            ic[i] = bytes;
            ic
        };
        let off_g1 = [word(d.fq()), random].concat();
        let sized = |subject, index, expected, actual| Err(wrong_width(subject, index, expected, actual));
        let zero = |point, index| Err(key_identity(point, index));
        for (key, expected, what) in [
            (Key { alpha: short(63), ..key.clone() }, sized(Groth16Subject::Alpha, None, 64, 63), "alpha short"),
            (Key { beta: short(129), ..key.clone() }, sized(Groth16Subject::Beta, None, 128, 129), "beta long"),
            (Key { gamma: short(64), ..key.clone() }, sized(Groth16Subject::Gamma, None, 128, 64), "gamma half"),
            (Key { delta: short(0), ..key.clone() }, sized(Groth16Subject::Delta, None, 128, 0), "delta empty"),
            (Key { ic: ic(2, short(65)), ..key.clone() }, sized(Groth16Subject::Ic, Some(2), 64, 65), "IC_2 long"),
            (Key { ic: vec![], ..key.clone() }, Err(malformed(Groth16MalformedReason::EmptyIc)), "IC empty"),
            (
                Key { alpha: short(1), beta: short(2), ..key.clone() },
                sized(Groth16Subject::Alpha, None, 64, 1),
                "alpha and beta short",
            ),
            (
                Key { gamma: short(3), delta: short(4), ..key.clone() },
                sized(Groth16Subject::Gamma, None, 128, 3),
                "gamma and delta short",
            ),
            (
                Key { ic: vec![key.ic[0].clone(), short(5), short(6)], ..key.clone() },
                sized(Groth16Subject::Ic, Some(1), 64, 5),
                "IC_1 and IC_2 short",
            ),
            (
                Key { delta: short(7), ic: vec![], ..key.clone() },
                sized(Groth16Subject::Delta, None, 128, 7),
                "delta short, IC empty",
            ),
            (
                Key { alpha: short(64), ic: ic(2, short(8)), ..key.clone() },
                sized(Groth16Subject::Ic, Some(2), 64, 8),
                "alpha the identity, IC_2 short",
            ),
            (
                Key { alpha: short(64), ic: vec![], ..key.clone() },
                Err(malformed(Groth16MalformedReason::EmptyIc)),
                "alpha the identity, IC empty",
            ),
            (
                Key { alpha: off_g1.clone(), beta: short(128), ..key.clone() },
                off(ZkGroup::G1),
                "alpha off the curve, beta the identity",
            ),
            (
                Key { beta: short(128), gamma: e2(d.twist()), ..key.clone() },
                zero(Groth16KeyPoint::Beta, None),
                "beta the identity, gamma outside the subgroup",
            ),
            (
                Key { delta: short(128), ic: ic(0, off_g1.clone()), ..key.clone() },
                zero(Groth16KeyPoint::Delta, None),
                "delta the identity, IC_0 off the curve",
            ),
            (
                Key { ic: vec![short(64), off_g1.clone(), short(64)], ..key.clone() },
                zero(Groth16KeyPoint::Ic, Some(0)),
                "IC_0 the identity, IC_1 off the curve",
            ),
            (
                Key { ic: vec![key.ic[0].clone(), off_g1, short(64)], ..key.clone() },
                off(ZkGroup::G1),
                "IC_1 off the curve, IC_2 the identity",
            ),
        ] {
            check(&key, &good[..255], &[r], expected, what);
        }
    }
    assert_eq!(cases, 69);
}
