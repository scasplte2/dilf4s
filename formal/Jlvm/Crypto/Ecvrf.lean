import Jlvm.Crypto.Edwards25519

/-
ECVRF-EDWARDS25519-SHA512-TAI (RFC 9381, docs/specs/vrf.md section 1): verification, whose result is the output `beta`.
-/

namespace Jlvm.Crypto.Ecvrf

open Edwards25519 (Affine Point Scalar)
open Sha512 (Digest512)

/-- `vrf-subject`, what a verifier is given. -/
inductive Subject where
  | publicKey
  | proof
  deriving DecidableEq, Repr

/-- `vrf-error`, the refusals of verification. `hashToCurveFailed` is try-and-increment's, `countersExhausted`. -/
inductive VrfError where
  | malformed (subject : Subject) (expected actual : Nat)
  | invalidPublicKey
  | smallOrderPublicKey
  | invalidGamma
  | nonCanonicalScalar
  | hashToCurveFailed
  | challengeMismatch
  deriving DecidableEq, Repr

/-- `suite_string`. -/
def suite : UInt8 := 0x03

/-- A key's point: decoded strictly, and not of small order. -/
structure PublicKey where
  bytes : List UInt8
  point : Affine
  notSmall : Edwards25519.isSmallOrder point.point = false

def decodeKey (bytes : List UInt8) : Except VrfError PublicKey :=
  match Edwards25519.decodeStrict bytes with
  | none => .error .invalidPublicKey
  | some point =>
    if notSmall : Edwards25519.isSmallOrder point.point = false then .ok { bytes, point, notSmall }
    else .error .smallOrderPublicKey

structure Proof where
  gamma : Affine
  /-- The challenge's 16 bytes. -/
  c : List UInt8
  s : Scalar

def decodeProof (bytes : List UInt8) : Except VrfError Proof :=
  match Edwards25519.decodeStrict (bytes.take 32), member Edwards25519.order (ofLe (bytes.drop 48)) with
  | none, _ => .error .invalidGamma
  | some _, none => .error .nonCanonicalScalar
  | some gamma, some s => .ok ⟨gamma, (bytes.drop 32).take 16, s⟩

/-- RFC 9381 section 5.4.1.1, over the counters from 0 to 255. -/
def hashToCurve (key : PublicKey) (alpha : List UInt8) : Option Point :=
  (List.range 256).findSome? fun counter =>
    let candidate := (Sha512.hash (suite :: 0x01 :: (key.bytes ++ (alpha ++ [UInt8.ofNat counter, 0x00])))).val.take 32
    (Edwards25519.decodeStrict candidate).map fun q => Edwards25519.mul 8 q.point

/-- The output (section 5.2). -/
def output (gamma : Affine) : Digest512 :=
  Sha512.hash (suite :: 0x03 :: (Edwards25519.encode (Edwards25519.mul 8 gamma.point) ++ [0x00]))

/-- Section 5.3, from the proof's own checks on. -/
def verifyDecoded (key : PublicKey) (alpha : List UInt8) (proof : Proof) : Except VrfError Digest512 :=
  match hashToCurve key alpha with
  | none => .error .hashToCurveFailed
  | some h =>
    let c := ofLe proof.c
    let less (a b : Point) := Edwards25519.add a (Edwards25519.neg b)
    let u := less (Edwards25519.mul proof.s.val Edwards25519.base.point) (Edwards25519.mul c key.point.point)
    let v := less (Edwards25519.mul proof.s.val h) (Edwards25519.mul c proof.gamma.point)
    let points := key.bytes ++ [h, proof.gamma.point, u, v].flatMap Edwards25519.encode
    if (Sha512.hash (suite :: 0x02 :: (points ++ [0x00]))).val.take 16 = proof.c then .ok (output proof.gamma)
    else .error .challengeMismatch

/-- Verification over raw encodings (vrf.md section 3): the proof's width, the key's, the key, then the proof. -/
def verify (key alpha proof : List UInt8) : Except VrfError Digest512 := do
  if proof.length ≠ 80 then throw (.malformed .proof 80 proof.length)
  if key.length ≠ 32 then throw (.malformed .publicKey 32 key.length)
  let key ← decodeKey key
  verifyDecoded key alpha (← decodeProof proof)

end Jlvm.Crypto.Ecvrf
