import Jlvm.Crypto.Hash
import Jlvm.Crypto.Refusal
import Jlvm.Crypto.Signing
import Jlvm.Crypto.Weierstrass

/-
secp256k1 (SEC 2 section 2.4.1) and its signatures: ECDSA (SEC 1 section 4.1.4) with low-S alone valid, BIP-340 and its
tagged form (docs/specs/signing.md sections 1.3 and 1.4), and Ethereum's signer recovery (jlvm.md section 6).
-/

namespace Jlvm.Crypto.Secp256k1

/-- The field's modulus. -/
def p : Nat := 2 ^ 256 - 2 ^ 32 - 977

/-- The group's order, a prime. -/
def n : Nat := 0xfffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141

instance : NeZero p := ⟨by decide⟩
instance : NeZero n := ⟨by decide⟩

abbrev Fp := Fin p
abbrev Scalar := Fin n
abbrev Point := Weierstrass.Point Fp

/-- `y² = x³ + 7`. -/
def b : Fp := 7

/-- A point other than the identity: a key, or a signature's nonce. -/
abbrev Affine := Weierstrass.Affine b

def add : Point → Point → Point := Weierstrass.add b
def mul : Nat → Point → Point := Weierstrass.mul b

def generator : Affine where
  x := Fin.ofNat p 0x79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798
  y := Fin.ofNat p 0x483ada7726a3c4655da4fbfc0e1108a8fd17b448a68554199c47d08ffb10d4b8
  onCurve := by decide

/-- `u G + v q`, the combination every check here computes. -/
def combine (u : Nat) (v : Nat) (q : Affine) : Option (Fp × Fp) :=
  Weierstrass.affine (add (mul u generator.point) (mul v q.point))

/-- The point with this `x` whose `y` has this parity. -/
def lift (x : Fp) (odd : Bool) : Option Affine := do
  let y ← squareRoot (x * x * x + b)
  Weierstrass.Affine.ofCoordinates b x (if (y.val % 2 = 1) = odd then y else 0 - y)

/-! ### ECDSA -/

/-- A compressed key (signing.md section 1.3): its tag, then a point's `x`. -/
def decodeKey (bytes : List UInt8) : Except SigningKeyReason Affine :=
  let point (odd : Bool) (x : List UInt8) := match (member p (ofBe x)).bind (lift · odd) with
    | some q => .ok q
    | none => .error (.notAPoint .secp256k1)
  match bytes with
  | 0x02 :: x => point false x
  | 0x03 :: x => point true x
  | _ => .error (.notCompressed .secp256k1)

/-- A signature the profile admits: `r` and `s` in `[1, n)`, and `s` at most `n / 2`. -/
structure LowS where
  r : Scalar
  s : Scalar
  nonzero : r ≠ 0 ∧ s ≠ 0
  low : s.val ≤ n / 2

/-- The scalars' range first, then `s`'s half. -/
def decodeSignature (sig : List UInt8) : Except SigningEncodingReason LowS :=
  match member n (ofBe (sig.take 32)), member n (ofBe (sig.drop 32)) with
  | some r, some s =>
    if nonzero : r ≠ 0 ∧ s ≠ 0 then
      if low : s.val ≤ n / 2 then .ok { r, s, nonzero, low } else .error .highS
    else .error .scalarRange
  | _, _ => .error .scalarRange

/-- SEC 1 section 4.1.4, over the digest as an integer. -/
def ecdsaHolds (q : Affine) (digest : Digest) (sig : LowS) : Bool :=
  let e : Scalar := Fin.ofNat n (ofBe digest.val)
  let w := Field.inverse sig.s
  match combine (e * w).val (sig.r * w).val q with
  | some (x, _) => Fin.ofNat n x.val = sig.r
  | none => false

/-- `secp256k1-ECDSA` over raw encodings. -/
def verifyEcdsa (key message sig : List UInt8) : Except SigningError Bool := do
  checkWidth (.verifyingKey .secp256k1) 33 key
  checkWidth (.signature .secp256k1) 64 sig
  let q ← (decodeKey key).mapError .invalidKey
  let sig ← (decodeSignature sig).mapError (.invalidEncoding (.signature .secp256k1))
  pure (ecdsaHolds q (Sha256.hash message) sig)

/-! ### BIP-340 -/

/-- The hash of BIP-340's own tag, which is not a dilf4s domain tag. -/
def challengeTag : Digest := Sha256.hash "BIP0340/challenge".toUTF8.toList

/-- BIP-340's `Verify`, after its first step has lifted the key: a message of any length. -/
def bip340Holds (q : Affine) (key message sig : List UInt8) : Bool :=
  let rBytes := sig.take 32
  match member p (ofBe rBytes), member n (ofBe (sig.drop 32)) with
  | some r, some s =>
    let e := ofBe (taggedFrom .sha256 challengeTag (rBytes ++ (key ++ message))).val % n
    match combine s.val (n - e) q with
    | some (x, y) => y.val % 2 = 0 && x = r
    | none => false
  | _, _ => false

/-- `lift_x`: the point with an even `y`. -/
def decodeXOnly (scheme : Scheme) (key : List UInt8) : Except SigningError Affine :=
  match (member p (ofBe key)).bind (lift · false) with
  | some q => .ok q
  | none => .error (.invalidKey (.notAPoint scheme))

/-- `BIP-340` over raw encodings: a message of 32 bytes alone (signing.md section 1.4). -/
def verifyBip340 (key message sig : List UInt8) : Except SigningError Bool := do
  checkWidth (.verifyingKey .bip340) 32 key
  checkWidth .bip340Message 32 message
  checkWidth (.signature .bip340) 64 sig
  pure (bip340Holds (← decodeXOnly .bip340 key) key message sig)

/-- `secp256k1-tagged-Schnorr`: BIP-340 over the message's tagged digest. -/
def verifyTagged (key message sig : List UInt8) : Except SigningError Bool := do
  checkWidth (.verifyingKey .taggedSchnorr) 32 key
  checkWidth (.signature .taggedSchnorr) 64 sig
  let q ← decodeXOnly .taggedSchnorr key
  pure (bip340Holds q key (tagged .sha256 ⟨"dilf4s/sig/bip340/v1", by decide⟩ message).val sig)

/-! ### Signer recovery -/

/-- `v`: whether the nonce's point has an odd `y`. -/
def recoveryId : UInt8 → Except RecoveryError Bool
  | 0 | 27 => .ok false
  | 1 | 28 => .ok true
  | v => .error (.invalidRecoveryId v)

/-- Ethereum's address: the last 20 bytes of the Keccak-256 digest of a point's coordinates. -/
def address (x y : Fp) : List UInt8 := (Keccak.hash .keccak (toBe 32 x.val ++ toBe 32 y.val)).val.drop 12

/-- SEC 1 section 4.1.6 with the nonce's point given by its `x`, `r` itself, and its parity: `Q = r⁻¹(sR - eG)`. -/
def recover (digest : Digest) (sig : LowS) (odd : Bool) : Option (List UInt8) := do
  let nonce ← (member p sig.r.val).bind (lift · odd)
  let w := Field.inverse sig.r
  let e : Scalar := Fin.ofNat n (ofBe digest.val)
  let (x, y) ← combine ((0 - e) * w).val (sig.s * w).val nonce
  pure (address x y)

/-- `ecrecover` over raw encodings: the digest's width, the signature's, `v`, then the signer's address, or `none` for a
signature that recovers no key: one whose `r` or `s` is out of range or whose `s` is high, too. -/
def ecrecover (digest sig : List UInt8) : Except SigningError (Option (List UInt8)) := do
  let digest ← (digestOf digest).mapError fun e => .invalidEncoding .ecrecoverDigest (.recovery (.digestLength e.actual))
  let refuse (e : RecoveryError) := SigningError.invalidEncoding .ecrecoverSignature (.recovery e)
  match sig.drop 64 with
  | [v] =>
    let odd ← (recoveryId v).mapError refuse
    match decodeSignature (sig.take 64) with
    | .ok sig => pure (recover digest sig odd)
    | .error _ => pure none
  | _ => throw (refuse (.signatureLength sig.length))

end Jlvm.Crypto.Secp256k1
