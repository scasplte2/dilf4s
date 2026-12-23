import Jlvm.Crypto.Pairing
import Jlvm.Crypto.Sha256
import Jlvm.Crypto.Signing

/-
BLS signatures over BLS12-381, public keys in G1, with the proof-of-possession suite (docs/specs/signing.md section 1.6,
draft-irtf-cfrg-bls-signature), over RFC 9380's hash to G2 (section 8.8.2).
-/

namespace Jlvm.Crypto.Bls

/-- The curve's parameter is `-z`. -/
def z : Nat := 0xd201000000010000

/-- The order of the groups. -/
def order : Nat := z ^ 4 - z ^ 2 + 1

/-- The field's modulus. -/
def p : Nat := (z + 1) ^ 2 * order / 3 - z

instance : NeZero p := ⟨by decide⟩

abbrev Fp := Fin p

/-- `y² = x³ + 4`. -/
def b : Fp := 4

/-- `1 + i`. -/
def xi : Fp2 p := ⟨1, 1⟩

/-- `4 (1 + i)`, the twist's constant. -/
def twistB : Fp2 p := ⟨4, 4⟩

/-- A point of the curve other than the identity, in the subgroup or not. -/
abbrev CurvePoint := Weierstrass.Affine b

/-- The same of the twist. -/
abbrev TwistPoint := Weierstrass.Affine twistB

def base : CurvePoint where
  x := Fin.ofNat p 0x17f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb
  y := Fin.ofNat p 0x08b3f481e3aaa0f1a09e30ed741d8ae4fcf5e095d5d00af600db18cb2c04b3edd03cc744a2888ae40caa232946c5e7e1
  onCurve := by decide

/-! ### Compressed encodings (the draft's appendix C, ZCash's format) -/

/-- The three flags a compressed encoding's first byte starts with, and the integer without them. -/
structure Compressed where
  infinity : Bool
  /-- Whether `y` is the larger of the two. -/
  larger : Bool
  rest : Nat

/-- `none` unless the first flag says that the encoding is compressed. -/
def readFlags (bytes : List UInt8) : Option Compressed :=
  let n := ofBe bytes
  let top := 8 * bytes.length
  if n.testBit (top - 1) then some ⟨n.testBit (top - 2), n.testBit (top - 3), n % 2 ^ (top - 3)⟩ else none

/-- Whether an element is over half the modulus, so that its negative is smaller. -/
def isLarger (y : Fp) : Bool := 2 * y.val > p

/-- Of `Fp2`'s elements, by the imaginary part first. -/
def isLarger2 (y : Fp2 p) : Bool := if y.im = 0 then isLarger y.re else isLarger y.im

/-- A point's 48 bytes: `some none` is the identity, and `none` no encoding of a point of the group. -/
def decodeG1 (bytes : List UInt8) : Option (Option CurvePoint) := do
  if bytes.length ≠ 48 then none
  let c ← readFlags bytes
  if c.infinity then if c.larger || c.rest ≠ 0 then none else some none
  else
    let x ← member p c.rest
    let y ← squareRoot (x * x * x + b)
    let point ← Weierstrass.Affine.ofCoordinates b x (if isLarger y = c.larger then y else 0 - y)
    if Weierstrass.killedBy b order point.point then some (some point) else none

/-- A point's 96 bytes, `x.im ‖ x.re`, likewise. -/
def decodeG2 (bytes : List UInt8) : Option (Option TwistPoint) := do
  if bytes.length ≠ 96 then none
  let c ← readFlags bytes
  if c.infinity then if c.larger || c.rest ≠ 0 then none else some none
  else
    let x : Fp2 p := ⟨← member p (c.rest % 2 ^ 384), ← member p (c.rest / 2 ^ 384)⟩
    let y ← Fp2.squareRoot (x * x * x + twistB)
    let point ← Weierstrass.Affine.ofCoordinates twistB x (if isLarger2 y = c.larger then y else 0 - y)
    if Weierstrass.killedBy twistB order point.point then some (some point) else none

/-! ### RFC 9380's `hash_to_curve`, suite `BLS12381G2_XMD:SHA-256_SSWU_RO_` -/

/-- `expand_message_xmd` (section 5.3.1), for the suite's length: 256 bytes. -/
def expandMessage (message dst : List UInt8) : List UInt8 :=
  let dst := dst ++ toBe 1 dst.length
  let b0 := (Sha256.hash (List.replicate 64 0 ++ (message ++ (toBe 2 256 ++ (0 :: dst))))).val
  let blocks := (List.range 8).foldl (init := []) fun blocks i =>
    let input := match blocks with
      | [] => b0
      | last :: _ => List.zipWith (· ^^^ ·) b0 last
    (Sha256.hash (input ++ (UInt8.ofNat (i + 1) :: dst))).val :: blocks
  blocks.reverse.flatten

/-- `hash_to_field` (section 5.2): two elements, each coordinate from 64 bytes. -/
def hashToField (message dst : List UInt8) : Fp2 p × Fp2 p :=
  let uniform := expandMessage message dst
  let coordinate (i : Nat) : Fp := Fin.ofNat p (ofBe ((uniform.drop (64 * i)).take 64))
  (⟨coordinate 0, coordinate 1⟩, ⟨coordinate 2, coordinate 3⟩)

/-- `sgn0` (section 4.1). -/
def sgn0 (a : Fp2 p) : Bool := a.re.val % 2 = 1 || (a.re = 0 && a.im.val % 2 = 1)

/-- The isogenous curve `y² = x³ + A' x + B'`: `240 i` and `1012 (1 + i)`. -/
def isoA : Fp2 p := ⟨0, 240⟩
def isoB : Fp2 p := ⟨1012, 1012⟩

/-- `Z`, `-(2 + i)`. -/
def sswuZ : Fp2 p := 0 - ⟨2, 1⟩

/-- The simplified SWU map to the isogenous curve (section 6.6.2). `none` cannot happen: of `x1` and `x2`, one is a
point's. -/
def mapToIsogenous (u : Fp2 p) : Option (Fp2 p × Fp2 p) := do
  let g (x : Fp2 p) := x * x * x + isoA * x + isoB
  let zu2 := sswuZ * (u * u)
  let tv := Field.inverse (zu2 * zu2 + zu2)
  let x1 := if tv = 0 then isoB * Field.inverse (sswuZ * isoA) else (0 - isoB) * Field.inverse isoA * (1 + tv)
  let x2 := zu2 * x1
  let (x, y) ← match Fp2.squareRoot (g x1) with
    | some y => some (x1, y)
    | none => (Fp2.squareRoot (g x2)).map (x2, ·)
  pure (x, if sgn0 u = sgn0 y then y else 0 - y)

/-- The 3-isogeny's polynomials (appendix E.3), each from its constant coefficient. -/
def isoXNum : List (Fp2 p) := [
   ⟨Fin.ofNat p 0x05c759507e8e333ebb5b7a9a47d7ed8532c52d39fd3a042a88b58423c50ae15d5c2638e343d9c71c6238aaaaaaaa97d6,
    Fin.ofNat p 0x05c759507e8e333ebb5b7a9a47d7ed8532c52d39fd3a042a88b58423c50ae15d5c2638e343d9c71c6238aaaaaaaa97d6⟩,
   ⟨Fin.ofNat p 0x000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000,
    Fin.ofNat p 0x11560bf17baa99bc32126fced787c88f984f87adf7ae0c7f9a208c6b4f20a4181472aaa9cb8d555526a9ffffffffc71a⟩,
   ⟨Fin.ofNat p 0x11560bf17baa99bc32126fced787c88f984f87adf7ae0c7f9a208c6b4f20a4181472aaa9cb8d555526a9ffffffffc71e,
    Fin.ofNat p 0x08ab05f8bdd54cde190937e76bc3e447cc27c3d6fbd7063fcd104635a790520c0a395554e5c6aaaa9354ffffffffe38d⟩,
   ⟨Fin.ofNat p 0x171d6541fa38ccfaed6dea691f5fb614cb14b4e7f4e810aa22d6108f142b85757098e38d0f671c7188e2aaaaaaaa5ed1,
    Fin.ofNat p 0x000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000⟩]

def isoXDen : List (Fp2 p) := [
   ⟨Fin.ofNat p 0x000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000,
    Fin.ofNat p 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaa63⟩,
   ⟨Fin.ofNat p 0x00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000c,
    Fin.ofNat p 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaa9f⟩]

def isoYNum : List (Fp2 p) := [
   ⟨Fin.ofNat p 0x1530477c7ab4113b59a4c18b076d11930f7da5d4a07f649bf54439d87d27e500fc8c25ebf8c92f6812cfc71c71c6d706,
    Fin.ofNat p 0x1530477c7ab4113b59a4c18b076d11930f7da5d4a07f649bf54439d87d27e500fc8c25ebf8c92f6812cfc71c71c6d706⟩,
   ⟨Fin.ofNat p 0x000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000,
    Fin.ofNat p 0x05c759507e8e333ebb5b7a9a47d7ed8532c52d39fd3a042a88b58423c50ae15d5c2638e343d9c71c6238aaaaaaaa97be⟩,
   ⟨Fin.ofNat p 0x11560bf17baa99bc32126fced787c88f984f87adf7ae0c7f9a208c6b4f20a4181472aaa9cb8d555526a9ffffffffc71c,
    Fin.ofNat p 0x08ab05f8bdd54cde190937e76bc3e447cc27c3d6fbd7063fcd104635a790520c0a395554e5c6aaaa9354ffffffffe38f⟩,
   ⟨Fin.ofNat p 0x124c9ad43b6cf79bfbf7043de3811ad0761b0f37a1e26286b0e977c69aa274524e79097a56dc4bd9e1b371c71c718b10,
    Fin.ofNat p 0x000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000⟩]

def isoYDen : List (Fp2 p) := [
   ⟨Fin.ofNat p 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffa8fb,
    Fin.ofNat p 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffa8fb⟩,
   ⟨Fin.ofNat p 0x000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000,
    Fin.ofNat p 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffa9d3⟩,
   ⟨Fin.ofNat p 0x000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000012,
    Fin.ofNat p 0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaa99⟩]

/-- A polynomial's value; `isoXDen` and `isoYDen` leave out their first coefficient, 1. -/
def horner (coefficients : List (Fp2 p)) (x : Fp2 p) : Fp2 p := coefficients.foldr (fun c sum => sum * x + c) 0

/-- The isogeny (section 6.6.3). A point with a zero denominator goes to the identity. -/
def isogeny (x y : Fp2 p) : Weierstrass.Point (Fp2 p) :=
  let xDen := horner (isoXDen ++ [1]) x
  let yDen := horner (isoYDen ++ [1]) x
  if xDen = 0 ∨ yDen = 0 then Weierstrass.identity
  else ⟨horner isoXNum x * Field.inverse xDen, y * horner isoYNum x * Field.inverse yDen, 1⟩

/-- `h_eff` (section 8.8.2). -/
def effectiveCofactor : Nat :=
  0xbc69f08f2ee75b3584c6a0ea91b352888e2a8e9145ad7689986ff031508ffe1329c2f178731db956d82bf015d1212b02ec0ec69d7477c1ae954cbc06689f6a359894c0adebbf6b4e8020005aaa95551

def hashToCurve (message dst : List UInt8) : Option (Weierstrass.Point (Fp2 p)) := do
  let (u0, u1) := hashToField message dst
  let (x0, y0) ← mapToIsogenous u0
  let (x1, y1) ← mapToIsogenous u1
  pure (Weierstrass.mul twistB effectiveCofactor (Weierstrass.add twistB (isogeny x0 y0) (isogeny x1 y1)))

/-! ### Signatures -/

/-- The suites' domain separation tags: a message's, and a proof of possession's. -/
def signatureDst : List UInt8 := "BLS_SIG_BLS12381G2_XMD:SHA-256_SSWU_RO_POP_".toUTF8.toList
def possessionDst : List UInt8 := "BLS_POP_BLS12381G2_XMD:SHA-256_SSWU_RO_POP_".toUTF8.toList

/-- `KeyValidate`, for a key of the right width. -/
def decodeKey (key : List UInt8) : Except SigningError CurvePoint :=
  match decodeG1 key with
  | none => .error (.invalidKey (.notInGroup .bls))
  | some none => .error (.invalidKey (.identity .bls))
  | some (some point) => .ok point

/-- A signature of the right width: `none` is the identity. -/
def decodeSignature (sig : List UInt8) : Except SigningError (Option TwistPoint) :=
  match decodeG2 sig with
  | none => .error (.invalidEncoding (.signature .bls) .notInGroup)
  | some point => .ok point

/-- `CoreVerify`: `e(PK, H(m)) = e(G, S)`. Neither an identity key, which only a sum of keys can be, nor an identity
signature verifies. -/
def holds (dst message : List UInt8) (key : Weierstrass.Point Fp) (sig : Option TwistPoint) : Bool :=
  match Weierstrass.affine key, sig, (hashToCurve message dst).bind Weierstrass.affine with
  | some (kx, ky), some s, some (hx, hy) =>
    Pairing.isOne order <|
      Pairing.miller xi .multiplies z kx ky hx hy * Pairing.miller xi .multiplies z base.x (0 - base.y) s.x s.y
  | _, _, _ => false

/-- `BLS12-381-PoP` over raw encodings. -/
def verifyUnder (dst key message sig : List UInt8) : Except SigningError Bool := do
  checkWidth (.verifyingKey .bls) 48 key
  checkWidth (.signature .bls) 96 sig
  let key ← decodeKey key
  let sig ← decodeSignature sig
  pure (holds dst message key.point sig)

def verify : List UInt8 → List UInt8 → List UInt8 → Except SigningError Bool := verifyUnder signatureDst

/-- `PopVerify`: a proof of possession signs the key's own encoding. -/
def verifyPossession (key proof : List UInt8) : Except SigningError Bool := verifyUnder possessionDst key key proof

/-- `FastAggregateVerify`: every width, then every key, then the signature. No keys verify nothing. -/
def verifyAggregate (keys : List (List UInt8)) (message sig : List UInt8) : Except SigningError Bool := do
  keys.forM (checkWidth (.verifyingKey .bls) 48)
  checkWidth (.signature .bls) 96 sig
  let keys ← keys.mapM decodeKey
  let sig ← decodeSignature sig
  let sum := keys.foldl (fun sum key => Weierstrass.add b sum key.point) Weierstrass.identity
  pure (holds signatureDst message sum sig)

end Jlvm.Crypto.Bls
