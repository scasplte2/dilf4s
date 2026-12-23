import Jlvm.Crypto.Field
import Jlvm.Crypto.Sha512
import Jlvm.Crypto.Signing

/-
edwards25519 (RFC 8032 section 5.1) and Ed25519's three verification rules (docs/specs/signing.md section 1.1): ZIP-215,
the strict rule and libsodium's.
-/

namespace Jlvm.Crypto.Edwards25519

/-- The field's modulus. -/
def p : Nat := 2 ^ 255 - 19

/-- The order of the base point, a prime. -/
def order : Nat := 2 ^ 252 + 27742317777372353535851937790883648493

instance : NeZero p := ⟨by decide⟩
instance : NeZero order := ⟨by decide⟩

abbrev Fp := Fin p
abbrev Scalar := Fin order

/-- `-121665 / 121666`. -/
def d : Fp := Fin.ofNat p 0x52036cee2b6ffe738cc740797779e89800700a4d4141d8ab75eb4dca135978a3

/-- `2 ^ ((p - 1) / 4)`, a square root of -1. -/
def sqrtMinusOne : Fp := Fin.ofNat p 0x2b8324804fc1df0b2b4d00993dfbd7a72f431806ad2fe478c4ee1b274a0ea0b0

/-- A point of `-x² + y² = 1 + d x² y²`. The curve has points outside the base point's group, so a point may be of small
order or have a part that is. -/
structure Affine where
  x : Fp
  y : Fp
  onCurve : y * y - x * x = 1 + d * (x * x) * (y * y)

/-- Extended homogeneous coordinates (section 5.1.4): `x = X/Z`, `y = Y/Z` and `xy = T/Z`. -/
structure Point where
  (x y z t : Fp)

def Affine.point (a : Affine) : Point := ⟨a.x, a.y, 1, a.x * a.y⟩

def identity : Point := ⟨0, 1, 1, 0⟩

/-- Section 5.1.4's addition, complete: `d` is not a square. -/
def add (p q : Point) : Point :=
  let a := (p.y - p.x) * (q.y - q.x)
  let b := (p.y + p.x) * (q.y + q.x)
  let c := (p.t + p.t) * d * q.t
  let dd := (p.z + p.z) * q.z
  let (e, f, g, h) := (b - a, dd - c, dd + c, b + a)
  ⟨e * f, g * h, f * g, e * h⟩

def neg (p : Point) : Point := ⟨0 - p.x, p.y, p.z, 0 - p.t⟩

/-- `n` times a point, by doubling. -/
def mul (n : Nat) (p : Point) : Point :=
  if n = 0 then identity
  else
    let half := mul (n / 2) (add p p)
    if n % 2 = 1 then add p half else half
termination_by n
decreasing_by omega

def isIdentity (p : Point) : Bool := p.x = 0 && p.y = p.z

/-- Whether eight times the point is the identity. -/
def isSmallOrder (p : Point) : Bool := isIdentity (mul 8 p)

def base : Affine where
  x := Fin.ofNat p 0x216936d3cd6e53fec0a4e231fdd6dc5c692cc7609525a7b2c9562d608f25d51a
  y := Fin.ofNat p 0x6666666666666666666666666666666666666666666666666666666666666658
  onCurve := by decide

/-- `y` in 255 little-endian bits, then `x`'s parity (section 5.1.2). -/
def encodeAffine (x y : Fp) : List UInt8 := toLe 32 (y.val + 2 ^ 255 * (x.val % 2))

def encode (p : Point) : List UInt8 :=
  let i := Field.inverse p.z
  encodeAffine (p.x * i) (p.y * i)

/-- `x` with `x² = u / v`, one of the two (section 5.1.3, step 3). -/
def squareRootOfRatio (u v : Fp) : Option Fp :=
  let v3 := v * v * v
  let r := u * v3 * power (u * v3 * v3 * v) ((p - 5) / 8)
  if v * (r * r) = u then some r
  else
    let r := r * sqrtMinusOne
    if v * (r * r) = u then some r else none

/-- ZIP-215's decoding of 32 bytes: section 5.1.3's, but `y` may be `p` or more, and `x = 0` may have the sign bit. -/
def decode (bytes : List UInt8) : Option Affine := do
  let n := ofLe bytes
  let y : Fp := Fin.ofNat p (n % 2 ^ 255)
  let x ← squareRootOfRatio (y * y - 1) (d * (y * y) + 1)
  let x := if x.val % 2 = n / 2 ^ 255 then x else 0 - x
  if h : y * y - x * x = 1 + d * (x * x) * (y * y) then some ⟨x, y, h⟩ else none

/-- Whether a point's encoding is its canonical one: it encodes to the same bytes. -/
def Affine.encodedBy (a : Affine) (bytes : List UInt8) : Bool := encodeAffine a.x a.y = bytes

/-- RFC 8032 section 5.1.3's decoding, of a canonical encoding alone. -/
def decodeStrict (bytes : List UInt8) : Option Affine := (decode bytes).filter (·.encodedBy bytes)

/-- Little-endian bytes modulo the order. -/
def reduce (bytes : List UInt8) : Scalar := Fin.ofNat order (ofLe bytes)

/-! ### Ed25519 -/

/-- The three rules. Each reads a key as ZIP-215 does. -/
inductive Rule where
  | zip215
  | strict
  | libsodium
  deriving DecidableEq, Repr

/-- `[S]B - [k]A`, with `k` the hash of the encodings as given. -/
def recomputed (key : Affine) (s : Scalar) (r keyBytes message : List UInt8) : Point :=
  let k := reduce (Sha512.hash (r ++ (keyBytes ++ message))).val
  add (mul s.val base.point) (neg (mul k.val key.point))

def holds (rule : Rule) (key : Affine) (keyBytes message sig : List UInt8) : Bool :=
  let rBytes := sig.take 32
  match member order (ofLe (sig.drop 32)) with
  | none => false
  | some s =>
    let computed := recomputed key s rBytes keyBytes message
    let cofactored (r : Affine) := isSmallOrder (add computed (neg r.point))
    match rule with
    | .zip215 => match decode rBytes with
      | some r => cofactored r
      | none => false
    | .strict => match decodeStrict rBytes with
      | some r =>
        key.encodedBy keyBytes && !isSmallOrder key.point && !isSmallOrder r.point && cofactored r
      | none => false
    | .libsodium =>
      key.encodedBy keyBytes && !isSmallOrder key.point && encode computed = rBytes && !isSmallOrder computed

/-- A key, under every rule: 32 bytes that ZIP-215 decodes. -/
def decodeKey (key : List UInt8) : Except SigningError Affine :=
  match decode key with
  | some a => .ok a
  | none => .error (.invalidKey (.notAPoint .ed25519))

/-- `Ed25519` over raw encodings. -/
def verify (rule : Rule) (key message sig : List UInt8) : Except SigningError Bool := do
  checkWidth (.verifyingKey .ed25519) 32 key
  checkWidth (.signature .ed25519) 64 sig
  pure (holds rule (← decodeKey key) key message sig)

end Jlvm.Crypto.Edwards25519
