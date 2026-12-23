import Jlvm.Crypto.Pairing

/-
BN254 with the EVM precompiles' encodings (EIP-196, EIP-197, docs/specs/zk.md section 1).
-/

namespace Jlvm.Crypto.Bn254

/-- The curve's parameter: `p`, `r` and the trace are polynomials in it. -/
def u : Nat := 4965661367192848881

/-- The field's modulus. -/
def p : Nat := 36 * u ^ 4 + 36 * u ^ 3 + 24 * u ^ 2 + 6 * u + 1

/-- The order of the groups. -/
def order : Nat := 36 * u ^ 4 + 36 * u ^ 3 + 18 * u ^ 2 + 6 * u + 1

/-- The trace of Frobenius, less one. -/
def loop : Nat := 6 * u ^ 2

instance : NeZero p := ⟨by decide⟩

abbrev Fp := Fin p

/-- `9 + i`. -/
def xi : Fp2 p := ⟨9, 1⟩

/-- `y² = x³ + 3`. -/
def b : Fp := 3

/-- `3 / (9 + i)`, the twist's constant. -/
def twistB : Fp2 p :=
  ⟨Fin.ofNat p 0x2b149d40ceb8aaae81be18991be06ac3b5b4c5e559dbefa33267e6dc24a138e5,
   Fin.ofNat p 0x009713b03af0fed4cd2cafadeed8fdf4a74fa084e52d1852e4a2bd0685c315d2⟩

/-- A point of the first group other than the identity. The curve has no other points: its order is prime. -/
abbrev G1 := Weierstrass.Affine b

/-- A point of the twist other than the identity, in the group of order `order` or not. -/
abbrev TwistPoint := Weierstrass.Affine twistB

def inSubgroup (q : TwistPoint) : Bool := Weierstrass.killedBy twistB order q.point

/-! ### Refusals (`zk-error`, shared/schemas/crypto-errors.cddl) -/

/-- `zk-encoding`. -/
inductive Encoding where
  | g1Point
  | g2Point
  | scalar
  deriving DecidableEq, Repr

/-- `zk-coordinate`, the coordinates of a point's encoding. -/
inductive Coordinate where
  | g1X
  | g1Y
  | g2XImag
  | g2XReal
  | g2YImag
  | g2YReal
  deriving DecidableEq, Repr

/-- `zk-group`. -/
inductive Group where
  | g1
  | g2
  deriving DecidableEq, Repr

/-- `zk-malformed-reason`, without the reference's native engine's own. -/
inductive MalformedReason where
  | width (encoding : Encoding) (expected actual : Nat)
  | nonCanonical (coordinate : Coordinate)
  deriving DecidableEq, Repr

/-- `zk-point-reason`, likewise. -/
inductive PointReason where
  | notOnCurve (group : Group)
  | notInSubgroup
  deriving DecidableEq, Repr

inductive ZkError where
  | malformed (reason : MalformedReason)
  | invalidPoint (reason : PointReason)
  deriving DecidableEq, Repr

/-! ### Encodings -/

def Encoding.width : Encoding → Nat
  | .g1Point => 64
  | .g2Point => 128
  | .scalar => 32

def checkWidth (e : Encoding) (b : List UInt8) : Except ZkError Unit :=
  if b.length = e.width then .ok () else .error (.malformed (.width e e.width b.length))

/-- The 32-byte word at an index. -/
def wordAt (bytes : List UInt8) (i : Nat) : List UInt8 := (bytes.drop (32 * i)).take 32

def coordinate (name : Coordinate) (bytes : List UInt8) (i : Nat) : Except ZkError Fp :=
  match member p (ofBe (wordAt bytes i)) with
  | some x => .ok x
  | none => .error (.malformed (.nonCanonical name))

/-- `x ‖ y`: `none` is the point at infinity, whose coordinates are written as zeros. -/
def decodeG1 (bytes : List UInt8) : Except ZkError (Option G1) := do
  let x ← coordinate .g1X bytes 0
  let y ← coordinate .g1Y bytes 1
  if x = 0 ∧ y = 0 then pure none
  else match Weierstrass.Affine.ofCoordinates b x y with
    | some a => pure (some a)
    | none => throw (.invalidPoint (.notOnCurve .g1))

/-- `x.imag ‖ x.real ‖ y.imag ‖ y.real`, a point of the subgroup. -/
def decodeG2 (bytes : List UInt8) : Except ZkError (Option TwistPoint) := do
  let xImag ← coordinate .g2XImag bytes 0
  let xReal ← coordinate .g2XReal bytes 1
  let yImag ← coordinate .g2YImag bytes 2
  let yReal ← coordinate .g2YReal bytes 3
  let (x, y) : Fp2 p × Fp2 p := (⟨xReal, xImag⟩, ⟨yReal, yImag⟩)
  if x = 0 ∧ y = 0 then pure none
  else match Weierstrass.Affine.ofCoordinates twistB x y with
    | none => throw (.invalidPoint (.notOnCurve .g2))
    | some a => if inSubgroup a then pure (some a) else throw (.invalidPoint .notInSubgroup)

def pointOf (a : Option G1) : Weierstrass.Point Fp := (a.map (·.point)).getD Weierstrass.identity

def encodeG1 (q : Weierstrass.Point Fp) : List UInt8 :=
  let (x, y) := (Weierstrass.affine q).getD (0, 0)
  toBe 32 x.val ++ toBe 32 y.val

/-! ### The operations -/

/-- EIP-196's `ECADD`. -/
def add (a c : List UInt8) : Except ZkError (List UInt8) := do
  checkWidth .g1Point a
  checkWidth .g1Point c
  let a ← decodeG1 a
  let c ← decodeG1 c
  pure (encodeG1 (Weierstrass.add b (pointOf a) (pointOf c)))

/-- EIP-196's `ECMUL`: any 32-byte scalar, which the group's order reduces. -/
def mul (a scalar : List UInt8) : Except ZkError (List UInt8) := do
  checkWidth .g1Point a
  checkWidth .scalar scalar
  let a ← decodeG1 a
  pure (encodeG1 (Weierstrass.mul b (ofBe scalar) (pointOf a)))

/-- Whether the product of the pairs' pairings is 1. A pair with the point at infinity has the pairing 1. -/
def productIsOne (pairs : List (Weierstrass.Point Fp × TwistPoint)) : Bool :=
  let product := pairs.foldl (init := (1 : Fp12 xi)) fun f (a, q) =>
    match Weierstrass.affine a with
    | none => f
    | some (x, y) => f * Pairing.miller xi .divides loop x y q.x q.y
  Pairing.isOne order product

/-- EIP-197's `ECPAIRING`, over pairs. -/
def pairing (pairs : List (List UInt8 × List UInt8)) : Except ZkError Bool := do
  pairs.forM fun (a, q) => do
    checkWidth .g1Point a
    checkWidth .g2Point q
  let points ← pairs.mapM fun (a, q) => do pure (← decodeG1 a, ← decodeG2 q)
  pure <| productIsOne <| points.filterMap fun (a, q) => q.map (pointOf a, ·)

end Jlvm.Crypto.Bn254
