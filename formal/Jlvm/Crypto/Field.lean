import Jlvm.Crypto.Bytes

/-
Prime fields as `Fin p`, and what the curve formulas ask of a field.
-/

namespace Jlvm.Crypto

/-- A field's operations. Its laws are not stated: nothing here is proved from them. -/
class Field (F : Type) extends Add F, Sub F, Mul F, Zero F, One F where
  inverse : F → F
  decEq : DecidableEq F

instance {F : Type} [Field F] : DecidableEq F := Field.decEq

/-- `x ^ n`, by squaring. -/
@[specialize]
def power {M : Type} [Mul M] [One M] (x : M) (n : Nat) : M :=
  if n = 0 then 1
  else
    let half := power (x * x) (n / 2)
    if n % 2 = 1 then x * half else half
termination_by n
decreasing_by omega

/-- The integers modulo a prime. The inverse is Fermat's, `x ^ (p - 2)`, so 0 has the inverse 0. -/
instance {p : Nat} [NeZero p] : Field (Fin p) where
  add := (· + ·)
  sub := (· - ·)
  mul := (· * ·)
  zero := 0
  one := 1
  inverse x := power x (p - 2)
  decEq := inferInstance

/-- An integer below the modulus, as a member; a larger one is never reduced. -/
def member (p : Nat) (n : Nat) : Option (Fin p) := if h : n < p then some ⟨n, h⟩ else none

/-- A square root modulo a prime that is 3 modulo 4: `a ^ ((p + 1) / 4)`, if that squares to `a`. -/
def squareRoot {p : Nat} [NeZero p] (a : Fin p) : Option (Fin p) :=
  let r := power a ((p + 1) / 4)
  if r * r = a then some r else none

/-- Big-endian bytes as an integer. -/
def ofBe (b : List UInt8) : Nat := Cbor.beValue b

/-- Little-endian bytes as an integer. -/
def ofLe (b : List UInt8) : Nat := b.foldr (fun x n => 256 * n + x.toNat) 0

def toBe (width n : Nat) : List UInt8 := Value.beBytes width n

def toLe (width n : Nat) : List UInt8 := (Value.beBytes width n).reverse

end Jlvm.Crypto
