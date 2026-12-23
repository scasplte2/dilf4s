import Jlvm.Crypto.Weierstrass

/-
The ate pairing (Hess, Smart and Vercauteren 2006), written plainly: one Miller loop over the trace minus one, on the
twist's affine points, and one power. Both curves here have `p` 3 modulo 4 and a sextic twist.
-/

namespace Jlvm.Crypto

/-- `Fp[i]`, with `i² = -1`. -/
structure Fp2 (p : Nat) where
  re : Fin p
  im : Fin p
  deriving DecidableEq

namespace Fp2

variable {p : Nat} [NeZero p]

/-- The inverse is `(a - bi) / (a² + b²)`, so 0 has the inverse 0. -/
instance : Field (Fp2 p) where
  add a b := ⟨a.re + b.re, a.im + b.im⟩
  sub a b := ⟨a.re - b.re, a.im - b.im⟩
  mul a b := ⟨a.re * b.re - a.im * b.im, a.re * b.im + a.im * b.re⟩
  zero := ⟨0, 0⟩
  one := ⟨1, 0⟩
  inverse a :=
    let i := Field.inverse (a.re * a.re + a.im * a.im)
    ⟨a.re * i, (0 - a.im) * i⟩
  decEq := inferInstance

/-- A square root, if there is one, for a `p` that is 3 modulo 4: from `(x + yi)² = a`, `x²` is half of `a.re ± |a|`. -/
def squareRoot (a : Fp2 p) : Option (Fp2 p) := do
  let two : Fin p := 1 + 1
  let root ←
    if a.im = 0 then
      match Crypto.squareRoot a.re with
      | some x => some ⟨x, 0⟩
      | none => (Crypto.squareRoot (0 - a.re)).map (⟨0, ·⟩)
    else do
      let norm ← Crypto.squareRoot (a.re * a.re + a.im * a.im)
      let half := Field.inverse two
      let x ← (Crypto.squareRoot ((a.re + norm) * half)).orElse fun _ => Crypto.squareRoot ((a.re - norm) * half)
      some ⟨x, a.im * Field.inverse (two * x)⟩
  if root * root = a then some root else none

/-- An element of `Fp` times one of `Fp2`. -/
def scale (k : Fin p) (a : Fp2 p) : Fp2 p := ⟨k * a.re, k * a.im⟩

end Fp2

/-- `Fp2[w]` modulo `w⁶ - ξ`: the six coefficients, from `w⁰`'s. -/
structure Fp12 {p : Nat} (xi : Fp2 p) where
  coefficients : Vector (Fp2 p) 6

namespace Fp12

variable {p : Nat} [NeZero p] {xi : Fp2 p}

instance : One (Fp12 xi) := ⟨⟨#v[1, 0, 0, 0, 0, 0]⟩⟩

/-- The product of the polynomials, with `w⁶` read as `ξ`. -/
def mul (a b : Fp12 xi) : Fp12 xi :=
  ⟨Vector.ofFn fun k =>
    let (low, high) := (List.finRange 6).foldl (init := ((0 : Fp2 p), (0 : Fp2 p))) fun (low, high) i =>
      let x := a.coefficients[i]
      if x = 0 then (low, high)
      else
        let term := x * b.coefficients[k - i]
        if i ≤ k then (low + term, high) else (low, high + term)
    low + xi * high⟩

instance : Mul (Fp12 xi) := ⟨mul⟩

/-- Whether the element is in the subfield of degree 6: the coefficients of `w`, `w³` and `w⁵` are 0. -/
def isEven (a : Fp12 xi) : Bool :=
  a.coefficients[1] = 0 && a.coefficients[3] = 0 && a.coefficients[5] = 0

end Fp12

namespace Pairing

/-- Where the twist's point `(x, y)` lies on the curve over `Fp12`: `(x w², y w³)`, or `(x / w², y / w³)`. -/
inductive Twist where
  | divides
  | multiplies
  deriving DecidableEq, Repr

variable {p : Nat} [NeZero p]

/-- The line of a slope through the twist's point `(x, y)`, at `(px, py)`; for a `multiplies` twist, times `w³`. -/
def line (xi : Fp2 p) (twist : Twist) (slope x y : Fp2 p) (px py : Fin p) : Fp12 xi :=
  let c := slope * x - y
  let l := Fp2.scale (0 - px) slope
  match twist with
  | .divides => ⟨#v[⟨py, 0⟩, l, 0, c, 0, 0]⟩
  | .multiplies => ⟨#v[c, 0, l, ⟨py, 0⟩, 0, 0]⟩

/-- The bits below the highest set one, from the highest. -/
def lowerBits (n : Nat) : List Bool := (List.range n.log2).reverse.map n.testBit

/-- `f_{loop, Q}(P)`, for a `Q` whose order is a prime above `loop`: no slope below then has a zero denominator. -/
def miller (xi : Fp2 p) (twist : Twist) (loop : Nat) (px py : Fin p) (qx qy : Fp2 p) : Fp12 xi :=
  let step (f : Fp12 xi) (slope x y x' : Fp2 p) : Fp12 xi × Fp2 p × Fp2 p :=
    let x3 := slope * slope - x - x'
    (f * line xi twist slope x y px py, x3, slope * (x - x3) - y)
  let last := (lowerBits loop).foldl (init := ((1 : Fp12 xi), qx, qy)) fun (f, x, y) bit =>
    let doubled := step (f * f) (Weierstrass.triple (x * x) * Field.inverse (y + y)) x y x
    if bit then
      let (f, x, y) := doubled
      step f ((y - qy) * Field.inverse (x - qx)) x y qx
    else doubled
  last.1

/-- Whether a product of Miller loops has the pairing 1. The pairing is its power by `(p¹² - 1) / r`, that is, the power
`p⁶ - 1` of `h`, its power by `(p⁶ + 1) / r`. That is 1 exactly when `h` is in the subfield of `p⁶` elements. -/
def isOne {xi : Fp2 p} (order : Nat) (f : Fp12 xi) : Bool := (power f ((p ^ 6 + 1) / order)).isEven

end Pairing

end Jlvm.Crypto
