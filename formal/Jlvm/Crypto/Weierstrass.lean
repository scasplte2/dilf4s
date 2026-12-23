import Jlvm.Crypto.Field

/-
Points of `y² = x³ + b` in homogeneous coordinates, `x = X/Z` and `y = Y/Z`. One addition formula covers every pair
of points, equal, opposite and the identity included: Renes, Costello and Batina's (2016, equation 1 with `a = 0`),
which is complete on a curve with no point of order 2, as each curve here is.
-/

namespace Jlvm.Crypto.Weierstrass

structure Point (F : Type) where
  x : F
  y : F
  z : F

variable {F : Type} [Field F]

def identity : Point F := ⟨0, 1, 0⟩

/-- Coordinates that satisfy the curve's equation: every point but the identity. What decodes a point gives one. -/
structure Affine (b : F) where
  x : F
  y : F
  onCurve : y * y = x * x * x + b

def Affine.ofCoordinates (b x y : F) : Option (Affine b) :=
  if h : y * y = x * x * x + b then some ⟨x, y, h⟩ else none

def Affine.point {b : F} (a : Affine b) : Point F := ⟨a.x, a.y, 1⟩

/-- Three times an element. -/
@[inline] def triple (a : F) : F := a + a + a

/-- The sum, on the curve with constant `b`. -/
@[specialize]
def add (b : F) (p q : Point F) : Point F :=
  let xx := p.x * q.x
  let yy := p.y * q.y
  let bzz := triple (b * (p.z * q.z))
  let xy := p.x * q.y + q.x * p.y
  let yz := p.y * q.z + q.y * p.z
  let bxz := triple (b * (p.x * q.z + q.x * p.z))
  ⟨xy * (yy - bzz) - yz * bxz, triple xx * bxz + (yy + bzz) * (yy - bzz), yz * (yy + bzz) + xy * triple xx⟩

def neg (p : Point F) : Point F := ⟨p.x, 0 - p.y, p.z⟩

/-- `n` times a point, by doubling. -/
@[specialize]
def mul (b : F) (n : Nat) (p : Point F) : Point F :=
  if n = 0 then identity
  else
    let half := mul b (n / 2) (add b p p)
    if n % 2 = 1 then add b p half else half
termination_by n
decreasing_by omega

/-- The coordinates, or `none` for the identity. -/
@[specialize]
def affine (p : Point F) : Option (F × F) :=
  if p.z = 0 then none
  else
    let i := Field.inverse p.z
    some (p.x * i, p.y * i)

def isIdentity (p : Point F) : Bool := p.z = 0

/-- Whether `n` times the point is the identity: with `n` the group's order, whether the point is in it. -/
def killedBy (b : F) (n : Nat) (p : Point F) : Bool := isIdentity (mul b n p)

end Jlvm.Crypto.Weierstrass
