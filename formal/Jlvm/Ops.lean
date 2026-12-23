import Jlvm.Cbor
import Jlvm.Program

/-
What the strict operations compute on evaluated arguments (docs/specs/jlvm.md sections 2, 3 and 5), and the bounds every
value they read or build is checked against. Nothing here is metered: `Eval.lean` charges for an operation before it
runs one of these. An operation checks its arguments in the fixed order jlvm.md section 3 makes part of the language.
-/

namespace Jlvm

/-! ### Bounds (jlvm.md section 2) -/

def maxNumberBits : Nat := 4096
def maxWeight : Nat := 2 ^ 24

/-- A number operand within the number bound: not a number is `Type`, too wide `Limit`. -/
def numeric (op : Op) : Value → Except Err Rat
  | .num q => if bitLength q.num ≤ maxNumberBits ∧ natBits q.den ≤ maxNumberBits then .ok q else .error .limit
  | _ => .error (.type (.op op))

/-- An integer operand within the number bound: anything else is `Type`, too wide `Limit`. -/
def integral (op : Op) : Value → Except Err Int
  | .num q =>
    if q.den ≠ 1 then .error (.type (.op op))
    else if bitLength q.num ≤ maxNumberBits then .ok q.num else .error .limit
  | _ => .error (.type (.op op))

/-- A number result within the number bound. -/
def numResult (q : Rat) : Except Err Value :=
  if bitLength q.num ≤ maxNumberBits ∧ natBits q.den ≤ maxNumberBits then .ok (.num q) else .error .limit

/-- A built value within the depth and weight bounds (`CanonicalValue.array` and `Values.bounded`). -/
def bounded (v : Value) : Except Err Value :=
  if v.depth > 256 then .error .limit else if v.weight > maxWeight then .error .limit else .ok v

/-! ### Strict operations -/

def unary (op : Op) (vs : List Value) (f : Value → Except Err Value) : Except Err Value :=
  match vs with
  | [a] => f a
  | _ => .error (.arity (.op op))

def binary (op : Op) (vs : List Value) (f : Value → Value → Except Err Value) : Except Err Value :=
  match vs with
  | [a, b] => f a b
  | _ => .error (.arity (.op op))

/-- Text by code point (the order of UTF-8 bytes), numbers exactly; anything else cannot be ordered. -/
def compareValues (op : Op) (a b : Value) : Except Err Ordering :=
  match a, b with
  | .text x, .text y => .ok (compare x y)
  | .num _, .num _ => do
    let x ← numeric op a
    let y ← numeric op b
    pure (if x < y then .lt else if x = y then .eq else .gt)
  | _, _ => .error (.type (.op op))

/-- What `compareValues` checks before it compares: both text, or both numbers within the bound, first then second. -/
def comparable (op : Op) (a b : Value) : Except Err Unit :=
  match a, b with
  | .text _, .text _ => .ok ()
  | .num _, .num _ => do
    let _ ← numeric op a
    let _ ← numeric op b
    pure ()
  | _, _ => .error (.type (.op op))

def ordering (op : Op) (vs : List Value) (holds : Ordering → Bool) (between : Bool) : Except Err Value :=
  match vs with
  | [a, b] => do pure (.bool (holds (← compareValues op a b)))
  | [a, b, c] =>
    if between then do
      -- cheap checks first: both pairs' kinds and widths before either comparison (conformance.md section 5)
      comparable op a b
      comparable op b c
      let x ← compareValues op a b
      let y ← compareValues op b c
      pure (.bool (holds x && holds y))
    else .error (.arity (.op op))
  | _ => .error (.arity (.op op))

/-- An exact decimal, when the rational terminates (`Ratio.toDecimalString`). -/
def decimal (q : Rat) : Option String :=
  if q.den = 1 then some (toString q.num) else
    let rec twos (d k : Nat) (fuel : Nat) : Nat × Nat :=
      match fuel with
      | 0 => (d, k)
      | f + 1 => if d % 2 = 0 ∧ d > 0 then twos (d / 2) (k + 1) f else (d, k)
    let rec fives (d k : Nat) (fuel : Nat) : Nat × Nat :=
      match fuel with
      | 0 => (d, k)
      | f + 1 => if d % 5 = 0 ∧ d > 0 then fives (d / 5) (k + 1) f else (d, k)
    let (d1, a) := twos q.den 0 (natBits q.den)
    let (d2, c) := fives d1 0 (natBits q.den)
    if d2 ≠ 1 then none else
      let s := max a c
      let scaled := q.num.natAbs * 5 ^ (s - c) * 2 ^ (s - a)
      let digits := (toString scaled).toList
      let padded := List.replicate (s + 1 - digits.length) '0' ++ digits
      let intPart := padded.take (padded.length - s)
      let frac := padded.drop (padded.length - s)
      some ((if q.num < 0 then "-" else "") ++ String.ofList intPart ++ "." ++ String.ofList frac)

/-- A piece's kind and, when it is a number, its bound: checked for every piece of `cat` before any is rendered (cheap
checks first, conformance.md section 5), so a later piece's kind or width is refused before an earlier number's
decimal is written (jlvm.md section 3, "Which refusal comes first"). -/
def renderable (op : Op) : Value → Except Err Unit
  | .text _ | .null | .bool _ => .ok ()
  | .num q => do
    let _ ← numeric op (.num q)
    pure ()
  | _ => .error (.type (.op op))

/-- A piece of `cat`: text, a number (exact decimal) or a boolean; null is empty. Every piece is `renderable` first. -/
def piece (op : Op) : Value → Except Err String
  | .text s => .ok s
  | .null => .ok ""
  | .bool b => .ok (if b then "true" else "false")
  | .num q =>
    if q.den = 1 then
      if bitLength q.num ≤ maxNumberBits then .ok (toString q.num) else .error .limit
    else do
      let r ← numeric op (.num q)
      match decimal r with
      | some s => pure s
      | none => throw (.arithmetic (.op op))
  | _ => .error (.type (.op op))

def isArr : Value → Bool
  | .arr _ => true
  | _ => false

def isBytes : Value → Bool
  | .bytes _ => true
  | _ => false

def isMap : Value → Bool
  | .map _ => true
  | _ => false

/-- An array argument's elements, any other argument itself (`merge` and `cat` of arrays). -/
def spreadOne : Value → List Value
  | .arr xs => xs
  | v => [v]

/-- The numbers `cat` renders, priced before rendering. -/
def catRendered (vs : List Value) : List Value :=
  if !vs.isEmpty ∧ (vs.all isArr ∨ vs.all isBytes) then [] else vs.filter (fun | .num _ => true | _ => false)

/-- `cat`: text, numbers and booleans, null as empty; arrays when every argument is one, bytes likewise. -/
def cat (vs : List Value) : Except Err Value :=
  if !vs.isEmpty ∧ vs.all isArr then bounded (.arr (vs.flatMap spreadOne))
  else if !vs.isEmpty ∧ vs.all isBytes then
    let bs := vs.flatMap (fun | .bytes b => b | _ => [])
    if 1 + bs.length > maxWeight then .error .limit else bounded (.bytes bs)
  else do
    let _ ← vs.mapM (renderable .cat)
    let ps ← vs.mapM (piece .cat)
    let s := String.join ps
    if 1 + s.utf8ByteSize > maxWeight then throw .limit
    bounded (.text s)

/-- The refusal an evaluation ends with, for the examples below. -/
private def refusalOf : Except Err Value → Option Err
  | .error e => some e
  | .ok _ => none

/- Every piece's kind and width before any is rendered: 1/3 beside a map is `Type`, and beside a number past the bound
`Limit`, not `Arithmetic` (1/3 has no terminating decimal); 1/3 alone is `Arithmetic`. -/
example : refusalOf (cat [.num (1 / 3), .map []]) = some (.type (.op .cat)) := by decide +kernel
example : refusalOf (cat [.num (1 / 3), .num (2 ^ 4096)]) = some .limit := by decide +kernel
example : refusalOf (cat [.num (1 / 3)]) = some (.arithmetic (.op .cat)) := by decide +kernel

/-- `merge`: maps left to right, the last key winning; otherwise arrays concatenated and other values appended. -/
def merge (vs : List Value) : Except Err Value :=
  if vs.all isMap then
    let es := vs.foldl (fun acc v => match v with
      | .map es => es.foldl (fun acc (k, x) => Value.insertEntry k x acc) acc
      | _ => acc) []
    bounded (.map es)
  else bounded (.arr (vs.flatMap spreadOne))

def subtract (vs : List Value) : Except Err Value := do
  let qs ← vs.mapM (numeric .sub)
  match qs with
  | [a] => numResult (-a)
  | [a, b] => numResult (a - b)
  | _ => throw (.arity (.op .sub))

def numUnary (op : Op) (vs : List Value) (f : Rat → Rat) : Except Err Value :=
  unary op vs (fun v => do numResult (f (← numeric op v)))

/-- Both operands are read, first then second, before the operation runs. -/
def numBinary (op : Op) (vs : List Value) (f : Rat → Rat → Except Err Rat) : Except Err Value :=
  binary op vs (fun a b => do
    let x ← numeric op a
    let y ← numeric op b
    numResult (← f x y))

def divide (a b : Rat) : Except Err Rat :=
  if b = 0 then .error (.arithmetic (.op .div)) else .ok (a / b)

/-- `a - b·trunc(a/b)`, with the sign of `a`. -/
def remainder (a b : Rat) : Except Err Rat :=
  if b = 0 then .error (.arithmetic (.op .mod)) else
    let q := a / b
    .ok (a - b * (q.num.tdiv q.den : Int))

/-- The largest integer at most `q`: `Int`'s division rounds down for a positive divisor. -/
def floorOf (q : Rat) : Int := q.num / (q.den : Int)

def ceilOf (q : Rat) : Int := -(-q.num / (q.den : Int))

/-- The nearest integer, a tie to the even one. -/
def roundHalfEven (q : Rat) : Int :=
  let low := floorOf q
  let twice := 2 * (q.num - low * q.den)
  if twice < q.den then low else if twice > q.den then low + 1 else if low % 2 = 0 then low else low + 1

/-- The nearest integer, a tie away from zero. -/
def roundHalfUp (q : Rat) : Int :=
  let magnitude : Int := (2 * q.num.natAbs + q.den) / (2 * q.den)
  if q.num < 0 then -magnitude else magnitude

/-- The largest exponent magnitude `pow` takes (`jlvm-max-exponent`). -/
def maxExponent : Nat := 999

/-- An integer power. Its exponent's range is checked first, then the result's size, before anything is raised: the wider
part's bit length times the exponent's magnitude, against the number bound. That product is an upper
bound of the result's bits, so a power that would fit can be refused too (`16^999`). Then 0 to a negative power divides by zero. -/
def power (base exponent : Rat) : Except Err Rat :=
  if exponent.den ≠ 1 ∨ exponent.num.natAbs > maxExponent then .error (.arithmetic (.op .pow))
  else
    let e := exponent.num.natAbs
    if max (bitLength base.num) (natBits base.den) * e > maxNumberBits then .error .limit
    else if exponent.num ≥ 0 then .ok (mkRat (base.num ^ e) (base.den ^ e))
    else if base = 0 then .error (.arithmetic (.op .pow))
    else .ok (mkRat ((base.num.sign * base.den) ^ e) (base.num.natAbs ^ e))

/-- `count` of an array alone: its length. -/
def countOf : Value → Except Err Value
  | .arr xs => .ok (.num (xs.length : Int))
  | _ => .error (.type (.op .count))

end Jlvm
