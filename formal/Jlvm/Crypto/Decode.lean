import Jlvm.Crypto.Refusal
import Jlvm.Crypto.Weighed

/-
Reading a proof's record as its schema states it (shared/schemas/merkle.cddl, trie.cddl, poseidon.cddl). A record is
checked in this order: a map, no key the schema does not allow, then its fields in schema order, each present and of
its type.
-/

namespace Jlvm.Crypto

abbrev Decoder (α : Type) := Value → Except DecodeRefusal α

namespace Decode

def refuse {α : Type} (reason : DecodeReason) : Except DecodeRefusal α := .error { reason }

/-- A refusal inside a part, with the step to that part. -/
def under {α : Type} (step : PathStep) (r : Except DecodeRefusal α) : Except DecodeRefusal α :=
  r.mapError fun e => { e with path := step :: e.path }

def mismatch {α : Type} (expected : ValueKind) (v : Value) : Except DecodeRefusal α :=
  refuse (.expectedType [expected] (.of v))

def bytes : Decoder (List UInt8)
  | .bytes b => .ok b
  | v => mismatch .bytes v

/-- An integer from 0 to `upper`. -/
def natUpTo (upper : Nat) : Decoder { n : Nat // n ≤ upper }
  | .num q =>
    if q.den = 1 then
      if h : 0 ≤ q.num ∧ q.num ≤ upper then .ok ⟨q.num.toNat, by omega⟩ else refuse (.integerRange (.of q.num) 0 upper)
    else mismatch .int (.num q)
  | v => mismatch .int v

def elements {α : Type} (element : Decoder α) : Nat → List Value → List α → Except DecodeRefusal (List α)
  | _, [], acc => .ok acc.reverse
  | i, v :: vs, acc =>
    match under (.index i) (element v) with
    | .ok x => elements element (i + 1) vs (x :: acc)
    | .error e => .error e

/-- An array, of at most `upper` elements when it is bounded. -/
def array {α : Type} (element : Decoder α) (upper : Option Nat := none) : Decoder (List α)
  | .arr xs =>
    match upper with
    | some n => if xs.length > n then refuse (.arrayLength xs.length 0 n) else elements element 0 xs []
    | none => elements element 0 xs []
  | v => mismatch .array v

/-- A record's entries: a map with no key outside `allowed`. The first unknown key is the first in canonical order. -/
def record (allowed : List String) : Decoder (List (String × Value))
  | .map es =>
    match es.filter (!allowed.contains ·.1) with
    | [] => .ok es
    | (k, _) :: more => refuse (.unknownKeys (more.length + 1) (.of k))
  | v => mismatch .map v

def optional {α : Type} (es : List (String × Value)) (key : String) (field : Decoder α) :
    Except DecodeRefusal (Option α) :=
  match Value.lookup es key with
  | some v => some <$> under (.key (.of key)) (field v)
  | none => .ok none

def required {α : Type} (es : List (String × Value)) (key : String) (field : Decoder α) : Except DecodeRefusal α :=
  match Value.lookup es key with
  | some v => under (.key (.of key)) (field v)
  | none => refuse (.missingKey (.of key))

/-- A proof, refused by its weight before it is read (conformance.md section 5). -/
def proof {α : Type} (decoder : Decoder α) (v : Weighed) : Except DecodeRefusal α :=
  if v.weight > maxProofWeight then refuse (.overWeight maxProofWeight) else decoder v.value

end Decode

end Jlvm.Crypto
