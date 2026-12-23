import Jlvm.Value

/-
A value with its weight, computed once. The verifiers refuse a proof or a claim over `MaxProofWeight` from its weight
alone (docs/specs/conformance.md section 5), and a value whose parts are shared can weigh far more than it takes to
build, so its weight is carried rather than walked.
-/

namespace Jlvm.Crypto

/-- `MaxProofWeight`, 2^24 (conformance.md section 5). -/
def maxProofWeight : Nat := 2 ^ 24

structure Weighed where
  value : Value
  weight : Nat
  exact : weight = value.weight

namespace Weighed

/-- A value, weighed by walking it. -/
def of (v : Value) : Weighed := ⟨v, v.weight, rfl⟩

/-- An array, weighed from its elements' weights. -/
def arr (xs : List Weighed) : Weighed where
  value := .arr (xs.map (·.value))
  weight := xs.foldl (fun n x => min (n + x.weight) satMax) 1
  exact := by simp only [Value.weight_arr, List.foldl_map, Weighed.exact]

/-- A map, weighed from its values' weights. Its entries are given in canonical key order, and a null value is no entry
(canonical-encoding.md section 1). -/
def map (es : List (String × Weighed)) : Weighed :=
  let es := es.filter fun e => !e.2.value.isNull
  { value := .map (es.map fun e => (e.1, e.2.value))
    weight := es.foldl (fun n e => min (n + (1 + e.1.utf8ByteSize + e.2.weight)) satMax) 1
    exact := by simp only [Value.weight_map, List.foldl_map, Weighed.exact] }

/-- The saturated sum of several values' weights. -/
def total (xs : List Weighed) : Nat := xs.foldl (fun n x => min (n + x.weight) satMax) 0

end Weighed

end Jlvm.Crypto
