import Jlvm.SlotTheorems

/-
`get` of an array reads it as a path does (jlvm.md section 5.4). A path's index has at most 9 digits, so the two part only
in an array of more than 10^9 elements, where `get` reads those that no path names.
-/

namespace Jlvm

theorem digitValue_toDigits (n : Nat) : Json.digitValue (Nat.toDigits 10 n) = n := by
  have h := Nat.ofDigitChars_ten_toDigits (n := n)
  rw [Nat.ofDigitChars_eq_foldl] at h
  simpa only [Json.digitValue, Nat.mul_comm] using h

theorem isDigit_toDigits (n : Nat) : (Nat.toDigits 10 n).all Json.isDigit = true := by
  rw [List.all_eq_true]
  intro c hc
  have h := Nat.isDigit_of_mem_toDigits (by decide) (by decide) hc
  simpa [Json.isDigit, Char.isDigit, Char.le_def] using h

/-- No number but 0 is written with a leading zero. -/
theorem head_toDigits (n : Nat) (h : n ≠ 0) : (Nat.toDigits 10 n).head? ≠ some '0' := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    rw [Nat.toDigits_eq_ite (by decide)]
    split
    · rename_i hn
      have : ∀ m < 10, m ≠ 0 → [Nat.digitChar m].head? ≠ some '0' := by decide
      exact this n hn h
    · rename_i hn
      have hd := ih (n / 10) (by omega) (by omega)
      cases hc : Nat.toDigits 10 (n / 10) with
      | nil => exact absurd hc Nat.toDigits_ne_nil
      | cons c cs => simpa [hc] using hd

/-- An index a path writes in at most 9 digits is that index, and a longer one names nothing. -/
theorem indexOf_repr (n : Nat) : indexOf n.repr = if n < 10 ^ 9 then some n else none := by
  by_cases h0 : n = 0
  · subst h0; decide
  have hhead := head_toDigits n h0
  have hlen := Nat.length_toDigits_le_iff (n := n) (k := 9) (b := 10) (by decide) (by decide)
  have hall := isDigit_toDigits n
  have hval := digitValue_toDigits n
  unfold indexOf
  simp only [Nat.toList_repr]
  cases hc : Nat.toDigits 10 n with
  | nil => exact absurd hc Nat.toDigits_ne_nil
  | cons c cs =>
    rw [hc] at hhead hlen hall hval
    have hz : c ≠ '0' := by simpa using hhead
    simp only [List.cons.injEq, hz, false_and, ite_false, hall, hval, hlen, ne_eq, not_false_eq_true, true_and, and_true]

theorem indexOf_neg (n : Nat) : indexOf ("-" ++ n.repr) = none := by
  unfold indexOf
  have h : ("-" ++ n.repr).toList = '-' :: n.repr.toList := by simp
  simp only [h]
  have hd : Json.isDigit '-' = false := by decide
  simp [hd]

/-- What a path's step into an array finds at an integer: the element at it, where a path can write the index. -/
theorem valueStep_index (xs : List Value) (k : Int) (h : xs.length ≤ 10 ^ 9) :
    valueStep (.arr xs) (toString k) = if k < 0 then none else xs[k.toNat]? := by
  rw [Int.toString_eq_repr, Int.repr_eq_ite]
  by_cases hk : k < 0
  · rw [ite_eq_right (by omega), ite_eq_left hk]; simp only [valueStep, indexOf_neg, Option.bind_none]
  · rw [ite_eq_left (by omega), ite_eq_right hk]
    simp only [valueStep, indexOf_repr]
    split
    · rfl
    · rename_i hn
      rw [List.getElem?_eq_none (by omega)]; rfl

/-- **`get` of an array and an integer is a path's read of that element**, the default included, for an array of at most
10^9 elements. The path searches no map, so its charge there is 0. -/
theorem get_element (xs : List Value) (k : Int) (d : Option Value) (h : xs.length ≤ 10 ^ 9) :
    readFrom (.arr xs) [toString k] d = (do charge 0; liftE (get [.arr xs, .num k, d.getD .null])) := by
  have hg : get [.arr xs, .num k, d.getD .null] = .ok (elementAt xs k (d.getD .null)) := by simp [get]
  rw [hg]
  simp only [readFrom, walk, searchCharge, valueStep_index xs k h, bind_assoc, liftE]
  refine bind_congr _ fun _ => ?_
  unfold elementAt
  by_cases hk : k < 0
  · simp only [hk, ite_true]; rfl
  · simp only [hk, ite_false]
    cases xs[k.toNat]? <;> rfl

/-- Without a default, `get` has null for one. -/
theorem get_default (o k : Value) : get [o, k] = get [o, k, .null] := rfl

/-- That read costs what a path's step does: one segment, wherever the index falls. -/
theorem get_index_charge (xs rest : List Value) (k : Int) : sized .get (.arr xs :: .num k :: rest) = perPathSegment := by
  have h : ∀ (vs : List Value) i, sized.go .get vs i 0 = 0 := by
    intro vs
    induction vs with
    | nil => intro i; rfl
    | cons v vs ih => intro i; rw [sized.go]; exact ih (i + 1)
  rw [sized, h]
  simp [withMaps, getting, gasAdd, satMax, perPathSegment]

/- An index out of the array, or wider than any number an operation computes with, gives the default, and so does a null
element. Anything but an integer is no index, for the base charge alone; and only a map or an array is read. -/
#guard
  let xs : Value := .arr [.num 7, .null]
  let run (o k : Value) := get [o, k, .text "d"]
  let refuses (o k : Value) (kinds : List ValueKind) (v : Value) :=
    match run o k with
    | .ok _ => false
    | .error e => e == .type (.op .get) (.expected kinds (.of v) .argument)
  let half : Value := .num (mkRat 1 2)
  (run xs (.num 0)).toOption == some (.num 7) && get [xs, .num 1] matches .ok .null &&
    ([1, 2, -1, 2 ^ 64, -(2 ^ 64), 2 ^ 5000] : List Int).all (fun k => (run xs (.num k)).toOption == some (.text "d")) &&
    refuses xs half [.int] half && refuses xs (.text "0") [.int] (.text "0") &&
    refuses (.map []) (.num 0) [.text] (.num 0) && refuses .null half [.map, .array] .null &&
    refuses (.text "ab") (.num 0) [.map, .array] (.text "ab") &&
    [half, .text "0", .null].all (fun k => sized .get [xs, k] == 0)

/- `{"get":[xs,1]}` of a bound array costs a path's segment past the base and its arguments. -/
#guard
  let program := "{\"get\":[{\"var\":\"$xs\"},1]}"
  let o := evaluateText program "null" [("xs", .arr [.num 5, .num 6])] (2 ^ 24)
  o.result matches .ok (.num 6) &&
    o.gasUsed == programByte * program.length + dataByte * 4 + StrictOp.base .get + readCost 1 + literalGas + perPathSegment +
      resultNode + resultByte

end Jlvm

#print axioms Jlvm.get_element
#print axioms Jlvm.get_index_charge
