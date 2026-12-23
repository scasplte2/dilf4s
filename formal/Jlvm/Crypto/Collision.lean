import Jlvm.Crypto.Hash

/-
What the soundness theorems of the hash-based proofs conclude when a claim is false: two distinct preimages with equal
hashes, each among preimages that are named. That some collision exists says nothing, since every hash of unbounded input
has one. That one lies among the inputs hashed for one tree and one proof is what an attacker would have to bring about.
-/

namespace Jlvm.Crypto

/-- Two distinct preimages, one of each list, with equal hashes. -/
def Collides {α β : Type} (hash : α → β) (xs ys : List α) : Prop :=
  ∃ x ∈ xs, ∃ y ∈ ys, x ≠ y ∧ hash x = hash y

/-- The first such pair. -/
def findCollision {α β : Type} [DecidableEq α] [DecidableEq β] (hash : α → β) (xs ys : List α) : Option (α × α) :=
  (xs.flatMap fun x => ys.map fun y => (x, y)).find? fun (x, y) => x ≠ y ∧ hash x = hash y

/-- The pair is not only claimed to exist: a search of the two lists returns one. -/
theorem Collides.found {α β : Type} [DecidableEq α] [DecidableEq β] {hash : α → β} {xs ys : List α}
    (h : Collides hash xs ys) :
    ∃ x y, findCollision hash xs ys = some (x, y) ∧ x ∈ xs ∧ y ∈ ys ∧ x ≠ y ∧ hash x = hash y := by
  obtain ⟨x, hx, y, hy, hne, heq⟩ := h
  cases hf : findCollision hash xs ys with
  | none =>
    have := List.find?_eq_none.mp hf (x, y) (List.mem_flatMap.mpr ⟨x, hx, List.mem_map.mpr ⟨y, hy, rfl⟩⟩)
    simp [hne, heq] at this
  | some r =>
    obtain ⟨x', y'⟩ := r
    have h1 := List.find?_some hf
    obtain ⟨a, ha, hb⟩ := List.mem_flatMap.mp (List.mem_of_find?_eq_some hf)
    obtain ⟨b, hb, he⟩ := List.mem_map.mp hb
    cases he
    simp only [decide_eq_true_eq] at h1
    exact ⟨_, _, rfl, ha, hb, h1.1, h1.2⟩

theorem Collides.mono {α β : Type} {hash : α → β} {xs xs' ys ys' : List α} (h : Collides hash xs ys)
    (hx : ∀ x ∈ xs, x ∈ xs') (hy : ∀ y ∈ ys, y ∈ ys') : Collides hash xs' ys' :=
  let ⟨x, mx, y, my, h⟩ := h
  ⟨x, hx x mx, y, hy y my, h⟩

/-- Equal hashes have equal preimages or are a collision. -/
theorem eq_or_collides {α β : Type} [DecidableEq α] {hash : α → β} {xs ys : List α} {x y : α} (hx : x ∈ xs)
    (hy : y ∈ ys) (h : hash x = hash y) : x = y ∨ Collides hash xs ys :=
  if e : x = y then .inl e else .inr ⟨x, hx, y, hy, e, h⟩

end Jlvm.Crypto
