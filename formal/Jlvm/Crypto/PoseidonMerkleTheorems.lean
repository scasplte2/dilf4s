import Jlvm.Crypto.Collision
import Jlvm.Crypto.Ops
import Jlvm.Crypto.Results

/-
Soundness and completeness of the Poseidon Merkle paths (docs/specs/zk.md section 4), of the fold the evaluator runs.
-/

namespace Jlvm.Crypto.PoseidonMerkle

open Poseidon

/-- What a node hashes: its children, as a pair. -/
def nodeHash (c : Fr × Fr) : Fr := node c.1 c.2

abbrev Entries (depth : Nat) := List (Fin (2 ^ depth) × Fr)

/-- The leaf at a position of the tree over these entries: the last one for it, or 0, which is an empty leaf. -/
def leafAt {depth : Nat} (es : Entries depth) (i : Nat) : Fr :=
  (es.filterMap fun e => if e.1.val = i then some e.2 else none).getLast?.getD 0

/-- The entries of the left half, as `treeRoot` takes them. -/
def lowHalf {d : Nat} (es : Entries (d + 1)) : Entries d :=
  es.filterMap fun (i, x) => if h : i.val < 2 ^ d then some (⟨i.val, h⟩, x) else none

/-- And those of the right half, at their positions in it. -/
def highHalf {d : Nat} (es : Entries (d + 1)) : Entries d :=
  es.filterMap fun (i, x) =>
    if h : i.val < 2 ^ d then none else some (⟨i.val - 2 ^ d, by have := i.isLt; omega⟩, x)

theorem treeRoot_nil (d : Nat) : treeRoot d [] = zero d := by cases d <;> rfl

theorem treeRoot_succ (d : Nat) (es : Entries (d + 1)) :
    treeRoot (d + 1) es = nodeHash (treeRoot d (lowHalf es), treeRoot d (highHalf es)) := by
  cases es with
  | nil => simp only [lowHalf, highHalf, List.filterMap_nil, treeRoot_nil]; rfl
  | cons e es => rfl

theorem filterMap_congr {α β : Type} {f g : α → Option β} (h : ∀ a, f a = g a) (xs : List α) :
    xs.filterMap f = xs.filterMap g := by rw [funext h]

theorem treeRoot_zero (es : Entries 0) (i : Nat) (h : i < 1) : treeRoot 0 es = leafAt es i := by
  cases es with
  | nil => rfl
  | cons e es =>
    have : ((e :: es).filterMap fun e => if e.1.val = i then some e.2 else none) = (e :: es).map (·.2) := by
      rw [← List.filterMap_eq_map]
      exact filterMap_congr (fun a => ite_eq_left (by have := a.1.isLt; omega)) _
    unfold leafAt
    rw [this, List.getLast?_map, List.getLast?_eq_some_getLast (by simp)]; rfl

theorem leafAt_low {d : Nat} (es : Entries (d + 1)) (i : Nat) (h : i < 2 ^ d) :
    leafAt (lowHalf es) i = leafAt es i := by
  unfold leafAt lowHalf
  rw [List.filterMap_filterMap]
  congr 2
  refine filterMap_congr (fun e => ?_) es
  by_cases h1 : e.1.val < 2 ^ d
  · simp [h1]
  · simp [h1, show e.1.val ≠ i by omega]

theorem leafAt_high {d : Nat} (es : Entries (d + 1)) (i : Nat) (h : 2 ^ d ≤ i) :
    leafAt (highHalf es) (i - 2 ^ d) = leafAt es i := by
  unfold leafAt highHalf
  rw [List.filterMap_filterMap]
  congr 2
  refine filterMap_congr (fun e => ?_) es
  by_cases h1 : e.1.val < 2 ^ d
  · simp [h1, show e.1.val ≠ i by omega]
  · simp only [h1, dite_false, Option.bind_some]
    by_cases h2 : e.1.val = i
    · simp [h2]
    · simp [h2, show e.1.val - 2 ^ d ≠ i - 2 ^ d by omega]

/-- What the tree over these entries hashes: every node's children, from the root. -/
def treePairs : (depth : Nat) → Entries depth → List (Fr × Fr)
  | 0, _ => []
  | d + 1, es => (treeRoot d (lowHalf es), treeRoot d (highHalf es)) ::
      (treePairs d (lowHalf es) ++ treePairs d (highHalf es))

/-! ### The fold, from the root -/

/-- What `fold` hashes, the root's children first. -/
def foldPairs (position : Nat) (leaf : Fr) : List Fr → List (Fr × Fr)
  | [] => []
  | s :: ss =>
    let below := fold position leaf ss
    (if position.testBit ss.length then (s, below) else (below, s)) :: foldPairs position leaf ss

theorem fold_cons (position : Nat) (leaf s : Fr) (ss : List Fr) :
    fold position leaf (s :: ss) = nodeHash (if position.testBit ss.length then (s, fold position leaf ss)
      else (fold position leaf ss, s)) := by
  unfold fold
  rw [List.reverse_cons, List.zipIdx_append, List.foldl_append]
  simp only [List.zipIdx_cons, List.zipIdx_nil, List.foldl_cons, List.foldl_nil, List.length_reverse, Nat.zero_add]
  split <;> rfl

/-- The fold reads the position's low bits alone, one for each sibling. -/
theorem fold_congr (a b : Nat) (leaf : Fr) : (ss : List Fr) → (∀ i < ss.length, a.testBit i = b.testBit i) →
    fold a leaf ss = fold b leaf ss ∧ foldPairs a leaf ss = foldPairs b leaf ss
  | [], _ => ⟨rfl, rfl⟩
  | s :: ss, h => by
    have ih := fold_congr a b leaf ss fun i hi => h i (by simp only [List.length_cons]; omega)
    have hb := h ss.length (by simp)
    simp only [fold_cons, foldPairs, ih.1, ih.2, hb, and_self]

theorem testBit_top {d i : Nat} (h : i < 2 ^ (d + 1)) : i.testBit d = decide (2 ^ d ≤ i) := by
  by_cases hl : i < 2 ^ d
  · rw [Nat.testBit_lt_two_pow hl]; simp; omega
  · rw [Nat.testBit_eq_decide_div_mod_eq]
    have : i / 2 ^ d = 1 := Nat.div_eq_of_lt_le (by omega) (by rw [Nat.pow_succ] at h; omega)
    simp [this]; omega

theorem testBit_below {d i j : Nat} (h : 2 ^ d ≤ i) (hj : j < d) :
    i.testBit j = (i - 2 ^ d).testBit j := by
  have e : i = 2 ^ d + (i - 2 ^ d) := by omega
  conv => lhs; rw [e]
  exact Nat.testBit_two_pow_add_gt hj _

/-- **A path binds its leaf.** If a leaf folds along as many siblings as the tree is deep to that tree's root, it is the
tree's leaf at the position (0 where nothing was inserted), or two distinct pairs of children hash alike, one of them a
node of the tree and one hashed by the verifier. -/
theorem fold_sound : (d : Nat) → (es : Entries d) → (position : Nat) → (leaf : Fr) → (siblings : List Fr) →
    position < 2 ^ d → siblings.length = d → fold position leaf siblings = treeRoot d es →
    leafAt es position = leaf ∨ Collides nodeHash (treePairs d es) (foldPairs position leaf siblings)
  | 0, es, i, leaf, [], hi, _, h => by left; rw [← treeRoot_zero es i hi, ← h]; rfl
  | d + 1, es, i, leaf, s :: ss, hi, hl, h => by
    have hl : ss.length = d := by simpa using hl
    rw [fold_cons, treeRoot_succ, hl, testBit_top hi] at h
    simp only [foldPairs, treePairs, hl, testBit_top hi]
    rcases eq_or_collides List.mem_cons_self List.mem_cons_self h.symm with e | c
    · by_cases hs : 2 ^ d ≤ i
      · simp only [hs, decide_true, ite_true, Prod.mk.injEq] at e
        have hc := fold_congr i (i - 2 ^ d) leaf ss fun j hj => testBit_below hs (hl ▸ hj)
        rcases fold_sound d (highHalf es) (i - 2 ^ d) leaf ss (by rw [Nat.pow_succ] at hi; omega) hl
          (by rw [← hc.1, ← e.2]) with r | c
        · exact .inl (by rw [← leafAt_high es i hs, r])
        · rw [← hc.2] at c
          exact .inr (c.mono (fun _ h => List.mem_cons_of_mem _ (List.mem_append_right _ h))
            fun _ h => List.mem_cons_of_mem _ h)
      · simp only [hs, decide_false, Bool.false_eq_true, ite_false, Prod.mk.injEq] at e
        rcases fold_sound d (lowHalf es) i leaf ss (by omega) hl e.1.symm with r | c
        · exact .inl (by rw [← leafAt_low es i (by omega), r])
        · exact .inr (c.mono (fun _ h => List.mem_cons_of_mem _ (List.mem_append_left _ h))
            fun _ h => List.mem_cons_of_mem _ h)
    · exact .inr c

/-- The siblings on the way to a position, from the root. -/
def siblingsAt : (depth : Nat) → Entries depth → Nat → List Fr
  | 0, _, _ => []
  | d + 1, es, i =>
    if 2 ^ d ≤ i then treeRoot d (lowHalf es) :: siblingsAt d (highHalf es) (i - 2 ^ d)
    else treeRoot d (highHalf es) :: siblingsAt d (lowHalf es) i

theorem length_siblingsAt : (d : Nat) → (es : Entries d) → (i : Nat) → (siblingsAt d es i).length = d
  | 0, _, _ => rfl
  | d + 1, es, i => by unfold siblingsAt; split <;> simp [length_siblingsAt d]

/-- **Every honest path folds to the root**, an empty leaf's (0) included. `pmt_verify` also bounds the depth, which this
does not speak of. -/
theorem fold_complete : (d : Nat) → (es : Entries d) → (i : Nat) → i < 2 ^ d →
    fold i (leafAt es i) (siblingsAt d es i) = treeRoot d es
  | 0, es, i, hi => (treeRoot_zero es i hi).symm
  | d + 1, es, i, hi => by
    unfold siblingsAt
    by_cases hs : 2 ^ d ≤ i
    · rw [ite_eq_left hs, fold_cons, length_siblingsAt, testBit_top hi, treeRoot_succ, ← leafAt_high es i hs,
        (fold_congr i (i - 2 ^ d) _ _ fun j hj => testBit_below hs (by rwa [length_siblingsAt] at hj)).1,
        fold_complete d (highHalf es) (i - 2 ^ d) (by rw [Nat.pow_succ] at hi; omega)]
      simp [hs]
    · rw [ite_eq_right hs, fold_cons, length_siblingsAt, testBit_top hi, treeRoot_succ, ← leafAt_low es i (by omega),
        fold_complete d (lowHalf es) i (by omega)]
      simp [hs]

/-! ### The checks that fold -/

/-- `fold_sound` for a decoded proof, checked at the depth the verifier gives, which must be the tree's. -/
theorem verify_sound (d : Nat) (es : Entries d) (leaf : Fr) (proof : Proof)
    (h : verify (treeRoot d es) leaf proof d = .ok true) :
    leafAt es proof.position = leaf ∨
      Collides nodeHash (treePairs d es) (foldPairs proof.position leaf proof.siblings) := by
  unfold verify checkDepth checkCount at h
  split at h
  · simp only [bind, Except.bind, Int.toNat_natCast] at h
    split at h
    · cases h
    · next hc =>
      split at hc
      · next hl =>
        simp only [pure, Except.pure, Except.ok.injEq, decide_eq_true_eq] at h
        exact fold_sound d es _ leaf _ (hl ▸ proof.position.isLt) hl h
      · cases hc
  · cases h

/-- **`pmt_verify` is sound**: `fold_sound` for the operation the evaluator runs. When it answers `true` for a tree's root
at the tree's own depth, the claimed leaf is the tree's at the index given, or there is a collision between the tree and
the fold of the siblings given. -/
theorem runPmt_sound (d : Nat) (es : Entries d) (root leaf index siblings depth : Weighed)
    (hr : Args.element .root root.value = .ok (treeRoot d es)) (hd : Args.int .depth depth.value = .ok d)
    (h : runPmt [root, leaf, index, siblings, depth] = .ok (.bool true)) :
    ∃ (x : Fr) (i : Nat) (given : List Value) (path : List Fr), Args.element .leaf leaf.value = .ok x ∧
      Args.int .index index.value = .ok i ∧ i < 2 ^ d ∧ Args.array .siblings siblings.value = .ok given ∧
      Args.elements .sibling given = .ok path ∧ path.length = d ∧
      (leafAt es i = x ∨ Collides nodeHash (treePairs d es) (foldPairs i x path)) := by
  unfold runPmt at h
  simp only [hr, hd] at h
  obtain ⟨_, h1, h⟩ := bind_ok h; cases h1
  obtain ⟨x, hx, h⟩ := bind_ok h
  obtain ⟨n, hn, h⟩ := bind_ok h
  obtain ⟨vs, hv, h⟩ := bind_ok h
  obtain ⟨_, h1, h⟩ := bind_ok h; cases h1
  obtain ⟨d', hd', h⟩ := bind_ok h
  obtain ⟨_, hc, h⟩ := bind_ok h
  obtain ⟨i, hi, h⟩ := bind_ok h
  obtain ⟨path, hp, h⟩ := bind_ok h
  have hd' := mapError_ok hd'
  have hc := mapError_ok hc
  have hi := mapError_ok hi
  obtain rfl : d = d' := by
    unfold checkDepth at hd'; split at hd'
    · simpa using hd'
    · cases hd'
  have hl : vs.length = d := by
    unfold checkCount at hc; split at hc
    · assumption
    · cases hc
  have hi : n = (i.val : Int) := by
    unfold checkPosition at hi; split at hi
    · split at hi
      · cases hi; simp; omega
      · cases hi
    · cases hi
  have hlen : path.length = d := by rw [length_mapM _ _ hp, List.length_zipIdx, hl]
  simp only [pure, Except.pure, Except.ok.injEq, Value.bool.injEq, decide_eq_true_eq] at h
  exact ⟨x, i, vs, path, hx, by rw [hn, hi], i.isLt, hv, hp, hlen, fold_sound d es i x path i.isLt hlen h⟩

end Jlvm.Crypto.PoseidonMerkle
