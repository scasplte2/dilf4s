import Jlvm.Crypto.MerkleTheorems

/-
Soundness of the Merkle consistency proofs (docs/specs/merkle.md section 3), of the verifier the evaluator runs.
-/

namespace Jlvm.Crypto.Merkle

/-! ### A root binds its leaves -/

/-- Two lists of one length with one root are one list, or there is a collision. -/
theorem treeHash_binds (p : Profile) (xs ys : List Digest) (hl : xs.length = ys.length)
    (h : treeHash p xs = treeHash p ys) :
    xs = ys ∨ Collides Algorithm.sha256.hash (treeInputs p xs) (treeInputs p ys) := by
  by_cases h2 : 2 ≤ xs.length
  · rw [treeHash_split p xs h2, treeHash_split p ys (by omega), p.node_eq, p.node_eq] at h
    rw [treeInputs_split p xs h2, treeInputs_split p ys (by omega)]
    rw [← hl] at h ⊢
    have hk : 2 ^ (xs.length - 1).log2 ≤ xs.length - 1 := Nat.log2_self_le (by omega)
    have h0 : 0 < 2 ^ (xs.length - 1).log2 := Nat.two_pow_pos _
    generalize 2 ^ (xs.length - 1).log2 = k at *
    rcases eq_or_collides List.mem_cons_self List.mem_cons_self h with e | c
    · obtain ⟨e1, e2⟩ := p.nodeInput_inj e
      have lt : (xs.take k).length = (ys.take k).length := by simp [hl]
      have ld : (xs.drop k).length = (ys.drop k).length := by simp [hl]
      rcases treeHash_binds p _ _ lt e1 with r1 | c
      · rcases treeHash_binds p _ _ ld e2 with r2 | c
        · left; rw [← List.take_append_drop k xs, ← List.take_append_drop k ys, r1, r2]
        · exact .inr (c.mono (fun _ h => List.mem_cons_of_mem _ (List.mem_append_right _ h))
            fun _ h => List.mem_cons_of_mem _ (List.mem_append_right _ h))
      · exact .inr (c.mono (fun _ h => List.mem_cons_of_mem _ (List.mem_append_left _ h))
          fun _ h => List.mem_cons_of_mem _ (List.mem_append_left _ h))
    · exact .inr c
  · match xs, ys, hl with
    | [], [], _ => exact .inl rfl
    | [x], [y], _ => rw [treeHash_one, treeHash_one] at h; exact .inl (by rw [h])
    | _ :: _ :: _, _, _ => simp at h2
termination_by xs.length
decreasing_by all_goals simp only [List.length_take, List.length_drop]; omega

/-- The leaves' bytes too: a root and a size fix them, or there is a collision. -/
theorem rootOf_binds (p : Profile) (xs ys : List (List UInt8)) (hl : xs.length = ys.length)
    (h : rootOf p xs = rootOf p ys) : xs = ys ∨ Collides Algorithm.sha256.hash (dataInputs p xs) (dataInputs p ys) := by
  rcases treeHash_binds p _ _ (by simp [hl]) h with h | c
  · rcases leaves xs ys hl h with h | c
    · exact .inl h
    · exact .inr (c.mono (fun _ h => List.mem_append_left _ h) fun _ h => List.mem_append_left _ h)
  · exact .inr (c.mono (fun _ h => List.mem_append_right _ h) fun _ h => List.mem_append_right _ h)
where
  leaves : (xs ys : List (List UInt8)) → xs.length = ys.length → xs.map p.leaf = ys.map p.leaf →
      xs = ys ∨ Collides Algorithm.sha256.hash (xs.map p.leafInput) (ys.map p.leafInput)
    | [], [], _, _ => .inl rfl
    | x :: xs, y :: ys, hl, h => by
      simp only [List.map_cons, List.cons.injEq, p.leaf_eq] at h
      rcases eq_or_collides List.mem_cons_self List.mem_cons_self h.1 with e | c
      · rcases leaves xs ys (by simpa using hl) (by simpa [p.leaf_eq] using h.2) with r | c
        · exact .inl (by rw [p.leafInput_inj e, r])
        · exact .inr (c.mono (fun _ h => List.mem_cons_of_mem _ h) fun _ h => List.mem_cons_of_mem _ h)
      · exact .inr c

/-! ### The climb -/

theorem pairUp_take (p : Profile) (xs : List Digest) (k : Nat) (h : 2 * k ≤ xs.length) :
    pairUp p (xs.take (2 * k)) = (pairUp p xs).take k := by
  have ht : (xs.take (2 * k)).length = 2 * k := by rw [List.length_take]; omega
  have hs := pairUp_append p (xs.drop (2 * k)) (xs.take (2 * k)) (by omega)
  rw [List.take_append_drop] at hs
  rw [hs, List.take_left' (by rw [length_pairUp]; omega)]

/-- The old tree's level under a promoted last node. -/
theorem pairUp_take_promoted (p : Profile) (xs : List Digest) (i : Nat) (r : Digest) (hi : i ≤ xs.length)
    (h : i % 2 = 0) : pairUp p (xs.take i ++ [r]) = (pairUp p xs).take (i / 2) ++ [r] := by
  have e : i = 2 * (i / 2) := by omega
  rw [pairUp_append p _ _ (by rw [List.length_take]; omega)]
  conv => lhs; rw [e]
  rw [pairUp_take p xs (i / 2) (by omega)]; rfl

/-- The old tree's level when its last node has a neighbour. -/
theorem pairUp_take_paired (p : Profile) (xs : List Digest) (i : Nat) (c r : Digest) (hc : xs[i - 1]? = some c)
    (h : i % 2 = 1) : pairUp p (xs.take i ++ [r]) = (pairUp p xs).take (i / 2) ++ [p.node c r] := by
  have hi := (List.getElem?_eq_some_iff.mp hc).1
  have e : i = 2 * (i / 2) + 1 := by omega
  have e' : i - 1 = 2 * (i / 2) := by omega
  rw [e'] at hc
  have : xs.take i ++ [r] = xs.take (2 * (i / 2)) ++ [c, r] := by
    conv => lhs; rw [e]
    rw [List.take_add_one, hc]; simp
  rw [this, pairUp_append p _ _ (by rw [List.length_take]; omega), pairUp_take p xs (i / 2) (by omega)]; rfl

/-- `climb_promoted`, of the climb for two trees. -/
theorem climbConsistency_promoted (p : Profile) (cs : List Digest) {n : Nat} (fr sr : Digest) (h : n % 2 = 0)
    (h0 : n ≠ 0) : climbConsistency p cs n n fr sr = climbConsistency p cs (n / 2) (n / 2) fr sr := by
  have h2 : n / 2 ≠ 0 := by omega
  cases cs with
  | nil => simp [climbConsistency, h0, h2]
  | cons c cs => simp only [climbConsistency, h0, h2, ite_false, or_true, ite_true, shiftToOdd_even h h0]

/-- A climb from the old tree's last node on a level, `fr` in the old tree and `sr` in the new one. If the new root is
the new level's, then `sr` is that level's node, and the old root is that of the nodes before it and `fr`. -/
theorem climbConsistency_sound (p : Profile) (sn : Nat) (xs : List Digest) (fn : Nat) (cs : List Digest)
    (fr sr old : Digest) (hl : xs.length = sn + 1) (hf : fn ≤ sn)
    (h : climbConsistency p cs fn sn fr sr = .ok (old, treeHash p xs)) :
    (xs[fn]? = some sr ∧ old = treeHash p (xs.take fn ++ [fr])) ∨
      Collides Algorithm.sha256.hash (treeInputs p xs) (climbInputs p cs fn sn sr) := by
  by_cases h0 : sn = 0
  · subst h0
    obtain rfl : fn = 0 := by omega
    match xs, hl with
    | [d], _ =>
      cases cs with
      | nil => simp [climbConsistency, treeHash_one] at h; simp [h, treeHash_one]
      | cons c cs => simp [climbConsistency] at h
  · obtain ⟨ht, hli, hti⟩ := pairUp_tree p xs
    have hu : (pairUp p xs).length = sn / 2 + 1 := by rw [length_pairUp]; omega
    obtain ⟨x, hx⟩ : ∃ x, xs[fn]? = some x := ⟨_, List.getElem?_eq_getElem (by omega)⟩
    rw [← ht] at h
    by_cases he : fn % 2 = 0 ∧ fn = sn
    · obtain ⟨he, rfl⟩ := he
      rw [climbConsistency_promoted p cs fr sr he h0] at h
      rw [(climb_promoted p cs sr he h0).2]
      refine (climbConsistency_sound p (fn / 2) (pairUp p xs) (fn / 2) cs fr sr old hu (Nat.le_refl _) h).imp
        (fun ⟨h, ho⟩ => ?_) (·.mono hti fun _ h => h)
      have e : 2 * (fn / 2) = fn := by omega
      rw [pairUp_last p (fn / 2) xs (by omega) (by rw [e]; exact hx)] at h
      refine ⟨by rw [hx, h], ?_⟩
      rw [ho, ← pairUp_take_promoted p xs fn fr (by omega) he, (pairUp_tree p _).1]
    · cases cs with
      | nil => simp [climbConsistency, h0] at h
      | cons c cs =>
        by_cases ho : fn % 2 = 1
        · simp only [climbConsistency, climbInputs, h0, ite_false, ho, true_or, ite_true, shiftToOdd_odd ho] at h ⊢
          rcases climbConsistency_sound p (sn / 2) (pairUp p xs) (fn / 2) cs _ _ old hu (by omega) h with ⟨h, hr⟩ | h
          · obtain ⟨y, hy⟩ : ∃ y, xs[fn - 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
            obtain ⟨hp, hm⟩ := pairUp_pair p (fn / 2) xs (a := y) (b := x) (by rw [← hy]; congr 1; omega)
              (by rw [← hx]; congr 1; omega)
            rw [hp, Option.some.injEq, p.node_eq, p.node_eq] at h
            refine (eq_or_collides (hli _ hm) List.mem_cons_self h).imp_left fun e => ?_
            obtain ⟨rfl, rfl⟩ := p.nodeInput_inj e
            exact ⟨hx, by rw [hr, ← pairUp_take_paired p xs fn y fr hy ho, (pairUp_tree p _).1]⟩
          · exact .inr (h.mono hti fun _ h => List.mem_cons_of_mem _ h)
        · have hne : fn ≠ sn := by omega
          simp only [climbConsistency, climbInputs, h0, ite_false, ho, hne, or_self] at h ⊢
          rcases climbConsistency_sound p (sn / 2) (pairUp p xs) (fn / 2) cs _ _ old hu (by omega) h with ⟨h, hr⟩ | h
          · obtain ⟨y, hy⟩ : ∃ y, xs[fn + 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
            obtain ⟨hp, hm⟩ := pairUp_pair p (fn / 2) xs (a := x) (b := y) (by rw [← hx]; congr 1; omega)
              (by rw [← hy]; congr 1; omega)
            rw [hp, Option.some.injEq, p.node_eq, p.node_eq] at h
            refine (eq_or_collides (hli _ hm) List.mem_cons_self h).imp_left fun e => ?_
            obtain ⟨rfl, rfl⟩ := p.nodeInput_inj e
            exact ⟨hx, by rw [hr, ← pairUp_take_promoted p xs fn fr (by omega) (by omega), (pairUp_tree p _).1]⟩
          · exact .inr (h.mono hti fun _ h => List.mem_cons_of_mem _ h)
termination_by sn
decreasing_by all_goals omega

/-- The levels `shiftToEven` skips, where the old tree's last node is a right child: both trees keep their roots. -/
theorem shiftToEven_level (p : Profile) (fn sn : Nat) (xs : List Digest) (hl : xs.length = sn + 1) (hf : fn ≤ sn) :
    ∃ ys : List Digest, ys.length = (shiftToEven fn sn).2 + 1 ∧ (shiftToEven fn sn).1 ≤ (shiftToEven fn sn).2 ∧
      treeHash p ys = treeHash p xs ∧ (∀ i ∈ treeInputs p ys, i ∈ treeInputs p xs) ∧
      treeHash p (ys.take ((shiftToEven fn sn).1 + 1)) = treeHash p (xs.take (fn + 1)) := by
  rw [shiftToEven]
  by_cases he : fn % 2 = 0
  · rw [ite_eq_left he]; exact ⟨xs, hl, hf, rfl, fun _ h => h, rfl⟩
  · rw [ite_eq_right he]
    obtain ⟨ht, _, hti⟩ := pairUp_tree p xs
    obtain ⟨ys, h1, h2, h3, h4, h5⟩ := shiftToEven_level p (fn / 2) (sn / 2) (pairUp p xs)
      (by rw [length_pairUp]; omega) (by omega)
    refine ⟨ys, h1, h2, h3.trans ht, fun i h => hti i (h4 i h), h5.trans ?_⟩
    rw [← pairUp_take p xs (fn / 2 + 1) (by omega), (pairUp_tree p _).1]
    congr 2; omega
termination_by fn
decreasing_by omega

/-! ### Consistency -/

/-- What verifying a consistency proof hashes for the new root. -/
def Consistency.inputs (p : Profile) (oldRoot : Digest) (proof : Consistency) : List (List UInt8) :=
  match proof.path with
  | [] => []
  | c :: cs =>
    let (first, rest) := if 2 ^ proof.oldSize.log2 = proof.oldSize then (oldRoot, c :: cs) else (c, cs)
    let (fn, sn) := shiftToEven (proof.oldSize - 1) (proof.newSize - 1)
    climbInputs p rest fn sn first

/-- An accepted proof against the root and size of a tree of leaf hashes: the old root is that of the tree's first
`oldSize` leaves, or there is a collision. Nothing is assumed of the old root. An old size of 0 is no exception: its
root must be the empty tree's. -/
theorem consistency_sound_hashes (p : Profile) (leaves : List Digest) (oldRoot : Digest) (proof : Consistency)
    (hs : proof.newSize = leaves.length)
    (h : verifyConsistency p oldRoot (treeHash p leaves) proof = .ok ()) :
    oldRoot = treeHash p (leaves.take proof.oldSize) ∨
      Collides Algorithm.sha256.hash (treeInputs p leaves) (proof.inputs p oldRoot) := by
  have ho := proof.inOrder
  unfold verifyConsistency at h
  by_cases h0 : proof.oldSize = 0
  · rw [ite_eq_left h0] at h
    split at h
    · next hc => left; rw [hc.2, h0, List.take_zero, treeHash]
    · cases h
  · rw [ite_eq_right h0] at h
    by_cases he : proof.oldSize = proof.newSize
    · rw [ite_eq_left he] at h
      split at h
      · next hc => left; rw [hc.2, he, hs, List.take_length]
      · cases h
    · rw [ite_eq_right he] at h
      unfold Consistency.inputs
      cases hp : proof.path with
      | nil => rw [hp] at h; cases h
      | cons c cs =>
        rw [hp] at h
        simp only at h ⊢
        generalize (if 2 ^ proof.oldSize.log2 = proof.oldSize then (oldRoot, c :: cs) else (c, cs)) = start at h ⊢
        obtain ⟨ys, h1, h2, h3, h4, h5⟩ := shiftToEven_level p (proof.oldSize - 1) (proof.newSize - 1) leaves
          (by omega) (by omega)
        cases hc : climbConsistency p start.2 (shiftToEven (proof.oldSize - 1) (proof.newSize - 1)).1
          (shiftToEven (proof.oldSize - 1) (proof.newSize - 1)).2 start.1 start.1 with
        | error e => rw [hc] at h; cases h
        | ok r =>
          rw [hc] at h
          obtain ⟨old, new⟩ := r
          simp only [bind, Except.bind] at h
          split at h
          · cases h
          · next hold =>
            obtain rfl := matchRoot_ok hold
            obtain rfl := matchRoot_ok h
            rw [← h3] at hc
            rcases climbConsistency_sound p _ ys _ _ _ _ old h1 h2 hc with ⟨hx, hr⟩ | c
            · left
              rw [hr, show proof.oldSize = proof.oldSize - 1 + 1 by omega, ← h5, List.take_add_one, hx]; rfl
            · exact .inr (c.mono h4 fun _ h => h)

/-- **Consistency is sound.** If a proof is accepted between the root and size of a tree over `old` and those of a tree
over `new`, then `old` is the first leaves of `new`, or there is a collision: between the new tree and the proof, or
between the two trees. Each root and size must be one tree's: a proof cannot show that. -/
theorem consistency_sound (p : Profile) (old new : List (List UInt8)) (proof : Consistency)
    (ho : proof.oldSize = old.length) (hn : proof.newSize = new.length)
    (h : verifyConsistency p (rootOf p old) (rootOf p new) proof = .ok ()) :
    old = new.take old.length ∨
      Collides Algorithm.sha256.hash (dataInputs p new) (proof.inputs p (rootOf p old)) ∨
      Collides Algorithm.sha256.hash (dataInputs p old) (dataInputs p (new.take old.length)) := by
  have hle := proof.inOrder
  rcases consistency_sound_hashes p (new.map p.leaf) (rootOf p old) proof (by simp [hn]) h with h | c
  · rw [← List.map_take, ho] at h
    exact (rootOf_binds p old _ (by rw [List.length_take]; omega) h).imp_right .inr
  · exact .inr (.inl (c.mono (fun _ h => List.mem_append_right _ h) fun _ h => h))

/-- **`merkle_consistency_verify` is sound**: `consistency_sound` for the check the operation runs. -/
theorem consistencyHolds_sound (p : Profile) (old new : List (List UInt8)) (w : Weighed)
    (h : consistencyHolds p (rootOf p old) old.length (rootOf p new) new.length w = .ok true) :
    ∃ proof, decodeConsistency w = .ok proof ∧ (old = new.take old.length ∨
      Collides Algorithm.sha256.hash (dataInputs p new) (proof.inputs p (rootOf p old)) ∨
      Collides Algorithm.sha256.hash (dataInputs p old) (dataInputs p (new.take old.length))) := by
  unfold consistencyHolds at h
  cases hd : decodeConsistency w with
  | error e => rw [hd] at h; cases h
  | ok proof =>
    rw [hd] at h
    refine ⟨proof, rfl, ?_⟩
    simp only [bind, Except.bind] at h
    split at h
    · cases h
    · next hs =>
      exact consistency_sound p old new proof (by omega) (by omega) (verdict_true h)

/-- Why the size must come with the root. For any four leaves, the proof from size 2 to size 3 whose path is the last
two leaves' parent is accepted against the root of all four. So acceptance does not show that the new size is the
root's. -/
theorem consistency_needs_head (p : Profile) (a b c d : Digest) :
    verifyConsistency p (treeHash p [a, b]) (treeHash p [a, b, c, d])
      { oldSize := 2, newSize := 3, path := [p.node c d], inOrder := by decide, bounded := by decide } = .ok () := by
  have h1 : (1 : Nat).log2 = 0 := by decide
  have h2 : (2 : Nat).log2 = 1 := by decide
  have h3 : (3 : Nat).log2 = 1 := by decide
  have hs : shiftToEven 1 2 = (0, 1) := by rw [shiftToEven, ite_eq_right (by decide), shiftToEven]; rfl
  simp [verifyConsistency, treeHash_split, treeHash_one, h1, h2, h3, hs, climbConsistency, matchRoot, bind, Except.bind]

end Jlvm.Crypto.Merkle
