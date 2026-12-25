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

/-- Between two empty trees only the empty tree's root is accepted, as the old root and as the new one. -/
theorem consistency_empty (p : Profile) (oldRoot newRoot : Digest) (proof : Consistency) (hn : proof.newSize = 0)
    (h : verifyConsistency p oldRoot newRoot proof = .ok ()) : oldRoot = p.empty ∧ newRoot = p.empty := by
  have h0 : proof.oldSize = 0 := by have := proof.inOrder; omega
  unfold verifyConsistency at h
  rw [ite_eq_left h0] at h
  split at h
  · next hc =>
    split at h
    · cases h
    · next hr =>
      have he : oldRoot = newRoot := Classical.byContradiction fun hne => hr ⟨hn, hne⟩
      exact ⟨hc.2, he ▸ hc.2⟩
  · cases h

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

/-! ### Completeness -/

/-- `SUBPROOF` (RFC 9162 section 2.1.4.1), from the leaves' hashes. `whole` says that the subtree is the old tree itself,
whose hash the verifier has. -/
def subproof (p : Profile) (m : Nat) (leaves : List Digest) (whole : Bool) : List Digest :=
  if h : 0 < m ∧ m < leaves.length then
    let k := 2 ^ (leaves.length - 1).log2
    if m ≤ k then subproof p m (leaves.take k) whole ++ [treeHash p (leaves.drop k)]
    else subproof p (m - k) (leaves.drop k) false ++ [treeHash p (leaves.take k)]
  else if whole then [] else [treeHash p leaves]
termination_by leaves.length
decreasing_by
  all_goals
    have hk : 2 ^ (leaves.length - 1).log2 ≤ leaves.length - 1 := Nat.log2_self_le (by omega)
    have hp : 0 < 2 ^ (leaves.length - 1).log2 := Nat.two_pow_pos _
    simp only [List.length_take, List.length_drop] at *
    omega

/-- `PROOF` (the same section): the proof a producer builds that the tree of the first `m` leaves is the start of this
one. -/
def consistencyPath (p : Profile) (m : Nat) (leaves : List Digest) : List Digest := subproof p m leaves true

theorem subproof_split (p : Profile) (m : Nat) (xs : List Digest) (b : Bool) (h : 0 < m ∧ m < xs.length) :
    subproof p m xs b =
      if m ≤ 2 ^ (xs.length - 1).log2 then
        subproof p m (xs.take (2 ^ (xs.length - 1).log2)) b ++ [treeHash p (xs.drop (2 ^ (xs.length - 1).log2))]
      else subproof p (m - 2 ^ (xs.length - 1).log2) (xs.drop (2 ^ (xs.length - 1).log2)) false ++
        [treeHash p (xs.take (2 ^ (xs.length - 1).log2))] := by
  rw [subproof, dite_eq_left h]

theorem subproof_base (p : Profile) (xs : List Digest) (b : Bool) :
    subproof p xs.length xs b = if b then [] else [treeHash p xs] := by
  rw [subproof, dite_eq_right (by omega)]

/-- An even old size halves with the level. -/
theorem subproof_pairUp (p : Profile) (j : Nat) (xs : List Digest) (b : Bool) (h0 : 0 < j) (h : 2 * j ≤ xs.length) :
    subproof p (2 * j) xs b = subproof p j (pairUp p xs) b := by
  have hu := length_pairUp p xs
  by_cases he : 2 * j = xs.length
  · rw [he, subproof_base, show j = (pairUp p xs).length by omega, subproof_base, (pairUp_tree p xs).1]
  · obtain ⟨k, hk, hk', hk0, hlt, ht, hd⟩ := split_pairUp p xs (by omega)
    rw [subproof_split p _ xs b (by omega), subproof_split p j _ b (by omega), hk, hk', ht, hd, (pairUp_tree p _).1,
      (pairUp_tree p _).1]
    by_cases hl : j ≤ k
    · rw [ite_eq_left (by omega), ite_eq_left hl, subproof_pairUp p j _ b h0 (by rw [List.length_take]; omega)]
    · rw [ite_eq_right (by omega), ite_eq_right hl, show 2 * j - 2 * k = 2 * (j - k) by omega,
        subproof_pairUp p (j - k) _ false (by omega) (by rw [List.length_drop]; omega)]
termination_by xs.length
decreasing_by all_goals simp only [List.length_take, List.length_drop]; omega

theorem two_pow_odd {k : Nat} (h : 2 ^ k % 2 = 1) : 2 ^ k = 1 := by
  cases k with
  | zero => rfl
  | succ k => rw [Nat.pow_succ] at h; omega

/-- An odd old size: the old tree's last node, unless the verifier has it, then that node's path. -/
theorem subproof_odd (p : Profile) (m : Nat) (xs : List Digest) (b : Bool) (x : Digest) (ho : m % 2 = 1)
    (h : m < xs.length ∨ xs.length = 1) (hx : xs[m - 1]? = some x) :
    subproof p m xs b = (if b = true ∧ m = 1 then [] else [x]) ++ inclusionPath p xs (m - 1) := by
  have hi := (List.getElem?_eq_some_iff.mp hx).1
  by_cases h1 : xs.length = 1
  · obtain ⟨d, rfl⟩ := List.length_eq_one_iff.mp h1
    obtain rfl : m = 1 := by simp at hi; omega
    obtain rfl : d = x := by simpa using hx
    rw [show subproof p 1 [d] b = _ from subproof_base p [d] b, inclusionPath_one, treeHash_one]
    cases b <;> simp
  · have hk : 2 ^ (xs.length - 1).log2 ≤ xs.length - 1 := Nat.log2_self_le (by omega)
    have hp : 0 < 2 ^ (xs.length - 1).log2 := Nat.two_pow_pos _
    have hodd := @two_pow_odd (xs.length - 1).log2
    have hhalf : xs.length - 1 < 2 * 2 ^ (xs.length - 1).log2 := by
      have := Nat.lt_log2_self (n := xs.length - 1); rw [Nat.pow_succ] at this; omega
    rw [subproof_split p m xs b (by omega), inclusionPath_split p xs _ (by omega)]
    generalize 2 ^ (xs.length - 1).log2 = k at *
    by_cases hl : m ≤ k
    · rw [ite_eq_left hl, ite_eq_left (show m - 1 < k by omega), subproof_odd p m (xs.take k) b x ho
        (by rw [List.length_take]; omega) (by rw [List.getElem?_take_of_lt (by omega)]; exact hx), List.append_assoc]
    · rw [ite_eq_right hl, ite_eq_right (show ¬m - 1 < k by omega), subproof_odd p (m - k) (xs.drop k) false x (by omega)
        (by rw [List.length_drop]; omega) (by rw [List.getElem?_drop, ← hx]; congr 1; omega),
        show m - k - 1 = m - 1 - k by omega, List.append_assoc]
      simp [show m ≠ 1 by omega]
termination_by xs.length
decreasing_by all_goals simp only [List.length_take, List.length_drop]; omega

/-- The honest path at the level where the verifier starts: the old tree's last node there, given when the old tree is
not that node, then its path. -/
theorem consistencyPath_level (p : Profile) (m : Nat) (xs : List Digest) (h0 : 0 < m) (h : m < xs.length) :
    ∃ (ys : List Digest) (x : Digest), ys.length = (shiftToEven (m - 1) (xs.length - 1)).2 + 1 ∧
      (shiftToEven (m - 1) (xs.length - 1)).1 < (shiftToEven (m - 1) (xs.length - 1)).2 ∧
      treeHash p ys = treeHash p xs ∧
      treeHash p (ys.take ((shiftToEven (m - 1) (xs.length - 1)).1 + 1)) = treeHash p (xs.take m) ∧
      ys[(shiftToEven (m - 1) (xs.length - 1)).1]? = some x ∧
      (2 ^ m.log2 = m → (shiftToEven (m - 1) (xs.length - 1)).1 = 0) ∧
      consistencyPath p m xs = (if 2 ^ m.log2 = m then [] else [x]) ++
        inclusionPath p ys (shiftToEven (m - 1) (xs.length - 1)).1 := by
  rw [shiftToEven]
  by_cases ho : m % 2 = 1
  · rw [ite_eq_left (by omega)]
    obtain ⟨x, hx⟩ : ∃ x, xs[m - 1]? = some x := ⟨_, List.getElem?_eq_getElem (by omega)⟩
    have hpow : 2 ^ m.log2 = m ↔ m = 1 := by
      constructor
      · intro e; rw [← e]; exact two_pow_odd (by omega)
      · rintro rfl; decide
    refine ⟨xs, x, by dsimp only; omega, by dsimp only; omega, rfl, by dsimp only; rw [Nat.sub_add_cancel h0], hx,
      fun e => by rw [hpow.mp e], ?_⟩
    rw [consistencyPath, subproof_odd p m xs true x ho (.inl h) hx]
    simp [hpow]
  · have hu := length_pairUp p xs
    obtain ⟨j, rfl⟩ : ∃ j, m = 2 * j := ⟨m / 2, by omega⟩
    obtain ⟨ys, x, h1, h2, h3, h4, h5, h6, h7⟩ := consistencyPath_level p j (pairUp p xs) (by omega) (by omega)
    rw [ite_eq_right (by omega), show (2 * j - 1) / 2 = j - 1 by omega,
      show (xs.length - 1) / 2 = (pairUp p xs).length - 1 by omega]
    have hpow : 2 ^ (2 * j).log2 = 2 * j ↔ 2 ^ j.log2 = j := by
      rw [Nat.log2_def (2 * j), ite_eq_left (by omega), show 2 * j / 2 = j by omega, Nat.pow_succ]; omega
    refine ⟨ys, x, h1, h2, h3.trans (pairUp_tree p xs).1, h4.trans ?_, h5, fun e => h6 (hpow.mp e), ?_⟩
    · rw [← pairUp_take p xs j (by omega), (pairUp_tree p _).1]
    · rw [consistencyPath, subproof_pairUp p j xs true (by omega) (by omega)]
      simp only [hpow]
      exact h7
termination_by m
decreasing_by omega

/-- `climb_complete`, of the climb for two trees. -/
theorem climbConsistency_complete (p : Profile) (sn : Nat) (xs : List Digest) (fn : Nat) (fr sr : Digest)
    (hl : xs.length = sn + 1) (hr : xs[fn]? = some sr) :
    climbConsistency p (inclusionPath p xs fn) fn sn fr sr = .ok (treeHash p (xs.take fn ++ [fr]), treeHash p xs) := by
  have hf : fn < xs.length := (List.getElem?_eq_some_iff.mp hr).1
  by_cases h0 : sn = 0
  · subst h0
    match xs, hl with
    | [d], _ =>
      obtain rfl : fn = 0 := by simpa using hf
      obtain rfl : d = sr := by simpa using hr
      simp [inclusionPath_one, climbConsistency, treeHash_one]
  · have hu : (pairUp p xs).length = sn / 2 + 1 := by rw [length_pairUp]; omega
    rw [inclusionPath_pairUp p xs fn (by omega) hf, ← (pairUp_tree p xs).1, ← (pairUp_tree p (xs.take fn ++ [fr])).1]
    by_cases he : fn % 2 = 0 ∧ fn = sn
    · obtain ⟨he, rfl⟩ := he
      have e : 2 * (fn / 2) = fn := by omega
      rw [climbConsistency_promoted p _ fr sr he h0, sibling, ite_eq_right (by omega),
        List.getElem?_eq_none (by omega), pairUp_take_promoted p xs fn fr (by omega) he]
      exact climbConsistency_complete p (fn / 2) (pairUp p xs) (fn / 2) fr sr hu
        (pairUp_last p (fn / 2) xs (by omega) (by rw [e]; exact hr))
    · by_cases ho : fn % 2 = 1
      · obtain ⟨y, hy⟩ : ∃ y, xs[fn - 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
        rw [pairUp_take_paired p xs fn y fr hy ho]
        simp only [sibling, ho, ite_true, hy, Option.toList_some, List.singleton_append, climbConsistency, h0, ite_false,
          true_or, shiftToOdd_odd ho]
        exact climbConsistency_complete p (sn / 2) (pairUp p xs) (fn / 2) _ _ hu
          (pairUp_pair p (fn / 2) xs (by rw [← hy]; congr 1; omega) (by rw [← hr]; congr 1; omega)).1
      · obtain ⟨y, hy⟩ : ∃ y, xs[fn + 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
        have hne : fn ≠ sn := by omega
        rw [pairUp_take_promoted p xs fn fr (by omega) (by omega)]
        simp only [sibling, ho, ite_false, hy, Option.toList_some, List.singleton_append, climbConsistency, h0, hne,
          or_self]
        exact climbConsistency_complete p (sn / 2) (pairUp p xs) (fn / 2) _ _ hu
          (pairUp_pair p (fn / 2) xs (by rw [← hr]; congr 1; omega) (by rw [← hy]; congr 1; omega)).1
termination_by sn
decreasing_by all_goals omega

/-- **Consistency is complete.** For any tree of at most `2^63 - 1` leaves and any number of its first leaves, 0 and all
of them included, the RFC 9162 proof between the two is accepted by `verifyConsistency`, the check of a decoded proof. -/
theorem consistency_complete (p : Profile) (data : List (List UInt8)) (m : Nat) (hm : m ≤ data.length)
    (hb : data.length ≤ maxTreeIndex) :
    verifyConsistency p (rootOf p (data.take m)) (rootOf p data)
      { oldSize := m, newSize := data.length, path := consistencyPath p m (data.map p.leaf), inOrder := hm,
        bounded := hb } = .ok () := by
  unfold verifyConsistency
  by_cases h0 : m = 0
  · subst h0
    simp only [ite_true]
    rw [consistencyPath, subproof, dite_eq_right (by omega), ite_eq_left (by simp [rootOf, treeHash]),
      ite_eq_right (by
        rintro ⟨hn, hne⟩
        exact hne (by rw [List.length_eq_zero_iff.mp hn]; rfl))]
    rfl
  · simp only [h0, ite_false]
    by_cases he : m = data.length
    · subst he
      have : consistencyPath p data.length (data.map p.leaf) = [] := by
        rw [consistencyPath, subproof, dite_eq_right (by simp)]; rfl
      rw [ite_eq_left rfl, this, ite_eq_left (by simp)]; rfl
    · obtain ⟨ys, x, h1, h2, h3, h4, h5, h6, h7⟩ :=
        consistencyPath_level p m (data.map p.leaf) (by omega) (by rw [List.length_map]; omega)
      rw [List.length_map] at h1 h2 h4 h5 h6 h7
      have hr : rootOf p (data.take m) = treeHash p (ys.take ((shiftToEven (m - 1) (data.length - 1)).1 + 1)) := by
        rw [h4, rootOf, List.map_take]
      have hc := climbConsistency_complete p _ ys _ x x h1 h5
      have ht : treeHash p (ys.take (shiftToEven (m - 1) (data.length - 1)).1 ++ [x]) = rootOf p (data.take m) := by
        rw [hr, List.take_add_one, h5]; rfl
      rw [ht, h3] at hc
      rw [ite_eq_right he, h7]
      by_cases hp : 2 ^ m.log2 = m
      · have hx : rootOf p (data.take m) = x := by rw [← ht, h6 hp]; exact treeHash_one p x
        simp only [hp, ite_true, List.nil_append]
        cases hpath : inclusionPath p ys (shiftToEven (m - 1) (data.length - 1)).1 with
        | nil =>
          rw [inclusionPath_split p ys _ (by omega)] at hpath
          split at hpath <;> simp at hpath
        | cons c cs =>
          rw [hpath] at hc
          rw [← hx] at hc
          simp only [hc]
          simp [bind, Except.bind, matchRoot, rootOf]
      · simp only [hp, ite_false, List.singleton_append]
        simp only [hc]
        simp [bind, Except.bind, matchRoot, rootOf]

end Jlvm.Crypto.Merkle
