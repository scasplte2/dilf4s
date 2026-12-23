import Jlvm.Crypto.Collision
import Jlvm.Crypto.Merkle

/-
Soundness and completeness of the Merkle proofs (docs/specs/merkle.md section 3), of the verifiers the evaluator runs.
No theorem assumes that SHA-256 resists collisions: a false claim that is accepted gives a collision among the inputs
hashed for the tree and for the proof.
-/

namespace Jlvm.Crypto.Merkle

/-! ### Preimages -/

/-- What `Profile.leaf` hashes. -/
def Profile.leafInput : Profile → List UInt8 → List UInt8
  | .tagged, d => leafTag.val ++ (leafTag.val ++ d)
  | .rfc6962, d => 0x00 :: d

/-- What `Profile.node` hashes. -/
def Profile.nodeInput : Profile → Digest → Digest → List UInt8
  | .tagged, l, r => nodeTag.val ++ (nodeTag.val ++ (l.val ++ r.val))
  | .rfc6962, l, r => 0x01 :: (l.val ++ r.val)

theorem Profile.leaf_eq (p : Profile) (d : List UInt8) : p.leaf d = Algorithm.sha256.hash (p.leafInput d) := by
  cases p <;> rfl

theorem Profile.node_eq (p : Profile) (l r : Digest) : p.node l r = Algorithm.sha256.hash (p.nodeInput l r) := by
  cases p <;> rfl

theorem Profile.leafInput_inj (p : Profile) {d e : List UInt8} (h : p.leafInput d = p.leafInput e) : d = e := by
  cases p <;> simpa [leafInput] using h

theorem Profile.nodeInput_inj (p : Profile) {l r l' r' : Digest} (h : p.nodeInput l r = p.nodeInput l' r') :
    l = l' ∧ r = r' := by
  have h : l.val ++ r.val = l'.val ++ r'.val := by cases p <;> simpa [nodeInput] using h
  obtain ⟨h1, h2⟩ := List.append_inj h (by rw [l.property, l'.property])
  exact ⟨Subtype.ext h1, Subtype.ext h2⟩

theorem leafTag_ne_nodeTag : leafTag ≠ nodeTag := by decide +kernel

/-- No leaf and inner node have one preimage, under either profile: a leaf cannot be passed off as a node, or a node as
a leaf, without a collision. -/
theorem Profile.leafInput_ne_nodeInput (p : Profile) (d : List UInt8) (l r : Digest) :
    p.leafInput d ≠ p.nodeInput l r := by
  cases p with
  | rfc6962 => simp [leafInput, nodeInput]
  | tagged =>
    intro h
    exact leafTag_ne_nodeTag (Subtype.ext (List.append_inj h (by rw [leafTag.property, nodeTag.property])).1)

/-! ### The tree, level by level

merkle.md section 1 gives both readings of the tree. `treeHash` splits it from the root; the proofs climb it from the
leaves, a level at a time. -/

/-- The next level: neighbours paired, an unpaired last node promoted unchanged. -/
def pairUp (p : Profile) : List Digest → List Digest
  | a :: b :: rest => p.node a b :: pairUp p rest
  | l => l

/-- What pairing a level hashes. -/
def levelInputs (p : Profile) : List Digest → List (List UInt8)
  | a :: b :: rest => p.nodeInput a b :: levelInputs p rest
  | _ => []

/-- What `treeHash` hashes for the inner nodes of a tree of leaf hashes. -/
def treeInputs (p : Profile) (leaves : List Digest) : List (List UInt8) :=
  if h : 2 ≤ leaves.length then
    let k := 2 ^ (leaves.length - 1).log2
    p.nodeInput (treeHash p (leaves.take k)) (treeHash p (leaves.drop k)) ::
      (treeInputs p (leaves.take k) ++ treeInputs p (leaves.drop k))
  else []
termination_by leaves.length
decreasing_by
  all_goals
    have hk : 2 ^ (leaves.length - 1).log2 ≤ leaves.length - 1 := Nat.log2_self_le (by omega)
    have hp : 0 < 2 ^ (leaves.length - 1).log2 := Nat.two_pow_pos _
    simp only [List.length_take, List.length_drop] at *
    omega

theorem treeHash_split (p : Profile) (xs : List Digest) (h : 2 ≤ xs.length) :
    treeHash p xs = p.node (treeHash p (xs.take (2 ^ (xs.length - 1).log2)))
      (treeHash p (xs.drop (2 ^ (xs.length - 1).log2))) := by
  match xs, h with
  | a :: b :: rest, _ => rw [treeHash]

theorem treeInputs_split (p : Profile) (xs : List Digest) (h : 2 ≤ xs.length) :
    treeInputs p xs =
      p.nodeInput (treeHash p (xs.take (2 ^ (xs.length - 1).log2))) (treeHash p (xs.drop (2 ^ (xs.length - 1).log2))) ::
      (treeInputs p (xs.take (2 ^ (xs.length - 1).log2)) ++ treeInputs p (xs.drop (2 ^ (xs.length - 1).log2))) := by
  rw [treeInputs, dite_eq_left h]

theorem treeHash_one (p : Profile) (d : Digest) : treeHash p [d] = d := by rw [treeHash]

theorem length_pairUp (p : Profile) : (xs : List Digest) → (pairUp p xs).length = (xs.length + 1) / 2
  | [] => rfl
  | [_] => by simp [pairUp]
  | _ :: _ :: rest => by simp only [pairUp, List.length_cons, length_pairUp p rest]; omega

theorem pairUp_append (p : Profile) (ys : List Digest) :
    (xs : List Digest) → xs.length % 2 = 0 → pairUp p (xs ++ ys) = pairUp p xs ++ pairUp p ys
  | [], _ => rfl
  | [_], h => by simp at h
  | a :: b :: rest, h => by
    simp only [List.cons_append, pairUp]
    rw [pairUp_append p ys rest (by simp only [List.length_cons] at h; omega)]

theorem levelInputs_append (p : Profile) (ys : List Digest) :
    (xs : List Digest) → xs.length % 2 = 0 → levelInputs p (xs ++ ys) = levelInputs p xs ++ levelInputs p ys
  | [], _ => rfl
  | [_], h => by simp at h
  | a :: b :: rest, h => by
    simp only [List.cons_append, levelInputs]
    rw [levelInputs_append p ys rest (by simp only [List.length_cons] at h; omega)]

/-- The split of a tree of three leaves or more halves with its level. -/
theorem split_pairUp (p : Profile) (xs : List Digest) (h : 3 ≤ xs.length) :
    ∃ k, 2 ^ (xs.length - 1).log2 = 2 * k ∧ 2 ^ ((pairUp p xs).length - 1).log2 = k ∧ 0 < k ∧ 2 * k < xs.length ∧
      (pairUp p xs).take k = pairUp p (xs.take (2 * k)) ∧ (pairUp p xs).drop k = pairUp p (xs.drop (2 * k)) := by
  refine ⟨2 ^ ((xs.length - 1) / 2).log2, ?_, ?_, Nat.two_pow_pos _, ?_, ?_⟩
  · rw [Nat.log2_def (xs.length - 1), ite_eq_left (by omega), Nat.pow_succ, Nat.mul_comm]
  · rw [length_pairUp]; congr 2; omega
  · have := Nat.log2_self_le (n := (xs.length - 1) / 2) (by omega)
    omega
  · have hk := Nat.log2_self_le (n := (xs.length - 1) / 2) (by omega)
    generalize 2 ^ ((xs.length - 1) / 2).log2 = k at hk
    have ht : (xs.take (2 * k)).length = 2 * k := by rw [List.length_take]; omega
    have hs := pairUp_append p (xs.drop (2 * k)) (xs.take (2 * k)) (by omega)
    rw [List.take_append_drop] at hs
    have hl : (pairUp p (xs.take (2 * k))).length = k := by rw [length_pairUp]; omega
    rw [hs]
    exact ⟨List.take_left' hl, List.drop_left' hl⟩

/-- The two readings of the tree agree, and hash the same inputs. -/
theorem pairUp_tree (p : Profile) (xs : List Digest) :
    treeHash p (pairUp p xs) = treeHash p xs ∧
      (∀ i ∈ levelInputs p xs, i ∈ treeInputs p xs) ∧ ∀ i ∈ treeInputs p (pairUp p xs), i ∈ treeInputs p xs := by
  match hx : xs with
  | [] => simp [pairUp, levelInputs]
  | [_] => simp [pairUp, levelInputs]
  | [a, b] =>
    rw [treeInputs_split p [a, b] (by simp), treeHash_split p [a, b] (by simp)]
    have h1 : (1 : Nat).log2 = 0 := by decide
    simp [pairUp, levelInputs, treeHash_one, treeInputs, h1]
  | a :: b :: c :: rest =>
    rw [← hx]
    have h3 : 3 ≤ xs.length := by simp [hx]
    obtain ⟨k, hk, hk', h0, hlt, ht, hd⟩ := split_pairUp p xs h3
    have hl := length_pairUp p xs
    have lt : (xs.take (2 * k)).length < xs.length := by rw [List.length_take]; omega
    have ld : (xs.drop (2 * k)).length < xs.length := by rw [List.length_drop]; omega
    have it := pairUp_tree p (xs.take (2 * k))
    have id := pairUp_tree p (xs.drop (2 * k))
    rw [treeHash_split p xs (by omega), treeHash_split p (pairUp p xs) (by omega), treeInputs_split p xs (by omega),
      treeInputs_split p (pairUp p xs) (by omega), hk, hk', ht, hd, it.1, id.1]
    refine ⟨rfl, fun i hi => ?_, fun i hi => ?_⟩
    · have hs := levelInputs_append p (xs.drop (2 * k)) (xs.take (2 * k)) (by rw [List.length_take]; omega)
      rw [List.take_append_drop] at hs
      rw [hs, List.mem_append] at hi
      exact List.mem_cons_of_mem _ (List.mem_append.mpr (hi.imp (it.2.1 i) (id.2.1 i)))
    · rcases List.mem_cons.mp hi with rfl | hi
      · exact List.mem_cons_self
      · exact List.mem_cons_of_mem _ (List.mem_append.mpr ((List.mem_append.mp hi).imp (it.2.2 i) (id.2.2 i)))
termination_by xs.length
decreasing_by all_goals simp_wf; simp only [List.length_take, List.length_drop, hx, List.length_cons] at *; omega

theorem pairUp_pair (p : Profile) {a b : Digest} : (i : Nat) → (xs : List Digest) → xs[2 * i]? = some a →
    xs[2 * i + 1]? = some b → (pairUp p xs)[i]? = some (p.node a b) ∧ p.nodeInput a b ∈ levelInputs p xs
  | 0, x :: y :: rest, ha, hb => by
    simp at ha hb; subst ha hb; simp [pairUp, levelInputs]
  | i + 1, x :: y :: rest, ha, hb => by
    have ha : rest[2 * i]? = some a := by simpa [Nat.mul_add] using ha
    have hb : rest[2 * i + 1]? = some b := by
      rw [show 2 * (i + 1) + 1 = (2 * i + 1) + 1 + 1 by omega] at hb; simpa using hb
    have := pairUp_pair p i rest ha hb
    exact ⟨by simpa [pairUp] using this.1, List.mem_cons_of_mem _ this.2⟩
  | _, [], ha, _ => by simp at ha
  | _, [_], _, hb => by simp at hb

theorem pairUp_last (p : Profile) {a : Digest} : (i : Nat) → (xs : List Digest) → xs.length = 2 * i + 1 →
    xs[2 * i]? = some a → (pairUp p xs)[i]? = some a
  | 0, [x], _, ha => by simpa [pairUp] using ha
  | i + 1, x :: y :: rest, hl, ha => by
    have ha : rest[2 * i]? = some a := by simpa [Nat.mul_add] using ha
    simpa [pairUp] using pairUp_last p i rest (by simp only [List.length_cons] at hl; omega) ha
  | 0, [], hl, _ => by simp at hl
  | 0, _ :: _ :: _, hl, _ => by simp at hl
  | i + 1, [], hl, _ => by simp at hl
  | i + 1, [_], hl, _ => by simp at hl

/-! ### Inclusion -/

/-- What `climbInclusion` hashes, as it does. -/
def climbInputs (p : Profile) : List Digest → Nat → Nat → Digest → List (List UInt8)
  | [], _, _, _ => []
  | c :: cs, fn, sn, r =>
    if sn = 0 then []
    else if fn % 2 = 1 ∨ fn = sn then
      let (fn, sn) := shiftToOdd fn sn
      p.nodeInput c r :: climbInputs p cs (fn / 2) (sn / 2) (p.node c r)
    else p.nodeInput r c :: climbInputs p cs (fn / 2) (sn / 2) (p.node r c)

theorem shiftToOdd_odd {fn sn : Nat} (h : fn % 2 = 1) : shiftToOdd fn sn = (fn, sn) := by
  rw [shiftToOdd, ite_eq_left (.inl h)]

theorem shiftToOdd_even {n : Nat} (h : n % 2 = 0) (h0 : n ≠ 0) : shiftToOdd n n = shiftToOdd (n / 2) (n / 2) := by
  rw [shiftToOdd, ite_eq_right (by omega)]

/-- A last node with no neighbour is promoted: the climb goes on from the level above. -/
theorem climb_promoted (p : Profile) (cs : List Digest) {n : Nat} (r : Digest) (h : n % 2 = 0) (h0 : n ≠ 0) :
    climbInclusion p cs n n r = climbInclusion p cs (n / 2) (n / 2) r ∧
      climbInputs p cs n n r = climbInputs p cs (n / 2) (n / 2) r := by
  have h2 : n / 2 ≠ 0 := by omega
  cases cs with
  | nil => simp [climbInclusion, climbInputs, h0, h2]
  | cons c cs => simp only [climbInclusion, climbInputs, h0, h2, ite_false, or_true, ite_true, shiftToOdd_even h h0]; simp

/-- A path accepted at an index of a tree leads from that index's leaf hash, or gives a collision. -/
theorem climb_sound (p : Profile) (sn : Nat) (xs : List Digest) (fn : Nat) (cs : List Digest) (r : Digest)
    (hl : xs.length = sn + 1) (hf : fn ≤ sn) (h : climbInclusion p cs fn sn r = .ok (treeHash p xs)) :
    xs[fn]? = some r ∨ Collides Algorithm.sha256.hash (treeInputs p xs) (climbInputs p cs fn sn r) := by
  by_cases h0 : sn = 0
  · subst h0
    obtain rfl : fn = 0 := by omega
    match xs, hl with
    | [d], _ =>
      cases cs with
      | nil => simp [climbInclusion, treeHash_one] at h; simp [h]
      | cons c cs => simp [climbInclusion] at h
  · obtain ⟨ht, hli, hti⟩ := pairUp_tree p xs
    have hu : (pairUp p xs).length = sn / 2 + 1 := by rw [length_pairUp]; omega
    obtain ⟨x, hx⟩ : ∃ x, xs[fn]? = some x := ⟨_, List.getElem?_eq_getElem (by omega)⟩
    rw [← ht] at h
    by_cases he : fn % 2 = 0 ∧ fn = sn
    · obtain ⟨he, rfl⟩ := he
      obtain ⟨hc, hi⟩ := climb_promoted p cs r he h0
      rw [hc] at h; rw [hi]
      refine (climb_sound p (fn / 2) (pairUp p xs) (fn / 2) cs r hu (Nat.le_refl _) h).imp (fun h => ?_)
        (·.mono hti fun _ h => h)
      have e : 2 * (fn / 2) = fn := by omega
      rw [pairUp_last p (fn / 2) xs (by omega) (by rw [e]; exact hx)] at h
      rw [hx, h]
    · cases cs with
      | nil => simp [climbInclusion, h0] at h
      | cons c cs =>
        by_cases ho : fn % 2 = 1
        · simp only [climbInclusion, climbInputs, h0, ite_false, ho, true_or, ite_true, shiftToOdd_odd ho] at h ⊢
          rcases climb_sound p (sn / 2) (pairUp p xs) (fn / 2) cs _ hu (by omega) h with h | h
          · obtain ⟨y, hy⟩ : ∃ y, xs[fn - 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
            obtain ⟨hp, hm⟩ := pairUp_pair p (fn / 2) xs (a := y) (b := x) (by rw [← hy]; congr 1; omega)
              (by rw [← hx]; congr 1; omega)
            rw [hp, Option.some.injEq, p.node_eq, p.node_eq] at h
            exact (eq_or_collides (hli _ hm) List.mem_cons_self h).imp_left fun e => by
              rw [hx, (p.nodeInput_inj e).2]
          · exact .inr (h.mono hti fun _ h => List.mem_cons_of_mem _ h)
        · have hne : ¬(fn % 2 = 1 ∨ fn = sn) := by omega
          simp only [climbInclusion, climbInputs, h0, ite_false, hne] at h ⊢
          rcases climb_sound p (sn / 2) (pairUp p xs) (fn / 2) cs _ hu (by omega) h with h | h
          · obtain ⟨y, hy⟩ : ∃ y, xs[fn + 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
            obtain ⟨hp, hm⟩ := pairUp_pair p (fn / 2) xs (a := x) (b := y) (by rw [← hx]; congr 1; omega)
              (by rw [← hy]; congr 1; omega)
            rw [hp, Option.some.injEq, p.node_eq, p.node_eq] at h
            exact (eq_or_collides (hli _ hm) List.mem_cons_self h).imp_left fun e => by
              rw [hx, (p.nodeInput_inj e).1]
          · exact .inr (h.mono hti fun _ h => List.mem_cons_of_mem _ h)
termination_by sn
decreasing_by all_goals omega

/-- What the tree over these leaves' bytes hashes: every leaf, and every inner node. -/
def dataInputs (p : Profile) (data : List (List UInt8)) : List (List UInt8) :=
  data.map p.leafInput ++ treeInputs p (data.map p.leaf)

/-- The root of the tree over these leaves' bytes. -/
def rootOf (p : Profile) (data : List (List UInt8)) : Digest := treeHash p (data.map p.leaf)

/-- What verifying an inclusion proof of a leaf's bytes hashes. -/
def Inclusion.inputs (p : Profile) (d : List UInt8) (proof : Inclusion) : List (List UInt8) :=
  p.leafInput d :: climbInputs p proof.path proof.index (proof.size - 1) (p.leaf d)

theorem matchRoot_ok {expected computed : Digest} (h : matchRoot expected computed = .ok ()) : computed = expected := by
  unfold matchRoot at h; split at h
  · assumption
  · cases h

/-- **Inclusion is sound.** If a proof of size `n` and index `i` is accepted against the root of a tree of `n` leaves,
the proved bytes are the tree's leaf `i`, or two distinct inputs hash alike, one of them hashed for the tree and one by
the verifier. The proof's size must be the tree's: that is the caller's to know, from the head that gave the root. -/
theorem inclusion_sound (p : Profile) (data : List (List UInt8)) (d : List UInt8) (proof : Inclusion)
    (hs : proof.size = data.length) (h : verifyInclusion p (rootOf p data) (p.leaf d) proof = .ok ()) :
    data[proof.index]? = some d ∨
      Collides Algorithm.sha256.hash (dataInputs p data) (proof.inputs p d) := by
  have hi := proof.inTree
  unfold verifyInclusion at h
  cases hc : climbInclusion p proof.path proof.index (proof.size - 1) (p.leaf d) with
  | error e => rw [hc] at h; cases h
  | ok r =>
    rw [hc] at h
    obtain rfl : r = rootOf p data := matchRoot_ok h
    rcases climb_sound p (proof.size - 1) (data.map p.leaf) proof.index proof.path (p.leaf d)
      (by rw [List.length_map]; omega) (by omega) hc with h | h
    · obtain ⟨e, he⟩ : ∃ e, data[proof.index]? = some e := ⟨_, List.getElem?_eq_getElem (by omega)⟩
      rw [List.getElem?_map, he, Option.map_some, Option.some.injEq, p.leaf_eq, p.leaf_eq] at h
      refine (eq_or_collides (List.mem_append_left _ (List.mem_map_of_mem (List.mem_of_getElem? he)))
        List.mem_cons_self h).imp_left fun h => ?_
      rw [he, p.leafInput_inj h]
    · exact .inr (h.mono (fun _ h => List.mem_append_right _ h) fun _ h => List.mem_cons_of_mem _ h)

/-- The bytes a claim's leaf hash is of. -/
def Claim.bytes : Claim → List UInt8
  | .value v => commit v.value
  | .raw b => b

theorem Claim.leafHash_eq (c : Claim) : c.leafHash = c.profile.leaf c.bytes := by cases c <;> rfl

theorem verdict_true {r : Except MerkleError Unit} (h : verdict r = .ok true) : r = .ok () := by
  unfold verdict at h; split at h
  · rfl
  · split at h <;> cases h

/-- **`merkle_verify` is sound**: `inclusion_sound` for the check the operation runs. When it answers `true` for a root
and size that are a tree's, the claimed leaf is that tree's leaf at the index the proof names, or there is a collision. -/
theorem inclusionHolds_sound (data : List (List UInt8)) (leaf : Claim) (w : Weighed)
    (h : inclusionHolds (rootOf leaf.profile data) data.length leaf w = .ok true) :
    ∃ proof, decodeInclusion w = .ok proof ∧ (data[proof.index]? = some leaf.bytes ∨
      Collides Algorithm.sha256.hash (dataInputs leaf.profile data) (proof.inputs leaf.profile leaf.bytes)) := by
  unfold inclusionHolds at h
  split at h
  · cases h
  · cases hd : decodeInclusion w with
    | error e => rw [hd] at h; cases h
    | ok proof =>
      rw [hd] at h
      refine ⟨proof, rfl, ?_⟩
      by_cases hs : proof.size = data.length
      · refine inclusion_sound _ data _ proof hs (verdict_true ?_)
        rw [← leaf.leafHash_eq]
        simpa [bind, Except.bind, pure, Except.pure, hs] using h
      · simp [bind, Except.bind, pure, Except.pure, hs] at h

/-! ### Completeness -/

/-- `PATH` (RFC 9162 section 2.1.3.1): the proof a producer builds for the leaf at `i`, from the leaves' hashes. -/
def inclusionPath (p : Profile) (leaves : List Digest) (i : Nat) : List Digest :=
  if h : 2 ≤ leaves.length then
    let k := 2 ^ (leaves.length - 1).log2
    if i < k then inclusionPath p (leaves.take k) i ++ [treeHash p (leaves.drop k)]
    else inclusionPath p (leaves.drop k) (i - k) ++ [treeHash p (leaves.take k)]
  else []
termination_by leaves.length
decreasing_by
  all_goals
    have hk : 2 ^ (leaves.length - 1).log2 ≤ leaves.length - 1 := Nat.log2_self_le (by omega)
    have hp : 0 < 2 ^ (leaves.length - 1).log2 := Nat.two_pow_pos _
    simp only [List.length_take, List.length_drop] at *
    omega

theorem inclusionPath_split (p : Profile) (xs : List Digest) (i : Nat) (h : 2 ≤ xs.length) :
    inclusionPath p xs i =
      if i < 2 ^ (xs.length - 1).log2 then
        inclusionPath p (xs.take (2 ^ (xs.length - 1).log2)) i ++ [treeHash p (xs.drop (2 ^ (xs.length - 1).log2))]
      else inclusionPath p (xs.drop (2 ^ (xs.length - 1).log2)) (i - 2 ^ (xs.length - 1).log2) ++
        [treeHash p (xs.take (2 ^ (xs.length - 1).log2))] := by
  rw [inclusionPath, dite_eq_left h]

theorem inclusionPath_one (p : Profile) (d : Digest) (i : Nat) : inclusionPath p [d] i = [] := by
  rw [inclusionPath, dite_eq_right (by simp)]

/-- A node's neighbour in its pair, if it has one. -/
def sibling (xs : List Digest) (i : Nat) : List Digest := (if i % 2 = 1 then xs[i - 1]? else xs[i + 1]?).toList

/-- A path is a node's neighbour, then its parent's path. -/
theorem inclusionPath_pairUp (p : Profile) (xs : List Digest) (i : Nat) (h : 2 ≤ xs.length) (hi : i < xs.length) :
    inclusionPath p xs i = sibling xs i ++ inclusionPath p (pairUp p xs) (i / 2) := by
  match hx : xs with
  | [a, b] =>
    have h1 : (1 : Nat).log2 = 0 := by decide
    match i, hi with
    | 0, _ => simp [inclusionPath_split, h1, sibling, pairUp, inclusionPath_one, treeHash_one]
    | 1, _ => simp [inclusionPath_split, h1, sibling, pairUp, inclusionPath_one, treeHash_one]
  | a :: b :: c :: rest =>
    rw [← hx] at hi ⊢
    have h3 : 3 ≤ xs.length := by simp [hx]
    obtain ⟨k, hk, hk', h0, hlt, ht, hd⟩ := split_pairUp p xs h3
    have hl := length_pairUp p xs
    rw [inclusionPath_split p xs i (by omega), inclusionPath_split p (pairUp p xs) _ (by omega), hk, hk', ht, hd,
      (pairUp_tree p _).1, (pairUp_tree p _).1]
    by_cases hlow : i < 2 * k
    · have hlen : (xs.take (2 * k)).length = 2 * k := by rw [List.length_take]; omega
      rw [ite_eq_left hlow, ite_eq_left (by omega), inclusionPath_pairUp p (xs.take (2 * k)) i (by omega) (by omega),
        List.append_assoc]
      congr 1
      unfold sibling
      split <;> rw [List.getElem?_take_of_lt (by omega)]
    · rw [ite_eq_right hlow, ite_eq_right (by omega), show i / 2 - k = (i - 2 * k) / 2 by omega]
      by_cases h1 : (xs.drop (2 * k)).length = 1
      · obtain ⟨d, hd⟩ := List.length_eq_one_iff.mp h1
        have : sibling xs i = [] := by
          rw [List.length_drop] at h1
          unfold sibling
          rw [ite_eq_right (by omega), List.getElem?_eq_none (by omega)]; rfl
        rw [hd, this]; simp [pairUp, inclusionPath_one]
      · have hlen : (xs.drop (2 * k)).length = xs.length - 2 * k := List.length_drop
        rw [inclusionPath_pairUp p (xs.drop (2 * k)) (i - 2 * k) (by omega) (by omega), List.append_assoc]
        congr 1
        unfold sibling
        by_cases ho : i % 2 = 1
        · rw [ite_eq_left ho, ite_eq_left (by omega), List.getElem?_drop]; congr 2; omega
        · rw [ite_eq_right ho, ite_eq_right (by omega), List.getElem?_drop]; congr 2; omega
termination_by xs.length
decreasing_by all_goals simp_wf; simp only [List.length_take, List.length_drop, hx, List.length_cons] at *; omega

theorem climb_complete (p : Profile) (sn : Nat) (xs : List Digest) (fn : Nat) (r : Digest) (hl : xs.length = sn + 1)
    (hr : xs[fn]? = some r) : climbInclusion p (inclusionPath p xs fn) fn sn r = .ok (treeHash p xs) := by
  have hf : fn < xs.length := (List.getElem?_eq_some_iff.mp hr).1
  by_cases h0 : sn = 0
  · subst h0
    match xs, hl with
    | [d], _ =>
      obtain rfl : fn = 0 := by simpa using hf
      obtain rfl : d = r := by simpa using hr
      simp [inclusionPath_one, climbInclusion, treeHash_one]
  · have hu : (pairUp p xs).length = sn / 2 + 1 := by rw [length_pairUp]; omega
    rw [inclusionPath_pairUp p xs fn (by omega) hf, ← (pairUp_tree p xs).1]
    by_cases he : fn % 2 = 0 ∧ fn = sn
    · obtain ⟨he, rfl⟩ := he
      have e : 2 * (fn / 2) = fn := by omega
      rw [(climb_promoted p _ r he h0).1, sibling, ite_eq_right (by omega), List.getElem?_eq_none (by omega)]
      exact climb_complete p (fn / 2) (pairUp p xs) (fn / 2) r hu
        (pairUp_last p (fn / 2) xs (by omega) (by rw [e]; exact hr))
    · by_cases ho : fn % 2 = 1
      · obtain ⟨y, hy⟩ : ∃ y, xs[fn - 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
        simp only [sibling, ho, ite_true, hy, Option.toList_some, List.singleton_append, climbInclusion, h0, ite_false,
          true_or, shiftToOdd_odd ho]
        exact climb_complete p (sn / 2) (pairUp p xs) (fn / 2) _ hu
          (pairUp_pair p (fn / 2) xs (by rw [← hy]; congr 1; omega) (by rw [← hr]; congr 1; omega)).1
      · obtain ⟨y, hy⟩ : ∃ y, xs[fn + 1]? = some y := ⟨_, List.getElem?_eq_getElem (by omega)⟩
        have hne : fn ≠ sn := by omega
        simp only [sibling, ho, ite_false, hy, Option.toList_some, List.singleton_append, climbInclusion, h0, hne,
          or_self]
        exact climb_complete p (sn / 2) (pairUp p xs) (fn / 2) _ hu
          (pairUp_pair p (fn / 2) xs (by rw [← hr]; congr 1; omega) (by rw [← hy]; congr 1; omega)).1
termination_by sn
decreasing_by all_goals omega

/-- **Inclusion is complete.** The proof built for a leaf of any tree of at most `2^63 - 1` leaves is accepted by
`verifyInclusion`, from the leaf's digest. `merkle_verify` first bounds the leaf's weight, which this does not
speak of. -/
theorem inclusion_complete (p : Profile) (data : List (List UInt8)) (i : Nat) (d : List UInt8)
    (h : data[i]? = some d) (hb : data.length ≤ maxTreeIndex) :
    verifyInclusion p (rootOf p data) (p.leaf d)
      { index := i, size := data.length, path := inclusionPath p (data.map p.leaf) i,
        inTree := (List.getElem?_eq_some_iff.mp h).1, bounded := hb } = .ok () := by
  have hi := (List.getElem?_eq_some_iff.mp h).1
  have := climb_complete p (data.length - 1) (data.map p.leaf) i (p.leaf d) (by rw [List.length_map]; omega)
    (by rw [List.getElem?_map, h]; rfl)
  simp [verifyInclusion, this, bind, Except.bind, rootOf, matchRoot]

end Jlvm.Crypto.Merkle
