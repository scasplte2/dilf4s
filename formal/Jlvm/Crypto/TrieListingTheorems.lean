import Jlvm.Crypto.TrieTheorems

/-
Soundness of the trie's prefix and range proofs (docs/specs/trie.md section 4): an accepted listing is every key the query
asks for, in key order, with nothing left out.
-/

namespace Jlvm.Crypto.Trie

/-! ### Queries -/

/-- A query meets every subtree that could hold a key it lists. -/
def Query.Sound (q : Query) : Prop := ∀ path key : List Bool, path <+: key → q.lists key = true → q.meets path = true

theorem prefixQuery_sound (p : List Bool) : (prefixQuery p).Sound := by
  intro path key h hl
  simp only [prefixQuery, List.isPrefixOf_iff_prefix, Bool.or_eq_true] at *
  exact List.prefix_or_prefix_of_prefix h hl

theorem pathLt_irrefl : (a : List Bool) → pathLt a a = false
  | [] => rfl
  | a :: as => by simp [pathLt, pathLt_irrefl as]

/-- A path sorts before whatever its extension does. -/
theorem pathLt_of_prefix : (a r c : List Bool) → pathLt (a ++ r) c = true → pathLt a c = true
  | _, _, [], h => by simp [pathLt] at h
  | [], _, _ :: _, _ => rfl
  | a :: as, r, c :: cs, h => by
    simp only [List.cons_append, pathLt] at h ⊢
    split
    · next e => rw [ite_eq_left e] at h; exact pathLt_of_prefix as r cs h
    · next e => rwa [ite_eq_right e] at h

/-- A path that sorts before a bound it does not start takes its extensions with it. -/
theorem pathLt_extend : (a r c : List Bool) → pathLt a c = true → a.isPrefixOf c = false →
    pathLt (a ++ r) c = true
  | [], _, _, _, h => by simp at h
  | _ :: _, _, [], h, _ => by simp [pathLt] at h
  | a :: as, r, c :: cs, h, hp => by
    simp only [List.cons_append, pathLt] at h ⊢
    split
    · next e =>
      subst e
      rw [ite_eq_left rfl] at h
      exact pathLt_extend as r cs h (by simpa [List.isPrefixOf] using hp)
    · next e => rwa [ite_eq_right e] at h

theorem rangeQuery_sound (lower : List Bool) (upper : Option (List Bool)) : (rangeQuery lower upper).Sound := by
  rintro path _ ⟨r, rfl⟩ hl
  simp only [rangeQuery, Bool.and_eq_true, Bool.not_eq_true'] at hl ⊢
  refine ⟨?_, ?_⟩
  · cases h1 : pathLt path lower with
    | false => rfl
    | true =>
      cases h2 : path.isPrefixOf lower with
      | true => rfl
      | false => rw [pathLt_extend path r lower h1 h2] at hl; exact absurd hl.1 (by simp)
  · cases upper with
    | none => rfl
    | some u => exact pathLt_of_prefix path r u hl.2

/-! ### Listings -/

/-- What a part of a trie lists, the trie does. -/
theorem Node.PartOf.list (q : Query) : (n t : Node) → (path : List Bool) → (l : Listing) → n.PartOf t →
    n.list q path = some l → t.list q path = some l
  | .stub h, t, path, l, _, hl => by
    unfold Node.list at hl ⊢
    split at hl
    · next hm => rw [ite_eq_left hm]; exact hl
    · cases hl
  | .leaf _ _, _, _, _, h, hl => by rw [show _ = _ from h]; exact hl
  | .one s v b c, _, path, l, ⟨c', h, hc⟩, hl => by
    subst h
    unfold Node.list at hl ⊢
    split
    · next hm => rw [ite_eq_left hm] at hl; exact hl
    · next hm =>
      rw [ite_eq_right hm] at hl
      obtain ⟨below, h1, h2⟩ := Option.bind_eq_some_iff.mp hl
      exact Option.bind_eq_some_iff.mpr ⟨below, PartOf.list q c c' _ _ hc h1, h2⟩
  | .two s v l r, _, path, out, ⟨l', r', h, hl, hr⟩, ho => by
    subst h
    unfold Node.list at ho ⊢
    split
    · next hm => rw [ite_eq_left hm] at ho; exact ho
    · next hm =>
      rw [ite_eq_right hm] at ho
      obtain ⟨below, h1, ho⟩ := Option.bind_eq_some_iff.mp ho
      obtain ⟨above, h2, h3⟩ := Option.bind_eq_some_iff.mp ho
      exact Option.bind_eq_some_iff.mpr ⟨below, PartOf.list q l l' _ _ hl h1,
        Option.bind_eq_some_iff.mpr ⟨above, PartOf.list q r r' _ _ hr h2, h3⟩⟩

theorem filter_unmet {q : Query} (hq : q.Sound) (n : Node) (path : List Bool) (h : q.meets path = false) :
    (n.entries path).filter (fun e => q.lists e.1) = [] := by
  rw [List.filter_eq_nil_iff]
  intro e he hl
  rw [hq path e.1 (entries_prefix n path e he) hl] at h
  cases h

/-- A whole trie lists exactly its entries that the query asks for: no subtree the listing skips holds one. -/
theorem list_whole {q : Query} (hq : q.Sound) : (n : Node) → (path : List Bool) → n.Whole →
    n.list q path = some ((n.entries path).filter fun e => q.lists e.1)
  | .stub _, _, h => h.elim
  | .leaf s v, path, _ => by
    unfold Node.list
    split
    · next hm => rw [filter_unmet hq _ _ (by simpa using hm)]
    · simp [Node.entries, List.filter_cons]
  | .one s v b c, path, hw => by
    unfold Node.list
    split
    · next hm => rw [filter_unmet hq _ _ (by simpa using hm)]
    · simp only [list_whole hq c _ hw, Node.entries, List.filter_cons]
      split <;> simp_all
  | .two s v l r, path, hw => by
    unfold Node.list
    split
    · next hm => rw [filter_unmet hq _ _ (by simpa using hm)]
    · simp only [list_whole hq l _ hw.1, list_whole hq r _ hw.2]
      cases v with
      | none => simp [Node.entries]
      | some v =>
        simp only [Node.entries, Option.map_some, Option.toList_some, List.filter_append, List.filter_cons]
        split <;> simp_all

/-- **A listing is complete.** What a part of a whole trie lists is every entry of the trie the query asks for. -/
theorem list_sound {q : Query} (hq : q.Sound) (p t : Proof) (l : Listing) (hw : Whole t) (h : PartOf p t)
    (hl : list q p = some l) : l = (entries t).filter fun e => q.lists e.1 := by
  match p, t with
  | none, _ => rw [show _ = _ from h]; cases hl; rfl
  | some n, none =>
    rw [show n = _ from h] at hl
    simp only [list, Node.list] at hl
    split at hl
    · cases hl; rfl
    · cases hl
  | some n, some t =>
    have := Node.PartOf.list q n t [] l h hl
    rw [list_whole hq t [] hw] at this
    exact (Option.some.inj this).symm

/-! ### Key order -/

theorem pathLt_append (p a b : List Bool) : pathLt (p ++ a) (p ++ b) = pathLt a b := by
  induction p with
  | nil => rfl
  | cons x p ih => simp [pathLt, ih]

/-- A trie's entries are in key order, and so no key has two. -/
theorem entries_sorted : (n : Node) → (path : List Bool) →
    (n.entries path).Pairwise fun a b => pathLt a.1 b.1 = true
  | .stub _, _ => .nil
  | .leaf _ _, _ => List.pairwise_singleton _ _
  | .one s v b c, path => by
    refine List.pairwise_cons.mpr ⟨fun e he => ?_, entries_sorted c _⟩
    exact own (entries_prefix c _ e he)
  | .two s v l r, path => by
    refine List.pairwise_append.mpr ⟨by cases v <;> simp, List.pairwise_append.mpr
      ⟨entries_sorted l _, entries_sorted r _, fun a ha b hb => ?_⟩, fun a ha b hb => ?_⟩
    · obtain ⟨x, hx⟩ := entries_prefix l _ a ha
      obtain ⟨y, hy⟩ := entries_prefix r _ b hb
      rw [← hx, ← hy, List.append_assoc _ [false], List.append_assoc _ [true], pathLt_append]; rfl
    · obtain ⟨_, _, rfl⟩ : ∃ v', v = some v' ∧ (path ++ s, v') = a := by simpa using ha
      rcases List.mem_append.mp hb with hb | hb
      · exact own (entries_prefix l _ b hb)
      · exact own (entries_prefix r _ b hb)
where
  own {p key : List Bool} {b : Bool} (h : p ++ [b] <+: key) : pathLt p key = true := by
    obtain ⟨x, rfl⟩ := h
    have := pathLt_append p [] ([b] ++ x)
    rw [List.append_nil] at this
    rw [List.append_assoc, this]; rfl

theorem Holds.sorted {mode : KeyMode} {t : Proof} {data : List (List Bool × List UInt8)} (d : Holds mode t data) :
    data.Pairwise fun a b => pathLt a.1 b.1 = true := by
  have h : (Trie.entries t).Pairwise fun a b => pathLt a.1 b.1 = true := by
    cases t with
    | none => exact .nil
    | some n => exact entries_sorted n []
  rw [d.entries, List.pairwise_map] at h
  exact h

/-- `Holds` is met: the trie of the one-byte keys 0x00 and 0x80, whose paths part at their first bit. -/
example (a b : List UInt8) :
    Holds (.fixed 1)
      (some (.two [] none (.leaf (List.replicate 7 false) (valueHash a)) (.leaf (List.replicate 7 false) (valueHash b))))
      [(bits [0x00], a), (bits [0x80], b)] :=
  ⟨⟨trivial, trivial⟩, rfl, by decide, rfl⟩

/-! ### Keys and their paths -/

/-- A key starts with a prefix exactly when its path starts with the prefix's. -/
theorem bits_prefix : (p k : List UInt8) → (bits p <+: bits k ↔ p <+: k)
  | [], _ => by simp [bits]
  | a :: p, [] => by simp [bits]
  | a :: p, b :: k => by
    have e (x : UInt8) (xs : List UInt8) :
        bits (x :: xs) = ([7, 6, 5, 4, 3, 2, 1, 0].map fun i => x.toNat.testBit i) ++ bits xs := rfl
    rw [e, e, List.cons_prefix_cons, ← bits_prefix p k]
    constructor
    · intro h
      simp only [List.map_cons, List.map_nil, List.cons_append, List.nil_append, List.cons_prefix_cons] at h
      obtain ⟨h7, h6, h5, h4, h3, h2, h1, h0, h⟩ := h
      refine ⟨UInt8.toNat_inj.mp (Nat.eq_of_testBit_eq fun i => ?_), h⟩
      by_cases hi : i < 8
      · match i, hi with
        | 0, _ | 1, _ | 2, _ | 3, _ | 4, _ | 5, _ | 6, _ | 7, _ => assumption
      · have big (x : UInt8) : x.toNat.testBit i = false :=
          Nat.testBit_lt_two_pow (Nat.lt_of_lt_of_le x.toNat_lt (Nat.pow_le_pow_right (by omega) (by omega)))
        rw [big, big]
    · rintro ⟨rfl, h⟩
      exact (List.prefix_append_right_inj _).mpr h

/-- Two keys of one path are one key. -/
theorem bits_inj {a b : List UInt8} (h : bits a = bits b) : a = b :=
  List.IsPrefix.eq_of_length ((bits_prefix a b).mp (h ▸ List.prefix_rfl))
    (Nat.le_antisymm ((bits_prefix a b).mp (h ▸ List.prefix_rfl)).length_le
      ((bits_prefix b a).mp (h ▸ List.prefix_rfl)).length_le)

/-- The low `n` bits of a number, most significant first. -/
def lowBits : Nat → Nat → List Bool
  | 0, _ => []
  | n + 1, x => x.testBit n :: lowBits n x

theorem mod_two_pow_succ (x n : Nat) : x % 2 ^ (n + 1) = x % 2 ^ n + 2 ^ n * (x.testBit n).toNat := by
  rw [Nat.pow_succ, Nat.mod_mul, Nat.testBit_eq_decide_div_mod_eq]
  rcases Nat.mod_two_eq_zero_or_one (x / 2 ^ n) with h | h <;> simp [h]

/-- Numbers' bits, most significant first, sort as the numbers do, and equal ones leave the order to what follows. -/
theorem pathLt_lowBits (x y : Nat) (u v : List Bool) : (n : Nat) →
    pathLt (lowBits n x ++ u) (lowBits n y ++ v) =
      if x % 2 ^ n < y % 2 ^ n then true else if x % 2 ^ n = y % 2 ^ n then pathLt u v else false
  | 0 => by simp [lowBits, Nat.mod_one]
  | n + 1 => by
    have hx := Nat.mod_lt x (Nat.two_pow_pos n)
    have hy := Nat.mod_lt y (Nat.two_pow_pos n)
    have ex : x % 2 ^ (n + 1) = x % 2 ^ n + 2 ^ n * (x.testBit n).toNat := mod_two_pow_succ ..
    have ey : y % 2 ^ (n + 1) = y % 2 ^ n + 2 ^ n * (y.testBit n).toNat := mod_two_pow_succ ..
    rw [ex, ey]
    simp only [lowBits, List.cons_append, pathLt, pathLt_lowBits x y u v n]
    generalize x % 2 ^ n = a at *
    generalize y % 2 ^ n = b at *
    generalize 2 ^ n = k at *
    cases x.testBit n <;> cases y.testBit n <;>
      simp only [Bool.toNat_true, Bool.toNat_false, Nat.mul_one, Nat.mul_zero, Nat.add_zero, ite_true,
        Nat.add_lt_add_iff_right, Nat.add_right_cancel_iff, Bool.false_eq_true, Bool.true_eq_false, ite_false]
    · rw [ite_eq_left (by omega)]
    · rw [ite_eq_right (by omega), ite_eq_right (by omega)]

/-- **Keys sort as their paths do.** The bitwise order of trie.md section 4 is the bytewise one, a proper prefix before
its extensions in both. -/
theorem pathLt_bits : (a b : List UInt8) → pathLt (bits a) (bits b) = Value.lexLt a b
  | [], [] => rfl
  | [], _ :: _ => rfl
  | _ :: _, [] => rfl
  | x :: a, y :: b => by
    have e (x : UInt8) (xs : List UInt8) : bits (x :: xs) = lowBits 8 x.toNat ++ bits xs := rfl
    rw [e, e, pathLt_lowBits, pathLt_bits a b, Value.lexLt, Nat.mod_eq_of_lt x.toNat_lt, Nat.mod_eq_of_lt y.toNat_lt]
    simp only [UInt8.lt_iff_toNat_lt, ← UInt8.toNat_inj]

/-! ### The operations' checks -/

/-- Two lists of keys and values that agree once the values are hashed agree, or there is a collision. -/
theorem values_binds : (xs ys : List (List Bool × List UInt8)) →
    xs.map (fun (k, b) => (k, valueHash b)) = ys.map (fun (k, b) => (k, valueHash b)) →
    xs = ys ∨ Collides Algorithm.sha256.hash (xs.map fun (_, b) => valueInput b) (ys.map fun (_, b) => valueInput b)
  | [], [], _ => .inl rfl
  | [], _ :: _, h => by simp at h
  | _ :: _, [], h => by simp at h
  | (k, b) :: xs, (k', b') :: ys, h => by
    simp only [List.map_cons, List.cons.injEq, Prod.mk.injEq] at h
    obtain ⟨⟨rfl, hb⟩, h⟩ := h
    rw [valueHash_eq, valueHash_eq] at hb
    rcases eq_or_collides List.mem_cons_self List.mem_cons_self hb with e | c
    · obtain rfl := List.append_cancel_left (List.append_cancel_left e)
      refine (values_binds xs ys h).imp (fun h => by rw [h]) fun c => ?_
      exact c.mono (fun _ h => List.mem_cons_of_mem _ h) fun _ h => List.mem_cons_of_mem _ h
    · exact .inr c

/-- A listing check is sound: when it answers `true` against the root of a trie that holds `data`, the claimed entries are
exactly those of `data` the query asks for, in `data`'s order, or there is a collision. -/
theorem listingHolds_sound {mode : KeyMode} {t : Proof} {data : List (List Bool × List UInt8)} (d : Holds mode t data)
    (kind : TrieQuery) {q : Query} (hq : q.Sound) (claim : List (List Bool × Weighed)) (w : Weighed)
    (h : listingHolds mode (rootOf t) kind q claim w = .ok true) :
    ∃ p, decodeProof w = .ok p ∧
      (claim.map (fun (k, v) => (k, commit v.value)) = data.filter (fun e => q.lists e.1) ∨
      Collides Algorithm.sha256.hash (dataInputs t data) (checkInputs p (claim.map (·.2)))) := by
  unfold listingHolds at h
  obtain ⟨_, _, h⟩ := bind_ok h
  obtain ⟨o, hv, h⟩ := bind_ok h
  cases o with
  | none => cases h
  | some p =>
    obtain ⟨hd, hv⟩ := verified_some hv
    refine ⟨p, hd, ?_⟩
    rcases verify_sound d.width t p d.whole d.admits hv with hp | c
    · simp only at h
      cases hl : list q p with
      | none => rw [hl] at h; cases h
      | some l =>
        rw [hl] at h
        have hx : l = claim.map fun (k, v) => (k, valueHash (commit v.value)) := by
          simpa [pure, Except.pure] using h
        have hs := list_sound hq p t l d.whole hp hl
        rw [hx, d.entries, List.filter_map] at hs
        have hs : (data.filter fun e => q.lists e.1).map (fun (k, b) => (k, valueHash b)) =
            (claim.map fun (k, v) => (k, commit v.value)).map fun (k, b) => (k, valueHash b) := by
          rw [List.map_map]; exact hs.symm
        refine (values_binds _ _ hs).imp Eq.symm fun c => c.mono (fun x hx => ?_) fun x hx => ?_
        · obtain ⟨e, he, rfl⟩ := List.mem_map.mp hx
          exact List.mem_append_right _ (List.mem_map.mpr ⟨e, (List.mem_filter.mp he).1, rfl⟩)
        · exact List.mem_append_right _ (by simpa using hx)
    · exact .inr (c.mono (fun _ h => List.mem_append_left _ h) fun _ h => List.mem_append_left _ h)

/-- **`trie_prefix_verify` is sound and complete in what it lists**: `true` means the claimed entries are exactly the
trie's whose keys start with the prefix. -/
theorem prefixHolds_sound {mode : KeyMode} {t : Proof} {data : List (List Bool × List UInt8)} (d : Holds mode t data)
    (p : List UInt8) (claim : List (List Bool × Weighed)) (w : Weighed)
    (h : prefixHolds mode (rootOf t) p claim w = .ok true) :
    ∃ proof, decodeProof w = .ok proof ∧
      (claim.map (fun (k, v) => (k, commit v.value)) = data.filter (fun e => (bits p).isPrefixOf e.1) ∨
      Collides Algorithm.sha256.hash (dataInputs t data) (checkInputs proof (claim.map (·.2)))) :=
  listingHolds_sound d _ (prefixQuery_sound _) claim w h

/-- **`trie_range_verify` is sound and complete in what it lists**: `true` means the claimed entries are exactly the
trie's whose keys are at or after `lower`, and before `upper` if there is one. -/
theorem rangeHolds_sound {mode : KeyMode} {t : Proof} {data : List (List Bool × List UInt8)} (d : Holds mode t data)
    (lower : List UInt8) (upper : Option (List UInt8)) (claim : List (List Bool × Weighed)) (w : Weighed)
    (h : rangeHolds mode (rootOf t) lower upper claim w = .ok true) :
    ∃ proof, decodeProof w = .ok proof ∧
      (claim.map (fun (k, v) => (k, commit v.value)) =
        data.filter (fun e => !pathLt e.1 (bits lower) && (upper.map bits).all (pathLt e.1 ·)) ∨
      Collides Algorithm.sha256.hash (dataInputs t data) (checkInputs proof (claim.map (·.2)))) :=
  listingHolds_sound d _ (rangeQuery_sound _ _) claim w h

end Jlvm.Crypto.Trie
