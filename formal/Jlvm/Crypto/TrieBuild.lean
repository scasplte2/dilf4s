import Jlvm.Crypto.Commitment

/-
A producer's trie (docs/specs/trie.md section 2), built from its entries in key order, and the proof that it is what the
soundness theorems assume of a root: a whole trie of the mode that holds exactly those entries.
-/

namespace Jlvm.Crypto.Trie

/-! ### The build -/

/-- The longest common prefix. -/
def common : List Bool → List Bool → List Bool
  | a :: as, b :: bs => if a = b then a :: common as bs else []
  | _, _ => []

/-- What a path and the keys of a listing all start with. -/
def shared (first : List Bool) (rest : Listing) : List Bool := rest.foldl (fun s e => common s e.1) first

/-- The value of the key that ends exactly after a segment. -/
def endingAt (s : List Bool) (es : Listing) : Option Digest :=
  es.findSome? fun e => if after s e.1 = some [] then some e.2 else none

/-- The entry's key past a segment and a bit, if it goes on so. -/
def onwardOne (s : List Bool) (b : Bool) (e : List Bool × Digest) : Option (List Bool × Digest) :=
  (after (s ++ [b]) e.1).map (·, e.2)

/-- The entries that go on past a segment with a bit, by what follows it. -/
def onward (s : List Bool) (b : Bool) (es : Listing) : Listing := es.filterMap (onwardOne s b)

/-- A branch, or nothing where the branch invariant (section 2) allows none. -/
def branch (s : List Bool) : Option Digest → Option Node → Option Node → Option Node
  | v, some l, some r => some (.two s v l r)
  | some v, some l, none => some (.one s v false l)
  | some v, none, some r => some (.one s v true r)
  | _, none, none | none, some _, none | none, none, some _ => none

def pathSize (es : Listing) : Nat := (es.map fun e => e.1.length + 1).sum

theorem pathSize_onward (s : List Bool) (b : Bool) (es : Listing) :
    pathSize (onward s b es) + es.length ≤ pathSize es := by
  induction es with
  | nil => exact Nat.le_refl _
  | cons e es ih =>
    unfold onward at ih ⊢
    rw [List.filterMap_cons]
    cases h : onwardOne s b e with
    | none => simp only [pathSize, List.map_cons, List.sum_cons, List.length_cons] at *; omega
    | some f =>
      simp only [onwardOne, Option.map_eq_some_iff] at h
      obtain ⟨r, h, rfl⟩ := h
      have := congrArg List.length (after_some h)
      simp only [List.length_append, List.length_cons, List.length_nil] at this
      simp only [pathSize, List.map_cons, List.sum_cons, List.length_cons] at *
      omega

/-- The trie of these entries, which are in key order: a branch where keys part, or where one ends and others go on, its
segment as long as they agree. -/
def build (es : Listing) : Proof :=
  match es with
  | [] => none
  | [e] => some (.leaf e.1 e.2)
  | e :: e' :: rest =>
    let s := shared e.1 (e' :: rest)
    branch s (endingAt s (e :: e' :: rest)) (build (onward s false (e :: e' :: rest)))
      (build (onward s true (e :: e' :: rest)))
termination_by pathSize es
decreasing_by
  · have := pathSize_onward (shared e.1 (e' :: rest)) false (e :: e' :: rest)
    simp only [List.length_cons] at this; omega
  · have := pathSize_onward (shared e.1 (e' :: rest)) true (e :: e' :: rest)
    simp only [List.length_cons] at this; omega

/-! ### Segments -/

theorem common_prefix : (a b : List Bool) → common a b <+: a ∧ common a b <+: b
  | [], _ => by simp [common]
  | _ :: _, [] => by simp [common]
  | a :: as, b :: bs => by
    unfold common
    split
    · next h => subst h; simp [common_prefix as bs]
    · simp

theorem prefix_common : (p a b : List Bool) → p <+: a → p <+: b → p <+: common a b
  | [], _, _, _, _ => List.nil_prefix
  | _ :: _, [], _, h, _ => by simp at h
  | _ :: _, _ :: _, [], _, h => by simp at h
  | p :: ps, a :: as, b :: bs, h, h' => by
    rw [List.cons_prefix_cons] at h h'
    obtain ⟨rfl, h⟩ := h
    obtain ⟨rfl, h'⟩ := h'
    simp only [common, ite_true, List.cons_prefix_cons, true_and]
    exact prefix_common ps as bs h h'

theorem shared_prefix : (rest : Listing) → (first : List Bool) →
    shared first rest <+: first ∧ ∀ e ∈ rest, shared first rest <+: e.1
  | [], _ => ⟨List.prefix_rfl, by simp⟩
  | e :: rest, first => by
    obtain ⟨h1, h2⟩ := shared_prefix rest (common first e.1)
    obtain ⟨c1, c2⟩ := common_prefix first e.1
    refine ⟨h1.trans c1, fun x hx => ?_⟩
    rcases List.mem_cons.mp hx with rfl | hx
    · exact h1.trans c2
    · exact h2 x hx

theorem prefix_shared : (rest : Listing) → (first p : List Bool) → p <+: first → (∀ e ∈ rest, p <+: e.1) →
    p <+: shared first rest
  | [], _, _, h, _ => h
  | e :: rest, _, p, h, hr =>
    prefix_shared rest _ p (prefix_common p _ _ h (hr e List.mem_cons_self))
      fun x hx => hr x (List.mem_cons_of_mem _ hx)

/-! ### The parts of a listing -/

/-- Entries put back under a path. -/
def under (path : List Bool) (es : Listing) : Listing := es.map fun e => (path ++ e.1, e.2)

abbrev InOrder (es : Listing) : Prop := es.Pairwise fun a b => pathLt a.1 b.1 = true

/-- Entries in key order that share a segment are the one that ends there, those that go on with 0, then those that go
on with 1. -/
theorem parts (s : List Bool) : (es : Listing) → (∀ e ∈ es, s <+: e.1) → InOrder es →
    es = (endingAt s es).toList.map (s, ·) ++
      (under (s ++ [false]) (onward s false es) ++ under (s ++ [true]) (onward s true es))
  | [], _, _ => rfl
  | (k, v) :: es, hs, ho => by
    obtain ⟨hk, ho⟩ := List.pairwise_cons.mp ho
    have ih := parts s es (fun e h => hs e (List.mem_cons_of_mem _ h)) ho
    obtain ⟨r, rfl⟩ := hs (k, v) List.mem_cons_self
    have end_none (r' : List Bool) (h : pathLt (s ++ r') s = false) (hr : r' = r) : endingAt s es = none := by
      cases he : endingAt s es with
      | none => rfl
      | some w =>
        have hm : (s, w) ∈ es := by rw [ih, he]; simp
        have := hk _ hm
        rw [← hr] at this
        rw [this] at h; cases h
    have e1 (r : List Bool) : endingAt s ((s ++ r, v) :: es) = if r = [] then some v else endingAt s es := by
      unfold endingAt
      rw [List.findSome?_cons]
      simp only [after_append, Option.some.injEq]
      by_cases h : r = [] <;> simp [h]
    have e2 (b : Bool) (r : List Bool) (o : Option (List Bool)) (h : after (s ++ [b]) (s ++ r) = o) :
        onward s b ((s ++ r, v) :: es) = (o.map (·, v)).toList ++ onward s b es := by
      unfold onward
      rw [List.filterMap_cons]
      simp only [onwardOne, h]
      cases o <;> rfl
    have a1 (b : Bool) (r : List Bool) : after (s ++ [b]) (s ++ b :: r) = some r := by
      rw [show s ++ b :: r = s ++ [b] ++ r by simp, after_append]
    have a2 (b : Bool) (r : List Bool) (h : ¬∃ t, r = b :: t) : after (s ++ [b]) (s ++ r) = none := by
      cases ha : after (s ++ [b]) (s ++ r) with
      | none => rfl
      | some t => exact absurd ⟨t, by simpa using after_some ha⟩ h
    have lt (r' : List Bool) : pathLt (s ++ r') s = false := by
      have := pathLt_append s r' []
      rw [List.append_nil] at this
      rw [this]; cases r' <;> rfl
    match r with
    | [] =>
      rw [e1, e2 false [] none (a2 _ _ (by simp)), e2 true [] none (a2 _ _ (by simp))]
      rw [end_none [] (lt []) rfl] at ih
      simp only [ite_true, Option.toList_some, List.map_cons, List.map_nil, Option.map_none, Option.toList_none,
        List.nil_append, List.append_nil, List.cons_append, List.cons.injEq, true_and]
      simpa using ih
    | false :: r =>
      rw [e1, e2 false _ _ (a1 false r), e2 true _ none (a2 _ _ (by simp)), ite_eq_right (by simp),
        end_none _ (lt _) rfl]
      rw [end_none _ (lt _) rfl] at ih
      simp only [Option.toList_none, List.map_nil, List.nil_append] at ih
      simp only [Option.toList_none, List.map_nil, List.nil_append, Option.map_some, Option.toList_some,
        List.cons_append, under, List.map_cons, Option.map_none]
      conv => lhs; rw [ih]
      simp [under]
    | true :: r =>
      have hf : onward s false es = [] := by
        cases hc : onward s false es with
        | nil => rfl
        | cons x xs =>
          have hm : (s ++ [false] ++ x.1, x.2) ∈ es := by rw [ih, hc]; simp [under]
          have := hk _ hm
          rw [List.append_assoc, pathLt_append] at this
          simp [pathLt] at this
      rw [e1, e2 false _ none (a2 _ _ (by simp)), e2 true _ _ (a1 true r), ite_eq_right (by simp),
        end_none _ (lt _) rfl, hf]
      rw [end_none _ (lt _) rfl, hf] at ih
      simp only [Option.toList_none, List.map_nil, List.nil_append, under] at ih
      simp only [Option.toList_none, List.map_nil, List.nil_append, Option.map_some, Option.toList_some,
        List.cons_append, under, List.map_cons, Option.map_none]
      conv => lhs; rw [ih]
      simp

/-! ### What the build holds -/

/-- A node is the trie of a listing below any path, and keeps the mode's rules wherever the listing's keys end as the
mode's keys do. -/
structure Node.Is (n : Node) (es : Listing) : Prop where
  whole : n.Whole
  entries : ∀ path, n.entries path = under path es
  admits : ∀ mode start, (∀ e ∈ es, endsKey mode (start + e.1.length) = true) → n.checkMode mode start = .ok ()

theorem endsKey_le {mode : KeyMode} {bit : Nat} (h : endsKey mode bit = true) : bit ≤ maxBits mode := by
  cases mode <;> simp [endsKey, maxBits] at h ⊢ <;> omega

/-- A branch's value ends a key, and a key goes on past it: only a variable mode has both, and there the branch leaves
that key a bit. -/
theorem checkBranch_value {mode : KeyMode} {bit more : Nat} (h : endsKey mode bit = true)
    (hm : endsKey mode (bit + 1 + more) = true) : checkBranch mode bit true = .ok () := by
  have hlt : ¬bit ≥ maxBits mode := by have := endsKey_le hm; omega
  have hv : endsBranchValue mode bit = true := by
    cases mode with
    | fixed n => simp [endsKey] at h hm; omega
    | «variable» n => exact h
  simp [checkBranch, hv, hlt]

theorem checkBranch_none {mode : KeyMode} {bit more : Nat} (hm : endsKey mode (bit + 1 + more) = true) :
    checkBranch mode bit false = .ok () := by
  have hlt : ¬bit ≥ maxBits mode := by have := endsKey_le hm; omega
  simp [checkBranch, hlt]

theorem under_under (p q : List Bool) (es : Listing) : under p (under q es) = under (p ++ q) es := by
  simp [under, List.append_assoc]

/-- **The build is whole and exact.** Entries in key order, one at least, have a trie, and it holds them alone. -/
theorem build_is (es : Listing) (hne : es ≠ []) (ho : InOrder es) : ∃ n, build es = some n ∧ n.Is es := by
  match es, hne with
  | [e], _ =>
    refine ⟨.leaf e.1 e.2, by rw [build], trivial, fun _ => rfl, fun mode start h => ?_⟩
    simp only [Node.checkMode, h e List.mem_cons_self, ite_true]
  | e :: e' :: rest, _ =>
    rw [build]
    generalize hs : shared e.1 (e' :: rest) = s
    have hall : ∀ x ∈ e :: e' :: rest, s <+: x.1 := by
      obtain ⟨h1, h2⟩ := shared_prefix (e' :: rest) e.1
      rw [hs] at h1 h2
      intro x hx
      rcases List.mem_cons.mp hx with rfl | hx
      · exact h1
      · exact h2 x hx
    have hmax (b : Bool) (h : ∀ x ∈ e :: e' :: rest, s ++ [b] <+: x.1) : False := by
      have := prefix_shared (e' :: rest) e.1 (s ++ [b]) (h e List.mem_cons_self)
        fun x hx => h x (List.mem_cons_of_mem _ hx)
      rw [hs] at this
      have := this.length_le
      simp only [List.length_append, List.length_cons, List.length_nil] at this
      omega
    have hsize (b : Bool) : pathSize (onward s b (e :: e' :: rest)) < pathSize (e :: e' :: rest) := by
      have := pathSize_onward s b (e :: e' :: rest)
      simp only [List.length_cons] at this; omega
    have hp := parts s _ hall ho
    have hlen : 2 ≤ (e :: e' :: rest).length := by simp
    generalize e :: e' :: rest = es at *
    have hin (b : Bool) : InOrder (onward s b es) := by
      have h2 := hp ▸ ho
      have h3 := (List.pairwise_append.mp h2).2.1
      have h4 : InOrder (under (s ++ [b]) (onward s b es)) := by
        cases b
        · exact (List.pairwise_append.mp h3).1
        · exact (List.pairwise_append.mp h3).2.1
      rw [InOrder, under, List.pairwise_map] at h4
      exact h4.imp fun h => by rwa [pathLt_append] at h
    have hmem (b : Bool) : ∀ x ∈ onward s b es, (s ++ [b] ++ x.1, x.2) ∈ es := by
      intro x hx
      rw [hp]
      cases b
      · exact List.mem_append_right _ (List.mem_append_left _ (List.mem_map.mpr ⟨x, hx, rfl⟩))
      · exact List.mem_append_right _ (List.mem_append_right _ (List.mem_map.mpr ⟨x, hx, rfl⟩))
    have hkeys (b : Bool) (mode : KeyMode) (start : Nat) (h : ∀ x ∈ es, endsKey mode (start + x.1.length) = true) :
        ∀ x ∈ onward s b es, endsKey mode (start + s.length + 1 + x.1.length) = true := by
      intro x hx
      have := h _ (hmem b x hx)
      simp only [List.length_append, List.length_cons, List.length_nil] at this
      rwa [show start + s.length + 1 + x.1.length = start + (s.length + (0 + 1) + x.1.length) by omega]
    have hvalue (v : Digest) (hv : endingAt s es = some v) : (s, v) ∈ es := by rw [hp, hv]; simp
    have child (b : Bool) (hc : onward s b es ≠ []) :
        ∃ n x, build (onward s b es) = some n ∧ n.Is (onward s b es) ∧ x ∈ onward s b es := by
      obtain ⟨n, h1, h2⟩ := build_is (onward s b es) hc (hin b)
      obtain ⟨x, hx⟩ := List.exists_mem_of_ne_nil _ hc
      exact ⟨n, x, h1, h2, hx⟩
    by_cases hl : onward s false es = [] <;> by_cases hr : onward s true es = []
    · rw [hl, hr] at hp
      have h1 := congrArg List.length hp
      have h2 : ((endingAt s es).toList.map (s, ·)).length ≤ 1 := by cases endingAt s es <;> simp
      simp only [List.length_append, under, List.map_nil, List.length_nil] at h1
      omega
    · obtain ⟨r, x, hbr, ir, hx⟩ := child true hr
      cases hv : endingAt s es with
      | none =>
        refine (hmax true fun y hy => ?_).elim
        rw [hp, hv, hl] at hy
        simp only [Option.toList_none, List.map_nil, List.nil_append, under, List.mem_map] at hy
        obtain ⟨z, _, rfl⟩ := hy
        exact List.prefix_append ..
      | some v =>
        refine ⟨.one s v true r, by rw [hbr, hl, build]; rfl, ir.whole, fun path => ?_, fun mode start h => ?_⟩
        · conv => rhs; rw [hp, hv, hl]
          simp [Node.entries, ir.entries, under, Function.comp_def]
        · have h1 := hkeys true mode start h
          simp only [Node.checkMode, checkBranch_value (h _ (hvalue v hv)) (h1 x hx)]
          exact ir.admits mode _ h1
    · obtain ⟨l, x, hbl, il, hx⟩ := child false hl
      cases hv : endingAt s es with
      | none =>
        refine (hmax false fun y hy => ?_).elim
        rw [hp, hv, hr] at hy
        simp only [Option.toList_none, List.map_nil, List.nil_append, under, List.mem_map, List.append_nil] at hy
        obtain ⟨z, _, rfl⟩ := hy
        exact List.prefix_append ..
      | some v =>
        refine ⟨.one s v false l, by rw [hbl, hr, build]; rfl, il.whole, fun path => ?_, fun mode start h => ?_⟩
        · conv => rhs; rw [hp, hv, hr]
          simp [Node.entries, il.entries, under, Function.comp_def]
        · have h1 := hkeys false mode start h
          simp only [Node.checkMode, checkBranch_value (h _ (hvalue v hv)) (h1 x hx)]
          exact il.admits mode _ h1
    · obtain ⟨l, x, hbl, il, hx⟩ := child false hl
      obtain ⟨r, y, hbr, ir, hy⟩ := child true hr
      refine ⟨.two s (endingAt s es) l r, by rw [hbl, hbr]; cases endingAt s es <;> rfl, ⟨il.whole, ir.whole⟩,
        fun path => ?_, fun mode start h => ?_⟩
      · conv => rhs; rw [hp]
        cases hv : endingAt s es <;> simp [Node.entries, il.entries, ir.entries, under, Function.comp_def]
      · have h1 := hkeys false mode start h
        have h2 := hkeys true mode start h
        have hb : checkBranch mode (start + s.length) (endingAt s es).isSome = .ok () := by
          cases hv : endingAt s es with
          | none => exact checkBranch_none (h1 x hx)
          | some v => exact checkBranch_value (h _ (hvalue v hv)) (h1 x hx)
        simp only [Node.checkMode, hb]
        show (l.checkMode mode _ >>= fun _ => r.checkMode mode _) = _
        rw [il.admits mode _ h1]
        exact ir.admits mode _ h2
termination_by pathSize es
decreasing_by exact hsize b

/-- **The build meets the soundness theorems' hypothesis.** The trie built from keys of the mode in order, as paths, and
their values' bytes holds exactly them. -/
theorem build_holds {mode : KeyMode} (hm : maxBits mode < 2 ^ 64) (data : List (List Bool × List UInt8))
    (hk : ∀ e ∈ data, endsKey mode e.1.length = true) (ho : data.Pairwise fun a b => pathLt a.1 b.1 = true) :
    Holds mode (build (data.map fun (k, b) => (k, valueHash b))) data := by
  by_cases h0 : data = []
  · subst h0
    rw [List.map_nil, build]
    exact ⟨trivial, trivial, hm, rfl⟩
  · obtain ⟨n, hb, hn⟩ := build_is (data.map fun (k, b) => (k, valueHash b)) (by simpa using h0)
      (by rw [InOrder, List.pairwise_map]; exact ho)
    rw [hb]
    refine ⟨hn.whole, hn.admits mode 0 fun e he => ?_, hm, ?_⟩
    · obtain ⟨x, hx, rfl⟩ := List.mem_map.mp he
      rw [Nat.zero_add]; exact hk x hx
    · show n.entries [] = _
      rw [hn.entries]; simp [under]

theorem length_bits : (b : List UInt8) → (bits b).length = 8 * b.length
  | [] => rfl
  | x :: b => by
    have : bits (x :: b) = ([7, 6, 5, 4, 3, 2, 1, 0].map fun i => x.toNat.testBit i) ++ bits b := rfl
    rw [this, List.length_append, length_bits b, List.length_map, List.length_cons]
    simp; omega

/-- Whether a mode takes a key (section 1). -/
def Takes (mode : KeyMode) (key : List UInt8) : Prop := keyPath mode key = .ok (bits key)

/-- `build_holds` over keys and values: any values a trie can hold, at distinct keys of the mode, in bytewise order. -/
theorem build_values {mode : KeyMode} (hm : maxBits mode < 2 ^ 64) (data : List (List UInt8 × Value))
    (hk : ∀ e ∈ data, Takes mode e.1) (hv : ∀ e ∈ data, Committable e.2)
    (ho : data.Pairwise fun a b => Value.lexLt a.1 b.1 = true) :
    HoldsValues mode (build (data.map fun (k, v) => (bits k, valueHash (commit v)))) data := by
  refine ⟨?_, hv⟩
  have := build_holds hm (data.map fun (k, v) => (bits k, commit v)) (fun e he => ?_)
    (by rw [List.pairwise_map]; exact ho.imp fun h => by rwa [pathLt_bits])
  · rwa [List.map_map] at this
  · obtain ⟨x, hx, rfl⟩ := List.mem_map.mp he
    have := hk x hx
    unfold Takes keyPath at this
    rw [length_bits]
    cases mode <;> dsimp only at this <;> split at this <;> simp_all [endsKey] <;> omega

end Jlvm.Crypto.Trie
