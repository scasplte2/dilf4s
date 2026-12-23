import Jlvm.CborTheorems
import Jlvm.Crypto.ConsistencyTheorems
import Jlvm.Crypto.TrieListingTheorems

/-
The Merkle and trie theorems over values: a value's commitment (docs/specs/merkle.md section 2) is of that value alone, so
what is proved of the committed bytes is proved of the values.
-/

namespace Jlvm.Crypto

/-- A value the data model allows, at most 256 deep (docs/specs/canonical-encoding.md sections 1 and 2). -/
structure Canonical (v : Value) : Prop where
  wf : WF v
  depth : v.depth ≤ Cbor.maxDepth

/-- A canonical value whose commitment is within the ceiling, its tag byte counted, past which none is hashed (section 2):
one a tree can hold. -/
structure Committable (v : Value) : Prop extends Canonical v where
  length : (commit v).length ≤ maxEncodedBytes

theorem commit_other {v : Value} (h : ¬∃ b, v = .bytes b) : commit v = 0x01 :: Cbor.encode v := by
  cases v <;> first | rfl | exact absurd ⟨_, rfl⟩ h

theorem weight_le_commit (v : Value) : v.weight ≤ (commit v).length := by
  by_cases h : ∃ b, v = .bytes b
  · obtain ⟨b, rfl⟩ := h
    simp only [Value.weight, Value.rawWeight, commit, List.length_cons]
    omega
  · rw [commit_other h, List.length_cons]
    have := Cbor.rawWeight_le_encodedLength v
    rw [Cbor.encodedLength_eq] at this
    unfold Value.weight
    omega

/-- **The values a tree can hold are exactly those `commitWithin` commits at the ceiling.** -/
theorem committable_iff {v : Weighed} (h : Canonical v.value) :
    Committable v.value ↔ commitWithin v maxEncodedBytes = .ok (commit v.value) := by
  have hw := weight_le_commit v.value
  have hl : min (maxEncodedBytes : Int).toNat maxEncodedBytes = maxEncodedBytes := by simp
  rw [← v.exact] at hw
  unfold commitWithin within
  simp only [hl]
  constructor
  · intro c
    have := c.length
    rw [ite_eq_right (by omega), ite_eq_right (by omega)]
  · intro e
    refine ⟨h, ?_⟩
    by_cases a : v.weight > maxEncodedBytes
    · rw [ite_eq_left a] at e; cases e
    · rw [ite_eq_right a] at e
      by_cases b : (commit v.value).length > maxEncodedBytes
      · rw [ite_eq_left b] at e; cases e
      · omega

/-- **A commitment is of one value.** The second need not be within the ceiling: it is, as its commitment is the first's. -/
theorem commit_injective {v w : Value} (hv : Committable v) (hw : Canonical w) (h : commit v = commit w) : v = w := by
  by_cases bv : ∃ b, v = .bytes b
  · obtain ⟨b, rfl⟩ := bv
    by_cases bw : ∃ c, w = .bytes c
    · obtain ⟨c, rfl⟩ := bw
      simpa [commit] using h
    · exact absurd h (commit_bytes_ne b w fun c e => bw ⟨c, e⟩)
  · by_cases bw : ∃ c, w = .bytes c
    · obtain ⟨c, rfl⟩ := bw
      exact absurd h.symm (commit_bytes_ne c v fun b e => bv ⟨b, e⟩)
    · have hl := hv.length
      rw [commit_other bv, List.length_cons] at hl
      rw [commit_other bv, commit_other bw, List.cons.injEq] at h
      refine Cbor.encode_injective hv.wf hw.wf hv.depth hw.depth ?_ h.2
      unfold maxEncodedBytes at hl; unfold Cbor.maxEncodedBytes; omega

theorem map_commit_injective : (vs ws : List Value) → (∀ v ∈ vs, Committable v) → (∀ w ∈ ws, Canonical w) →
    vs.map commit = ws.map commit → vs = ws
  | [], [], _, _, _ => rfl
  | [], _ :: _, _, _, h => by simp at h
  | _ :: _, [], _, _, h => by simp at h
  | v :: vs, w :: ws, hv, hw, h => by
    simp only [List.map_cons, List.cons.injEq] at h
    rw [commit_injective (hv v List.mem_cons_self) (hw w List.mem_cons_self) h.1,
      map_commit_injective vs ws (fun v h => hv v (List.mem_cons_of_mem _ h))
        (fun w h => hw w (List.mem_cons_of_mem _ h)) h.2]

/-! ### Merkle trees of values -/

namespace Merkle

/-- The leaves of a tree of values. -/
abbrev leavesOf (vs : List Value) : List (List UInt8) := vs.map commit

/-- `inclusionHolds_sound` over values: the claimed value is the tree's at the proof's index, or there is a collision. -/
theorem inclusionHolds_values (vs : List Value) (hv : ∀ v ∈ vs, Committable v) (leaf : Weighed)
    (hl : Canonical leaf.value) (w : Weighed)
    (h : inclusionHolds (rootOf .tagged (leavesOf vs)) vs.length (.value leaf) w = .ok true) :
    ∃ proof, decodeInclusion w = .ok proof ∧ (vs[proof.index]? = some leaf.value ∨
      Collides Algorithm.sha256.hash (dataInputs .tagged (leavesOf vs)) (proof.inputs .tagged (commit leaf.value))) := by
  obtain ⟨proof, hd, h⟩ := inclusionHolds_sound (leavesOf vs) (.value leaf) w (by rw [List.length_map]; exact h)
  refine ⟨proof, hd, h.imp_left fun h => ?_⟩
  rw [List.getElem?_map, Option.map_eq_some_iff] at h
  obtain ⟨v, hi, he⟩ := h
  rw [hi, commit_injective (hv v (List.mem_of_getElem? hi)) hl he]

/-- `consistencyHolds_sound` over values: the old tree's values are the first of the new tree's, or there is a
collision. -/
theorem consistencyHolds_values (old new : List Value) (ho : ∀ v ∈ old, Committable v) (hn : ∀ v ∈ new, Committable v)
    (w : Weighed) (h : consistencyHolds .tagged (rootOf .tagged (leavesOf old)) old.length
      (rootOf .tagged (leavesOf new)) new.length w = .ok true) :
    ∃ proof, decodeConsistency w = .ok proof ∧ (old = new.take old.length ∨
      Collides Algorithm.sha256.hash (dataInputs .tagged (leavesOf new))
        (proof.inputs .tagged (rootOf .tagged (leavesOf old))) ∨
      Collides Algorithm.sha256.hash (dataInputs .tagged (leavesOf old))
        (dataInputs .tagged (leavesOf (new.take old.length)))) := by
  obtain ⟨proof, hd, h⟩ := consistencyHolds_sound .tagged (leavesOf old) (leavesOf new) w
    (by rw [List.length_map, List.length_map]; exact h)
  rw [List.length_map, ← List.map_take] at h
  exact ⟨proof, hd, h.imp_left fun h => map_commit_injective _ _ ho
    (fun v h => (hn v (List.mem_of_mem_take h)).toCanonical) h⟩

end Merkle

/-! ### Tries of values -/

namespace Trie

/-- `t` is a whole trie of a mode that holds exactly these keys and values. -/
structure HoldsValues (mode : KeyMode) (t : Proof) (data : List (List UInt8 × Value)) : Prop where
  holds : Holds mode t (data.map fun (k, v) => (bits k, commit v))
  committable : ∀ e ∈ data, Committable e.2

/-- The keys are in bytewise order, and so no key has two values. -/
theorem HoldsValues.sorted {mode : KeyMode} {t : Proof} {data : List (List UInt8 × Value)}
    (d : HoldsValues mode t data) : data.Pairwise fun a b => Value.lexLt a.1 b.1 = true := by
  have h := d.holds.sorted
  rw [List.pairwise_map] at h
  exact h.imp fun h => by rwa [← pathLt_bits]

/-- What the trie over these keys and values hashes. -/
def valueInputs (t : Proof) (data : List (List UInt8 × Value)) : List (List UInt8) :=
  dataInputs t (data.map fun (k, v) => (bits k, commit v))

/-- What a claim about a key says of a trie's keys and values: its value, or that it has none. -/
def ValueClaim (data : List (List UInt8 × Value)) (key : List UInt8) : Option Weighed → Prop
  | some v => (key, v.value) ∈ data
  | none => ∀ v, (key, v) ∉ data

/-- `keyHolds_sound` over keys and values. -/
theorem keyHolds_values {mode : KeyMode} {t : Proof} {data : List (List UInt8 × Value)} (d : HoldsValues mode t data)
    (key : List UInt8) (claim : Option Weighed) (hc : ∀ v ∈ claim, Canonical v.value) (w : Weighed)
    (h : keyHolds mode (rootOf t) (bits key) claim w = .ok true) :
    ∃ p, decodeProof w = .ok p ∧ (ValueClaim data key claim ∨
      Collides Algorithm.sha256.hash (valueInputs t data) (checkInputs p claim.toList)) := by
  obtain ⟨p, hd, h⟩ := keyHolds_sound d.holds (bits key) claim w h
  refine ⟨p, hd, h.imp_left fun h => ?_⟩
  cases claim with
  | none => exact fun v hv => h (commit v) (List.mem_map.mpr ⟨_, hv, rfl⟩)
  | some c =>
    obtain ⟨⟨k, v⟩, hm, he⟩ := List.mem_map.mp h
    simp only [Prod.mk.injEq] at he
    show (key, c.value) ∈ data
    rw [← bits_inj he.1, ← commit_injective (d.committable _ hm) (hc c rfl) he.2]
    exact hm

/-- Keys and values are read back from their paths and commitments. -/
theorem entries_injective : (xs ys : List (List UInt8 × Value)) → (∀ e ∈ xs, Committable e.2) →
    (∀ e ∈ ys, Canonical e.2) → xs.map (fun (k, v) => (bits k, commit v)) = ys.map (fun (k, v) => (bits k, commit v)) →
    xs = ys
  | [], [], _, _, _ => rfl
  | [], _ :: _, _, _, h => by simp at h
  | _ :: _, [], _, _, h => by simp at h
  | (k, v) :: xs, (k', v') :: ys, hx, hy, h => by
    simp only [List.map_cons, List.cons.injEq, Prod.mk.injEq] at h
    have hv : v = v' := commit_injective (hx _ List.mem_cons_self) (hy _ List.mem_cons_self) h.1.2
    rw [bits_inj h.1.1, hv, entries_injective xs ys (fun e h => hx e (List.mem_cons_of_mem _ h))
        (fun e h => hy e (List.mem_cons_of_mem _ h)) h.2]

/-- `listingHolds_sound` over keys and values: the claimed entries are exactly those the query asks for. -/
theorem listingHolds_values {mode : KeyMode} {t : Proof} {data : List (List UInt8 × Value)}
    (d : HoldsValues mode t data) (kind : TrieQuery) {q : Query} (hq : q.Sound) (claim : List (List UInt8 × Weighed))
    (hc : ∀ e ∈ claim, Canonical e.2.value) (w : Weighed)
    (h : listingHolds mode (rootOf t) kind q (claim.map fun (k, v) => (bits k, v)) w = .ok true) :
    ∃ p, decodeProof w = .ok p ∧
      (claim.map (fun (k, v) => (k, v.value)) = data.filter (fun e => q.lists (bits e.1)) ∨
      Collides Algorithm.sha256.hash (valueInputs t data) (checkInputs p (claim.map (·.2)))) := by
  obtain ⟨p, hd, h⟩ := listingHolds_sound d.holds kind hq _ w h
  rw [List.map_map] at h
  refine ⟨p, hd, h.imp (fun h => ?_) fun c => by rwa [List.map_map] at c⟩
  rw [List.filter_map] at h
  refine (entries_injective _ _ (fun e h => d.committable e (List.mem_filter.mp h).1) (fun e h => ?_) ?_).symm
  · obtain ⟨c, hm, rfl⟩ := List.mem_map.mp h
    exact hc c hm
  · rw [List.map_map]; exact h.symm

/-- `prefixHolds_sound` over keys and values. -/
theorem prefixHolds_values {mode : KeyMode} {t : Proof} {data : List (List UInt8 × Value)}
    (d : HoldsValues mode t data) (p : List UInt8) (claim : List (List UInt8 × Weighed))
    (hc : ∀ e ∈ claim, Canonical e.2.value) (w : Weighed)
    (h : prefixHolds mode (rootOf t) p (claim.map fun (k, v) => (bits k, v)) w = .ok true) :
    ∃ proof, decodeProof w = .ok proof ∧
      (claim.map (fun (k, v) => (k, v.value)) = data.filter (fun e => p.isPrefixOf e.1) ∨
      Collides Algorithm.sha256.hash (valueInputs t data) (checkInputs proof (claim.map (·.2)))) := by
  obtain ⟨proof, hd, h⟩ := listingHolds_values d _ (prefixQuery_sound _) claim hc w h
  refine ⟨proof, hd, h.imp_left fun h => h.trans (List.filter_congr fun e _ => ?_)⟩
  rw [Bool.eq_iff_iff]
  simp only [prefixQuery, List.isPrefixOf_iff_prefix, bits_prefix]

/-- `rangeHolds_sound` over keys and values, the keys in bytewise order. -/
theorem rangeHolds_values {mode : KeyMode} {t : Proof} {data : List (List UInt8 × Value)}
    (d : HoldsValues mode t data) (lower : List UInt8) (upper : Option (List UInt8))
    (claim : List (List UInt8 × Weighed)) (hc : ∀ e ∈ claim, Canonical e.2.value) (w : Weighed)
    (h : rangeHolds mode (rootOf t) lower upper (claim.map fun (k, v) => (bits k, v)) w = .ok true) :
    ∃ proof, decodeProof w = .ok proof ∧
      (claim.map (fun (k, v) => (k, v.value)) =
        data.filter (fun e => !Value.lexLt e.1 lower && upper.all (Value.lexLt e.1 ·)) ∨
      Collides Algorithm.sha256.hash (valueInputs t data) (checkInputs proof (claim.map (·.2)))) := by
  obtain ⟨proof, hd, h⟩ := listingHolds_values d _ (rangeQuery_sound _ _) claim hc w h
  refine ⟨proof, hd, h.imp_left fun h => h.trans (List.filter_congr fun e _ => ?_)⟩
  cases upper <;> simp [rangeQuery, pathLt_bits]

end Trie

end Jlvm.Crypto
