import Jlvm.Crypto.Commitment
import Jlvm.Crypto.Ops

/-
Soundness of the Merkle and trie operations (docs/specs/jlvm.md section 6) as the evaluator runs them, their arguments'
reading included: when one answers `true`, the claim its arguments make is true, or there is a collision.
-/

namespace Jlvm.Crypto

open Args

/-! ### Arguments -/

/-- A trusted head: the root and the size of one tree. -/
def headOf (root : Digest) (size : Nat) : Value := .map [("root", .bytes root.val), ("size", .int size)]

theorem digest_bytes {role : Role} {d e : Digest} (h : digest role (.bytes d.val) = .ok e) : e = d := by
  have hd : digestOf d.val = .ok d := by simp [digestOf, d.property]
  simp only [digest, bytes, bind, Except.bind, hd] at h
  cases h; rfl

theorem head_headOf {which : TreeHead} {root r : Digest} {size n : Nat} (h : head which (headOf root size) = .ok (r, n)) :
    r = root ∧ n = size := by
  unfold head headOf at h
  obtain ⟨_, h3, h⟩ := bind_ok h
  cases h3
  obtain ⟨d, hd, h⟩ := bind_ok h
  dsimp only [Value.int] at h
  by_cases hc : ((size : Int) : Rat).den = 1 ∧ 0 ≤ ((size : Int) : Rat).num ∧ ((size : Int) : Rat).num ≤ Merkle.maxTreeIndex
  · rw [ite_eq_left hc] at h
    cases h
    exact ⟨digest_bytes hd, by simp⟩
  · rw [ite_eq_right hc] at h
    cases h

theorem boolean_true {r : Checked Bool} (h : boolean r = .ok (.bool true)) : r = .ok true := by
  cases r with
  | error e => cases h
  | ok b => cases h; rfl

theorem bytes_ok {role : Role} {v : Value} {b : List UInt8} (h : bytes role v = .ok b) : v = .bytes b := by
  unfold bytes at h; split at h
  · cases h; rfl
  · cases h

theorem array_ok {role : Role} {v : Value} {xs : List Value} (h : array role v = .ok xs) : v = .arr xs := by
  unfold array at h; split at h
  · cases h; rfl
  · cases h

/-- A key argument is the bytes whose path it gives. -/
theorem key_ok {mode : KeyMode} {v : Value} {path : List Bool} (h : key mode v = .ok path) :
    ∃ k, v = .bytes k ∧ path = Trie.bits k := by
  unfold key at h
  obtain ⟨k, hk, h⟩ := bind_ok h
  have h := mapError_ok (mapError_ok h)
  refine ⟨k, bytes_ok hk, ?_⟩
  unfold Trie.keyPath at h
  split at h <;> split at h <;> cases h <;> rfl

/-- A claimed entry, as the listing operations take it. -/
def entryOf (e : List UInt8 × Value) : Value := .arr [.bytes e.1, e.2]

theorem mapM_entries {f : Value → Checked (List Bool × Weighed)}
    (hf : ∀ v e, f v = .ok e → ∃ k, v = entryOf (k, e.2.value) ∧ e.1 = Trie.bits k) :
    (vs : List Value) → (es : List (List Bool × Weighed)) → vs.mapM f = .ok es →
    ∃ claim : List (List UInt8 × Weighed), vs = claim.map (fun e => entryOf (e.1, e.2.value)) ∧
      es = claim.map fun (k, v) => (Trie.bits k, v)
  | [], es, h => by cases h; exact ⟨[], rfl, rfl⟩
  | v :: vs, es, h => by
    rw [List.mapM_cons] at h
    obtain ⟨e, he, h⟩ := bind_ok h
    obtain ⟨rest, hr, h⟩ := bind_ok h
    cases h
    obtain ⟨k, hv, hk⟩ := hf v e he
    obtain ⟨claim, h1, h2⟩ := mapM_entries hf vs rest hr
    exact ⟨(k, e.2) :: claim, by rw [hv, h1]; rfl, by rw [h2, List.map_cons]; show e :: _ = (Trie.bits k, e.2) :: _; rw [← hk]⟩

/-- The entries argument is an array of the claimed keys and values, in order. -/
theorem entries_ok {mode : KeyMode} {v : Value} {es : List (List Bool × Weighed)} (h : entries mode v = .ok es) :
    ∃ claim : List (List UInt8 × Weighed), v = .arr (claim.map fun e => entryOf (e.1, e.2.value)) ∧
      es = claim.map fun (k, v) => (Trie.bits k, v) := by
  unfold entries at h
  obtain ⟨xs, hx, h⟩ := bind_ok h
  obtain ⟨claim, h1, h2⟩ := mapM_entries (by
    intro v e he
    split at he
    · next k x =>
      split at he
      · cases he
      · obtain ⟨path, hk, he⟩ := bind_ok he
        cases he
        obtain ⟨b, rfl, hb⟩ := key_ok hk
        exact ⟨b, rfl, hb⟩
    · cases he) xs es h
  exact ⟨claim, by rw [array_ok hx, h1], h2⟩

theorem canonical_entry {claim : List (List UInt8 × Weighed)}
    (h : Canonical (.arr (claim.map fun e => entryOf (e.1, e.2.value)))) : ∀ e ∈ claim, Canonical e.2.value := by
  obtain ⟨hw, hd⟩ := h
  intro e he
  have hm : entryOf (e.1, e.2.value) ∈ claim.map fun e => entryOf (e.1, e.2.value) := List.mem_map.mpr ⟨e, he, rfl⟩
  cases hw with
  | arr _ hw =>
    cases hw _ hm with
    | arr _ h1 =>
      refine ⟨h1 _ (by simp), ?_⟩
      have h2 := depth_mem hm
      have h3 := depth_mem (show e.2.value ∈ [Value.bytes e.1, e.2.value] by simp)
      have h4 : (entryOf (e.1, e.2.value)).depth = 1 + Value.depth.depthList [Value.bytes e.1, e.2.value] := by
        simp only [entryOf, Value.depth]
      simp only [Value.depth] at hd
      omega
where
  depth_mem {v : Value} : {xs : List Value} → v ∈ xs → v.depth ≤ Value.depth.depthList xs
    | x :: xs, h => by
      simp only [Value.depth.depthList]
      rcases List.mem_cons.mp h with rfl | h
      · omega
      · have := depth_mem h; omega

/-! ### Merkle trees -/

theorem profile_ok {v : Weighed} {p : Merkle.Profile} (h : profile (some v) = .ok p) :
    v.value = .text "rfc6962" ∧ p = .rfc6962 := by
  unfold profile at h; dsimp only at h; split at h
  · next hv => cases h; exact ⟨hv, rfl⟩
  · cases h

/-- **`merkle_verify` is sound**, over a tree of values. When it answers `true` for the tree's head, the claimed value is
the tree's at the index the proof names, or there is a collision. -/
theorem merkleVerify_sound (vs : List Value) (hv : ∀ v ∈ vs, Encodable v) (h leaf proof : Weighed)
    (hh : h.value = headOf (Merkle.rootOf .tagged (Merkle.leavesOf vs)) vs.length) (hl : Canonical leaf.value)
    (ht : HashOp.merkleVerify.run [h, leaf, proof] = .ok (.bool true)) :
    ∃ p, Merkle.decodeInclusion proof = .ok p ∧ (vs[p.index]? = some leaf.value ∨
      Collides Algorithm.sha256.hash (Merkle.dataInputs .tagged (Merkle.leavesOf vs))
        (p.inputs .tagged (commit leaf.value))) := by
  obtain ⟨⟨r, n⟩, h1, ht⟩ := bind_ok (boolean_true ht)
  rw [hh] at h1
  obtain ⟨rfl, rfl⟩ := head_headOf h1
  exact Merkle.inclusionHolds_values vs hv leaf hl proof (mapError_ok ht)

/-- The same of the form that names a profile, which can only be RFC 6962's: over a tree of byte strings. -/
theorem merkleVerify_rfc6962_sound (data : List (List UInt8)) (h leaf proof p : Weighed)
    (hh : h.value = headOf (Merkle.rootOf .rfc6962 data) data.length)
    (ht : HashOp.merkleVerify.run [h, leaf, proof, p] = .ok (.bool true)) :
    ∃ b pr, p.value = .text "rfc6962" ∧ leaf.value = .bytes b ∧ Merkle.decodeInclusion proof = .ok pr ∧ (data[pr.index]? = some b ∨
      Collides Algorithm.sha256.hash (Merkle.dataInputs .rfc6962 data) (pr.inputs .rfc6962 b)) := by
  obtain ⟨⟨r, n⟩, h1, ht⟩ := bind_ok (boolean_true ht)
  rw [hh] at h1
  obtain ⟨rfl, rfl⟩ := head_headOf h1
  obtain ⟨prof, hp, ht⟩ := bind_ok ht
  obtain ⟨hname, rfl⟩ := profile_ok hp
  obtain ⟨c, hc, ht⟩ := bind_ok ht
  cases hb : bytes .rfc6962Leaf leaf.value with
  | error e => rw [hb] at hc; cases hc
  | ok b =>
    rw [hb] at hc
    cases hc
    obtain ⟨pr, hd, h⟩ := Merkle.inclusionHolds_sound data (.raw b) proof (mapError_ok ht)
    exact ⟨b, pr, hname, bytes_ok hb, hd, h⟩

/-- **`merkle_consistency_verify` is sound**, over trees of values. When it answers `true` for two trees' heads, the first
tree's values are the first of the second's, or there is a collision. -/
theorem merkleConsistencyVerify_sound (old new : List Value) (hold : ∀ v ∈ old, Encodable v)
    (hnew : ∀ v ∈ new, Encodable v) (o n proof : Weighed)
    (ho : o.value = headOf (Merkle.rootOf .tagged (Merkle.leavesOf old)) old.length)
    (hn : n.value = headOf (Merkle.rootOf .tagged (Merkle.leavesOf new)) new.length)
    (ht : HashOp.merkleConsistencyVerify.run [o, n, proof] = .ok (.bool true)) :
    ∃ p, Merkle.decodeConsistency proof = .ok p ∧ (old = new.take old.length ∨
      Collides Algorithm.sha256.hash (Merkle.dataInputs .tagged (Merkle.leavesOf new))
        (p.inputs .tagged (Merkle.rootOf .tagged (Merkle.leavesOf old))) ∨
      Collides Algorithm.sha256.hash (Merkle.dataInputs .tagged (Merkle.leavesOf old))
        (Merkle.dataInputs .tagged (Merkle.leavesOf (new.take old.length)))) := by
  obtain ⟨⟨r, k⟩, h1, ht⟩ := bind_ok (boolean_true ht)
  rw [ho] at h1
  obtain ⟨rfl, rfl⟩ := head_headOf h1
  obtain ⟨⟨r, k⟩, h2, ht⟩ := bind_ok ht
  rw [hn] at h2
  obtain ⟨rfl, rfl⟩ := head_headOf h2
  exact Merkle.consistencyHolds_values old new hold hnew proof (mapError_ok ht)

/-- The same of the form that names RFC 6962's profile: over trees of byte strings. -/
theorem merkleConsistencyVerify_rfc6962_sound (old new : List (List UInt8)) (o n proof p : Weighed)
    (ho : o.value = headOf (Merkle.rootOf .rfc6962 old) old.length)
    (hn : n.value = headOf (Merkle.rootOf .rfc6962 new) new.length)
    (ht : HashOp.merkleConsistencyVerify.run [o, n, proof, p] = .ok (.bool true)) :
    ∃ pr, p.value = .text "rfc6962" ∧ Merkle.decodeConsistency proof = .ok pr ∧ (old = new.take old.length ∨
      Collides Algorithm.sha256.hash (Merkle.dataInputs .rfc6962 new) (pr.inputs .rfc6962 (Merkle.rootOf .rfc6962 old)) ∨
      Collides Algorithm.sha256.hash (Merkle.dataInputs .rfc6962 old)
        (Merkle.dataInputs .rfc6962 (new.take old.length))) := by
  obtain ⟨⟨r, k⟩, h1, ht⟩ := bind_ok (boolean_true ht)
  rw [ho] at h1
  obtain ⟨rfl, rfl⟩ := head_headOf h1
  obtain ⟨⟨r, k⟩, h2, ht⟩ := bind_ok ht
  rw [hn] at h2
  obtain ⟨rfl, rfl⟩ := head_headOf h2
  obtain ⟨prof, hp, ht⟩ := bind_ok ht
  obtain ⟨hname, rfl⟩ := profile_ok hp
  obtain ⟨pr, hd, h⟩ := Merkle.consistencyHolds_sound .rfc6962 old new proof (mapError_ok ht)
  exact ⟨pr, hname, hd, h⟩

/-! ### Tries -/

open Trie (HoldsValues valueInputs checkInputs)

/-- The value a claim names, null claiming that the key has none. -/
def claimed (v : Weighed) : Option Weighed := if v.value.isNull then none else some v

/-- **`trie_verify` is sound.** When it answers `true` for the root of a trie of these keys and values, the key has the
claimed value, or none when null is claimed; or there is a collision. -/
theorem trieVerify_sound {md : KeyMode} {t : Trie.Proof} {data : List (List UInt8 × Value)} (d : HoldsValues md t data)
    (m root k value proof : Weighed) (hm : mode m.value = .ok md) (hr : root.value = .bytes (Trie.rootOf t).val)
    (hc : Canonical value.value) (ht : HashOp.trieVerify.run [m, root, k, value, proof] = .ok (.bool true)) :
    ∃ kb p, k.value = .bytes kb ∧ Trie.decodeProof proof = .ok p ∧
      ((if value.value = .null then ∀ v, (kb, v) ∉ data else (kb, value.value) ∈ data) ∨
      Collides Algorithm.sha256.hash (valueInputs t data) (checkInputs p (claimed value).toList)) := by
  obtain ⟨_, h1, ht⟩ := bind_ok (boolean_true ht)
  rw [hm] at h1; cases h1
  obtain ⟨r, h2, ht⟩ := bind_ok ht
  rw [hr] at h2
  obtain rfl := digest_bytes h2
  obtain ⟨path, h3, ht⟩ := bind_ok ht
  obtain ⟨kb, hk, rfl⟩ := key_ok h3
  have ht := mapError_ok ht
  obtain ⟨p, hd, h⟩ := Trie.keyHolds_values d kb (claimed value) (by
    unfold claimed; split
    · simp
    · intro v hv; cases hv; exact hc) proof ht
  refine ⟨kb, p, hk, hd, h.imp_left fun h => ?_⟩
  unfold claimed at h
  by_cases hn : value.value = .null
  · rw [ite_eq_left hn]
    rw [hn] at h
    exact h
  · have : value.value.isNull = false := by
      cases hv : value.value <;> first | rfl | exact absurd hv hn
    rw [ite_eq_right hn]
    rw [this] at h
    exact h

/-- **`trie_prefix_verify` is sound.** When it answers `true` for the root of a trie of these keys and values, the claimed
entries are exactly those whose keys start with the prefix, in order, or there is a collision. -/
theorem triePrefixVerify_sound {md : KeyMode} {t : Trie.Proof} {data : List (List UInt8 × Value)}
    (d : HoldsValues md t data) (m root p es proof : Weighed) (hm : mode m.value = .ok md)
    (hr : root.value = .bytes (Trie.rootOf t).val) (hc : Canonical es.value)
    (ht : HashOp.triePrefixVerify.run [m, root, p, es, proof] = .ok (.bool true)) :
    ∃ (pb : List UInt8) (claim : List (List UInt8 × Weighed)) (pr : Trie.Proof), p.value = .bytes pb ∧
      es.value = .arr (claim.map fun e => entryOf (e.1, e.2.value)) ∧ Trie.decodeProof proof = .ok pr ∧
      (es.value = .arr ((data.filter fun e => pb.isPrefixOf e.1).map entryOf) ∨
      Collides Algorithm.sha256.hash (valueInputs t data) (checkInputs pr (claim.map (·.2)))) := by
  obtain ⟨_, h1, ht⟩ := bind_ok (boolean_true ht)
  rw [hm] at h1; cases h1
  obtain ⟨r, h2, ht⟩ := bind_ok ht
  rw [hr] at h2
  obtain rfl := digest_bytes h2
  obtain ⟨pb, h3, ht⟩ := bind_ok ht
  obtain ⟨cl, h4, ht⟩ := bind_ok ht
  obtain ⟨claim, he, rfl⟩ := entries_ok h4
  obtain ⟨pr, hd, h⟩ := Trie.prefixHolds_values d pb claim (canonical_entry (he ▸ hc)) proof (mapError_ok ht)
  refine ⟨pb, claim, pr, bytes_ok h3, he, hd, h.imp_left fun h => ?_⟩
  rw [he, ← h, List.map_map]; rfl

theorem upper_ok {v : Value} {u : Option (List UInt8)} (h : upper v = .ok u) : v = u.elim .null .bytes := by
  unfold upper at h; split at h <;> cases h <;> rfl

/-- **`trie_range_verify` is sound.** When it answers `true` for the root of a trie of these keys and values, the claimed
entries are exactly those whose keys are at or after `from` and before `until` in bytewise order, null being no bound, in
that order; or there is a collision. -/
theorem trieRangeVerify_sound {md : KeyMode} {t : Trie.Proof} {data : List (List UInt8 × Value)}
    (d : HoldsValues md t data) (m root lower until_ es proof : Weighed) (hm : mode m.value = .ok md)
    (hr : root.value = .bytes (Trie.rootOf t).val) (hc : Canonical es.value)
    (ht : HashOp.trieRangeVerify.run [m, root, lower, until_, es, proof] = .ok (.bool true)) :
    ∃ (lo : List UInt8) (up : Option (List UInt8)) (claim : List (List UInt8 × Weighed)) (pr : Trie.Proof),
      lower.value = .bytes lo ∧ until_.value = up.elim .null .bytes ∧
      es.value = .arr (claim.map fun e => entryOf (e.1, e.2.value)) ∧ Trie.decodeProof proof = .ok pr ∧
      (es.value = .arr ((data.filter fun e => !Value.lexLt e.1 lo && up.all (Value.lexLt e.1 ·)).map entryOf) ∨
      Collides Algorithm.sha256.hash (valueInputs t data) (checkInputs pr (claim.map (·.2)))) := by
  obtain ⟨_, h1, ht⟩ := bind_ok (boolean_true ht)
  rw [hm] at h1; cases h1
  obtain ⟨r, h2, ht⟩ := bind_ok ht
  rw [hr] at h2
  obtain rfl := digest_bytes h2
  obtain ⟨lo, h3, ht⟩ := bind_ok ht
  obtain ⟨up, h4, ht⟩ := bind_ok ht
  obtain ⟨cl, h5, ht⟩ := bind_ok ht
  obtain ⟨claim, he, rfl⟩ := entries_ok h5
  obtain ⟨pr, hd, h⟩ := Trie.rangeHolds_values d lo up claim (canonical_entry (he ▸ hc)) proof (mapError_ok ht)
  refine ⟨lo, up, claim, pr, bytes_ok h3, upper_ok h4, he, hd, h.imp_left fun h => ?_⟩
  rw [he, ← h, List.map_map]; rfl

end Jlvm.Crypto
