import Jlvm.Crypto.Collision
import Jlvm.Crypto.Trie

/-
What the trie's hashes are of (docs/specs/trie.md section 3), and that no two nodes hash the same input: the canonical
CBOR of a node's record determines the node's segment, value and children.
-/

namespace Jlvm.Crypto.Trie

open Value (beBytes head encodeText)

/-! ### Heads -/

theorem beBytes_inj : (k : Nat) → {a b : Nat} → a < 256 ^ k → b < 256 ^ k → beBytes k a = beBytes k b → a = b
  | 0, a, b, ha, hb, _ => by simp at ha hb; omega
  | k + 1, a, b, ha, hb, h => by
    rw [Nat.pow_succ] at ha hb
    simp only [beBytes] at h
    obtain ⟨h1, h2⟩ := List.append_inj' h rfl
    have h1 := beBytes_inj k (by omega) (by omega) h1
    have h2 := congrArg UInt8.toNat (List.cons.inj h2).1
    simp only [UInt8.toNat_ofNat'] at h2
    omega

/-- A head's low five bits, and the bytes of argument that follow them. -/
def headInfo (arg : Nat) : Nat × Nat :=
  if arg < 24 then (arg, 0) else if arg < 2 ^ 8 then (24, 1) else if arg < 2 ^ 16 then (25, 2)
  else if arg < 2 ^ 32 then (26, 4) else (27, 8)

theorem head_eq (major arg : Nat) :
    head major arg = UInt8.ofNat (major * 32 + (headInfo arg).1) :: beBytes (headInfo arg).2 arg := by
  unfold head headInfo
  repeat' split
  all_goals rfl

/-- A head gives its argument, whatever follows it. -/
theorem head_inj {major a b : Nat} {x y : List UInt8} (ha : a < 2 ^ 64) (hb : b < 2 ^ 64)
    (h : head major a ++ x = head major b ++ y) : a = b ∧ x = y := by
  rw [head_eq, head_eq, List.cons_append, List.cons_append, List.cons.injEq] at h
  obtain ⟨h1, h2⟩ := h
  have h1 := congrArg UInt8.toNat h1
  simp only [UInt8.toNat_ofNat'] at h1
  have key : a = b ∨ ((headInfo a).2 = (headInfo b).2 ∧ a < 256 ^ (headInfo a).2 ∧ b < 256 ^ (headInfo b).2) := by
    revert h1
    unfold headInfo
    repeat' split
    all_goals first
      | omega
      | exact fun _ => .inr ⟨rfl, by simp only; omega, by simp only; omega⟩
  rcases key with rfl | ⟨hw, h3, h4⟩
  · exact ⟨rfl, List.append_cancel_left h2⟩
  · rw [hw] at h2 h3
    obtain ⟨h2, hx⟩ := List.append_inj h2 (by rw [length_beBytes, length_beBytes])
    exact ⟨beBytes_inj _ h3 h4 h2, hx⟩

/-! ### Segments -/

theorem pack_cons (b : Bool) (bs : List Bool) :
    pack (b :: bs) = UInt8.ofNat ((List.range 8).foldl (fun n i => 2 * n + ((b :: bs)[i]?.getD false).toNat) 0) ::
      pack (bs.drop 7) := by rw [pack]

theorem length_pack (s : List Bool) : (pack s).length = (s.length + 7) / 8 := by
  match s with
  | [] => simp [pack]
  | b :: bs => rw [pack_cons, List.length_cons, length_pack (bs.drop 7), List.length_drop, List.length_cons]; omega
termination_by s.length
decreasing_by simp only [List.length_drop, List.length_cons]; omega

theorem byte_inj (f g : Nat → Bool)
    (h : UInt8.ofNat ((List.range 8).foldl (fun n i => 2 * n + (f i).toNat) 0) =
      UInt8.ofNat ((List.range 8).foldl (fun n i => 2 * n + (g i).toNat) 0)) : ∀ i < 8, f i = g i := by
  have h := congrArg UInt8.toNat h
  have le (b : Bool) : b.toNat ≤ 1 := Bool.toNat_le b
  simp only [UInt8.toNat_ofNat', show List.range 8 = [0, 1, 2, 3, 4, 5, 6, 7] from rfl, List.foldl_cons,
    List.foldl_nil] at h
  have f0 := le (f 0); have f1 := le (f 1); have f2 := le (f 2); have f3 := le (f 3)
  have f4 := le (f 4); have f5 := le (f 5); have f6 := le (f 6); have f7 := le (f 7)
  have g0 := le (g 0); have g1 := le (g 1); have g2 := le (g 2); have g3 := le (g 3)
  have g4 := le (g 4); have g5 := le (g 5); have g6 := le (g 6); have g7 := le (g 7)
  have inj {a b : Bool} (h : a.toNat = b.toNat) : a = b := by cases a <;> cases b <;> simp_all
  intro i hi
  match i, hi with
  | 0, _ | 1, _ | 2, _ | 3, _ | 4, _ | 5, _ | 6, _ | 7, _ => exact inj (by omega)

/-- A segment's bytes and its length determine it. -/
theorem pack_inj (s t : List Bool) (hl : s.length = t.length) (h : pack s = pack t) : s = t := by
  match s, t, hl with
  | [], [], _ => rfl
  | a :: as, b :: bs, hl =>
    simp only [List.length_cons, Nat.add_right_cancel_iff] at hl
    rw [pack_cons, pack_cons, List.cons.injEq] at h
    have h8 := byte_inj (fun i => (a :: as)[i]?.getD false) (fun i => (b :: bs)[i]?.getD false) h.1
    have hr := pack_inj (as.drop 7) (bs.drop 7) (by simp [hl]) h.2
    refine List.ext_getElem? fun i => ?_
    by_cases hi : i < 8
    · have := h8 i hi
      by_cases hb : i < (a :: as).length
      · have hb' : i < (b :: bs).length := by simpa [← hl] using hb
        rw [List.getElem?_eq_getElem hb, List.getElem?_eq_getElem hb'] at this ⊢
        exact congrArg some this
      · rw [List.getElem?_eq_none (by omega), List.getElem?_eq_none (by simp at hb ⊢; omega)]
    · have := congrArg (·[i - 8]?) hr
      simp only [List.getElem?_drop] at this
      rw [show i = (7 + (i - 8)) + 1 by omega, List.getElem?_cons_succ, List.getElem?_cons_succ]
      exact this
termination_by s.length
decreasing_by simp only [List.length_drop, List.length_cons]; omega

/-- A segment's record. -/
def segmentBytes (s : List Bool) : List UInt8 :=
  head 5 2 ++ (encodeText "b" ++ (head 2 (pack s).length ++ (pack s ++ (encodeText "n" ++ Cbor.encodeInt s.length))))

theorem insert_b_n (x y : Value) (hx : x.isNull = false) (hy : y.isNull = false) :
    Value.mapOf [("n", x), ("b", y)] = .map [("b", y), ("n", x)] := by
  have h1 : Value.lexLt (Value.keyBytes "b") (Value.keyBytes "n") = true := by decide +kernel
  simp [Value.mapOf, Value.insertEntry, hx, hy, h1]

theorem encode_segment (s : List Bool) : Cbor.encode (segmentValue s) = segmentBytes s := by
  rw [segmentValue, insert_b_n _ _ rfl rfl]
  simp [segmentBytes, Cbor.encode, Cbor.encodeEntries, Value.int, Cbor.encodeNum]

/-- A segment's record gives the segment, whatever follows it. The bound is far above any mode's longest key; past
2^64 bits a head would no longer hold the count. -/
theorem segmentBytes_inj {s t : List Bool} {x y : List UInt8} (hs : s.length < 2 ^ 64) (ht : t.length < 2 ^ 64)
    (h : segmentBytes s ++ x = segmentBytes t ++ y) : s = t ∧ x = y := by
  have int (n : Nat) (hn : n < 2 ^ 64) : Cbor.encodeInt n = head 0 n := by
    show Cbor.encodeInt (.ofNat n) = _
    rw [Cbor.encodeInt, ite_eq_left hn]
  simp only [segmentBytes, List.append_assoc, int _ hs, int _ ht] at h
  have h := List.append_cancel_left (List.append_cancel_left h)
  obtain ⟨hl, h⟩ := head_inj (by rw [length_pack]; omega) (by rw [length_pack]; omega) h
  obtain ⟨hp, h⟩ := List.append_inj h hl
  obtain ⟨hn, h⟩ := head_inj hs ht (List.append_cancel_left h)
  exact ⟨pack_inj s t hn hp, h⟩

/-! ### Node records -/

/-- A digest under its key, when it is there. -/
def digestField (key : String) : Option Digest → List UInt8
  | none => []
  | some d => encodeText key ++ (head 2 32 ++ d.val)

/-- What `leafHash` hashes. -/
def leafInput (s : List Bool) (v : Digest) : List UInt8 :=
  leafTag.val ++ (leafTag.val ++ (head 5 2 ++ (encodeText "s" ++ (segmentBytes s ++ digestField "v" (some v)))))

def fieldCount (d : Option Digest) : Nat := if d.isSome then 1 else 0

/-- What `branchHash` hashes: the fields in their keys' order. -/
def branchInput (s : List Bool) (v l r : Option Digest) : List UInt8 :=
  branchTag.val ++ (branchTag.val ++ (head 5 (1 + fieldCount v + fieldCount l + fieldCount r) ++
    (digestField "l" l ++ (digestField "r" r ++ (encodeText "s" ++ (segmentBytes s ++ digestField "v" v))))))

theorem lt_l_s : Value.lexLt (Value.keyBytes "l") (Value.keyBytes "s") = true := by decide +kernel
theorem lt_r_s : Value.lexLt (Value.keyBytes "r") (Value.keyBytes "s") = true := by decide +kernel
theorem lt_s_v : Value.lexLt (Value.keyBytes "v") (Value.keyBytes "s") = false := by decide +kernel
theorem lt_r_l : Value.lexLt (Value.keyBytes "r") (Value.keyBytes "l") = false := by decide +kernel

theorem leafHash_eq (s : List Bool) (v : Digest) : leafHash s v = Algorithm.sha256.hash (leafInput s v) := by
  have hn : (segmentValue s).isNull = false := rfl
  have hv (d : Digest) : (Value.bytes d.val).isNull = false := rfl
  refine congrArg (fun m => Algorithm.sha256.hash (leafTag.val ++ (leafTag.val ++ m))) ?_
  simp [Value.mapOf, Value.insertEntry, hn, hv, lt_s_v, Cbor.encode, Cbor.encodeEntries, encode_segment, digestField,
    v.property]

theorem branchHash_eq (s : List Bool) (v l r : Option Digest) :
    branchHash s v l r = Algorithm.sha256.hash (branchInput s v l r) := by
  have hn : (segmentValue s).isNull = false := rfl
  have hv (d : Digest) : (Value.bytes d.val).isNull = false := rfl
  have hd (d : Digest) : d.val.length = 32 := d.property
  refine congrArg (fun m => Algorithm.sha256.hash (branchTag.val ++ (branchTag.val ++ m))) ?_
  cases v <;> cases l <;> cases r <;>
    simp [Value.mapOf, Value.insertEntry, hn, hv, hd, lt_s_v, lt_l_s, lt_r_s, lt_r_l, Cbor.encode,
      Cbor.encodeEntries, encode_segment, digestField, fieldCount]

theorem leafInput_inj {s t : List Bool} {v w : Digest} (hs : s.length < 2 ^ 64) (ht : t.length < 2 ^ 64)
    (h : leafInput s v = leafInput t w) : s = t ∧ v = w := by
  unfold leafInput at h
  have h := List.append_cancel_left (List.append_cancel_left (List.append_cancel_left (List.append_cancel_left h)))
  obtain ⟨h1, h⟩ := segmentBytes_inj hs ht h
  exact ⟨h1, Subtype.ext (List.append_cancel_left (List.append_cancel_left h))⟩

theorem text_l : encodeText "l" = [0x61, 0x6c] := by decide +kernel
theorem text_r : encodeText "r" = [0x61, 0x72] := by decide +kernel
theorem text_s : encodeText "s" = [0x61, 0x73] := by decide +kernel

/-- A field that is there is told from what follows it when it is not, by the key's letter. -/
theorem digestField_inj {key : String} {k : UInt8} (hk : encodeText key = [0x61, k]) {d e : Option Digest}
    {x y : List UInt8} (hx : ∃ c x', x = 0x61 :: c :: x' ∧ c ≠ k) (hy : ∃ c y', y = 0x61 :: c :: y' ∧ c ≠ k)
    (h : digestField key d ++ x = digestField key e ++ y) : d = e ∧ x = y := by
  obtain ⟨c, x, rfl, hc⟩ := hx
  obtain ⟨c', y, rfl, hc'⟩ := hy
  cases d <;> cases e
  · exact ⟨rfl, h⟩
  · simp [digestField, hk] at h; exact absurd h.1 hc
  · simp [digestField, hk] at h; exact absurd h.1.symm hc'
  · next d e =>
    simp only [digestField, List.append_assoc] at h
    obtain ⟨h1, h2⟩ := List.append_inj (List.append_cancel_left (List.append_cancel_left h))
      (d.property.trans e.property.symm)
    exact ⟨congrArg some (Subtype.ext h1), h2⟩

theorem branchInput_inj {s t : List Bool} {v l r v' l' r' : Option Digest} (hs : s.length < 2 ^ 64)
    (ht : t.length < 2 ^ 64) (h : branchInput s v l r = branchInput t v' l' r') :
    s = t ∧ v = v' ∧ l = l' ∧ r = r' := by
  unfold branchInput at h
  have h := List.append_cancel_left (List.append_cancel_left h)
  have small (a b c : Option Digest) : 1 + fieldCount a + fieldCount b + fieldCount c < 2 ^ 64 := by
    unfold fieldCount; repeat' split
    all_goals omega
  obtain ⟨_, h⟩ := head_inj (small ..) (small ..) h
  have afterL (r : Option Digest) (x : List UInt8) :
      ∃ c x', digestField "r" r ++ (encodeText "s" ++ x) = 0x61 :: c :: x' ∧ c ≠ 0x6c := by
    cases r with
    | none => exact ⟨0x73, x, by simp [digestField, text_s], by decide⟩
    | some d => exact ⟨0x72, _, by simp only [digestField, text_r, List.append_assoc, List.cons_append]; rfl, by decide⟩
  have afterR (x : List UInt8) : ∃ c x', encodeText "s" ++ x = 0x61 :: c :: x' ∧ c ≠ 0x72 :=
    ⟨0x73, x, by rw [text_s]; rfl, by decide⟩
  obtain ⟨hl, h⟩ := digestField_inj text_l (afterL ..) (afterL ..) h
  obtain ⟨hr, h⟩ := digestField_inj text_r (afterR _) (afterR _) h
  obtain ⟨hst, h⟩ := segmentBytes_inj hs ht (List.append_cancel_left h)
  refine ⟨hst, ?_, hl, hr⟩
  cases v <;> cases v' <;> simp only [digestField] at h
  · rfl
  · have := congrArg List.length h; simp [Value.head] at this
  · have := congrArg List.length h; simp [Value.head] at this
  · exact congrArg some (Subtype.ext (List.append_cancel_left (List.append_cancel_left h)))

theorem tags_ne : leafTag ≠ branchTag := by decide +kernel

/-- No leaf and branch hash the same input. -/
theorem leafInput_ne_branchInput (s t : List Bool) (v : Digest) (v' l r : Option Digest) :
    leafInput s v ≠ branchInput t v' l r := fun h =>
  tags_ne (Subtype.ext (List.append_inj h (leafTag.property.trans branchTag.property.symm)).1)

end Jlvm.Crypto.Trie
