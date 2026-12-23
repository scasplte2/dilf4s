import Jlvm.Crypto.Results
import Jlvm.Crypto.TrieEncoding

/-
Soundness of the trie proofs (docs/specs/trie.md section 4), of the verifiers the evaluator runs: an answer from an
accepted proof is the one the whole trie gives, present or absent, and a listing leaves nothing out.
-/

namespace Jlvm.Crypto.Trie

/-! ### Whole tries -/

/-- No part of the trie is a stub: what a producer holds, and what a proof is a part of. -/
def Node.Whole : Node → Prop
  | .stub _ => False
  | .leaf _ _ => True
  | .one _ _ _ child => child.Whole
  | .two _ _ left right => left.Whole ∧ right.Whole

/-- The keys below a node whose path is `path`, with their values' hashes. -/
def Node.entries (path : List Bool) : Node → Listing
  | .stub _ => []
  | .leaf s v => [(path ++ s, v)]
  | .one s v bit child => (path ++ s, v) :: child.entries (path ++ s ++ [bit])
  | .two s v left right => (v.map (path ++ s, ·)).toList ++
      (left.entries (path ++ s ++ [false]) ++ right.entries (path ++ s ++ [true]))

def Whole : Proof → Prop
  | none => True
  | some n => n.Whole

/-- What a whole trie holds. -/
def entries : Proof → Listing
  | none => []
  | some n => n.entries []

/-! ### What is hashed -/

/-- What `Node.hash` hashes, the node's own input first. A stub hashes nothing. -/
def Node.inputs : Node → List (List UInt8)
  | .stub _ => []
  | .leaf s v => [leafInput s v]
  | .one s v false c => branchInput s v c.hash none :: c.inputs
  | .one s v true c => branchInput s v none c.hash :: c.inputs
  | .two s v l r => branchInput s v l.hash r.hash :: (l.inputs ++ r.inputs)

/-- What `emptyRoot` hashes. -/
def emptyInput : List UInt8 :=
  let tag := DomainTag.hash .sha256 ⟨"dilf4s/trie/empty/v1", by decide⟩
  tag.val ++ (tag.val ++ [])

/-- What `rootOf` hashes. -/
def inputs : Proof → List (List UInt8)
  | none => [emptyInput]
  | some n => n.inputs

theorem length_emptyInput : emptyInput.length = 64 := by
  unfold emptyInput
  generalize DomainTag.hash .sha256 _ = tag
  simp only [List.length_append, tag.property, List.length_nil]

theorem emptyInput_ne_leaf (s : List Bool) (v : Digest) : emptyInput ≠ leafInput s v := fun h => by
  have := congrArg List.length h
  simp only [length_emptyInput, leafInput, List.length_append, leafTag.property, head_eq, List.length_cons] at this
  omega

theorem emptyInput_ne_branch (s : List Bool) (v l r : Option Digest) : emptyInput ≠ branchInput s v l r := fun h => by
  have := congrArg List.length h
  simp only [length_emptyInput, branchInput, List.length_append, branchTag.property, head_eq, List.length_cons] at this
  omega

/-! ### A mode bounds a trie's segments -/

/-- Every segment's length fits the 64 bits its record gives it. -/
def Node.Bounded : Node → Prop
  | .stub _ => True
  | .leaf s _ => s.length < 2 ^ 64
  | .one s _ _ child => s.length < 2 ^ 64 ∧ child.Bounded
  | .two s _ left right => s.length < 2 ^ 64 ∧ left.Bounded ∧ right.Bounded

theorem checkBranch_ok {mode : KeyMode} {bit : Nat} {v : Bool} (h : checkBranch mode bit v = .ok ()) :
    bit < maxBits mode := by
  unfold checkBranch at h
  split at h
  · cases h
  · split at h
    · cases h
    · omega

theorem checkMode_bounded {mode : KeyMode} (hm : maxBits mode < 2 ^ 64) : (n : Node) → (start : Nat) →
    n.checkMode mode start = .ok () → n.Bounded
  | .stub _, _, _ => trivial
  | .leaf s v, start, h => by
    simp only [Node.checkMode] at h
    split at h
    · next he =>
      simp only [Node.Bounded]
      cases mode <;> simp [endsKey, maxBits] at he hm <;> omega
    · cases h
  | .one s v b c, start, h => by
    simp only [Node.checkMode] at h
    obtain ⟨_, h1, h2⟩ := bind_ok h
    have := checkBranch_ok h1
    exact ⟨by omega, checkMode_bounded hm c _ h2⟩
  | .two s v l r, start, h => by
    simp only [Node.checkMode] at h
    obtain ⟨_, h1, h⟩ := bind_ok h
    obtain ⟨_, h2, h3⟩ := bind_ok h
    have := checkBranch_ok h1
    exact ⟨by omega, checkMode_bounded hm l _ h2, checkMode_bounded hm r _ h3⟩

/-! ### An accepted proof is a part of the trie -/

/-- `n.PartOf t`: the trie `t` with some of its subtrees given by their hashes alone. -/
def Node.PartOf : Node → Node → Prop
  | .stub h, t => h = t.hash
  | .leaf s v, t => t = .leaf s v
  | .one s v bit c, t => ∃ c', t = .one s v bit c' ∧ c.PartOf c'
  | .two s v l r, t => ∃ l' r', t = .two s v l' r' ∧ l.PartOf l' ∧ r.PartOf r'

theorem hash_eq_leaf (s : List Bool) (v : Digest) : (Node.leaf s v).hash = Algorithm.sha256.hash (leafInput s v) :=
  leafHash_eq s v

/-- The children of a branch, as its hash takes them. -/
def side (bit : Bool) (c : Digest) : Option Digest × Option Digest := if bit then (none, some c) else (some c, none)

theorem hash_eq_one (s : List Bool) (v : Digest) (bit : Bool) (c : Node) :
    (Node.one s v bit c).hash = Algorithm.sha256.hash (branchInput s v (side bit c.hash).1 (side bit c.hash).2) ∧
      (Node.one s v bit c).inputs = branchInput s v (side bit c.hash).1 (side bit c.hash).2 :: c.inputs := by
  cases bit <;> exact ⟨branchHash_eq .., rfl⟩

theorem hash_eq_two (s : List Bool) (v : Option Digest) (l r : Node) :
    (Node.two s v l r).hash = Algorithm.sha256.hash (branchInput s v l.hash r.hash) := branchHash_eq ..

/-- Two nodes with one hash, the first of a proof and the second of a whole trie: the first is a part of the second, or
there is a collision. -/
theorem partOf_of_hash : (n t : Node) → n.Bounded → t.Bounded → t.Whole → n.hash = t.hash →
    n.PartOf t ∨ Collides Algorithm.sha256.hash t.inputs n.inputs
  | .stub _, _, _, _, _, h => .inl h
  | .leaf s v, t, hn, ht, hw, h => by
    rw [hash_eq_leaf] at h
    match t with
    | .stub _ => exact hw.elim
    | .leaf s' v' =>
      rw [hash_eq_leaf] at h
      refine (eq_or_collides List.mem_cons_self List.mem_cons_self h.symm).imp_left fun e => ?_
      obtain ⟨rfl, rfl⟩ := leafInput_inj ht hn e
      rfl
    | .one s' v' b c =>
      rw [(hash_eq_one ..).1] at h
      rw [(hash_eq_one ..).2]
      exact (eq_or_collides List.mem_cons_self List.mem_cons_self h.symm).imp_left fun e =>
        (leafInput_ne_branchInput _ _ _ _ _ _ e.symm).elim
    | .two s' v' l r =>
      rw [hash_eq_two] at h
      exact (eq_or_collides List.mem_cons_self List.mem_cons_self h.symm).imp_left fun e =>
        (leafInput_ne_branchInput _ _ _ _ _ _ e.symm).elim
  | .one s v b c, t, hn, ht, hw, h => by
    rw [(hash_eq_one ..).1] at h
    rw [(hash_eq_one ..).2]
    match t with
    | .stub _ => exact hw.elim
    | .leaf s' v' =>
      rw [hash_eq_leaf] at h
      exact (eq_or_collides List.mem_cons_self List.mem_cons_self h.symm).imp_left fun e =>
        (leafInput_ne_branchInput _ _ _ _ _ _ e).elim
    | .one s' v' b' c' =>
      rw [(hash_eq_one ..).1] at h
      rw [(hash_eq_one ..).2]
      rcases eq_or_collides List.mem_cons_self List.mem_cons_self h.symm with e | k
      · obtain ⟨rfl, hv, hl, hr⟩ := branchInput_inj ht.1 hn.1 e
        obtain rfl := Option.some.inj hv
        have hb : b' = b ∧ c.hash = c'.hash := by cases b <;> cases b' <;> simp_all [side]
        obtain ⟨rfl, hc⟩ := hb
        rcases partOf_of_hash c c' hn.2 ht.2 hw hc with p | k
        · exact .inl ⟨c', rfl, p⟩
        · exact .inr (k.mono (fun _ h => List.mem_cons_of_mem _ h) fun _ h => List.mem_cons_of_mem _ h)
      · exact .inr k
    | .two s' v' l r =>
      rw [hash_eq_two] at h
      refine (eq_or_collides List.mem_cons_self List.mem_cons_self h.symm).imp_left fun e => ?_
      obtain ⟨_, _, hl, hr⟩ := branchInput_inj ht.1 hn.1 e
      cases b <;> simp [side] at hl hr
  | .two s v l r, t, hn, ht, hw, h => by
    rw [hash_eq_two] at h
    match t with
    | .stub _ => exact hw.elim
    | .leaf s' v' =>
      rw [hash_eq_leaf] at h
      exact (eq_or_collides List.mem_cons_self List.mem_cons_self h.symm).imp_left fun e =>
        (leafInput_ne_branchInput _ _ _ _ _ _ e).elim
    | .one s' v' b c =>
      rw [(hash_eq_one ..).1] at h
      rw [(hash_eq_one ..).2]
      refine (eq_or_collides List.mem_cons_self List.mem_cons_self h.symm).imp_left fun e => ?_
      obtain ⟨_, _, hl, hr⟩ := branchInput_inj ht.1 hn.1 e
      cases b <;> simp [side] at hl hr
    | .two s' v' l' r' =>
      rw [hash_eq_two] at h
      rcases eq_or_collides (xs := (Node.two s' v' l' r').inputs) (ys := (Node.two s v l r).inputs)
        List.mem_cons_self List.mem_cons_self h.symm with e | k
      · obtain ⟨rfl, rfl, hl, hr⟩ := branchInput_inj ht.1 hn.1 e
        rcases partOf_of_hash l l' hn.2.1 ht.2.1 hw.1 (Option.some.inj hl).symm with pl | k
        · rcases partOf_of_hash r r' hn.2.2 ht.2.2 hw.2 (Option.some.inj hr).symm with pr | k
          · exact .inl ⟨l', r', rfl, pl, pr⟩
          · exact .inr (k.mono (fun _ h => List.mem_cons_of_mem _ (List.mem_append_right _ h))
              fun _ h => List.mem_cons_of_mem _ (List.mem_append_right _ h))
        · exact .inr (k.mono (fun _ h => List.mem_cons_of_mem _ (List.mem_append_left _ h))
            fun _ h => List.mem_cons_of_mem _ (List.mem_append_left _ h))
      · exact .inr k

/-- A node hashes an input of its own that is not the empty trie's, unless it is a stub. -/
theorem Node.own_input : (n : Node) → (∃ h, n = .stub h) ∨
    ∃ x ∈ n.inputs, n.hash = Algorithm.sha256.hash x ∧ x ≠ emptyInput
  | .stub h => .inl ⟨h, rfl⟩
  | .leaf s v => .inr ⟨_, List.mem_cons_self, hash_eq_leaf s v, (emptyInput_ne_leaf s v).symm⟩
  | .one s v b c => by
    obtain ⟨h1, h2⟩ := hash_eq_one s v b c
    exact .inr ⟨_, h2 ▸ List.mem_cons_self, h1, (emptyInput_ne_branch _ _ _ _).symm⟩
  | .two s v l r => .inr ⟨_, List.mem_cons_self, hash_eq_two s v l r, (emptyInput_ne_branch _ _ _ _).symm⟩

/-- `PartOf` of whole proofs. The empty trie's proof is empty, or its root as a stub, which answers nothing. -/
def PartOf : Proof → Proof → Prop
  | none, t => t = none
  | some n, some t => n.PartOf t
  | some n, none => n = .stub emptyRoot

/-- The mode's rules, of a proof or a trie. -/
def Admits (mode : KeyMode) : Proof → Prop
  | none => True
  | some n => n.checkMode mode 0 = .ok ()

theorem verify_ok {mode : KeyMode} {root : Digest} {p : Proof} (h : verify mode root p = .ok ()) :
    Admits mode p ∧ rootOf p = root := by
  have last {computed : Digest} (h : (if computed = root then pure () else throw (TrieError.rootMismatch root computed) :
      Except TrieError Unit) = .ok ()) : computed = root := by
    split at h
    · assumption
    · cases h
  unfold verify at h
  cases p with
  | none => exact ⟨trivial, last h⟩
  | some n =>
    obtain ⟨_, hp, h⟩ := bind_ok h
    exact ⟨mapError_ok hp, last h⟩

/-- **An accepted proof is a part of the trie**, with the rest given by hashes, or there is a collision: `t` is the whole
trie the root is of, and `mode` its mode. -/
theorem verify_sound {mode : KeyMode} (hm : maxBits mode < 2 ^ 64) (t p : Proof) (hw : Whole t) (ht : Admits mode t)
    (h : verify mode (rootOf t) p = .ok ()) : PartOf p t ∨ Collides Algorithm.sha256.hash (inputs t) (inputs p) := by
  obtain ⟨hp, h⟩ := verify_ok h
  match p, t with
  | none, none => exact .inl rfl
  | none, some t =>
    rcases t.own_input with ⟨_, rfl⟩ | ⟨x, hx, hh, hne⟩
    · exact hw.elim
    · exact .inr ⟨x, hx, emptyInput, List.mem_cons_self, hne, hh.symm.trans h.symm⟩
  | some n, none =>
    rcases n.own_input with ⟨_, rfl⟩ | ⟨x, hx, hh, hne⟩
    · exact .inl (congrArg Node.stub h)
    · exact .inr ⟨emptyInput, List.mem_cons_self, x, hx, hne.symm, h.symm.trans hh⟩
  | some n, some t =>
    exact partOf_of_hash n t (checkMode_bounded hm n 0 hp) (checkMode_bounded hm t 0 ht) hw h

theorem Node.PartOf.hash_eq : (n t : Node) → n.PartOf t → n.hash = t.hash
  | .stub _, _, h => h
  | .leaf _ _, _, h => by rw [h]
  | .one s v b c, _, ⟨c', h, hc⟩ => by rw [h, (hash_eq_one ..).1, (hash_eq_one ..).1, hc.hash_eq]
  | .two s v l r, _, ⟨l', r', h, hl, hr⟩ => by rw [h, hash_eq_two, hash_eq_two, hl.hash_eq, hr.hash_eq]

theorem Node.PartOf.checkMode {mode : KeyMode} : (n t : Node) → (start : Nat) → n.PartOf t →
    t.checkMode mode start = .ok () → n.checkMode mode start = .ok ()
  | .stub _, _, _, _, _ => rfl
  | .leaf _ _, _, _, h, ht => by rw [← h]; exact ht
  | .one s v b c, _, _, ⟨c', h, hc⟩, ht => by
    subst h
    simp only [Node.checkMode] at ht ⊢
    obtain ⟨_, h1, h2⟩ := bind_ok ht
    rw [h1]; exact PartOf.checkMode c c' _ hc h2
  | .two s v l r, _, _, ⟨l', r', h, hl, hr⟩, ht => by
    subst h
    simp only [Node.checkMode] at ht ⊢
    obtain ⟨_, h1, ht⟩ := bind_ok ht
    obtain ⟨_, h2, h3⟩ := bind_ok ht
    rw [h1]
    show (l.checkMode mode _ >>= fun _ => r.checkMode mode _) = _
    rw [PartOf.checkMode l l' _ hl h2]; exact PartOf.checkMode r r' _ hr h3

/-- **Every part of a trie is accepted** against its root, as an honest proof is one. Whether the part covers a key is the
lookup's question. -/
theorem verify_complete {mode : KeyMode} (t p : Proof) (ht : Admits mode t) (h : PartOf p t) :
    verify mode (rootOf t) p = .ok () := by
  have h1 : Admits mode p := by
    match p, t with
    | none, _ => trivial
    | some n, some t => exact Node.PartOf.checkMode n t 0 h ht
    | some n, none => rw [show n = _ from h]; rfl
  have h2 : rootOf p = rootOf t := by
    match p, t with
    | none, _ => rw [show _ = _ from h]
    | some n, some t => exact Node.PartOf.hash_eq n t h
    | some n, none => rw [show n = _ from h]; rfl
  unfold verify
  cases p with
  | none => simp [h2]; rfl
  | some n => simp only [show n.checkMode mode 0 = .ok () from h1, h2, ite_true]; rfl

/-! ### Lookups -/

theorem after_some {s path r : List Bool} (h : after s path = some r) : path = s ++ r := by
  induction s generalizing path with
  | nil => simpa [after] using h
  | cons a s ih =>
    cases path with
    | nil => simp [after] at h
    | cons b path =>
      simp only [after] at h
      split at h
      · next e => rw [e, ih h]; rfl
      · cases h

theorem after_append (s r : List Bool) : after s (s ++ r) = some r := by
  induction s with
  | nil => rfl
  | cons a s ih => simp [after, ih]

/-- Every key below a node starts with the node's path. -/
theorem entries_prefix : (n : Node) → (path : List Bool) → ∀ e ∈ n.entries path, path <+: e.1
  | .stub _, _, _, h => by simp [Node.entries] at h
  | .leaf s v, path, e, h => by
    simp only [Node.entries, List.mem_singleton] at h; subst h; exact List.prefix_append ..
  | .one s v b c, path, e, h => by
    simp only [Node.entries, List.mem_cons] at h
    rcases h with rfl | h
    · exact List.prefix_append ..
    · exact below (entries_prefix c _ e h)
  | .two s v l r, path, e, h => by
    simp only [Node.entries, List.mem_append, Option.mem_toList, Option.map_eq_some_iff] at h
    rcases h with ⟨_, _, rfl⟩ | h | h
    · exact List.prefix_append ..
    · exact below (entries_prefix l _ e h)
    · exact below (entries_prefix r _ e h)
where
  below {path s x key : List Bool} (h : path ++ s ++ x <+: key) : path <+: key := by
    rw [List.append_assoc] at h; exact (List.prefix_append ..).trans h

/-- A child's entries, by the rest of the key past the branch's bit. -/
theorem mem_child {path s key : List Bool} {b : Bool} {n : Node} {w : Digest} :
    (path ++ key, w) ∈ n.entries (path ++ s ++ [b]) ↔
      ∃ r, key = s ++ b :: r ∧ (path ++ s ++ [b] ++ r, w) ∈ n.entries (path ++ s ++ [b]) := by
  have e (r : List Bool) : path ++ s ++ [b] ++ r = path ++ (s ++ b :: r) := by simp
  constructor
  · intro h
    obtain ⟨r, hr⟩ := entries_prefix n _ _ h
    have : key = s ++ b :: r := List.append_cancel_left (hr.symm.trans (e r))
    exact ⟨r, this, by rw [e, ← this]; exact h⟩
  · rintro ⟨r, rfl, h⟩
    rwa [e] at h

/-- What an answer says of the values a key has. -/
def Answer.Says : Answer → (Digest → Prop) → Prop
  | .present v, has => ∀ w, has w ↔ w = v
  | .absent, has => ∀ w, ¬has w
  | .notCovered, _ => False

theorem Answer.Says.congr {a : Answer} {p q : Digest → Prop} (h : a.Says p) (e : ∀ w, q w ↔ p w) : a.Says q := by
  rwa [funext fun w => propext (e w)]

/-- A whole trie answers every lookup as its entries do. -/
theorem lookup_whole : (n : Node) → (path key : List Bool) → n.Whole →
    (n.lookup key).Says fun w => (path ++ key, w) ∈ n.entries path
  | .stub _, _, _, h => h.elim
  | .leaf s v, path, key, _ => by
    unfold Node.lookup
    split
    · next h => rw [after_some h]; simp [Answer.Says, Node.entries]
    · next h => rw [after_some h]; simp [Answer.Says, Node.entries]
    · next h =>
      intro w hw
      simp only [Node.entries, List.mem_singleton, Prod.mk.injEq, List.append_cancel_left_eq] at hw
      rw [hw.1] at h; have := after_append s []; simp [h] at this
  | .one s v b c, path, key, hw => by
    have mem (w : Digest) : (path ++ key, w) ∈ (Node.one s v b c).entries path ↔ (key = s ∧ w = v) ∨
        ∃ r, key = s ++ b :: r ∧ (path ++ s ++ [b] ++ r, w) ∈ c.entries (path ++ s ++ [b]) := by
      simp only [Node.entries, List.mem_cons, Prod.mk.injEq, List.append_cancel_left_eq, mem_child]
    refine Answer.Says.congr ?_ mem
    unfold Node.lookup
    split
    · next h =>
      rintro w (⟨rfl, _⟩ | ⟨r, rfl, _⟩)
      · have := after_append key []; simp [h] at this
      · simp [after_append] at h
    · next h => simp [Answer.Says, after_some h]
    · next b' rest h =>
      have hk := after_some h
      split
      · next hb =>
        subst hb hk
        exact (lookup_whole c (path ++ s ++ [b']) rest hw).congr fun w => by simp
      · next hb =>
        subst hk
        rintro w (⟨h, _⟩ | ⟨r, h, _⟩)
        · simp at h
        · simp only [List.append_cancel_left_eq, List.cons.injEq] at h; exact hb h.1
  | .two s v l r, path, key, hw => by
    have mem (w : Digest) : (path ++ key, w) ∈ (Node.two s v l r).entries path ↔ (key = s ∧ v = some w) ∨
        (∃ r, key = s ++ false :: r ∧ (path ++ s ++ [false] ++ r, w) ∈ l.entries (path ++ s ++ [false])) ∨
        ∃ r', key = s ++ true :: r' ∧ (path ++ s ++ [true] ++ r', w) ∈ r.entries (path ++ s ++ [true]) := by
      simp only [Node.entries, List.mem_append, Option.mem_toList, Option.map_eq_some_iff, Prod.mk.injEq,
        List.append_cancel_left_eq, mem_child]
      refine or_congr ⟨?_, ?_⟩ Iff.rfl
      · rintro ⟨x, hx, rfl, rfl⟩; exact ⟨rfl, hx⟩
      · rintro ⟨rfl, h⟩; exact ⟨w, h, rfl, rfl⟩
    refine Answer.Says.congr ?_ mem
    unfold Node.lookup
    split
    · next h =>
      rintro w (⟨rfl, _⟩ | ⟨r, rfl, _⟩ | ⟨r, rfl, _⟩)
      · have := after_append key []; simp [h] at this
      · simp [after_append] at h
      · simp [after_append] at h
    · next h =>
      cases v with
      | none => simp [Answer.Says, after_some h]
      | some v => simp [Answer.Says, after_some h, eq_comm]
    · next b' rest h =>
      have hk := after_some h
      subst hk
      cases b' with
      | true => exact (lookup_whole r (path ++ s ++ [true]) rest hw.2).congr fun w => by simp
      | false => exact (lookup_whole l (path ++ s ++ [false]) rest hw.1).congr fun w => by simp

/-- A part of a trie answers as the trie does, or does not cover the key. -/
theorem Node.PartOf.lookup : (n t : Node) → (key : List Bool) → n.PartOf t →
    n.lookup key = .notCovered ∨ n.lookup key = t.lookup key
  | .stub _, _, _, _ => .inl rfl
  | .leaf _ _, _, _, h => .inr (by rw [h])
  | .one s v b c, _, key, ⟨c', h, hc⟩ => by
    subst h
    unfold Node.lookup
    split
    · exact .inr rfl
    · exact .inr rfl
    · split
      · exact PartOf.lookup c c' _ hc
      · exact .inr rfl
  | .two s v l r, _, key, ⟨l', r', h, hl, hr⟩ => by
    subst h
    unfold Node.lookup
    split
    · exact .inr rfl
    · exact .inr rfl
    · split
      · exact PartOf.lookup r r' _ hr
      · exact PartOf.lookup l l' _ hl

/-- **A lookup is sound.** What a part of a whole trie answers for a key is what the trie holds: the one value, or none.
It may also answer that it does not cover the key. -/
theorem lookup_sound (p t : Proof) (key : List Bool) (hw : Whole t) (h : PartOf p t) :
    lookup p key = .notCovered ∨ (lookup p key).Says fun w => (key, w) ∈ entries t := by
  match p, t with
  | none, _ => rw [show _ = _ from h]; right; simp [lookup, Answer.Says, entries]
  | some n, none => rw [show n = _ from h]; exact .inl rfl
  | some n, some t =>
    refine (Node.PartOf.lookup n t key h).imp_right fun e => ?_
    simp only [lookup, e]
    exact lookup_whole t [] key hw

/-! ### The keys and values a trie was made from -/

/-- What `valueHash` hashes. -/
def valueInput (b : List UInt8) : List UInt8 := valueTag.val ++ (valueTag.val ++ b)

theorem valueHash_eq (b : List UInt8) : valueHash b = Algorithm.sha256.hash (valueInput b) := rfl

/-- `t` is a whole trie of a mode that holds exactly `data`: keys, as paths, and values' bytes. The mode's keys are within
the widths the specification allows (`KeyMode` itself does not bound them). -/
structure Holds (mode : KeyMode) (t : Proof) (data : List (List Bool × List UInt8)) : Prop where
  whole : Whole t
  admits : Admits mode t
  width : maxBits mode < 2 ^ 64
  entries : entries t = data.map fun (k, b) => (k, valueHash b)

/-- What the trie over these keys and values hashes: its nodes, and its values. -/
def dataInputs (t : Proof) (data : List (List Bool × List UInt8)) : List (List UInt8) :=
  inputs t ++ data.map fun (_, b) => valueInput b

/-- What a check hashes: the proof's nodes, and the claimed values. -/
def checkInputs (p : Proof) (claims : List Weighed) : List (List UInt8) :=
  inputs p ++ claims.map fun v => valueInput (commit v.value)

theorem fixedMode_width {n : Int} {mode : KeyMode} (h : fixedMode n = .ok mode) : maxBits mode < 2 ^ 64 := by
  unfold fixedMode at h
  split at h
  · cases h; simp only [maxBits, maxFixedKeyBytes] at *; omega
  · cases h

theorem variableMode_width {n : Int} {mode : KeyMode} (h : variableMode n = .ok mode) : maxBits mode < 2 ^ 64 := by
  unfold variableMode at h
  split at h
  · cases h; simp only [maxBits, maxVariableKeyBytes] at *; omega
  · cases h

theorem verified_some {mode : KeyMode} {root : Digest} {w : Weighed} {p : Proof}
    (h : verified mode root w = .ok (some p)) : decodeProof w = .ok p ∧ verify mode root p = .ok () := by
  unfold verified at h
  obtain ⟨p', hd, h⟩ := bind_ok h
  split at h
  · next hv => cases h; exact ⟨hd, hv⟩
  · split at h <;> cases h

/-- What a claim about a key says of the keys and values a trie was made from: its value, or that it has none. -/
def ClaimHolds (data : List (List Bool × List UInt8)) (key : List Bool) : Option Weighed → Prop
  | some v => (key, commit v.value) ∈ data
  | none => ∀ b, (key, b) ∉ data

/-- **`trie_verify` is sound**, for the check the operation runs. When it answers `true` against the root of a trie that
holds `data`: a claimed value is the key's value in `data`, and a claimed absence means `data` has no value for the key.
Or there is a collision. -/
theorem keyHolds_sound {mode : KeyMode} {t : Proof} {data : List (List Bool × List UInt8)} (d : Holds mode t data)
    (key : List Bool) (claim : Option Weighed) (w : Weighed)
    (h : keyHolds mode (rootOf t) key claim w = .ok true) :
    ∃ p, decodeProof w = .ok p ∧ (ClaimHolds data key claim ∨
      Collides Algorithm.sha256.hash (dataInputs t data) (checkInputs p claim.toList)) := by
  unfold keyHolds at h
  obtain ⟨_, _, h⟩ := bind_ok h
  obtain ⟨o, hv, h⟩ := bind_ok h
  cases o with
  | none => cases h
  | some p =>
    obtain ⟨hd, hv⟩ := verified_some hv
    refine ⟨p, hd, ?_⟩
    rcases verify_sound d.width t p d.whole d.admits hv with hp | c
    · have hs := lookup_sound p t key d.whole hp
      rw [d.entries] at hs
      simp only at h
      cases ha : lookup p key with
      | notCovered => rw [ha] at h; cases h
      | absent =>
        rw [ha] at h hs
        cases claim with
        | some v => cases h
        | none =>
          refine .inl fun b hb => ?_
          rcases hs with hs | hs
          · cases hs
          · exact hs _ (List.mem_map.mpr ⟨_, hb, rfl⟩)
      | present x =>
        rw [ha] at h hs
        cases claim with
        | none => cases h
        | some v =>
          have hx : x = valueHash (commit v.value) := by simpa [pure, Except.pure] using h
          rcases hs with hs | hs
          · cases hs
          · obtain ⟨⟨k, b⟩, hm, he⟩ := List.mem_map.mp ((hs x).mpr rfl)
            simp only [Prod.mk.injEq] at he
            obtain ⟨rfl, he⟩ := he
            rw [hx, valueHash_eq, valueHash_eq] at he
            refine (eq_or_collides (List.mem_append_right _ (List.mem_map.mpr ⟨_, hm, rfl⟩))
              (List.mem_append_right _ (List.mem_map.mpr ⟨v, by simp, rfl⟩)) he).imp_left fun e => ?_
            show (_, commit v.value) ∈ data
            rw [← List.append_cancel_left (List.append_cancel_left e)]; exact hm
    · exact .inr (c.mono (fun _ h => List.mem_append_left _ h) fun _ h => List.mem_append_left _ h)

end Jlvm.Crypto.Trie
