import Jlvm.IdentityTheorems

/-
A program's canonical form reads back as the program (formal/README.md states the theorems in plain words).
-/

namespace Jlvm

open Value

/-! ### The canonical key order -/

theorem lexLt_irrefl : ∀ a : List UInt8, lexLt a a = false
  | [] => rfl
  | x :: xs => by
    rw [lexLt, ite_eq_right (UInt8.lt_irrefl x), ite_eq_left rfl]; exact lexLt_irrefl xs

theorem lexLt_total : ∀ a b : List UInt8, a ≠ b → lexLt a b = false → lexLt b a = true
  | [], [], h, _ => absurd rfl h
  | [], _ :: _, _, h => by cases h
  | _ :: _, [], _, _ => rfl
  | x :: xs, y :: ys, h, hl => by
    simp only [lexLt] at *
    split at hl
    · cases hl
    · split at hl
      · subst y
        rw [ite_eq_right (UInt8.lt_irrefl x), ite_eq_left rfl]
        exact lexLt_total xs ys (fun e => h (by rw [e])) hl
      · have : y < x := by
          rename_i h1 h2
          rw [UInt8.lt_iff_toNat_lt] at *
          have : x.toNat ≠ y.toNat := fun e => h2 (UInt8.toNat_inj.1 e)
          omega
        rw [ite_eq_left this]

theorem headLength_mono {m n : Nat} (h : m ≤ n) : Cbor.headLength m ≤ Cbor.headLength n := by
  unfold Cbor.headLength; repeat' split
  all_goals omega

theorem keyBytes_injective {a b : String} (h : keyBytes a = keyBytes b) : a = b := by
  have hl := congrArg List.length h
  simp only [keyBytes, Cbor.length_encodeText] at hl
  have hn : a.utf8ByteSize = b.utf8ByteSize := by
    rcases Nat.lt_trichotomy a.utf8ByteSize b.utf8ByteSize with g | g | g
    · have := headLength_mono (Nat.le_of_lt g); omega
    · exact g
    · have := headLength_mono (Nat.le_of_lt g); omega
  simp only [keyBytes, encodeText, hn] at h
  have h := List.append_cancel_left h
  have ha := Cbor.fromUTF8?_toUTF8 a
  rw [h, Cbor.fromUTF8?_toUTF8 b] at ha
  exact (Option.some.inj ha).symm

/-- `a`'s key before `b`'s, in the canonical order. -/
abbrev Before (a b : String × Value) : Prop := lexLt (keyBytes a.1) (keyBytes b.1) = true

theorem Before.trans {a b c : String × Value} (h : Before a b) (g : Before b c) : Before a c := Cbor.lexLt_trans h g

theorem Before.asymm {a b : String × Value} (h : Before a b) (g : Before b a) : False := by
  have := h.trans g
  simp [Before, lexLt_irrefl] at this

theorem mem_insertEntry {k : String} {v : Value} {e : String × Value} : ∀ {es : List (String × Value)},
    e ∈ insertEntry k v es → (e = (k, v) ∧ v ≠ .null) ∨ e ∈ es
  | [], h => by
    simp only [insertEntry] at h
    split at h
    · cases h
    · rename_i hv
      simp only [List.mem_singleton] at h
      exact .inl ⟨h, fun e => hv (by rw [e]; rfl)⟩
  | (k', v') :: es, h => by
    have hn (hv : ¬ v.isNull = true) : v ≠ .null := fun e => hv (by rw [e]; rfl)
    simp only [insertEntry] at h
    split at h
    · split at h
      · exact .inr (.tail _ h)
      · rename_i hv
        cases h with
        | head => exact .inl ⟨rfl, hn hv⟩
        | tail _ h => exact .inr (.tail _ h)
    · split at h
      · split at h
        · exact .inr h
        · rename_i hv
          cases h with
          | head => exact .inl ⟨rfl, hn hv⟩
          | tail _ h => exact .inr h
      · cases h with
        | head => exact .inr (.head _)
        | tail _ h => exact (mem_insertEntry h).imp id (.tail _)

theorem insertEntry_sorted (k : String) (v : Value) : ∀ {es : List (String × Value)}, es.Pairwise Before →
    (insertEntry k v es).Pairwise Before
  | [], _ => by simp only [insertEntry]; split <;> simp
  | (k', v') :: es, h => by
    have hc := List.pairwise_cons.1 h
    simp only [insertEntry]
    split
    · subst k'
      split
      · exact hc.2
      · exact List.pairwise_cons.2 ⟨fun e he => hc.1 e he, hc.2⟩
    · rename_i hne
      split
      · rename_i hlt
        split
        · exact h
        · refine List.pairwise_cons.2 ⟨fun e he => ?_, h⟩
          cases he with
          | head => exact hlt
          | tail _ he => exact Before.trans (a := (k, v)) (b := (k', v')) hlt (hc.1 e he)
      · rename_i hlt
        refine List.pairwise_cons.2 ⟨fun e he => ?_, insertEntry_sorted k v hc.2⟩
        rcases mem_insertEntry he with ⟨rfl, _⟩ | he
        · exact lexLt_total _ _ (fun e => hne (keyBytes_injective e)) (by simpa using hlt)
        · exact hc.1 e he

theorem insertEntry_perm {k : String} {v : Value} (hv : v ≠ .null) : ∀ {es : List (String × Value)},
    k ∉ es.map (·.1) → (insertEntry k v es).Perm ((k, v) :: es) := by
  have hn : v.isNull = false := by cases v <;> first | rfl | exact absurd rfl hv
  intro es
  induction es with
  | nil => intro _; simp [insertEntry, hn]
  | cons e es ih =>
    obtain ⟨k', v'⟩ := e
    intro h
    simp only [List.map_cons, List.mem_cons, not_or] at h
    simp only [insertEntry, hn, h.1, ite_false, Bool.false_eq_true]
    split
    · exact .refl _
    · exact ((ih h.2).cons _).trans (.swap _ _ _)

/-- The entries `mapOf` gives. -/
def canonicalEntries (acc es : List (String × Value)) : List (String × Value) :=
  es.foldl (fun acc (k, v) => insertEntry k v acc) acc

theorem mapOf_eq (es : List (String × Value)) : mapOf es = .map (canonicalEntries [] es) := rfl

theorem canonicalEntries_sorted : ∀ (es acc : List (String × Value)), acc.Pairwise Before →
    (canonicalEntries acc es).Pairwise Before
  | [], _, h => h
  | (k, v) :: es, _, h => canonicalEntries_sorted es _ (insertEntry_sorted k v h)

theorem mem_canonicalEntries {e : String × Value} : ∀ {es acc : List (String × Value)}, e ∈ canonicalEntries acc es →
    (e ∈ es ∧ e.2 ≠ .null) ∨ e ∈ acc
  | [], _, h => .inr h
  | (k, v) :: es, _, h => by
    rcases mem_canonicalEntries (es := es) h with ⟨h, hn⟩ | h
    · exact .inl ⟨.tail _ h, hn⟩
    · rcases mem_insertEntry h with ⟨rfl, hn⟩ | h
      · exact .inl ⟨.head _, hn⟩
      · exact .inr h

theorem canonicalEntries_perm : ∀ (es acc : List (String × Value)), (∀ e ∈ es, e.2 ≠ .null) →
    ((es ++ acc).map (·.1)).Nodup → (canonicalEntries acc es).Perm (es ++ acc)
  | [], _, _, _ => .refl _
  | (k, v) :: es, acc, hn, hd => by
    simp only [List.cons_append, List.map_cons, List.nodup_cons, List.map_append, List.mem_append, not_or] at hd
    have hp := insertEntry_perm (hn (k, v) (.head _)) hd.1.2
    have hp' : (es ++ insertEntry k v acc).Perm ((k, v) :: (es ++ acc)) :=
      (hp.append_left es).trans List.perm_middle
    refine (canonicalEntries_perm es (insertEntry k v acc) (fun e he => hn e (.tail _ he)) ?_).trans hp'
    refine ((hp'.map (·.1)).nodup_iff).2 ?_
    simp only [List.map_cons, List.nodup_cons, List.map_append, List.mem_append, not_or]
    exact hd

/-- What `mapOf` gives is a canonical value. -/
theorem wf_mapOf {es : List (String × Value)} (h : ∀ e ∈ es, WF e.2) : WF (mapOf es) := by
  refine .map _ (fun e he => ?_) (fun e he => ?_) (canonicalEntries_sorted es [] .nil)
  · rcases mem_canonicalEntries he with h' | h'
    · exact h e h'.1
    · cases h'
  · rcases mem_canonicalEntries he with h' | h'
    · exact h'.2
    · cases h'

theorem nodup_of_sorted {es : List (String × Value)} (h : es.Pairwise Before) : (es.map (·.1)).Nodup := by
  rw [List.nodup_iff_pairwise_ne, List.pairwise_map]
  exact h.imp fun {a b} hab e => by simp [Before, e, lexLt_irrefl] at hab

/-- A canonical map is what `mapOf` gives for its entries in any order. -/
theorem mapOf_of_perm {es fs : List (String × Value)} (hs : es.Pairwise Before) (hn : ∀ e ∈ es, e.2 ≠ .null)
    (hp : fs.Perm es) : mapOf fs = .map es := by
  rw [mapOf_eq]
  congr 1
  have h1 := canonicalEntries_perm fs [] (fun e he => hn e (hp.mem_iff.1 he))
    (by rw [List.append_nil]; exact ((hp.map (·.1)).nodup_iff).2 (nodup_of_sorted hs))
  rw [List.append_nil] at h1
  exact (h1.trans hp).eq_of_pairwise (fun a b _ _ h g => (Before.asymm h g).elim)
    (canonicalEntries_sorted fs [] .nil) hs

/-! ### Fields in code-point order -/

section
variable {α : Type}

theorem insertField_perm (k : String) (x : α) : ∀ fs : List (String × α), (insertField k x fs).Perm ((k, x) :: fs)
  | [] => .refl _
  | (k', y) :: fs => by
    simp only [insertField]
    split
    · exact .refl _
    · exact ((insertField_perm k x fs).cons _).trans (.swap _ _ _)

theorem insertField_sorted (k : String) (x : α) : ∀ {fs : List (String × α)}, fs.Pairwise (·.1 < ·.1) →
    k ∉ fs.map (·.1) → (insertField k x fs).Pairwise (·.1 < ·.1)
  | [], _, _ => by simp [insertField]
  | (k', y) :: fs, h, hk => by
    have hc := List.pairwise_cons.1 h
    simp only [List.map_cons, List.mem_cons, not_or] at hk
    simp only [insertField]
    split
    · rename_i hlt
      refine List.pairwise_cons.2 ⟨fun e he => ?_, h⟩
      cases he with
      | head => exact hlt
      | tail _ he => exact String.lt_trans hlt (hc.1 e he)
    · rename_i hlt
      refine List.pairwise_cons.2 ⟨fun e he => ?_, insertField_sorted k x hc.2 hk.2⟩
      rcases List.mem_cons.1 ((insertField_perm k x fs).mem_iff.1 he) with rfl | he
      · exact Decidable.byContradiction fun g =>
          hk.1 (String.le_antisymm (String.not_lt.1 g) (String.not_lt.1 hlt))
      · exact hc.1 e he

theorem sortFields_go : ∀ (fs acc : List (String × α)), acc.Pairwise (·.1 < ·.1) →
    ((fs ++ acc).map (·.1)).Nodup →
    let r := fs.foldl (fun acc (k, x) => insertField k x acc) acc
    r.Perm (fs ++ acc) ∧ r.Pairwise (·.1 < ·.1)
  | [], _, h, _ => ⟨.refl _, h⟩
  | (k, x) :: fs, acc, h, hd => by
    have hd' := hd
    simp only [List.cons_append, List.map_cons, List.nodup_cons, List.map_append, List.mem_append, not_or] at hd'
    have hp : (fs ++ insertField k x acc).Perm ((k, x) :: (fs ++ acc)) :=
      ((insertField_perm k x acc).append_left fs).trans List.perm_middle
    have := sortFields_go fs (insertField k x acc) (insertField_sorted k x h hd'.1.2)
      (((hp.map (·.1)).nodup_iff).2 hd)
    exact ⟨this.1.trans hp, this.2⟩

theorem sortFields_perm {fs : List (String × α)} (h : (fs.map (·.1)).Nodup) : (sortFields fs).Perm fs := by
  have := (sortFields_go fs [] .nil (by simpa using h)).1
  rwa [List.append_nil] at this

theorem sortFields_sorted {fs : List (String × α)} (h : (fs.map (·.1)).Nodup) :
    (sortFields fs).Pairwise (·.1 < ·.1) := (sortFields_go fs [] .nil (by simpa using h)).2

theorem nodup_of_lt {fs : List (String × α)} (h : fs.Pairwise (·.1 < ·.1)) : (fs.map (·.1)).Nodup := by
  rw [List.nodup_iff_pairwise_ne, List.pairwise_map]
  refine h.imp fun {a b} hab (e : a.1 = b.1) => ?_
  rw [e] at hab
  exact String.lt_irrefl _ hab

theorem sortFields_of_perm {fs gs : List (String × α)} (hs : fs.Pairwise (·.1 < ·.1)) (hp : gs.Perm fs) :
    sortFields gs = fs := by
  have hd := ((hp.map (·.1)).nodup_iff).2 (nodup_of_lt hs)
  exact ((sortFields_perm hd).trans hp).eq_of_pairwise (fun a b _ _ h g => (String.lt_asymm h g).elim)
    (sortFields_sorted hd) hs
end

/-! ### Paths -/

theorem VarRef.render_parse {s : String} {r : VarRef} (h : VarRef.parse s = .ok r) : r.render = s := by
  have join : ∀ segs : List (List Char),
      (".".intercalate (segs.map String.ofList)).toList = ['.'].intercalate segs := by
    intro segs
    rw [String.toList_intercalate, List.map_map]
    congr 1
    exact (List.map_congr_left fun x _ => String.toList_ofList).trans (List.map_id _)
  have back : ['.'].intercalate (s.toList.splitOn '.') = s.toList := List.intercalate_splitOn '.'
  unfold VarRef.parse pathSegments at h
  split at h
  · rename_i he
    cases h
    exact (String.isEmpty_iff.1 he).symm
  · dsimp only at h
    split at h
    · cases h
    · dsimp only [bind, Except.bind] at h
      split at h
      · cases h
      · rename_i name rest _ hs
        cases h
        apply String.toList_inj.1
        rw [← back, hs, ← join]
        simp [VarRef.render]
      · cases h
        apply String.toList_inj.1
        rw [VarRef.render, join, back]

/-! ### The programs a text or a canonical form gives -/

/-- A default is a canonical value, and never null: a null default is no default. -/
def ReadDefault (d : Option Value) : Prop := ∀ v ∈ d, WF v ∧ v ≠ .null

mutual
/-- What holds of every program read from text: its literals are canonical values, its paths are ones a path's text
gives, and a map expression's fields are in code-point order, each key once. -/
def Expr.Read : Expr → Prop
  | .lit v => WF v
  | .var r d => VarRef.parse r.render = .ok r ∧ ReadDefault d
  | .varAt x d => x.Read ∧ ReadDefault d
  | .apply _ as => Expr.ReadList as
  | .spread _ a => a.Read
  | .arr xs => Expr.ReadList xs
  | .obj fs => fs.Pairwise (·.1 < ·.1) ∧ Expr.ReadFields fs
def Expr.ReadList : List Expr → Prop
  | [] => True
  | x :: xs => x.Read ∧ Expr.ReadList xs
def Expr.ReadFields : List (String × Expr) → Prop
  | [] => True
  | (_, x) :: fs => x.Read ∧ Expr.ReadFields fs
end

theorem formFields_eq : ∀ fs : List (String × Expr), Expr.formFields fs = fs.map (fun f => (f.1, f.2.form))
  | [] => rfl
  | (k, x) :: fs => by rw [Expr.formFields, formFields_eq fs]; rfl

theorem form_ne_null (e : Expr) : e.form ≠ .null := by
  unfold Expr.form; split <;> exact nofun

/-- A map expression's canonical form holds its fields' forms, in the canonical order. -/
theorem mapOf_formFields {fs : List (String × Expr)} (h : fs.Pairwise (·.1 < ·.1)) :
    ∃ es, mapOf (Expr.formFields fs) = .map es ∧ es.Perm (Expr.formFields fs) := by
  refine ⟨_, mapOf_eq _, ?_⟩
  have := canonicalEntries_perm (Expr.formFields fs) [] (fun e he => ?_) ?_
  · rwa [List.append_nil] at this
  · rw [formFields_eq] at he
    obtain ⟨f, _, rfl⟩ := List.mem_map.1 he
    exact form_ne_null _
  · rw [List.append_nil, formFields_eq, List.map_map]
    exact nodup_of_lt h

theorem perm_map_inv {α β : Type} {f : α → β} {xs ys : List β} (hp : xs.Perm ys) :
    ∀ as : List α, ys = as.map f → ∃ bs : List α, xs = bs.map f ∧ bs.Perm as := by
  induction hp with
  | nil => intro as h; exact ⟨[], rfl, by cases as with | nil => exact .refl _ | cons _ _ => cases h⟩
  | cons x _ ih =>
    intro as h
    cases as with
    | nil => cases h
    | cons a as =>
      cases h
      obtain ⟨bs, rfl, hb⟩ := ih as rfl
      exact ⟨a :: bs, rfl, hb.cons a⟩
  | swap x y l =>
    intro as h
    cases as with
    | nil => cases h
    | cons a as =>
      cases as with
      | nil => cases h
      | cons b as => cases h; exact ⟨b :: a :: as, rfl, .swap _ _ _⟩
  | trans _ _ ih1 ih2 =>
    intro as h
    obtain ⟨bs, hb, hp2⟩ := ih2 as h
    obtain ⟨cs, hc, hp1⟩ := ih1 bs hb
    exact ⟨cs, hc, hp1.trans hp2⟩

/-! ### Forms read back -/

theorem except_bind_ok {ε α β : Type} {x : Except ε α} {f : α → Except ε β} {b : β} :
    (x >>= f) = .ok b ↔ ∃ a, x = .ok a ∧ f a = .ok b := by
  cases x <;> simp [bind, Except.bind]

theorem except_map_ok {ε α β : Type} {x : Except ε α} {f : α → β} {b : β} :
    (f <$> x) = .ok b ↔ ∃ a, x = .ok a ∧ f a = b := by
  cases x <;> simp [Functor.map, Except.map]

theorem except_mapError_ok {ε ε' α : Type} {x : Except ε α} {f : ε → ε'} {a : α} :
    x.mapError f = .ok a ↔ x = .ok a := by
  cases x <;> simp [Except.mapError]

theorem under_ok {α : Type} {step : Crypto.PathStep} {r : Formed α} {a : α} :
    Formed.under step r = .ok a ↔ r = .ok a := by
  cases r <;> simp [Formed.under, Except.mapError]

theorem field_ok {α : Type} {key : String} {r : Formed α} {a : α} : Formed.field key r = .ok a ↔ r = .ok a := under_ok

theorem both_ok {α β : Type} {x : Formed α} {y : Formed β} {p : α × β} :
    Formed.both x y = .ok p ↔ x = .ok p.1 ∧ y = .ok p.2 := by
  obtain ⟨a, b⟩ := p
  match x, y with
  | .ok _, .ok _ => simp [Formed.both]
  | .ok _, .error _ => simp [Formed.both]
  | .error (.shape _), _ => simp [Formed.both]
  | .error (.path _), .ok _ => simp [Formed.both]
  | .error (.path _), .error (.shape _) => simp [Formed.both]
  | .error (.path _), .error (.path _) => simp [Formed.both]

theorem ownOp_wire (o : Op) : ownOp (.text o.wire) = .ok o := by rw [ownOp, Op.ofWire_wire]

theorem ownOp_ok {v : Value} {o : Op} (h : ownOp v = .ok o) : .text o.wire = v := by
  unfold ownOp at h
  split at h
  · split at h
    · rename_i hs
      cases h
      simpa using List.find?_some hs
    · cases h
  · cases h

theorem varOf_render {r : VarRef} (d : Option Value) (h : VarRef.parse r.render = .ok r) :
    varOf (.text r.render) d = .ok (.var r d) := by rw [varOf, h]

theorem ofFormFields_map : ∀ fs : List (String × Expr), (∀ f ∈ fs, Expr.ofForm f.2.form = .ok f.2) →
    Expr.ofFormFields (fs.map (fun f => (f.1, f.2.form))) = .ok fs
  | [], _ => rfl
  | (k, x) :: fs, h => by
    rw [List.map_cons, Expr.ofFormFields, h (k, x) (.head _), ofFormFields_map fs (fun f hf => h f (.tail _ hf))]
    rfl

mutual
/-- The form of an expression a program holds reads back as the expression. -/
theorem ofForm_form : ∀ e : Expr, e.Read → Expr.ofForm e.form = .ok e
  | .lit v, _ => by
    cases v <;> simp [Expr.form, Expr.ofForm]
  | .var r d, h => by
    rw [Expr.Read] at h
    cases d <;> simp [Expr.form, Expr.ofForm, varOf_render _ h.1]
  | .varAt x d, h => by
    rw [Expr.Read] at h
    cases d <;> simp [Expr.form, Expr.ofForm, ofForm_form x h.1] <;> rfl
  | .apply op as, h => by
    rw [Expr.Read] at h
    simp [Expr.form, Expr.ofForm, ofFormList_form 0 as h, ownOp_wire]; rfl
  | .spread op a, h => by
    rw [Expr.Read] at h
    simp [Expr.form, Expr.ofForm, ofForm_form a h, ownOp_wire]; rfl
  | .arr xs, h => by
    rw [Expr.Read] at h
    simp [Expr.form, Expr.ofForm, ofFormList_form 0 xs h]; rfl
  | .obj fs, h => by
    rw [Expr.Read] at h
    obtain ⟨es, he, hp⟩ := mapOf_formFields h.1
    rw [formFields_eq] at hp
    obtain ⟨gs, rfl, hg⟩ := perm_map_inv hp fs rfl
    have := ofFormFields_map gs (fun f hf => ofFormFields_form fs h.2 f (hg.mem_iff.1 hf))
    simp only [Expr.form, he]
    simp [Expr.ofForm, this]
    exact congrArg (fun fs => Except.ok (Expr.obj fs)) (sortFields_of_perm h.1 hg)
theorem ofFormList_form (i : Nat) : ∀ xs : List Expr, Expr.ReadList xs →
    Expr.ofFormList i (Expr.formList xs) = .ok xs
  | [], _ => rfl
  | x :: xs, h => by
    rw [Expr.ReadList] at h
    rw [Expr.formList, Expr.ofFormList, ofForm_form x h.1, ofFormList_form (i + 1) xs h.2]; rfl
theorem ofFormFields_form : ∀ fs : List (String × Expr), Expr.ReadFields fs → ∀ f ∈ fs,
    Expr.ofForm f.2.form = .ok f.2
  | [], _, _, hf => by cases hf
  | (k, x) :: fs, h, f, hf => by
    rw [Expr.ReadFields] at h
    cases hf with
    | head => exact ofForm_form x h.1
    | tail _ hf => exact ofFormFields_form fs h.2 f hf
end

theorem form_lit {v : Value} (h : v ≠ .null) : (Expr.lit v).form = .map [("lit", v)] := by
  cases v <;> first | rfl | exact absurd rfl h

theorem varOf_ok {v : Value} {d : Option Value} {e : Expr} (h : varOf v d = .ok e) :
    e.form = .map (("var", v) :: (d.map (("default", ·))).toList) := by
  unfold varOf at h
  split at h
  · split at h
    · rename_i r hr
      cases h; rw [Expr.form, VarRef.render_parse hr]
    · cases h
  · cases h

theorem wf_entries {es : List (String × Value)} (h : WF (.map es)) :
    (∀ e ∈ es, WF e.2) ∧ (∀ e ∈ es, e.2 ≠ .null) ∧ es.Pairwise Before := by
  cases h; exact ⟨by assumption, by assumption, by assumption⟩

theorem wf_items {xs : List Value} (h : WF (.arr xs)) : ∀ x ∈ xs, WF x := by
  cases h; assumption

mutual
/-- A canonical value that reads as an expression is the expression's form. -/
theorem form_ofForm (v : Value) (hv : WF v) (e : Expr) (h : Expr.ofForm v = .ok e) : e.form = v := by
  unfold Expr.ofForm at h
  split at h
  · cases h; rfl
  · rename_i k v
    obtain ⟨hws, hns, -⟩ := wf_entries hv
    have hw := hws (k, v) (.head _)
    have hn := hns (k, v) (.head _)
    split at h
    · subst k; cases h; exact form_lit hn
    split at h
    · subst k; exact varOf_ok h
    split at h
    · subst k
      obtain ⟨x, h1, rfl⟩ := except_map_ok.1 h
      rw [Expr.form, form_ofForm v hw x (field_ok.1 h1)]; rfl
    split at h
    · subst k
      split at h
      · rename_i xs
        obtain ⟨ys, h1, rfl⟩ := except_map_ok.1 h
        rw [Expr.form, formList_ofFormList 0 xs (wf_items hw) ys (field_ok.1 h1)]
      · cases h
    split at h
    · subst k
      split at h
      · rename_i es
        obtain ⟨fs, h1, rfl⟩ := except_map_ok.1 h
        obtain ⟨hw', hn', hs⟩ := wf_entries hw
        have h2 := formFields_ofFormFields es hw' fs (field_ok.1 h1)
        have hd : (fs.map (·.1)).Nodup := by
          have := nodup_of_sorted hs
          rw [← h2, formFields_eq, List.map_map] at this
          exact this
        rw [Expr.form, mapOf_of_perm hs hn' (h2 ▸ by
          rw [formFields_eq, formFields_eq]; exact (sortFields_perm hd).map _)]
      · cases h
    · cases h
  · rename_i k v k' v'
    obtain ⟨hw, -, -⟩ := wf_entries hv
    have hw1 := hw (k, v) (.head _)
    have hw2 := hw (k', v') (.tail _ (.head _))
    split at h
    · rename_i hk
      obtain ⟨rfl, rfl⟩ := hk
      exact varOf_ok h
    split at h
    · rename_i hk
      obtain ⟨rfl, rfl⟩ := hk
      obtain ⟨x, h1, rfl⟩ := except_map_ok.1 h
      rw [Expr.form, form_ofForm v hw1 x (field_ok.1 h1)]; rfl
    split at h
    · rename_i hk
      obtain ⟨rfl, rfl⟩ := hk
      obtain ⟨⟨op, xs⟩, h1, rfl⟩ := except_map_ok.1 h
      obtain ⟨hop, h2⟩ := both_ok.1 h1
      split at h2
      · rename_i as
        rw [Expr.form, formList_ofFormList 0 as (wf_items hw2) xs (field_ok.1 h2), ownOp_ok (field_ok.1 hop)]
      · cases h2
    split at h
    · rename_i hk
      obtain ⟨rfl, rfl⟩ := hk
      obtain ⟨⟨op, x⟩, h1, rfl⟩ := except_map_ok.1 h
      obtain ⟨h1, h2⟩ := both_ok.1 h1
      rw [Expr.form, form_ofForm v hw1 x (field_ok.1 h2), ownOp_ok (field_ok.1 h1)]
    · cases h
  · cases h
  · cases h
termination_by sizeOf v
theorem formList_ofFormList (i : Nat) (vs : List Value) (hv : ∀ v ∈ vs, WF v) (xs : List Expr)
    (h : Expr.ofFormList i vs = .ok xs) : Expr.formList xs = vs := by
  cases vs with
  | nil => cases h; rfl
  | cons v vs =>
    rw [Expr.ofFormList] at h
    obtain ⟨⟨x, ys⟩, h1, rfl⟩ := except_map_ok.1 h
    obtain ⟨h1, h2⟩ := both_ok.1 h1
    rw [Expr.formList, form_ofForm v (hv v (.head _)) x (under_ok.1 h1),
      formList_ofFormList (i + 1) vs (fun w hw => hv w (.tail _ hw)) ys h2]
termination_by sizeOf vs
theorem formFields_ofFormFields (es : List (String × Value)) (hv : ∀ e ∈ es, WF e.2) (fs : List (String × Expr))
    (h : Expr.ofFormFields es = .ok fs) : Expr.formFields fs = es := by
  match es, hv, h with
  | [], _, h => cases h; rfl
  | (k, v) :: es, hv, h =>
    rw [Expr.ofFormFields] at h
    obtain ⟨⟨x, gs⟩, h1, rfl⟩ := except_map_ok.1 h
    obtain ⟨h1, h2⟩ := both_ok.1 h1
    rw [Expr.formFields, form_ofForm v (hv (k, v) (.head _)) x (field_ok.1 h1),
      formFields_ofFormFields es (fun w hw => hv w (.tail _ hw)) gs h2]
termination_by sizeOf es
end

theorem recordRefusal_none {x version : Value} (h : recordRefusal (.map [("expr", x), ("jlvm", version)]) = none) :
    version = .num 1 := by
  have hl : Value.lookup [("expr", x), ("jlvm", version)] "jlvm" = some version := by simp [Value.lookup]
  simp only [recordRefusal, List.filter, hl] at h
  simp at h
  split at h
  · split at h
    · rename_i hd
      split at h
      · rename_i hn
        congr 1
        exact Rat.ext hn hd
      · cases h
    · cases h
  · cases h

/-- **One form.** A canonical value that reads as a program is that program's canonical form, so no two canonical values
read as one program. -/
theorem canonicalForm_ofCanonical {v : Value} (hv : WF v) {e : Expr} (h : ofCanonical v = .ok e) :
    canonicalForm e = v := by
  unfold ofCanonical at h
  split at h
  · cases h
  split at h
  · cases h
  rename_i hr
  split at h
  · rename_i x version _
    obtain ⟨y, h1, h⟩ := except_bind_ok.1 h
    obtain ⟨_, _, h⟩ := except_bind_ok.1 h
    cases h
    rw [canonicalForm, form_ofForm x ((wf_entries hv).1 ("expr", x) (.head _)) e (field_ok.1 (except_mapError_ok.1 h1)),
      recordRefusal_none hr]
  · cases h

/-! ### A program's canonical form is a canonical value, within every limit -/

/-- Two keys of the canonical form in their order, which the kernel computes. -/
theorem wf_pair {k k' : String} {v v' : Value} (h : WF v) (h' : WF v') (n : v ≠ .null) (n' : v' ≠ .null)
    (hk : lexLt (keyBytes k) (keyBytes k') = true) : WF (.map [(k, v), (k', v')]) := by
  refine .map _ ?_ ?_ ?_
  · intro e he
    rcases List.mem_cons.1 he with rfl | he
    · exact h
    · rw [List.mem_singleton] at he; subst he; exact h'
  · intro e he
    rcases List.mem_cons.1 he with rfl | he
    · exact n
    · rw [List.mem_singleton] at he; subst he; exact n'
  · exact List.pairwise_cons.2 ⟨fun e he => by rw [List.mem_singleton] at he; subst he; exact hk, by simp⟩

theorem wf_one {k : String} {v : Value} (h : WF v) (n : v ≠ .null) : WF (.map [(k, v)]) := by
  refine .map _ ?_ ?_ (by simp)
  · intro e he; rw [List.mem_singleton] at he; subst he; exact h
  · intro e he; rw [List.mem_singleton] at he; subst he; exact n

theorem wf_default {k : String} {v : Value} {d : Option Value} (h : WF v) (n : v ≠ .null) (hd : ReadDefault d)
    (hk : lexLt (keyBytes k) (keyBytes "default") = true) :
    WF (.map ((k, v) :: (d.map (("default", ·))).toList)) := by
  cases d with
  | none => exact wf_one h n
  | some x => exact wf_pair h (hd x rfl).1 n (hd x rfl).2 hk

mutual
theorem wf_form : ∀ e : Expr, e.Read → WF e.form
  | .lit v, h => by
    by_cases hv : v = .null
    · subst hv; exact .map _ (by simp) (by simp) .nil
    · rw [form_lit hv]; exact wf_one h hv
  | .var r d, h => by
    rw [Expr.Read] at h; rw [Expr.form]
    exact wf_default (.text _) nofun h.2 (by decide +kernel)
  | .varAt x d, h => by
    rw [Expr.Read] at h; rw [Expr.form]
    exact wf_default (wf_form x h.1) (form_ne_null x) h.2 (by decide +kernel)
  | .apply op as, h => by
    rw [Expr.Read] at h; rw [Expr.form]
    exact wf_pair (.text _) (.arr _ (wf_formList as h)) nofun nofun (by decide +kernel)
  | .spread op a, h => by
    rw [Expr.Read] at h; rw [Expr.form]
    exact wf_pair (wf_form a h) (.text _) (form_ne_null a) nofun (by decide +kernel)
  | .arr xs, h => by
    rw [Expr.Read] at h; rw [Expr.form]
    exact wf_one (.arr _ (wf_formList xs h)) nofun
  | .obj fs, h => by
    rw [Expr.Read] at h; rw [Expr.form]
    exact wf_one (wf_mapOf (wf_formFields fs h.2)) nofun
theorem wf_formList : ∀ xs : List Expr, Expr.ReadList xs → ∀ v ∈ Expr.formList xs, WF v
  | [], _, _, hv => by cases hv
  | x :: xs, h, v, hv => by
    rw [Expr.ReadList] at h
    cases hv with
    | head => exact wf_form x h.1
    | tail _ hv => exact wf_formList xs h.2 v hv
theorem wf_formFields : ∀ fs : List (String × Expr), Expr.ReadFields fs → ∀ e ∈ Expr.formFields fs, WF e.2
  | [], _, _, hv => by cases hv
  | (k, x) :: fs, h, e, he => by
    rw [Expr.ReadFields] at h
    cases he with
    | head => exact wf_form x h.1
    | tail _ he => exact wf_formFields fs h.2 e he
end

theorem wf_canonicalForm {e : Expr} (h : e.Read) : WF (canonicalForm e) :=
  wf_pair (wf_form e h) (.num _ (by decide +kernel) (by decide +kernel)) (form_ne_null e) nofun (by decide +kernel)

theorem depthEntries_le {n : Nat} : ∀ {es : List (String × Value)}, (∀ e ∈ es, e.2.depth ≤ n) →
    Value.depth.depthEntries es ≤ n
  | [], _ => Nat.zero_le _
  | (k, v) :: es, h => by
    have := h (k, v) (.head _)
    have := depthEntries_le (es := es) (fun e he => h e (.tail _ he))
    rw [Value.depth.depthEntries]; exact Nat.max_le.2 ⟨by assumption, by assumption⟩

mutual
theorem depth_form : ∀ e : Expr, e.form.depth ≤ e.canonicalDepth
  | .lit v => by
    cases v <;> simp [Expr.form, Expr.canonicalDepth, Value.depth, Value.depth.depthEntries]
  | .var r d => by
    cases d <;> simp [Expr.form, Expr.canonicalDepth, Value.depth, Value.depth.depthEntries]
  | .varAt x d => by
    have := depth_form x
    cases d <;> simp [Expr.form, Expr.canonicalDepth, Value.depth, Value.depth.depthEntries] <;> omega
  | .apply op as => by
    have := depth_formList as
    simp [Expr.form, Expr.canonicalDepth, Value.depth, Value.depth.depthEntries]; omega
  | .spread op a => by
    have := depth_form a
    simp [Expr.form, Expr.canonicalDepth, Value.depth, Value.depth.depthEntries]; omega
  | .arr xs => by
    have := depth_formList xs
    simp [Expr.form, Expr.canonicalDepth, Value.depth, Value.depth.depthEntries]; omega
  | .obj fs => by
    have h : Value.depth.depthEntries (canonicalEntries [] (Expr.formFields fs)) ≤ Expr.canonicalDepthFields fs :=
      depthEntries_le fun e he => by
        rcases mem_canonicalEntries he with ⟨h, _⟩ | h
        · exact depth_formFields fs e h
        · cases h
    simp [Expr.form, Expr.canonicalDepth, mapOf_eq, Value.depth, Value.depth.depthEntries]; omega
theorem depth_formList : ∀ xs : List Expr, Value.depth.depthList (Expr.formList xs) ≤ Expr.canonicalDepthList xs
  | [] => Nat.le_refl _
  | x :: xs => by
    have := depth_form x; have := depth_formList xs
    simp only [Expr.formList, Value.depth.depthList, Expr.canonicalDepthList]; omega
theorem depth_formFields : ∀ fs : List (String × Expr), ∀ e ∈ Expr.formFields fs,
    e.2.depth ≤ Expr.canonicalDepthFields fs
  | [], _, he => by cases he
  | (k, x) :: fs, e, he => by
    rw [Expr.canonicalDepthFields]
    cases he with
    | head => exact Nat.le_trans (depth_form x) (Nat.le_max_left _ _)
    | tail _ he => exact Nat.le_trans (depth_formFields fs e he) (Nat.le_max_right _ _)
end

theorem utf8Size_le (c : Char) : c.utf8Size ≤ 3 * (if c.val.toNat ≥ 0x10000 then 2 else 1) := by
  have := c.utf8Size_le_four
  by_cases h : c.val.toNat ≥ 0x10000
  · rw [ite_eq_left h]; omega
  · rw [ite_eq_right h]
    have h' : c.val ≤ 0xFFFF := by
      rw [UInt32.le_iff_toNat_le]; have : (0xFFFF : UInt32).toNat = 0xFFFF := rfl
      omega
    unfold Char.utf8Size
    dsimp only
    split
    · omega
    split
    · omega
    split
    · omega
    · exact absurd h' (by assumption)

theorem foldl_add (f : Char → Nat) : ∀ (cs : List Char) (n : Nat),
    cs.foldl (fun n c => n + f c) n = n + cs.foldl (fun n c => n + f c) 0
  | [], _ => rfl
  | c :: cs, n => by
    simp only [List.foldl_cons]
    rw [foldl_add f cs (n + f c), foldl_add f cs (0 + f c)]; omega

/-- A text's UTF-8 is at most three times as long as its UTF-16. -/
theorem utf8ByteSize_le (s : String) : s.utf8ByteSize ≤ 3 * utf16Length s := by
  have h : ∀ cs : List Char, (String.ofList cs).utf8ByteSize ≤
      3 * cs.foldl (fun n c => n + if c.val.toNat ≥ 0x10000 then 2 else 1) 0 := by
    intro cs
    induction cs with
    | nil => simp
    | cons c cs ih =>
      have := utf8Size_le c
      rw [String.ofList_cons, String.utf8ByteSize_append, String.utf8ByteSize_singleton, List.foldl_cons,
        foldl_add (fun c => if c.val.toNat ≥ 0x10000 then 2 else 1)]
      omega
  have := h s.toList
  rwa [String.ofList_toList] at this

theorem segSize_cons (s : String) (p : List String) : segSize (s :: p) = 1 + utf16Length s + segSize p := by
  have h : ∀ (p : List String) (n : Nat), p.foldl (fun n s => n + 1 + utf16Length s) n = n + segSize p := by
    intro p
    induction p with
    | nil => intro n; rfl
    | cons s p ih => intro n; simp only [segSize, List.foldl_cons]; rw [ih, ih (0 + 1 + utf16Length s)]; omega
  simp only [segSize, List.foldl_cons]
  rw [h]; simp only [segSize]

theorem intercalate_size : ∀ p : List String, (".".intercalate p).utf8ByteSize ≤ 3 * segSize p
  | [] => by simp
  | [s] => by have := utf8ByteSize_le s; rw [String.intercalate_singleton, segSize_cons]; omega
  | s :: t :: p => by
    have := utf8ByteSize_le s
    have := intercalate_size (t :: p)
    have : ".".utf8ByteSize = 1 := rfl
    rw [String.intercalate_cons_cons, String.utf8ByteSize_append, String.utf8ByteSize_append, segSize_cons]
    omega

/-- A `var` node's size, without its default's weight. -/
def refSize : VarRef → Nat
  | .data p => 1 + segSize p
  | .bound n p => 2 + utf16Length n + segSize p

theorem size_var (r : VarRef) (d : Option Value) :
    (Expr.var r d).size = refSize r + (d.map Value.weight).getD 0 := by cases r <;> rfl

theorem render_size (r : VarRef) : r.render.utf8ByteSize ≤ 3 * refSize r := by
  cases r with
  | data p => have := intercalate_size p; simp only [VarRef.render, refSize]; omega
  | bound n p =>
    have h1 := utf8ByteSize_le n
    have h3 : "$".utf8ByteSize = 1 := rfl
    have h4 : ".".utf8ByteSize = 1 := rfl
    simp only [VarRef.render, refSize]
    cases p with
    | nil => rw [String.intercalate_singleton, String.utf8ByteSize_append]; omega
    | cons s p =>
      have h2 := intercalate_size (s :: p)
      rw [String.intercalate_cons_cons, String.utf8ByteSize_append, String.utf8ByteSize_append,
        String.utf8ByteSize_append]
      omega

theorem rawWeight_of_small {v : Value} (h : v.weight ≤ maxProgramSize) : v.rawWeight = v.weight := by
  unfold Value.weight satMax maxProgramSize at *; omega

theorem wire_size (o : Op) : o.wire.utf8ByteSize ≤ 25 := by cases o <;> decide +kernel

theorem rawWeight_text (s : String) : (Value.text s).rawWeight = 1 + s.utf8ByteSize := by simp only [rawWeight]

theorem rawWeight_default (d : Option Value) (h : (d.map Value.weight).getD 0 ≤ maxProgramSize) :
    ((d.map (("default", ·))).toList.map (fun e => 1 + e.1.utf8ByteSize + e.2.rawWeight)).sum ≤
      8 + (d.map Value.weight).getD 0 := by
  cases d with
  | none => simp
  | some v =>
    have := rawWeight_of_small (v := v) h
    have : "default".utf8ByteSize = 7 := rfl
    simp only [Option.map_some, Option.toList_some, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil,
      Option.getD_some]
    omega

mutual
/-- An expression's canonical form weighs at most 40 times its size. -/
theorem weight_form : ∀ e : Expr, e.Read → e.size ≤ maxProgramSize → e.form.rawWeight ≤ 40 * e.size
  | .lit v, _, hs => by
    by_cases hv : v = .null
    · subst hv; simp only [Expr.form, rawWeight_map, Expr.size, List.map_nil, List.sum_nil]; omega
    · rw [Expr.size] at hs
      have := rawWeight_of_small (v := v) (by omega)
      have : "lit".utf8ByteSize = 3 := rfl
      rw [form_lit hv, rawWeight_map, Expr.size]
      simp only [List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]; omega
  | .var r d, _, hs => by
    rw [size_var] at hs
    have h1 := rawWeight_default d (by omega)
    have h2 := render_size r
    have h3 : 1 ≤ refSize r := by cases r <;> simp only [refSize] <;> omega
    have : "var".utf8ByteSize = 3 := rfl
    rw [Expr.form, rawWeight_map, size_var, List.map_cons, List.sum_cons]
    simp only [rawWeight_text]; omega
  | .varAt x d, h, hs => by
    rw [Expr.Read] at h
    rw [Expr.size] at hs
    have h1 := rawWeight_default d (by omega)
    have h2 := weight_form x h.1 (by omega)
    have : "path".utf8ByteSize = 4 := rfl
    rw [Expr.form, rawWeight_map, Expr.size, List.map_cons, List.sum_cons]
    simp only; omega
  | .apply op as, h, hs => by
    rw [Expr.Read] at h
    rw [Expr.size] at hs
    have h1 := weight_formList as h (by omega)
    have h2 := wire_size op
    have : "op".utf8ByteSize = 2 := rfl
    have : "args".utf8ByteSize = 4 := rfl
    rw [Expr.form, rawWeight_map, Expr.size]
    simp only [List.map_cons, List.map_nil, List.sum_cons, List.sum_nil, rawWeight_text, rawWeight_arr]; omega
  | .spread op a, h, hs => by
    rw [Expr.Read] at h
    rw [Expr.size] at hs
    have h1 := weight_form a h (by omega)
    have h2 := wire_size op
    have : "arg".utf8ByteSize = 3 := rfl
    have : "spread".utf8ByteSize = 6 := rfl
    rw [Expr.form, rawWeight_map, Expr.size]
    simp only [List.map_cons, List.map_nil, List.sum_cons, List.sum_nil, rawWeight_text]; omega
  | .arr xs, h, hs => by
    rw [Expr.Read] at h
    rw [Expr.size] at hs
    have h1 := weight_formList xs h (by omega)
    have : "arr".utf8ByteSize = 3 := rfl
    rw [Expr.form, rawWeight_map, Expr.size]
    simp only [List.map_cons, List.map_nil, List.sum_cons, List.sum_nil, rawWeight_arr]; omega
  | .obj fs, h, hs => by
    rw [Expr.Read] at h
    rw [Expr.size] at hs
    have h1 := weight_formFields fs h.2 (by omega)
    obtain ⟨es, he, hp⟩ := mapOf_formFields h.1
    have h2 := (hp.map (fun e => 1 + e.1.utf8ByteSize + e.2.rawWeight)).sum_nat
    have : "map".utf8ByteSize = 3 := rfl
    rw [Expr.form, he, rawWeight_map, Expr.size]
    simp only [List.map_cons, List.map_nil, List.sum_cons, List.sum_nil, rawWeight_map]; omega
theorem weight_formList : ∀ xs : List Expr, Expr.ReadList xs → Expr.sizeList xs ≤ maxProgramSize →
    ((Expr.formList xs).map rawWeight).sum ≤ 40 * Expr.sizeList xs
  | [], _, _ => Nat.le_refl _
  | x :: xs, h, hs => by
    rw [Expr.ReadList] at h
    rw [Expr.sizeList] at hs
    have := weight_form x h.1 (by omega); have := weight_formList xs h.2 (by omega)
    rw [Expr.formList, Expr.sizeList, List.map_cons, List.sum_cons]; omega
theorem weight_formFields : ∀ fs : List (String × Expr), Expr.ReadFields fs → Expr.sizeFields fs ≤ maxProgramSize →
    ((Expr.formFields fs).map (fun e => 1 + e.1.utf8ByteSize + e.2.rawWeight)).sum ≤ 40 * Expr.sizeFields fs
  | [], _, _ => Nat.le_refl _
  | (k, x) :: fs, h, hs => by
    rw [Expr.ReadFields] at h
    rw [Expr.sizeFields] at hs
    have := weight_form x h.1 (by omega); have := weight_formFields fs h.2 (by omega)
    have := utf8ByteSize_le k
    rw [Expr.formFields, Expr.sizeFields, List.map_cons, List.sum_cons]; simp only; omega
end

theorem weight_canonicalForm {e : Expr} (h : e.Read) (hs : e.size ≤ maxProgramSize) :
    (canonicalForm e).rawWeight ≤ maxCanonicalWeight := by
  have h1 := weight_form e h hs
  have : "expr".utf8ByteSize = 4 := rfl
  have : "jlvm".utf8ByteSize = 4 := rfl
  have : (Value.num 1).rawWeight = 1 := by decide +kernel
  unfold maxProgramSize at hs
  unfold maxCanonicalWeight
  rw [canonicalForm, rawWeight_map]
  simp only [List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]; omega

theorem headLength_le (n : Nat) : Cbor.headLength n ≤ 9 := by
  unfold Cbor.headLength; repeat' split
  all_goals omega

theorem length_magnitude_le (n : Nat) : (Cbor.magnitude n).length ≤ natBits n / 8 + 1 := by
  by_cases h : n = 0
  · subst h; rw [Cbor.magnitude, dite_eq_left rfl]; exact Nat.zero_le _
  · obtain ⟨b, bs, hb, hne⟩ := Cbor.magnitude_head_ne_zero n h
    have := Cbor.natBits_beValue b bs hne
    rw [← hb, Cbor.beValue_magnitude] at this
    rw [hb, List.length_cons]; omega

theorem intLength_le (i : Int) : Cbor.intLength i ≤ 9 + 17 * (bitLength i / 64) := by
  have h : ∀ n : Nat, (if n < 2 ^ 64 then Cbor.headLength n
      else 1 + Cbor.headLength (Cbor.magnitude n).length + (Cbor.magnitude n).length) ≤ 9 + 17 * (natBits n / 64) := by
    intro n
    split
    · have := headLength_le n; omega
    · have h1 := headLength_le (Cbor.magnitude n).length
      have h2 := length_magnitude_le n
      have h3 := Cbor.lt_length_magnitude (m := n) (by omega)
      omega
  cases i <;> exact h _

mutual
/-- An encoding is at most 18 times as long as its value's weight. -/
theorem encodedLength_le : ∀ v : Value, Cbor.encodedLength v ≤ 18 * v.rawWeight
  | .null | .bool _ => by simp only [Cbor.encodedLength, rawWeight]; omega
  | .num q => by
    have h1 := intLength_le q.num
    have h2 : Cbor.intLength q.den ≤ 9 + 17 * (natBits q.den / 64) := intLength_le (q.den : Int)
    simp only [Cbor.encodedLength, rawWeight]
    split <;> omega
  | .text s => by have := headLength_le s.utf8ByteSize; simp only [Cbor.encodedLength, rawWeight]; omega
  | .bytes b => by have := headLength_le b.length; simp only [Cbor.encodedLength, rawWeight]; omega
  | .arr xs => by
    have := headLength_le xs.length; have := encodedLengthList_le xs
    simp only [Cbor.encodedLength, rawWeight]; omega
  | .map es => by
    have := headLength_le es.length; have := encodedLengthEntries_le es
    simp only [Cbor.encodedLength, rawWeight]; omega
theorem encodedLengthList_le : ∀ xs : List Value, Cbor.encodedLengthList xs ≤ 18 * rawWeight.rawWeightList xs
  | [] => Nat.le_refl _
  | x :: xs => by
    have := encodedLength_le x; have := encodedLengthList_le xs
    simp only [Cbor.encodedLengthList, rawWeight.rawWeightList]; omega
theorem encodedLengthEntries_le : ∀ es : List (String × Value),
    Cbor.encodedLengthEntries es ≤ 18 * rawWeight.rawWeightEntries es
  | [] => Nat.le_refl _
  | (k, v) :: es => by
    have := headLength_le k.utf8ByteSize; have := encodedLength_le v; have := encodedLengthEntries_le es
    simp only [Cbor.encodedLengthEntries, rawWeight.rawWeightEntries]; omega
end

theorem checkProgram_ok {e : Expr} (h : checkProgram e = .ok ()) :
    e.size ≤ maxProgramSize ∧ 1 + e.canonicalDepth ≤ 256 := by
  unfold checkProgram at h
  repeat' split at h
  all_goals first | cases h | skip
  exact ⟨by omega, by unfold Cbor.maxDepth at *; omega⟩

/-- What a program a text gives keeps through its canonical form: the form is a canonical value within the decoder's
limits, and reads back as the program. -/
theorem canonicalForm_of_read {e : Expr} (h : e.Read) (hc : checkProgram e = .ok ()) :
    WF (canonicalForm e) ∧ (canonicalForm e).depth ≤ Cbor.maxDepth ∧
      (Cbor.encode (canonicalForm e)).length ≤ Cbor.maxEncodedBytes ∧ ofCanonical (canonicalForm e) = .ok e := by
  obtain ⟨hs, hd⟩ := checkProgram_ok hc
  have hw := weight_canonicalForm h hs
  refine ⟨wf_canonicalForm h, ?_, ?_, ?_⟩
  · have := depth_form e
    simp [canonicalForm, Value.depth, Value.depth.depthEntries, Cbor.maxDepth]; omega
  · have := encodedLength_le (canonicalForm e)
    rw [← Cbor.encodedLength_eq]
    unfold Cbor.maxEncodedBytes; unfold maxCanonicalWeight at hw; omega
  · have : ¬ (canonicalForm e).weight > maxCanonicalWeight :=
      Nat.not_lt.2 (Nat.le_trans (Nat.min_le_left _ _) hw)
    unfold ofCanonical
    rw [ite_eq_right this]
    have hr : recordRefusal (canonicalForm e) = none := by
      simp [recordRefusal, canonicalForm, Value.lookup]
    rw [hr]
    simp only [canonicalForm, ofForm_form e h]
    show (do checkProgram e; pure e) = _
    rw [hc]
    rfl

/-! ### What the parser gives -/

mutual
/-- What holds of JSON the parser reads: its numbers are within the data model's width, and no object names a member
twice. -/
def GoodJson : Json.Json → Prop
  | .null | .bool _ | .str _ => True
  | .num q => bitLength q.num ≤ maxIntegerBits ∧ natBits q.den ≤ maxIntegerBits
  | .arr xs => GoodList xs
  | .obj fs => (fs.map (·.1)).Nodup ∧ GoodFields fs
def GoodList : List Json.Json → Prop
  | [] => True
  | x :: xs => GoodJson x ∧ GoodList xs
def GoodFields : List (String × Json.Json) → Prop
  | [] => True
  | (_, x) :: fs => GoodJson x ∧ GoodFields fs
end

mutual
theorem wf_toValue : ∀ j : Json.Json, GoodJson j → WF (Json.toValue j)
  | .null, _ => .null
  | .bool b, _ => .bool b
  | .num q, h => by rw [GoodJson] at h; exact .num q h.1 h.2
  | .str s, _ => by rw [Json.toValue]; split <;> constructor
  | .arr xs, h => by rw [GoodJson] at h; exact .arr _ (wf_toValueList xs h)
  | .obj fs, h => by rw [GoodJson] at h; exact wf_mapOf (wf_toValueFields fs h.2)
theorem wf_toValueList : ∀ xs : List Json.Json, GoodList xs → ∀ v ∈ Json.toValueList xs, WF v
  | [], _, _, hv => by cases hv
  | x :: xs, h, v, hv => by
    rw [GoodList] at h
    cases hv with
    | head => exact wf_toValue x h.1
    | tail _ hv => exact wf_toValueList xs h.2 v hv
theorem wf_toValueFields : ∀ fs : List (String × Json.Json), GoodFields fs → ∀ e ∈ Json.toValueFields fs, WF e.2
  | [], _, _, hv => by cases hv
  | (k, x) :: fs, h, e, he => by
    rw [GoodFields] at h
    cases he with
    | head => exact wf_toValue x h.1
    | tail _ he => exact wf_toValueFields fs h.2 e he
end

theorem readFields_iff : ∀ {fs : List (String × Expr)}, Expr.ReadFields fs ↔ ∀ f ∈ fs, f.2.Read
  | [] => by simp [Expr.ReadFields]
  | (k, x) :: fs => by simp [Expr.ReadFields, readFields_iff (fs := fs)]

/-- A map expression, its fields put in order. -/
theorem read_obj {fs : List (String × Expr)} (hd : (fs.map (·.1)).Nodup) (h : Expr.ReadFields fs) :
    (Expr.obj (sortFields fs)).Read := by
  rw [Expr.Read]
  exact ⟨sortFields_sorted hd,
    readFields_iff.2 fun f hf => readFields_iff.1 h f ((sortFields_perm hd).mem_iff.1 hf)⟩

theorem readDefault_none : ReadDefault none := nofun

theorem readDefault_of {j : Json.Json} (hj : GoodJson j) {v : Value} (h : defaultValue j = .ok v) :
    ReadDefault (if v = .null then none else some v) := by
  have hw : WF v := by
    unfold defaultValue at h
    split at h
    · rename_i x hx
      cases h
      unfold defaultJson at hx
      split at hx
      · cases hx
        rw [GoodJson, GoodFields] at hj
        exact wf_toValue x hj.2.1
      · cases hx
      · cases hx
      · cases hx; exact wf_toValue _ hj
    · cases h
  split
  · exact nofun
  · intro w hw'; cases hw'; exact ⟨hw, by assumption⟩

theorem fieldsOf_names : ∀ {fs : List (String × Json.Json)} {gs : List (String × Expr)}, fieldsOf fs = .ok gs →
    gs.map (·.1) = fs.map (·.1)
  | [], _, h => by rw [fieldsOf] at h; cases h; rfl
  | (k, x) :: fs, gs, h => by
    rw [fieldsOf] at h
    obtain ⟨y, _, h⟩ := except_bind_ok.1 h
    obtain ⟨ys, h2, h⟩ := except_bind_ok.1 h
    cases h
    rw [List.map_cons, List.map_cons, fieldsOf_names h2]

mutual
theorem read_expression (j : Json.Json) (hj : GoodJson j) (e : Expr) (h : expression j = .ok e) : e.Read := by
  match j, hj, h with
  | .null, _, h => rw [expression] at h; cases h; exact .null
  | .bool b, _, h => rw [expression] at h; cases h; exact .bool b
  | .num q, hj, h => rw [expression] at h; cases h; exact wf_toValue (.num q) hj
  | .str s, hj, h => rw [expression] at h; cases h; exact wf_toValue (.str s) hj
  | .arr items, hj, h =>
    rw [GoodJson] at hj
    rw [expression.eq_def] at h
    dsimp only at h
    have h' : (.arr <$> elementsOf items : Except MalformedReason Expr) = .ok e := by
      split at h
      · split at h
        · cases h
        · exact h
      · exact h
    obtain ⟨xs, h1, rfl⟩ := except_map_ok.1 h'
    exact read_elements items hj xs h1
  | .obj [(k, a)], hj, h =>
    rw [GoodJson, GoodFields] at hj
    rw [expression] at h
    exact read_single k a hj.2.1 e h
  | .obj [], _, h =>
    rw [expression] at h
    · obtain ⟨ys, h1, rfl⟩ := except_map_ok.1 h
      obtain ⟨xs, h2, rfl⟩ := except_map_ok.1 h1
      rw [fieldsOf] at h2; cases h2; exact ⟨.nil, trivial⟩
    · exact nofun
  | .obj (f :: g :: fs), hj, h =>
    rw [GoodJson] at hj
    rw [expression] at h
    · obtain ⟨ys, h1, rfl⟩ := except_map_ok.1 h
      obtain ⟨xs, h2, rfl⟩ := except_map_ok.1 h1
      exact read_obj (by rw [fieldsOf_names h2]; exact hj.1) (read_fields _ hj.2 xs h2)
    · exact nofun
termination_by (sizeOf j, 1)
theorem read_elements (js : List Json.Json) (hj : GoodList js) (xs : List Expr) (h : elementsOf js = .ok xs) :
    Expr.ReadList xs := by
  match js, hj, h with
  | [], _, h => rw [elementsOf] at h; cases h; trivial
  | j :: js, hj, h =>
    rw [GoodList] at hj
    rw [elementsOf] at h
    obtain ⟨y, h1, h⟩ := except_bind_ok.1 h
    obtain ⟨ys, h2, h⟩ := except_bind_ok.1 h
    cases h
    exact ⟨read_expression j hj.1 y h1, read_elements js hj.2 ys h2⟩
termination_by (sizeOf js, 1)
theorem read_fields (js : List (String × Json.Json)) (hj : GoodFields js) (xs : List (String × Expr))
    (h : fieldsOf js = .ok xs) : Expr.ReadFields xs := by
  match js, hj, h with
  | [], _, h => rw [fieldsOf] at h; cases h; trivial
  | (k, j) :: js, hj, h =>
    rw [GoodFields] at hj
    rw [fieldsOf] at h
    obtain ⟨y, h1, h⟩ := except_bind_ok.1 h
    obtain ⟨ys, h2, h⟩ := except_bind_ok.1 h
    cases h
    exact ⟨read_expression j hj.1 y h1, read_fields js hj.2 ys h2⟩
termination_by (sizeOf js, 1)
theorem read_single (k : String) (a : Json.Json) (hj : GoodJson a) (e : Expr) (h : single k a = .ok e) : e.Read := by
  unfold single at h
  split at h
  · cases h; exact wf_toValue a hj
  split at h
  · exact read_varForm a hj e h
  split at h
  · split at h
    · rw [GoodJson] at hj
      obtain ⟨ys, h1, rfl⟩ := except_map_ok.1 h
      obtain ⟨xs, h2, rfl⟩ := except_map_ok.1 h1
      exact read_obj (by rw [fieldsOf_names h2]; exact hj.1) (read_fields _ hj.2 xs h2)
    · cases h
  split at h
  · obtain ⟨x, h1, rfl⟩ := except_map_ok.1 h
    exact ⟨by simp, read_expression a hj x h1, trivial⟩
  split at h
  · cases h
  split at h
  · cases h
  · split at h
    · rw [GoodJson] at hj
      obtain ⟨xs, h1, rfl⟩ := except_map_ok.1 h
      split at h1
      · exact read_letArguments _ hj xs h1
      · exact read_elements _ hj xs h1
    · split at h
      · obtain ⟨x, h1, rfl⟩ := except_map_ok.1 h
        exact read_expression a hj x h1
      · obtain ⟨x, h1, rfl⟩ := except_map_ok.1 h
        exact ⟨read_expression a hj x h1, trivial⟩
termination_by (sizeOf a, 4)
theorem read_letArguments (js : List Json.Json) (hj : GoodList js) (xs : List Expr)
    (h : letArguments js = .ok xs) : Expr.ReadList xs := by
  unfold letArguments at h
  split at h
  · rename_i bindings body
    rw [GoodList, GoodJson, GoodList] at hj
    obtain ⟨ys, h1, h⟩ := except_bind_ok.1 h
    obtain ⟨y, h2, h⟩ := except_bind_ok.1 h
    cases h
    exact ⟨read_bindings bindings hj.1 ys h1, read_expression body hj.2.1 y h2, trivial⟩
  · exact read_elements js hj xs h
termination_by (sizeOf js, 2)
theorem read_bindings (js : List Json.Json) (hj : GoodList js) (xs : List Expr) (h : bindingsOf js = .ok xs) :
    Expr.ReadList xs := by
  unfold bindingsOf at h
  split at h
  · cases h; trivial
  · rename_i pair rest
    rw [GoodList, GoodJson] at hj
    obtain ⟨ys, h1, h⟩ := except_bind_ok.1 h
    obtain ⟨zs, h2, h⟩ := except_bind_ok.1 h
    cases h
    exact ⟨read_elements pair hj.1 ys h1, read_bindings rest hj.2 zs h2⟩
  · rename_i x rest _
    rw [GoodList] at hj
    obtain ⟨y, h1, h⟩ := except_bind_ok.1 h
    obtain ⟨zs, h2, h⟩ := except_bind_ok.1 h
    cases h
    exact ⟨read_expression x hj.1 y h1, read_bindings rest hj.2 zs h2⟩
termination_by (sizeOf js, 1)
theorem read_varForm (j : Json.Json) (hj : GoodJson j) (e : Expr) (h : varForm j = .ok e) : e.Read := by
  unfold varForm at h
  split at h
  · rename_i p
    rw [GoodJson, GoodList] at hj
    exact read_path p hj.1 none readDefault_none e h
  · rename_i p d
    rw [GoodJson, GoodList, GoodList] at hj
    obtain ⟨v, h1, h⟩ := except_bind_ok.1 h
    exact read_path p hj.1 _ (readDefault_of hj.2.1 h1) e h
  · cases h
  · exact read_path j hj none readDefault_none e h
termination_by (sizeOf j, 3)
theorem read_path (j : Json.Json) (hj : GoodJson j) (d : Option Value) (hd : ReadDefault d) (e : Expr)
    (h : path j d = .ok e) : e.Read := by
  have ref {s : String} {r : VarRef} (h : VarRef.parse s = .ok r) : (Expr.var r d).Read :=
    ⟨by rw [VarRef.render_parse h, h], hd⟩
  match j, hj, h with
  | .str s, _, h =>
    rw [path] at h
    split at h
    · cases h; exact ref (by assumption)
    · cases h
  | .num q, _, h =>
    rw [path] at h
    split at h
    · split at h
      · cases h; exact ref (by assumption)
      · cases h
    · cases h
  | .obj fs, hj, h =>
    rw [path] at h
    obtain ⟨x, h1, rfl⟩ := except_map_ok.1 h
    exact ⟨read_expression (.obj fs) hj x h1, hd⟩
  | .arr items, hj, h =>
    rw [path] at h
    rw [GoodJson] at hj
    obtain ⟨xs, h1, rfl⟩ := except_map_ok.1 h
    exact ⟨read_elements items hj xs h1, hd⟩
  | .null, _, h => rw [path.eq_def] at h; cases h
  | .bool _, _, h => rw [path.eq_def] at h; cases h
termination_by (sizeOf j, 2)
end

theorem not_error {ε α : Type} {c : Prop} [Decidable c] {e : ε} {x : Except ε α} {a : α}
    (h : (if c then .error e else x) = .ok a) : x = .ok a := by
  split at h
  · cases h
  · exact h

theorem number_good {spent now : Nat} {cs rest : List Char} {q : Rat} (h : Json.number spent cs = .ok (q, rest, now)) :
    bitLength q.num ≤ maxIntegerBits ∧ natBits q.den ≤ maxIntegerBits := by
  have width {q' : Rat} {cs' : List Char} {total : Nat} (h : (if q'.den = 1 then
        if bitLength q'.num > maxIntegerBits then .error (.integerTooWide maxIntegerBits, total) else .ok (q', cs', total)
      else if bitLength q'.num > maxIntegerBits ∨ natBits q'.den > maxIntegerBits then
        .error (.rationalTooWide maxIntegerBits, total)
      else .ok (q', cs', total) : Except Json.Stop (Rat × List Char × Nat)) = .ok (q, rest, now)) :
      bitLength q.num ≤ maxIntegerBits ∧ natBits q.den ≤ maxIntegerBits := by
    split at h
    · rename_i hd
      split at h
      · cases h
      · cases h
        rw [hd]
        exact ⟨by omega, by decide +kernel⟩
    · split at h
      · cases h
      · cases h; omega
  unfold Json.number at h
  split at h
  split at h
  split at h
  split at h
  dsimp only at h
  exact width (not_error (not_error (not_error (not_error (not_error h)))))

/-- Every unit is a UTF-16 one. -/
def Small (us : List Nat) : Prop := ∀ u ∈ us, u < 0x10000

theorem small_cons {u : Nat} {us : List Nat} (hu : u < 0x10000) (h : Small us) : Small (u :: us) := by
  intro v hv
  cases hv with
  | head => exact hu
  | tail _ hv => exact h v hv

theorem hexVal_lt {c : Char} {n : Nat} (h : Json.hexVal c = some n) : n < 16 := by
  unfold Json.hexVal at h
  have le {a b : Char} (h : a ≤ b) : a.toNat ≤ b.toNat := h
  split at h
  · rename_i hc
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hc
    have := le hc.2; cases h
    simp at this ⊢; omega
  split at h
  · rename_i hc
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hc
    have := le hc.2; cases h
    simp at this ⊢; omega
  split at h
  · rename_i hc
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hc
    have := le hc.2; cases h
    simp at this ⊢; omega
  · cases h

theorem units_small (c : Char) : Small (Json.units c) := by
  have h : c.toNat < 0x110000 := by
    have := c.valid
    simp only [UInt32.isValidChar, Nat.isValidChar] at this
    show c.val.toNat < _; omega
  unfold Json.units
  dsimp only
  split
  · intro u hu; rw [List.mem_singleton] at hu; omega
  · intro u hu
    simp only [List.mem_cons, List.not_mem_nil, or_false] at hu
    omega

theorem stringUnits_small {cs rest : List Char} {acc us : List Nat} (ha : Small acc)
    (h : Json.stringUnits cs acc = .ok (us, rest)) : Small us := by
  have rev {us : List Nat} (h : Small us) : Small us.reverse := fun u hu => h u (List.mem_reverse.1 hu)
  fun_induction Json.stringUnits cs acc
  all_goals first | cases h; done | skip
  case case2 => cases h; exact rev ha
  case case11 ih =>
    rename_i hd hc hb ha'
    have := hexVal_lt hd; have := hexVal_lt hc; have := hexVal_lt hb; have := hexVal_lt ha'
    exact ih (small_cons (by omega) ha) h
  case case17 c _ _ _ _ _ _ ih =>
    refine ih (fun u hu => ?_) h
    rcases List.mem_append.1 hu with hu | hu
    · exact rev (units_small c) u hu
    · exact ha u hu
  all_goals
    rename_i ih
    exact ih (small_cons (by decide) ha) h

theorem toNat_ofNat {n : Nat} (h : n < 0xD800 ∨ 0xDFFF < n ∧ n < 0x110000) : (Char.ofNat n).toNat = n := by
  rw [Char.ofNat, dite_eq_left (show n.isValidChar from h)]
  simp [Char.ofNatAux, Char.toNat, UInt32.toNat]

/-- Text's units give the units back, so two member names of different units are different texts. -/
theorem fromUnits_units {us : List Nat} (hs : Small us) {cs : List Char} (h : Json.fromUnits us = some cs) :
    cs.flatMap Json.units = us := by
  fun_induction Json.fromUnits us generalizing cs
  all_goals first | cases h; done | skip
  case case1 => cases h; rfl
  case case2 u hu l rest hl ih =>
    obtain ⟨ds, h1, rfl⟩ := Option.map_eq_some_iff.1 h
    rw [List.flatMap_cons, ih (fun v hv => hs v (.tail _ (.tail _ hv))) h1, Json.units,
      toNat_ofNat (by omega)]
    dsimp only
    rw [ite_eq_right (by omega)]
    simp only [List.cons_append, List.nil_append, List.cons.injEq, and_true]
    omega
  case case6 u rest h1 h2 ih =>
    have hu := hs u (.head _)
    obtain ⟨ds, h1, rfl⟩ := Option.map_eq_some_iff.1 h
    rw [List.flatMap_cons, ih (fun v hv => hs v (.tail _ hv)) h1, Json.units, toNat_ofNat (by omega)]
    dsimp only
    rw [ite_eq_left (by omega)]; rfl

/-- An object's members, their names read as text. -/
theorem good_members : ∀ {l : List (List Nat × Json.Json)} {fs : List (String × Json.Json)},
    l.mapM (fun (k, x) => (Json.fromUnits k).map (fun s => (String.ofList s, x))) = some fs →
    (∀ e ∈ l, Small e.1 ∧ GoodJson e.2) → (l.map (·.1)).Nodup →
    ((fs.map (·.1)).Nodup ∧ GoodFields fs) ∧
      ∀ s ∈ fs.map (·.1), ∃ k ∈ l.map (·.1), Json.fromUnits k = some s.toList
  | [], fs, h, _, _ => by
    cases h; exact ⟨⟨.nil, trivial⟩, by simp⟩
  | (k, x) :: l, fs, h, hg, hd => by
    rw [List.mapM_cons] at h
    obtain ⟨f, h1, h⟩ := Option.bind_eq_some_iff.1 h
    obtain ⟨gs, h2, h⟩ := Option.bind_eq_some_iff.1 h
    cases h
    obtain ⟨s, h3, rfl⟩ := Option.map_eq_some_iff.1 h1
    rw [List.map_cons, List.nodup_cons] at hd
    obtain ⟨⟨h4, h5⟩, h6⟩ := good_members h2 (fun e he => hg e (.tail _ he)) hd.2
    refine ⟨⟨?_, (hg (k, x) (.head _)).2, h5⟩, ?_⟩
    · rw [List.map_cons, List.nodup_cons]
      refine ⟨fun hs => ?_, h4⟩
      obtain ⟨k', hk', h7⟩ := h6 _ hs
      rw [String.toList_ofList] at h7
      obtain ⟨e, he, rfl⟩ := List.mem_map.1 hk'
      have h8 := fromUnits_units (hg (k, x) (.head _)).1 h3
      rw [fromUnits_units (hg e (.tail _ he)).1 h7] at h8
      exact hd.1 (h8 ▸ hk')
    · intro t ht
      rw [List.map_cons] at ht
      cases ht with
      | head => exact ⟨k, .head _, by rw [String.toList_ofList]; exact h3⟩
      | tail _ ht => obtain ⟨k', hk', h7⟩ := h6 t ht; exact ⟨k', .tail _ hk', h7⟩

theorem goodList_iff : ∀ {xs : List Json.Json}, GoodList xs ↔ ∀ x ∈ xs, GoodJson x
  | [] => by simp [GoodList]
  | x :: xs => by simp [GoodList, goodList_iff (xs := xs)]

mutual
theorem value_good : ∀ (fuel depth spent : Nat) (cs : List Char) (j : Json.Json) (rest : List Char) (now : Nat),
    Json.value fuel depth spent cs = .ok (j, rest, now) → GoodJson j
  | 0, _, _, _, _, _, _, h => by rw [Json.value] at h; cases h
  | fuel + 1, depth, spent, cs, j, rest, now, h => by
    rw [Json.value.eq_def] at h
    dsimp only at h
    split at h
    · replace h := not_error h
      split at h
      · cases h; exact ⟨.nil, trivial⟩
      · exact members_good fuel _ _ _ [] [] j rest now rfl (by simp) .nil h
    · replace h := not_error h
      split at h
      · cases h; trivial
      · exact elements_good fuel _ _ _ [] j rest now (by simp) h
    · obtain ⟨⟨us, r⟩, _, h⟩ := except_bind_ok.1 h
      dsimp only at h
      split at h
      · cases h; trivial
      · cases h
    · cases h; trivial
    · cases h; trivial
    · cases h; trivial
    · split at h
      · obtain ⟨⟨q, r, n⟩, h1, h⟩ := except_bind_ok.1 h
        cases h; exact number_good h1
      · cases h
    · cases h
theorem elements_good : ∀ (fuel depth spent : Nat) (cs : List Char) (acc : List Json.Json) (j : Json.Json)
    (rest : List Char) (now : Nat), (∀ x ∈ acc, GoodJson x) →
    Json.elements fuel depth spent cs acc = .ok (j, rest, now) → GoodJson j
  | 0, _, _, _, _, _, _, _, _, h => by rw [Json.elements] at h; cases h
  | fuel + 1, depth, spent, cs, acc, j, rest, now, ha, h => by
    rw [Json.elements] at h
    obtain ⟨⟨v, r, n⟩, h1, h⟩ := except_bind_ok.1 h
    have hv := value_good fuel _ _ _ v r n h1
    have hacc : ∀ x ∈ v :: acc, GoodJson x := by
      intro x hx
      cases hx with
      | head => exact hv
      | tail _ hx => exact ha x hx
    dsimp only at h
    split at h
    · exact elements_good fuel _ _ _ _ j rest now hacc h
    · cases h
      exact goodList_iff.2 fun x hx => hacc x (List.mem_reverse.1 hx)
    · cases h
theorem members_good : ∀ (fuel depth spent : Nat) (cs : List Char) (seen : List (List Nat))
    (acc : List (List Nat × Json.Json)) (j : Json.Json) (rest : List Char) (now : Nat), seen = acc.map (·.1) →
    (∀ e ∈ acc, Small e.1 ∧ GoodJson e.2) → (acc.map (·.1)).Nodup →
    Json.members fuel depth spent cs seen acc = .ok (j, rest, now) → GoodJson j
  | 0, _, _, _, _, _, _, _, _, _, _, _, h => by rw [Json.members] at h; cases h
  | fuel + 1, depth, spent, cs, seen, acc, j, rest, now, hs, ha, hd, h => by
    rw [Json.members] at h
    split at h
    · obtain ⟨⟨key, afterKey⟩, h1, h⟩ := except_bind_ok.1 h
      have hk := stringUnits_small (by simp [Small]) (except_mapError_ok.1 h1)
      dsimp only at h
      split at h
      · cases h
      rename_i hseen
      split at h
      · obtain ⟨⟨v, r, n⟩, h2, h⟩ := except_bind_ok.1 h
        have hv := value_good fuel _ _ _ v r n h2
        have hacc : ∀ e ∈ (key, v) :: acc, Small e.1 ∧ GoodJson e.2 := by
          intro e he
          cases he with
          | head => exact ⟨hk, hv⟩
          | tail _ he => exact ha e he
        have hnew : (((key, v) :: acc).map (·.1)).Nodup := by
          rw [List.map_cons, List.nodup_cons]
          refine ⟨fun hm => hseen ?_, hd⟩
          rw [Json.seenKey, hs]; simpa using hm
        dsimp only at h
        split at h
        · exact members_good fuel _ _ _ _ _ j rest now (by rw [hs]; rfl) hacc hnew h
        · split at h
          · rename_i fs hfs
            cases h
            exact (good_members hfs (fun e he => hacc e (List.mem_reverse.1 he))
              (by rw [List.map_reverse]; exact (List.reverse_perm _).nodup_iff.2 hnew)).1
          · cases h
        · cases h
      · cases h
    · cases h
end

/-- A program read from text is one its canonical form can carry. -/
theorem read_of_readProgram {text : String} {e : Expr} (h : readProgram text = .ok e) :
    e.Read ∧ checkProgram e = .ok () := by
  unfold readProgram at h
  obtain ⟨⟨e', n⟩, h0, he⟩ : ∃ r, readProgramSpent text = .ok r ∧ r.1 = e := except_map_ok.1 (except_mapError_ok.1 h)
  clear h
  cases he
  unfold readProgramSpent at h0
  dsimp only at h0
  split at h0
  · rename_i r hr
    obtain ⟨⟨j, units⟩, h1, h⟩ := except_bind_ok.1 h0
    cases h1
    obtain ⟨x, h2, h⟩ := except_bind_ok.1 h
    obtain ⟨⟨⟩, h3, h⟩ := except_bind_ok.1 h
    cases h
    refine ⟨read_expression j ?_ _ (except_mapError_ok.1 h2), except_mapError_ok.1 h3⟩
    unfold Json.parseSpent at hr
    obtain ⟨⟨v, rest, spent⟩, h4, hr⟩ := except_bind_ok.1 (except_mapError_ok.1 hr)
    dsimp only at hr
    split at hr
    · cases hr; exact value_good _ _ _ _ _ _ _ h4
    · cases hr
  · cases h0

/-! ### The theorems -/

/-- A program an evaluation can be given: one read from text, or from any bytes that decode to a
value that reads as a program. That those bytes are the program's canonical ones follows from `Cbor.encode_decode` and
`canonicalForm_ofCanonical`. -/
inductive IsProgram (e : Expr) : Prop where
  | text (s : String) : readProgram s = .ok e → IsProgram e
  | cbor (bs : List UInt8) (v : Value) : Cbor.decode bs = .ok v → ofCanonical v = .ok e → IsProgram e

/-- **A program's canonical bytes give the program back**, whether it was read from text or from bytes. -/
theorem read_back {e : Expr} (h : IsProgram e) :
    Cbor.decode (Cbor.encode (canonicalForm e)) = .ok (canonicalForm e) ∧ ofCanonical (canonicalForm e) = .ok e := by
  cases h with
  | text s h =>
    obtain ⟨hr, hc⟩ := read_of_readProgram h
    obtain ⟨hw, hd, hl, ho⟩ := canonicalForm_of_read hr hc
    exact ⟨Cbor.decode_encode _ hw hd hl, ho⟩
  | cbor bs v hv h =>
    obtain ⟨rfl, hw, _⟩ := Cbor.encode_decode hv
    rw [canonicalForm_ofCanonical hw h]
    exact ⟨hv, h⟩

/-- **One identity, one program.** Two programs with one identity are the same program, or the two inputs hashed for
them are a collision of the hash function. -/
theorem identity_program (a : Crypto.Algorithm) {e f : Expr} (he : IsProgram e) (hf : IsProgram f)
    (h : identity a e = identity a f) :
    e = f ∨ Crypto.Collision a (Crypto.taggedPreimage a programTag (Cbor.encode (canonicalForm e)))
      (Crypto.taggedPreimage a programTag (Cbor.encode (canonicalForm f))) := by
  refine (identity_eq_or_collision a h).imp (fun hb => ?_) id
  obtain ⟨h1, h2⟩ := read_back he
  obtain ⟨h3, h4⟩ := read_back hf
  rw [hb, h3] at h1
  rw [← Except.ok.inj h1, h4] at h2
  exact (Except.ok.inj h2).symm

end Jlvm

#print axioms Jlvm.canonicalForm_ofCanonical
#print axioms Jlvm.read_back
#print axioms Jlvm.identity_program
