import Jlvm.InputTheorems

/-
What a name means is fixed by the program (jlvm.md section 4.1): a plain path reads the data and nothing else, and a
body that does not read a callback's names evaluates as if it stood outside the callback, whatever the element is.
The statements equate `Ev` computations, so they are about the value or the error, the gas and the steps together, at
every gas limit.
-/

namespace Jlvm

/-- Whether a path reads none of `names`. -/
def VarRef.avoids (names : List String) : VarRef → Bool
  | .data _ => true
  | .bound n _ => !names.contains n

/-- Whether what a computed path evaluates to reads none of `names`, by its form: an array gives a path of the data, and a
literal text is the path it spells. Any other form may compute the text of a `$name`. -/
def Node.pathAvoids (names : List String) : Node → Bool
  | .arrayOf _ => true
  | .const (.text t) => match VarRef.parse t with
    | .ok r => r.avoids names
    | .error _ => true
  | .const _ => true
  | _ => names.isEmpty

mutual
/-- Whether a node reads none of `names` as the scope around it binds them: a `let` and a callback inside it bind their
own, which their bodies may read. -/
def Node.avoids (names : List String) : Node → Bool
  | .const _ => true
  | .read ref _ => ref.avoids names
  | .readAt p _ => p.pathAvoids names && p.avoids names
  | .arrayOf ns | .strict _ ns | .logic _ ns | .lookup _ ns => avoidsAll names ns
  | .objectOf fs => avoidsFields names fs
  | .spread _ a => a.avoids names
  | .cond bs otherwise => avoidsBranches names bs && otherwise.avoids names
  | .each _ over body => over.avoids names && body.avoids (names.filter (!callbackNames.contains ·))
  | .quorum over body least =>
    over.avoids names && body.avoids (names.filter (!callbackNames.contains ·)) && avoidsOption names least
  | .fold over body init =>
    over.avoids names && body.avoids (names.filter (!reductionNames.contains ·)) && avoidsOption names init
  | .bind bs body => avoidsLet names bs && body.avoids (names.filter (!(bs.map (·.1)).contains ·))
def avoidsAll (names : List String) : List Node → Bool
  | [] => true
  | n :: ns => n.avoids names && avoidsAll names ns
def avoidsFields (names : List String) : List (String × Node) → Bool
  | [] => true
  | (_, n) :: fs => n.avoids names && avoidsFields names fs
def avoidsBranches (names : List String) : List (Node × Node) → Bool
  | [] => true
  | (c, t) :: bs => c.avoids names && t.avoids names && avoidsBranches names bs
def avoidsOption (names : List String) : Option Node → Bool
  | none => true
  | some n => n.avoids names
/-- A `let`'s bindings, each seeing those before it. -/
def avoidsLet (names : List String) : List (String × Node) → Bool
  | [] => true
  | (k, n) :: bs => n.avoids names && avoidsLet (names.filter (· != k)) bs
end

/-- Two scopes with the same data that bind every name but `names` alike. -/
def Agree (names : List String) (s t : Scope) : Prop :=
  s.data = t.data ∧ ∀ n, n ∉ names → Value.lookup s.bindings n = Value.lookup t.bindings n

/-- Binding a name alike in both scopes leaves one name fewer to differ in. -/
theorem Agree.push {names less : List String} {s t : Scope} (h : Agree names s t) (k : String) (v : Value)
    (hl : ∀ n ∈ names, n ≠ k → n ∈ less) :
    Agree less { s with bindings := (k, v) :: s.bindings } { t with bindings := (k, v) :: t.bindings } := by
  refine ⟨h.1, fun n hn => ?_⟩
  simp only [Value.lookup, List.find?_cons]
  split
  · rfl
  · rename_i hk
    exact h.2 n fun hm => hn (hl n hm fun e => by simp [e] at hk)

theorem mem_drop {names bound : List String} {n : String} (h : n ∈ names) (hb : n ∉ bound) :
    n ∈ names.filter (!bound.contains ·) := by
  simp [h, hb]

theorem Agree.onElement {names : List String} {s t : Scope} (h : Agree names s t) (x : Value) (i : Nat) :
    Agree (names.filter (!callbackNames.contains ·)) (s.onElement x i) (t.onElement x i) :=
  (h.push (less := names.filter (· != "index")) "index" _ (by simp +contextual)).push "current" _
    (by simp +contextual [callbackNames])

theorem Agree.onReduction {names : List String} {s t : Scope} (h : Agree names s t) (x : Value) (i : Nat) (acc : Value) :
    Agree (names.filter (!reductionNames.contains ·)) (s.onReduction x i acc) (t.onReduction x i acc) :=
  ((h.push (less := names.filter (· != "accumulator")) "accumulator" acc (by simp +contextual)).push
    (less := names.filter (fun n => n != "accumulator" && n != "index")) "index" _ (by simp +contextual)).push
    "current" _ (by simp +contextual [reductionNames, callbackNames])

theorem lookupRef_data (p : List String) (d : Option Value) {s t : Scope} (h : s.data = t.data) :
    lookupRef (.data p) d s = lookupRef (.data p) d t := by
  simp only [lookupRef, h]

theorem read_agree {names : List String} {s t : Scope} (h : Agree names s t) {r : VarRef} (d : Option Value)
    (hr : r.avoids names = true) : read r d s = read r d t := by
  cases r with
  | data p => simp only [read, lookupRef, h.1]
  | bound n p =>
    have hn : n ∉ names := by simpa [VarRef.avoids] using hr
    simp only [read, lookupRef, h.2 n hn]

theorem bind_congr {α β : Type} (x : Ev α) {f g : α → Ev β} (h : ∀ a, f a = g a) : (x >>= f) = (x >>= g) :=
  congrArg _ (funext h)

/-! ### Callbacks: the loops, given that the body evaluates alike -/

theorem iterate_agree (op : EachOp) (body : Node) (s t : Scope)
    (h : ∀ x i, eval body (s.onElement x i) = eval body (t.onElement x i)) (vs : List Value) :
    ∀ i nonEmpty weight kept, iterate op body s vs i nonEmpty weight kept = iterate op body t vs i nonEmpty weight kept := by
  induction vs with
  | nil => intros; cases op <;> simp only [iterate]
  | cons x vs ih => intros; cases op <;> simp only [iterate, h, ih]

theorem quorum_agree (body : Node) (s t : Scope)
    (h : ∀ x i, eval body (s.onElement x i) = eval body (t.onElement x i)) (vs : List Value) :
    ∀ i least held, quorum body s vs i least held = quorum body t vs i least held := by
  induction vs with
  | nil => intros; rw [quorum, quorum]
  | cons x vs ih => intros; rw [quorum, quorum]; simp only [h, ih]

theorem reduce_agree (body : Node) (s t : Scope)
    (h : ∀ x i acc, eval body (s.onReduction x i acc) = eval body (t.onReduction x i acc)) (vs : List Value) :
    ∀ i acc, reduce body s vs i acc = reduce body t vs i acc := by
  induction vs with
  | nil => intros; rw [reduce, reduce]
  | cons x vs ih => intros; rw [reduce, reduce]; simp only [h, ih]

/-! ### The evaluator -/

/-- A computed path, given that the path itself evaluates alike. -/
theorem readAt_agree {names : List String} {s t : Scope} (h : Agree names s t) (p : Node) (d : Option Value)
    (hp : p.pathAvoids names = true) (he : eval p s = eval p t) : eval (.readAt p d) s = eval (.readAt p d) t := by
  rw [eval, eval, he]
  unfold Node.pathAvoids at hp
  split at hp
  · rename_i items
    rw [eval]
    simp only [bind_assoc]
    refine bind_congr _ fun _ => ?_
    refine bind_congr _ fun vs => ?_
    unfold bounded
    split
    · rfl
    split
    · rfl
    · simp only [liftE, lookupRef_data _ d h.1]
      rfl
  · rename_i text
    rw [eval]
    simp only [bind_assoc]
    refine bind_congr _ fun _ => ?_
    show (do charge _; _) = (do charge _; _)
    refine bind_congr _ fun _ => ?_
    split at hp
    · rename_i r hr
      simp only [hr, read_agree h d hp]
    · rename_i e hr
      simp only [hr]
  · rename_i v hv
    rw [eval]
    simp only [bind_assoc]
    refine bind_congr _ fun _ => ?_
    cases v with
    | text x => exact absurd rfl (hv x)
    | arr ss => show (do let _ ← gasLeft; _) = (do let _ ← gasLeft; _); simp only [lookupRef_data _ d h.1]
    | _ => rfl
  · have hn : names = [] := by simpa using hp
    have hr : ∀ r, read r d s = read r d t := fun r => read_agree h d (by subst hn; cases r <;> rfl)
    simp only [hr, lookupRef_data _ d h.1]

mutual
/-- **A node depends on nothing but the data and the names it reads**: in scopes that agree on both it is one
computation, with the same value or error, gas and steps. -/
theorem eval_agree (n : Node) {names : List String} {s t : Scope} (h : Agree names s t) (ha : n.avoids names = true) :
    eval n s = eval n t := by
  match n with
  | .const v => rw [eval, eval]
  | .read r d => rw [eval, eval]; exact read_agree h d (by simpa [Node.avoids] using ha)
  | .readAt p d =>
    simp only [Node.avoids, Bool.and_eq_true] at ha
    exact readAt_agree h p d ha.1 (eval_agree p h ha.2)
  | .arrayOf ns => rw [eval, eval, evalAll_agree ns h (by simpa [Node.avoids] using ha)]
  | .objectOf fs => rw [eval, eval, evalFields_agree fs h (by simpa [Node.avoids] using ha)]
  | .strict op ns => rw [eval, eval, evalAll_agree ns h (by simpa [Node.avoids] using ha)]
  | .lookup op ns => rw [eval, eval, evalAll_agree ns h (by simpa [Node.avoids] using ha), h.1]
  | .spread op a => rw [eval, eval, eval_agree a h (by simpa [Node.avoids] using ha)]
  | .cond bs o =>
    simp only [Node.avoids, Bool.and_eq_true] at ha
    rw [eval, eval, cond_agree bs o h ha.1 (eval_agree o h ha.2)]
  | .logic op ns => rw [eval, eval, logic_agree op ns h (by simpa [Node.avoids] using ha)]
  | .each op over body =>
    simp only [Node.avoids, Bool.and_eq_true] at ha
    rw [eval, eval, eval_agree over h ha.1]
    simp only [iterate_agree op body s t fun x i => eval_agree body (h.onElement x i) ha.2]
  | .bind bs body =>
    simp only [Node.avoids, Bool.and_eq_true] at ha
    rw [eval, eval, bind_agree bs body h ha.1 fun s' t' h' => eval_agree body h' ha.2]
  | .quorum over body none =>
    simp only [Node.avoids, avoidsOption, Bool.and_eq_true] at ha
    have hb := quorum_agree body s t fun x i => eval_agree body (h.onElement x i) ha.1.2
    rw [eval, eval, eval_agree over h ha.1.1]
    simp only [hb]
  | .quorum over body (some m) =>
    simp only [Node.avoids, avoidsOption, Bool.and_eq_true] at ha
    have hb := quorum_agree body s t fun x i => eval_agree body (h.onElement x i) ha.1.2
    rw [eval, eval, eval_agree over h ha.1.1]
    simp only [hb, eval_agree m h ha.2]
  | .fold over body none =>
    simp only [Node.avoids, avoidsOption, Bool.and_eq_true] at ha
    have hb := reduce_agree body s t fun x i acc => eval_agree body (h.onReduction x i acc) ha.1.2
    rw [eval, eval, eval_agree over h ha.1.1]
    simp only [hb]
  | .fold over body (some m) =>
    simp only [Node.avoids, avoidsOption, Bool.and_eq_true] at ha
    have hb := reduce_agree body s t fun x i acc => eval_agree body (h.onReduction x i acc) ha.1.2
    rw [eval, eval, eval_agree over h ha.1.1]
    simp only [hb, eval_agree m h ha.2]
termination_by sizeOf n
theorem evalAll_agree (ns : List Node) {names : List String} {s t : Scope} (h : Agree names s t)
    (ha : avoidsAll names ns = true) : evalAll ns s = evalAll ns t := by
  match ns with
  | [] => rw [evalAll, evalAll]
  | n :: ns =>
    simp only [avoidsAll, Bool.and_eq_true] at ha
    rw [evalAll, evalAll, eval_agree n h ha.1, evalAll_agree ns h ha.2]
termination_by sizeOf ns
theorem evalFields_agree (fs : List (String × Node)) {names : List String} {s t : Scope} (h : Agree names s t)
    (ha : avoidsFields names fs = true) : evalFields fs s = evalFields fs t := by
  match fs with
  | [] => rw [evalFields, evalFields]
  | (k, n) :: fs =>
    simp only [avoidsFields, Bool.and_eq_true] at ha
    rw [evalFields, evalFields, eval_agree n h ha.1, evalFields_agree fs h ha.2]
termination_by sizeOf fs
theorem cond_agree (bs : List (Node × Node)) (o : Node) {names : List String} {s t : Scope} (h : Agree names s t)
    (ha : avoidsBranches names bs = true) (ho : eval o s = eval o t) : cond bs o s = cond bs o t := by
  match bs with
  | [] => rw [cond, cond, ho]
  | (c, x) :: bs =>
    simp only [avoidsBranches, Bool.and_eq_true] at ha
    rw [cond, cond, eval_agree c h ha.1.1, eval_agree x h ha.1.2, cond_agree bs o h ha.2 ho]
termination_by sizeOf bs
theorem logic_agree (op : LogicOp) (ns : List Node) {names : List String} {s t : Scope} (h : Agree names s t)
    (ha : avoidsAll names ns = true) : logic op ns s = logic op ns t := by
  match ns with
  | [] => cases op <;> simp only [logic]
  | n :: ns =>
    simp only [avoidsAll, Bool.and_eq_true] at ha
    have hn := eval_agree n h ha.1
    have hs := logic_agree op ns h ha.2
    cases op <;> simp only [logic, hn, hs]
termination_by sizeOf ns
theorem bind_agree (bs : List (String × Node)) (body : Node) {names : List String} {s t : Scope} (h : Agree names s t)
    (ha : avoidsLet names bs = true)
    (hb : ∀ s' t', Agree (names.filter (!(bs.map (·.1)).contains ·)) s' t' → eval body s' = eval body t') :
    bind bs body s = bind bs body t := by
  match bs with
  | [] =>
    have hf : names.filter (!(([] : List (String × Node)).map (·.1)).contains ·) = names := by simp
    rw [bind, bind]; exact hb s t (hf.symm ▸ h)
  | (k, n) :: bs =>
    simp only [avoidsLet, Bool.and_eq_true] at ha
    rw [bind, bind, eval_agree n h ha.1]
    refine bind_congr _ fun v => ?_
    refine bind_agree bs body (h.push k v (by simp +contextual)) ha.2 fun s' t' h' => hb s' t' ?_
    have he : (names.filter (· != k)).filter (!(bs.map (·.1)).contains ·) =
        names.filter (!(((k, n) :: bs).map (·.1)).contains ·) := by
      rw [List.filter_filter]; congr 1; funext x; simp [Bool.and_comm, bne]
    exact he ▸ h'
termination_by sizeOf bs
end

/-- **A plain path reads the data.** Whatever is bound around it, a callback's element included, a plain path is the
computation it is with nothing bound: its value and its gas are the data's and the path's alone. -/
theorem plain_path_reads_data (p : List String) (d : Option Value) (sc : Scope) :
    eval (.read (.data p) d) sc = eval (.read (.data p) d) ⟨sc.data, []⟩ := by
  rw [eval, eval]; simp only [read, lookupRef]

theorem agree_onElement (sc : Scope) (x : Value) (i : Nat) : Agree callbackNames (sc.onElement x i) sc := by
  refine ⟨rfl, fun n hn => ?_⟩
  simp only [callbackNames, List.mem_cons, List.not_mem_nil, or_false, not_or] at hn
  simp [Scope.onElement, Value.lookup, Ne.symm hn.1, Ne.symm hn.2]

theorem agree_onReduction (sc : Scope) (x : Value) (i : Nat) (acc : Value) :
    Agree reductionNames (sc.onReduction x i acc) sc := by
  refine ⟨rfl, fun n hn => ?_⟩
  simp only [reductionNames, callbackNames, List.cons_append, List.nil_append, List.mem_cons, List.not_mem_nil, or_false,
    not_or] at hn
  simp [Scope.onReduction, Value.lookup, Ne.symm hn.1, Ne.symm hn.2.1, Ne.symm hn.2.2]

/-- **An element decides nothing a body does not read of it.** A callback's body that reads neither `$current` nor
`$index` is, on every element, the computation it is outside the callback: the same value or error, at the same gas. -/
theorem body_ignores_element (body : Node) (h : body.avoids callbackNames = true) (sc : Scope) (x : Value) (i : Nat) :
    eval body (sc.onElement x i) = eval body sc :=
  eval_agree body (agree_onElement sc x i) h

/-- `body_ignores_element` for `reduce`, whose body reads no `$accumulator` either. -/
theorem body_ignores_reduction (body : Node) (h : body.avoids reductionNames = true) (sc : Scope) (x : Value) (i : Nat)
    (acc : Value) : eval body (sc.onReduction x i acc) = eval body sc :=
  eval_agree body (agree_onReduction sc x i acc) h

/- What `avoids` takes and refuses: plain paths and exact segments, whatever they spell, a `$name` that is not a
callback's, and an inner callback's own names; not a callback's name, written or quoted, nor a path computed as text,
which may spell one. -/
#guard
  let avoids (text : String) : Option Bool := (parseProgram text).toOption.map (·.avoids callbackNames)
  ["{\"<=\":[{\"var\":\"amount\"},{\"var\":\"limit\"}]}", "{\"var\":[[\"$current\"]]}", "{\"var\":\"$limit\"}",
    "{\"var\":{\"literal\":\"current\"}}", "{\"map\":[{\"var\":\"a\"},{\"var\":\"$current\"}]}",
    "{\"let\":[[[\"current\",1]],{\"var\":\"$current\"}]}"].all (avoids · == some true) &&
  ["{\"var\":\"$current.limit\"}", "{\"var\":{\"literal\":\"$index\"}}", "{\"var\":{\"cat\":[\"a\"]}}",
    "{\"map\":[{\"var\":\"$current\"},1]}", "{\"let\":[[[\"a\",{\"var\":\"$index\"}]],1]}"].all (avoids · == some false)

/- An element that has the key a plain path names changes neither the value nor the gas, but for its own bytes. -/
#guard
  let program := "{\"filter\":[{\"var\":\"orders\"},{\"<=\":[{\"var\":\"$current.amount\"},{\"var\":\"limit\"}]}]}"
  let run (order : String) := evaluateText program ("{\"limit\":5,\"orders\":[" ++ order ++ "]}") [] (2 ^ 24)
  (run "{\"amount\":9,\"limit\":9}").result matches .ok (.arr []) &&
    (run "{\"amount\":9,\"other\":9}").result matches .ok (.arr []) &&
    (run "{\"amount\":9,\"limit\":9}").gasUsed == (run "{\"amount\":9,\"other\":9}").gasUsed

end Jlvm

#print axioms Jlvm.eval_agree
#print axioms Jlvm.plain_path_reads_data
#print axioms Jlvm.body_ignores_element
#print axioms Jlvm.body_ignores_reduction
