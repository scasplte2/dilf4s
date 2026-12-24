import Jlvm.NameTheorems

/-
Which binding a name reads is fixed by the program (jlvm.md section 4.1). `Node.resolve` replaces every name of a program
by the slot of the binding it reads, counted outwards from the innermost, from the program and the names of the host's
bindings alone. `Slotted.run` runs the result, which has no names left to look up. `eval_resolve` proves the two
evaluations one computation, whatever the data, the bindings' values and the elements are.
-/

namespace Jlvm

/-- A program whose names are resolved: a binding is read by its slot. A read and a `let` keep the counts their names
cost. -/
inductive Slotted where
  | const (v : Value)
  | data (path : List String) (dflt : Option Value)
  | slot (index : Nat) (segments : Nat) (path : List String) (dflt : Option Value)
  | unbound (name : String) (segments : Nat) (dflt : Option Value)
  | readAt (path : Slotted) (dflt : Option Value)
  | arrayOf (items : List Slotted)
  | objectOf (fields : List (String × Slotted))
  | strict (op : StrictOp) (args : List Slotted)
  | spread (op : StrictOp) (arg : Slotted)
  | cond (branches : List (Slotted × Slotted)) (otherwise : Slotted)
  | logic (op : LogicOp) (args : List Slotted)
  | each (op : EachOp) (over body : Slotted)
  | bind (segments : Nat) (bindings : List Slotted) (body : Slotted)
  | quorum (over body : Slotted) (least : Option Slotted)
  | fold (over body : Slotted) (init : Option Slotted)
  | lookup (op : LookupOp) (args : List Slotted)

/-- A path to the binding of `n`, among the names in scope, innermost first. -/
def resolveName (names : List String) (n : String) (p : List String) (d : Option Value) : Slotted :=
  match names.idxOf? n with
  | some i => .slot i (segmentCount n + pathCount p) p d
  | none => .unbound n (segmentCount n + pathCount p) d

mutual
/-- A node with its names resolved, given the names in scope, innermost first. -/
def Node.resolve (names : List String) : Node → Slotted
  | .const v => .const v
  | .read (.data p) d => .data p d
  | .read (.bound n p) d => resolveName names n p d
  | .readAt p d => .readAt (p.resolve names) d
  | .arrayOf ns => .arrayOf (resolveAll names ns)
  | .objectOf fs => .objectOf (resolveFields names fs)
  | .strict op ns => .strict op (resolveAll names ns)
  | .spread op a => .spread op (a.resolve names)
  | .cond bs o => .cond (resolveBranches names bs) (o.resolve names)
  | .logic op ns => .logic op (resolveAll names ns)
  | .each op over body => .each op (over.resolve names) (body.resolve (callbackNames ++ names))
  | .bind bs body =>
    .bind (bs.map (fun b => segmentCount b.1)).sum (resolveLet names bs)
      (body.resolve ((bs.map (·.1)).reverse ++ names))
  | .quorum over body least =>
    .quorum (over.resolve names) (body.resolve (callbackNames ++ names)) (resolveOption names least)
  | .fold over body init =>
    .fold (over.resolve names) (body.resolve (reductionNames ++ names)) (resolveOption names init)
  | .lookup op ns => .lookup op (resolveAll names ns)
def resolveAll (names : List String) : List Node → List Slotted
  | [] => []
  | n :: ns => n.resolve names :: resolveAll names ns
def resolveFields (names : List String) : List (String × Node) → List (String × Slotted)
  | [] => []
  | (k, n) :: fs => (k, n.resolve names) :: resolveFields names fs
def resolveBranches (names : List String) : List (Node × Node) → List (Slotted × Slotted)
  | [] => []
  | (c, t) :: bs => (c.resolve names, t.resolve names) :: resolveBranches names bs
def resolveOption (names : List String) : Option Node → Option Slotted
  | none => none
  | some n => some (n.resolve names)
/-- A `let`'s bindings, each seeing those before it. -/
def resolveLet (names : List String) : List (String × Node) → List Slotted
  | [] => []
  | (k, n) :: bs => n.resolve names :: resolveLet (k :: names) bs
end

/-- The value a path leads to, or the default for a null. -/
def readFrom (v : Value) (p : List String) (d : Option Value) : Ev Value := do
  let w ← walk v p
  Ev.pure (if w = .null then d.getD .null else w)

mutual
/-- Runs a resolved program against the data and the values bound, innermost first: `eval` without a name. -/
def Slotted.run (data : Value) (n : Slotted) (vals : List Value) : Ev Value :=
  match n with
  | .const v => do
    chargeStep literalGas (by decide)
    Ev.pure v
  | .data p d => do
    chargeStep (readCost (pathCount p)) (readCost_ge _)
    readFrom data p d
  | .slot i segments p d => do
    chargeStep (readCost segments) (readCost_ge _)
    readFrom (vals.getD i .null) p d
  | .unbound n segments d => do
    chargeStep (readCost segments) (readCost_ge _)
    match d with
    | some d => Ev.pure d
    | none => fail (.malformed (.unboundBinding (.of n)))
  | .readAt p d => do
    let pv ← p.run data vals
    match pv with
    | .text t => do
      charge (gasMul splitPerUnit (Value.text t).weight)
      match computedPath t with
      | .ok p => do
        chargeStep (readCost (pathCount p)) (readCost_ge _)
        readFrom data p d
      | .error e => fail (.domain .var (.computedPath e))
    | .arr ss => do
      let left ← gasLeft
      chargeStep (within left (fun s => gasMul perPathSegment (segCountOf s)) ss (readCost 0))
        (within_ge _ _ _ _ (readCost_ge _))
      let p ← liftE (ss.mapM segment)
      readFrom data p d
    | v => fail (.type .var (.expected [.text, .array] (.of v) .path))
  | .arrayOf items => do
    chargeStep (gasAdd literalGas (gasMul elementGas items.length)) (le_gasAdd _ _ (by decide))
    let vs ← runAll data items vals
    liftE (bounded .arrayLiteral (.arr vs))
  | .objectOf fields => do
    chargeStep (gasAdd literalGas (gasMul elementGas fields.length)) (le_gasAdd _ _ (by decide))
    let vs ← runFields data fields vals
    liftE (bounded .objectLiteral (Value.mapOf vs))
  | .strict op args => do
    chargeStep op.base op.base_ge
    let vs ← runAll data args vals
    charge (sized op vs)
    operate op vs
  | .lookup op args => do
    chargeStep op.base op.base_ge
    lookUp op (← runAll data args vals) data
  | .spread op a => do
    chargeStep op.base op.base_ge
    let v ← a.run data vals
    match v with
    | .arr vs => do
      charge (gasMul elementGas vs.length)
      let left ← gasLeft
      charge (sizedWithin op vs left)
      operate op vs
    | v => liftE (wrongKind op.op [.array] v .spread)
  | .cond branches otherwise => do
    chargeStep ifBase (by decide)
    runCond data branches otherwise vals
  | .logic op args => do
    chargeStep op.base op.base_ge
    runLogic data op args vals
  | .each op over body => do
    chargeStep op.base op.base_ge
    let vs ← collected op.op (perElement op) (← over.run data vals)
    iterate op (fun x i => body.run data (x :: .num (i : Int) :: vals)) vs 0 (!vs.isEmpty) 1 []
  | .bind segments bindings body => do
    chargeStep (gasAdd letBase (gasMul elementGas segments)) (le_gasAdd _ _ (by decide))
    runLet data bindings body vals
  | .quorum over body least => do
    chargeStep someBase (by decide)
    let vs ← collected .«some» somePerElement (← over.run data vals)
    match least with
    | none => quorum (fun x i => body.run data (x :: .num (i : Int) :: vals)) vs 0 1 0
    | some m => do
      let n ← liftE (integral .«some» (← m.run data vals))
      quorum (fun x i => body.run data (x :: .num (i : Int) :: vals)) vs 0 n.toNat 0
  | .fold over body init => do
    chargeStep reduceBase (by decide)
    let vs ← collected .reduce reducePerElement (← over.run data vals)
    match init with
    | some i => do
      let acc ← i.run data vals
      reduce (fun x i acc => body.run data (x :: .num (i : Int) :: acc :: vals)) vs 0 acc
    | none =>
      match vs with
      | [] => Ev.pure .null
      | first :: rest => reduce (fun x i acc => body.run data (x :: .num (i : Int) :: acc :: vals)) rest 1 first
termination_by sizeOf n
def runAll (data : Value) (ns : List Slotted) (vals : List Value) : Ev (List Value) :=
  match ns with
  | [] => Ev.pure []
  | x :: xs => do
    let v ← x.run data vals
    let vs ← runAll data xs vals
    Ev.pure (v :: vs)
termination_by sizeOf ns
def runFields (data : Value) (fs : List (String × Slotted)) (vals : List Value) : Ev (List (String × Value)) :=
  match fs with
  | [] => Ev.pure []
  | (k, x) :: rest => do
    let v ← x.run data vals
    let vs ← runFields data rest vals
    Ev.pure ((k, v) :: vs)
termination_by sizeOf fs
def runCond (data : Value) (bs : List (Slotted × Slotted)) (otherwise : Slotted) (vals : List Value) : Ev Value :=
  match bs with
  | (c, t) :: rest => do
    charge elementGas
    let v ← c.run data vals
    if v.truthy then t.run data vals else runCond data rest otherwise vals
  | [] => otherwise.run data vals
termination_by sizeOf bs + sizeOf otherwise
def runLogic (data : Value) (op : LogicOp) (args : List Slotted) (vals : List Value) : Ev Value :=
  match args with
  | [] => Ev.pure (match op with
    | .and => .bool true
    | .or => .bool false
    | .«default» => .null)
  | x :: rest => do
    let v ← x.run data vals
    let (decisive, last) := match op with
      | .and => (!v.truthy, rest.isEmpty)
      | .or => (v.truthy, rest.isEmpty)
      | .«default» => (v.truthy, false)
    if decisive || last then Ev.pure v else runLogic data op rest vals
termination_by sizeOf args
def runLet (data : Value) (bs : List Slotted) (body : Slotted) (vals : List Value) : Ev Value :=
  match bs with
  | x :: rest => do
    let v ← x.run data vals
    runLet data rest body (v :: vals)
  | [] => body.run data vals
termination_by sizeOf bs + sizeOf body
end

/-! ### The two evaluations are one -/

/-- The names bound in a scope, and their values, innermost first. -/
def Scope.names (sc : Scope) : List String := sc.bindings.map (·.1)
def Scope.vals (sc : Scope) : List Value := sc.bindings.map (·.2)

/-- What a name is bound to is the value in the slot its name has among the names in scope. -/
theorem lookup_slot (bs : List (String × Value)) (n : String) :
    Value.lookup bs n = ((bs.map (·.1)).idxOf? n).map ((bs.map (·.2)).getD · .null) := by
  induction bs with
  | nil => rfl
  | cons b bs ih =>
    obtain ⟨k, v⟩ := b
    simp only [Value.lookup] at ih ⊢
    simp only [List.find?_cons, List.map_cons, List.idxOf?_cons]
    by_cases hk : (k == n) = true
    · simp [hk]
    · simp only [hk]
      simp only [Bool.not_eq_true] at hk
      simp only [Bool.false_eq_true, ite_false, ih, Option.map_map]
      cases (bs.map (·.1)).idxOf? n <;> simp

theorem resolveAll_length (names : List String) (ns : List Node) : (resolveAll names ns).length = ns.length := by
  induction ns <;> simp_all [resolveAll]

theorem resolveFields_length (names : List String) (fs : List (String × Node)) :
    (resolveFields names fs).length = fs.length := by
  induction fs with
  | nil => rfl
  | cons f fs ih => simp [resolveFields, ih]

theorem resolveAll_isEmpty (names : List String) (ns : List Node) : (resolveAll names ns).isEmpty = ns.isEmpty := by
  cases ns <;> rfl

theorem read_slot (r : VarRef) (d : Option Value) (sc : Scope) :
    read r d sc = ((Node.read r d).resolve sc.names).run sc.data sc.vals := by
  cases r with
  | data p => rw [Node.resolve, Slotted.run]; rfl
  | bound n p =>
    rw [Node.resolve, resolveName]
    simp only [read, lookupRef, readCharge, lookup_slot]
    show _ = Slotted.run _ (match (sc.bindings.map (·.1)).idxOf? n with | some i => _ | none => _) _
    cases (sc.bindings.map (·.1)).idxOf? n with
    | some i => simp only [Option.map_some, Slotted.run]; rfl
    | none => cases d <;> simp only [Option.map_none] <;> rw [Slotted.run]

mutual
/-- **Which binding a name reads is fixed by the program.** Evaluating a node in any scope is running it with its names
resolved to slots, which takes the program and the names in scope alone: no value of the data, of a binding or of an
element has a part in it. The two are one computation, with the same value or error, gas and steps. -/
theorem eval_resolve (n : Node) (sc : Scope) : eval n sc = (n.resolve sc.names).run sc.data sc.vals := by
  match n with
  | .const v => rw [eval, Node.resolve, Slotted.run]
  | .read r d => rw [eval, read_slot]
  | .readAt p d => rw [eval, Node.resolve, Slotted.run, eval_resolve p]; rfl
  | .arrayOf ns => rw [eval, Node.resolve, Slotted.run, evalAll_resolve ns]; simp only [resolveAll_length]
  | .objectOf fs => rw [eval, Node.resolve, Slotted.run, evalFields_resolve fs]; simp only [resolveFields_length]
  | .strict op ns => rw [eval, Node.resolve, Slotted.run, evalAll_resolve ns]
  | .lookup op ns => rw [eval, Node.resolve, Slotted.run, evalAll_resolve ns]
  | .spread op a => rw [eval, Node.resolve, Slotted.run, eval_resolve a]; rfl
  | .cond bs o => rw [eval, Node.resolve, Slotted.run, cond_resolve bs o sc (eval_resolve o sc)]
  | .logic op ns => rw [eval, Node.resolve, Slotted.run, logic_resolve op ns]
  | .each op over body =>
    have hb := fun x i => eval_resolve body (sc.onElement x i)
    rw [eval, Node.resolve, Slotted.run, eval_resolve over]
    simp only [hb]; rfl
  | .bind bs body =>
    rw [eval, Node.resolve, Slotted.run, bind_resolve bs body sc fun s => eval_resolve body s]; rfl
  | .quorum over body none =>
    have hb := fun x i => eval_resolve body (sc.onElement x i)
    rw [eval, Node.resolve, Slotted.run, eval_resolve over]
    simp only [hb, resolveOption]; rfl
  | .quorum over body (some m) =>
    have hb := fun x i => eval_resolve body (sc.onElement x i)
    rw [eval, Node.resolve, Slotted.run, eval_resolve over]
    simp only [hb, eval_resolve m, resolveOption]; rfl
  | .fold over body none =>
    have hb := fun x i acc => eval_resolve body (sc.onReduction x i acc)
    rw [eval, Node.resolve, Slotted.run, eval_resolve over]
    simp only [hb, resolveOption]; rfl
  | .fold over body (some m) =>
    have hb := fun x i acc => eval_resolve body (sc.onReduction x i acc)
    rw [eval, Node.resolve, Slotted.run, eval_resolve over]
    simp only [hb, eval_resolve m, resolveOption]; rfl
termination_by sizeOf n
theorem evalAll_resolve (ns : List Node) (sc : Scope) :
    evalAll ns sc = runAll sc.data (resolveAll sc.names ns) sc.vals := by
  match ns with
  | [] => rw [evalAll, resolveAll, runAll]
  | n :: ns => rw [evalAll, resolveAll, runAll, eval_resolve n, evalAll_resolve ns]
termination_by sizeOf ns
theorem evalFields_resolve (fs : List (String × Node)) (sc : Scope) :
    evalFields fs sc = runFields sc.data (resolveFields sc.names fs) sc.vals := by
  match fs with
  | [] => rw [evalFields, resolveFields, runFields]
  | (k, n) :: fs => rw [evalFields, resolveFields, runFields, eval_resolve n, evalFields_resolve fs]
termination_by sizeOf fs
theorem cond_resolve (bs : List (Node × Node)) (o : Node) (sc : Scope)
    (ho : eval o sc = (o.resolve sc.names).run sc.data sc.vals) :
    cond bs o sc = runCond sc.data (resolveBranches sc.names bs) (o.resolve sc.names) sc.vals := by
  match bs with
  | [] => rw [cond, resolveBranches, runCond, ho]
  | (c, t) :: bs => rw [cond, resolveBranches, runCond, eval_resolve c, eval_resolve t, cond_resolve bs o sc ho]
termination_by sizeOf bs
theorem logic_resolve (op : LogicOp) (ns : List Node) (sc : Scope) :
    logic op ns sc = runLogic sc.data op (resolveAll sc.names ns) sc.vals := by
  match ns with
  | [] => rw [resolveAll]; cases op <;> simp only [logic, runLogic]
  | n :: ns =>
    rw [resolveAll]
    have hn := eval_resolve n sc
    have hs := logic_resolve op ns sc
    cases op <;> simp only [logic, runLogic, hn, hs, resolveAll_isEmpty]
termination_by sizeOf ns
theorem bind_resolve (bs : List (String × Node)) (body : Node) (sc : Scope)
    (hb : ∀ s, eval body s = (body.resolve s.names).run s.data s.vals) :
    bind bs body sc =
      runLet sc.data (resolveLet sc.names bs) (body.resolve ((bs.map (·.1)).reverse ++ sc.names)) sc.vals := by
  match bs with
  | [] => rw [bind, resolveLet, runLet, hb]; rfl
  | (k, n) :: bs =>
    rw [bind, resolveLet, runLet, eval_resolve n]
    refine bind_congr _ fun v => ?_
    rw [bind_resolve bs body _ hb, List.map_cons, List.reverse_cons, List.append_assoc]
    rfl
termination_by sizeOf bs
end

/- In `{"map": [over, {"map": [{"var": "$current"}, body]}]}` with a host's `x`, the inner collection is the outer
element, and in the body `$current` is slot 0, the inner element, and `$x` slot 4, past both callbacks' names. -/
#guard
  let nested (body : String) :=
    "{\"map\":[{\"var\":\"a\"},{\"map\":[{\"var\":\"$current\"},{\"var\":\"" ++ body ++ "\"}]}]}"
  let resolved (body : String) : Option Slotted := (parseProgram (nested body)).toOption.map (·.resolve ["x"])
  resolved "$current" matches some (.each .map (.data ["a"] none) (.each .map (.slot 0 1 [] none) (.slot 0 1 [] none))) &&
    resolved "$x" matches some (.each .map (.data ["a"] none) (.each .map (.slot 0 1 [] none) (.slot 4 1 [] none))) &&
    resolved "$y" matches some (.each .map (.data ["a"] none) (.each .map (.slot 0 1 [] none) (.unbound "y" 1 none)))

end Jlvm

#print axioms Jlvm.eval_resolve
