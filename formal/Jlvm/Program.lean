import Jlvm.Json
import Jlvm.Reason

/-
Programs (docs/specs/jlvm.md section 1): the syntax tree, the JSON surface parser, the bounds checked before anything
runs, and compilation into the evaluation form (`Node`), whose shape errors are `Malformed`, with the gas the inputs'
charges took (jlvm.md section 7).
The parser and the bounds follow the reference (`Parser.scala`, `Ast.scala`, `Node.scala`).
-/

namespace Jlvm

open Json

-- the match equations named in the parser are used by its termination proofs
set_option linter.unusedVariables false

/-- Surface aliases, recorded as the operation they name. -/
def aliasOf : String → Option Op
  | "getKey" => some .get
  | "setKey" => some .set
  | "deleteKey" => some .unset
  | "size" => some .length
  | "===" => some .eq
  | "!==" => some .ne
  | _ => none

/-- The operation a surface name denotes: by its wire name, or an alias. -/
def opNamed (s : String) : Option Op := (Op.ofWire s).orElse (fun _ => aliasOf s)

/-- The operations whose single non-array argument is spread. -/
def variadic : List Op := [.add, .mul, .min, .max, .cat, .merge]

/-- What a name that may not head an array names, as the array would read as its call. -/
def CallName.parse (s : String) : Option CallName :=
  if s = "var" then some .variable else
    match RemovedOp.ofWire s with
    | some op => some (.removed op)
    | none => (opNamed s).map (.operation · (.of s))

/-- A `var` path: `$name.path` reads a binding; any other path reads the data. -/
inductive VarRef where
  | data (path : List String)
  | bound (name : String) (path : List String)
  deriving DecidableEq, Repr, Inhabited

def VarRef.render : VarRef → String
  | .data p => ".".intercalate p
  | .bound n p => ".".intercalate (("$" ++ n) :: p)

/-- The `.`-separated segments of a path; `""` has none, and is the whole data. An empty segment does not parse. -/
def pathSegments (s : String) : Except PathRefusal (List (List Char)) :=
  if s.isEmpty then .ok [] else
    let segs := s.toList.splitOn '.'
    if segs.any (·.isEmpty) then .error (.emptyPathSegment (.of s)) else .ok segs

/-- A written path: a binding's when it starts with `$`, whose name may not be empty, and otherwise the data's. -/
def VarRef.parse (s : String) : Except PathRefusal VarRef := do
  match ← pathSegments s with
  | ['$'] :: _ => .error (.emptyBindingName (.of s))
  | ('$' :: name) :: rest => .ok (.bound (String.ofList name) (rest.map String.ofList))
  | segs => .ok (.data (segs.map String.ofList))

/-- The text a computed path gives, as a path of the data: only a written path names a binding, so a leading `$` is
refused, before any other fault. -/
def computedPath (s : String) : Except PathRefusal (List String) := do
  if s.toList.head? = some '$' then .error (.computedBinding (.of s)) else
    .ok ((← pathSegments s).map String.ofList)

/-- The syntax tree of a program. Map expressions' fields are in code-point order of their keys. -/
inductive Expr where
  | lit (v : Value)
  | var (ref : VarRef) (dflt : Option Value)
  | varAt (path : Expr) (dflt : Option Value)
  | apply (op : Op) (args : List Expr)
  | spread (op : Op) (arg : Expr)
  | arr (items : List Expr)
  | obj (fields : List (String × Expr))
  deriving Inhabited, Repr

/-- Insertion in code-point order of the keys (the reference's `Kernels.keys`). -/
def insertField {α : Type} (k : String) (x : α) : List (String × α) → List (String × α)
  | [] => [(k, x)]
  | (k', y) :: fs => if k < k' then (k, x) :: (k', y) :: fs else (k', y) :: insertField k x fs

def sortFields {α : Type} (fs : List (String × α)) : List (String × α) :=
  fs.foldl (fun acc (k, x) => insertField k x acc) []

/-- A scalar, literal or default: its JSON value, with `0x`-hex strings as bytes. -/
def literal (j : Json) : Value := Json.toValue j

/-- What a default is written as: a scalar as it stands, and an object or array only quoted. `none` for an unquoted one. -/
def defaultJson : Json → Option Json
  | .obj [("literal", x)] => some x
  | .obj _ | .arr _ => none
  | j => some j

/-- A default is a literal value. -/
def defaultValue (j : Json) : Except MalformedReason Value :=
  match defaultJson j with
  | some x => .ok (literal x)
  | none => .error .unquotedDefault

mutual
/-- One JSON value of the surface as an expression (`Parser.expression`). -/
def expression : Json → Except MalformedReason Expr
  | .null => .ok (.lit .null)
  | .bool b => .ok (.lit (.bool b))
  | .num q => .ok (.lit (.num q))
  | .str s => .ok (.lit (literal (.str s)))
  | .arr items => do
    match items with
    | .str s :: _ => match CallName.parse s with
      | some call => throw (.arrayCall call)
      | none => pure ()
    | _ => pure ()
    .arr <$> elementsOf items
  | .obj [(k, a)] => single k a
  | .obj fs => .obj <$> sortFields <$> fieldsOf fs
termination_by j => (sizeOf j, 1)
def elementsOf : List Json → Except MalformedReason (List Expr)
  | [] => .ok []
  | x :: xs => do pure ((← expression x) :: (← elementsOf xs))
termination_by xs => (sizeOf xs, 1)
def fieldsOf : List (String × Json) → Except MalformedReason (List (String × Expr))
  | [] => .ok []
  | (k, x) :: fs => do pure ((k, ← expression x) :: (← fieldsOf fs))
termination_by fs => (sizeOf fs, 1)
/-- A single-key object: a keyword, an operation, a `_` map expression, or a parse error. -/
def single (k : String) (a : Json) : Except MalformedReason Expr :=
  if k = "literal" then .ok (.lit (literal a))
  else if k = "var" then varForm a
  else if k = "object" then
    match h : a with
    | .obj fs => .obj <$> sortFields <$> fieldsOf fs
    | _ => .error .objectShape
  else if k.startsWith "_" then (fun x => .obj [(k, x)]) <$> expression a
  else match RemovedOp.ofWire k with
  | some op => .error (.removedOperation op)
  | none => match opNamed k with
    | none => .error (.unknownOperation (.of k))
    | some op =>
      match h : a with
      | .arr items => .apply op <$> (if op = .«let» then letArguments items else elementsOf items)
      | _ => if variadic.contains op then .spread op <$> expression a else (fun x => .apply op [x]) <$> expression a
termination_by (sizeOf a, 4)
decreasing_by all_goals (try subst h) <;> simp_wf <;> omega
/-- `let`'s arguments. Its bindings' `[name, expression]` pairs are read as plain lists: a name is never code, so a pair
headed by an operation's name is not a call. -/
def letArguments : List Json → Except MalformedReason (List Expr)
  | [.arr bindings, body] => do pure [.arr (← bindingsOf bindings), ← expression body]
  | items => elementsOf items
termination_by items => (sizeOf items, 2)
def bindingsOf : List Json → Except MalformedReason (List Expr)
  | [] => .ok []
  | .arr pair :: rest => do pure (.arr (← elementsOf pair) :: (← bindingsOf rest))
  | x :: rest => do pure ((← expression x) :: (← bindingsOf rest))
termination_by items => (sizeOf items, 1)
/-- `{"var": p}` and `{"var": [p, default]}`. -/
def varForm : Json → Except MalformedReason Expr
  | .arr [p] => path p none
  | .arr [p, d] => do
    let dv ← defaultValue d
    path p (if dv = .null then none else some dv)
  | .arr _ => .error .varArguments
  | p => path p none
termination_by j => (sizeOf j, 3)
/-- Text or an integer is a path; an object or array computes one. -/
def path (j : Json) (d : Option Value) : Except MalformedReason Expr :=
  match h : j with
  | .str s => match VarRef.parse s with
    | .ok r => .ok (.var r d)
    | .error e => .error (.varPath e)
  | .num q =>
    if q.den = 1 then
      match VarRef.parse (toString q.num) with
      | .ok r => .ok (.var r d)
      | .error e => .error (.varPath e)
    else .error .varPathShape
  | .obj _ => (fun x => .varAt x d) <$> expression j
  | .arr items => (fun xs => .varAt (.arr xs) d) <$> elementsOf items
  | _ => .error .varPathShape
termination_by (sizeOf j, 2)
decreasing_by all_goals (try subst h) <;> simp_wf <;> omega
end

/-! ### Bounds checked before anything runs (`Program.from`) -/

/-- The largest program (`Program.MaxSize`, 2^18). -/
def maxProgramSize : Nat := 2 ^ 18

def segSize (p : List String) : Nat := p.foldl (fun n s => n + 1 + utf16Length s) 0

mutual
/-- One per expression, plus the weight of each literal and default, plus the length (UTF-16 units) of each object
key, binding name and path segment, plus one per segment. -/
def Expr.size : Expr → Nat
  | .lit v => 1 + v.weight
  | .var (.data p) d => 1 + segSize p + (d.map Value.weight).getD 0
  | .var (.bound n p) d => 2 + utf16Length n + segSize p + (d.map Value.weight).getD 0
  | .varAt x d => 1 + (d.map Value.weight).getD 0 + x.size
  | .apply _ as => 1 + Expr.sizeList as
  | .spread _ a => 1 + a.size
  | .arr xs => 1 + Expr.sizeList xs
  | .obj fs => 1 + Expr.sizeFields fs
def Expr.sizeList : List Expr → Nat
  | [] => 0
  | x :: xs => x.size + Expr.sizeList xs
def Expr.sizeFields : List (String × Expr) → Nat
  | [] => 0
  | (k, x) :: fs => 1 + utf16Length k + x.size + Expr.sizeFields fs
end

mutual
/-- Expression nesting: arguments, items and fields are one level deeper (`Program.MaxDepth` bounds it at 256). -/
def Expr.nesting : Expr → Nat
  | .varAt x _ => 1 + x.nesting
  | .apply _ as => 1 + Expr.nestingList as
  | .spread _ a => 1 + a.nesting
  | .arr xs => 1 + Expr.nestingList xs
  | .obj fs => 1 + Expr.nestingFields fs
  | _ => 0
def Expr.nestingList : List Expr → Nat
  | [] => 0
  | x :: xs => max x.nesting (Expr.nestingList xs)
def Expr.nestingFields : List (String × Expr) → Nat
  | [] => 0
  | (_, x) :: fs => max x.nesting (Expr.nestingFields fs)
end

mutual
/-- The depth of the expression's canonical form (shared/schemas/jlvm.cddl): each node is a map, an argument list an
array, a literal or default a value inside its map. -/
def Expr.canonicalDepth : Expr → Nat
  | .lit .null => 1
  | .lit v => 1 + v.depth
  | .var _ d => 1 + (d.map Value.depth).getD 0
  | .varAt x d => 1 + max x.canonicalDepth ((d.map Value.depth).getD 0)
  | .apply _ as => 2 + Expr.canonicalDepthList as
  | .spread _ a => 1 + a.canonicalDepth
  | .arr xs => 2 + Expr.canonicalDepthList xs
  | .obj fs => 2 + Expr.canonicalDepthFields fs
def Expr.canonicalDepthList : List Expr → Nat
  | [] => 0
  | x :: xs => max x.canonicalDepth (Expr.canonicalDepthList xs)
def Expr.canonicalDepthFields : List (String × Expr) → Nat
  | [] => 0
  | (_, x) :: fs => max x.canonicalDepth (Expr.canonicalDepthFields fs)
end

/-- Whether a map expression of this one key is written plainly: any other is written under `object`. -/
def plainKey (k : String) : Bool := k.startsWith "_"

/-- A literal or default as the surface writes it: an array or a map is quoted, a level deeper. -/
def quotedDepth (v : Value) : Nat := if v.depth = 0 then 0 else 1 + v.depth

def defaultDepth (d : Option Value) : Nat := (d.map quotedDepth).getD 0

mutual
/-- The depth of the program's surface text, every array and object counted, as `Parser.render` writes it (jlvm.md section
1, "Rendering"): an operation with its arguments in an array; `let`'s names as they stand; a computed path's literal
quoted, and its array bracketed, or it would read as `[path, default]`; a first element naming a call quoted. -/
def Expr.surfaceDepth : Expr → Nat
  | .lit v => quotedDepth v
  | .var _ none => 1
  | .var _ (some d) => 2 + quotedDepth d
  | .varAt (.lit v) none => 2 + v.depth
  | .varAt (.lit v) (some d) => max (3 + v.depth) (2 + quotedDepth d)
  | .varAt (.arr xs) none => 2 + (Expr.arr xs).surfaceDepth
  | .varAt x none => 1 + x.surfaceDepth
  | .varAt x (some d) => 2 + max x.surfaceDepth (quotedDepth d)
  | .apply .«let» [.arr pairs, body] => max (3 + Expr.surfaceDepthPairs pairs) (2 + body.surfaceDepth)
  | .apply _ as => 2 + Expr.surfaceDepthList as
  | .spread _ a => 1 + a.surfaceDepth
  | .arr (.lit (.text s) :: xs) => 1 + max (if (CallName.parse s).isSome then 1 else 0) (Expr.surfaceDepthList xs)
  | .arr xs => 1 + Expr.surfaceDepthList xs
  | .obj [(k, x)] => (if plainKey k then 1 else 2) + x.surfaceDepth
  | .obj fs => 1 + Expr.surfaceDepthFields fs
termination_by x => sizeOf x
def Expr.surfaceDepthList : List Expr → Nat
  | [] => 0
  | x :: xs => max x.surfaceDepth (Expr.surfaceDepthList xs)
termination_by xs => sizeOf xs
def Expr.surfaceDepthPairs : List Expr → Nat
  | [] => 0
  | .arr [.lit (.text _), x] :: ps => max (1 + x.surfaceDepth) (Expr.surfaceDepthPairs ps)
  | x :: ps => max x.surfaceDepth (Expr.surfaceDepthPairs ps)
termination_by ps => sizeOf ps
def Expr.surfaceDepthFields : List (String × Expr) → Nat
  | [] => 0
  | (_, x) :: fs => max x.surfaceDepth (Expr.surfaceDepthFields fs)
termination_by fs => sizeOf fs
end

/-- `d` with every factor `p` removed, and how many there were, at most `fuel`. -/
def stripFactor (p : Nat) : (fuel d k : Nat) → Nat × Nat
  | 0, d, k => (d, k)
  | f + 1, d, k => if d % p = 0 ∧ d > 0 then stripFactor p f (d / p) (k + 1) else (d, k)

/-- The decimal places a terminating rational takes, with the powers of 2 and of 5 in its denominator: `none` when it does
not terminate. -/
def decimalScale (q : Rat) : Option (Nat × Nat × Nat) :=
  let (odd, twos) := stripFactor 2 (natBits q.den) q.den 0
  let (rest, fives) := stripFactor 5 (natBits q.den) odd 0
  if rest = 1 then some (max twos fives, twos, fives) else none

/-- Why JSON cannot write a number, if it cannot: it writes decimals of at most 10,000 places and as many significant
digits. -/
def numberRefusal (q : Rat) : Option NotJson :=
  match decimalScale q with
  | none => some .nonTerminating
  | some (scale, _, _) =>
    if scale ≤ Json.maxDigits ∧ q.num.natAbs * 10 ^ scale < q.den * 10 ^ Json.maxDigits then none else some .overLong

/-- A map's entries in code-point order of their keys: canonical order puts the shorter key first. -/
def codePointOrder (es : List (String × Value)) : List (String × Value) :=
  es.mergeSort (fun a b => !decide (b.1 < a.1))

/-- The first of a value's numbers that JSON cannot write, in the order its rendering writes them: a map's entries are put
in the code-point order of their keys, not the canonical order they are held in, and nothing after the first is read. -/
def firstNumber : Value → Option NotJson
  | .null | .bool _ | .bytes _ | .text _ => none
  | .num q => numberRefusal q
  | .arr xs => xs.attach.findSome? (fun ⟨x, _⟩ => firstNumber x)
  | .map es => (codePointOrder es).attach.findSome? (fun ⟨(_, v), _⟩ => firstNumber v)
termination_by v => sizeOf v
decreasing_by
  · rename_i h; have := List.sizeOf_lt_of_mem h; simp only [Value.arr.sizeOf_spec]; omega
  · rename_i h; have := List.sizeOf_lt_of_mem (List.mem_mergeSort.mp h)
    simp only [Prod.mk.sizeOf_spec] at this; simp only [Value.map.sizeOf_spec]; omega

mutual
/-- Whether a text in a value would read back as bytes. A map key never does. -/
def holdsHex : Value → Bool
  | .null | .bool _ | .bytes _ | .num _ => false
  | .text s => (Json.hexBytes s).isSome
  | .arr xs => holdsHexList xs
  | .map es => holdsHexEntries es
def holdsHexList : List Value → Bool
  | [] => false
  | x :: xs => holdsHex x || holdsHexList xs
def holdsHexEntries : List (String × Value) → Bool
  | [] => false
  | (_, v) :: es => holdsHex v || holdsHexEntries es
end

/-- Why a literal or default has no surface form, if it has none: all its numbers first (`Render`), then its text
(`HexTextSurface`) (jlvm.md section 1,
"Every program has a surface form"). -/
def surfaceRefusal (v : Value) : Option MalformedReason :=
  match firstNumber v with
  | some r => some (.render r)
  | none => if holdsHex v then some .hexTextSurface else none

/- Hex text before 1/3 in an array is refused for 1/3, and alone for itself. In a map, "aa" comes before "b" in code
points, and after it in the canonical order, so of two refusals the one at "aa" is given. -/
#guard (codePointOrder [("b", .null), ("aa", .null)]).map Prod.fst == ["aa", "b"]
#guard surfaceRefusal (.arr [.text "0xab", .num (1 / 3)]) == some (.render .nonTerminating)
#guard surfaceRefusal (.arr [.text "0xab", .num (1 / 2)]) == some .hexTextSurface
#guard surfaceRefusal (.map [("b", .num (1 / 3)), ("aa", .num (1 / 2 ^ 10001))]) == some (.render .overLong)
#guard surfaceRefusal (.map [("b", .num (1 / 2 ^ 10001)), ("aa", .num (1 / 3))]) == some (.render .nonTerminating)

/-- Why a `var` with this default is none: null would encode as no default. -/
def defaultRefusal (d : Option Value) : Option MalformedReason := if d = some .null then some .nullDefault else none

mutual
/-- The first node no surface text can write, each before what it holds: a spread of an operation that is not variadic,
or of an array expression, which would be its argument list; then a `var` with a null default, or whose path its text
does not read back as. The last two are a tree's built by hand: no text or canonical form reads as either. -/
def Expr.shapeRefusal : Expr → Option MalformedReason
  | .lit _ => none
  | .var r d => (defaultRefusal d).or <|
    if (VarRef.parse r.render).toOption = some r then none else some (.unspellablePath (.of r.render))
  | .varAt x d => (defaultRefusal d).or x.shapeRefusal
  | .apply _ as => Expr.shapeRefusalList as
  | .spread op a =>
    if !variadic.contains op then some (.spreadUnsupported op) else
      match a with
      | .arr _ => some (.spreadArgumentList op)
      | _ => a.shapeRefusal
  | .arr xs => Expr.shapeRefusalList xs
  | .obj fs => Expr.shapeRefusalFields fs
def Expr.shapeRefusalList : List Expr → Option MalformedReason
  | [] => none
  | x :: xs =>
    match x.shapeRefusal with
    | some r => some r
    | none => Expr.shapeRefusalList xs
def Expr.shapeRefusalFields : List (String × Expr) → Option MalformedReason
  | [] => none
  | (_, x) :: fs =>
    match x.shapeRefusal with
    | some r => some r
    | none => Expr.shapeRefusalFields fs
end

mutual
/-- The first literal or default with no surface form, in the order the text writes them: a computed path before its
default. -/
def Expr.literalRefusal : Expr → Option MalformedReason
  | .lit v => surfaceRefusal v
  | .var _ d => d.bind surfaceRefusal
  | .varAt x d => x.literalRefusal.or (d.bind surfaceRefusal)
  | .apply _ as => Expr.literalRefusalList as
  | .spread _ a => a.literalRefusal
  | .arr xs => Expr.literalRefusalList xs
  | .obj fs => Expr.literalRefusalFields fs
def Expr.literalRefusalList : List Expr → Option MalformedReason
  | [] => none
  | x :: xs =>
    match x.literalRefusal with
    | some r => some r
    | none => Expr.literalRefusalList xs
def Expr.literalRefusalFields : List (String × Expr) → Option MalformedReason
  | [] => none
  | (_, x) :: fs =>
    match x.literalRefusal with
    | some r => some r
    | none => Expr.literalRefusalFields fs
end

def maxProgramDepth : Nat := 256

def maxSurfaceDepth : Nat := 256

/-- What makes a syntax tree a program, in jlvm.md section 1's order: the bounds on its size and nesting (`Limit`), the
shapes no surface text has (`Malformed`), the depths of its surface text and of its canonical form, whose record
`{"jlvm": 1, "expr": ...}` adds a level (`Limit`), then its literals' surface forms (`Malformed`), the costliest. A tree
read from text never fails the shapes or the last, and no text or canonical form nests past the bound on nesting. -/
def checkProgram (e : Expr) : Except Err Unit :=
  if e.size > maxProgramSize then .error (.limit (.programSize maxProgramSize))
  else if e.nesting > maxProgramDepth then .error (.limit (.programDepth maxProgramDepth))
  else match e.shapeRefusal with
  | some r => .error (.malformed r)
  | none =>
    if e.surfaceDepth > maxSurfaceDepth then .error (.limit (.surfaceDepth e.surfaceDepth maxSurfaceDepth))
    else if 1 + e.canonicalDepth > Cbor.maxDepth then .error (.limit (.canonicalDepth Cbor.maxDepth))
    else match e.literalRefusal with
    | some r => .error (.malformed r)
    | none => .ok ()

/-! ### The canonical form (shared/schemas/jlvm.cddl) -/

mutual
/-- An expression's canonical form. Its maps' entries are in canonical key order, the shorter key first. -/
def Expr.form : Expr → Value
  | .lit .null => .map []
  | .lit v => .map [("lit", v)]
  | .var r d => .map (("var", .text r.render) :: (d.map (("default", ·))).toList)
  | .varAt x d => .map (("path", x.form) :: (d.map (("default", ·))).toList)
  | .apply op as => .map [("op", .text op.wire), ("args", .arr (Expr.formList as))]
  | .spread op a => .map [("arg", a.form), ("spread", .text op.wire)]
  | .arr xs => .map [("arr", .arr (Expr.formList xs))]
  | .obj fs => .map [("map", Value.mapOf (Expr.formFields fs))]
def Expr.formList : List Expr → List Value
  | [] => []
  | x :: xs => x.form :: Expr.formList xs
def Expr.formFields : List (String × Expr) → List (String × Value)
  | [] => []
  | (k, x) :: fs => (k, x.form) :: Expr.formFields fs
end

/-- A program's canonical form: the record of its language version and its expression. -/
def canonicalForm (e : Expr) : Value := .map [("expr", e.form), ("jlvm", .num 1)]

/-- Why a value is no expression's canonical form: it is not of the schema's shape, or a `var` path does not parse. -/
inductive FormRefusal where
  | shape (refusal : Crypto.DecodeRefusal)
  | path (refusal : PathRefusal)
  deriving DecidableEq, Repr

abbrev Formed (α : Type) := Except FormRefusal α

namespace Formed

def refuse {α : Type} (reason : Crypto.DecodeReason) : Formed α := .error (.shape { reason })

def mismatch {α : Type} (expected : ValueKind) (v : Value) : Formed α := refuse (.expectedType [expected] (.of v))

/-- A refusal inside a part, with the step to that part. -/
def under {α : Type} (step : Crypto.PathStep) (r : Formed α) : Formed α :=
  r.mapError fun
    | .shape e => .shape { e with path := step :: e.path }
    | .path e => .path e

def field {α : Type} (key : String) (r : Formed α) : Formed α := under (.key (.of key)) r

/-- Two parts in order. Every shape is read before any path is parsed (jlvm.md section 1, "Reading a canonical form"),
so the second part's shape is refused before the first's path. -/
def both {α β : Type} (a : Formed α) (b : Formed β) : Formed (α × β) :=
  match a, b with
  | .ok x, .ok y => .ok (x, y)
  | .ok _, .error e => .error e
  | .error (.shape e), _ => .error (.shape e)
  | .error (.path _), .error (.shape e) => .error (.shape e)
  | .error (.path e), _ => .error (.path e)

end Formed

open Formed in
/-- An operation by its own name: the canonical form holds no alias. -/
def ownOp : Value → Formed Op
  | .text name => match Op.ofWire name with
    | some op => .ok op
    | none => refuse (.unknownTextAlternative (.of name))
  | v => mismatch .text v

open Formed in
/-- A `var` node of a canonical form: its path, which is text that parses, and its default. -/
def varOf (path : Value) (dflt : Option Value) : Formed Expr :=
  match path with
  | .text p =>
    match VarRef.parse p with
    | .ok r => .ok (.var r dflt)
    | .error e => .error (.path e)
  | v => field "var" (mismatch .text v)

open Formed in
mutual
/-- The expression a canonical form denotes. Of several shapes no expression has, the first is refused, and of several
paths that do not parse, the first once every shape is read. -/
def Expr.ofForm : Value → Formed Expr
  | .map [] => .ok (.lit .null)
  | .map [(k, v)] =>
    if k = "lit" then .ok (.lit v)
    else if k = "var" then varOf v none
    else if k = "path" then (.varAt · none) <$> field "path" (Expr.ofForm v)
    else if k = "arr" then
      match v with
      | .arr xs => .arr <$> field "arr" (Expr.ofFormList 0 xs)
      | _ => field "arr" (mismatch .array v)
    else if k = "map" then
      match v with
      | .map es => (fun fs => .obj (sortFields fs)) <$> field "map" (Expr.ofFormFields es)
      | _ => field "map" (mismatch .map v)
    else refuse (.noMapAlternative 1)
  | .map [(k, v), (k', v')] =>
    if k = "var" ∧ k' = "default" then varOf v (some v')
    else if k = "path" ∧ k' = "default" then (.varAt · (some v')) <$> field "path" (Expr.ofForm v)
    else if k = "op" ∧ k' = "args" then
      (fun (op, as) => .apply op as) <$> both (field "op" (ownOp v)) (match v' with
        | .arr as => field "args" (Expr.ofFormList 0 as)
        | _ => field "args" (mismatch .array v'))
    else if k = "arg" ∧ k' = "spread" then
      (fun (op, x) => .spread op x) <$> both (field "spread" (ownOp v')) (field "arg" (Expr.ofForm v))
    else refuse (.noMapAlternative 2)
  | .map es => refuse (.noMapAlternative es.length)
  | v => mismatch .map v
/-- An array's elements, the first of them at `i`. -/
def Expr.ofFormList (i : Nat) : List Value → Formed (List Expr)
  | [] => .ok []
  | x :: xs => (fun (y, ys) => y :: ys) <$> both (under (.index i) (Expr.ofForm x)) (Expr.ofFormList (i + 1) xs)
def Expr.ofFormFields : List (String × Value) → Formed (List (String × Expr))
  | [] => .ok []
  | (k, x) :: fs => (fun (y, ys) => (k, y) :: ys) <$> both (field k (Expr.ofForm x)) (Expr.ofFormFields fs)
end

/-- Why a value is no program's record, whose expression is read once nothing here refuses it: a map with no key but
`jlvm` and `expr`, whose version is 1. -/
def recordRefusal : Value → Option Crypto.DecodeRefusal
  | .map es =>
    match es.filter (fun e => e.1 ≠ "expr" ∧ e.1 ≠ "jlvm") with
    | (k, _) :: more => some { reason := .unknownKeys (more.length + 1) (.of k) }
    | [] => match Value.lookup es "jlvm" with
      | none => some { reason := .missingKey (.of "jlvm") }
      | some version =>
        let versionRefusal (reason : Crypto.DecodeReason) : Option Crypto.DecodeRefusal :=
          some { reason, path := [.key (.of "jlvm")] }
        match version with
        | .num q =>
          if q.den ≠ 1 then versionRefusal (.expectedType [.int] .rational)
          else if q.num ≠ 1 then versionRefusal (.integerLiteral 1 (.of q.num))
          else if (Value.lookup es "expr").isNone then some { reason := .missingKey (.of "expr") }
          else none
        | v => versionRefusal (.expectedType [.int] (.of v))
  | v => some { reason := .expectedType [.map] (.of v) }

/-- A form's refusal as the program's. -/
def FormRefusal.reason : FormRefusal → MalformedReason
  | .shape e => .decode e
  | .path e => .varPath e

/-- The heaviest canonical form read (`jlvm-max-canonical-weight`): past every program's. -/
def maxCanonicalWeight : Nat := 2 ^ 24

/-- The program a canonical form denotes (`Parser.fromCanonical`): its weight first, before anything reads it. -/
def ofCanonical (v : Value) : Except Err Expr :=
  if v.weight > maxCanonicalWeight then .error (.limit (.canonicalWeight maxCanonicalWeight)) else
    match recordRefusal v with
    | some e => .error (.malformed (.decode e))
    | none =>
      match v with
      | .map [("expr", x), ("jlvm", _)] => do
        let e ← (Formed.field "expr" (Expr.ofForm x)).mapError (.malformed ·.reason)
        checkProgram e
        pure e
      | _ => .error (.malformed (.decode { reason := .missingKey (.of "expr") }))

/-! ### Compilation (`Node.compile`) -/

/-- The strict operations: every argument is evaluated, left to right, before the operation runs. -/
inductive StrictOp where
  | not | truthy | eq | ne | lt | le | gt | ge | add | sub | mul | div | mod | min | max | abs
  | round | roundHalfUp | floor | ceil | pow | cat | merge | count | «in» | intersect | unique | slice | reverse | flatten
  | length | keys | values | entries | get | has | set | unset | «exists» | typeOf | substr | lower | upper | join | split | trim
  | startsWith | endsWith | hex | unhex | hexToInt | bytesToInt | intToBytes
  | crypto (op : Crypto.CryptoOp)
  deriving DecidableEq, Repr, Inhabited

/-- The lazy logic operations. -/
inductive LogicOp where
  | and | or | «default»
  deriving DecidableEq, Repr, Inhabited

/-- The data lookups: strict in their arguments, but they read the scope. -/
inductive LookupOp where
  | missing | missingSome
  deriving DecidableEq, Repr, Inhabited

/-- The callbacks that run their body on each element with nothing but the element and its index bound, `count` with a
callback among them. `some` (a quorum) and `reduce` (an accumulator) are forms of their own. -/
inductive EachOp where
  | map | filter | all | «none» | find | count
  deriving DecidableEq, Repr, Inhabited

def StrictOp.op : StrictOp → Op
  | .not => .not | .truthy => .truthy | .eq => .eq | .ne => .ne
  | .lt => .lt | .le => .le | .gt => .gt | .ge => .ge | .add => .add | .sub => .sub | .mul => .mul | .div => .div
  | .mod => .mod | .min => .min | .max => .max | .abs => .abs | .round => .round | .roundHalfUp => .roundHalfUp
  | .floor => .floor | .ceil => .ceil | .pow => .pow | .cat => .cat | .merge => .merge
  | .count => .count | .«in» => .«in» | .intersect => .intersect | .unique => .unique | .slice => .slice
  | .reverse => .reverse | .flatten => .flatten | .length => .length | .keys => .keys | .values => .values
  | .entries => .entries | .get => .get | .has => .has | .set => .set | .unset => .unset | .«exists» => .«exists»
  | .typeOf => .typeOf | .substr => .substr | .lower => .lower | .upper => .upper | .join => .join | .split => .split
  | .trim => .trim | .startsWith => .startsWith | .endsWith => .endsWith | .hex => .hex | .unhex => .unhex
  | .hexToInt => .hexToInt | .bytesToInt => .bytesToInt | .intToBytes => .intToBytes
  | .crypto op => op.op

def LookupOp.op : LookupOp → Op
  | .missing => .missing | .missingSome => .missingSome

def LogicOp.op : LogicOp → Op
  | .and => .and | .or => .or | .«default» => .«default»

def EachOp.op : EachOp → Op
  | .map => .map | .filter => .filter | .all => .all | .«none» => .«none» | .find => .find | .count => .count

/-- How an operation is evaluated: `if`'s branches, `let`, a lazy logic operation, a callback, `some`'s quorum,
`reduce`, a strict operation, or a data lookup. -/
inductive OpForm where
  | cond
  | bind
  | logic (op : LogicOp)
  | each (op : EachOp)
  | quorum
  | fold
  | strict (op : StrictOp)
  | lookup (op : LookupOp)

/-- Each operation's form on `args` written arguments, by an exhaustive match, so none is left out. Only `count`
reads the number: with 2 arguments it is a callback, and otherwise the length of an array (jlvm.md section 4.3). -/
def Op.form (args : Nat) : Op → OpForm
  | .«if» => .cond
  | .«let» => .bind
  | .filter => .each .filter | .«none» => .each .«none» | .find => .each .find
  | .count => if args = 2 then .each .count else .strict .count
  | .«some» => .quorum
  | .reduce => .fold
  | .and => .logic .and | .or => .logic .or | .«default» => .logic .«default»
  | .map => .each .map | .all => .each .all
  | .not => .strict .not | .truthy => .strict .truthy | .eq => .strict .eq | .ne => .strict .ne
  | .lt => .strict .lt | .le => .strict .le
  | .gt => .strict .gt | .ge => .strict .ge | .add => .strict .add | .sub => .strict .sub | .mul => .strict .mul
  | .div => .strict .div | .mod => .strict .mod | .min => .strict .min | .max => .strict .max | .abs => .strict .abs
  | .round => .strict .round | .roundHalfUp => .strict .roundHalfUp | .floor => .strict .floor
  | .ceil => .strict .ceil | .pow => .strict .pow | .cat => .strict .cat | .merge => .strict .merge
  | .«in» => .strict .«in» | .intersect => .strict .intersect | .unique => .strict .unique | .slice => .strict .slice
  | .reverse => .strict .reverse | .flatten => .strict .flatten | .length => .strict .length | .keys => .strict .keys
  | .values => .strict .values | .entries => .strict .entries | .get => .strict .get | .has => .strict .has
  | .set => .strict .set | .unset => .strict .unset | .«exists» => .strict .«exists» | .typeOf => .strict .typeOf
  | .missing => .lookup .missing | .missingSome => .lookup .missingSome
  | .substr => .strict .substr | .lower => .strict .lower | .upper => .strict .upper | .join => .strict .join
  | .split => .strict .split | .trim => .strict .trim | .startsWith => .strict .startsWith
  | .endsWith => .strict .endsWith | .hex => .strict .hex | .unhex => .strict .unhex | .hexToInt => .strict .hexToInt
  | .bytesToInt => .strict .bytesToInt | .intToBytes => .strict .intToBytes
  | .sha256 => .strict (.crypto (.hash (.digest .sha256))) | .sha3_256 => .strict (.crypto (.hash (.digest .sha3_256)))
  | .keccak256 => .strict (.crypto (.hash (.digest .keccak256)))
  | .blake2b256 => .strict (.crypto (.hash (.digest .blake2b256))) | .poseidon => .strict (.crypto (.hash .poseidon))
  | .pmtVerify => .strict (.crypto (.hash .pmtVerify)) | .merkleVerify => .strict (.crypto (.hash .merkleVerify))
  | .merkleConsistencyVerify => .strict (.crypto (.hash .merkleConsistencyVerify))
  | .trieVerify => .strict (.crypto (.hash .trieVerify))
  | .triePrefixVerify => .strict (.crypto (.hash .triePrefixVerify))
  | .trieRangeVerify => .strict (.crypto (.hash .trieRangeVerify))
  | .ed25519Verify => .strict (.crypto (.curve .ed25519Verify))
  | .ed25519VerifyStrict => .strict (.crypto (.curve .ed25519VerifyStrict))
  | .secp256k1Verify => .strict (.crypto (.curve .secp256k1Verify))
  | .bip340Verify => .strict (.crypto (.curve .bip340Verify))
  | .ecrecover => .strict (.crypto (.curve .ecrecover))
  | .blsVerify => .strict (.crypto (.curve .blsVerify))
  | .blsAggregateVerify => .strict (.crypto (.curve .blsAggregateVerify))
  | .groth16Verify => .strict (.crypto (.curve .groth16Verify))
  | .ecvrfVerify => .strict (.crypto (.curve .ecvrfVerify))
  | .bn254Add => .strict (.crypto (.curve .bn254Add))
  | .bn254Mul => .strict (.crypto (.curve .bn254Mul))
  | .bn254Pairing => .strict (.crypto (.curve .bn254Pairing))
  | .schnorrVerify => .strict (.crypto (.curve .schnorrVerify))
  | .sigmaVerify => .strict (.crypto (.curve .sigmaVerify))

/-- Each cryptographic operation's form is itself: one left out of `Op.form`, or crossed with another, does not compile. -/
theorem cryptoOp_form (c : Crypto.CryptoOp) (n : Nat) : c.op.form n = .strict (.crypto c) := by
  cases c with
  | hash h => cases h with
    | digest a => cases a <;> rfl
    | _ => rfl
  | curve o => cases o <;> rfl

/-- The forms' own operation types name the operations whose form they are. -/
theorem StrictOp.form_op (s : StrictOp) (n : Nat) (h : s ≠ .count ∨ n ≠ 2) : s.op.form n = .strict s := by
  cases s <;> first | rfl | exact cryptoOp_form _ n | exact ite_eq_right (h.resolve_left (fun h => h rfl))
theorem LookupOp.form_op (l : LookupOp) (n : Nat) : l.op.form n = .lookup l := by cases l <;> rfl
theorem LogicOp.form_op (l : LogicOp) (n : Nat) : l.op.form n = .logic l := by cases l <;> rfl
theorem EachOp.form_op (e : EachOp) (n : Nat) (h : e ≠ .count ∨ n = 2) : e.op.form n = .each e := by
  cases e <;> first | rfl | exact ite_eq_left (h.resolve_left (fun h => h rfl))

/-- The cryptographic operation an operation is, if it is one. -/
def Op.crypto? (o : Op) : Option Crypto.CryptoOp :=
  match o.form 0 with
  | .strict (.crypto c) => Option.some c
  | _ => Option.none

/-- The evaluation form. -/
inductive Node where
  | const (v : Value)
  | read (ref : VarRef) (dflt : Option Value)
  | readAt (path : Node) (dflt : Option Value)
  | arrayOf (items : List Node)
  | objectOf (fields : List (String × Node))
  | strict (op : StrictOp) (args : List Node)
  | spread (op : StrictOp) (arg : Node)
  | cond (branches : List (Node × Node)) (otherwise : Node)
  | logic (op : LogicOp) (args : List Node)
  | each (op : EachOp) (over body : Node)
  | bind (bindings : List (String × Node)) (body : Node)
  | quorum (over body : Node) (least : Option Node)
  | fold (over body : Node) (init : Option Node)
  | lookup (op : LookupOp) (args : List Node)
  deriving Inhabited, Repr

def pairs : List Node → List (Node × Node)
  | c :: t :: rest => (c, t) :: pairs rest
  | _ => []

/-- Whether a `let` may bind a name: not empty, without `.`, and without a leading `$` (jlvm.md section 4.2). -/
def bindable (name : String) : Bool := !name.isEmpty && !name.contains '.' && !name.startsWith "$"

/-- The names a `let` binds, in order: each binding's shape and then its name, and once all are read, no name twice
(jlvm.md section 4.2). -/
def letNames (bindings : Expr) : Except MalformedReason (List String) := do
  let named (name : String) : Except MalformedReason String :=
    if bindable name then .ok name else .error (.bindingName (.of name))
  let names ← match bindings with
    | .arr pairs => pairs.mapM (fun
      | .arr [.lit (.text name), _] => named name
      | _ => .error .bindingShape)
    | .obj fields => fields.mapM (fun f => named f.1)
    | _ => .error .bindingsShape
  let sorted := names.mergeSort
  if (sorted.zip sorted.tail).any (fun (a, b) => a == b) then throw .duplicateBinding
  pure names

/-- A spread's node. Only a strict operation spreads, which `checkProgram` has refused any other for already. -/
def spreadNode (op : Op) (arg : Node) : Except MalformedReason Node :=
  match op.form 1 with
  | .strict s => .ok (.spread s arg)
  | .cond | .bind | .logic _ | .each _ | .quorum | .fold | .lookup _ => .error (.spreadUnsupported op)

/-- The names a callback binds in its body, and `reduce` in its. -/
def callbackNames : List String := ["current", "index"]
def reductionNames : List String := callbackNames ++ ["accumulator"]

/-- A plain path's first segment, when it names one of `lets`: a binding is read only as `$name`. -/
def VarRef.shadowed (lets : List String) : VarRef → Option String
  | .data (first :: _) => if lets.contains first then some first else none
  | .data [] | .bound _ _ => none

mutual
/-- An expression's evaluation form, or why it has none (`Malformed`), `lets` the names bound around it: a `let`'s, and
in a callback's body the callback's. A `let`'s names are all checked first (`letNames`), then each binding's expression is
compiled, then the body. -/
def compile (lets : List String) : Expr → Except MalformedReason Node
  | .lit v => .ok (.const v)
  | .var r d =>
    match r.shadowed lets with
    | some name => .error (.bindingShadow (.of r.render) (.of name))
    | none => .ok (.read r d)
  | .varAt p d => (fun n => .readAt n d) <$> compile lets p
  | .spread op a => do
    let n ← compile lets a
    match n with
    | .const (.arr _) => spreadNode op n
    | .const v => throw (.spreadKind op (.of v))
    | .objectOf _ => throw (.spreadKind op .map)
    | _ => spreadNode op n
  | .arr xs => .arrayOf <$> compileList lets xs
  | .obj fs => .objectOf <$> compileFields lets fs
  | .apply op args =>
    match op.form args.length with
    | .cond => do
      let ns ← compileList lets args
      if ns.length ≥ 2 ∧ ns.length % 2 = 0 then pure (.cond (pairs ns) (.const .null))
      else if ns.length ≥ 3 then pure (.cond (pairs ns.dropLast) (ns.getLast?.getD (.const .null)))
      else throw (.formArguments op (.atLeast 2) args.length)
    | .bind =>
      match args with
      | [bindings, body] => do
        let names ← letNames bindings
        let nodes ← match bindings with
          | .arr pairs => compilePairs lets names pairs
          | .obj fields => compileBindings lets names fields
          | _ => throw .bindingsShape
        pure (.bind nodes (← compile (names ++ lets) body))
      | _ => throw .bindingsShape
    | .logic l => .logic l <$> compileList lets args
    | .each e =>
      match args with
      | [over, body] => do pure (.each e (← compile lets over) (← compile (callbackNames ++ lets) body))
      | _ => throw (.formArguments op (.exactly 2) args.length)
    | .quorum =>
      match args with
      | [over, body] => do pure (.quorum (← compile lets over) (← compile (callbackNames ++ lets) body) none)
      | [over, body, least] => do
        let over ← compile lets over
        let body ← compile (callbackNames ++ lets) body
        pure (.quorum over body (some (← compile lets least)))
      | _ => throw (.formArguments op (.between 2 3) args.length)
    | .fold =>
      match args with
      | [over, body] => do pure (.fold (← compile lets over) (← compile (reductionNames ++ lets) body) none)
      | [over, body, init] => do
        let over ← compile lets over
        let body ← compile (reductionNames ++ lets) body
        pure (.fold over body (some (← compile lets init)))
      | _ => throw (.formArguments op (.between 2 3) args.length)
    | .strict s => .strict s <$> compileList lets args
    | .lookup l => .lookup l <$> compileList lets args
termination_by x => sizeOf x
def compileList (lets : List String) : List Expr → Except MalformedReason (List Node)
  | [] => .ok []
  | x :: xs => do pure ((← compile lets x) :: (← compileList lets xs))
termination_by xs => sizeOf xs
def compileFields (lets : List String) : List (String × Expr) → Except MalformedReason (List (String × Node))
  | [] => .ok []
  | (k, x) :: fs => do pure ((k, ← compile lets x) :: (← compileFields lets fs))
termination_by fs => sizeOf fs
/-- A `let`'s `[name, expression]` pairs, `later` the names still to bind: each expression sees the names before it. -/
def compilePairs (scope later : List String) : List Expr → Except MalformedReason (List (String × Node))
  | [] => .ok []
  | .arr [_, x] :: rest => do
    let node ← compile scope x
    match later with
    | name :: later => pure ((name, node) :: (← compilePairs (name :: scope) later rest))
    | [] => throw .bindingShape
  | _ :: _ => .error .bindingShape
termination_by ps => sizeOf ps
/-- `compilePairs`, for bindings written as an object: its fields, in code-point order of their names. -/
def compileBindings (scope later : List String) : List (String × Expr) → Except MalformedReason (List (String × Node))
  | [] => .ok []
  | (_, x) :: rest => do
    let node ← compile scope x
    match later with
    | name :: later => pure ((name, node) :: (← compileBindings (name :: scope) later rest))
    | [] => throw .bindingShape
termination_by fs => sizeOf fs
end

/-- A program's evaluation form, compiled with no name bound. -/
def compileProgram (e : Expr) : Except Err Node := (compile [] e).mapError .malformed

/- A `let`'s names are read before anything in it is compiled. Each binding of `a` here holds an `if` of no arguments,
which does not compile: a name bound twice is found first, and a bad name after both before that. With one binding, the
`if` is what refuses. -/
#guard
  let binding (name : String) : Expr := .arr [.lit (.text name), .apply .«if» []]
  let refusal (names : List String) : Option MalformedReason :=
    match compile [] (.apply .«let» [.arr (names.map binding), .lit .null]) with
    | .error r => some r
    | .ok _ => none
  refusal ["a", "a"] == some .duplicateBinding && refusal ["a", "a", "$b"] == some (.bindingName (.of "$b")) &&
    refusal ["a"] == some (.formArguments .«if» (.atLeast 2) 0)

/- A callback's names are bound in its body alone: a plain path headed by one is refused there, and reads the data in the
collection, in `some`'s count and in `reduce`'s initial value. Only `reduce` binds `accumulator`, and for its whole body,
the callbacks in it included. -/
#guard
  let plain (name : String) : Expr := .var (.data [name, "x"]) none
  let refused (name : String) (e : Expr) : Bool :=
    match compileProgram e with
    | .error e => e == .malformed (.bindingShadow (.of (name ++ ".x")) (.of name))
    | .ok _ => false
  let one : Expr := .lit (.num 1)
  [Op.map, .filter, .all, .«none», .find, .count, .«some»].all (fun op =>
    callbackNames.all (fun n => refused n (.apply op [one, plain n]) && (compileProgram (.apply op [plain n, one])).isOk) &&
      (compileProgram (.apply op [one, plain "accumulator"])).isOk) &&
    reductionNames.all (fun n => refused n (.apply .reduce [one, plain n, one]) &&
      refused n (.apply .reduce [one, .apply .map [plain n, one]]) &&
      (compileProgram (.apply .reduce [plain n, one, plain n])).isOk) &&
    callbackNames.all (fun n => (compileProgram (.apply .«some» [one, one, plain n])).isOk)

/-- A program's text or encoding refused by its reader: a depth past the bound is `Limit`, and anything else
`Malformed`. -/
def programRefusal : CanonicalError → Err
  | .depthExceeded limit => .limit (.canonicalDepth limit)
  | e => .malformed (.canonical e)

/-- Program text to its form (`Parser.parse`): the strict JSON parser (`programRefusal`), the surface, then the bounds;
with the exponent units the parse spent, a refusal's included (jlvm.md section 7 charges them as the parser reaches each
literal). -/
def readProgramSpent (text : String) : Except (Err × Nat) (Expr × Nat) := do
  let (j, units) ← match Json.parseSpent text with
    | .ok r => pure r
    | .error (e, n) => throw (programRefusal e, n)
  let e ← (expression j).mapError (.malformed ·, units)
  (checkProgram e).mapError (·, units)
  pure (e, units)

/-- Program text to its form: `readProgramSpent`'s, without the units. -/
def readProgram (text : String) : Except Err Expr :=
  ((readProgramSpent text).map Prod.fst).mapError Prod.fst

/-- Data text to its value, the JSON surface (`0x`-hex strings are bytes), with the exponent units the parse spent: a
refusal of the text, its depth included, is `Malformed` (the `Data` reason, jlvm.md section 3), never `Limit`. -/
def readDataSpent (text : String) : Except (Err × Nat) (Value × Nat) :=
  match Json.parseSpent text with
  | .ok (j, units) => .ok (Json.toValue j, units)
  | .error (e, units) => .error (.malformed (.data e), units)

/-- A program or data as an evaluation is given it: text, or canonical CBOR. -/
inductive Input where
  | text (s : String)
  | cbor (bytes : List UInt8)

/-- The bytes an input is charged for. -/
def Input.size : Input → Nat
  | .text s => s.utf8ByteSize
  | .cbor b => b.length

/-- Program text to its evaluation form: `readProgram`, then compilation. -/
def parseProgram (text : String) : Except Err Node := do
  compileProgram (← readProgram text)

/-- `{"var": [["+"]]}`, wrapped `n` times as `{"var": [e, 0]}`. Its text nests `3 + 2n` deep, and its surface a level more,
where the path's first segment, naming a call, is quoted. -/
private def quotedPath (n : Nat) : String :=
  String.join (List.replicate n "{\"var\":[") ++ "{\"var\":[[\"+\"]]}" ++ String.join (List.replicate n ",0]}")

/- The bound on the surface's depth: 256 is a program, and 257 is `Limit`, though the text it was read from is 256 deep. -/
#guard (readProgram (quotedPath 126)).toOption.map Expr.surfaceDepth == some 256
#guard readProgram ("{\"var\":" ++ quotedPath 126 ++ "}") matches .error (.limit (.surfaceDepth 257 256))
#guard (Json.parse ("{\"var\":" ++ quotedPath 126 ++ "}")).isOk

end Jlvm
