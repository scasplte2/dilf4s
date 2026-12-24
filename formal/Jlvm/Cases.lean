import Jlvm.Cbor
import Jlvm.Json

/-
Reading a case's parts, for the programs that run cases against the model (VectorCheck.lean, DiffRunner.lean): a JSON
object's fields, hex, and the `built-value` recipes of shared/schemas/jlvm-vectors.cddl. No theorem uses it.
-/

namespace Jlvm.Cases

open Jlvm.Json

def field (j : Json) (k : String) : Option Json :=
  match j with
  | .obj fs => fs.lookup k
  | _ => none

def str? : Option Json → Option String
  | some (.str s) => some s
  | _ => none

def nat? : Option Json → Option Nat
  | some (.num q) => if q.den = 1 ∧ q.num ≥ 0 then some q.num.toNat else none
  | _ => none

/-- Why text is not the hex of bytes. -/
inductive HexError where
  | oddLength (length : Nat)
  /-- The pair of characters at `offset` holds one that is no hex digit. -/
  | notHex (offset : Nat)
  deriving DecidableEq, Repr

/-- Hex as bytes, each digit read by `digit`. -/
def readHexBy (digit : Char → Option Nat) (s : String) : Except HexError ByteArray :=
  let raw := s.toUTF8
  if raw.size % 2 ≠ 0 then .error (.oddLength raw.size) else
    (List.range (raw.size / 2)).foldlM (init := ByteArray.emptyWithCapacity (raw.size / 2)) fun out i =>
      match digit (Char.ofNat (raw.get! (2 * i)).toNat), digit (Char.ofNat (raw.get! (2 * i + 1)).toNat) with
      | some high, some low => .ok (out.push (UInt8.ofNat (high * 16 + low)))
      | _, _ => .error (.notHex (2 * i))

/-- Hex as bytes, in either case (canonical-encoding.md section 4), as every implementation's reader takes it. -/
def readHex : String → Except HexError ByteArray := readHexBy hexVal

/-- Hex as a recipe's schema writes it (`hex` in `shared/schemas`): in lower case. -/
def readLowerHex : String → Except HexError ByteArray :=
  readHexBy fun c => if 'A' ≤ c ∧ c ≤ 'F' then none else hexVal c

/-- Hex as bytes, for a reader that says only whether a row reads (VectorCheck.lean). -/
def fromHex (s : String) : Option (List UInt8) := (readHex s).toOption.map ByteArray.toList

#guard fromHex "00fF" == some [0, 255] && fromHex "" == some []
#guard readHex "0" matches .error (.oddLength 1)
#guard readHex "000g" matches .error (.notHex 2)
#guard (readLowerHex "00ff").toOption.map ByteArray.toList == some [0, 255]
#guard readLowerHex "00fF" matches .error (.notHex 2)
#guard readLowerHex "0" matches .error (.oddLength 1)

/-- A `built-value` recipe or a part of it: its leaf, its steps, one step or a part of one, by the step's index. -/
inductive Part where
  | recipe | leaf | steps
  | step (step : Nat)
  | template (step : Nat)
  | times (step : Nat)
  | copies (step : Nat)
  deriving DecidableEq, Repr

/-- Why a recipe builds no value. -/
inductive RecipeError where
  /-- A part that is absent, or no value of its type. -/
  | shape (part : Part)
  /-- A key the schema does not give an object like this one. -/
  | unknownKey (part : Part) (key : String)
  | hex (part : Part) (cause : HexError)
  | cbor (part : Part) (cause : CanonicalError)
  /-- What the part builds is deeper than a canonical value may be. -/
  | tooDeep (part : Part) (limit : Nat)
  | tooManyCopies (part : Part) (count limit : Nat)
  deriving DecidableEq, Repr

/-- A value under construction, with its depth: a shared value's own walk would visit every place it occurs. -/
structure Built where
  value : Value
  depth : Nat

mutual
/-- A template's value with every text `$` in it replaced by `x`, which all of them share, built as the canonical model
builds a value: a map drops an entry that comes to null, and its depth counts what it holds. -/
def fill (x : Built) : Value → Built
  | .text s => if s = "$" then x else ⟨.text s, 0⟩
  | .arr vs =>
    let parts := fillList x vs
    ⟨.arr (parts.map Built.value), 1 + deepest parts⟩
  | .map es =>
    let parts := fillEntries x es
    ⟨Value.mapOf (parts.map (fun e => (e.1, e.2.value))), 1 + deepest (parts.map (·.2))⟩
  | .null => ⟨.null, 0⟩
  | .bool b => ⟨.bool b, 0⟩
  | .num q => ⟨.num q, 0⟩
  | .bytes b => ⟨.bytes b, 0⟩
def fillList (x : Built) : List Value → List Built
  | [] => []
  | v :: vs => fill x v :: fillList x vs
def fillEntries (x : Built) : List (String × Value) → List (String × Built)
  | [] => []
  | (k, v) :: es => (k, fill x v) :: fillEntries x es
def deepest (parts : List Built) : Nat := parts.foldl (fun d p => max d p.depth) 0
end

mutual
/-- Whether a template holds a text `$`, outside its keys. -/
def holdsPlace : Value → Bool
  | .text s => s = "$"
  | .arr vs => holdsPlaceList vs
  | .map es => holdsPlaceEntries es
  | .null | .bool _ | .num _ | .bytes _ => false
def holdsPlaceList : List Value → Bool
  | [] => false
  | v :: vs => holdsPlace v || holdsPlaceList vs
def holdsPlaceEntries : List (String × Value) → Bool
  | [] => false
  | (_, v) :: es => holdsPlace v || holdsPlaceEntries es
end

/-- A canonical value's depth bound: a deeper one does not build. -/
def withinDepth (part : Part) (b : Built) : Except RecipeError Built :=
  if b.depth ≤ Cbor.maxDepth then .ok b else .error (.tooDeep part Cbor.maxDepth)

/-- `x` placed in a template `times` over. Each placing but one that drops a null is a level deeper, so the depth bound
ends it within 257 however many are asked for. -/
def wrap (part : Part) (template : Value) : (times : Nat) → Built → Except RecipeError Built
  | 0, x => .ok x
  | n + 1, x => (withinDepth part (fill x template)).bind (wrap part template n)

/-- The most copies a step makes (`max-proof-weight`), checked before any is made. -/
def maxCopies : Nat := 2 ^ 24

/-- An array of `n` of `x`. -/
def copies (part : Part) (n : { n : Nat // n ≤ maxCopies }) (x : Built) : Except RecipeError Built :=
  withinDepth part ⟨.arr (List.replicate n.val x.value), 1 + (if n.val = 0 then 0 else x.depth)⟩

/-! A recipe is read as its schema (`built-value` in `jlvm-vectors.cddl`) states it, before anything in it is decoded: at
each level an object of the schema's keys alone, then each field's type and range, a count before a template; then every
part's hex; and only then its CBOR. -/

/-- A part read by `read`: absent or of another type, it is refused by its place. -/
def part {α : Type} (at_ : Part) (read : Option Json → Option α) (j : Option Json) : Except RecipeError α :=
  match read j with
  | some a => .ok a
  | none => .error (.shape at_)

/-- An object with no key but `allowed`. A repeated key never gets here: the JSON reader refuses it. -/
def keysWithin (at_ : Part) (allowed : List String) (j : Json) : Except RecipeError Unit :=
  match j with
  | .obj fs => match fs.find? (fun f => !allowed.contains f.1) with
    | some (key, _) => .error (.unknownKey at_ key)
    | none => .ok ()
  | _ => .error (.shape at_)

/-- CDDL's `uint`, which is CBOR's: below 2^64. -/
def uint? (j : Option Json) : Option Nat := (nat? j).filter (· < 2 ^ 64)

/-- A step (`built-step`), its template as `α`: its hex, then the bytes. -/
inductive Step (α : Type) where
  | copies (n : { n : Nat // n ≤ maxCopies })
  | wrap (template : α) (times : Nat)

/-- A step's shape. One with `copies` is a `built-copies`, which has no other key; any other is a `built-wrap`. -/
def stepShape (step : Json × Nat) : Except RecipeError (Step String) := do
  let (j, i) := step
  match field j "copies" with
  | some count =>
    keysWithin (.step i) ["copies"] j
    let n ← part (.copies i) uint? (some count)
    if h : n ≤ maxCopies then pure (.copies ⟨n, h⟩) else throw (.tooManyCopies (.copies i) n maxCopies)
  | none =>
    keysWithin (.step i) ["template", "times"] j
    let times ← part (.times i) uint? (field j "times")
    pure (.wrap (← part (.template i) str? (field j "template")) times)

def stepBytes (step : Step String × Nat) : Except RecipeError (Step ByteArray) :=
  match step with
  | (.copies n, _) => .ok (.copies n)
  | (.wrap template times, i) => (.wrap · times) <$> (readLowerHex template).mapError (.hex (.template i))

/-- One step: a template filled `times` over, or an array of `copies`. A template that is the place itself, or has none, is
the same however many times it is filled. -/
def buildStep (x : Built) (step : Step ByteArray × Nat) : Except RecipeError Built :=
  match step with
  | (.copies n, i) => copies (.copies i) n x
  | (.wrap template times, i) => do
    let template ← (Cbor.decode template.toList).mapError (.cbor (.template i))
    if times = 0 ∨ template = .text "$" then pure x
    else if holdsPlace template then wrap (.template i) template times x
    else pure ⟨template, template.depth⟩

/-- A `built-value`: its leaf, then each step in order. -/
def buildValue (j : Json) : Except RecipeError Value := do
  keysWithin .recipe ["leaf", "steps"] j
  let leaf ← part .leaf str? (field j "leaf")
  let steps ← match field j "steps" with
    | none => pure []
    | some (.arr steps) => steps.zipIdx.mapM stepShape
    | some _ => throw (.shape .steps)
  let leaf ← (readLowerHex leaf).mapError (.hex .leaf)
  let steps ← steps.zipIdx.mapM stepBytes
  let leaf ← (Cbor.decode leaf.toList).mapError (.cbor .leaf)
  Built.value <$> steps.zipIdx.foldlM buildStep ⟨leaf, leaf.depth⟩

/- A null placed in a map is dropped, as every canonical map drops one: the second wrap then places `{}`. The depth and
the copies are bounded. -/
private def recipe (leaf template : String) (times : Nat) : Except RecipeError Value :=
  buildValue (.obj [("leaf", .str leaf), ("steps", .arr [.obj [("template", .str template), ("times", .num (times : Int))]])])

#guard (recipe "f6" "a1616b6124" 1).toOption == some (.map []) &&
  (recipe "f6" "a1616b6124" 2).toOption == some (.map [("k", .map [])]) &&
  (recipe "00" "816124" 256).toOption.isSome && (recipe "00" "8101" (2 ^ 60)).toOption == some (.arr [.num 1])
#guard recipe "00" "816124" 257 matches .error (.tooDeep (.template 0) 256)
#guard recipe "00" "816124" (2 ^ 60) matches .error (.tooDeep (.template 0) 256)
#guard copies (.copies 0) ⟨1, by decide⟩ ⟨.null, 256⟩ matches .error (.tooDeep (.copies 0) 256)
/- A leaf cut short and one that is no hex are two refusals, each with its cause; so are a template's. -/
#guard recipe "81" "816124" 1 matches .error (.cbor .leaf (.unexpectedEnd 1))
#guard recipe "8g" "816124" 1 matches .error (.hex .leaf (.notHex 0))
#guard recipe "00" "816" 1 matches .error (.hex (.template 0) (.oddLength 3))
/- The schema's rule field by field. Each case's leaf is hex but no CBOR, so a refusal of any other part came before
anything was decoded. -/
private def stepsOf (leaf : Json) (steps : Json) : Except RecipeError Value :=
  buildValue (.obj [("leaf", leaf), ("steps", steps)])
private def stepOf (fields : List (String × Json)) : Except RecipeError Value := stepsOf (.str "81") (.arr [.obj fields])

-- the recipe: an object, `leaf` and no key but `steps` beside it, whose value is an array
#guard buildValue (.arr []) matches .error (.shape .recipe)
#guard buildValue (.obj []) matches .error (.shape .leaf)
#guard buildValue (.obj [("steps", .arr [])]) matches .error (.shape .leaf)
#guard buildValue (.obj [("leaf", .str "81"), ("step", .arr [])]) matches .error (.unknownKey .recipe "step")
#guard buildValue (.obj [("leaf", .null), ("times", .null)]) matches .error (.unknownKey .recipe "times")
#guard (buildValue (.obj [("leaf", .str "00")])).toOption == some (.num 0)
#guard (stepsOf (.str "00") (.arr [])).toOption == some (.num 0)
#guard stepsOf .null .null matches .error (.shape .leaf)
#guard stepsOf (.num 0) (.arr []) matches .error (.shape .leaf)
#guard stepsOf (.str "81") .null matches .error (.shape .steps)
#guard stepsOf (.str "81") (.obj []) matches .error (.shape .steps)
-- a step: an object of `copies` alone, or of `template` and `times`
#guard stepsOf (.str "81") (.arr [.null]) matches .error (.shape (.step 0))
#guard stepsOf (.str "00") (.arr [.obj [("copies", .num 1), ("times", .num (-1))]]) matches
  .error (.unknownKey (.step 0) "times")
#guard stepOf [("copies", .num 1), ("times", .num (-1))] matches .error (.unknownKey (.step 0) "times")
#guard stepOf [("template", .str "00"), ("times", .num 1), ("copies", .num 1)] matches .error (.unknownKey (.step 0) "template")
#guard stepOf [("copies", .null), ("x", .null)] matches .error (.unknownKey (.step 0) "x")
#guard stepOf [("template", .str "00"), ("times", .num 1), ("x", .null)] matches .error (.unknownKey (.step 0) "x")
#guard stepOf [] matches .error (.shape (.times 0))
#guard stepOf [("template", .str "81")] matches .error (.shape (.times 0))
#guard stepOf [("times", .num 1)] matches .error (.shape (.template 0))
#guard stepsOf (.str "81") (.arr [.obj [("template", .str "81"), ("times", .num 1)], .obj []]) matches .error (.shape (.times 1))
-- a count: a whole number below 2^64, and of copies at most 2^24
#guard [.null, .str "1", .num (-1), .num (1 / 2), .num (2 ^ 64)].all fun (n : Json) =>
  stepOf [("template", .null), ("times", n)] matches .error (.shape (.times 0))
#guard [.null, .str "1", .num (-1), .num (1 / 2), .num (2 ^ 64)].all fun (n : Json) =>
  stepOf [("copies", n)] matches .error (.shape (.copies 0))
#guard (recipe "00" "8101" (2 ^ 64 - 1)).toOption == some (.arr [.num 1])
#guard stepOf [("copies", .num (2 ^ 24 + 1))] matches .error (.tooManyCopies (.copies 0) 16777217 16777216)
#guard (stepsOf (.str "00") (.arr [.obj [("copies", .num 2)]])).toOption == some (.arr [.num 0, .num 0])
#guard (stepsOf (.str "00") (.arr [.obj [("copies", .num 0)]])).toOption == some (.arr [])
-- a template: text, and hex in lower case, as the leaf's
#guard stepOf [("template", .num 0), ("times", .num 1)] matches .error (.shape (.template 0))
#guard recipe "81" "8g" 1 matches .error (.hex (.template 0) (.notHex 0))
#guard recipe "81" "F6" 1 matches .error (.hex (.template 0) (.notHex 0))
#guard recipe "F6" "00" 1 matches .error (.hex .leaf (.notHex 0))

end Jlvm.Cases
