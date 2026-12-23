import Jlvm
import Jlvm.Crypto.FamilyWire
import Jlvm.VectorFile

/-
Runs the Lean model against the pinned vectors:
- shared/vectors/canonical_encoding_v4.json: every `json` row (strict parsing, then canonical CBOR, or the kind of
  the refusal the row holds whole), every `cborRejections` row through the decoder (the refusal's kind), and each
  accepted encoding decoded back;
- shared/vectors/jlvm_v6.json: every case, comparing the outcome (the value's canonical CBOR, or the
  error's kind and `op`, or a cryptographic operation's error whole), the gas used and the warning kinds and preview contents in order; every `decodings` row (a
  canonical form read as a program) and every `aliases` row (its canonical form and its identity);
- shared/vectors/zk_jlvm_v6.json: every call run as the guest runs it, and all its statement commits.
-/

open Jlvm Jlvm.Json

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

def hexDigit (n : Nat) : Char := if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)

def toHex (bs : List UInt8) : String :=
  String.ofList (bs.flatMap (fun b => [hexDigit (b.toNat / 16), hexDigit (b.toNat % 16)]))

def fromHex (s : String) : Option (List UInt8) :=
  let rec go : List Char → Option (List UInt8)
    | [] => some []
    | a :: b :: rest => do
      let x ← hexVal a
      let y ← hexVal b
      pure (UInt8.ofNat (x * 16 + y) :: (← go rest))
    | [_] => none
  go s.toList

mutual
/-- The operations a program's text calls: `j` stands where an expression does. A `literal` and a `var`'s default are
values, and the keys of an `object`, or of any map expression, are the result's own. An `object` of anything but fields
and a `var` of a wrong shape are refused before anything in them is read as an expression, so nothing in them is called. -/
def opsIn : Json → List Op
  | .arr xs => opsInList xs
  | .obj [("literal", _)] => []
  | .obj [("object", .obj fs)] => opsInFields fs
  | .obj [("object", _)] => []
  | .obj [("var", .arr [p])] => opsIn p
  | .obj [("var", .arr [p, d])] => if (defaultJson d).isSome then opsIn p else []
  | .obj [("var", .arr _)] => []
  | .obj [(k, a)] => (opNamed k).toList ++ opsIn a
  | .obj fs => opsInFields fs
  | .null | .bool _ | .num _ | .str _ => []
def opsInList : List Json → List Op
  | [] => []
  | x :: xs => opsIn x ++ opsInList xs
def opsInFields : List (String × Json) → List Op
  | [] => []
  | (_, x) :: fs => opsIn x ++ opsInFields fs
end

mutual
/-- `opsIn` for a program's canonical form (`jlvm.cddl`): the operations of its nodes, not of its literals and defaults,
whatever maps they hold. -/
def opsInForm : Value → List Op
  | .map [("op", .text name), ("args", .arr as)] => (Op.ofWire name).toList ++ opsInForms as
  | .map [("arg", a), ("spread", .text name)] => (Op.ofWire name).toList ++ opsInForm a
  | .map [("path", p)] => opsInForm p
  | .map [("path", p), ("default", _)] => opsInForm p
  | .map [("arr", .arr xs)] => opsInForms xs
  | .map [("map", .map es)] => opsInFormFields es
  | _ => []
def opsInForms : List Value → List Op
  | [] => []
  | x :: xs => opsInForm x ++ opsInForms xs
def opsInFormFields : List (String × Value) → List Op
  | [] => []
  | (_, x) :: es => opsInForm x ++ opsInFormFields es
end

/-- The operations of the program an evaluation is given, text or canonical CBOR: none when it does not read as either,
since its outcome is then the parser's or the decoder's. -/
def opsOf : Input → List Op
  | .text s =>
    match Json.parse s with
    | .ok j => opsIn j
    | .error _ => []
  | .cbor b =>
    match Cbor.decode b with
    | .ok (.map [("expr", e), ("jlvm", _)]) => opsInForm e
    | .ok _ | .error _ => []

/- A key that spells an operation is not a call where it is the result's own, and a call under a key that spells `literal`
is one. A canonical form is read the same way. -/
#guard opsOf (.text "{\"object\":{\"sha256\":1}}") == []
#guard opsOf (.text "{\"object\":{\"literal\":{\"sha256\":\"0x\"}}}") == [.sha256]
#guard opsOf (.text "{\"literal\":{\"sha256\":\"0x\"}}") == []
#guard opsOf (.text "{\"var\":[\"a\",{\"literal\":{\"sha256\":1}}]}") == []
#guard opsOf (.text "{\"object\":[{\"sha256\":\"0x\"}]}") == []
#guard opsOf (.text "{\"var\":[{\"sha256\":\"0x\"},1,2]}") == []
#guard opsOf (.text "{\"var\":[{\"sha256\":\"0x\"},[1]]}") == []
#guard opsOf (.text "{\"var\":[{\"sha256\":\"0x\"},1]}") == [.sha256]
#guard ["{\"object\":{\"sha256\":1}}", "{\"object\":{\"literal\":{\"sha256\":\"0x\"}}}", "{\"+\":{\"var\":[[{\"hex\":\"0x\"}],1]}}"].map
    (fun s => (readProgram s).toOption.map (fun e => opsOf (.cbor (Cbor.encode (canonicalForm e))))) ==
  [some [], some [.sha256], some [.add, .hex]]

/-- Whether a case gives its program or its data as canonical CBOR (`programCbor`, `dataCbor`). -/
def givenAsCbor (case : Json) : Bool :=
  (field case "programCbor").isSome || (field case "dataCbor").isSome

def hasBuilt (case : Json) : Bool := (field case "built").isSome

/-- A row's kind, read from its text: `none` for text the schema does not name. -/
def ErrorKind.ofWire : String → Option ErrorKind
  | "Malformed" => some .malformed
  | "Type" => some .type
  | "Arity" => some .arity
  | "Arithmetic" => some .arithmetic
  | "Domain" => some .domain
  | "Crypto" => some .crypto
  | "Limit" => some .limit
  | "OutOfGas" => some .outOfGas
  | _ => none

/-- An outcome as this check compares it: a value's canonical CBOR, or an error's kind and its site where it has one, an
`Arity`'s counts, or an `OutOfGas` with the gas it had available, as the schema has it.
The error's typed reason is modelled for the cryptographic operations alone (`docs/guides/parity.md`): an error of one of
theirs is compared whole, as `jlvm-error` writes it (`refused`). The gas an `OutOfGas` would have needed is not
compared: the schema has no field for it (`jlvm-errors.cddl`), so no row records it, and `Eval.lean`'s guards pin the
model's instead. `otherValue` is the model's alone: a value whose encoding has another length than the row's, or where the
row expects an error, reported by its length and never written out, since it may be past 2^31 bytes. -/
inductive RowOutcome where
  | value (cbor : List UInt8)
  | error (kind : ErrorKind) (site : Option Site)
  | arity (site : Site) (expected : ArgumentCount) (actual : Nat)
  | outOfGas (available : Nat)
  | refused (error : Value)
  | otherValue (length : Nat)
  deriving DecidableEq, Repr

/-- The outcome as text, for the report alone. -/
def RowOutcome.render : RowOutcome → String
  | .value bs => "cbor:" ++ toHex bs
  | .error k (some s) => s!"error:{k.wire}:{s.wire}"
  | .error k none => s!"error:{k.wire}"
  | .arity s expected actual => s!"error:{ErrorKind.arity.wire}:{s.wire}:expected {repr expected}:actual {actual}"
  | .outOfGas available => s!"error:{ErrorKind.outOfGas.wire}:{available}"
  | .refused e => s!"error:{repr e}"
  | .otherValue length => s!"a value of {length} encoded bytes"

/-- The model's error as compared: its kind, and the typed site the model gives it. -/
def errOutcome : Err → RowOutcome
  | .malformed => .error .malformed none
  | .type site => .error .type (some site)
  | .arity site expected actual => .arity site expected actual
  | .arithmetic site => .error .arithmetic (some site)
  | .domain site => .error .domain (some site)
  | .limit => .error .limit none
  | .crypto refusal => .refused refusal.wire

/-- A run's value, against what its row expects: encoded only where the row expects a value of that length. -/
def valueOutcome (want : RowOutcome) (v : Value) : RowOutcome :=
  let length := Cbor.encodedLength v
  match want with
  | .value cbor => if cbor.length = length then .value (Cbor.encode v) else .otherValue length
  | .error _ _ | .arity _ _ _ | .outOfGas _ | .refused _ | .otherValue _ => .otherValue length

/-- A run's outcome, against what its row expects. -/
def outcomeOf (want : RowOutcome) : Except Fault Value → RowOutcome
  | .ok v => valueOutcome want v
  | .error (.outOfGas _ available) => .outOfGas available
  | .error (.err e) => errOutcome e

/-- An `Arity`'s expected count, read: `none` for anything but the three shapes the schema has. -/
def argumentCount (j : Json) : Option ArgumentCount :=
  match j with
  | .obj fs => do
    match (← str? (fs.lookup "kind")), fs.length with
    | "Exactly", 2 => .exactly <$> nat? (fs.lookup "count")
    | "Between", 3 => do pure (.between (← nat? (fs.lookup "min")) (← nat? (fs.lookup "max")))
    | "AtLeast", 2 => .atLeast <$> nat? (fs.lookup "min")
    | _, _ => none
  | _ => none

/-- The kind of error a row expects, if it expects one. -/
def expectedKind (o : Json) : Option ErrorKind := (str? ((field o "error").bind (field · "kind"))).bind ErrorKind.ofWire

/-- The site a row's error names, if it names one the schema has. -/
def expectedSite (o : Json) : Option Site := (str? ((field o "error").bind (field · "op"))).bind Site.ofWire

/-- Whether a row expects a cryptographic operation's own refusal. -/
def refusesCrypto (o : Json) : Bool :=
  match expectedSite o with
  | some (.op op) => op.crypto?.isSome
  | some .var | none => false

/-- A row's outcome, read: a `cbor` of hex text, or an `error` of a kind the schema names whose `op`, where present,
names a site, an `Arity` with its site and both counts, the whole error where that site is a cryptographic operation,
or an `OutOfGas` with its `available`. Anything else, both or
neither among them, is `none`: a malformed row, never a sentinel to compare. -/
def expected (o : Json) : Option RowOutcome :=
  match field o "cbor", field o "error" with
  | some (.str h), none => (fromHex h).map RowOutcome.value
  | none, some e => do
    let k ← expectedKind o
    if refusesCrypto o then return .refused (Json.toCanonical e)
    match k, field e "op" with
    | .outOfGas, none => (nat? (field e "available")).map .outOfGas
    | .outOfGas, some _ => none
    | .arity, op => do
      let site ← (str? op).bind Site.ofWire
      pure (.arity site (← (field e "expected").bind argumentCount) (← nat? (field e "actual")))
    | _, none => pure (.error k none)
    | _, some (.str op) => (Site.ofWire op).map (.error k ∘ some)
    | _, some _ => none
  | _, _ => none

/-- A surface value (data, a binding): the strict parser, then `0x`-hex strings as bytes. -/
def surface (text : String) : Except Err Value :=
  match Json.parse text with
  | .ok j => .ok (Json.toValue j)
  | .error _ => .error .malformed

/-- `jlvm-warning-kind` (jlvm-errors.cddl). -/
inductive WarningKind where
  | ambiguousPath
  deriving DecidableEq, Repr

/-- A row's warning kind, read from its text: `none` for text the schema does not name. -/
def WarningKind.ofWire : String → Option WarningKind
  | "AmbiguousPath" => some .ambiguousPath
  | _ => none

/-- A warning as `jlvm-errors.cddl`'s `jlvm-warning` has it: its kind, and its path's preview, head and length. -/
structure WarningView where
  kind : WarningKind
  head : String
  length : Nat
  deriving DecidableEq, Repr

/-- The model records one kind of warning, an ambiguous path's preview. -/
def warningView (p : String × Nat) : WarningView := ⟨.ambiguousPath, p.1, p.2⟩

def expectedWarnings (case : Json) : Option (List WarningView) := do
  let some (.arr rows) := field case "warnings" | none
  rows.mapM fun w => do
    let kind ← (str? (field w "kind")).bind WarningKind.ofWire
    let path ← field w "path"
    let head ← str? (field path "head")
    let length ← nat? (field path "length")
    pure ⟨kind, head, length⟩

/--
A case's bindings in code-point order of their names, the order every harness reads them in (`jlvm-vectors.cddl`
`env`): none when the row has no `env`; an `env` that is not an object, or a binding that is not text, is a malformed
row, never a binding left out.
-/
def bindingTexts (case : Json) : Option (List (String × String)) :=
  match field case "env" with
  | none => some []
  | some (.obj fs) => sortFields <$> fs.mapM (fun (k, v) => (k, ·) <$> str? (some v))
  | some _ => none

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
def withinDepth (b : Built) : Option Built := if b.depth ≤ Cbor.maxDepth then some b else none

/-- `x` placed in a template `times` over. Each placing but one that drops a null is a level deeper, so the depth bound
ends it within 257 however many are asked for. -/
def wrap (template : Value) : (times : Nat) → Built → Option Built
  | 0, x => some x
  | n + 1, x => (withinDepth (fill x template)).bind (wrap template n)

/-- The most copies a step makes (`max-proof-weight`), checked before any is made. -/
def maxCopies : Nat := 2 ^ 24

def copies (n : Nat) (x : Built) : Option Built :=
  if n ≤ maxCopies then withinDepth ⟨.arr (List.replicate n x.value), 1 + (if n = 0 then 0 else x.depth)⟩ else none

/-- Canonical CBOR given as hex text. -/
def cborValue (j : Json) (k : String) : Option Value := do
  let bytes ← (str? (field j k)).bind fromHex
  (Cbor.decode bytes).toOption

/-- One step of a `built-value` (`jlvm-vectors.cddl`): a template filled `times` over, or an array of `copies`. A
template that is the place itself, or has none, is the same however many times it is filled. -/
def buildStep (x : Built) (step : Json) : Option Built :=
  match field step "copies" with
  | some n => (nat? (some n)).bind (copies · x)
  | none => do
    let template ← cborValue step "template"
    let times ← nat? (field step "times")
    if times = 0 ∨ template = .text "$" then pure x
    else if holdsPlace template then wrap template times x
    else pure ⟨template, template.depth⟩

/-- A `built-value`: its leaf, then each step in order. -/
def buildValue (j : Json) : Option Value := do
  let leaf ← cborValue j "leaf"
  let start : Built := ⟨leaf, leaf.depth⟩
  match field j "steps" with
  | none => pure leaf
  | some (.arr steps) => Built.value <$> steps.foldlM buildStep start
  | some _ => none

/- A null placed in a map is dropped, as every canonical map drops one: the second wrap then places `{}`. The depth and
the copies are bounded. -/
#guard
  let recipe (leaf template : String) (times : Nat) := buildValue (.obj [("leaf", .str leaf),
    ("steps", .arr [.obj [("template", .str template), ("times", .num (times : Int))]])])
  recipe "f6" "a1616b6124" 1 == some (.map []) && recipe "f6" "a1616b6124" 2 == some (.map [("k", .map [])]) &&
    (recipe "00" "816124" 256).isSome && (recipe "00" "816124" 257).isNone &&
    (recipe "00" "816124" (2 ^ 60)).isNone && recipe "00" "8101" (2 ^ 60) == some (.arr [.num 1])
#guard (copies (maxCopies + 1) ⟨.null, 0⟩).isNone && (copies 1 ⟨.null, 256⟩).isNone

/-- A case's `built` bindings: none when the row has no `built`. -/
def builtBindings (case : Json) : Option (List (String × Value)) :=
  match field case "built" with
  | none => some []
  | some (.obj fs) => fs.mapM (fun (k, v) => (k, ·) <$> buildValue v)
  | some _ => none

/-- A program or data as the row gives it: the canonical CBOR it holds, or else its text. -/
def inputOf (case : Json) (text cbor : String) : Option Input :=
  match field case cbor with
  | none => .text <$> str? (field case text)
  | some h => .cbor <$> (str? (some h)).bind fromHex

/-- A case's gas limit: the file's when the row has none; one that is not a natural number is a malformed row. -/
def gasLimitOf (case : Json) (fileLimit : Nat) : Option Nat :=
  match field case "gasLimit" with
  | none => some fileLimit
  | some j => nat? (some j)

/-- A case run, its outcome read against what the row expects (`outcomeOf`). -/
def runCase (case : Json) (program : Input) (fileLimit : Nat) (want : RowOutcome) :
    Option (RowOutcome × Nat × List WarningView) := do
  let data ← inputOf case "data" "dataCbor"
  let env ← bindingTexts case
  let built ← builtBindings case
  let limit ← gasLimitOf case fileLimit
  -- as every harness does: each binding's text first, the first refusal the outcome, with no gas
  -- (jlvm-vectors.cddl); then one evaluation of the program and the data as given, in jlvm.md section 7's order
  match env.mapM (fun (k, v) => do pure (k, ← surface v)) with
  | .error e => pure (errOutcome e, 0, [])
  | .ok bs =>
    let o := evaluateInputs program data (bs ++ built) limit
    pure (outcomeOf want o.result, o.gasUsed, o.warnings.map warningView)

/-- A run as text, for the report alone. -/
def showRun (r : RowOutcome × Nat × List WarningView) : String :=
  s!"{r.1.render}, gas {r.2.1}, warnings {repr r.2.2}"

/-- A `decodings` row: its form read as a program, whose canonical CBOR, or whose refusal, is the row's outcome. -/
def checkDecoding (r : Json) : Bool :=
  match (field r "form").bind buildValue, (field r "outcome").bind expected with
  | some form, some want =>
    want == match ofCanonical form with
      | .ok e => valueOutcome want (canonicalForm e)
      | .error e => errOutcome e
  | _, _ => false

/-- An `aliases` row: the program and the one with the operation's own name have the row's canonical form. -/
def checkAlias (r : Json) : Bool :=
  let form (k : String) : Option (List UInt8) := do
    let e ← (readProgram (← str? (field r k))).toOption
    pure (Cbor.encode (canonicalForm e))
  match (str? (field r "cbor")).bind fromHex with
  | some want => form "program" == some want && form "own" == some want
  | none => false

/-- Whether the identity of each of an `aliases` row's two programs is the row's: empty for a row that cannot be read. -/
def checkIdentities (r : Json) : List Bool :=
  let checks : Option (List Bool) := do
    let want ← (str? (field r "id")).bind fromHex
    ["program", "own"].mapM fun k => do
      let e ← (readProgram (← str? (field r k))).toOption
      pure ((identity .sha256 e).val == want)
  checks.getD []

/-- Whether a program's canonical form, written and read back as CBOR, has that form again: `none` for text that is no
program. -/
def rereads (program : String) : Option Bool :=
  match readProgram program with
  | .error _ => none
  | .ok e =>
    let bytes := Cbor.encode (canonicalForm e)
    match (Cbor.decode bytes).toOption.bind (fun v => (ofCanonical v).toOption) with
    | some e' => some (Cbor.encode (canonicalForm e') == bytes)
    | none => some false

/-! A program's text that the parser refuses decides its case. `Json.Error` is a kind alone, so each case's whole cause
is stated here: its kind is the parser's, and its rendering is what the row records. -/

/-- `json-syntax-reason`, those the cases have. -/
inductive SyntaxReason where
  | expectedCommaOrBrace | trailingContent

/-- `number-bound`, without the limit. -/
inductive NumberBound where
  | digits (n : Nat)
  | scale (n : Int)
  | exponents (n : Nat)

/-- A refusal of `Json.parse` with what its error holds. -/
inductive TextCause where
  | syntax (offset : Nat) (reason : SyntaxReason)
  | invalidNumber (offset length : Nat) (bound : NumberBound)
  | integerTooWide
  | unpairedSurrogate
  | duplicateKey (key : String)
  | depthExceeded

def TextCause.kind : TextCause → Json.Error
  | .syntax _ _ => .syntax
  | .invalidNumber _ _ _ => .invalidNumber
  | .integerTooWide => .integerTooWide
  | .unpairedSurrogate => .unpairedSurrogate
  | .duplicateKey _ => .duplicateKey
  | .depthExceeded => .depthExceeded

def SyntaxReason.wire : SyntaxReason → Value
  | .expectedCommaOrBrace => .text "expectedCommaOrBrace"
  | .trailingContent => .text "trailingContent"

def NumberBound.wire : NumberBound → Value
  | .digits n => Crypto.Wire.kind "Digits" [("digits", .int n), ("limit", .int maxDigits)]
  | .scale n => Crypto.Wire.kind "Scale" [("scale", .int n), ("limit", .int maxDigits)]
  | .exponents n => Crypto.Wire.kind "Exponents" [("exponents", .int n), ("limit", .int maxJsonExponents)]

/-- The whole `jlvm-error` of a program refused for this cause. Its keys here are short enough to preview whole. -/
def TextCause.wire (cause : TextCause) : Value :=
  let malformed (name : String) (fields : List (String × Value)) :=
    Crypto.Wire.kind "Malformed" [("reason", Crypto.Wire.kind "Canonical" [("cause", Crypto.Wire.kind name fields)])]
  match cause with
  | .syntax offset reason => malformed "JsonSyntax" [("offset", .int offset), ("reason", reason.wire)]
  | .invalidNumber offset length bound =>
    malformed "InvalidNumber" [("offset", .int offset), ("length", .int length), ("bound", bound.wire)]
  | .integerTooWide => malformed "IntegerTooWide" [("limit", .int maxIntegerBits)]
  | .unpairedSurrogate => malformed "UnpairedSurrogate" []
  | .duplicateKey key =>
    malformed "DuplicateKey" [("key", Value.mapOf [("head", .text key), ("length", .int key.utf8ByteSize)])]
  | .depthExceeded => Crypto.Wire.kind "Limit" [("reason", Crypto.Wire.kind "CanonicalDepth" [("max", .int maxDepth)])]

/-- Every case whose program the parser refuses, in file order. -/
def refusedTexts : List (String × TextCause) := [
  ("dilf4s input charges: a literal too wide for a value is refused after its exponent's charge: 9e9999",
    .integerTooWide),
  ("dilf4s input charges: a scale past the bound is refused before any exponent charge: 1e10001",
    .invalidNumber 0 7 (.scale (-10001))),
  ("dilf4s input charges: a program's text that is not JSON, at the byte charges, is Malformed",
    .syntax 10 .expectedCommaOrBrace),
  ("dilf4s input charges: the program is read before the data: both not JSON, the program's refusal",
    .syntax 10 .expectedCommaOrBrace),
  ("dilf4s surface: a repeated member name is refused", .duplicateKey "a"),
  ("dilf4s surface: a repeated member name is refused when its first value is null", .duplicateKey "a"),
  ("dilf4s surface: a repeated member name inside a literal is refused", .duplicateKey "a"),
  ("dilf4s surface: a repeated operation name is refused", .duplicateKey "+"),
  ("dilf4s surface: a repeated member name in an object expression is refused", .duplicateKey "k"),
  ("dilf4s surface: a member name with an unpaired surrogate is refused", .unpairedSurrogate),
  ("dilf4s surface: trailing content is refused", .syntax 14 .trailingContent),
  ("dilf4s surface: a literal of 10,001 significant digits is refused", .invalidNumber 22 10001 (.digits 10001)),
  ("dilf4s surface: a path of 10,001 digits is refused", .invalidNumber 8 10001 (.digits 10001)),
  ("dilf4s surface: a literal with a 10,001-digit exponent is refused", .invalidNumber 22 10003 (.digits 10001)),
  ("dilf4s surface: a literal 9e9999, of 33220 bits, is refused", .integerTooWide),
  ("dilf4s surface: a literal -9e9999, of 33220 bits, is refused", .integerTooWide),
  ("dilf4s surface: a literal 1e10000 is refused", .integerTooWide),
  ("dilf4s surface: a literal of 10,000 nines, of 33220 bits, is refused", .integerTooWide),
  ("dilf4s surface: a literal of 10,000 digits times 10^10000 is refused", .integerTooWide),
  ("dilf4s surface: a path written 9e9999 is refused", .integerTooWide),
  ("dilf4s surface: text nested 257 levels deep is Limit", .depthExceeded),
  ("dilf4s JSON exponent budget: a program past it is refused", .invalidNumber 11740 6 (.exponents 16778322))]

/-- Whether a case the parser refuses is of its stated cause's kind and records that cause whole, and nothing else. -/
def checkRefusedText (name : String) (kind : Json.Error) (case : Json) : Bool :=
  match refusedTexts.lookup name, (field case "outcome").bind expected, (field case "outcome").bind (field · "error") with
  | some cause, some _, some recorded => cause.kind == kind && cause.wire == Json.toCanonical recorded
  | _, _, _ => false

/-- SHA-256 of the canonical CBOR of every case's name, in file order: a case dropped, replaced or renamed changes it. -/
def caseNames : String := "cc1640ebc69d8910af1499629e468567cc1ba839498284eec05c1e8931af9bdc"

/-- What a case's row must record: that it runs out at a limit, its own or the file's, all of it available and used, or
a refusal whole. -/
inductive Pinned where
  | exhausted (limit : Nat)
  | refused (op : Crypto.CurveOp) (reason : Crypto.CurveReason)

/-- Cases whose row would still agree with a run if both it and its limit or its program changed. -/
def pinnedCases : List (String × Pinned) := [
  ("metakit gas oog: poseidon size pre-charge at 400", .exhausted 32122),
  ("metakit gas oog: sigma_verify threshold below its base at 44999", .exhausted 283473),
  ("dilf4s proof weight: merkle_verify, 508400 padded digests, at the default limit: out of gas", .exhausted 16777216),
  ("contract multisig_wallet: an unrecoverable signature is an error", .refused .ecrecover .noRecoveredKey),
  ("dilf4s sigma_verify: 4097 leaves, 17 ors of 241: refused at the 4097th leaf",
    .refused .sigmaVerify (.refused .argument (.sigma (.invalidProposition (.leaves 4096))))),
  ("dilf4s sigma_verify: heavier than the heaviest valid proposition: refused before it is decoded",
    .refused .sigmaVerify (.refused .argument (.sigma (.invalidProposition (.weight 7900416)))))]

def Pinned.holds (p : Pinned) (fileLimit : Nat) (case : Json) : Bool :=
  let recorded := (field case "outcome").bind expected
  match p with
  | .exhausted limit => gasLimitOf case fileLimit == some limit && recorded == some (.outOfGas limit) &&
    nat? (field case "gasUsed") == some limit
  | .refused op reason => recorded == some (.refused (Crypto.CurveRefusal.wire op (.crypto reason)))

def checkJlvm (path : String) : Run Bool := do
  let file ← readFile path
  let fileLimit ← match nat? (field file "gasLimit") with
    | some limit => pure limit
    | none => throw (.noGasLimit path)
  let cases := match field file "cases" with
    | some (.arr xs) => xs
    | _ => []
  let mut givenCbor := 0
  let mut givenBuilt := 0
  let mut rereadCount := 0
  let mut passed := 0
  let mut failures : Array String := #[]
  let mut errors := 0
  let mut outOfGas := 0
  let mut arities := 0
  let mut refusals := 0
  let mut calling : Array (List Op) := #[]
  let mut unparsed : Array String := #[]
  for c in cases do
    let program := (str? (field c "program")).getD ""
    match rereads program with
    | some true => rereadCount := rereadCount + 1
    | some false => failures := failures.push s!"{(str? (field c "name")).getD "(unnamed)"}: its canonical form does not read back"
    | none => pure ()
    let name := (str? (field c "name")).getD "(unnamed)"
    if let some (.error kind) := (str? (field c "program")).map Json.parse then
      unparsed := unparsed.push name
      if !checkRefusedText name kind c then failures := failures.push s!"{name}: another cause of its text's refusal"
    match inputOf c "program" "programCbor" with
    | none => failures := failures.push s!"{name}: an unreadable program"
    | some input =>
      if givenAsCbor c then givenCbor := givenCbor + 1
      if hasBuilt c then givenBuilt := givenBuilt + 1
      let want : Option (RowOutcome × Nat × List WarningView) := do
        let o ← (field c "outcome").bind expected
        let gas ← nat? (field c "gasUsed")
        let warnings ← expectedWarnings c
        pure (o, gas, warnings)
      let outcome := (field c "outcome").getD .null
      let kind := expectedKind outcome
      if refusesCrypto outcome then refusals := refusals + 1
      calling := calling.push (opsOf input)
      if kind.isSome then errors := errors + 1
      if kind == some .arity then arities := arities + 1
      if kind == some .outOfGas then outOfGas := outOfGas + 1
      match want, want.bind (runCase c input fileLimit ·.1) with
      | some expected, some got =>
        if got == expected then passed := passed + 1
        else failures := failures.push s!"{name}: got {showRun got}, want {showRun expected}"
      | _, _ => failures := failures.push s!"{name}: unreadable case, outcome, gas or warnings"
  let rows (k : String) : List Json := match field file k with
    | some (.arr xs) => xs
    | _ => []
  for (kind, check) in [("decodings", checkDecoding), ("aliases", checkAlias)] do
    for r in rows kind do
      if !check r then
        failures := failures.push s!"{kind}: {((str? (field r "name")).or (str? (field r "alias"))).getD "(unnamed)"}"
  let identities := (rows "aliases").flatMap checkIdentities
  if identities.contains false then failures := failures.push s!"aliases: {identities.count false} identities differ"
  IO.println s!"jlvm_v6.json: {cases.length} cases ({cases.length - errors} values, {errors} errors, {outOfGas} of them OutOfGas, {arities} Arity and {refusals} a cryptographic operation's, compared whole; {givenCbor} given as canonical CBOR, {givenBuilt} with built bindings), {passed} pass; {rereadCount} canonical forms read back; {(rows "decodings").length} decodings, {(rows "aliases").length} aliases with {identities.length} identities; {unparsed.size} programs refused as text, by their whole cause; {failures.size} fail"
  for f in failures.toList.take 40 do IO.println s!"  FAIL {f}"
  let calls := Op.every.filterMap (fun o => o.crypto?.map (fun _ => (o, (calling.filter (·.contains o)).size)))
  IO.println s!"  cases calling each cryptographic operation: {", ".intercalate (calls.map (fun (o, n) => s!"{o.wire} {n}"))}"
  let callsWanted : List (Op × Nat) := [(.sha256, 29), (.sha3_256, 29), (.keccak256, 37), (.blake2b256, 34),
    (.ed25519Verify, 34), (.ed25519VerifyStrict, 34), (.secp256k1Verify, 29), (.bip340Verify, 30), (.ecrecover, 33),
    (.blsVerify, 34), (.blsAggregateVerify, 35), (.poseidon, 39), (.pmtVerify, 55), (.groth16Verify, 37),
    (.ecvrfVerify, 33), (.bn254Add, 31), (.bn254Mul, 33), (.bn254Pairing, 34), (.schnorrVerify, 39), (.sigmaVerify, 89),
    (.merkleVerify, 37), (.merkleConsistencyVerify, 29), (.trieVerify, 69), (.triePrefixVerify, 32),
    (.trieRangeVerify, 36)]
  if calls != callsWanted then IO.println "  FAIL cases calling each cryptographic operation: other counts"
  let names := cases.map fun c => str? (field c "name")
  let namesPinned := !names.contains none &&
    toHex (Crypto.Algorithm.sha256.hash (Cbor.encode (.arr (names.filterMap (·.map .text))))).val == caseNames
  if !namesPinned then IO.println "  FAIL the cases' names: not those pinned"
  let unpinned := pinnedCases.filter fun (name, p) =>
    !(cases.filter (fun c => str? (field c "name") == some name)).any (p.holds fileLimit)
  for (name, _) in unpinned do IO.println s!"  FAIL {name}: not what is pinned"
  let refusedNames := unparsed.toList == refusedTexts.map (·.1)
  if !refusedNames then IO.println s!"  FAIL programs refused as text: {unparsed}"
  let counts := [("cases", cases.length, 3615), ("given as canonical CBOR", givenCbor, 22),
    ("with built bindings", givenBuilt, 33), ("values", cases.length - errors, 1223), ("errors", errors, 2392),
    ("OutOfGas", outOfGas, 38), ("Arity", arities, 1210), ("cryptographic refusals", refusals, 765),
    ("canonical forms read back", rereadCount, 3538), ("decodings", (rows "decodings").length, 37),
    ("aliases", (rows "aliases").length, 4), ("identities compared", identities.length, 8),
    ("programs refused as text", unparsed.size, 22)]
  for (label, got, want) in counts do
    if got != want then IO.println s!"  FAIL {label}: got {got}, want {want}"
  pure (failures.isEmpty && passed == cases.length && calls == callsWanted && refusedNames && namesPinned &&
    unpinned.isEmpty && counts.all (fun (_, got, want) => got == want))

/-- A call of zk_jlvm_v6.json run, and whether its statement and public values are the row's. -/
def checkCall (c : Json) : Option (Bool × Bool) := do
  let program ← (readProgram (← str? (field c "program"))).toOption
  let data ← (surface (← str? (field c "data"))).toOption
  let bindings ← (← bindingTexts c).mapM fun (k, v) => (k, ·) <$> (surface v).toOption
  let got ← (statement program data bindings (← nat? (field c "gasLimit"))).toOption
  let want := Json.toCanonical (← field c "statement")
  pure (Value.mapOf (got.fields Crypto.Wire.digest) == want,
    some got.publicValues == (str? (field c "publicValues")).bind fromHex)

/-- The calls of zk_jlvm_v6.json, each run as the guest runs it. A pinned proof is checked by CryptoCheck.lean. -/
def checkCalls (path : String) : Run Bool := do
  let file ← readFile path
  let calls := match field file "calls" with
    | some (.arr xs) => xs
    | _ => []
  let mut passed := 0
  for c in calls do
    let result := checkCall c
    if result == some (true, true) then passed := passed + 1
    else IO.println s!"  FAIL {(str? (field c "name")).getD "(unnamed)"}: (statement, public values) {repr result}"
  IO.println s!"zk_jlvm_v6.json: {calls.length} calls, {passed} statements and public values as committed"
  if calls.length != 10 then IO.println s!"  FAIL calls: got {calls.length}, want 10"
  pure (passed == 10 && calls.length == 10)

/-- `canonical-error-kind` (codec-errors.cddl). -/
inductive CanonicalKind where
  | unpairedSurrogate | duplicateKey | rationalTooWide | integerTooWide | jsonSyntax | invalidNumber
  | notJsonRepresentable | typeMismatch | unexpectedEnd | trailingBytes | depthExceeded | nonCanonical | unsupported
  | invalidUtf8
  deriving DecidableEq, Repr

/-- A row's kind, read from its text: `none` for text the schema does not name. -/
def CanonicalKind.ofWire : String → Option CanonicalKind
  | "UnpairedSurrogate" => some .unpairedSurrogate
  | "DuplicateKey" => some .duplicateKey
  | "RationalTooWide" => some .rationalTooWide
  | "IntegerTooWide" => some .integerTooWide
  | "JsonSyntax" => some .jsonSyntax
  | "InvalidNumber" => some .invalidNumber
  | "NotJsonRepresentable" => some .notJsonRepresentable
  | "TypeMismatch" => some .typeMismatch
  | "UnexpectedEnd" => some .unexpectedEnd
  | "TrailingBytes" => some .trailingBytes
  | "DepthExceeded" => some .depthExceeded
  | "NonCanonical" => some .nonCanonical
  | "Unsupported" => some .unsupported
  | "InvalidUtf8" => some .invalidUtf8
  | _ => none

/-- The kind of a refusal of the model's JSON reader. -/
def CanonicalKind.ofJson : Jlvm.Json.Error → CanonicalKind
  | .syntax => .jsonSyntax
  | .depthExceeded => .depthExceeded
  | .invalidNumber => .invalidNumber
  | .integerTooWide => .integerTooWide
  | .rationalTooWide => .rationalTooWide
  | .unpairedSurrogate => .unpairedSurrogate
  | .duplicateKey => .duplicateKey

/-- The kind of a refusal of the model's CBOR decoder. -/
def CanonicalKind.ofCbor : Jlvm.Cbor.Error → CanonicalKind
  | .unexpectedEnd => .unexpectedEnd
  | .nonCanonical => .nonCanonical
  | .unsupported => .unsupported
  | .invalidUtf8 => .invalidUtf8
  | .depthExceeded => .depthExceeded
  | .integerTooWide => .integerTooWide
  | .rationalTooWide => .rationalTooWide
  | .trailingBytes => .trailingBytes

/-- A refusal row's kind: `none` when it has no `error` of a kind the schema names. -/
def refusalKind (r : Json) : Option CanonicalKind :=
  (str? ((field r "error").bind (field · "kind"))).bind CanonicalKind.ofWire

/-- What a `json` row's text gives: its canonical CBOR, or the kind of its refusal (the row holds the whole error; the
model names the refusal by its kind). -/
inductive Encoded where
  | cbor (bytes : List UInt8)
  | refused (kind : CanonicalKind)
  deriving DecidableEq, Repr

/-- A `json` row's expected result: a `cbor` of hex text or an `error` of a known kind, else `none`, a malformed row. -/
def expectedEncoding (r : Json) : Option Encoded :=
  match field r "cbor", field r "error" with
  | some (.str h), none => (fromHex h).map Encoded.cbor
  | none, some _ => (refusalKind r).map Encoded.refused
  | _, _ => none

/-- What an accepted row's encoding decodes to: the value its JSON parses to, another, or the decoder's refusal. -/
inductive DecodedBack where
  | same
  | other
  | refused (e : Jlvm.Cbor.Error)
  deriving DecidableEq, Repr

/-- An accepted row's encoding, decoded: `none` for a row that is not an accepted one (no `cbor`, or JSON that does
not parse), and for an accepted row whose `cbor` is not hex, a malformed row the comparison above already fails. -/
def decodeBack (r : Json) (input : String) : Option DecodedBack :=
  match str? (field r "cbor"), Json.parse input with
  | some h, .ok j => (fromHex h).map fun bs =>
    match Cbor.decode bs with
    | .ok v => if v == Json.toCanonical j then .same else .other
    | .error e => .refused e
  | _, _ => none

def checkEncoding (path : String) : Run Bool := do
  let file ← readFile path
  let rows (k : String) : List Json := match field file k with
    | some (.arr xs) => xs
    | _ => []
  let mut parsed := 0
  let mut decoded := 0
  let mut refused := 0
  let mut failures : Array String := #[]
  for r in rows "json" do
    match str? (field r "json"), expectedEncoding r with
    | some input, some want =>
      let got : Encoded := match Json.parse input with
        | .ok j => .cbor (Cbor.encode (Json.toCanonical j))
        | .error e => .refused (CanonicalKind.ofJson e)
      if got == want then parsed := parsed + 1
      else failures := failures.push s!"json {input.take 60}: got {repr got}, want {repr want}"
      -- an accepted encoding decodes back to the value parsed
      match decodeBack r input with
      | some .same => decoded := decoded + 1
      | some .other => failures := failures.push s!"json {input.take 60}: its encoding decodes to another value"
      | some (.refused e) => failures := failures.push s!"json {input.take 60}: its encoding is refused, {e.name}"
      | none => pure ()
    | _, _ => failures := failures.push s!"json row {repr (str? (field r "json"))}: an unreadable row"
  for r in rows "cborRejections" do
    match str? (field r "cbor"), refusalKind r with
    | some h, some want =>
      match fromHex h with
      | some bs =>
        match Cbor.decode bs with
        | .error e =>
          if CanonicalKind.ofCbor e == want then refused := refused + 1
          else failures := failures.push s!"cbor {h.take 40}: got {repr (CanonicalKind.ofCbor e)}, want {repr want}"
        | .ok _ => failures := failures.push s!"cbor {h.take 40}: accepted, want {repr want}"
      | none => failures := failures.push s!"cbor {h.take 40}: not hex"
    | _, _ => failures := failures.push s!"cbor row {repr (str? (field r "cbor"))}: an unreadable row"
  IO.println s!"canonical_encoding_v4.json: {parsed} JSON rows, {decoded} encodings decoded back and {refused} CBOR refusals pass, {failures.size} fail"
  for f in failures.toList.take 40 do IO.println s!"  FAIL {f}"
  let counts := [("JSON rows", parsed, 138), ("encodings decoded back", decoded, 71), ("CBOR refusals", refused, 87)]
  for (label, got, want) in counts do
    if got != want then IO.println s!"  FAIL {label}: got {got}, want {want}"
  pure (failures.isEmpty && counts.all (fun (_, got, want) => got == want))

/-- Theorem 2 counts paid steps only: 50 computed paths around a literal enter 51 nodes, pay one step (the literal's 10
gas) and fail at the innermost path, as the reference does (README). -/
def checkUnpaidChain : Run Bool := do
  let program := String.join (List.replicate 50 "{\"var\":") ++ "{\"literal\":true}" ++ String.join (List.replicate 50 "}")
  match parseProgram program with
  | .ok root =>
    let o := evaluate root .null [] (2 ^ 24)
    let want : RowOutcome := .error .type (some .var)
    let got := outcomeOf want o.result
    let ok := got == want && o.gasUsed == 10 && o.steps == 1
    IO.println s!"unpaid computed-path chain: {got.render}, gas {o.gasUsed}, steps {o.steps}: {if ok then "as stated" else "FAIL"}"
    pure ok
  | .error _ =>
    IO.println "unpaid computed-path chain: FAIL (does not parse)"
    pure false

def main (args : List String) : IO UInt32 := do
  let dir := args.headD "../shared/vectors"
  let results ← [checkEncoding s!"{dir}/canonical_encoding_v4.json", checkJlvm s!"{dir}/jlvm_v6.json",
    checkCalls s!"{dir}/zk_jlvm_v6.json", checkUnpaidChain].mapM fun check => do
      match ← check.run with
      | .ok ok => pure ok
      | .error e => IO.println s!"  FAIL {e.render}"; pure false
  pure (if results.all id then 0 else 1)
