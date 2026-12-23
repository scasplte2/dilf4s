import Jlvm

/-
Runs the Lean model against the pinned vectors:
- shared/vectors/canonical_encoding_v4.json: every `json` row (strict parsing, then canonical CBOR, or the kind of
  the refusal the row holds whole), every `cborRejections` row through the decoder (the refusal's kind), and each
  accepted encoding decoded back;
- shared/vectors/jlvm_v6.json: every case in scope (below), comparing the outcome (the value's canonical CBOR, or the
  error's kind and `op`), the gas used and the warning kinds and preview contents in order; every `decodings` row (a
  canonical form read as a program) and every `aliases` row (its canonical form, but not its identity, a hash).

A case is in scope when its program text names only operations of the slice: every key of a single-key object outside a
`{"literal": ...}` is checked, aliases included. The test is on the program's text alone, never on its outcome; a program
whose text is not JSON is in scope, since its outcome is the parser's. Every row has that text, one that gives its program
as canonical CBOR too.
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
/-- The operations a program's text names: keys of single-key objects, outside `literal`. -/
def opsIn : Json → List Op
  | .obj [(k, a)] => if k = "literal" then [] else ((opNamed k).toList ++ opsIn a)
  | .obj fs => opsInFields fs
  | .arr xs => opsInList xs
  | _ => []
def opsInList : List Json → List Op
  | [] => []
  | x :: xs => opsIn x ++ opsInList xs
def opsInFields : List (String × Json) → List Op
  | [] => []
  | (_, x) :: fs => opsIn x ++ opsInFields fs
end

/-- Whether a case gives its program or its data as canonical CBOR (`programCbor`, `dataCbor`). -/
def givenAsCbor (case : Json) : Bool :=
  (field case "programCbor").isSome || (field case "dataCbor").isSome

def hasBuilt (case : Json) : Bool := (field case "built").isSome

def inScope (program : String) : Bool :=
  match Json.parse program with
  | .ok j => (opsIn j).all Op.inSlice
  | .error _ => true

/-- `jlvm-error-kind` (jlvm-errors.cddl). -/
inductive ErrorKind where
  | malformed | type | arity | arithmetic | domain | crypto | limit | outOfGas
  deriving DecidableEq, Repr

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

/-- The kind's text, for the report alone. -/
def ErrorKind.wire : ErrorKind → String
  | .malformed => "Malformed"
  | .type => "Type"
  | .arity => "Arity"
  | .arithmetic => "Arithmetic"
  | .domain => "Domain"
  | .crypto => "Crypto"
  | .limit => "Limit"
  | .outOfGas => "OutOfGas"

/-- An outcome as this check compares it: a value's canonical CBOR, or an error's kind and its site where it has one, or
an `OutOfGas` with the gas it had available, as the schema has it.
The error's typed reason is not modelled here (`docs/guides/parity.md`). The gas an `OutOfGas` would have needed is not
compared: the schema has no field for it (`jlvm-errors.cddl`), so no row records it, and `Eval.lean`'s guards pin the
model's instead. -/
inductive RowOutcome where
  | value (cbor : List UInt8)
  | error (kind : ErrorKind) (site : Option Site)
  | outOfGas (available : Nat)
  deriving DecidableEq, Repr

/-- The outcome as text, for the report alone. -/
def RowOutcome.render : RowOutcome → String
  | .value bs => "cbor:" ++ toHex bs
  | .error k (some s) => s!"error:{k.wire}:{s.wire}"
  | .error k none => s!"error:{k.wire}"
  | .outOfGas available => s!"error:{ErrorKind.outOfGas.wire}:{available}"

/-- The model's error as compared: its kind, and the typed site the model gives it. -/
def errOutcome : Err → RowOutcome
  | .malformed => .error .malformed none
  | .type site => .error .type (some site)
  | .arity site => .error .arity (some site)
  | .arithmetic site => .error .arithmetic (some site)
  | .domain site => .error .domain (some site)
  | .limit => .error .limit none

def outcomeOf : Except Fault Value → RowOutcome
  | .ok v => .value (Cbor.encode v)
  | .error (.outOfGas _ available) => .outOfGas available
  | .error (.err e) => errOutcome e

/-- A row's outcome, read: a `cbor` of hex text, or an `error` of a kind the schema names whose `op`, where present,
names a site, or an `OutOfGas` with its `available`. Anything else, both or neither among them, is `none`: a malformed row, never a sentinel to compare. -/
def expected (o : Json) : Option RowOutcome :=
  match field o "cbor", field o "error" with
  | some (.str h), none => (fromHex h).map RowOutcome.value
  | none, some e => do
    let k ← (str? (field e "kind")).bind ErrorKind.ofWire
    match k, field e "op" with
    | .outOfGas, none => (nat? (field e "available")).map .outOfGas
    | .outOfGas, some _ => none
    | _, none => pure (.error k none)
    | _, some (.str op) => (Site.ofWire op).map (.error k ∘ some)
    | _, some _ => none
  | _, _ => none

/-- A surface value (data, a binding): the strict parser, then `0x`-hex strings as bytes. -/
def surface (text : String) : Except Err Value :=
  match Json.parse text with
  | .ok j => .ok (Json.toValue j)
  | .error _ => .error .malformed

/-- A warning as `jlvm-errors.cddl`'s `jlvm-warning` writes it: its kind, and its path's preview, head and length. -/
abbrev WarningView := String × String × Nat

def warningView (p : String × Nat) : WarningView :=
  ("AmbiguousPath", p.1, p.2)

def expectedWarnings (case : Json) : Option (List WarningView) := do
  let some (.arr rows) := field case "warnings" | none
  rows.mapM fun w => do
    let kind ← str? (field w "kind")
    let path ← field w "path"
    let head ← str? (field path "head")
    let length ← nat? (field path "length")
    pure (kind, head, length)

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

mutual
/-- `v` with every text `$` in it replaced by `x`: the values share `x`, so a heavy one stays small. -/
def fill (x : Value) : Value → Value
  | .text s => if s = "$" then x else .text s
  | .arr vs => .arr (fillList x vs)
  | .map es => .map (fillEntries x es)
  | .null => .null
  | .bool b => .bool b
  | .num q => .num q
  | .bytes b => .bytes b
def fillList (x : Value) : List Value → List Value
  | [] => []
  | v :: vs => fill x v :: fillList x vs
def fillEntries (x : Value) : List (String × Value) → List (String × Value)
  | [] => []
  | (k, v) :: es => (k, fill x v) :: fillEntries x es
end

/-- Canonical CBOR given as hex text. -/
def cborValue (j : Json) (k : String) : Option Value := do
  let bytes ← (str? (field j k)).bind fromHex
  (Cbor.decode bytes).toOption

/-- One step of a `built-value` (`jlvm-vectors.cddl`): a template filled `times` over, or an array of `copies`. -/
def buildStep (x : Value) (step : Json) : Option Value :=
  match field step "copies" with
  | some n => (nat? (some n)).map (fun n => .arr (List.replicate n x))
  | none => do
    let template ← cborValue step "template"
    let times ← nat? (field step "times")
    pure (Nat.repeat (fill · template) times x)

/-- A `built-value`: its leaf, then each step in order. -/
def buildValue (j : Json) : Option Value := do
  let leaf ← cborValue j "leaf"
  match field j "steps" with
  | none => pure leaf
  | some (.arr steps) => steps.foldlM buildStep leaf
  | some _ => none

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

def runCase (case : Json) (fileLimit : Nat) : Option (RowOutcome × Nat × List WarningView) := do
  let program ← inputOf case "program" "programCbor"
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
    pure (outcomeOf o.result, o.gasUsed, o.warnings.map warningView)

/-- A run as text, for the report alone. -/
def showRun (r : RowOutcome × Nat × List WarningView) : String :=
  s!"{r.1.render}, gas {r.2.1}, warnings {r.2.2}"

/-- A `decodings` row: its form read as a program, whose canonical CBOR, or whose refusal, is the row's outcome. -/
def checkDecoding (r : Json) : Bool :=
  match (field r "form").bind buildValue, (field r "outcome").bind expected with
  | some form, some want =>
    want == match ofCanonical form with
      | .ok e => .value (Cbor.encode (canonicalForm e))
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

/-- Whether a program's canonical form, written and read back as CBOR, has that form again: `none` for text that is no
program. -/
def rereads (program : String) : Option Bool :=
  match readProgram program with
  | .error _ => none
  | .ok e =>
    let bytes := Cbor.encode (canonicalForm e)
    match (Input.cbor bytes).program with
    | .ok (e', _) => some (Cbor.encode (canonicalForm e') == bytes)
    | .error _ => some false

def checkJlvm (path : String) : IO Bool := do
  let text ← IO.FS.readFile path
  let file ← match Json.parse text with
    | .ok j => pure j
    | .error e => throw (IO.userError s!"{path}: {e.name}")
  let fileLimit := (nat? (field file "gasLimit")).getD (2 ^ 24)
  let cases := match field file "cases" with
    | some (.arr xs) => xs
    | _ => []
  let mut inScopeCount := 0
  let mut givenCbor := 0
  let mut givenBuilt := 0
  let mut rereadCount := 0
  let mut passed := 0
  let mut failures : Array String := #[]
  let mut errors := 0
  let mut outOfGas := 0
  for c in cases do
    let program := (str? (field c "program")).getD ""
    match rereads program with
    | some true => rereadCount := rereadCount + 1
    | some false => failures := failures.push s!"{(str? (field c "name")).getD "(unnamed)"}: its canonical form does not read back"
    | none => pure ()
    if inScope program then
      inScopeCount := inScopeCount + 1
      if givenAsCbor c then givenCbor := givenCbor + 1
      if hasBuilt c then givenBuilt := givenBuilt + 1
      let row := (field c "outcome").bind expected
      let kind : Option ErrorKind := match row with
        | some (.error k _) => some k
        | some (.outOfGas _) => some .outOfGas
        | some (.value _) | none => none
      if kind.isSome then errors := errors + 1
      if kind == some .outOfGas then outOfGas := outOfGas + 1
      let want : Option (RowOutcome × Nat × List WarningView) := do
        let o ← row
        let gas ← nat? (field c "gasUsed")
        let warnings ← expectedWarnings c
        pure (o, gas, warnings)
      let name := (str? (field c "name")).getD "(unnamed)"
      match runCase c fileLimit, want with
      | some got, some expected =>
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
  IO.println s!"jlvm_v6.json: {cases.length} cases, {inScopeCount} in scope ({inScopeCount - errors} values, {errors} errors, {outOfGas} of them OutOfGas; {givenCbor} given as canonical CBOR, {givenBuilt} with built bindings), {passed} pass; {rereadCount} canonical forms read back; {(rows "decodings").length} decodings, {(rows "aliases").length} aliases; {failures.size} fail"
  for f in failures.toList.take 40 do IO.println s!"  FAIL {f}"
  let counts := [("corpus", cases.length, 3615), ("in scope", inScopeCount, 2675),
    ("excluded for an operation outside the slice", cases.length - inScopeCount, 940),
    ("in scope given as canonical CBOR", givenCbor, 22), ("in scope with built bindings", givenBuilt, 25),
    ("values", inScopeCount - errors, 1051), ("errors", errors, 1624), ("OutOfGas", outOfGas, 35),
    ("canonical forms read back", rereadCount, 3538), ("decodings", (rows "decodings").length, 37),
    ("aliases", (rows "aliases").length, 4)]
  for (label, got, want) in counts do
    if got != want then IO.println s!"  FAIL {label}: got {got}, want {want}"
  pure (failures.isEmpty && passed == inScopeCount && counts.all (fun (_, got, want) => got == want))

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

def checkEncoding (path : String) : IO Bool := do
  let text ← IO.FS.readFile path
  let file ← match Json.parse text with
    | .ok j => pure j
    | .error e => throw (IO.userError s!"{path}: {e.name}")
  let rows (k : String) : List Json := match field file k with
    | some (.arr xs) => xs
    | _ => []
  let mut ok := 0
  let mut failures : Array String := #[]
  for r in rows "json" do
    match str? (field r "json"), expectedEncoding r with
    | some input, some want =>
      let got : Encoded := match Json.parse input with
        | .ok j => .cbor (Cbor.encode (Json.toCanonical j))
        | .error e => .refused (CanonicalKind.ofJson e)
      if got == want then ok := ok + 1
      else failures := failures.push s!"json {input.take 60}: got {repr got}, want {repr want}"
      -- an accepted encoding decodes back to the value parsed
      match decodeBack r input with
      | some .same => ok := ok + 1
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
          if CanonicalKind.ofCbor e == want then ok := ok + 1
          else failures := failures.push s!"cbor {h.take 40}: got {repr (CanonicalKind.ofCbor e)}, want {repr want}"
        | .ok _ => failures := failures.push s!"cbor {h.take 40}: accepted, want {repr want}"
      | none => failures := failures.push s!"cbor {h.take 40}: not hex"
    | _, _ => failures := failures.push s!"cbor row {repr (str? (field r "cbor"))}: an unreadable row"
  IO.println s!"canonical_encoding_v4.json: {ok} checks pass, {failures.size} fail"
  for f in failures.toList.take 40 do IO.println s!"  FAIL {f}"
  if ok != 296 then IO.println s!"  FAIL check count: got {ok}, want 296"
  pure (failures.isEmpty && ok == 296)

/-- Theorem 2 counts paid steps only: 50 computed paths around a literal enter 51 nodes, pay one step (the literal's 10
gas) and fail at the innermost path, as the reference does (README). -/
def checkUnpaidChain : IO Bool := do
  let program := String.join (List.replicate 50 "{\"var\":") ++ "{\"literal\":true}" ++ String.join (List.replicate 50 "}")
  match parseProgram program with
  | .ok root =>
    let o := evaluate root .null [] (2 ^ 24)
    let got := outcomeOf o.result
    let ok := got == .error .type (some .var) && o.gasUsed == 10 && o.steps == 1
    IO.println s!"unpaid computed-path chain: {got.render}, gas {o.gasUsed}, steps {o.steps}: {if ok then "as stated" else "FAIL"}"
    pure ok
  | .error _ =>
    IO.println "unpaid computed-path chain: FAIL (does not parse)"
    pure false

def main (args : List String) : IO UInt32 := do
  let dir := args.headD "../shared/vectors"
  let enc ← checkEncoding s!"{dir}/canonical_encoding_v4.json"
  let jlvm ← checkJlvm s!"{dir}/jlvm_v6.json"
  let chain ← checkUnpaidChain
  pure (if enc && jlvm && chain then 0 else 1)
