import Jlvm

/-
Runs the Lean model against the pinned vectors:
- shared/vectors/canonical_encoding_v1.json: every `json` row (strict parsing, then canonical CBOR, or the kind of
  the refusal the row holds whole), every `cborRejections` row through the decoder (the refusal's kind), and each
  accepted encoding decoded back;
- shared/vectors/jlvm_v1.json: every case in scope (below), comparing the outcome (the value's canonical CBOR, or the
  error's kind and `op`), the gas used and the warning kinds and preview contents in order.

A case is in scope when it has no `built` binding and its program text names only operations of the slice: every
key of a single-key object outside a `{"literal": ...}` is checked, aliases included. The test is on the program's
text alone, never on its outcome; a program whose text is not JSON is in scope, since its outcome is the parser's.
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
def opsIn : Json → List String
  | .obj [(k, a)] => if k = "literal" then [] else ((opNamed k).toList ++ opsIn a)
  | .obj fs => opsInFields fs
  | .arr xs => opsInList xs
  | _ => []
def opsInList : List Json → List String
  | [] => []
  | x :: xs => opsIn x ++ opsInList xs
def opsInFields : List (String × Json) → List String
  | [] => []
  | (_, x) :: fs => opsIn x ++ opsInFields fs
end

def inScope (program : String) (case : Json) : Bool :=
  (field case "built").isNone &&
  match Json.parse program with
  | .ok j => (opsIn j).all (sliceOps.contains ·)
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

/-- The operations of the model's slice (`sliceOps`), the only ones an error in scope can name. -/
inductive SliceOp where
  | «if» | and | or | «default» | map | all | not | notNot | eq | ne | strictEq | strictNe | lt | le | gt | ge | add | sub
  | mul | cat | merge
  deriving DecidableEq, Repr

/-- Every slice operation, in `sliceOps`'s order. -/
def SliceOp.every : List SliceOp :=
  [.«if», .and, .or, .«default», .map, .all, .not, .notNot, .eq, .ne, .strictEq, .strictNe, .lt, .le, .gt, .ge, .add, .sub,
   .mul, .cat, .merge]

/-- An operation's wire name (`jlvm-op`). -/
def SliceOp.wire : SliceOp → String
  | .«if» => "if" | .and => "and" | .or => "or" | .«default» => "default" | .map => "map" | .all => "all"
  | .not => "!" | .notNot => "!!" | .eq => "==" | .ne => "!=" | .strictEq => "===" | .strictNe => "!=="
  | .lt => "<" | .le => "<=" | .gt => ">" | .ge => ">=" | .add => "+" | .sub => "-" | .mul => "*" | .cat => "cat"
  | .merge => "merge"

/-- The type names exactly the model's slice. -/
example : SliceOp.every.map SliceOp.wire = sliceOps := by decide

/-- A slice operation, read from its wire name: `none` for any other name. -/
def SliceOp.ofWire (s : String) : Option SliceOp := SliceOp.every.find? (·.wire == s)

/-- Where an operation-level error arose (`jlvm-site`): an operation of the slice, or `var`, a computed path's read. -/
inductive Site where
  | op (o : SliceOp)
  | var
  deriving DecidableEq, Repr

/-- A site, read from its wire text: `none` for text that names neither. -/
def Site.ofWire : String → Option Site
  | "var" => some .var
  | s => (SliceOp.ofWire s).map .op

/-- The site's text, for the report alone. -/
def Site.wire : Site → String
  | .op o => o.wire
  | .var => "var"

/-- An outcome as this check compares it: a value's canonical CBOR, or an error's kind and its site where it has one.
The error's typed reason is not modelled here (`docs/guides/parity.md`). -/
inductive RowOutcome where
  | value (cbor : List UInt8)
  | error (kind : ErrorKind) (site : Option Site)
  deriving DecidableEq, Repr

/-- The outcome as text, for the report alone. -/
def RowOutcome.render : RowOutcome → String
  | .value bs => "cbor:" ++ toHex bs
  | .error k (some s) => s!"error:{k.wire}:{s.wire}"
  | .error k none => s!"error:{k.wire}"

/-- The model's error as compared. The model names an operation by its wire name, so its site is read as a row's is:
`none` for a name outside the slice, which the check reports as a failure. -/
def errOutcome : Err → Option RowOutcome
  | .malformed => some (.error .malformed none)
  | .type op => (Site.ofWire op).map (.error .type ∘ some)
  | .arity op => (Site.ofWire op).map (.error .arity ∘ some)
  | .arithmetic op => (Site.ofWire op).map (.error .arithmetic ∘ some)
  | .domain op => (Site.ofWire op).map (.error .domain ∘ some)
  | .limit => some (.error .limit none)

def outcomeOf : Except Fault Value → Option RowOutcome
  | .ok v => some (.value (Cbor.encode v))
  | .error (.outOfGas _ _) => some (.error .outOfGas none)
  | .error (.err e) => errOutcome e

/-- A row's outcome, read: a `cbor` of hex text, or an `error` of a kind the schema names whose `op`, where present,
names a site. Anything else, both or neither among them, is `none`: a malformed row, never a sentinel to compare. -/
def expected (o : Json) : Option RowOutcome :=
  match field o "cbor", field o "error" with
  | some (.str h), none => (fromHex h).map RowOutcome.value
  | none, some e => do
    let k ← (str? (field e "kind")).bind ErrorKind.ofWire
    match field e "op" with
    | none => pure (.error k none)
    | some (.str op) => (Site.ofWire op).map (.error k ∘ some)
    | some _ => none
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

/-- A case's gas limit: the file's when the row has none; one that is not a natural number is a malformed row. -/
def gasLimitOf (case : Json) (fileLimit : Nat) : Option Nat :=
  match field case "gasLimit" with
  | none => some fileLimit
  | some j => nat? (some j)

def runCase (case : Json) (fileLimit : Nat) : Option (RowOutcome × Nat × List WarningView) := do
  let program ← str? (field case "program")
  let data ← str? (field case "data")
  let env ← bindingTexts case
  let limit ← gasLimitOf case fileLimit
  let parsed : Except Err (Jlvm.Expr × Value × List (String × Value)) := do
    let e ← readProgram program
    let d ← surface data
    let bs ← env.mapM (fun (k, v) => do pure (k, ← surface v))
    pure (e, d, bs)
  -- as the reference does: the program, data and bindings are read, then the limit is checked, then the program is
  -- compiled (JlvmVectors.run, Jlvm.evaluate)
  match parsed with
  | .error e => pure ((← errOutcome e), 0, [])
  | .ok (e, d, bs) =>
    if maxGasLimit < limit then pure ((← errOutcome .limit), 0, [])
    else match compile e with
      | .error err => pure ((← errOutcome err), 0, [])
      | .ok root =>
        let o := evaluate root d bs limit
        pure ((← outcomeOf o.result), o.gasUsed, o.warnings.map warningView)

/-- A run as text, for the report alone. -/
def showRun (r : RowOutcome × Nat × List WarningView) : String :=
  s!"{r.1.render}, gas {r.2.1}, warnings {r.2.2}"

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
  let mut passed := 0
  let mut failures : Array String := #[]
  let mut errors := 0
  let mut outOfGas := 0
  for c in cases do
    let program := (str? (field c "program")).getD ""
    if inScope program c then
      inScopeCount := inScopeCount + 1
      let row := (field c "outcome").bind expected
      let kind : Option ErrorKind := match row with
        | some (.error k _) => some k
        | _ => none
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
  IO.println s!"jlvm_v1.json: {cases.length} cases, {inScopeCount} in scope ({inScopeCount - errors} values, {errors} errors, {outOfGas} of them OutOfGas), {passed} pass, {failures.size} fail"
  for f in failures.toList.take 40 do IO.println s!"  FAIL {f}"
  let counts := [("corpus", cases.length, 3484), ("in scope", inScopeCount, 876),
    ("excluded", cases.length - inScopeCount, 2608), ("values", inScopeCount - errors, 468),
    ("errors", errors, 408), ("OutOfGas", outOfGas, 10)]
  for (label, got, want) in counts do
    if got != want then IO.println s!"  FAIL {label}: got {got}, want {want}"
  pure (failures.isEmpty && counts.all (fun (_, got, want) => got == want))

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
  IO.println s!"canonical_encoding_v1.json: {ok} checks pass, {failures.size} fail"
  for f in failures.toList.take 40 do IO.println s!"  FAIL {f}"
  if ok != 271 then IO.println s!"  FAIL check count: got {ok}, want 271"
  pure (failures.isEmpty && ok == 271)

/-- Theorem 2 counts paid steps only: 50 computed paths around a literal enter 51 nodes, pay one step (the literal's 10
gas) and fail at the innermost path, as the reference does (README). -/
def checkUnpaidChain : IO Bool := do
  let program := String.join (List.replicate 50 "{\"var\":") ++ "{\"literal\":true}" ++ String.join (List.replicate 50 "}")
  match parseProgram program with
  | .ok root =>
    let o := evaluate root .null [] (2 ^ 24)
    let got := outcomeOf o.result
    let ok := got == some (.error .type (some .var)) && o.gasUsed == 10 && o.steps == 1
    IO.println s!"unpaid computed-path chain: {(got.map RowOutcome.render).getD "an error outside the slice"}, gas {o.gasUsed}, steps {o.steps}: {if ok then "as stated" else "FAIL"}"
    pure ok
  | .error _ =>
    IO.println "unpaid computed-path chain: FAIL (does not parse)"
    pure false

def main (args : List String) : IO UInt32 := do
  let dir := args.headD "../shared/vectors"
  let enc ← checkEncoding s!"{dir}/canonical_encoding_v1.json"
  let jlvm ← checkJlvm s!"{dir}/jlvm_v1.json"
  let chain ← checkUnpaidChain
  pure (if enc && jlvm && chain then 0 else 1)
