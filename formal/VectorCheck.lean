import Jlvm
import Jlvm.Cases
import Jlvm.VectorFile

/-
Runs the Lean model against the pinned vectors, comparing every error whole, as its schema writes it:
- shared/vectors/canonical_encoding_v5.json: every `json` row (strict parsing, then canonical CBOR, or the refusal), every
  `cborRejections` row through the decoder, every `renderRejections` row (why JSON cannot write its value), and each
  accepted encoding decoded back;
- shared/vectors/jlvm_v8.json: every case, comparing the outcome (the value's canonical CBOR, or the error) and the gas
  used; every `decodings` row (a canonical form read as a program) and every `aliases` row (its canonical form and its
  identity);
- shared/vectors/zk_jlvm_v8.json: every call run as the guest runs it, and all its statement commits.
-/

open Jlvm Jlvm.Json Jlvm.Cases

def hexDigit (n : Nat) : Char := if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)

def toHex (bs : List UInt8) : String :=
  String.ofList (bs.flatMap (fun b => [hexDigit (b.toNat / 16), hexDigit (b.toNat % 16)]))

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

/-- An outcome as this check compares it: a value's canonical CBOR, or an error whole, as `jlvm-error` writes it. The gas
an `OutOfGas` would have needed is not compared: the schema has no field for it (`jlvm-errors.cddl`), so no row records
it, and `Eval.lean`'s guards pin the model's instead. `otherValue` is the model's alone: a value whose encoding has
another length than the row's, or where the row expects an error, reported by its length and never written out, since it
may be past 2^31 bytes. -/
inductive RowOutcome where
  | value (cbor : List UInt8)
  | error (error : Value)
  | otherValue (length : Nat)
  deriving DecidableEq, Repr

/-- The outcome as text, for the report alone. -/
def RowOutcome.render : RowOutcome → String
  | .value bs => "cbor:" ++ toHex bs
  | .error e => s!"error:{repr e}"
  | .otherValue length => s!"a value of {length} encoded bytes"

/-- A run's value, against what its row expects: encoded only where the row expects a value of that length. -/
def valueOutcome (want : RowOutcome) (v : Value) : RowOutcome :=
  let length := Cbor.encodedLength v
  match want with
  | .value cbor => if cbor.length = length then .value (Cbor.encode v) else .otherValue length
  | .error _ | .otherValue _ => .otherValue length

/-- A run's outcome, against what its row expects. -/
def outcomeOf (want : RowOutcome) : Except Fault Value → RowOutcome
  | .ok v => valueOutcome want v
  | .error e => .error e.wire

/-- The kind of error a row expects, if it expects one. For the counts, and to tell a malformed row: never compared. -/
def expectedKind (o : Json) : Option ErrorKind := (str? ((field o "error").bind (field · "kind"))).bind ErrorKind.ofWire

/-- Whether a row expects a cryptographic operation's own refusal. -/
def refusesCrypto (o : Json) : Bool :=
  match (str? ((field o "error").bind (field · "op"))).bind Op.ofWire with
  | some op => op.crypto?.isSome
  | none => false

/-- A row's outcome, read: a `cbor` of hex text, or an `error` of a kind the schema names. Anything else, both or neither
among them, is `none`: a malformed row, never a sentinel to compare. -/
def expected (o : Json) : Option RowOutcome :=
  match field o "cbor", field o "error" with
  | some (.str h), none => (fromHex h).map RowOutcome.value
  | none, some e => do
    let _ ← expectedKind o
    pure (.error (Json.toCanonical e))
  | _, _ => none

/-- A surface value (data, a binding): the strict parser, then `0x`-hex strings as bytes. -/
def surface (text : String) : Except Err Value :=
  match Json.parse text with
  | .ok j => .ok (Json.toValue j)
  | .error e => .error (.malformed (.canonical e))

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

/-- A part of a `jlvm_v8.json` row. -/
inductive RowPart where
  | data | env | built | gasLimit | outcome | gasUsed | form
  deriving Repr

/-- Why a row is not run: a part that is absent or malformed, or a recipe that builds no value, with its binding's name if
it is one's. -/
inductive RowError where
  | malformed (part : RowPart)
  | recipe (binding : Option String) (cause : RecipeError)
  deriving Repr

def RowPart.read {α : Type} (part : RowPart) (a : Option α) : Except RowError α :=
  match a with
  | some a => .ok a
  | none => .error (.malformed part)

/-- A case's `built` bindings: none when the row has no `built`. -/
def builtBindings (case : Json) : Except RowError (List (String × Value)) :=
  match field case "built" with
  | none => .ok []
  | some (.obj fs) => fs.mapM fun (k, v) => ((k, ·) <$> buildValue v).mapError (.recipe (some k))
  | some _ => .error (.malformed .built)

-- a leaf cut short and one that is no hex are told apart, by binding
#guard builtBindings (.obj [("built", .obj [("x", .obj [("leaf", .str "81")])])]) matches
  .error (.recipe (some "x") (.cbor .leaf (.unexpectedEnd 1)))
#guard builtBindings (.obj [("built", .obj [("x", .obj [("leaf", .str "zz")])])]) matches
  .error (.recipe (some "x") (.hex .leaf (.notHex 0)))

/-- A program or data as the row gives it: the canonical CBOR it holds, or else its text, which every row has, one given
as CBOR too (`jlvm-vectors.cddl`). -/
def inputOf (case : Json) (text cbor : String) : Option Input := do
  let written ← str? (field case text)
  match field case cbor with
  | none => pure (.text written)
  | some h => .cbor <$> (str? (some h)).bind fromHex

/-- A case's gas limit: the file's when the row has none; one that is not a natural number is a malformed row. -/
def gasLimitOf (case : Json) (fileLimit : Nat) : Option Nat :=
  match field case "gasLimit" with
  | none => some fileLimit
  | some j => nat? (some j)

/-- A case run, its outcome read against what the row expects (`outcomeOf`). -/
def runCase (case : Json) (program : Input) (fileLimit : Nat) (want : RowOutcome) :
    Except RowError (RowOutcome × Nat) := do
  let data ← RowPart.data.read (inputOf case "data" "dataCbor")
  let env ← RowPart.env.read (bindingTexts case)
  let limit ← RowPart.gasLimit.read (gasLimitOf case fileLimit)
  let built ← builtBindings case
  -- as every harness does: each binding's text first, the first refusal the outcome, with no gas
  -- (jlvm-vectors.cddl); then one evaluation of the program and the data as given, in jlvm.md section 7's order
  match env.mapM (fun (k, v) => do pure (k, ← surface v)) with
  | .error e => pure (.error e.wire, 0)
  | .ok bs =>
    let o := evaluateInputs program data (bs ++ built) limit
    pure (outcomeOf want o.result, o.gasUsed)

/-- A run as text, for the report alone. -/
def showRun (r : RowOutcome × Nat) : String :=
  s!"{r.1.render}, gas {r.2}"

/-- A `decodings` row: its form read as a program, whose canonical CBOR, or whose refusal, is the row's outcome. -/
def checkDecoding (r : Json) : Except RowError Bool := do
  let form ← RowPart.form.read (field r "form")
  let want ← RowPart.outcome.read ((field r "outcome").bind expected)
  let form ← (buildValue form).mapError (.recipe none)
  pure (want == match ofCanonical form with
    | .ok e => valueOutcome want (canonicalForm e)
    | .error e => .error e.wire)

#guard checkDecoding (.obj [("form", .obj [("leaf", .str "81")]), ("outcome", .obj [("cbor", .str "00")])]) matches
  .error (.recipe none (.cbor .leaf (.unexpectedEnd 1)))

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

/-- SHA-256 of the canonical CBOR of every case's name, in file order: a case dropped, replaced or renamed changes it. -/
def caseNames : String := "dc8374fba788eb787e3a40dc1e7e94885ab4f3bdccbe97306a2f6fa6599dc4f4"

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
  | .exhausted limit => gasLimitOf case fileLimit == some limit &&
    recorded == some (.error (Fault.wire (.outOfGas (limit + 1) limit))) && nat? (field case "gasUsed") == some limit
  | .refused op reason => recorded == some (.error (Crypto.CurveRefusal.wire op (.crypto reason)))

/-- How many cases expect each kind of error. -/
def errorKinds : List (ErrorKind × Nat) := [(.malformed, 248), (.type, 734), (.arity, 1177), (.arithmetic, 17),
  (.domain, 24), (.crypto, 117), (.limit, 27), (.outOfGas, 41)]

/-- Every case whose program the JSON parser refuses, in file order. -/
def refusedTexts : List String := [
  "dilf4s input charges: a literal too wide for a value is refused after its exponent's charge: 9e9999",
  "dilf4s input charges: a scale past the bound is refused before any exponent charge: 1e10001",
  "dilf4s input charges: a program's text that is not JSON, at the byte charges, is Malformed",
  "dilf4s input charges: the program is read before the data: both not JSON, the program's refusal",
  "dilf4s surface: a repeated member name is refused",
  "dilf4s surface: a repeated member name is refused when its first value is null",
  "dilf4s surface: a repeated member name inside a literal is refused",
  "dilf4s surface: a repeated operation name is refused",
  "dilf4s surface: a repeated member name in an object expression is refused",
  "dilf4s surface: a member name with an unpaired surrogate is refused",
  "dilf4s surface: trailing content is refused",
  "dilf4s surface: a literal of 10,001 significant digits is refused",
  "dilf4s surface: a path of 10,001 digits is refused",
  "dilf4s surface: a literal with a 10,001-digit exponent is refused",
  "dilf4s surface: a literal 9e9999, of 33220 bits, is refused",
  "dilf4s surface: a literal -9e9999, of 33220 bits, is refused",
  "dilf4s surface: a literal 1e10000 is refused",
  "dilf4s surface: a literal of 10,000 nines, of 33220 bits, is refused",
  "dilf4s surface: a literal of 10,000 digits times 10^10000 is refused",
  "dilf4s surface: a path written 9e9999 is refused",
  "dilf4s surface: text nested 257 levels deep is Limit",
  "dilf4s JSON exponent budget: a program past it is refused"]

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
  let mut kinds : Array ErrorKind := #[]
  let mut whole := 0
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
    if let some (.error _) := (str? (field c "program")).map Json.parse then unparsed := unparsed.push name
    match inputOf c "program" "programCbor" with
    | none => failures := failures.push s!"{name}: an unreadable program"
    | some input =>
      if givenAsCbor c then givenCbor := givenCbor + 1
      if hasBuilt c then givenBuilt := givenBuilt + 1
      let checked : Except RowError ((RowOutcome × Nat) × (RowOutcome × Nat)) := do
        let want ← RowPart.outcome.read ((field c "outcome").bind expected)
        let gas ← RowPart.gasUsed.read (nat? (field c "gasUsed"))
        pure ((want, gas), ← runCase c input fileLimit want)
      let outcome := (field c "outcome").getD .null
      let kind := expectedKind outcome
      if refusesCrypto outcome then refusals := refusals + 1
      calling := calling.push (opsOf input)
      if let some k := kind then kinds := kinds.push k
      match checked with
      | .ok (expected, got) =>
        if got == expected then
          passed := passed + 1
          if got.1 matches .error _ then whole := whole + 1
        else failures := failures.push s!"{name}: got {showRun got}, want {showRun expected}"
      | .error cause => failures := failures.push s!"{name}: {repr cause}"
  let rows (k : String) : List Json := match field file k with
    | some (.arr xs) => xs
    | _ => []
  for (kind, check) in [("decodings", checkDecoding), ("aliases", pure ∘ checkAlias)] do
    for r in rows kind do
      let name := ((str? (field r "name")).or (str? (field r "alias"))).getD "(unnamed)"
      match check r with
      | .ok true => pure ()
      | .ok false => failures := failures.push s!"{kind}: {name}"
      | .error cause => failures := failures.push s!"{kind}: {name}: {repr cause}"
  let decodings := (rows "decodings").filterMap (field · "outcome")
  let decodingsOf (k : ErrorKind) : Nat := (decodings.filter (expectedKind · == some k)).length
  let decoded := (decodings.filter (expected · matches some (.value _))).length
  let identities := (rows "aliases").flatMap checkIdentities
  if identities.contains false then failures := failures.push s!"aliases: {identities.count false} identities differ"
  let errors := kinds.size
  let ofKind (k : ErrorKind) : Nat := kinds.count k
  let byKind := errorKinds.map fun (k, _) => s!"{ofKind k} {k.wire}"
  IO.println s!"jlvm_v8.json: {cases.length} cases ({cases.length - errors} values, {errors} errors, {whole} as recorded, whole: {", ".intercalate byKind}, {refusals} of them a cryptographic operation's; {givenCbor} given as canonical CBOR, {givenBuilt} with built bindings), {passed} pass; {rereadCount} canonical forms read back; {(rows "decodings").length} decodings ({decoded} programs, {decodingsOf .malformed} Malformed and {decodingsOf .limit} Limit), {(rows "aliases").length} aliases with {identities.length} identities; {unparsed.size} programs refused as text; {failures.size} fail"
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
  let versions := [("version", 7), ("language", language), ("schedule", schedule), ("gasLimit", 2 ^ 24)]
  let otherVersions := versions.filter fun (k, want) => nat? (field file k) != some want
  for (k, want) in otherVersions do IO.println s!"  FAIL {k}: got {repr (nat? (field file k))}, want {want}"
  let refusedNames := unparsed.toList == refusedTexts
  if !refusedNames then IO.println s!"  FAIL programs refused as text: {unparsed}"
  let counts := [("cases", cases.length, 3728), ("given as canonical CBOR", givenCbor, 22),
    ("with built bindings", givenBuilt, 33), ("values", cases.length - errors, 1272), ("errors", errors, 2456),
    ("errors as recorded, whole", whole, 2456), ("cryptographic refusals", refusals, 765),
    ("canonical forms read back", rereadCount, 3553), ("decodings", (rows "decodings").length, 38),
    ("decodings read as programs", decoded, 5), ("decodings refused as Malformed", decodingsOf .malformed, 26),
    ("decodings refused as Limit", decodingsOf .limit, 7), ("aliases", (rows "aliases").length, 6),
    ("identities compared", identities.length, 12),
    ("programs refused as text", unparsed.size, 22)] ++ errorKinds.map fun (k, want) => (k.wire, ofKind k, want)
  for (label, got, want) in counts do
    if got != want then IO.println s!"  FAIL {label}: got {got}, want {want}"
  pure (failures.isEmpty && passed == cases.length && calls == callsWanted && refusedNames && namesPinned &&
    unpinned.isEmpty && otherVersions.isEmpty && counts.all (fun (_, got, want) => got == want))

/-- A call of zk_jlvm_v8.json run, and whether its statement and public values are the row's. -/
def checkCall (c : Json) : Option (Bool × Bool) := do
  let program ← (readProgram (← str? (field c "program"))).toOption
  let data ← (surface (← str? (field c "data"))).toOption
  let bindings ← (← bindingTexts c).mapM fun (k, v) => (k, ·) <$> (surface v).toOption
  let got ← (statement program data bindings (← nat? (field c "gasLimit"))).toOption
  let want := Json.toCanonical (← field c "statement")
  pure (Value.mapOf (got.fields Crypto.Wire.digest) == want,
    some got.publicValues == (str? (field c "publicValues")).bind fromHex)

/-- The calls of zk_jlvm_v8.json, each run as the guest runs it. A pinned proof is checked by CryptoCheck.lean. -/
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
  IO.println s!"zk_jlvm_v8.json: {calls.length} calls, {passed} statements and public values as committed"
  if calls.length != 10 then IO.println s!"  FAIL calls: got {calls.length}, want 10"
  pure (passed == 10 && calls.length == 10)

/-- What a `json` row's text gives: its canonical CBOR, or its refusal, whole, as `canonical-error` writes it. -/
inductive Encoded where
  | cbor (bytes : List UInt8)
  | refused (error : Value)
  deriving DecidableEq, Repr

/-- A `json` row's expected result: a `cbor` of hex text or an `error`, else `none`, a malformed row. -/
def expectedEncoding (r : Json) : Option Encoded :=
  match field r "cbor", field r "error" with
  | some (.str h), none => (fromHex h).map Encoded.cbor
  | none, some e => some (.refused (Json.toCanonical e))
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
  let mut texts := 0
  let mut unrendered := 0
  let mut refused := 0
  let mut failures : Array String := #[]
  for r in rows "json" do
    match str? (field r "json"), expectedEncoding r with
    | some input, some want =>
      let got : Encoded := match Json.parse input with
        | .ok j => .cbor (Cbor.encode (Json.toCanonical j))
        | .error e => .refused e.wire
      if got == want then
        parsed := parsed + 1
        if got matches .refused _ then texts := texts + 1
      else failures := failures.push s!"json {input.take 60}: got {repr got}, want {repr want}"
      -- an accepted encoding decodes back to the value parsed
      match decodeBack r input with
      | some .same => decoded := decoded + 1
      | some .other => failures := failures.push s!"json {input.take 60}: its encoding decodes to another value"
      | some (.refused e) => failures := failures.push s!"json {input.take 60}: its encoding is refused, {repr e}"
      | none => pure ()
    | _, _ => failures := failures.push s!"json row {repr (str? (field r "json"))}: an unreadable row"
  for r in rows "cborRejections" do
    match str? (field r "cbor"), (field r "error").map Json.toCanonical with
    | some h, some want =>
      match fromHex h with
      | some bs =>
        match Cbor.decode bs with
        | .error e =>
          if e.wire == want then refused := refused + 1
          else failures := failures.push s!"cbor {h.take 40}: got {repr e}, want {repr want}"
        | .ok _ => failures := failures.push s!"cbor {h.take 40}: accepted, want {repr want}"
      | none => failures := failures.push s!"cbor {h.take 40}: not hex"
    | _, _ => failures := failures.push s!"cbor row {repr (str? (field r "cbor"))}: an unreadable row"
  for r in rows "renderRejections" do
    match ((str? (field r "cbor")).bind fromHex).map Cbor.decode, (field r "error").map Json.toCanonical with
    | some (.ok v), some want =>
      let got := (firstNumber v).map fun e =>
        Crypto.Wire.kind "Canonical" [("cause", (CanonicalError.notJsonRepresentable e).wire)]
      if got == some want then unrendered := unrendered + 1
      else failures := failures.push s!"a value JSON cannot write: got {repr got}, want {repr want}"
    | _, _ => failures := failures.push "renderRejections: an unreadable row"
  IO.println s!"canonical_encoding_v5.json: {parsed} JSON rows ({texts} of them refusals), {decoded} encodings decoded back, {refused} CBOR refusals and {unrendered} rendering refusals pass, {failures.size} fail"
  for f in failures.toList.take 40 do IO.println s!"  FAIL {f}"
  let counts := [("JSON rows", parsed, 138), ("JSON refusals", texts, 67), ("encodings decoded back", decoded, 71),
    ("CBOR refusals", refused, 89), ("rendering refusals", unrendered, 3)]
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
    let want : RowOutcome := .error (Err.wire (.type .var (.expected [.text, .array] .bool .path)))
    let got := outcomeOf want o.result
    let ok := got == want && o.gasUsed == 10 && o.steps == 1
    IO.println s!"unpaid computed-path chain: {if got == want then "its Type error, whole" else got.render}, gas {o.gasUsed}, steps {o.steps}: {if ok then "as stated" else "FAIL"}"
    pure ok
  | .error _ =>
    IO.println "unpaid computed-path chain: FAIL (does not parse)"
    pure false

def main (args : List String) : IO UInt32 := do
  let dir := args.headD "../shared/vectors"
  let results ← [checkEncoding s!"{dir}/canonical_encoding_v5.json", checkJlvm s!"{dir}/jlvm_v8.json",
    checkCalls s!"{dir}/zk_jlvm_v8.json", checkUnpaidChain].mapM fun check => do
      match ← check.run with
      | .ok ok => pure ok
      | .error e => IO.println s!"  FAIL {e.render}"; pure false
  pure (if results.all id then 0 else 1)
