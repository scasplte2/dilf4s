import Jlvm.Cases
import Jlvm.ErrorWire

/-
The model as a runner of the differential fuzzer (tools/difffuzz/README.md): it reads a case a line from standard input
and writes a record a line, flushed, over `evaluateInputs`, the evaluation the theorems are about.

A case's bindings are read first, in order: the first that does not parse is the outcome, with no gas. Then the program and
the data are evaluated as they are given. A record is what every runner's is:

  {"name", "program"?, "outcome", "gasUsed"}

where `program` is the program's canonical CBOR, if it reads, and `outcome` is `{"cbor": hex}`, a value's canonical CBOR,
or `{"error": e}`, a `jlvm-error` whole (shared/schemas/jlvm-errors.cddl).

The model runs no case past 2^24 gas, the default limit. One with a higher limit is evaluated at that cap: if it ends
within it, the higher limit changes nothing and its record is as above; if it runs out there, it costs more than the cap
under any higher valid limit (up to `maxGasLimit`), and that is all its record says:

  {"name", "program"?, "overCap": 16777216}

A line that is not a case ends the run with a non-zero exit, its cause on standard error.
-/

open Jlvm Jlvm.Json Jlvm.Cases

namespace DiffRunner

/-- A field of a case line. -/
inductive Field where
  | name | program | form | data | dataCbor | env | built | gasLimit
  deriving DecidableEq, Repr

def Field.wire : Field → String
  | .name => "name"
  | .program => "program"
  | .form => "form"
  | .data => "data"
  | .dataCbor => "dataCbor"
  | .env => "env"
  | .built => "built"
  | .gasLimit => "gasLimit"

/-- Why a field of a case line does not read. -/
inductive FieldError where
  | absent
  | shape
  | hex (cause : HexError)
  | utf8
  deriving Repr

/-- Why a line gives no record: it is no case, or its record holds a value a record cannot. -/
inductive Fault where
  | line (cause : CanonicalError)
  | field (field : Field) (cause : FieldError)
  | programAndForm
  | recipe (binding : String) (cause : RecipeError)
  | duplicateBinding (binding : String)
  | unwritable
  deriving Repr

/-! ### A case, read -/

structure Case where
  name : String
  program : Input
  data : Input
  env : List (String × String)
  built : List (String × Value)
  limit : Nat

/-- 2^24: the limit of a case that has none, and the most gas the model runs a case to. -/
def defaultLimit : Nat := 2 ^ 24

/-- A value of a field, or the fault that it has another type. -/
def shaped {α : Type} (a : Option α) : Except FieldError α :=
  match a with
  | some a => .ok a
  | none => .error .shape

def hexField (j : Json) : Except FieldError ByteArray := do
  (readHex (← shaped (str? (some j)))).mapError .hex

/-- Text written as the hex of its UTF-8. -/
def hexText (j : Json) : Except FieldError String := do
  match String.fromUTF8? (← hexField j) with
  | some s => pure s
  | none => throw .utf8

/-- A field that may be absent, read by `f`: a field that does not read is a fault, never an absent one. -/
def optional {α : Type} (case : Json) (f : Field) (read : Json → Except FieldError α) : Except Fault (Option α) :=
  match field case f.wire with
  | none => .ok none
  | some j => (some <$> read j).mapError (.field f)

def required {α : Type} (case : Json) (f : Field) (read : Json → Except FieldError α) : Except Fault α := do
  match ← optional case f read with
  | some a => pure a
  | none => throw (.field f .absent)

/-- `[name, x]` pairs, the names as hex text. -/
def pairs {α : Type} (read : Json → Except FieldError α) : Json → Except FieldError (List (String × α))
  | .arr xs => xs.mapM fun
    | .arr [k, x] => do pure (← hexText k, ← read x)
    | _ => throw .shape
  | _ => throw .shape

def cborInput (j : Json) : Except FieldError Input := do pure (.cbor (← hexField j).toList)

/-- The first name bound twice, `env`'s names before `built`'s: the vector format's bindings are one map of names. -/
def boundTwice (seen : List String) : List String → Option String
  | [] => none
  | k :: rest => if seen.contains k then some k else boundTwice (k :: seen) rest

def readCase (line : String) : Except Fault Case := do
  let j ← (Json.parse line).mapError .line
  let name ← required j .name (shaped ∘ str? ∘ some)
  let program ← match ← optional j .program hexText, ← optional j .form cborInput with
    | some text, none => pure (.text text)
    | none, some form => pure form
    | _, _ => throw .programAndForm
  let text ← required j .data hexText
  let data ← optional j .dataCbor cborInput
  let env ← optional j .env (pairs hexText)
  let recipes ← optional j .built (pairs pure)
  if let some k := boundTwice [] ((env.getD []).map (·.1) ++ (recipes.getD []).map (·.1)) then throw (.duplicateBinding k)
  let built ← (recipes.getD []).mapM fun (k, recipe) =>
    ((k, ·) <$> buildValue recipe).mapError (.recipe k)
  let limit ← optional j .gasLimit (shaped ∘ nat? ∘ some)
  pure ⟨name, program, data.getD (.text text), env.getD [], built, limit.getD defaultLimit⟩

/-! ### A case, run -/

/-- The program an input holds. -/
def programOf : Input → Option Expr
  | .text s => (readProgram s).toOption
  | .cbor b => do (ofCanonical (← (Cbor.decode b).toOption)).toOption

/-- What the model says of a case: how it ended and its gas, or that it costs more than the most the model runs one to. -/
inductive Verdict where
  | ended (outcome : Except Jlvm.Fault Value) (gasUsed : Nat)
  | overCap (cap : Nat)

structure Record where
  program : Option Expr
  verdict : Verdict

/-- The bindings read, or the refusal of the first that does not parse. -/
def bindings : List (String × String) → Except Err (List (String × Value))
  | [] => .ok []
  | (k, text) :: rest =>
    match Json.parse text with
    | .error e => .error (.malformed (.canonical e))
    | .ok j => (bindings rest).map ((k, Json.toValue j) :: ·)

/-- An evaluation under a limit past the cap is made at the cap. A limit that is itself refused is refused as it is. -/
def evaluated (c : Case) (env : List (String × Value)) : Verdict :=
  let capped := defaultLimit < c.limit ∧ c.limit ≤ maxGasLimit
  let o := evaluateInputs c.program c.data env (if capped then defaultLimit else c.limit)
  if capped ∧ o.outOfGas?.isSome then .overCap defaultLimit else .ended o.result o.gasUsed

def run (c : Case) : Record :=
  ⟨programOf c.program, match bindings c.env with
    | .error e => .ended (.error (.err e)) 0
    | .ok env => evaluated c (env ++ c.built)⟩

/-! ### A record, written -/

def hexDigit (n : Nat) : Char := if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)

def hex (bytes : List UInt8) : String :=
  bytes.foldl (fun s b => (s.push (hexDigit (b.toNat / 16))).push (hexDigit (b.toNat % 16))) ""

/-- A JSON string: `"`, `\` and the control characters escaped, every other character as it is. -/
def quoted (s : String) : String :=
  (s.toList.foldl (init := "\"") fun out c =>
    if c = '"' then out ++ "\\\"" else if c = '\\' then out ++ "\\\\"
    else if c.toNat < 0x20 then ((out ++ "\\u00").push (hexDigit (c.toNat / 16))).push (hexDigit (c.toNat % 16))
    else out.push c).push '"'

def member (kv : String × String) : String := quoted kv.1 ++ ":" ++ kv.2

def object (members : List (String × String)) : String := "{" ++ ",".intercalate (members.map member) ++ "}"

def array (items : List String) : String := "[" ++ ",".intercalate items ++ "]"

mutual
/-- An error's wire form as JSON: `none` for a byte string or a rational, which none holds. -/
def errorJson : Value → Option String
  | .null => some "null"
  | .bool b => some (toString b)
  | .num q => if q.den = 1 then some (toString q.num) else none
  | .text s => some (quoted s)
  | .bytes _ => none
  | .arr xs => (errorJsonList xs).map array
  | .map es => (errorJsonFields es).map object
def errorJsonList : List Value → Option (List String)
  | [] => some []
  | x :: xs => do pure ((← errorJson x) :: (← errorJsonList xs))
def errorJsonFields : List (String × Value) → Option (List (String × String))
  | [] => some []
  | (k, x) :: es => do pure ((k, ← errorJson x) :: (← errorJsonFields es))
end

def outcomeJson : Except Jlvm.Fault Value → Option String
  | .ok v => some (object [("cbor", quoted (hex (Cbor.encode v)))])
  | .error e => (errorJson e.wire).map (fun e => object [("error", e)])

def Verdict.members : Verdict → Option (List (String × String))
  | .ended outcome gasUsed => do pure [("outcome", ← outcomeJson outcome), ("gasUsed", toString gasUsed)]
  | .overCap cap => some [("overCap", toString cap)]

def Record.json (name : String) (r : Record) : Option String := do
  let program := r.program.map (fun e => ("program", quoted (hex (Cbor.encode (canonicalForm e)))))
  pure (object ([("name", quoted name)] ++ program.toList ++ (← r.verdict.members)))

/-- A case line's record line. -/
def answer (line : String) : Except Fault String := do
  let c ← readCase line
  match (run c).json c.name with
  | some record => pure record
  | none => throw .unwritable

/- A value, an error of the limit, of a call, of each input's reader, of a program that is none, and of a binding. -/
private def recordOf (program data : String) (rest : String := "") : Option String :=
  (answer ("{\"name\":\"\\\"é\",\"program\":\"" ++ hex program.toUTF8.toList ++ "\",\"data\":\"" ++
    hex data.toUTF8.toList ++ "\"" ++ rest ++ "}")).toOption

/-- Whether a record ends with this outcome and gas. -/
private def endsIn (record : Option String) (outcome : String) (gas : Nat) : Bool :=
  match record with
  | some r => r.endsWith (",\"outcome\":" ++ outcome ++ ",\"gasUsed\":" ++ toString gas ++ "}")
  | none => false

#guard recordOf "true" "null" ==
  some "{\"name\":\"\\\"é\",\"program\":\"a26465787072a1636c6974f5646a6c766d01\",\"outcome\":{\"cbor\":\"f5\"},\"gasUsed\":1081}"
#guard endsIn (recordOf "true" "null" ",\"gasLimit\":7") "{\"error\":{\"kind\":\"OutOfGas\",\"available\":7}}" 7
#guard endsIn (recordOf "{\"!\":[1,2]}" "null")
  "{\"error\":{\"op\":\"!\",\"kind\":\"Arity\",\"actual\":2,\"expected\":{\"kind\":\"Exactly\",\"count\":1}}}" 2545
#guard endsIn (recordOf "{\"upper\":1}" "null")
  "{\"error\":{\"op\":\"upper\",\"kind\":\"Type\",\"reason\":{\"kind\":\"Expected\",\"role\":{\"kind\":\"Argument\"},\"actual\":\"int\",\"expected\":[\"text\"]}}}" 2561
#guard endsIn (recordOf "01" "[")
  "{\"error\":{\"kind\":\"Malformed\",\"reason\":{\"kind\":\"Canonical\",\"cause\":{\"kind\":\"InvalidNumber\",\"length\":2,\"offset\":0}}}}" 469
#guard endsIn (recordOf "1" "[")
  "{\"error\":{\"kind\":\"Malformed\",\"reason\":{\"kind\":\"Data\",\"cause\":{\"kind\":\"JsonSyntax\",\"offset\":1,\"reason\":\"expectedValue\"}}}}" 261
#guard endsIn (recordOf "{\"nope\":1}" "[")
  "{\"error\":{\"kind\":\"Malformed\",\"reason\":{\"kind\":\"UnknownOperation\",\"name\":{\"head\":\"nope\",\"length\":4}}}}" 2133
#guard endsIn (recordOf "1" "null" ",\"env\":[[\"61\",\"5b\"]]")
  "{\"error\":{\"kind\":\"Malformed\",\"reason\":{\"kind\":\"Canonical\",\"cause\":{\"kind\":\"JsonSyntax\",\"offset\":1,\"reason\":\"expectedValue\"}}}}" 0
-- the model's side of the driver's three known differences (`KnownDifference`, docs/guides/parity.md)
#guard endsIn (recordOf "{\"poseidon\":[[]]}" "null")
  "{\"error\":{\"op\":\"poseidon\",\"kind\":\"Arity\",\"actual\":0,\"expected\":{\"max\":4,\"min\":1,\"kind\":\"Between\"}}}" 5558
#guard endsIn (recordOf "{\"merkle_verify\":[null,1,2,3,4]}" "null")
  "{\"error\":{\"op\":\"merkle_verify\",\"kind\":\"Arity\",\"actual\":5,\"expected\":{\"max\":4,\"min\":3,\"kind\":\"Between\"}}}" 7983
#guard endsIn (recordOf "{\"trie_verify\":[{\"object\":{\"fixed\":4294967296}},\"0x\",\"0x\",1,1]}" "null")
  "{\"error\":{\"op\":\"trie_verify\",\"kind\":\"Domain\",\"reason\":{\"kind\":\"TrieMode\",\"reason\":{\"kind\":\"FixedWidth\",\"maximum\":1024}}}}" 14067
#guard answer "{\"name\":\"x\",\"data\":\"\"}" matches .error .programAndForm
#guard answer "{\"name\":\"x\",\"program\":\"31\",\"data\":\"31\",\"env\":[[\"78\",\"31\"]],\"built\":[[\"78\",{\"leaf\":\"02\"}]]}"
  matches .error (.duplicateBinding "x")
#guard answer "{\"name\":\"x\",\"program\":\"31\",\"data\":\"31\",\"env\":[[\"78\",\"31\"],[\"78\",\"31\"]]}"
  matches .error (.duplicateBinding "x")
#guard answer "{\"name\":\"x\",\"program\":\"3\",\"data\":\"\"}" matches .error (.field .program (.hex (.oddLength 1)))
#guard answer "{\"name\":\"x\",\"program\":\"ff\",\"data\":\"\"}" matches .error (.field .program .utf8)
#guard answer "{\"name\":\"x\",\"program\":\"31\"}" matches .error (.field .data .absent)
-- a case's own hex is read in either case; a recipe's is lower case, by its schema
#guard (answer "{\"name\":\"x\",\"program\":\"31\",\"data\":\"6E756C6C\"}").toOption ==
  (answer "{\"name\":\"x\",\"program\":\"31\",\"data\":\"6e756c6c\"}").toOption &&
  (answer "{\"name\":\"x\",\"program\":\"31\",\"data\":\"6E756C6C\"}").toOption.isSome
-- a recipe's leaf that is cut short and one that is no hex are two faults, each with its cause
#guard answer "{\"name\":\"x\",\"program\":\"31\",\"data\":\"31\",\"built\":[[\"78\",{\"leaf\":\"81\"}]]}"
  matches .error (.recipe "x" (.cbor .leaf (.unexpectedEnd 1)))
#guard answer "{\"name\":\"x\",\"program\":\"31\",\"data\":\"31\",\"built\":[[\"78\",{\"leaf\":\"zz\"}]]}"
  matches .error (.recipe "x" (.hex .leaf (.notHex 0)))
/- Under a limit past the cap, a case that ends within the cap has the record it has at the cap; a limit past the largest
is refused as ever. One that runs out at the cap says only that, and the cap itself is a limit like any other. -/
#guard recordOf "true" "null" ",\"gasLimit\":9007199254740991" == recordOf "true" "null"
#guard endsIn (recordOf "true" "null" ",\"gasLimit\":9007199254740992")
  "{\"error\":{\"kind\":\"Limit\",\"reason\":{\"max\":9007199254740991,\"bits\":54,\"kind\":\"GasRange\"}}}" 0
#guard
  let costly := Input.text ("[" ++ String.join (List.replicate 90000 "1,") ++ "1]")
  let at_ (limit : Nat) : Verdict := evaluated ⟨"x", costly, .text "null", [], [], limit⟩ []
  at_ (2 ^ 24 + 1) matches .overCap 16777216 && at_ (2 ^ 24) matches .ended (.error (.outOfGas _ 16777216)) 16777216

end DiffRunner

/-- The most lines one run answers. The loop over them ends because this is a number, so nothing here is `partial`. -/
def maxLines : Nat := 2 ^ 62

def main : IO UInt32 := do
  let input ← IO.getStdin
  let output ← IO.getStdout
  for _ in [0:maxLines] do
    let line ← input.getLine
    if line.isEmpty then return 0
    match DiffRunner.answer line with
    | .ok record =>
      output.putStrLn record
      output.flush
    | .error fault =>
      IO.eprintln s!"difffuzz: {repr fault}"
      return 1
  return 0
