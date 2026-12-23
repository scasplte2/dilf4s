import Jlvm.Cbor
import Jlvm.Json

/-
Programs (docs/specs/jlvm.md section 1): the syntax tree, the JSON surface parser, the bounds checked before anything
runs, and compilation into the evaluation form (`Node`), whose shape errors are `Malformed`, with the gas the inputs'
charges took (jlvm.md section 7).
The parser and the bounds follow the reference (`Parser.scala`, `Ast.scala`, `Node.scala`); only evaluation is
restricted to the slice (`Eval.lean`).
-/

namespace Jlvm

open Json

-- the match equations named in the parser are used by its termination proofs
set_option linter.unusedVariables false

/-- The operations of language version 1, by the rules of `jlvm-op` (shared/schemas/jlvm.cddl), in its order: a closed
type, so a name that is not an identifier (`!`, `===`) is still a typed member (`not`, `strictEq`). Text names an
operation only at the surface, where `Op.ofWire` and `opNamed` read it. -/
inductive Op where
  | «if» | and | or | not | truthy | «default» | «let» | eq | ne | strictEq | strictNe | lt | le | gt | ge | add | sub
  | mul | div | mod | min | max | abs | round | roundHalfUp | floor | ceil | pow | map | filter | reduce | all | «some»
  | «none» | find | count | merge | «in» | intersect | unique | slice | reverse | flatten | length | cat | substr | lower
  | upper | join | split | trim | startsWith | endsWith | keys | values | entries | get | has | set | unset | «exists»
  | missing | missingSome | typeOf | hex | unhex | hexToInt | bytesToInt | intToBytes | sha256 | sha3_256 | keccak256
  | blake2b256 | ed25519Verify | ed25519VerifyStrict | secp256k1Verify | bip340Verify | ecrecover | blsVerify
  | blsAggregateVerify | poseidon | pmtVerify | groth16Verify | ecvrfVerify | bn254Add | bn254Mul | bn254Pairing
  | schnorrVerify | sigmaVerify | merkleVerify | merkleConsistencyVerify | trieVerify | triePrefixVerify
  | trieRangeVerify
  deriving DecidableEq, Repr, Inhabited

/-- An operation's wire name (`jlvm-op`). -/
def Op.wire : Op → String
  | .«if» => "if" | .and => "and" | .or => "or" | .not => "!" | .truthy => "!!" | .«default» => "default"
  | .«let» => "let" | .eq => "==" | .ne => "!=" | .strictEq => "===" | .strictNe => "!==" | .lt => "<" | .le => "<="
  | .gt => ">" | .ge => ">=" | .add => "+" | .sub => "-" | .mul => "*" | .div => "/" | .mod => "%" | .min => "min"
  | .max => "max" | .abs => "abs" | .round => "round" | .roundHalfUp => "round_half_up" | .floor => "floor"
  | .ceil => "ceil" | .pow => "pow" | .map => "map" | .filter => "filter" | .reduce => "reduce" | .all => "all"
  | .«some» => "some" | .«none» => "none" | .find => "find" | .count => "count" | .merge => "merge" | .«in» => "in"
  | .intersect => "intersect" | .unique => "unique" | .slice => "slice" | .reverse => "reverse"
  | .flatten => "flatten" | .length => "length" | .cat => "cat" | .substr => "substr" | .lower => "lower"
  | .upper => "upper" | .join => "join" | .split => "split" | .trim => "trim" | .startsWith => "startsWith"
  | .endsWith => "endsWith" | .keys => "keys" | .values => "values" | .entries => "entries" | .get => "get"
  | .has => "has" | .set => "set" | .unset => "unset" | .«exists» => "exists" | .missing => "missing"
  | .missingSome => "missing_some" | .typeOf => "typeof" | .hex => "hex" | .unhex => "unhex"
  | .hexToInt => "hex_to_int" | .bytesToInt => "bytes_to_int" | .intToBytes => "int_to_bytes" | .sha256 => "sha256"
  | .sha3_256 => "sha3_256" | .keccak256 => "keccak256" | .blake2b256 => "blake2b256"
  | .ed25519Verify => "ed25519_verify" | .ed25519VerifyStrict => "ed25519_verify_strict"
  | .secp256k1Verify => "secp256k1_verify" | .bip340Verify => "bip340_verify" | .ecrecover => "ecrecover"
  | .blsVerify => "bls_verify" | .blsAggregateVerify => "bls_aggregate_verify" | .poseidon => "poseidon"
  | .pmtVerify => "pmt_verify" | .groth16Verify => "groth16_verify" | .ecvrfVerify => "ecvrf_verify"
  | .bn254Add => "bn254_add" | .bn254Mul => "bn254_mul" | .bn254Pairing => "bn254_pairing"
  | .schnorrVerify => "schnorr_verify" | .sigmaVerify => "sigma_verify" | .merkleVerify => "merkle_verify"
  | .merkleConsistencyVerify => "merkle_consistency_verify" | .trieVerify => "trie_verify"
  | .triePrefixVerify => "trie_prefix_verify" | .trieRangeVerify => "trie_range_verify"

/-- Every operation, in `jlvm-op`'s order. -/
def Op.every : List Op :=
  [.«if», .and, .or, .not, .truthy, .«default», .«let», .eq, .ne, .strictEq, .strictNe, .lt, .le, .gt, .ge, .add, .sub,
   .mul, .div, .mod, .min, .max, .abs, .round, .roundHalfUp, .floor, .ceil, .pow, .map, .filter, .reduce, .all, .«some»,
   .«none», .find, .count, .merge, .«in», .intersect, .unique, .slice, .reverse, .flatten, .length, .cat, .substr,
   .lower, .upper, .join, .split, .trim, .startsWith, .endsWith, .keys, .values, .entries, .get, .has, .set, .unset,
   .«exists», .missing, .missingSome, .typeOf, .hex, .unhex, .hexToInt, .bytesToInt, .intToBytes, .sha256, .sha3_256,
   .keccak256, .blake2b256, .ed25519Verify, .ed25519VerifyStrict, .secp256k1Verify, .bip340Verify, .ecrecover,
   .blsVerify, .blsAggregateVerify, .poseidon, .pmtVerify, .groth16Verify, .ecvrfVerify, .bn254Add, .bn254Mul,
   .bn254Pairing, .schnorrVerify, .sigmaVerify, .merkleVerify, .merkleConsistencyVerify, .trieVerify,
   .triePrefixVerify, .trieRangeVerify]

/-- `every` lists every operation. -/
theorem Op.mem_every (o : Op) : o ∈ Op.every := by cases o <;> decide

/-- The operation a wire name names: `none` for text that names none. -/
def Op.ofWire (s : String) : Option Op := Op.every.find? (·.wire == s)

/-- Reading an operation's wire name gives the operation back: the wire names are distinct, so reading one is exact. -/
theorem Op.ofWire_wire (o : Op) : Op.ofWire o.wire = Option.some o := by cases o <;> decide +kernel

/-- Surface aliases, recorded as the operation they name. -/
def aliasOf : String → Option Op
  | "getKey" => some .get
  | "setKey" => some .set
  | "deleteKey" => some .unset
  | "size" => some .length
  | _ => none

/-- The operation a surface name denotes: by its wire name, or an alias. -/
def opNamed (s : String) : Option Op := (Op.ofWire s).orElse (fun _ => aliasOf s)

/-- Names that read like operations but are not (jlvm.md section 1). -/
def removedNames : List String :=
  ["prove_dlog_verify", "prove_dhtuple_verify", "mpt_verify", "mpt_prefix_verify", "smt_verify", "noop"]

/-- The operations whose single non-array argument is spread. -/
def variadic : List Op := [.add, .mul, .min, .max, .cat, .merge]

/-- Names that may not head an array, which would read as a call. -/
def callName (s : String) : Bool := s = "var" || (opNamed s).isSome || removedNames.contains s

/-- A `var` path: `$name.path` reads a binding; any other path reads the data. -/
inductive VarRef where
  | data (path : List String)
  | bound (name : String) (path : List String)
  deriving DecidableEq, Repr, Inhabited

def VarRef.render : VarRef → String
  | .data p => ".".intercalate p
  | .bound n p => ".".intercalate (("$" ++ n) :: p)

/-- The `.`-separated segments of a path; `""` is the whole data. An empty segment, or an empty binding name, does not
parse. -/
def VarRef.parse (s : String) : Option VarRef :=
  if s.isEmpty then some (.data []) else
    let segs := s.splitOn "."
    if segs.any (·.isEmpty) then none else
      match segs with
      | h :: rest =>
        if h.startsWith "$" then
          let name := h.drop 1 |>.toString
          if name.isEmpty then none else some (.bound name rest)
        else some (.data segs)
      | [] => some (.data [])

/-- Where an operation-level error arose (`jlvm-site` in shared/schemas/jlvm-errors.cddl): an operation, or `var`, a
computed path's read. -/
inductive Site where
  | op (o : Op)
  | var
  deriving DecidableEq, Repr, Inhabited

/-- A site's wire text: the operation's name, or `var`. -/
def Site.wire : Site → String
  | .op o => o.wire
  | .var => "var"

/-- A site, read from its wire text: `none` for text that names neither. -/
def Site.ofWire : String → Option Site
  | "var" => some .var
  | s => (Op.ofWire s).map .op

/-- How many arguments an operation takes (`jlvm-argument-count`). -/
inductive ArgumentCount where
  | exactly (count : Nat)
  | between (min max : Nat)
  | atLeast (min : Nat)
  deriving DecidableEq, Repr, Inhabited

/-- Parse and run-time errors (jlvm.md section 3), each operation-level one with its site (the error's `op`),
and an `Arity` with the counts it takes and the one it got. -/
inductive Err where
  | malformed
  | type (site : Site)
  | arity (site : Site) (expected : ArgumentCount) (actual : Nat)
  | arithmetic (site : Site)
  | domain (site : Site)
  | limit
  deriving DecidableEq, Repr, Inhabited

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
def defaultValue (j : Json) : Except Err Value :=
  match defaultJson j with
  | some x => .ok (literal x)
  | none => .error .malformed

mutual
/-- One JSON value of the surface as an expression (`Parser.expression`). -/
def expression : Json → Except Err Expr
  | .null => .ok (.lit .null)
  | .bool b => .ok (.lit (.bool b))
  | .num q => .ok (.lit (.num q))
  | .str s => .ok (.lit (literal (.str s)))
  | .arr items => do
    match items with
    | .str s :: _ => if callName s then throw .malformed else pure ()
    | _ => pure ()
    .arr <$> elementsOf items
  | .obj [(k, a)] => single k a
  | .obj fs => .obj <$> sortFields <$> fieldsOf fs
termination_by j => (sizeOf j, 1)
def elementsOf : List Json → Except Err (List Expr)
  | [] => .ok []
  | x :: xs => do pure ((← expression x) :: (← elementsOf xs))
termination_by xs => (sizeOf xs, 1)
def fieldsOf : List (String × Json) → Except Err (List (String × Expr))
  | [] => .ok []
  | (k, x) :: fs => do pure ((k, ← expression x) :: (← fieldsOf fs))
termination_by fs => (sizeOf fs, 1)
/-- A single-key object: a keyword, an operation, a `_` map expression, or a parse error. -/
def single (k : String) (a : Json) : Except Err Expr :=
  if k = "literal" then .ok (.lit (literal a))
  else if k = "var" then varForm a
  else if k = "object" then
    match h : a with
    | .obj fs => .obj <$> sortFields <$> fieldsOf fs
    | _ => .error .malformed
  else if k.startsWith "_" then (fun x => .obj [(k, x)]) <$> expression a
  else if removedNames.contains k then .error .malformed
  else match opNamed k with
    | none => .error .malformed
    | some op =>
      match h : a with
      | .arr items => .apply op <$> (if op = .«let» then letArguments items else elementsOf items)
      | _ => if variadic.contains op then .spread op <$> expression a else (fun x => .apply op [x]) <$> expression a
termination_by (sizeOf a, 4)
decreasing_by all_goals (try subst h) <;> simp_wf <;> omega
/-- `let`'s arguments. Its bindings' `[name, expression]` pairs are read as plain lists: a name is never code, so a pair
headed by an operation's name is not a call. -/
def letArguments : List Json → Except Err (List Expr)
  | [.arr bindings, body] => do pure [.arr (← bindingsOf bindings), ← expression body]
  | items => elementsOf items
termination_by items => (sizeOf items, 2)
def bindingsOf : List Json → Except Err (List Expr)
  | [] => .ok []
  | .arr pair :: rest => do pure (.arr (← elementsOf pair) :: (← bindingsOf rest))
  | x :: rest => do pure ((← expression x) :: (← bindingsOf rest))
termination_by items => (sizeOf items, 1)
/-- `{"var": p}` and `{"var": [p, default]}`. -/
def varForm : Json → Except Err Expr
  | .arr [p] => path p none
  | .arr [p, d] => do
    let dv ← defaultValue d
    path p (if dv = .null then none else some dv)
  | .arr _ => .error .malformed
  | p => path p none
termination_by j => (sizeOf j, 3)
/-- Text or an integer is a path; an object or array computes one. -/
def path (j : Json) (d : Option Value) : Except Err Expr :=
  match h : j with
  | .str s => match VarRef.parse s with
    | some r => .ok (.var r d)
    | none => .error .malformed
  | .num q =>
    if q.den = 1 then
      match VarRef.parse (toString q.num) with
      | some r => .ok (.var r d)
      | none => .error .malformed
    else .error .malformed
  | .obj _ => (fun x => .varAt x d) <$> expression j
  | .arr items => (fun xs => .varAt (.arr xs) d) <$> elementsOf items
  | _ => .error .malformed
termination_by (sizeOf j, 2)
decreasing_by all_goals (try subst h) <;> simp_wf <;> omega
end

/-- A `var` node of a canonical form: its path, which is text that parses, and its default. -/
def varOf (path : Value) (dflt : Option Value) : Except Err Expr :=
  match path with
  | .text p =>
    match VarRef.parse p with
    | some r => .ok (.var r dflt)
    | none => .error .malformed
  | _ => .error .malformed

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
  | .arr (.lit (.text s) :: xs) => 1 + max (if callName s then 1 else 0) (Expr.surfaceDepthList xs)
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

/-- Why a literal or default has no surface form: a number with no decimal, or with one past JSON's bounds (`Render`), or
text that would read back as bytes (`HexTextSurface`). Each is a `Malformed` of the program. -/
inductive LiteralRefusal where
  | nonTerminating | overLong | hexText
  deriving DecidableEq, Repr

/-- Why JSON cannot write a number, if it cannot: it writes decimals of at most 10,000 places and as many significant
digits. -/
def numberRefusal (q : Rat) : Option LiteralRefusal :=
  match decimalScale q with
  | none => some .nonTerminating
  | some (scale, _, _) =>
    if scale ≤ Json.maxDigits ∧ q.num.natAbs * 10 ^ scale < q.den * 10 ^ Json.maxDigits then none else some .overLong

/-- A map's entries in code-point order of their keys: canonical order puts the shorter key first. -/
def codePointOrder (es : List (String × Value)) : List (String × Value) :=
  es.mergeSort (fun a b => !decide (b.1 < a.1))

/-- The first of a value's numbers that JSON cannot write, in the order its rendering writes them: a map's entries are put
in the code-point order of their keys, not the canonical order they are held in, and nothing after the first is read. -/
def firstNumber : Value → Option LiteralRefusal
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

/-- Why a literal or default has no surface form, if it has none: all its numbers first, then its text (jlvm.md section 1,
"Every program has a surface form"). -/
def surfaceRefusal (v : Value) : Option LiteralRefusal :=
  match firstNumber v with
  | some r => some r
  | none => if holdsHex v then some .hexText else none

/- Hex text before 1/3 in an array is refused for 1/3, and alone for itself. In a map, "aa" comes before "b" in code
points, and after it in the canonical order, so of two refusals the one at "aa" is given. -/
#guard (codePointOrder [("b", .null), ("aa", .null)]).map Prod.fst == ["aa", "b"]
#guard surfaceRefusal (.arr [.text "0xab", .num (1 / 3)]) == some .nonTerminating
#guard surfaceRefusal (.arr [.text "0xab", .num (1 / 2)]) == some .hexText
#guard surfaceRefusal (.map [("b", .num (1 / 3)), ("aa", .num (1 / 2 ^ 10001))]) == some .overLong
#guard surfaceRefusal (.map [("b", .num (1 / 2 ^ 10001)), ("aa", .num (1 / 3))]) == some .nonTerminating

mutual
/-- Whether every spread is one the surface can write: of a variadic operation, and not of an array expression, which
would be its argument list. -/
def Expr.spreadsWritten : Expr → Bool
  | .lit _ | .var _ _ => true
  | .varAt x _ => x.spreadsWritten
  | .apply _ as => Expr.spreadsWrittenList as
  | .spread _ (.arr _) => false
  | .spread op a => variadic.contains op && a.spreadsWritten
  | .arr xs => Expr.spreadsWrittenList xs
  | .obj fs => Expr.spreadsWrittenFields fs
def Expr.spreadsWrittenList : List Expr → Bool
  | [] => true
  | x :: xs => x.spreadsWritten && Expr.spreadsWrittenList xs
def Expr.spreadsWrittenFields : List (String × Expr) → Bool
  | [] => true
  | (_, x) :: fs => x.spreadsWritten && Expr.spreadsWrittenFields fs
end

mutual
/-- The first literal or default with no surface form, in the order the text writes them: a computed path before its
default. -/
def Expr.literalRefusal : Expr → Option LiteralRefusal
  | .lit v => surfaceRefusal v
  | .var _ d => d.bind surfaceRefusal
  | .varAt x d => x.literalRefusal.or (d.bind surfaceRefusal)
  | .apply _ as => Expr.literalRefusalList as
  | .spread _ a => a.literalRefusal
  | .arr xs => Expr.literalRefusalList xs
  | .obj fs => Expr.literalRefusalFields fs
def Expr.literalRefusalList : List Expr → Option LiteralRefusal
  | [] => none
  | x :: xs =>
    match x.literalRefusal with
    | some r => some r
    | none => Expr.literalRefusalList xs
def Expr.literalRefusalFields : List (String × Expr) → Option LiteralRefusal
  | [] => none
  | (_, x) :: fs =>
    match x.literalRefusal with
    | some r => some r
    | none => Expr.literalRefusalFields fs
end

/-- What makes a syntax tree a program, in jlvm.md section 1's order: the bounds on its size and nesting (`Limit`), the
spreads (`Malformed`), the depths of its surface text and of its canonical form, whose record `{"jlvm": 1, "expr": ...}`
adds a level (`Limit`), then its literals' surface forms (`Malformed`), the costliest. A tree read from text never fails
the second or the last. -/
def checkProgram (e : Expr) : Except Err Unit :=
  if e.size > maxProgramSize then .error .limit
  else if e.nesting > 256 then .error .limit
  else if !e.spreadsWritten then .error .malformed
  else if e.surfaceDepth > 256 then .error .limit
  else if 1 + e.canonicalDepth > 256 then .error .limit
  else if e.literalRefusal.isSome then .error .malformed
  else .ok ()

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

/-- An operation by its own name: the canonical form holds no alias. -/
def ownOp (name : String) : Except Err Op :=
  match Op.ofWire name with
  | some op => .ok op
  | none => .error .malformed

mutual
/-- The expression a canonical form denotes. A node of no expression's shape and a `var` path that does not parse are both
`Malformed`, so jlvm.md's order between them cannot be seen here. -/
def Expr.ofForm : Value → Except Err Expr
  | .map [] => .ok (.lit .null)
  | .map [(k, v)] =>
    if k = "lit" then .ok (.lit v)
    else if k = "var" then varOf v none
    else if k = "path" then (.varAt · none) <$> Expr.ofForm v
    else if k = "arr" then
      match v with
      | .arr xs => .arr <$> Expr.ofFormList xs
      | _ => .error .malformed
    else if k = "map" then
      match v with
      | .map es => (fun fs => .obj (sortFields fs)) <$> Expr.ofFormFields es
      | _ => .error .malformed
    else .error .malformed
  | .map [(k, v), (k', v')] =>
    if k = "var" ∧ k' = "default" then varOf v (some v')
    else if k = "path" ∧ k' = "default" then (.varAt · (some v')) <$> Expr.ofForm v
    else if k = "op" ∧ k' = "args" then
      match v, v' with
      | .text name, .arr as => do pure (.apply (← ownOp name) (← Expr.ofFormList as))
      | _, _ => .error .malformed
    else if k = "arg" ∧ k' = "spread" then
      match v' with
      | .text name => do pure (.spread (← ownOp name) (← Expr.ofForm v))
      | _ => .error .malformed
    else .error .malformed
  | _ => .error .malformed
def Expr.ofFormList : List Value → Except Err (List Expr)
  | [] => .ok []
  | x :: xs => do pure ((← Expr.ofForm x) :: (← Expr.ofFormList xs))
def Expr.ofFormFields : List (String × Value) → Except Err (List (String × Expr))
  | [] => .ok []
  | (k, x) :: fs => do pure ((k, ← Expr.ofForm x) :: (← Expr.ofFormFields fs))
end

/-- The heaviest canonical form read (`jlvm-max-canonical-weight`): past every program's. -/
def maxCanonicalWeight : Nat := 2 ^ 24

/-- The program a canonical form denotes (`Parser.fromCanonical`): its weight first, before anything reads it. -/
def ofCanonical (v : Value) : Except Err Expr :=
  if v.weight > maxCanonicalWeight then .error .limit else
    match v with
    | .map [("expr", x), ("jlvm", version)] => do
      if version ≠ .num 1 then throw .malformed
      let e ← Expr.ofForm x
      checkProgram e
      pure e
    | _ => .error .malformed

/-! ### Compilation (`Node.compile`) -/

/-- The strict operations of the slice: every argument is evaluated, left to right, before the operation runs. -/
inductive StrictOp where
  | not | truthy | eq | ne | strictEq | strictNe | lt | le | gt | ge | add | sub | mul | div | mod | min | max | abs
  | round | roundHalfUp | floor | ceil | pow | cat | merge | count | «in» | intersect | unique | slice | reverse | flatten
  | length | keys | values | entries | get | has | set | unset | «exists» | typeOf | substr | lower | upper | join | split | trim
  | startsWith | endsWith | hex | unhex | hexToInt | bytesToInt | intToBytes
  deriving DecidableEq, Repr, Inhabited

/-- The lazy logic operations of the slice. -/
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
  | .not => .not | .truthy => .truthy | .eq => .eq | .ne => .ne | .strictEq => .strictEq | .strictNe => .strictNe
  | .lt => .lt | .le => .le | .gt => .gt | .ge => .ge | .add => .add | .sub => .sub | .mul => .mul | .div => .div
  | .mod => .mod | .min => .min | .max => .max | .abs => .abs | .round => .round | .roundHalfUp => .roundHalfUp
  | .floor => .floor | .ceil => .ceil | .pow => .pow | .cat => .cat | .merge => .merge
  | .count => .count | .«in» => .«in» | .intersect => .intersect | .unique => .unique | .slice => .slice
  | .reverse => .reverse | .flatten => .flatten | .length => .length | .keys => .keys | .values => .values
  | .entries => .entries | .get => .get | .has => .has | .set => .set | .unset => .unset | .«exists» => .«exists»
  | .typeOf => .typeOf | .substr => .substr | .lower => .lower | .upper => .upper | .join => .join | .split => .split
  | .trim => .trim | .startsWith => .startsWith | .endsWith => .endsWith | .hex => .hex | .unhex => .unhex
  | .hexToInt => .hexToInt | .bytesToInt => .bytesToInt | .intToBytes => .intToBytes

def LookupOp.op : LookupOp → Op
  | .missing => .missing | .missingSome => .missingSome

def LogicOp.op : LogicOp → Op
  | .and => .and | .or => .or | .«default» => .«default»

def EachOp.op : EachOp → Op
  | .map => .map | .filter => .filter | .all => .all | .«none» => .«none» | .find => .find | .count => .count

/-- How the slice evaluates an operation: `if`'s branches, `let`, a lazy logic operation, a callback, `some`'s quorum,
`reduce`, a strict operation, a data lookup, or not at all (`other`: an operation outside the modelled slice, which no
in-scope program has). -/
inductive SliceForm where
  | cond
  | bind
  | logic (op : LogicOp)
  | each (op : EachOp)
  | quorum
  | fold
  | strict (op : StrictOp)
  | lookup (op : LookupOp)
  | other

/-- Each operation's form on `args` written arguments, so the slice is defined once, by an exhaustive match. Only `count`
reads the number: with 2 arguments it is a callback, and otherwise the length of an array (jlvm.md section 4.3). -/
def Op.form (args : Nat) : Op → SliceForm
  | .«if» => .cond
  | .«let» => .bind
  | .filter => .each .filter | .«none» => .each .«none» | .find => .each .find
  | .count => if args = 2 then .each .count else .strict .count
  | .«some» => .quorum
  | .reduce => .fold
  | .and => .logic .and | .or => .logic .or | .«default» => .logic .«default»
  | .map => .each .map | .all => .each .all
  | .not => .strict .not | .truthy => .strict .truthy | .eq => .strict .eq | .ne => .strict .ne
  | .strictEq => .strict .strictEq | .strictNe => .strict .strictNe | .lt => .strict .lt | .le => .strict .le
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
  | .sha256 | .sha3_256 | .keccak256 | .blake2b256 | .ed25519Verify | .ed25519VerifyStrict
  | .secp256k1Verify | .bip340Verify | .ecrecover | .blsVerify | .blsAggregateVerify | .poseidon | .pmtVerify
  | .groth16Verify | .ecvrfVerify | .bn254Add | .bn254Mul | .bn254Pairing | .schnorrVerify | .sigmaVerify
  | .merkleVerify | .merkleConsistencyVerify | .trieVerify | .triePrefixVerify | .trieRangeVerify => .other

/-- The slice's own operation types name the operations whose form they are. -/
theorem StrictOp.form_op (s : StrictOp) (n : Nat) (h : s ≠ .count ∨ n ≠ 2) : s.op.form n = .strict s := by
  cases s <;> first | rfl | exact ite_eq_right (h.resolve_left (fun h => h rfl))
theorem LookupOp.form_op (l : LookupOp) (n : Nat) : l.op.form n = .lookup l := by cases l <;> rfl
theorem LogicOp.form_op (l : LogicOp) (n : Nat) : l.op.form n = .logic l := by cases l <;> rfl
theorem EachOp.form_op (e : EachOp) (n : Nat) (h : e ≠ .count ∨ n = 2) : e.op.form n = .each e := by
  cases e <;> first | rfl | exact ite_eq_left (h.resolve_left (fun h => h rfl))

/-- Whether the slice evaluates an operation. -/
def Op.inSlice (o : Op) : Bool :=
  match o.form 0 with
  | .cond | .bind | .logic _ | .each _ | .quorum | .fold | .strict _ | .lookup _ => true
  | .other => false

/-- An operation is in the slice or not whatever the number of its arguments. -/
theorem Op.form_other (o : Op) (n : Nat) : (o.form n matches .other) = !o.inSlice := by
  cases o <;> first | rfl | (by_cases h : n = 2 <;> simp [Op.form, Op.inSlice, h])

/-- The slice, by wire name. -/
example : (Op.every.filter Op.inSlice).map Op.wire =
    ["if", "and", "or", "!", "!!", "default", "let", "==", "!=", "===", "!==", "<", "<=", ">", ">=", "+", "-", "*", "/",
     "%", "min", "max", "abs", "round", "round_half_up", "floor", "ceil", "pow", "map", "filter",
     "reduce", "all", "some", "none", "find", "count", "merge", "in", "intersect", "unique",
     "slice", "reverse", "flatten", "length", "cat", "substr", "lower", "upper", "join", "split", "trim",
     "startsWith", "endsWith", "keys", "values", "entries", "get", "has", "set", "unset", "exists", "missing",
     "missing_some", "typeof", "hex", "unhex", "hex_to_int", "bytes_to_int", "int_to_bytes"] := by decide

/-- The evaluation form. `other` is an operation outside the modelled slice: no in-scope program has one. -/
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
  | other (op : Op)
  deriving Inhabited, Repr

def pairs : List Node → List (Node × Node)
  | c :: t :: rest => (c, t) :: pairs rest
  | _ => []

/-- A spread argument's node: a strict operation's spread, or an operation outside the slice. -/
def spreadNode (op : Op) (arg : Node) : Node :=
  match op.form 1 with
  | .strict s => .spread s arg
  | .cond | .bind | .logic _ | .each _ | .quorum | .fold | .lookup _ | .other => .other op

/-- Whether a `let` may bind a name: not empty, without `.`, and without a leading `$` (jlvm.md section 4.2). -/
def bindable (name : String) : Bool := !name.isEmpty && !name.contains '.' && !name.startsWith "$"

/-- Why a `let`'s bindings are refused, before anything in them is compiled. Each is a `Malformed` of the program. -/
inductive BindingRefusal where
  | bindingsShape | bindingShape | bindingName | duplicateBinding
  deriving DecidableEq, Repr

/-- The names a `let` binds, in order: each binding's shape and then its name, and once all are read, no name twice
(jlvm.md section 4.2). -/
def letNames (bindings : Expr) : Except BindingRefusal (List String) := do
  let named (name : String) : Except BindingRefusal String :=
    if bindable name then .ok name else .error .bindingName
  let names ← match bindings with
    | .arr pairs => pairs.mapM (fun
      | .arr [.lit (.text name), _] => named name
      | _ => .error .bindingShape)
    | .obj fields => fields.mapM (fun f => named f.1)
    | _ => .error .bindingsShape
  let sorted := names.mergeSort
  if (sorted.zip sorted.tail).any (fun (a, b) => a == b) then throw .duplicateBinding
  pure names

/-- Why an expression does not compile. Each is a `Malformed` of the program (`compileProgram`). -/
inductive CompileRefusal where
  | binding (why : BindingRefusal)
  | bindingShadow | formArguments | spreadKind
  deriving DecidableEq, Repr

/-- Whether a plain path's first segment names one of `lets`: a binding is read only as `$name`. -/
def VarRef.shadowed (lets : List String) : VarRef → Bool
  | .data (first :: _) => lets.contains first
  | .data [] | .bound _ _ => false

mutual
/-- An expression's evaluation form, `lets` the names `let` binds around it. A `let`'s names are all checked first (`letNames`), then each binding's
expression is compiled, then the body. -/
def compile (lets : List String) : Expr → Except CompileRefusal Node
  | .lit v => .ok (.const v)
  | .var r d => if r.shadowed lets then .error .bindingShadow else .ok (.read r d)
  | .varAt p d => (fun n => .readAt n d) <$> compile lets p
  | .spread op a => do
    let n ← compile lets a
    match n with
    | .const (.arr _) => pure (spreadNode op n)
    | .const _ => throw .spreadKind
    | .objectOf _ => throw .spreadKind
    | _ => pure (spreadNode op n)
  | .arr xs => .arrayOf <$> compileList lets xs
  | .obj fs => .objectOf <$> compileFields lets fs
  | .apply op args =>
    match op.form args.length with
    | .cond => do
      let ns ← compileList lets args
      if ns.length ≥ 2 ∧ ns.length % 2 = 0 then pure (.cond (pairs ns) (.const .null))
      else if ns.length ≥ 3 then pure (.cond (pairs ns.dropLast) (ns.getLast?.getD (.const .null)))
      else throw .formArguments
    | .bind =>
      match args with
      | [bindings, body] => do
        let names ← (letNames bindings).mapError .binding
        let nodes ← match bindings with
          | .arr pairs => compilePairs lets names pairs
          | .obj fields => compileBindings lets names fields
          | _ => throw (.binding .bindingsShape)
        pure (.bind nodes (← compile (names ++ lets) body))
      | _ => throw (.binding .bindingsShape)
    | .logic l => .logic l <$> compileList lets args
    | .each e =>
      match args with
      | [over, body] => do pure (.each e (← compile lets over) (← compile lets body))
      | _ => throw .formArguments
    | .quorum =>
      match args with
      | [over, body] => do pure (.quorum (← compile lets over) (← compile lets body) none)
      | [over, body, least] => do
        pure (.quorum (← compile lets over) (← compile lets body) (some (← compile lets least)))
      | _ => throw .formArguments
    | .fold =>
      match args with
      | [over, body] => do pure (.fold (← compile lets over) (← compile lets body) none)
      | [over, body, init] => do
        pure (.fold (← compile lets over) (← compile lets body) (some (← compile lets init)))
      | _ => throw .formArguments
    | .strict s => .strict s <$> compileList lets args
    | .lookup l => .lookup l <$> compileList lets args
    | .other => pure (.other op)
termination_by x => sizeOf x
def compileList (lets : List String) : List Expr → Except CompileRefusal (List Node)
  | [] => .ok []
  | x :: xs => do pure ((← compile lets x) :: (← compileList lets xs))
termination_by xs => sizeOf xs
def compileFields (lets : List String) : List (String × Expr) → Except CompileRefusal (List (String × Node))
  | [] => .ok []
  | (k, x) :: fs => do pure ((k, ← compile lets x) :: (← compileFields lets fs))
termination_by fs => sizeOf fs
/-- A `let`'s `[name, expression]` pairs, `later` the names still to bind: each expression sees the names before it. -/
def compilePairs (scope later : List String) : List Expr → Except CompileRefusal (List (String × Node))
  | [] => .ok []
  | .arr [_, x] :: rest => do
    let node ← compile scope x
    match later with
    | name :: later => pure ((name, node) :: (← compilePairs (name :: scope) later rest))
    | [] => throw (.binding .bindingShape)
  | _ :: _ => .error (.binding .bindingShape)
termination_by ps => sizeOf ps
/-- `compilePairs`, for bindings written as an object: its fields, in code-point order of their names. -/
def compileBindings (scope later : List String) : List (String × Expr) → Except CompileRefusal (List (String × Node))
  | [] => .ok []
  | (_, x) :: rest => do
    let node ← compile scope x
    match later with
    | name :: later => pure ((name, node) :: (← compileBindings (name :: scope) later rest))
    | [] => throw (.binding .bindingShape)
termination_by fs => sizeOf fs
end

/-- A program's evaluation form, compiled with no name bound: any refusal is `Malformed`. -/
def compileProgram (e : Expr) : Except Err Node := (compile [] e).mapError (fun _ => .malformed)

/- A `let`'s names are read before anything in it is compiled. Each binding of `a` here holds an `if` of no arguments,
which does not compile: a name bound twice is found first, and a bad name after both before that. With one binding, the
`if` is what refuses. -/
#guard
  let binding (name : String) : Expr := .arr [.lit (.text name), .apply .«if» []]
  let refusal (names : List String) : Option CompileRefusal :=
    match compile [] (.apply .«let» [.arr (names.map binding), .lit .null]) with
    | .error r => some r
    | .ok _ => none
  refusal ["a", "a"] == some (.binding .duplicateBinding) && refusal ["a", "a", "$b"] == some (.binding .bindingName) &&
    refusal ["a"] == some .formArguments

/-- Program text to its form (`Parser.parse`): the strict JSON parser (a depth refusal is `Limit`, anything else
`Malformed`), the surface, then the bounds; with the exponent units the parse spent, a refusal's included (jlvm.md
section 7 charges them as the parser reaches each literal). -/
def readProgramSpent (text : String) : Except (Err × Nat) (Expr × Nat) := do
  let (j, units) ← match Json.parseSpent text with
    | .ok r => pure r
    | .error (.depthExceeded, n) => throw (.limit, n)
    | .error (_, n) => throw (.malformed, n)
  let e ← (expression j).mapError (·, units)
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
  | .error (_, units) => .error (.malformed, units)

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
#guard readProgram ("{\"var\":" ++ quotedPath 126 ++ "}") matches .error .limit
#guard (Json.parse ("{\"var\":" ++ quotedPath 126 ++ "}")).isOk

end Jlvm
