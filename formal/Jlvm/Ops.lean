import Jlvm.Cbor
import Jlvm.Program

/-
What the strict operations compute on evaluated arguments (docs/specs/jlvm.md sections 2, 3 and 5), and the bounds every
value they read or build is checked against. Nothing here is metered: `Eval.lean` charges for an operation before it
runs one of these. An operation checks its arguments in the fixed order jlvm.md section 3 makes part of the language.
-/

namespace Jlvm

/-! ### Bounds (jlvm.md section 2) -/

def maxNumberBits : Nat := 4096
def maxWeight : Nat := 2 ^ 24

/-- An argument of another kind than those an operation reads there. -/
def wrongKind {α : Type} (op : Op) (kinds : List ValueKind) (v : Value) (role : Role := .argument) : Except Err α :=
  .error (.type (.op op) (.expected kinds (.of v) role))

/-- A number an operation reads or makes, past the number bound. -/
def tooWide (op : Op) : Err := .limit (.numberBits op maxNumberBits)

/-- A value past the weight bound, and what built it. -/
def tooHeavy (built : Construct) : Err := .limit (.valueWeight built maxWeight)

/-- A number operand within the number bound: not a number is `Type`, too wide `Limit`. -/
def numeric (op : Op) : Value → Except Err Rat
  | .num q => if bitLength q.num ≤ maxNumberBits ∧ natBits q.den ≤ maxNumberBits then .ok q else .error (tooWide op)
  | v => wrongKind op [.int, .rational] v

/-- An integer operand within the number bound: anything else is `Type`, too wide `Limit`. -/
def integral (op : Op) : Value → Except Err Int
  | .num q =>
    if q.den ≠ 1 then wrongKind op [.int] (.num q)
    else if bitLength q.num ≤ maxNumberBits then .ok q.num else .error (tooWide op)
  | v => wrongKind op [.int] v

/-- A number result within the number bound. -/
def numResult (op : Op) (q : Rat) : Except Err Value :=
  if bitLength q.num ≤ maxNumberBits ∧ natBits q.den ≤ maxNumberBits then .ok (.num q) else .error (tooWide op)

/-- A built value within the depth and weight bounds (`CanonicalValue.array` and `Values.bounded`). -/
def bounded (built : Construct) (v : Value) : Except Err Value :=
  if v.depth > Cbor.maxDepth then .error (.limit (.canonical built (.depthExceeded Cbor.maxDepth)))
  else if v.weight > maxWeight then .error (tooHeavy built) else .ok v

/-- An operation's result, `bounded`. -/
def result (op : Op) (v : Value) : Except Err Value := bounded (.operation op) v

/-! ### Strict operations -/

def unary (op : Op) (vs : List Value) (f : Value → Except Err Value) : Except Err Value :=
  match vs with
  | [a] => f a
  | _ => .error (.arity (.op op) (.exactly 1) vs.length)

def binary (op : Op) (vs : List Value) (f : Value → Value → Except Err Value) : Except Err Value :=
  match vs with
  | [a, b] => f a b
  | _ => .error (.arity (.op op) (.exactly 2) vs.length)

/-- Text by code point (the order of UTF-8 bytes), numbers exactly; anything else cannot be ordered. -/
def compareValues (op : Op) (a b : Value) : Except Err Ordering :=
  match a, b with
  | .text x, .text y => .ok (compare x y)
  | .num _, .num _ => do
    let x ← numeric op a
    let y ← numeric op b
    pure (if x < y then .lt else if x = y then .eq else .gt)
  | _, _ => .error (.type (.op op) (.ordering (.of a) (.of b)))

/-- What `compareValues` checks before it compares: both text, or both numbers within the bound, first then second. -/
def comparable (op : Op) (a b : Value) : Except Err Unit :=
  match a, b with
  | .text _, .text _ => .ok ()
  | .num _, .num _ => do
    let _ ← numeric op a
    let _ ← numeric op b
    pure ()
  | _, _ => .error (.type (.op op) (.ordering (.of a) (.of b)))

def ordering (op : Op) (vs : List Value) (holds : Ordering → Bool) (between : Bool) : Except Err Value :=
  match vs with
  | [a, b] => do pure (.bool (holds (← compareValues op a b)))
  | [a, b, c] =>
    if between then do
      -- cheap checks first: both pairs' kinds and widths before either comparison (conformance.md section 5)
      comparable op a b
      comparable op b c
      let x ← compareValues op a b
      let y ← compareValues op b c
      pure (.bool (holds x && holds y))
    else .error (.arity (.op op) (.exactly 2) 3)
  | _ => .error (.arity (.op op) (if between then .between 2 3 else .exactly 2) vs.length)

/-- An exact decimal, when the rational terminates (`Ratio.toDecimalString`). A number within the JLVM's bound is
never too long for one. -/
def decimal (q : Rat) : Except NotJson String :=
  if q.den = 1 then .ok (toString q.num) else
    match decimalScale q with
    | none => .error .nonTerminating
    | some (s, a, c) =>
      let scaled := q.num.natAbs * 5 ^ (s - c) * 2 ^ (s - a)
      let digits := (toString scaled).toList
      let padded := List.replicate (s + 1 - digits.length) '0' ++ digits
      let intPart := padded.take (padded.length - s)
      let frac := padded.drop (padded.length - s)
      .ok ((if q.num < 0 then "-" else "") ++ String.ofList intPart ++ "." ++ String.ofList frac)

/-- A piece's kind and, when it is a number, its bound: checked for every piece of `cat` before any is rendered (cheap
checks first, conformance.md section 5), so a later piece's kind or width is refused before an earlier number's
decimal is written (jlvm.md section 3, "Which refusal comes first"). -/
def renderable (op : Op) : Value → Except Err Unit
  | .text _ | .null | .bool _ => .ok ()
  | .num q => do
    let _ ← numeric op (.num q)
    pure ()
  | v => .error (.type (.op op) (.textRendering (.of v)))

/-- A piece of `cat`: text, a number (exact decimal) or a boolean; null is empty. Every piece is `renderable` first. -/
def piece (op : Op) : Value → Except Err String
  | .text s => .ok s
  | .null => .ok ""
  | .bool b => .ok (if b then "true" else "false")
  | .num q =>
    if q.den = 1 then
      if bitLength q.num ≤ maxNumberBits then .ok (toString q.num) else .error (tooWide op)
    else do
      let r ← numeric op (.num q)
      match decimal r with
      | .ok s => pure s
      | .error cause => throw (.arithmetic (.op op) (.nonTerminatingDecimal (.of r.num) (natBits r.den) cause))
  | v => .error (.type (.op op) (.textRendering (.of v)))

def isArr : Value → Bool
  | .arr _ => true
  | _ => false

def isBytes : Value → Bool
  | .bytes _ => true
  | _ => false

def isMap : Value → Bool
  | .map _ => true
  | _ => false

/-- An array argument's elements, any other argument itself (`merge` and `cat` of arrays). -/
def spreadOne : Value → List Value
  | .arr xs => xs
  | v => [v]

/-- The numbers `cat` renders, priced before rendering. -/
def catRendered (vs : List Value) : List Value :=
  if !vs.isEmpty ∧ (vs.all isArr ∨ vs.all isBytes) then [] else vs.filter (fun | .num _ => true | _ => false)

/-- `cat`: text, numbers and booleans, null as empty; arrays when every argument is one, bytes likewise. A
text's or a byte string's size is checked before it is built (jlvm.md section 5.5). -/
def cat (vs : List Value) : Except Err Value :=
  if !vs.isEmpty ∧ vs.all isArr then result .cat (.arr (vs.flatMap spreadOne))
  else if !vs.isEmpty ∧ vs.all isBytes then
    let length := (vs.map (fun | .bytes b => b.length | _ => 0)).sum
    if maxWeight < 1 + length then .error (tooHeavy (.operation .cat))
    else result .cat (.bytes (vs.flatMap (fun | .bytes b => b | _ => [])))
  else do
    vs.forM (renderable .cat)
    let ps ← vs.mapM (piece .cat)
    if maxWeight < 1 + (ps.map String.utf8ByteSize).sum then throw (tooHeavy (.operation .cat))
    result .cat (.text (String.join ps))

/-- The refusal an evaluation ends with, for the examples below. -/
private def refusalOf : Except Err Value → Option Err
  | .error e => some e
  | .ok _ => none

/- Every piece's kind and width before any is rendered: 1/3 beside a map is `Type`, and beside a number past the bound
`Limit`, not `Arithmetic` (1/3 has no terminating decimal); 1/3 alone is `Arithmetic`. -/
example : refusalOf (cat [.num (1 / 3), .map []]) =
    some (.type (.op .cat) (.textRendering .map)) := by decide +kernel
example : refusalOf (cat [.num (1 / 3), .num (2 ^ 4096)]) = some (tooWide .cat) := by decide +kernel
example : refusalOf (cat [.num (1 / 3)]) =
    some (.arithmetic (.op .cat) (.nonTerminatingDecimal ⟨false, 1⟩ 2 .nonTerminating)) := by decide +kernel

/- The bound is on the text's weight, 1 and its bytes: 2^24 - 1 bytes are built, and one more is `Limit`, as it is of byte
strings, here one string sixteen times over. The refusal is the same whether it comes before the result is built or
after, so these do not show which. -/
#guard
  let half := "".pushn 'a' (2 ^ 23)
  (cat [.text half, .text ("".pushn 'a' (2 ^ 23 - 1))]).isOk &&
    refusalOf (cat [.text half, .text half]) == some (tooHeavy (.operation .cat))
#guard refusalOf (cat (List.replicate 16 (.bytes (List.replicate (2 ^ 20) 0)))) ==
  some (tooHeavy (.operation .cat))

/-- `merge`: maps left to right, the last key winning; otherwise arrays concatenated and other values appended. -/
def merge (vs : List Value) : Except Err Value :=
  if vs.all isMap then
    let es := vs.foldl (fun acc v => match v with
      | .map es => es.foldl (fun acc (k, x) => Value.insertEntry k x acc) acc
      | _ => acc) []
    result .merge (.map es)
  else result .merge (.arr (vs.flatMap spreadOne))

def subtract (vs : List Value) : Except Err Value := do
  let qs ← vs.mapM (numeric .sub)
  match qs with
  | [a] => numResult .sub (-a)
  | [a, b] => numResult .sub (a - b)
  | _ => throw (.arity (.op .sub) (.between 1 2) vs.length)

def numUnary (op : Op) (vs : List Value) (f : Rat → Rat) : Except Err Value :=
  unary op vs (fun v => do numResult op (f (← numeric op v)))

/-- Both operands are read, first then second, before the operation runs. -/
def numBinary (op : Op) (vs : List Value) (f : Rat → Rat → Except Err Rat) : Except Err Value :=
  binary op vs (fun a b => do
    let x ← numeric op a
    let y ← numeric op b
    numResult op (← f x y))

def divide (a b : Rat) : Except Err Rat :=
  if b = 0 then .error (.arithmetic (.op .div) .divisionByZero) else .ok (a / b)

/-- `a - b·trunc(a/b)`, with the sign of `a`. -/
def remainder (a b : Rat) : Except Err Rat :=
  if b = 0 then .error (.arithmetic (.op .mod) .divisionByZero) else
    let q := a / b
    .ok (a - b * (q.num.tdiv q.den : Int))

/-- The largest integer at most `q`: `Int`'s division rounds down for a positive divisor. -/
def floorOf (q : Rat) : Int := q.num / (q.den : Int)

def ceilOf (q : Rat) : Int := -(-q.num / (q.den : Int))

/-- The nearest integer, a tie to the even one. -/
def roundHalfEven (q : Rat) : Int :=
  let low := floorOf q
  let twice := 2 * (q.num - low * q.den)
  if twice < q.den then low else if twice > q.den then low + 1 else if low % 2 = 0 then low else low + 1

/-- The nearest integer, a tie away from zero. -/
def roundHalfUp (q : Rat) : Int :=
  let magnitude : Int := (2 * q.num.natAbs + q.den) / (2 * q.den)
  if q.num < 0 then -magnitude else magnitude

/-- The largest exponent magnitude `pow` takes (`jlvm-max-exponent`). -/
def maxExponent : Nat := 999

/-- An integer power. Its exponent's range is checked first, then the result's size, before anything is raised: the wider
part's bit length times the exponent's magnitude, against the number bound. That product is an upper
bound of the result's bits, so a power that would fit can be refused too (`16^999`). Then 0 to a negative power divides by zero. -/
def power (base exponent : Rat) : Except Err Rat :=
  if exponent.den ≠ 1 ∨ exponent.num.natAbs > maxExponent then
    .error (.arithmetic (.op .pow) (.exponentRange maxExponent))
  else
    let e := exponent.num.natAbs
    if max (bitLength base.num) (natBits base.den) * e > maxNumberBits then .error (tooWide .pow)
    else if exponent.num ≥ 0 then .ok (mkRat (base.num ^ e) (base.den ^ e))
    else if base = 0 then .error (.arithmetic (.op .pow) .divisionByZero)
    else .ok (mkRat ((base.num.sign * base.den) ^ e) (base.num.natAbs ^ e))

/-- `count` of an array alone: its length. -/
def countOf : Value → Except Err Value
  | .arr xs => .ok (.num (xs.length : Int))
  | v => wrongKind .count [.array] v

/-- An integer position, any width: it is clamped to a length, never computed with (jlvm.md section 8 #17). -/
def position (op : Op) : Value → Except Err Int
  | .num q => if q.den = 1 then .ok q.num else wrongKind op [.int] (.num q)
  | v => wrongKind op [.int] v

/-- A position in a sequence of `n`, by JavaScript's bounds: a negative one counts from the end, and either is clamped. -/
def clamp (i : Int) (n : Nat) : Nat := if i < 0 then ((n : Int) + i).toNat else min i.toNat n

def arrayOf (op : Op) : Value → Except Err (List Value)
  | .arr xs => .ok xs
  | v => wrongKind op [.array] v

def entriesOf (op : Op) : Value → Except Err (List (String × Value))
  | .map es => .ok es
  | v => wrongKind op [.map] v

def textOf (op : Op) (v : Value) (role : Role := .argument) : Except Err String :=
  match v with
  | .text s => .ok s
  | v => wrongKind op [.text] v role

/-- `slice`: the array, then the start, then the end are read before any is used. -/
def slice (vs : List Value) : Except Err Value :=
  let cut (a start : Value) (stop : Option Value) : Except Err Value := do
    let xs ← arrayOf .slice a
    let i ← position .slice start
    let j ← stop.mapM (position .slice)
    let to := (j.map (clamp · xs.length)).getD xs.length
    result .slice (.arr ((xs.take to).drop (clamp i xs.length)))
  match vs with
  | [a, start] => cut a start none
  | [a, start, stop] => cut a start (some stop)
  | _ => .error (.arity (.op .slice) (.between 2 3) vs.length)

def lengthOf : Value → Except Err Value
  | .text s => .ok (.num (s.length : Int))
  | .arr xs => .ok (.num (xs.length : Int))
  | .bytes b => .ok (.num (b.length : Int))
  | .map es => .ok (.num (es.length : Int))
  | v => .error (.type (.op .length) (.length (.of v)))

/-- Whether `needle` occurs in the sequence as a run. -/
def occurs {α : Type} [BEq α] (needle : List α) : List α → Bool
  | [] => needle.isEmpty
  | x :: xs => needle.isPrefixOf (x :: xs) || occurs needle xs

/-- `in`: a null needle is in nothing, whatever the haystack. -/
def member (needle haystack : Value) : Except Err Value :=
  match needle, haystack with
  | .null, _ => .ok (.bool false)
  | .text n, .text h => .ok (.bool (occurs n.toList h.toList))
  | .bytes n, .bytes h => .ok (.bool (occurs n h))
  | n, .arr xs => .ok (.bool (xs.contains n))
  | n, h => .error (.type (.op .«in») (.membership (.of n) (.of h)))

/-- The most elements `unique` reads, and `intersect` in each of its arrays (jlvm.md section 2). -/
def maxDedupElements : Nat := 2 ^ 22

/-- An array short enough to deduplicate, from its length alone. -/
def dedupBounded (op : Op) (xs : List Value) : Except Err Unit :=
  if xs.length ≤ maxDedupElements then .ok ()
  else .error (.limit (.dedupElements op maxDedupElements))

/-- A value `unique` or `intersect` compares: a collection is compared by its encoding, which the encoding ceiling
bounds (jlvm.md section 7, "Deduplicating"). -/
def keyable (op : Op) (v : Value) : Except Err Unit :=
  match v with
  | .arr _ | .map _ =>
    if Cbor.encodedLength v ≤ Cbor.maxEncodedBytes then .ok ()
    else .error (.limit (.valueEncoding op Cbor.maxEncodedBytes))
  | .null | .bool _ | .num _ | .text _ | .bytes _ => .ok ()

/-- `unique`: every element is keyed before any is compared, and each value's first occurrence is kept. -/
def unique (v : Value) : Except Err Value := do
  let xs ← arrayOf .unique v
  dedupBounded .unique xs
  xs.forM (keyable .unique)
  result .unique (.arr xs.eraseDups)

/-- Whether every value is in `ys`: each is keyed as it is reached, up to the first that is missing. -/
def allIn (ys : List Value) : List Value → Except Err Bool
  | [] => .ok true
  | x :: xs => do
    keyable .intersect x
    if ys.contains x then allIn ys xs else pure false

/-- `intersect`: null is the empty set. Otherwise both kinds, then both lengths, then every element of the second array
keyed, and the first's as they are looked up. -/
def intersect (a b : Value) : Except Err Value :=
  match a, b with
  | .null, _ => .ok (.bool true)
  | .arr _, .null => .ok (.bool false)
  | _, _ => do
    let xs ← arrayOf .intersect a
    let ys ← arrayOf .intersect b
    dedupBounded .intersect xs
    dedupBounded .intersect ys
    ys.forM (keyable .intersect)
    pure (.bool (← allIn ys xs))

/-- `keys`, `values` and `entries`: `item` of each entry, each built within the bounds before the next and before the
array of them; of null, null. -/
def listing (op : Op) (item : String × Value → Except Err Value) : Value → Except Err Value
  | .null => .ok .null
  | .map es => do result op (.arr (← (codePointOrder es).mapM item))
  | v => wrongKind op [.map] v

def keysOf (v : Value) : Except Err Value := listing .keys (fun (k, _) => result .keys (.text k)) v

def valuesOf (v : Value) : Except Err Value := listing .values (fun (_, x) => .ok x) v

def pairsOf (v : Value) : Except Err Value :=
  listing .entries (fun (k, x) => do result .entries (.arr [← result .entries (.text k), x])) v

/- Of a pair too heavy and a later one that nests the array of pairs too deep, the first refuses. -/
#guard
  let heavy := Value.sharedPair 24
  let deep := Nat.repeat (fun v => Value.arr [v]) 255 .null
  refusalOf (pairsOf (.map [("a", heavy), ("b", deep)])) == some (tooHeavy (.operation .entries)) &&
    refusalOf (pairsOf (.map [("a", deep)])) == some (.limit (.canonical (.operation .entries) (.depthExceeded 256)))

/-- The element at an integer index, or the default for a null: an index outside the array names nothing, whatever its
width. -/
def elementAt (xs : List Value) (i : Int) (dflt : Value) : Value :=
  let x := if i < 0 then .null else xs[i.toNat]?.getD .null
  if x = .null then dflt else x

/-- `get`: the first argument's kind, a map or an array, and then the second's, text for the one and an integer for the
other; what it holds is returned as it is. -/
def get (vs : List Value) : Except Err Value :=
  let read (o k dflt : Value) : Except Err Value :=
    match o, k with
    | .map es, k => do pure ((Value.lookup es (← textOf .get k)).getD dflt)
    | .arr xs, .num q => if q.den = 1 then .ok (elementAt xs q.num dflt) else wrongKind .get [.int] (.num q)
    | .arr _, k => wrongKind .get [.int] k
    | o, _ => wrongKind .get [.map, .array] o
  match vs with
  | [o, k] => read o k .null
  | [o, k, dflt] => read o k dflt
  | _ => .error (.arity (.op .get) (.between 2 3) vs.length)

def has (m k : Value) : Except Err Value := do
  let es ← entriesOf .has m
  let key ← textOf .has k
  pure (.bool (Value.lookup es key).isSome)

/-- `set` and `unset` (which sets null): a null value removes the key, and the map built is bounded either way. -/
def update (op : Op) (m k v : Value) : Except Err Value := do
  let es ← entriesOf op m
  let key ← textOf op k
  result op (.map (Value.insertEntry key v es))

def set (vs : List Value) : Except Err Value :=
  match vs with
  | [m, k, v] => update .set m k v
  | _ => .error (.arity (.op .set) (.exactly 3) vs.length)

/-! ### Text (jlvm.md section 2) -/

/-- `substr`: the text, then the start, then the length are read before any is used. A negative length drops that many
from the end of the text. -/
def substr (vs : List Value) : Except Err Value :=
  let cut (s start : Value) (length : Option Value) : Except Err Value := do
    let cs := (← textOf .substr s).toList
    let i ← position .substr start
    let l ← length.mapM (position .substr)
    let lo := clamp i cs.length
    let to := match l with
      | none => cs.length
      | some l => if l < 0 then clamp l cs.length else lo + min l.toNat (cs.length - lo)
    result .substr (.text (String.ofList ((cs.take to).drop lo)))
  match vs with
  | [s, start] => cut s start none
  | [s, start, length] => cut s start (some length)
  | _ => .error (.arity (.op .substr) (.between 2 3) vs.length)

/-- The `White_Space` code points, as jlvm.md section 2 lists them. -/
def whiteSpace (c : Char) : Bool :=
  let n := c.toNat
  (0x9 ≤ n && n ≤ 0xD) || n == 0x20 || n == 0x85 || n == 0xA0 || n == 0x1680 || (0x2000 ≤ n && n ≤ 0x200A) ||
    n == 0x2028 || n == 0x2029 || n == 0x202F || n == 0x205F || n == 0x3000

def trimmed (cs : List Char) : List Char :=
  ((cs.dropWhile whiteSpace).reverse.dropWhile whiteSpace).reverse

/-- Only `A` to `Z` have a lower case here, and only `a` to `z` an upper: no Unicode version is involved. -/
def lowerAscii (c : Char) : Char := if 'A' ≤ c ∧ c ≤ 'Z' then Char.ofNat (c.toNat + 32) else c
def upperAscii (c : Char) : Char := if 'a' ≤ c ∧ c ≤ 'z' then Char.ofNat (c.toNat - 32) else c

def mapText (op : Op) (f : List Char → List Char) (v : Value) : Except Err Value := do
  result op (.text (String.ofList (f (← textOf op v).toList)))

/-- `startsWith` and `endsWith`: null text, or a null affix of a text, is not there. -/
def affix (op : Op) (holds : List Char → List Char → Bool) (s part : Value) : Except Err Value :=
  match s, part with
  | .null, _ | .text _, .null => .ok (.bool false)
  | _, _ => do
    let a ← textOf op s
    let b ← textOf op part
    pure (.bool (holds b.toList a.toList))

/-- The pieces of a text between occurrences of `sep`, empty ones included. `skip` is what is left of the occurrence
being passed, and `piece` the piece so far, last first. -/
def cuts (sep : List Char) (skip : Nat) (piece : List Char) : List Char → List (List Char)
  | [] => [piece.reverse]
  | c :: cs =>
    if skip ≠ 0 then cuts sep (skip - 1) piece cs
    else if sep.isPrefixOf (c :: cs) then piece.reverse :: cuts sep (sep.length - 1) [] cs
    else cuts sep 0 (c :: piece) cs

def split (s sep : Value) : Except Err Value := do
  let cs := (← textOf .split s).toList
  let separator := (← textOf .split sep).toList
  if separator.isEmpty then throw (.domain (.op .split) .emptySeparator)
  result .split (.arr ((cuts separator 0 [] cs).map (fun p => .text (String.ofList p))))

/-- A `join` whose pieces are rendered and whose result fits: what is left is to pay for the separators and build it. -/
structure Joining where
  pieces : List String
  separator : String

/-- The separator bytes the result copies. -/
def Joining.separatorBytes (j : Joining) : Nat := j.separator.utf8ByteSize * (j.pieces.length - 1)

/-- `join`'s checks: the array's kind, the separator's, every piece's, then their rendering, then the result's weight. -/
def joining (vs : List Value) : Except Err Joining :=
  match vs with
  | [a, sep] => do
    let xs ← arrayOf .join a
    let separator ← textOf .join sep
    xs.forM (renderable .join)
    let j : Joining := ⟨← xs.mapM (piece .join), separator⟩
    if maxWeight < 1 + (j.pieces.map String.utf8ByteSize).sum + j.separatorBytes then
      throw (tooHeavy (.operation .join))
    pure j
  | _ => .error (.arity (.op .join) (.exactly 2) vs.length)

def Joining.text (j : Joining) : String := j.separator.intercalate j.pieces

/-- The numbers `join` renders, priced before any check: those of its first argument, when it has two and that is an
array. -/
def joinRendered : List Value → List Value
  | [.arr xs, _] => xs.filter (fun | .num _ => true | _ => false)
  | _ => []

/-! ### Bytes (jlvm.md section 5) -/

def rawBytes (op : Op) : Value → Except Err (List UInt8)
  | .bytes b => .ok b
  | v => wrongKind op [.bytes] v

/-- Bytes, or the lowercase `0x` text of them. -/
def hexOrBytes (op : Op) : Value → Except Err (List UInt8)
  | .bytes b => .ok b
  | .text s =>
    match Json.hexBytes s with
    | some b => .ok b
    | none => .error (.domain (.op op) .invalidHex)
  | v => wrongKind op [.bytes, .text] v

def hexDigits (b : UInt8) : List Char := [Nat.digitChar (b.toNat / 16), Nat.digitChar (b.toNat % 16)]

/-- `hex`: the text's weight, 3 and 2 a byte, is checked before it is written. -/
def hex (v : Value) : Except Err Value := do
  let b ← rawBytes .hex v
  if maxWeight < 3 + 2 * b.length then throw (tooHeavy (.operation .hex))
  result .hex (.text (String.ofList ('0' :: 'x' :: b.flatMap hexDigits)))

/-- The unsigned big-endian integer of some bytes, refused from their count when it is past the number bound. -/
def unsigned (op : Op) (b : List UInt8) : Except Err Value :=
  let significant := b.dropWhile (· == 0)
  if maxNumberBits < 8 * significant.length then .error (tooWide op)
  else numResult op ((significant.foldl (fun n x => n * 256 + x.toNat) 0 : Nat) : Int)

/-- The widest `int_to_bytes` pads to (`jlvm-max-int-bytes`). -/
def maxIntBytes : Nat := 1024

/-- `int_to_bytes`: the integer's kind and sign, then the width's kind and range, then the fit, then the bytes. -/
def intToBytes (vs : List Value) : Except Err Value :=
  let natural (v : Value) : Except Err Nat := do
    let i ← integral .intToBytes v
    if i < 0 then throw (.domain (.op .intToBytes) .negativeInteger)
    pure i.toNat
  match vs with
  | [i] => do result .intToBytes (.bytes (Cbor.magnitude (← natural i)))
  | [i, width] => do
    let n ← natural i
    let w ← integral .intToBytes width
    if w < 0 ∨ (maxIntBytes : Int) < w then throw (.domain (.op .intToBytes) (.integerWidth maxIntBytes))
    if w.toNat < (natBits n + 7) / 8 then throw (.domain (.op .intToBytes) (.integerDoesNotFit w.toNat))
    let b := Cbor.magnitude n
    result .intToBytes (.bytes (List.replicate (w.toNat - b.length) 0 ++ b))
  | _ => .error (.arity (.op .intToBytes) (.between 1 2) vs.length)

/-! ### Lookups (jlvm.md section 4.4) -/

/-- What `missing` or `missing_some` is asked: the keys to read as data paths, and how many must be present for none to be
reported, when it says. -/
structure Lookup where
  least : Option Int
  keys : List String

/-- The values a lookup reads as paths, unchecked: its charge is computed from them before any is. -/
def LookupOp.paths : LookupOp → List Value → List Value
  | .missing, [.arr ks] => ks
  | .missing, ks => ks
  | .missingSome, [_, .arr ks] => ks
  | .missingSome, _ => []

/-- A lookup's arguments, checked: the minimum before the keys, and the keys in order. A second argument of
`missing_some` that is not an array is `Arity`, as every implementation has it; jlvm.md does not say. -/
def LookupOp.requested (op : LookupOp) (vs : List Value) : Except Err Lookup :=
  match op, vs with
  | .missing, vs => do pure ⟨none, ← (LookupOp.missing.paths vs).mapM (textOf .missing · .key)⟩
  | .missingSome, [least, .arr ks] => do
    let n ← integral .missingSome least
    pure ⟨some n, ← ks.mapM (textOf .missingSome · .key)⟩
  | .missingSome, vs => .error (.arity (.op .missingSome) (.exactly 2) vs.length)

/-- What a lookup returns once the keys absent are known: those, or none when enough are present. -/
def Lookup.result (op : LookupOp) (l : Lookup) (gone : List String) : Except Err Value :=
  let enough := l.least.any (fun n => n ≤ (l.keys.length : Int) - gone.length)
  Jlvm.result op.op (.arr (if enough then [] else gone.map .text))

end Jlvm
