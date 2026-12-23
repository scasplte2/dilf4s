import Jlvm.Value

/-
What a refusal holds, whichever part refuses (shared/schemas/codec-errors.cddl, hash-errors.cddl): a value's kind, a
previewed text, an integer's size, and `canonical-error`, which the JSON parser, the CBOR decoder and the canonical
model share.
-/

namespace Jlvm

/-- `value-kind`: a canonical value's kind. -/
inductive ValueKind where
  | null | bool | int | rational | text | bytes | array | map
  deriving DecidableEq, Repr

def ValueKind.of : Value → ValueKind
  | .null => .null
  | .bool _ => .bool
  | .num q => if q.den = 1 then .int else .rational
  | .text _ => .text
  | .bytes _ => .bytes
  | .arr _ => .array
  | .map _ => .map

/-- A text as a refusal holds it: its first 32 code points and its UTF-8 length (conformance.md section 8). -/
structure Preview where
  head : String
  length : Nat
  deriving DecidableEq, Repr

def Preview.of (s : String) : Preview := ⟨String.ofList (s.toList.take 32), s.utf8ByteSize⟩

/-- An integer as a refusal names it: by its sign and its magnitude's bit length (conformance.md section 8). -/
structure Magnitude where
  negative : Bool
  bits : Nat
  deriving DecidableEq, Repr

def Magnitude.of (n : Int) : Magnitude := ⟨n < 0, natBits n.natAbs⟩

/-- `json-syntax-reason`. -/
inductive JsonSyntax where
  | expectedValue | expectedMemberName | expectedColon | expectedCommaOrBracket | expectedCommaOrBrace
  | trailingContent | unterminatedString | controlCharacter | invalidEscape
  deriving DecidableEq, Repr

/-- `number-bound`: the bound a well-formed JSON number passes. -/
inductive NumberBound where
  | digits (digits limit : Nat)
  | scale (scale : Int) (limit : Nat)
  | exponents (exponents limit : Nat)
  deriving DecidableEq, Repr

/-- `non-canonical-reason`. -/
inductive NonCanonicalReason where
  | nonShortestArgument | keyOrder | nullMapValue | bignumLeadingZero | bignumInRange | bignumNotBytes
  | rationalNotPair | rationalNotInteger | rationalDenominator | rationalNotReduced
  deriving DecidableEq, Repr

/-- `unsupported-item`. -/
inductive UnsupportedItem where
  | floatOrSimple (info : Nat)
  | simpleValue (value : Nat)
  | indefiniteLength
  | reservedInfo (info : Nat)
  | tag (tag : Nat)
  | nonTextKey
  deriving DecidableEq, Repr

/-- `not-json`'s numbers with no JSON form. `bytes` has none here: the JLVM's surface writes them as text. -/
inductive NotJson where
  | nonTerminating | overLong
  deriving DecidableEq, Repr

/-- `canonical-error`, but for `TypeMismatch`, a host value's. An offset counts from the start: UTF-16 units of a JSON
text, bytes of an encoding. A reader still inside its input counts from the end instead, which needs no counter, and
turns every offset round at the top (`fromStart`). -/
inductive CanonicalError where
  | unpairedSurrogate
  | duplicateKey (key : Preview)
  | rationalTooWide (limit : Nat)
  | integerTooWide (limit : Nat)
  | jsonSyntax (offset : Nat) (reason : JsonSyntax)
  | invalidNumber (length offset : Nat) (bound : Option NumberBound)
  | notJsonRepresentable (what : NotJson)
  | unexpectedEnd (offset : Nat)
  | trailingBytes (offset : Nat)
  | depthExceeded (limit : Nat)
  | nonCanonical (offset : Nat) (reason : NonCanonicalReason)
  | unsupported (offset : Nat) (item : UnsupportedItem)
  | invalidUtf8 (offset : Nat)
  deriving DecidableEq, Repr

/-- The refusal with its offset from the start of an input of `total` units, given it from the end. -/
def CanonicalError.fromStart (total : Nat) : CanonicalError → CanonicalError
  | .jsonSyntax left reason => .jsonSyntax (total - left) reason
  | .invalidNumber length left bound => .invalidNumber length (total - left) bound
  | .unexpectedEnd left => .unexpectedEnd (total - left)
  | .trailingBytes left => .trailingBytes (total - left)
  | .nonCanonical left reason => .nonCanonical (total - left) reason
  | .unsupported left item => .unsupported (total - left) item
  | .invalidUtf8 left => .invalidUtf8 (total - left)
  | .unpairedSurrogate => .unpairedSurrogate
  | .duplicateKey key => .duplicateKey key
  | .rationalTooWide limit => .rationalTooWide limit
  | .integerTooWide limit => .integerTooWide limit
  | .notJsonRepresentable what => .notJsonRepresentable what
  | .depthExceeded limit => .depthExceeded limit

end Jlvm
