import Jlvm.Value

/-
Canonical CBOR (docs/specs/canonical-encoding.md section 2): the encoder, and the strict decoder with the normative
refusal order. The decoder recurses only into arrays and maps, and refuses a container opened at depth 256, so it is
defined by well-founded recursion on the depth still allowed: no fuel.
-/

namespace Jlvm.Cbor

open Value

/-- The bytes of `n`, big-endian, with no leading zero byte (empty for 0). -/
def magnitude (n : Nat) : List UInt8 :=
  if _h : n = 0 then [] else magnitude (n / 256) ++ [UInt8.ofNat (n % 256)]
termination_by n
decreasing_by omega

/-- A bignum: tag 2 (or 3) and the byte string of its magnitude. -/
def bignum (tag m : Nat) : List UInt8 := head 6 tag ++ head 2 (magnitude m).length ++ magnitude m

/-- An integer: major type 0 or 1 within 64 bits, a bignum outside. -/
def encodeInt : Int → List UInt8
  | .ofNat n => if n < 2 ^ 64 then head 0 n else bignum 2 n
  | .negSucc n => if n < 2 ^ 64 then head 1 n else bignum 3 n

def encodeNum (q : Rat) : List UInt8 :=
  if q.den = 1 then encodeInt q.num else head 6 30 ++ head 4 2 ++ encodeInt q.num ++ encodeInt q.den

mutual
/-- A value's canonical CBOR. A map's entries are written in list order, which `WF` requires to be canonical. -/
def encode : Value → List UInt8
  | .null => [0xf6]
  | .bool false => [0xf4]
  | .bool true => [0xf5]
  | .num q => encodeNum q
  | .text s => encodeText s
  | .bytes b => head 2 b.length ++ b
  | .arr xs => head 4 xs.length ++ encodeList xs
  | .map es => head 5 es.length ++ encodeEntries es
def encodeList : List Value → List UInt8
  | [] => []
  | x :: xs => encode x ++ encodeList xs
def encodeEntries : List (String × Value) → List UInt8
  | [] => []
  | (k, v) :: es => encodeText k ++ encode v ++ encodeEntries es
end

/-- The bytes a head takes, for its argument. -/
def headLength (arg : Nat) : Nat :=
  if arg < 24 then 1 else if arg < 2 ^ 8 then 2 else if arg < 2 ^ 16 then 3 else if arg < 2 ^ 32 then 5 else 9

def intLength (i : Int) : Nat :=
  let n := match i with
    | .ofNat n => n
    | .negSucc n => n
  if n < 2 ^ 64 then headLength n else 1 + headLength (magnitude n).length + (magnitude n).length

mutual
/-- The length of a value's canonical CBOR, computed without building it (`encodedLength_eq`). -/
def encodedLength : Value → Nat
  | .null | .bool _ => 1
  | .num q => if q.den = 1 then intLength q.num else 3 + intLength q.num + intLength q.den
  | .text s => headLength s.utf8ByteSize + s.utf8ByteSize
  | .bytes b => headLength b.length + b.length
  | .arr xs => headLength xs.length + encodedLengthList xs
  | .map es => headLength es.length + encodedLengthEntries es
def encodedLengthList : List Value → Nat
  | [] => 0
  | x :: xs => encodedLength x + encodedLengthList xs
def encodedLengthEntries : List (String × Value) → Nat
  | [] => 0
  | (k, v) :: es => headLength k.utf8ByteSize + k.utf8ByteSize + encodedLength v + encodedLengthEntries es
end

mutual
/-- `encodedLength`, added to a total: a loop over a list's elements, as `Value.addWeight` is. -/
def addLength (n : Nat) : Value → Nat
  | .arr xs => addLengthList (n + headLength xs.length) .null 1 xs
  | .map es => addLengthEntries (n + headLength es.length) es
  | .null => n + 1
  | .bool _ => n + 1
  | .num q => n + (if q.den = 1 then intLength q.num else 3 + intLength q.num + intLength q.den)
  | .text s => n + (headLength s.utf8ByteSize + s.utf8ByteSize)
  | .bytes b => n + (headLength b.length + b.length)
def addLengthList (n : Nat) (last : Value) (measured : Nat) : List Value → Nat
  | [] => n
  | x :: xs =>
    match sameValue x last with
    | isTrue _ => addLengthList (n + measured) last measured xs
    | isFalse _ => addLengthList (n + addLength 0 x) x (addLength 0 x) xs
def addLengthEntries (n : Nat) : List (String × Value) → Nat
  | [] => n
  | (k, v) :: es => addLengthEntries (addLength (n + (headLength k.utf8ByteSize + k.utf8ByteSize)) v) es
end

mutual
theorem addLength_eq : ∀ (v : Value) (n : Nat), addLength n v = n + encodedLength v
  | .arr xs, n => by simp only [addLength, encodedLength, addLengthList_eq xs _ .null 1 rfl]; omega
  | .map es, n => by simp only [addLength, encodedLength, addLengthEntries_eq es]; omega
  | .null, n => by simp only [addLength, encodedLength]
  | .bool _, n => by simp only [addLength, encodedLength]
  | .num _, n => by simp only [addLength, encodedLength]
  | .text _, n => by simp only [addLength, encodedLength]
  | .bytes _, n => by simp only [addLength, encodedLength]
theorem addLengthList_eq : ∀ (xs : List Value) (n : Nat) (last : Value) (measured : Nat), measured = encodedLength last →
    addLengthList n last measured xs = n + encodedLengthList xs
  | [], n, _, _, _ => by simp only [addLengthList, encodedLengthList, Nat.add_zero]
  | x :: xs, n, last, measured, h => by
    unfold addLengthList
    split
    · rename_i same _
      rw [addLengthList_eq xs _ last measured h, h, same]; simp only [encodedLengthList]; omega
    · rw [addLengthList_eq xs _ x (addLength 0 x) (by rw [addLength_eq x, Nat.zero_add]), addLength_eq x]
      simp only [encodedLengthList]; omega
theorem addLengthEntries_eq : ∀ (es : List (String × Value)) (n : Nat),
    addLengthEntries n es = n + encodedLengthEntries es
  | [], n => by simp only [addLengthEntries, encodedLengthEntries, Nat.add_zero]
  | (k, v) :: es, n => by
    simp only [addLengthEntries, encodedLengthEntries, addLength_eq v, addLengthEntries_eq es]; omega
end

def encodedLengthLoop (v : Value) : Nat := addLength 0 v

@[csimp] theorem encodedLength_eq_loop : @encodedLength = @encodedLengthLoop := by
  funext v; rw [encodedLengthLoop, addLength_eq, Nat.zero_add]

/-- The longest canonical encoding anything writes: 2^31 - 9 bytes, the encoding ceiling (conformance.md section 4). -/
def maxEncodedBytes : Nat := 2 ^ 31 - 9

/-- The decoder's refusals, `CanonicalError`'s kinds (conformance.md section 1). -/
inductive Error where
  | unexpectedEnd | nonCanonical | unsupported | invalidUtf8 | depthExceeded | integerTooWide | rationalTooWide
  | trailingBytes
  deriving DecidableEq, Repr

def Error.name : Error → String
  | .unexpectedEnd => "UnexpectedEnd"
  | .nonCanonical => "NonCanonical"
  | .unsupported => "Unsupported"
  | .invalidUtf8 => "InvalidUtf8"
  | .depthExceeded => "DepthExceeded"
  | .integerTooWide => "IntegerTooWide"
  | .rationalTooWide => "RationalTooWide"
  | .trailingBytes => "TrailingBytes"

/-- The default and only decoding depth bound: 256 containers. -/
def maxDepth : Nat := 256

/-- The decoder's steps, in the monad `m` of its caller: each non-integer rational's units are paid there (`pay`), before
its gcd (jlvm.md section 7, "Rationals"). An evaluation pays gas; `decode` pays nothing. -/
abbrev Decoder (m : Type → Type) := ExceptT Error m

/-- A non-integer rational's units, from its parts' limbs, 8 being the fixed cost of a gcd. -/
def rationalUnits (n d : Nat) : Nat := (8 + n + d) * (8 + n + d)

/-- Big-endian bytes as a natural number. -/
def beValue (bs : List UInt8) : Nat := bs.foldl (fun n b => n * 256 + b.toNat) 0

/-- `n` bytes, or `UnexpectedEnd`. -/
def span (n : Nat) (bs : List UInt8) : Except Error (List UInt8 × List UInt8) :=
  if n ≤ bs.length then .ok (bs.take n, bs.drop n) else .error .unexpectedEnd

/-- An item's head: its major type, its argument (in shortest form) and the bytes after it. Major type 7 with
additional information 24 and up (a float, or a simple value with a one-byte argument) is unsupported, as are the
reserved values and indefinite lengths. -/
def readHead (bs : List UInt8) : Except Error (Nat × Nat × List UInt8) :=
  match bs with
  | [] => .error .unexpectedEnd
  | b :: rest =>
    let major := b.toNat / 32
    let info := b.toNat % 32
    let sized (len minimum : Nat) : Except Error (Nat × Nat × List UInt8) := do
      let (arg, after) ← span len rest
      let n := beValue arg
      if n ≥ minimum then pure (major, n, after) else throw .nonCanonical
    if info < 24 then .ok (major, info, rest)
    else if major = 7 then .error .unsupported
    else if info = 24 then sized 1 24
    else if info = 25 then sized 2 0x100
    else if info = 26 then sized 4 0x10000
    else if info = 27 then sized 8 (2 ^ 32)
    else .error .unsupported

/-- A bignum's magnitude, in order: a byte string (`NonCanonical`), present in full (`UnexpectedEnd`), non-empty with
no leading zero and longer than 8 bytes (`NonCanonical`), at most `limit` bits wide (`tooWide`), all before it is
built. Either tag's width is its magnitude's. With it, the whole limbs of 8 bytes that hold its bytes. -/
def readBignum (tooWide : Error) (bs : List UInt8) : Except Error (Nat × Nat × List UInt8) := do
  let (major, len, body) ← readHead bs
  if major ≠ 2 then throw .nonCanonical
  let (b, after) ← span len body
  match b with
  | [] => throw .nonCanonical
  | first :: _ =>
    if first = 0 then throw .nonCanonical
    if b.length ≤ 8 then throw .nonCanonical
    if 8 * (b.length - 1) + natBits first.toNat > maxIntegerBits then throw tooWide
    pure (beValue b, (b.length + 7) / 8, after)

/-- A rational's part: a canonical integer (`NonCanonical`), at most `MaxRationalBits` wide (`RationalTooWide`). With
it, its limbs: a bignum's, and 0 for a part held in its head. -/
def readPart (bs : List UInt8) : Except Error (Int × Nat × List UInt8) := do
  let (major, n, after) ← readHead bs
  if major = 0 then pure (n, 0, after)
  else if major = 1 then pure (-1 - (n : Int), 0, after)
  else if major = 6 ∧ (n = 2 ∨ n = 3) then
    let (m, limbs, after') ← readBignum .rationalTooWide after
    pure (if n = 2 then (m : Int) else -1 - (m : Int), limbs, after')
  else throw .nonCanonical

/-- A tagged item: a bignum (tags 2 and 3) or a rational (tag 30), in the orders of canonical-encoding.md section 2.
A rational pays for its units once its shape is checked, before its lowest terms are. -/
def readTagged {m : Type → Type} [Monad m] (pay : Nat → m Unit) (tag : Nat) (bs : List UInt8) : Decoder m (Value × List UInt8) :=
  if tag = 2 ∨ tag = 3 then do
    let (m, _, after) ← readBignum .integerTooWide bs
    pure (.num (if tag = 2 then (m : Int) else -1 - (m : Int)), after)
  else if tag = 30 then do
    let (major, n, afterPair) ← readHead bs
    if ¬ (major = 4 ∧ n = 2) then throw .nonCanonical
    let (nu, nuLimbs, afterNum) ← readPart afterPair
    let (den, denLimbs, afterDen) ← readPart afterNum
    if den < 2 then throw .nonCanonical
    pay (rationalUnits nuLimbs denLimbs)
    if h : nu.natAbs.Coprime den.toNat ∧ den.toNat ≠ 0 then
      pure (.num ⟨nu, den.toNat, h.2, h.1⟩, afterDen)
    else throw .nonCanonical
  else throw .unsupported

/-- Text: present in full (`UnexpectedEnd`), then well-formed UTF-8 (`InvalidUtf8`). -/
def readText (len : Nat) (bs : List UInt8) : Except Error (String × List UInt8) := do
  let (b, after) ← span len bs
  match String.fromUTF8? ⟨b.toArray⟩ with
  | some s => pure (s, after)
  | none => throw .invalidUtf8

section
variable {m : Type → Type} [Monad m] (pay : Nat → m Unit)

mutual
/-- One item at `depth` containers deep. -/
def item (depth : Nat) (bs : List UInt8) : Decoder m (Value × List UInt8) := do
  let (major, arg, rest) ← readHead bs
  if major = 0 then pure (.num (arg : Int), rest)
  else if major = 1 then pure (.num (-1 - (arg : Int)), rest)
  else if major = 2 then do
    let (b, after) ← span arg rest
    pure (.bytes b, after)
  else if major = 3 then do
    let (s, after) ← readText arg rest
    pure (.text s, after)
  else if major = 4 then
    if arg > rest.length then throw .unexpectedEnd
    else if h : depth ≥ maxDepth then throw .depthExceeded
    else items (depth + 1) arg rest []
  else if major = 5 then
    if 2 * arg > rest.length then throw .unexpectedEnd
    else if h : depth ≥ maxDepth then throw .depthExceeded
    else entries (depth + 1) arg rest none []
  else if major = 6 then readTagged pay arg rest
  else if arg = 20 then pure (.bool false, rest)
  else if arg = 21 then pure (.bool true, rest)
  else if arg = 22 then pure (.null, rest)
  else throw .unsupported
termination_by (maxDepth + 1 - depth, 0, 0)
/-- The `n` elements still to read of an array whose elements are at `depth`. -/
def items (depth n : Nat) (bs : List UInt8) (acc : List Value) : Decoder m (Value × List UInt8) :=
  match n with
  | 0 => pure (.arr acc.reverse, bs)
  | n + 1 => do
    let (v, after) ← item depth bs
    items depth n after (v :: acc)
termination_by (maxDepth + 1 - depth, 1, n)
/-- The `n` entries still to read of a map whose entries are at `depth`: each key once read whole is text
(`Unsupported`) after the previous key in encoded order (`NonCanonical`), then each value is not null
(`NonCanonical`). -/
def entries (depth n : Nat) (bs : List UInt8) (last : Option String) (acc : List (String × Value)) :
    Decoder m (Value × List UInt8) :=
  match n with
  | 0 => pure (.map acc.reverse, bs)
  | n + 1 => do
    let (k, afterKey) ← item depth bs
    match k with
    | .text key =>
      if last.any (fun l => !lexLt (keyBytes l) (keyBytes key)) then throw .nonCanonical
      let (v, afterValue) ← item depth afterKey
      if v = .null then throw .nonCanonical
      entries depth n afterValue (some key) ((key, v) :: acc)
    | _ => throw .unsupported
termination_by (maxDepth + 1 - depth, 1, n)
end

/-- The whole input as one value: anything left after it is `TrailingBytes`. Its rationals are paid for as they are
reached. -/
def decodePaying (bs : List UInt8) : Decoder m Value := do
  let (v, rest) ← item pay 0 bs
  if rest.isEmpty then pure v else throw .trailingBytes
end

/-- The whole input as one value, with nothing paid. -/
def decode (bs : List UInt8) : Except Error Value :=
  Id.run (decodePaying (fun _ => pure ()) bs).run

/-! ### The encoded length -/

theorem length_beBytes : ∀ k n : Nat, (beBytes k n).length = k
  | 0, _ => rfl
  | k + 1, n => by simp only [beBytes, List.length_append, length_beBytes k, List.length_singleton]

theorem length_head (major arg : Nat) : (head major arg).length = headLength arg := by
  unfold head headLength
  repeat' split
  all_goals simp only [List.length_cons, List.length_nil, length_beBytes]

theorem length_encodeInt (i : Int) : (encodeInt i).length = intLength i := by
  cases i <;> simp only [encodeInt, intLength] <;> split <;>
    simp only [bignum, List.length_append, length_head] <;> rfl

theorem length_byteList_loop (bs : ByteArray) (i : Nat) (r : List UInt8) (h : i ≤ bs.size) :
    (ByteArray.toList.loop bs i r).length = r.length + (bs.size - i) := by
  unfold ByteArray.toList.loop
  split
  · rw [length_byteList_loop bs (i + 1) _ (by omega), List.length_cons]; omega
  · rw [List.length_reverse]; omega
termination_by bs.size - i

theorem length_encodeText (s : String) : (encodeText s).length = headLength s.utf8ByteSize + s.utf8ByteSize := by
  simp only [encodeText, List.length_append, length_head, ByteArray.toList,
    length_byteList_loop _ 0 [] (Nat.zero_le _), List.length_nil, Nat.zero_add, Nat.sub_zero]
  rfl

mutual
/-- `encodedLength` is the length of what `encode` writes. -/
theorem encodedLength_eq : ∀ v : Value, encodedLength v = (encode v).length
  | .null => rfl
  | .bool false => rfl
  | .bool true => rfl
  | .num q => by
    by_cases h : q.den = 1 <;>
      simp only [encodedLength, encode, encodeNum, h, ite_true, ite_false, List.length_append, length_head,
        length_encodeInt]
    rfl
  | .text s => by simp only [encodedLength, encode, length_encodeText]
  | .bytes b => by simp only [encodedLength, encode, List.length_append, length_head]
  | .arr xs => by simp only [encodedLength, encode, List.length_append, length_head, encodedLengthList_eq xs]
  | .map es => by simp only [encodedLength, encode, List.length_append, length_head, encodedLengthEntries_eq es]
theorem encodedLengthList_eq : ∀ xs : List Value, encodedLengthList xs = (encodeList xs).length
  | [] => rfl
  | x :: xs => by
    simp only [encodedLengthList, encodeList, List.length_append, encodedLength_eq x, encodedLengthList_eq xs]
theorem encodedLengthEntries_eq : ∀ es : List (String × Value), encodedLengthEntries es = (encodeEntries es).length
  | [] => rfl
  | (k, v) :: es => by
    simp only [encodedLengthEntries, encodeEntries, List.length_append, length_encodeText, encodedLength_eq v,
      encodedLengthEntries_eq es]
end

theorem lt_pow_length_magnitude (n : Nat) : n < 2 ^ (8 * (magnitude n).length) := by
  induction n using Nat.strongRecOn with
  | ind n ih =>
    unfold magnitude
    split
    · simp_all
    · have h := ih (n / 256) (by omega)
      simp only [List.length_append, List.length_singleton, Nat.mul_add, Nat.pow_add]
      omega

theorem natBits_le {n k : Nat} (h : n < 2 ^ k) : natBits n ≤ k := by
  unfold natBits
  split
  · omega
  · rename_i h0; have := (Nat.log2_lt h0).2 h; omega

theorem one_le_headLength (n : Nat) : 1 ≤ headLength n := by
  unfold headLength; repeat' split
  all_goals omega

/-- A natural's limbs beyond its first are no more than the bytes past the first that write it. -/
theorem natBits_le_length (n : Nat) :
    1 + natBits n / 64 ≤ if n < 2 ^ 64 then headLength n else 1 + headLength (magnitude n).length + (magnitude n).length := by
  split
  · rename_i h
    have hb := natBits_le h
    by_cases h63 : n < 2 ^ 63
    · have := natBits_le h63; have := one_le_headLength n; omega
    · have : headLength n = 9 := by unfold headLength; repeat' split
                                    all_goals omega
      omega
  · have := natBits_le (lt_pow_length_magnitude n)
    have := one_le_headLength (magnitude n).length
    omega

theorem bitLength_le_length (i : Int) : 1 + bitLength i / 64 ≤ intLength i := by
  cases i <;> exact natBits_le_length _

mutual
theorem rawWeight_le_encodedLength : ∀ v : Value, v.rawWeight ≤ encodedLength v
  | .null => Nat.le_refl _
  | .bool _ => Nat.le_refl _
  | .num q => by
    have hn := bitLength_le_length q.num
    have hd : 1 + natBits q.den / 64 ≤ intLength q.den := bitLength_le_length (q.den : Int)
    by_cases h : q.den = 1 <;> simp only [rawWeight, encodedLength, h, ite_true, ite_false] at * <;> omega
  | .text s => by have := one_le_headLength s.utf8ByteSize; simp only [rawWeight, encodedLength]; omega
  | .bytes b => by have := one_le_headLength b.length; simp only [rawWeight, encodedLength]; omega
  | .arr xs => by
    have := one_le_headLength xs.length; have := rawWeightList_le_encodedLengthList xs
    simp only [rawWeight, encodedLength]; omega
  | .map es => by
    have := one_le_headLength es.length; have := rawWeightEntries_le_encodedLengthEntries es
    simp only [rawWeight, encodedLength]; omega
theorem rawWeightList_le_encodedLengthList : ∀ xs : List Value,
    rawWeight.rawWeightList xs ≤ encodedLengthList xs
  | [] => Nat.le_refl _
  | x :: xs => by
    have := rawWeight_le_encodedLength x; have := rawWeightList_le_encodedLengthList xs
    simp only [rawWeight.rawWeightList, encodedLengthList]; omega
theorem rawWeightEntries_le_encodedLengthEntries : ∀ es : List (String × Value),
    rawWeight.rawWeightEntries es ≤ encodedLengthEntries es
  | [] => Nat.le_refl _
  | (k, v) :: es => by
    have := rawWeight_le_encodedLength v; have := rawWeightEntries_le_encodedLengthEntries es
    have := one_le_headLength k.utf8ByteSize
    simp only [rawWeight.rawWeightEntries, encodedLengthEntries]; omega
end

end Jlvm.Cbor
