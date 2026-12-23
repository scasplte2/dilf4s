import Jlvm.Crypto.Blake2b
import Jlvm.Crypto.Keccak
import Jlvm.Crypto.Refusal
import Jlvm.Crypto.Sha256
import Jlvm.Crypto.Weighed

/-
The hash functions the JLVM has as operations (jlvm.md section 5.5), tagged hashing (canonical-encoding.md section 4)
and value commitments (merkle.md section 2).
-/

namespace Jlvm.Crypto

inductive Algorithm where
  | sha256
  | sha3_256
  | keccak256
  | blake2b256
  deriving DecidableEq, Repr

def Algorithm.hash : Algorithm → List UInt8 → Digest
  | .sha256 => Sha256.hash
  | .sha3_256 => Keccak.hash .sha3
  | .keccak256 => Keccak.hash .keccak
  | .blake2b256 => Blake2b.hash

theorem Algorithm.length_hash (a : Algorithm) (m : List UInt8) : (a.hash m).val.length = 32 := (a.hash m).property

/-! ### Domain tags (canonical-encoding.md section 4) -/

/-- The parts of a text between its slashes. -/
def segments : List Char → List (List Char)
  | [] => [[]]
  | c :: cs =>
    match segments cs with
    | [] => [[c]]
    | first :: rest => if c = '/' then [] :: first :: rest else (c :: first) :: rest

def isTagLetter (c : Char) : Bool := ('a' ≤ c && c ≤ 'z') || ('0' ≤ c && c ≤ '9')

/-- `v[0-9]+`. -/
def isTagVersion : List Char → Bool
  | 'v' :: ds => !ds.isEmpty && ds.all fun d => '0' ≤ d && d ≤ '9'
  | _ => false

/-- `[a-z0-9][a-z0-9._-]*`. -/
def isTagPart : List Char → Bool
  | c :: cs => isTagLetter c && cs.all fun c => isTagLetter c || c = '.' || c = '_' || c = '-'
  | [] => false

/-- `^[a-z0-9]+(/[a-z0-9][a-z0-9._-]*)*/v[0-9]+$`. -/
def isDomainTag (tag : List Char) : Bool :=
  match segments tag with
  | first :: second :: rest =>
    let parts := second :: rest
    !first.isEmpty && first.all isTagLetter && parts.dropLast.all isTagPart && isTagVersion (parts.getLast (by simp))
  | _ => false

structure DomainTag where
  text : String
  valid : isDomainTag text.toList = true

/-- `hash-error`'s `InvalidDomainTag`. -/
structure InvalidDomainTag where
  tag : Preview
  deriving DecidableEq, Repr

def DomainTag.parse (tag : String) : Except InvalidDomainTag DomainTag :=
  if valid : isDomainTag tag.toList = true then .ok ⟨tag, valid⟩ else .error ⟨.of tag⟩

def DomainTag.hash (a : Algorithm) (tag : DomainTag) : Digest := a.hash tag.text.toUTF8.toList

/-- `H(H(utf8(tag)) ‖ H(utf8(tag)) ‖ msg)`, from the tag's own digest. -/
def taggedFrom (a : Algorithm) (tagHash : Digest) (msg : List UInt8) : Digest :=
  a.hash (tagHash.val ++ (tagHash.val ++ msg))

def tagged (a : Algorithm) (tag : DomainTag) (msg : List UInt8) : Digest := taggedFrom a (tag.hash a) msg

/-- `commit(v)`: a tag byte, then a byte string's own bytes or any other value's canonical CBOR (merkle.md section 2).
The tag keeps bytes and a value whose encoding equals them apart. -/
def commit : Value → List UInt8
  | .bytes b => 0x00 :: b
  | v => 0x01 :: Cbor.encode v

/-- No byte string and other value commit alike. -/
theorem commit_bytes_ne (b : List UInt8) (v : Value) (h : ∀ c, v ≠ .bytes c) : commit (.bytes b) ≠ commit v := by
  cases v with
  | bytes c => exact absurd rfl (h c)
  | _ => simp [commit]

/-- The encoding ceiling, 2^31 - 9 (canonical-encoding.md section 2). -/
def maxEncodedBytes : Nat := 2 ^ 31 - 9

/-- An encoding or a commitment over the limit applied. -/
structure TooLarge where
  limit : Nat
  deriving DecidableEq, Repr

/-- What a value is written as, within a caller's limit; a negative limit is applied as 0, and one past the ceiling as
the ceiling (conformance.md section 4). A value is never heavier than its encoding is long, so its weight alone can
refuse it. -/
def within (maxBytes : Int) (write : Value → List UInt8) (v : Weighed) : Except TooLarge (List UInt8) :=
  let limit := min maxBytes.toNat maxEncodedBytes
  if v.weight > limit then .error ⟨limit⟩
  else
    let b := write v.value
    if b.length > limit then .error ⟨limit⟩ else .ok b

def encodeWithin (v : Weighed) (maxBytes : Int) : Except TooLarge (List UInt8) := within maxBytes Cbor.encode v

/-- The commitment within a limit, which its tag byte counts against (merkle.md section 2). -/
def commitWithin (v : Weighed) (maxBytes : Int) : Except TooLarge (List UInt8) := within maxBytes commit v

/-- `contentWithin` (canonical-encoding.md section 4): the tagged hash of an encoding within a limit. -/
def contentHashWithin (a : Algorithm) (tag : DomainTag) (v : Weighed) (maxBytes : Int) : Except TooLarge Digest :=
  tagged a tag <$> encodeWithin v maxBytes

end Jlvm.Crypto
