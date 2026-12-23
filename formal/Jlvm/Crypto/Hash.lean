import Jlvm.Crypto.Blake2b
import Jlvm.Crypto.Keccak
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

/-- `H(H(utf8(tag)) ‖ H(utf8(tag)) ‖ msg)`, from the tag's own digest. -/
def taggedFrom (a : Algorithm) (tagHash : Digest) (msg : List UInt8) : Digest :=
  a.hash (tagHash.val ++ (tagHash.val ++ msg))

def tagged (a : Algorithm) (tag : String) (msg : List UInt8) : Digest :=
  taggedFrom a (a.hash tag.toUTF8.toList) msg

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

/-- A commitment over the limit applied. -/
structure CommitmentTooLarge where
  limit : Nat
  deriving DecidableEq, Repr

/-- The commitment within a caller's limit, a limit past the ceiling applied as the ceiling (merkle.md section 2). A
value is never heavier than its encoding is long, so its weight alone can refuse it. -/
def commitWithin (v : Weighed) (maxBytes : Nat) : Except CommitmentTooLarge (List UInt8) :=
  let limit := min maxBytes maxEncodedBytes
  if v.weight > limit then .error ⟨limit⟩
  else
    let b := commit v.value
    if b.length > limit then .error ⟨limit⟩ else .ok b

end Jlvm.Crypto
