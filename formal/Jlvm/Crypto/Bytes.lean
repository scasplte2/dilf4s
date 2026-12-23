import Jlvm.Cbor

/-
Digests, and words as bytes.
-/

namespace Jlvm.Crypto

/-- A 32-byte digest. -/
abbrev Digest := { b : List UInt8 // b.length = 32 }

/-- A 32-bit word, big-endian. -/
def be32 (w : UInt32) : List UInt8 := [(w >>> 24).toUInt8, (w >>> 16).toUInt8, (w >>> 8).toUInt8, w.toUInt8]

/-- A 64-bit word, big-endian. -/
def be64 (w : UInt64) : List UInt8 := be32 (w >>> 32).toUInt32 ++ be32 w.toUInt32

/-- A 64-bit word, little-endian. -/
def le64 (w : UInt64) : List UInt8 :=
  [w.toUInt8, (w >>> 8).toUInt8, (w >>> 16).toUInt8, (w >>> 24).toUInt8, (w >>> 32).toUInt8, (w >>> 40).toUInt8,
   (w >>> 48).toUInt8, (w >>> 56).toUInt8]

/-- The big-endian 32-bit word at `i`. -/
def readBe32 (m : ByteArray) (i : Nat) : UInt32 :=
  m[i]!.toUInt32 <<< 24 ||| m[i + 1]!.toUInt32 <<< 16 ||| m[i + 2]!.toUInt32 <<< 8 ||| m[i + 3]!.toUInt32

/-- The little-endian 64-bit word at `i`. -/
def readLe64 (m : ByteArray) (i : Nat) : UInt64 :=
  (List.range 8).foldr (fun j w => w <<< 8 ||| m[i + j]!.toUInt64) 0

theorem length_beBytes (k n : Nat) : (Value.beBytes k n).length = k := by
  induction k generalizing n with
  | zero => rfl
  | succ k ih => simp [Value.beBytes, ih]

end Jlvm.Crypto
