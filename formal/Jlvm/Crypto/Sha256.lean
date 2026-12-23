import Jlvm.Crypto.Bytes

/-
SHA-256 (FIPS 180-4 sections 4.1.2, 4.2.2, 5.1.1, 5.3.3 and 6.2).
-/

namespace Jlvm.Crypto.Sha256

/-- `K` (section 4.2.2). -/
def constants : Array UInt32 := #[
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2]

/-- The working variables, and the hash value between blocks. -/
structure State where
  (a b c d e f g h : UInt32)

/-- `H(0)` (section 5.3.3). -/
def initial : State :=
  ⟨0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19⟩

def rotr (x n : UInt32) : UInt32 := x >>> n ||| x <<< (32 - n)

/-- The message schedule of the block at `off`. -/
def schedule (m : ByteArray) (off : Nat) : Array UInt32 :=
  let block := (List.range 16).foldl (fun w t => w.push (readBe32 m (off + 4 * t))) (Array.mkEmpty 64)
  (List.range 48).foldl (init := block) fun w t =>
    let x := w[t + 1]!
    let y := w[t + 14]!
    let s0 := rotr x 7 ^^^ rotr x 18 ^^^ x >>> 3
    let s1 := rotr y 17 ^^^ rotr y 19 ^^^ y >>> 10
    w.push (s1 + w[t + 9]! + s0 + w[t]!)

/-- One of the 64 rounds. -/
def round (s : State) (k w : UInt32) : State :=
  let s1 := rotr s.e 6 ^^^ rotr s.e 11 ^^^ rotr s.e 25
  let ch := (s.e &&& s.f) ^^^ (~~~s.e &&& s.g)
  let t1 := s.h + s1 + ch + k + w
  let s0 := rotr s.a 2 ^^^ rotr s.a 13 ^^^ rotr s.a 22
  let maj := (s.a &&& s.b) ^^^ (s.a &&& s.c) ^^^ (s.b &&& s.c)
  ⟨t1 + (s0 + maj), s.a, s.b, s.c, s.d + t1, s.e, s.f, s.g⟩

/-- The hash value after the block at `off` (section 6.2.2). -/
def compress (m : ByteArray) (s : State) (off : Nat) : State :=
  let w := schedule m off
  let r := (List.range 64).foldl (fun r t => round r constants[t]! w[t]!) s
  ⟨s.a + r.a, s.b + r.b, s.c + r.c, s.d + r.d, s.e + r.e, s.f + r.f, s.g + r.g, s.h + r.h⟩

/-- The message, a one bit, the zeros that fill the last block and its length in bits (section 5.1.1). -/
def pad (m : List UInt8) : ByteArray :=
  let zeros := (119 - m.length % 64) % 64
  ⟨(m ++ 0x80 :: (List.replicate zeros 0 ++ be64 (UInt64.ofNat (8 * m.length)))).toArray⟩

def State.digest (s : State) : Digest :=
  ⟨be32 s.a ++ be32 s.b ++ be32 s.c ++ be32 s.d ++ be32 s.e ++ be32 s.f ++ be32 s.g ++ be32 s.h, rfl⟩

def hash (m : List UInt8) : Digest :=
  let p := pad m
  (Nat.fold (p.size / 64) (fun i _ s => compress p s (64 * i)) initial).digest

end Jlvm.Crypto.Sha256
