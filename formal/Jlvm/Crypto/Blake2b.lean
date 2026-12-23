import Jlvm.Crypto.Bytes

/-
BLAKE2b with a 32-byte output and no key (RFC 7693).
-/

namespace Jlvm.Crypto.Blake2b

/-- The initialization vector (section 2.6). -/
def iv : Vector UInt64 8 := #v[
  0x6a09e667f3bcc908, 0xbb67ae8584caa73b, 0x3c6ef372fe94f82b, 0xa54ff53a5f1d36f1,
  0x510e527fade682d1, 0x9b05688c2b3e6c1f, 0x1f83d9abfb41bd6b, 0x5be0cd19137e2179]

/-- The message schedule of the 12 rounds: `SIGMA` (section 2.7), whose first two rows are the last two rounds'. -/
def sigma : List (Vector (Fin 16) 16) := [
  #v[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15],
  #v[14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3],
  #v[11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4],
  #v[7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8],
  #v[9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13],
  #v[2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9],
  #v[12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11],
  #v[13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10],
  #v[6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5],
  #v[10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0],
  #v[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15],
  #v[14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3]]

def rotr (x n : UInt64) : UInt64 := x >>> n ||| x <<< (64 - n)

/-- The mixing function `G` (section 3.1). -/
def mix (v : Vector UInt64 16) (a b c d : Fin 16) (x y : UInt64) : Vector UInt64 16 :=
  let a1 := v[a] + v[b] + x
  let d1 := rotr (v[d] ^^^ a1) 32
  let c1 := v[c] + d1
  let b1 := rotr (v[b] ^^^ c1) 24
  let a2 := a1 + b1 + y
  let d2 := rotr (d1 ^^^ a2) 16
  let c2 := c1 + d2
  let b2 := rotr (b1 ^^^ c2) 63
  (((v.set a a2).set b b2).set c c2).set d d2

def round (m : Vector UInt64 16) (v : Vector UInt64 16) (s : Vector (Fin 16) 16) : Vector UInt64 16 :=
  let v := mix v 0 4 8 12 m[s[0]] m[s[1]]
  let v := mix v 1 5 9 13 m[s[2]] m[s[3]]
  let v := mix v 2 6 10 14 m[s[4]] m[s[5]]
  let v := mix v 3 7 11 15 m[s[6]] m[s[7]]
  let v := mix v 0 5 10 15 m[s[8]] m[s[9]]
  let v := mix v 1 6 11 12 m[s[10]] m[s[11]]
  let v := mix v 2 7 8 13 m[s[12]] m[s[13]]
  mix v 3 4 9 14 m[s[14]] m[s[15]]

/-- The compression function `F` (section 3.2): `counter` is the message bytes up to and including this block's. -/
def compress (h : Vector UInt64 8) (m : Vector UInt64 16) (counter : Nat) (last : Bool) : Vector UInt64 8 :=
  let v := h ++ iv
  let v := v.set 12 (v[12] ^^^ UInt64.ofNat counter)
  let v := v.set 13 (v[13] ^^^ UInt64.ofNat (counter / 2 ^ 64))
  let v := if last then v.set 14 (~~~v[14]) else v
  let v := sigma.foldl (round m) v
  .ofFn fun i => h[i] ^^^ v[i.val] ^^^ v[i.val + 8]

/-- The blocks: the message padded with zeros to whole blocks, one block when it is empty (section 3.3). -/
def hash (m : List UInt8) : Digest :=
  let len := m.length
  let blocks := max 1 ((len + 127) / 128)
  let b : ByteArray := ⟨(m ++ List.replicate (128 * blocks - len) 0).toArray⟩
  -- the parameter block: a digest of 32 bytes, no key, fanout and depth 1 (section 2.5)
  let start := iv.set 0 (iv[0] ^^^ 0x01010020)
  let h := Nat.fold blocks (init := start) fun i _ h =>
    compress h (.ofFn fun j => readLe64 b (128 * i + 8 * j.val)) (min len (128 * (i + 1))) (i + 1 == blocks)
  ⟨le64 h[0] ++ le64 h[1] ++ le64 h[2] ++ le64 h[3], rfl⟩

end Jlvm.Crypto.Blake2b
