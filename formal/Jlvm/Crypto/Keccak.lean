import Jlvm.Crypto.Bytes

/-
SHA3-256 (FIPS 202) and Keccak-256, which is the same sponge with the padding Keccak had before FIPS 202 added its
domain bits (jlvm.md section 5.5: Ethereum's).
-/

namespace Jlvm.Crypto.Keccak

/-- The 25 lanes: lane `(x, y)` is at `x + 5 * y`. -/
abbrev State := Vector UInt64 25

def lane (s : State) (x y : Nat) : UInt64 := s[x % 5 + 5 * (y % 5)]'(by omega)

def rotl (x : UInt64) (n : Nat) : UInt64 :=
  if n = 0 then x else x <<< UInt64.ofNat n ||| x >>> UInt64.ofNat (64 - n)

/-- The offsets of `ρ` modulo 64, at `x + 5 * y` (section 3.2.2, table 2). -/
def offsets : Vector Nat 25 := #v[
  0, 1, 62, 28, 27,
  36, 44, 6, 55, 20,
  3, 10, 43, 25, 39,
  41, 45, 15, 21, 8,
  18, 2, 61, 56, 14]

/-- The round constants of `ι` (section 3.2.5). -/
def roundConstants : List UInt64 := [
  0x0000000000000001, 0x0000000000008082, 0x800000000000808a, 0x8000000080008000, 0x000000000000808b,
  0x0000000080000001, 0x8000000080008081, 0x8000000000008009, 0x000000000000008a, 0x0000000000000088,
  0x0000000080008009, 0x000000008000000a, 0x000000008000808b, 0x800000000000008b, 0x8000000000008089,
  0x8000000000008003, 0x8000000000008002, 0x8000000000000080, 0x000000000000800a, 0x800000008000000a,
  0x8000000080008081, 0x8000000000008080, 0x0000000080000001, 0x8000000080008008]

/-- One round: `θ`, then `ρ` and `π` together, then `χ` and `ι` (section 3.2). -/
def round (s : State) (rc : UInt64) : State :=
  let c : Vector UInt64 5 := .ofFn fun x => lane s x 0 ^^^ lane s x 1 ^^^ lane s x 2 ^^^ lane s x 3 ^^^ lane s x 4
  let d : Vector UInt64 5 := .ofFn fun x =>
    c[(x.val + 4) % 5]'(by omega) ^^^ rotl (c[(x.val + 1) % 5]'(by omega)) 1
  let b : State := .ofFn fun i =>
    let y := i.val % 5
    let x := (y + 3 * (i.val / 5)) % 5
    rotl (lane s x y ^^^ d[x]'(by omega)) (offsets[x + 5 * y]'(by omega))
  .ofFn fun i =>
    let (x, y) := (i.val % 5, i.val / 5)
    let chi := lane b x y ^^^ (~~~lane b (x + 1) y &&& lane b (x + 2) y)
    if i.val = 0 then chi ^^^ rc else chi

def permute (s : State) : State := roundConstants.foldl round s

/-- 136 bytes: 1600 bits less a capacity of 512. -/
def rate : Nat := 136

/-- The bits a sponge appends to its message, its first padding bit included. -/
inductive Padding where
  | sha3
  | keccak
  deriving DecidableEq, Repr

def Padding.first : Padding → UInt8
  | .sha3 => 0x06
  | .keccak => 0x01

/-- The message and its padding, whose last bit is the last bit of the last block. -/
def pad (p : Padding) (m : List UInt8) : ByteArray :=
  let zeros := rate - 1 - m.length % rate
  let tail := match zeros with
    | 0 => [p.first ||| 0x80]
    | z + 1 => p.first :: (List.replicate z 0 ++ [0x80])
  ⟨(m ++ tail).toArray⟩

def absorb (m : ByteArray) (s : State) (off : Nat) : State :=
  permute (.ofFn fun i => if i.val < rate / 8 then s[i] ^^^ readLe64 m (off + 8 * i.val) else s[i])

def hash (p : Padding) (m : List UInt8) : Digest :=
  let b := pad p m
  let s := Nat.fold (b.size / rate) (fun i _ s => absorb b s (rate * i)) (.replicate 25 0)
  ⟨le64 s[0] ++ le64 s[1] ++ le64 s[2] ++ le64 s[3], rfl⟩

end Jlvm.Crypto.Keccak
