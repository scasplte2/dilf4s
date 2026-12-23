import Jlvm.Crypto.Bytes

/-
Poseidon over the BN254 scalar field (docs/specs/zk.md section 3), its constants derived from the Grain LFSR as that
section gives them, and evaluated in the plain form of its rounds.
-/

namespace Jlvm.Crypto.Poseidon

/-- The order of BN254's scalar field. -/
def modulus : Nat := 21888242871839275222246405745257275088548364400416034343698204186575808495617

abbrev Fr := Fin modulus

instance : NeZero modulus := ⟨by decide⟩

/-! ### The Grain LFSR -/

/-- The LFSR's 80 bits, `b₀` first: `b₀` to `b₁₅` are the low bits of `hi`, `b₁₆` to `b₇₉` are `lo`. -/
structure Grain where
  hi : UInt64
  lo : UInt64

namespace Grain

def bit (g : Grain) (i : UInt64) : UInt64 := (if i < 16 then g.hi >>> (15 - i) else g.lo >>> (79 - i)) &&& 1

/-- The bit a step appends. -/
def next (g : Grain) : UInt64 := g.bit 62 ^^^ g.bit 51 ^^^ g.bit 38 ^^^ g.bit 23 ^^^ g.bit 13 ^^^ g.bit 0

def push (g : Grain) (b : UInt64) : Grain := ⟨(g.hi <<< 1 ||| g.lo >>> 63) &&& 0xffff, g.lo <<< 1 ||| b⟩

def step (g : Grain) : Grain := g.push g.next

/-- The seed for a width and its partial rounds, after the 160 steps it discards. -/
def start (width partialRounds : Nat) : Grain :=
  let fields : List (Nat × Nat) := [(2, 1), (4, 0), (12, 254), (12, width), (10, 8), (10, partialRounds), (30, 2 ^ 30 - 1)]
  let seed := fields.foldl (fun n (bits, x) => n * 2 ^ bits + x) 0
  Nat.fold 160 (fun _ _ g => g.step) ⟨UInt64.ofNat (seed / 2 ^ 64), UInt64.ofNat seed⟩

end Grain

/-- 254-bit draws as they are read: the bits of the one under way, and those finished, last first. -/
structure Draws where
  grain : Grain
  value : Nat
  bits : Nat
  done : List Nat

/-- One pair of bits: the second is output if the first is 1. -/
def Draws.pair (d : Draws) : Draws :=
  let g1 := d.grain.next
  let grain := d.grain.push g1
  let g2 := grain.next
  let grain := grain.push g2
  if g1 = 1 then
    let value := 2 * d.value + g2.toNat
    if d.bits = 253 then ⟨grain, 0, 0, value :: d.done⟩ else ⟨grain, value, d.bits + 1, d.done⟩
  else { d with grain }

/-- The draws of 2^18 pairs of bits. The widest state needs about 460, some 234,000 pairs; `Params.usable` says whether
these were enough. -/
def draws (width partialRounds : Nat) : List Nat :=
  (Nat.fold (2 ^ 18) (fun _ _ (d : Draws) => d.pair) ⟨.start width partialRounds, 0, 0, []⟩).done.reverse

/-! ### Constants -/

/-- `x ^ n` by squaring. -/
def pow (x : Fr) (n : Nat) : Fr :=
  if _h : n = 0 then 1
  else
    let y := pow (x * x) (n / 2)
    if n % 2 = 1 then x * y else y
termination_by n
decreasing_by omega

/-- `1 / x`, by Fermat's little theorem; 0 for 0. -/
def inverse (x : Fr) : Fr := pow x (modulus - 2)

structure Params where
  width : Nat
  partialRounds : Nat
  /-- Each round's `width` constants. -/
  roundConstants : List (List Fr)
  /-- The points the matrix is built from. -/
  xs : List Fr
  ys : List Fr
  /-- `Mᵢⱼ = 1 / (xᵢ + yⱼ)`, by rows. -/
  matrix : List (List Fr)

/-- The first `n` draws below `r`, those not below it discarded, and the draws after them. -/
def accept : Nat → List Nat → List Fr × List Nat
  | 0, ds => ([], ds)
  | _ + 1, [] => ([], [])
  | n + 1, d :: ds =>
    if h : d < modulus then
      let (xs, rest) := accept n ds
      (⟨d, h⟩ :: xs, rest)
    else accept (n + 1) ds

def rows (width : Nat) : Nat → List Fr → List (List Fr)
  | 0, _ => []
  | n + 1, xs => xs.take width :: rows width n (xs.drop width)

def derive (width partialRounds : Nat) : Params :=
  let rounds := 8 + partialRounds
  let (constants, rest) := accept (rounds * width) (draws width partialRounds)
  let points := (rest.take (2 * width)).map (Fin.ofNat modulus)
  let (xs, ys) := points.splitAt width
  { width, partialRounds, xs, ys
    roundConstants := rows width rounds constants
    matrix := xs.map fun x => ys.map fun y => inverse (x + y) }

/-- Whether the first draw is usable, as section 3 requires: every constant and point was drawn, the points are
distinct, and no `xᵢ + yⱼ` is 0. -/
def Params.usable (p : Params) : Bool :=
  let points := p.xs ++ p.ys
  p.roundConstants.length = 8 + p.partialRounds && p.roundConstants.all (·.length = p.width) &&
    points.length = 2 * p.width && points.eraseDups.length = 2 * p.width &&
    p.xs.all fun x => p.ys.all fun y => x + y ≠ 0

def params2 : Params := derive 2 56
def params3 : Params := derive 3 57
def params4 : Params := derive 4 56
def params5 : Params := derive 5 60

/-! ### Hashing -/

def sbox (x : Fr) : Fr :=
  let x2 := x * x
  x2 * x2 * x

/-- One round: its constants, the S-box (on every element, or on element 0 alone), and the matrix. -/
def round (matrix : List (List Fr)) (full : Bool) (constants state : List Fr) : List Fr :=
  let s := List.zipWith (· + ·) state constants
  let s := if full then s.map sbox else match s with
    | x :: xs => sbox x :: xs
    | [] => []
  matrix.map fun row => (List.zipWith (· * ·) row s).foldl (· + ·) 0

/-- Every round: the first 4 and the last 4 are full. -/
def permute (p : Params) (state : List Fr) : List Fr :=
  p.roundConstants.zipIdx.foldl (init := state) fun s (constants, i) =>
    round p.matrix (i < 4 || i ≥ 4 + p.partialRounds) constants s

/-- One to four inputs (`PoseidonMaxInputs`). -/
inductive Inputs where
  | one (a : Fr)
  | two (a b : Fr)
  | three (a b c : Fr)
  | four (a b c d : Fr)

/-- `hash(x₁..xₙ)`: the first element of the permuted state `[0, x₁, …, xₙ]`. -/
def hash (xs : Inputs) : Fr :=
  let out := match xs with
    | .one a => permute params2 [0, a]
    | .two a b => permute params3 [0, a, b]
    | .three a b c => permute params4 [0, a, b, c]
    | .four a b c d => permute params5 [0, a, b, c, d]
  out.headD 0

/-- A field element as its 32 big-endian bytes. -/
def toBytes (x : Fr) : Digest := ⟨Value.beBytes 32 x.val, length_beBytes 32 x.val⟩

end Jlvm.Crypto.Poseidon
