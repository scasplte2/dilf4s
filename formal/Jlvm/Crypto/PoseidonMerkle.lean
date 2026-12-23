import Jlvm.Crypto.Decode
import Jlvm.Crypto.Poseidon

/-
The Poseidon Merkle tree (docs/specs/zk.md section 4): sparse, of a fixed depth, its siblings root-first.
-/

namespace Jlvm.Crypto.PoseidonMerkle

open Poseidon

/-- `PoseidonMaxDepth`. -/
def maxDepth : Nat := 256

def node (l r : Fr) : Fr := hash (.two l r)

/-- An empty subtree of a height. -/
def zero : Nat → Fr
  | 0 => 0
  | i + 1 => let z := zero i; node z z

/-- The root of the tree of a depth over entries inserted in order: the last one for a position is its leaf. -/
def treeRoot : (depth : Nat) → List (Fin (2 ^ depth) × Fr) → Fr
  | d, [] => zero d
  | 0, e :: es => ((e :: es).getLast (by simp)).2
  | d + 1, e :: es =>
    let low := (e :: es).filterMap fun (i, x) => if h : i.val < 2 ^ d then some (⟨i.val, h⟩, x) else none
    let high := (e :: es).filterMap fun (i, x) =>
      if h : i.val < 2 ^ d then none else some (⟨i.val - 2 ^ d, by have := i.isLt; omega⟩, x)
    node (treeRoot d low) (treeRoot d high)

/-- The root a leaf folds to. Bit `i` of the position chooses the side at level `i`, counted from the leaf, which is the
last sibling's. -/
def fold (position : Nat) (leaf : Fr) (siblings : List Fr) : Fr :=
  siblings.reverse.zipIdx.foldl (fun x (s, i) => if position.testBit i then node s x else node x s) leaf

/-- The depth a verifier asks for, from 1 to 256. -/
def checkDepth (depth : Int) : Except PoseidonMerkleError Nat :=
  if 1 ≤ depth ∧ depth ≤ maxDepth then .ok depth.toNat else .error (.depth (.of depth))

/-- The number of siblings against that depth. -/
def checkCount (depth count : Nat) : Except PoseidonMerkleError Unit :=
  if count = depth then .ok () else .error (.depthMismatch depth count)

def checkPosition (depth : Nat) (position : Int) : Except PoseidonMerkleError (Fin (2 ^ depth)) :=
  if 0 ≤ position then
    if h : position.toNat < 2 ^ depth then .ok ⟨position.toNat, h⟩ else .error (.position (.of position) depth)
  else .error (.position (.of position) depth)

/-- Building a tree: the depth, every entry's position, then the insertions in order. -/
def build (depth : Int) (entries : List (Int × Fr)) : Except PoseidonMerkleError Fr := do
  let depth ← checkDepth depth
  pure (treeRoot depth (← entries.mapM fun (i, x) => do pure (← checkPosition depth i, x)))

/-- A path as deep as its siblings are many. -/
structure Proof where
  siblings : List Fr
  position : Fin (2 ^ siblings.length)

/-- The record's shape, its siblings below `r` among it, then its position below `2 ^ depth` for its own depth. -/
def decodeProof (v : Weighed) : Except PoseidonMerkleError Proof := do
  let (position, siblings) ← (Decode.proof (v := v) fun v => do
    let es ← Decode.record ["position", "siblings"] v
    let position ← Decode.required es "position" (Decode.natUpTo (2 ^ 256 - 1))
    let siblings ← Decode.required es "siblings" (Decode.array (Decode.natUpTo (modulus - 1)) maxDepth)
    pure (position.val, siblings)).mapError .encoding
  let siblings : List Fr := siblings.map fun ⟨n, h⟩ => ⟨n, Nat.lt_of_le_of_lt h (by decide)⟩
  pure ⟨siblings, ← checkPosition siblings.length position⟩

/-- Verification of a decoded proof at the verifier's depth: the depth, the number of siblings, then the fold. -/
def verify (root leaf : Fr) (proof : Proof) (depth : Int) : Except PoseidonMerkleError Bool := do
  let depth ← checkDepth depth
  checkCount depth proof.siblings.length
  pure (fold proof.position leaf proof.siblings = root)

end Jlvm.Crypto.PoseidonMerkle
