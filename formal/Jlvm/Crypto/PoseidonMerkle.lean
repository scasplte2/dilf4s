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

/-- The tree of a depth over leaves by position, each below `2 ^ depth`. -/
def treeRoot : (depth : Nat) → List (Nat × Fr) → Fr
  | d, [] => zero d
  | 0, (_, leaf) :: _ => leaf
  | d + 1, ls =>
    let (low, high) := ls.partition (·.1 < 2 ^ d)
    node (treeRoot d low) (treeRoot d (high.map fun (i, x) => (i - 2 ^ d, x)))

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

def checkPosition (depth : Nat) (position : Int) : Except PoseidonMerkleError Nat :=
  if 0 ≤ position ∧ position < 2 ^ depth then .ok position.toNat else .error (.position (.of position) depth)

structure Proof where
  position : Nat
  siblings : List Fr

/-- The record's shape, its siblings below `r` among it, then its position below `2 ^ depth` for its own depth. -/
def decodeProof (v : Weighed) : Except PoseidonMerkleError Proof := do
  let (position, siblings) ← (Decode.proof (v := v) fun v => do
    let es ← Decode.record ["position", "siblings"] v
    let position ← Decode.required es "position" (Decode.natUpTo (2 ^ 256 - 1))
    let siblings ← Decode.required es "siblings" (Decode.array (Decode.natUpTo (modulus - 1)) maxDepth)
    pure (position, siblings)).mapError .encoding
  let position ← checkPosition siblings.length position
  pure ⟨position, siblings.map (Fin.ofNat modulus)⟩

/-- Verification of a decoded proof at the verifier's depth: the depth, the number of siblings, then the fold. -/
def verify (root leaf : Fr) (proof : Proof) (depth : Int) : Except PoseidonMerkleError Bool := do
  let depth ← checkDepth depth
  checkCount depth proof.siblings.length
  pure (fold proof.position leaf proof.siblings = root)

end Jlvm.Crypto.PoseidonMerkle
