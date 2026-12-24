import Jlvm.Crypto.Decode
import Jlvm.Crypto.Hash

/-
Merkle trees (docs/specs/merkle.md): RFC 9162's tree and proofs, under dilf4s's tagged hashing or RFC 6962's.
-/

namespace Jlvm.Crypto.Merkle

inductive Profile where
  | tagged
  | rfc6962
  deriving DecidableEq, Repr

def leafTag : Digest := DomainTag.hash .sha256 ⟨"dilf4s/merkle/leaf/v1", by decide⟩
def nodeTag : Digest := DomainTag.hash .sha256 ⟨"dilf4s/merkle/node/v1", by decide⟩

def Profile.leaf : Profile → List UInt8 → Digest
  | .tagged, d => taggedFrom .sha256 leafTag d
  | .rfc6962, d => Algorithm.sha256.hash (0x00 :: d)

def Profile.node : Profile → Digest → Digest → Digest
  | .tagged, l, r => taggedFrom .sha256 nodeTag (l.val ++ r.val)
  | .rfc6962, l, r => Algorithm.sha256.hash (0x01 :: (l.val ++ r.val))

def Profile.empty : Profile → Digest
  | .tagged => Crypto.tagged .sha256 ⟨"dilf4s/merkle/empty/v1", by decide⟩ []
  | .rfc6962 => Algorithm.sha256.hash []

/-- `MTH` over leaf hashes (section 1): split at the largest power of two below the number of leaves. -/
def treeHash (p : Profile) (leaves : List Digest) : Digest :=
  match h : leaves with
  | [] => p.empty
  | [d] => d
  | _ :: _ :: _ =>
    let k := 2 ^ (leaves.length - 1).log2
    p.node (treeHash p (leaves.take k)) (treeHash p (leaves.drop k))
termination_by leaves.length
decreasing_by
  all_goals
    have hk : 2 ^ (leaves.length - 1).log2 ≤ leaves.length - 1 := Nat.log2_self_le (by simp [h])
    have hp : 0 < 2 ^ (leaves.length - 1).log2 := Nat.two_pow_pos _
    subst h
    simp only [List.length_take, List.length_drop, List.length_cons] at *
    omega

/-! ### Proofs -/

/-- `MerkleMaxTreeIndex`, 2^63 - 1. -/
def maxTreeIndex : Nat := 2 ^ 63 - 1

/-- A leaf's path in a tree that holds it. -/
structure Inclusion where
  index : Nat
  size : Nat
  path : List Digest
  inTree : index < size
  bounded : size ≤ maxTreeIndex

/-- A path between two sizes in order. -/
structure Consistency where
  oldSize : Nat
  newSize : Nat
  path : List Digest
  inOrder : oldSize ≤ newSize
  bounded : newSize ≤ maxTreeIndex

def pathDigests : Nat → List (List UInt8) → List Digest → Except MerkleError (List Digest)
  | _, [], acc => .ok acc.reverse
  | i, b :: bs, acc =>
    match digestOf b with
    | .ok d => pathDigests (i + 1) bs (d :: acc)
    | .error e => .error (.encoding (.invalidDigest (.path i) e))

/-- The record's shape, then its path's digests, then its index (sections 3 and 4; conformance.md section 5). -/
def decodeInclusion (v : Weighed) : Except MerkleError Inclusion := do
  let (index, ⟨size, bounded⟩, path) ← (Decode.proof (v := v) fun v => do
    let es ← Decode.record ["index", "size", "path"] v
    let index ← Decode.required es "index" (Decode.natUpTo maxTreeIndex)
    let size ← Decode.required es "size" (Decode.natUpTo maxTreeIndex)
    let path ← Decode.required es "path" (Decode.array Decode.bytes)
    pure (index.val, size, path)).mapError (.encoding ∘ .value)
  let path ← pathDigests 0 path []
  if inTree : index < size then pure { index, size, path, inTree, bounded } else throw (.indexOutOfRange index size)

/-- The record's shape, then its path's digests, then its sizes. -/
def decodeConsistency (v : Weighed) : Except MerkleError Consistency := do
  let (oldSize, ⟨newSize, bounded⟩, path) ← (Decode.proof (v := v) fun v => do
    let es ← Decode.record ["old", "new", "path"] v
    let oldSize ← Decode.required es "old" (Decode.natUpTo maxTreeIndex)
    let newSize ← Decode.required es "new" (Decode.natUpTo maxTreeIndex)
    let path ← Decode.required es "path" (Decode.array Decode.bytes)
    pure (oldSize.val, newSize, path)).mapError (.encoding ∘ .value)
  let path ← pathDigests 0 path []
  if inOrder : oldSize ≤ newSize then pure { oldSize, newSize, path, inOrder, bounded }
  else throw (.invalidSizes oldSize newSize)

/-- "Right-shift both equally until `LSB(fn)` is set or `fn` is 0." -/
def shiftToOdd (fn sn : Nat) : Nat × Nat :=
  if fn % 2 = 1 ∨ fn = 0 then (fn, sn) else shiftToOdd (fn / 2) (sn / 2)
termination_by fn
decreasing_by omega

/-- "Right-shift both equally until `LSB(fn)` is not set." -/
def shiftToEven (fn sn : Nat) : Nat × Nat :=
  if fn % 2 = 0 then (fn, sn) else shiftToEven (fn / 2) (sn / 2)
termination_by fn
decreasing_by omega

/-- RFC 9162 section 2.1.3.2, steps 4 and 5: the root a leaf hash and its path give. -/
def climbInclusion (p : Profile) : List Digest → Nat → Nat → Digest → Except MerkleError Digest
  | [], _, sn, r => if sn = 0 then .ok r else .error (.invalidProof (.pathTooShort .inclusion))
  | c :: cs, fn, sn, r =>
    if sn = 0 then .error (.invalidProof (.pathTooLong .inclusion))
    else if fn % 2 = 1 ∨ fn = sn then
      let (fn, sn) := shiftToOdd fn sn
      climbInclusion p cs (fn / 2) (sn / 2) (p.node c r)
    else climbInclusion p cs (fn / 2) (sn / 2) (p.node r c)

def matchRoot (expected computed : Digest) : Except MerkleError Unit :=
  if computed = expected then .ok () else .error (.rootMismatch expected computed)

def verifyInclusion (p : Profile) (root leafHash : Digest) (proof : Inclusion) : Except MerkleError Unit := do
  matchRoot root (← climbInclusion p proof.path proof.index (proof.size - 1) leafHash)

/-- RFC 9162 section 2.1.4.2, step 6 and the end of the path: the old and the new root it gives. -/
def climbConsistency (p : Profile) : List Digest → Nat → Nat → Digest → Digest → Except MerkleError (Digest × Digest)
  | [], _, sn, fr, sr => if sn = 0 then .ok (fr, sr) else .error (.invalidProof (.pathTooShort .consistency))
  | c :: cs, fn, sn, fr, sr =>
    if sn = 0 then .error (.invalidProof (.pathTooLong .consistency))
    else if fn % 2 = 1 ∨ fn = sn then
      let (fn, sn) := shiftToOdd fn sn
      climbConsistency p cs (fn / 2) (sn / 2) (p.node c fr) (p.node c sr)
    else climbConsistency p cs (fn / 2) (sn / 2) fr (p.node sr c)

/-- RFC 9162 section 2.1.4.2, with the cases merkle.md section 3 adds: an old tree of size 0, checked first, and equal
sizes, two empty trees' included. -/
def verifyConsistency (p : Profile) (oldRoot newRoot : Digest) (proof : Consistency) : Except MerkleError Unit := do
  if proof.oldSize = 0 then
    if proof.path.isEmpty ∧ oldRoot = p.empty then
      if proof.newSize = 0 ∧ oldRoot ≠ newRoot then throw (.invalidProof .equalSizes) else pure ()
    else throw (.invalidProof .emptyOldTree)
  else if proof.oldSize = proof.newSize then
    if proof.path.isEmpty ∧ oldRoot = newRoot then pure () else throw (.invalidProof .equalSizes)
  else match proof.path with
    | [] => throw (.invalidProof .emptyPath)
    | c :: cs =>
      -- a perfect old tree is itself the path's first node
      let (first, rest) := if 2 ^ proof.oldSize.log2 = proof.oldSize then (oldRoot, c :: cs) else (c, cs)
      let (fn, sn) := shiftToEven (proof.oldSize - 1) (proof.newSize - 1)
      let (fr, sr) ← climbConsistency p rest fn sn first first
      matchRoot oldRoot fr
      matchRoot newRoot sr

/-- A well-formed proof of something else is `false` (section 3); malformed input stays an error. -/
def verdict : Except MerkleError Unit → Except MerkleError Bool
  | .ok () => .ok true
  | .error e => match e with
    | .invalidProof _ | .rootMismatch _ _ => .ok false
    | .indexOutOfRange _ _ | .invalidSizes _ _ | .encoding _ | .tooLarge _ => .error e

/-! ### The operations' checks, their heads already read -/

/-- A claimed leaf, which chooses the hashing: any value under the tagged profile, committed by `commit`, or raw bytes
under RFC 6962's. -/
inductive Claim where
  | value (v : Weighed)
  | raw (b : List UInt8)

def Claim.profile : Claim → Profile
  | .value _ => .tagged
  | .raw _ => .rfc6962

/-- Raw bytes weigh as the byte string does. -/
def Claim.weight : Claim → Nat
  | .value v => v.weight
  | .raw b => (Value.bytes b).weight

def Claim.leafHash : Claim → Digest
  | .value v => Profile.tagged.leaf (commit v.value)
  | .raw b => Profile.rfc6962.leaf b

/-- A leaf at the proof's index of the tree of this root and size. A claim over the proof weight is refused before it is
hashed and before the proof is decoded. The size is the trusted head's: a proof that claims another is `false`. -/
def inclusionHolds (root : Digest) (size : Nat) (leaf : Claim) (proof : Weighed) : Except MerkleError Bool := do
  if leaf.weight > maxProofWeight then throw (.tooLarge maxProofWeight)
  let proof ← decodeInclusion proof
  if proof.size ≠ size then pure false else verdict (verifyInclusion leaf.profile root leaf.leafHash proof)

def consistencyHolds (p : Profile) (oldRoot : Digest) (oldSize : Nat) (newRoot : Digest) (newSize : Nat)
    (proof : Weighed) : Except MerkleError Bool := do
  let proof ← decodeConsistency proof
  if proof.oldSize ≠ oldSize ∨ proof.newSize ≠ newSize then pure false
  else verdict (verifyConsistency p oldRoot newRoot proof)

/-! ### The library's entry points, over raw arguments (conformance.md section 6) -/

def argument (subject : MerkleSubject) (b : List UInt8) : Except MerkleError Digest :=
  (digestOf b).mapError (.encoding ∘ .invalidDigest subject)

def headSize (which : TreeHead) (size : Int) : Except MerkleError Nat :=
  if 0 ≤ size ∧ size ≤ maxTreeIndex then .ok size.toNat else .error (.encoding (.headSize which (.of size)))

/-- `merkle-inclusion`. -/
def checkInclusion (root leafHash : List UInt8) (proof : Weighed) : Except MerkleError Unit := do
  let root ← argument .root root
  let leafHash ← argument .leafHash leafHash
  verifyInclusion .tagged root leafHash (← decodeInclusion proof)

/-- `merkle-consistency`. -/
def checkConsistency (oldRoot newRoot : List UInt8) (proof : Weighed) : Except MerkleError Unit := do
  let oldRoot ← argument .oldRoot oldRoot
  let newRoot ← argument .newRoot newRoot
  verifyConsistency .tagged oldRoot newRoot (← decodeConsistency proof)

/-- `merkle-verify`. -/
def checkVerify (root : List UInt8) (size : Int) (claim proof : Weighed) : Except MerkleError Bool := do
  let root ← argument .root root
  let size ← headSize .head size
  inclusionHolds root size (.value claim) proof

/-- `merkle-consistency-verify`. -/
def checkConsistencyVerify (oldRoot : List UInt8) (oldSize : Int) (newRoot : List UInt8) (newSize : Int)
    (proof : Weighed) : Except MerkleError Bool := do
  let oldRoot ← argument .oldRoot oldRoot
  let oldSize ← headSize .oldHead oldSize
  let newRoot ← argument .newRoot newRoot
  let newSize ← headSize .newHead newSize
  consistencyHolds .tagged oldRoot oldSize newRoot newSize proof

end Jlvm.Crypto.Merkle
