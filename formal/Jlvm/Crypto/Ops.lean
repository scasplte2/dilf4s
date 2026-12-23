import Jlvm.Crypto.Merkle
import Jlvm.Crypto.PoseidonMerkle
import Jlvm.Crypto.Trie
import Jlvm.Program

/-
The JLVM's hash and hash-based proof operations (docs/specs/jlvm.md sections 5.5 and 6) over evaluated arguments: each
argument's checks in the order section 3 and conformance.md section 5 give, with their typed refusals.
-/

namespace Jlvm.Crypto

/-- The operations defined here. -/
inductive HashOp where
  | digest (algorithm : Algorithm)
  | poseidon
  | pmtVerify
  | merkleVerify
  | merkleConsistencyVerify
  | trieVerify
  | triePrefixVerify
  | trieRangeVerify
  deriving DecidableEq, Repr

def HashOp.every : List HashOp :=
  [.digest .sha256, .digest .sha3_256, .digest .keccak256, .digest .blake2b256, .poseidon, .pmtVerify, .merkleVerify,
   .merkleConsistencyVerify, .trieVerify, .triePrefixVerify, .trieRangeVerify]

theorem HashOp.mem_every (o : HashOp) : o ∈ HashOp.every := by
  cases o with
  | digest a => cases a <;> decide
  | _ => decide

/-- The language's operation. -/
def HashOp.op : HashOp → Op
  | .digest .sha256 => .sha256
  | .digest .sha3_256 => .sha3_256
  | .digest .keccak256 => .keccak256
  | .digest .blake2b256 => .blake2b256
  | .poseidon => .poseidon
  | .pmtVerify => .pmtVerify
  | .merkleVerify => .merkleVerify
  | .merkleConsistencyVerify => .merkleConsistencyVerify
  | .trieVerify => .trieVerify
  | .triePrefixVerify => .triePrefixVerify
  | .trieRangeVerify => .trieRangeVerify

def HashOp.ofOp (o : Op) : Option HashOp := HashOp.every.find? (·.op = o)

theorem HashOp.ofOp_op (o : HashOp) : HashOp.ofOp o.op = some o := by
  cases o with
  | digest a => cases a <;> decide
  | _ => decide

/-! ### Refusals (shared/schemas/jlvm-errors.cddl) -/

/-- `jlvm-argument-count`. -/
inductive ArgumentCount where
  | exactly (count : Nat)
  | between (min max : Nat)
  deriving DecidableEq, Repr

/-- `jlvm-role`, the roles of these operations' arguments. -/
inductive Role where
  | argument | key | mode | entries | «prefix» | from | until | root | leaf | rfc6962Leaf
  | headRoot (which : TreeHead)
  | index | siblings | depth
  | input (index : Nat)
  | sibling (index : Nat)
  deriving DecidableEq, Repr

/-- `jlvm-type-reason`. -/
inductive TypeReason where
  | expected (kinds : List ValueKind) (actual : ValueKind) (role : Role)
  | entry
  deriving DecidableEq, Repr

/-- `jlvm-domain-reason`. -/
inductive DomainReason where
  | merkleProfile
  | trieModeShape
  | trieMode (reason : TrieKeyReason)
  deriving DecidableEq, Repr

/-- `jlvm-crypto-cause`: the family that refused, and its error. -/
inductive Cause where
  | hash (error : InvalidLength)
  | merkle (error : MerkleError)
  | trie (error : TrieError)
  | poseidon (error : NonCanonical)
  | poseidonMerkle (error : PoseidonMerkleError)
  deriving DecidableEq, Repr

/-- `jlvm-crypto-reason`, a family's refusal with the cause the error holds beside it. -/
inductive CryptoReason where
  | refused (role : Role) (cause : Cause)
  | byteWidth (role : Role) (expected actual : Nat)
  | treeSize (which : TreeHead)
  | treeHead (which : TreeHead)
  deriving DecidableEq, Repr

/-- Why an operation refused its arguments. The error's `op` is the operation itself. -/
inductive Refusal where
  | type (reason : TypeReason)
  | arity (expected : ArgumentCount) (actual : Nat)
  | domain (reason : DomainReason)
  | crypto (reason : CryptoReason)
  deriving DecidableEq, Repr

/-! ### Arguments -/

abbrev Checked (α : Type) := Except Refusal α

namespace Args

def mismatch {α : Type} (kinds : List ValueKind) (role : Role) (v : Value) : Checked α :=
  .error (.type (.expected kinds (.of v) role))

def refused {α : Type} (role : Role) (cause : Cause) : Checked α := .error (.crypto (.refused role cause))

def bytes (role : Role) : Value → Checked (List UInt8)
  | .bytes b => .ok b
  | v => mismatch [.bytes] role v

def int (role : Role) : Value → Checked Int
  | .num q => if q.den = 1 then .ok q.num else mismatch [.int] role (.num q)
  | v => mismatch [.int] role v

def array (role : Role) : Value → Checked (List Value)
  | .arr xs => .ok xs
  | v => mismatch [.array] role v

/-- A SHA-256 digest: bytes, then their width. -/
def digest (role : Role) (v : Value) : Checked Digest := do
  match digestOf (← bytes role v) with
  | .ok d => pure d
  | .error e => refused role (.hash e)

/-- A field element: bytes, 32 of them, big-endian and below `r`. -/
def element (role : Role) (v : Value) : Checked Poseidon.Fr := do
  let b ← bytes role v
  if b.length ≠ 32 then throw (.crypto (.byteWidth role 32 b.length))
  let n := Cbor.beValue b
  if h : n < Poseidon.modulus then pure ⟨n, h⟩ else refused role (.poseidon ⟨.of n⟩)

def elements (role : Nat → Role) (vs : List Value) : Checked (List Poseidon.Fr) :=
  vs.zipIdx.mapM fun (v, i) => element (role i) v

/-- A trusted head: a map of exactly `root` and `size`, then its root, then its size. -/
def head (which : TreeHead) (v : Value) : Checked (Digest × Nat) := do
  let shape : Checked (Value × Value) := match v with
    | .map es => match es.length, Value.lookup es "root", Value.lookup es "size" with
      | 2, some root, some size => .ok (root, size)
      | _, _, _ => .error (.crypto (.treeHead which))
    | _ => .error (.crypto (.treeHead which))
  let (root, size) ← shape
  let root ← digest (.headRoot which) root
  match size with
  | .num q =>
    if q.den = 1 ∧ 0 ≤ q.num ∧ q.num ≤ Merkle.maxTreeIndex then pure (root, q.num.toNat)
    else throw (.crypto (.treeSize which))
  | _ => throw (.crypto (.treeSize which))

/-- The profile a last argument names, or the default. -/
def profile : Option Weighed → Checked Merkle.Profile
  | none => .ok .tagged
  | some v => match v.value with
    | .text "rfc6962" => .ok .rfc6962
    | _ => .error (.domain .merkleProfile)

/-- `{"fixed": n}` or `{"variable": max}`. -/
def mode (v : Value) : Checked KeyMode :=
  let width (r : Except TrieKeyReason KeyMode) : Checked KeyMode := r.mapError (.domain ∘ .trieMode)
  match v with
  | .map [("fixed", .num q)] => if q.den = 1 then width (Trie.fixedMode q.num) else .error (.domain .trieModeShape)
  | .map [("variable", .num q)] => if q.den = 1 then width (Trie.variableMode q.num) else .error (.domain .trieModeShape)
  | .map _ => .error (.domain .trieModeShape)
  | v => mismatch [.map] .mode v

/-- A trie's refusal, whichever argument met it. -/
def trie {α : Type} (r : Except TrieError α) : Checked α :=
  r.mapError fun e => .crypto (.refused .argument (.trie e))

def merkle {α : Type} (r : Except MerkleError α) : Checked α :=
  r.mapError fun e => .crypto (.refused .argument (.merkle e))

/-- A trie key: bytes, then the mode's own check. -/
def key (mode : KeyMode) (v : Value) : Checked (List Bool) := do
  trie (Trie.argumentKey mode (← bytes .key v))

/-- Claimed entries, in order: each a pair with a value, then its key. -/
def entries (mode : KeyMode) (v : Value) : Checked (List (List Bool × Weighed)) := do
  (← array .entries v).mapM fun e => match e with
    | .arr [k, x] => do
      if x.isNull then throw (.type .entry)
      pure (← key mode k, .of x)
    | _ => throw (.type .entry)

/-- A range's upper bound; null is none. -/
def upper : Value → Checked (Option (List UInt8))
  | .null => .ok none
  | .bytes b => .ok (some b)
  | v => mismatch [.bytes, .null] .until v

end Args

/-! ### The operations -/

open Args

def boolean (r : Checked Bool) : Checked Value := r.map .bool

def runDigest (a : Algorithm) : List Weighed → Checked Value
  | [v] => match v.value with
    | .bytes b => .ok (.bytes (a.hash b).val)
    | .text s => .ok (.bytes (a.hash s.toUTF8.toList).val)
    | v => mismatch [.bytes, .text] .argument v
  | args => .error (.arity (.exactly 1) args.length)

/-- One to four elements, as arguments or as one array that is not empty: their number, then each in order. -/
def runPoseidon (args : List Weighed) : Checked Value := do
  let values : List Value := args.map (·.value)
  let values := match values with
    | [.arr (x :: xs)] => x :: xs
    | _ => values
  let input (i : Nat) (v : Value) := element (.input i) v
  let inputs : Poseidon.Inputs ← match values with
    | [a] => do pure (.one (← input 0 a))
    | [a, b] => do pure (.two (← input 0 a) (← input 1 b))
    | [a, b, c] => do pure (.three (← input 0 a) (← input 1 b) (← input 2 c))
    | [a, b, c, d] => do pure (.four (← input 0 a) (← input 1 b) (← input 2 c) (← input 3 d))
    | _ => throw (.arity (.between 1 4) values.length)
  pure (.bytes (Poseidon.toBytes (Poseidon.hash inputs)).val)

/-- The order jlvm.md section 6 gives: every argument's kind, the depth, the path's length and the index, and only then
the siblings. -/
def runPmt : List Weighed → Checked Value
  | [root, leaf, index, siblings, depth] => do
    let root ← element .root root.value
    let leaf ← element .leaf leaf.value
    let index ← int .index index.value
    let siblings ← array .siblings siblings.value
    let depth ← int .depth depth.value
    let refuse {α : Type} (role : Role) (r : Except PoseidonMerkleError α) : Checked α :=
      r.mapError fun e => .crypto (.refused role (.poseidonMerkle e))
    let depth ← refuse .depth (PoseidonMerkle.checkDepth depth)
    refuse .siblings (PoseidonMerkle.checkCount depth siblings.length)
    let position ← refuse .index (PoseidonMerkle.checkPosition depth index)
    let siblings ← elements .sibling siblings
    pure (.bool (PoseidonMerkle.fold position leaf siblings = root))
  | args => .error (.arity (.exactly 5) args.length)

/-- Three arguments, and a profile if there is a fourth. -/
def withProfile (run : Weighed → Weighed → Weighed → Option Weighed → Checked Bool) : List Weighed → Checked Value
  | [a, b, proof] => boolean (run a b proof none)
  | [a, b, proof, p] => boolean (run a b proof (some p))
  | args => .error (.arity (.between 3 4) args.length)

/-- The head, the profile, the leaf's kind under it, the leaf's weight, then the proof. -/
def runMerkle : List Weighed → Checked Value :=
  withProfile fun h leaf proof p => do
    let (root, size) ← head .head h.value
    let claim ← match ← profile p with
      | .tagged => pure (.value leaf)
      | .rfc6962 => .raw <$> bytes .rfc6962Leaf leaf.value
    merkle (Merkle.inclusionHolds root size claim proof)

/-- The heads, the profile, then the proof. -/
def runConsistency : List Weighed → Checked Value :=
  withProfile fun o n proof p => do
    let (oldRoot, oldSize) ← head .oldHead o.value
    let (newRoot, newSize) ← head .newHead n.value
    let p ← profile p
    merkle (Merkle.consistencyHolds p oldRoot oldSize newRoot newSize proof)

def runTrie : List Weighed → Checked Value
  | [m, root, k, value, proof] => boolean do
    let m ← mode m.value
    let root ← digest .root root.value
    let path ← key m k.value
    trie (Trie.keyHolds m root path (if value.value.isNull then none else some value) proof)
  | args => .error (.arity (.exactly 5) args.length)

def runTriePrefix : List Weighed → Checked Value
  | [m, root, p, es, proof] => boolean do
    let m ← mode m.value
    let root ← digest .root root.value
    let p ← bytes .prefix p.value
    let es ← entries m es.value
    trie (Trie.prefixHolds m root p es proof)
  | args => .error (.arity (.exactly 5) args.length)

def runTrieRange : List Weighed → Checked Value
  | [m, root, lower, until_, es, proof] => boolean do
    let m ← mode m.value
    let root ← digest .root root.value
    let lower ← bytes .from lower.value
    let until_ ← upper until_.value
    let es ← entries m es.value
    trie (Trie.rangeHolds m root lower until_ es proof)
  | args => .error (.arity (.exactly 6) args.length)

/-- An operation applied to its evaluated arguments. -/
def HashOp.run : HashOp → List Weighed → Checked Value
  | .digest a => runDigest a
  | .poseidon => runPoseidon
  | .pmtVerify => runPmt
  | .merkleVerify => runMerkle
  | .merkleConsistencyVerify => runConsistency
  | .trieVerify => runTrie
  | .triePrefixVerify => runTriePrefix
  | .trieRangeVerify => runTrieRange

/-- A hash operation's result is 32 bytes. -/
theorem HashOp.run_digest (a : Algorithm) (v : Weighed) (b : List UInt8)
    (h : HashOp.run (.digest a) [v] = .ok (.bytes b)) : b.length = 32 := by
  simp only [HashOp.run, runDigest] at h
  split at h
  · injection h with h; injection h with h; rw [← h]; exact Algorithm.length_hash ..
  · injection h with h; injection h with h; rw [← h]; exact Algorithm.length_hash ..
  · simp [mismatch] at h

end Jlvm.Crypto
