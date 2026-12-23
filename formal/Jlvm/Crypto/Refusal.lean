import Jlvm.Crypto.Bytes

/-
The typed refusals of the hash-based proofs: the families of shared/schemas/proofs-errors.cddl, hash-errors.cddl and
codec-errors.cddl, each with the cases a verifier given a proof as a value can reach. The cases left out are a store's
or a producer's own (`MissingNode`, `InvalidNode`, `OccupiedPosition`, …), or an SDK's (`HeadShape`, `ModeShape`), and
`decode-refusal`'s `Canonical`, which only bytes that do not decode reach.
-/

namespace Jlvm.Crypto

/-! ### Decoding a proof's record -/

/-- `value-kind`: a canonical value's kind. -/
inductive ValueKind where
  | null | bool | int | rational | text | bytes | array | map
  deriving DecidableEq, Repr

def ValueKind.of : Value → ValueKind
  | .null => .null
  | .bool _ => .bool
  | .num q => if q.den = 1 then .int else .rational
  | .text _ => .text
  | .bytes _ => .bytes
  | .arr _ => .array
  | .map _ => .map

/-- A text as a refusal holds it: its first 32 code points and its UTF-8 length (conformance.md section 8). -/
structure Preview where
  head : String
  length : Nat
  deriving DecidableEq, Repr

def Preview.of (s : String) : Preview := ⟨String.ofList (s.toList.take 32), s.utf8ByteSize⟩

/-- An integer as a refusal names it: by its sign and its magnitude's bit length (conformance.md section 8). -/
structure Magnitude where
  negative : Bool
  bits : Nat
  deriving DecidableEq, Repr

def Magnitude.of (n : Int) : Magnitude := ⟨n < 0, natBits n.natAbs⟩

/-- `path-segment`: a step from the root of a decoded value. -/
inductive PathStep where
  | key (key : Preview)
  | index (index : Nat)
  deriving DecidableEq, Repr

/-- `decode-reason`: why a value is not of its schema's shape. -/
inductive DecodeReason where
  | expectedType (expected : List ValueKind) (actual : ValueKind)
  | integerRange (value : Magnitude) (lower upper : Int)
  | arrayLength (actual lower upper : Nat)
  | missingKey (key : Preview)
  | unknownKeys (count : Nat) (first : Preview)
  | noMapAlternative (keys : Nat)
  | unknownEnumInteger (enumName : Preview) (value : Magnitude)
  | overWeight (limit : Nat)
  deriving DecidableEq, Repr

/-- `decode-refusal`: the reason, and the whole path to it. -/
structure DecodeRefusal where
  reason : DecodeReason
  path : List PathStep := []
  deriving DecidableEq, Repr

/-- `hash-error`'s `InvalidLength`: bytes of another width than a SHA-256 digest's. -/
structure InvalidLength where
  actual : Nat
  deriving DecidableEq, Repr

/-- Bytes as a digest. -/
def digestOf (b : List UInt8) : Except InvalidLength Digest :=
  if h : b.length = 32 then .ok ⟨b, h⟩ else .error ⟨b.length⟩

/-! ### Merkle trees -/

/-- `merkle-proof-form`. -/
inductive ProofForm where
  | inclusion | consistency
  deriving DecidableEq, Repr

/-- `merkle-head`, and the JLVM's `jlvm-tree-head`. -/
inductive TreeHead where
  | head | oldHead | newHead
  deriving DecidableEq, Repr

/-- `merkle-proof-reason`. -/
inductive MerkleProofReason where
  | pathTooShort (proof : ProofForm)
  | pathTooLong (proof : ProofForm)
  | emptyOldTree
  | equalSizes
  | emptyPath
  deriving DecidableEq, Repr

/-- `merkle-digest-subject`. -/
inductive MerkleSubject where
  | path (index : Nat)
  | leafHash
  | root
  | oldRoot
  | newRoot
  deriving DecidableEq, Repr

/-- `merkle-encoding-reason`. -/
inductive MerkleEncodingReason where
  | value (cause : DecodeRefusal)
  | invalidDigest (subject : MerkleSubject) (error : InvalidLength)
  | headSize (which : TreeHead) (size : Magnitude)
  deriving DecidableEq, Repr

/-- `merkle-error`. -/
inductive MerkleError where
  | indexOutOfRange (index size : Nat)
  | invalidSizes (oldSize newSize : Nat)
  | invalidProof (reason : MerkleProofReason)
  | rootMismatch (expected computed : Digest)
  | encoding (reason : MerkleEncodingReason)
  | tooLarge (limit : Nat)
  deriving DecidableEq, Repr

/-! ### Tries -/

/-- A trie's key mode (trie.md section 1). -/
inductive KeyMode where
  | fixed (bytes : Nat)
  | variable (maxBytes : Nat)
  deriving DecidableEq, Repr

/-- `trie-key-reason`, of a key against its mode, or of a mode's own width. -/
inductive TrieKeyReason where
  | fixedLength (bytes actual : Nat)
  | variableLength (maxBytes actual : Nat)
  | fixedWidth (maximum : Nat)
  | variableWidth (maximum : Nat)
  deriving DecidableEq, Repr

/-- `trie-proof-reason`: `bit` is where the node's segment ends. -/
inductive TrieProofReason where
  | leafEnd (bit : Nat) (mode : KeyMode)
  | branchValue (bit : Nat) (mode : KeyMode)
  | branchDepth (bit : Nat) (mode : KeyMode)
  deriving DecidableEq, Repr

/-- `trie-record-field`. -/
inductive TrieRecordField where
  | stubHash | leafValue | branchValue
  deriving DecidableEq, Repr

/-- `trie-digest-subject`. -/
inductive TrieSubject where
  | root
  | record (index : Nat) (field : TrieRecordField)
  deriving DecidableEq, Repr

/-- `trie-encoding-reason`. -/
inductive TrieEncodingReason where
  | value (cause : DecodeRefusal)
  | invalidDigest (subject : TrieSubject) (error : InvalidLength)
  | segmentLength (bits bytes : Nat)
  | segmentPadding
  | branchChildren
  | unfinishedBranches
  | trailingRecords
  | nullEntryValue
  deriving DecidableEq, Repr

/-- `trie-query`. -/
inductive TrieQuery where
  | key | «prefix» | range
  deriving DecidableEq, Repr

/-- `trie-error`. -/
inductive TrieError where
  | invalidKey (reason : TrieKeyReason)
  | invalidProof (reason : TrieProofReason)
  | rootMismatch (expected computed : Digest)
  | encoding (reason : TrieEncodingReason)
  | notCovered (query : TrieQuery)
  | tooLarge (limit : Nat)
  deriving DecidableEq, Repr

/-! ### Poseidon -/

/-- `poseidon-error`'s `NonCanonical`: a value outside `[0, r)`. -/
structure NonCanonical where
  value : Magnitude
  deriving DecidableEq, Repr

/-- `poseidon-merkle-error`. A decoded proof's siblings are refused by its schema's range, so `Encoding` always holds
the decoder's refusal. -/
inductive PoseidonMerkleError where
  | position (position : Magnitude) (depth : Nat)
  | depth (depth : Magnitude)
  | encoding (cause : DecodeRefusal)
  | depthMismatch (expected actual : Nat)
  deriving DecidableEq, Repr

end Jlvm.Crypto
