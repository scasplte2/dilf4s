import Jlvm.Crypto.Ops

/-
The refusals as their schemas write them (shared/schemas/hash-errors.cddl, codec-errors.cddl, proofs-errors.cddl,
jlvm-errors.cddl): canonical maps led by a `kind`. For the boundary alone: nothing reads them back.
-/

namespace Jlvm.Crypto

namespace Wire

def hexDigit (n : Nat) : Char := if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)

def hex (bs : List UInt8) : String :=
  String.ofList (bs.flatMap fun b => [hexDigit (b.toNat / 16), hexDigit (b.toNat % 16)])

def nat (n : Nat) : Value := .int n

def kind (name : String) (fields : List (String × Value) := []) : Value :=
  Value.mapOf (("kind", .text name) :: fields)

def digest (d : Digest) : Value := .text (hex d.val)

end Wire

open Wire

def _root_.Jlvm.ValueKind.wire : ValueKind → Value
  | .null => .text "null"
  | .bool => .text "bool"
  | .int => .text "int"
  | .rational => .text "rational"
  | .text => .text "text"
  | .bytes => .text "bytes"
  | .array => .text "array"
  | .map => .text "map"

def _root_.Jlvm.Preview.wire (p : Preview) : Value := Value.mapOf [("head", .text p.head), ("length", nat p.length)]

def PathStep.wire : PathStep → Value
  | .key k => kind "Key" [("key", k.wire)]
  | .index i => kind "Index" [("index", nat i)]

/-- `integer-bound`: exact from -2^128 to 2^128 - 1, and by its sign and bit length past that. -/
def boundWire (n : Int) : Value :=
  if -2 ^ 128 ≤ n ∧ n < 2 ^ 128 then kind "Exact" [("value", .int n)]
  else kind "Wide" [("negative", .bool (n < 0)), ("bits", nat (natBits n.natAbs))]

def DecodeReason.wire : DecodeReason → Value
  | .expectedType expected actual =>
    kind "ExpectedType" [("expected", .arr (expected.map ValueKind.wire)), ("actual", actual.wire)]
  | .integerRange v lower upper =>
    kind "IntegerRange"
      [("negative", .bool v.negative), ("bits", nat v.bits), ("lower", boundWire lower), ("upper", boundWire upper)]
  | .arrayLength actual lower upper =>
    kind "ArrayLength" [("actual", nat actual), ("lower", nat lower), ("upper", nat upper)]
  | .missingKey k => kind "MissingKey" [("key", k.wire)]
  | .unknownKeys count first => kind "UnknownKeys" [("count", nat count), ("first", first.wire)]
  | .integerLiteral expected actual =>
    kind "IntegerLiteral"
      [("expected", boundWire expected), ("negative", .bool actual.negative), ("actualBits", nat actual.bits)]
  | .unknownTextAlternative actual => kind "UnknownTextAlternative" [("actual", actual.wire)]
  | .noMapAlternative keys => kind "NoMapAlternative" [("keys", nat keys)]
  | .unknownEnumInteger name v =>
    kind "UnknownEnumInteger" [("enumName", name.wire), ("negative", .bool v.negative), ("actualBits", nat v.bits)]
  | .overWeight limit => kind "OverWeight" [("limit", nat limit)]

/-- The first 16 steps of the path, and how many it has. -/
def DecodeRefusal.wire (r : DecodeRefusal) : Value :=
  kind "Decode"
    [("reason", r.reason.wire), ("path", .arr ((r.path.take 16).map PathStep.wire)), ("depth", nat r.path.length)]

/-- `hash-error`; every digest of these proofs is SHA-256's. -/
def InvalidLength.wire (e : InvalidLength) : Value :=
  kind "InvalidLength" [("algorithm", .text "SHA-256"), ("expected", nat 32), ("actual", nat e.actual)]

def ProofForm.wire : ProofForm → Value
  | .inclusion => .text "inclusion"
  | .consistency => .text "consistency"

def TreeHead.wire : TreeHead → Value
  | .head => .text "head"
  | .oldHead => .text "oldHead"
  | .newHead => .text "newHead"

def MerkleProofReason.wire : MerkleProofReason → Value
  | .pathTooShort p => kind "PathTooShort" [("proof", p.wire)]
  | .pathTooLong p => kind "PathTooLong" [("proof", p.wire)]
  | .emptyOldTree => kind "EmptyOldTree"
  | .equalSizes => kind "EqualSizes"
  | .emptyPath => kind "EmptyPath"

def MerkleSubject.wire : MerkleSubject → Value
  | .path i => kind "Path" [("index", nat i)]
  | .leafHash => kind "LeafHash"
  | .root => kind "Root"
  | .oldRoot => kind "OldRoot"
  | .newRoot => kind "NewRoot"

def MerkleEncodingReason.wire : MerkleEncodingReason → Value
  | .value cause => kind "Value" [("cause", cause.wire)]
  | .invalidDigest subject error => kind "InvalidDigest" [("subject", subject.wire), ("error", error.wire)]
  | .headSize which size =>
    kind "HeadSize" [("head", which.wire), ("negative", .bool size.negative), ("bits", nat size.bits)]

def rootMismatchWire (expected computed : Digest) : Value :=
  kind "RootMismatch" [("expected", digest expected), ("computed", digest computed)]

def tooLargeWire (limit : Nat) : Value := kind "TooLarge" [("limit", nat limit)]

def MerkleError.wire : MerkleError → Value
  | .indexOutOfRange index size => kind "IndexOutOfRange" [("index", nat index), ("size", nat size)]
  | .invalidSizes o n => kind "InvalidSizes" [("oldSize", nat o), ("newSize", nat n)]
  | .invalidProof reason => kind "InvalidProof" [("reason", reason.wire)]
  | .rootMismatch expected computed => rootMismatchWire expected computed
  | .encoding reason => kind "Encoding" [("reason", reason.wire)]
  | .tooLarge limit => tooLargeWire limit

def KeyMode.wire : KeyMode → Value
  | .fixed n => kind "Fixed" [("bytes", nat n)]
  | .variable n => kind "Variable" [("maxBytes", nat n)]

def TrieKeyReason.wire : TrieKeyReason → Value
  | .fixedLength n actual => kind "FixedLength" [("bytes", nat n), ("actual", nat actual)]
  | .variableLength n actual => kind "VariableLength" [("maxBytes", nat n), ("actual", nat actual)]
  | .fixedWidth n => kind "FixedWidth" [("maximum", nat n)]
  | .variableWidth n => kind "VariableWidth" [("maximum", nat n)]

def TrieProofReason.wire : TrieProofReason → Value
  | .leafEnd bit mode => kind "LeafEnd" [("bit", nat bit), ("mode", mode.wire)]
  | .branchValue bit mode => kind "BranchValue" [("bit", nat bit), ("mode", mode.wire)]
  | .branchDepth bit mode => kind "BranchDepth" [("bit", nat bit), ("mode", mode.wire)]

def TrieRecordField.wire : TrieRecordField → Value
  | .stubHash => .text "stubHash"
  | .leafValue => .text "leafValue"
  | .branchValue => .text "branchValue"

def TrieSubject.wire : TrieSubject → Value
  | .root => kind "Root"
  | .record i field => kind "Record" [("index", nat i), ("field", field.wire)]

def TrieEncodingReason.wire : TrieEncodingReason → Value
  | .value cause => kind "Value" [("cause", cause.wire)]
  | .invalidDigest subject error => kind "InvalidDigest" [("subject", subject.wire), ("error", error.wire)]
  | .segmentLength bits bytes => kind "SegmentLength" [("bits", nat bits), ("bytes", nat bytes)]
  | .segmentPadding => kind "SegmentPadding"
  | .branchChildren => kind "BranchChildren"
  | .unfinishedBranches => kind "UnfinishedBranches"
  | .trailingRecords => kind "TrailingRecords"
  | .nullEntryValue => kind "NullEntryValue"

def TrieQuery.wire : TrieQuery → Value
  | .key => .text "key"
  | .prefix => .text "prefix"
  | .range => .text "range"

def TrieError.wire : TrieError → Value
  | .invalidKey reason => kind "InvalidKey" [("reason", reason.wire)]
  | .invalidProof reason => kind "InvalidProof" [("reason", reason.wire)]
  | .rootMismatch expected computed => rootMismatchWire expected computed
  | .encoding reason => kind "Encoding" [("reason", reason.wire)]
  | .notCovered query => kind "NotCovered" [("query", query.wire)]
  | .tooLarge limit => tooLargeWire limit

def NonCanonical.wire (e : NonCanonical) : Value :=
  kind "NonCanonical" [("negative", .bool e.value.negative), ("bits", nat e.value.bits)]

def PoseidonMerkleError.wire : PoseidonMerkleError → Value
  | .position p siblings =>
    kind "Position" [("negative", .bool p.negative), ("positionBits", nat p.bits), ("depth", nat siblings)]
  | .depth d => kind "Depth" [("negative", .bool d.negative), ("depthBits", nat d.bits)]
  | .encoding cause => kind "Encoding" [("reason", kind "Value" [("cause", cause.wire)])]
  | .depthMismatch expected actual => kind "DepthMismatch" [("expected", nat expected), ("actual", nat actual)]

def _root_.Jlvm.ArgumentCount.wire : ArgumentCount → Value
  | .exactly n => kind "Exactly" [("count", nat n)]
  | .between lo hi => kind "Between" [("min", nat lo), ("max", nat hi)]
  | .atLeast lo => kind "AtLeast" [("min", nat lo)]

def Role.wire : Role → Value
  | .argument => kind "Argument"
  | .key => kind "Key"
  | .mode => kind "Mode"
  | .entries => kind "Entries"
  | .prefix => kind "Prefix"
  | .from => kind "From"
  | .until => kind "Until"
  | .root => kind "Root"
  | .leaf => kind "Leaf"
  | .rfc6962Leaf => kind "Rfc6962Leaf"
  | .headRoot which => kind "HeadRoot" [("head", which.wire)]
  | .index => kind "Index"
  | .siblings => kind "Siblings"
  | .depth => kind "Depth"
  | .input i => kind "Input" [("index", nat i)]
  | .sibling i => kind "Sibling" [("index", nat i)]

def TypeReason.wire : TypeReason → Value
  | .expected kinds actual role =>
    kind "Expected" [("expected", .arr (kinds.map ValueKind.wire)), ("actual", actual.wire), ("role", role.wire)]
  | .entry => kind "Entry"

def DomainReason.wire : DomainReason → Value
  | .merkleProfile => kind "MerkleProfile"
  | .trieModeShape => kind "TrieModeShape"
  | .trieMode reason => kind "TrieMode" [("reason", reason.wire)]

def Cause.wire : Cause → Value
  | .hash e => kind "Hash" [("error", e.wire)]
  | .merkle e => kind "Merkle" [("error", e.wire)]
  | .trie e => kind "Trie" [("error", e.wire)]
  | .poseidon e => kind "Poseidon" [("error", e.wire)]
  | .poseidonMerkle e => kind "PoseidonMerkle" [("error", e.wire)]

/-- `jlvm-error`, whose `op` is the operation's wire name. -/
def Refusal.wire (op : HashOp) (r : Refusal) : Value :=
  let error (name : String) (fields : List (String × Value)) := kind name (("op", .text op.op.wire) :: fields)
  match r with
  | .type reason => error "Type" [("reason", reason.wire)]
  | .arity expected actual => error "Arity" [("expected", expected.wire), ("actual", nat actual)]
  | .domain reason => error "Domain" [("reason", reason.wire)]
  | .crypto reason => match reason with
    | .refused role cause => error "Crypto" [("reason", kind "Refused" [("role", role.wire)]), ("cause", cause.wire)]
    | .byteWidth role expected actual =>
      error "Crypto"
        [("reason", kind "ByteWidth" [("role", role.wire), ("expected", nat expected), ("actual", nat actual)])]
    | .treeSize which => error "Crypto" [("reason", kind "TreeSize" [("head", which.wire)])]
    | .treeHead which => error "Crypto" [("reason", kind "TreeHead" [("head", which.wire)])]

end Jlvm.Crypto
