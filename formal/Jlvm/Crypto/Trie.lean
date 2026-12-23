import Jlvm.Crypto.Decode
import Jlvm.Crypto.Hash

/-
The binary Patricia trie's proofs (docs/specs/trie.md): decoding a partial trie, checking it against a mode and a root,
and answering lookups, prefixes and ranges from it.
-/

namespace Jlvm.Crypto.Trie

/-! ### Keys and modes (section 1) -/

/-- `TrieMaxFixedKeyBytes` and `TrieMaxVariableKeyBytes`. -/
def maxFixedKeyBytes : Nat := 1024
def maxVariableKeyBytes : Nat := 65535

def fixedMode (n : Int) : Except TrieKeyReason KeyMode :=
  if 1 ≤ n ∧ n ≤ maxFixedKeyBytes then .ok (.fixed n.toNat) else .error (.fixedWidth maxFixedKeyBytes)

def variableMode (n : Int) : Except TrieKeyReason KeyMode :=
  if 0 ≤ n ∧ n ≤ maxVariableKeyBytes then .ok (.variable n.toNat) else .error (.variableWidth maxVariableKeyBytes)

/-- A byte string's bits, most significant first: a key's path. -/
def bits (b : List UInt8) : List Bool :=
  b.flatMap fun x => [7, 6, 5, 4, 3, 2, 1, 0].map fun i => x.toNat.testBit i

/-- Bits as whole bytes, padded with zero bits (section 2). -/
def pack : List Bool → List UInt8
  | [] => []
  | b :: bs =>
    let byte := (List.range 8).foldl (fun n i => 2 * n + ((b :: bs)[i]?.getD false).toNat) 0
    UInt8.ofNat byte :: pack (bs.drop 7)
termination_by bs => bs.length
decreasing_by simp only [List.length_drop, List.length_cons]; omega

/-- A key's path, if the mode admits the key. -/
def keyPath (mode : KeyMode) (key : List UInt8) : Except TrieKeyReason (List Bool) :=
  match mode with
  | .fixed n => if key.length = n then .ok (bits key) else .error (.fixedLength n key.length)
  | .variable n => if key.length ≤ n then .ok (bits key) else .error (.variableLength n key.length)

/-! ### Partial tries (sections 2 and 4) -/

/-- A partial trie that is not empty. A branch with one child holds a value, so the branch invariant holds of every
`Node`: only decoding can meet a branch that breaks it. -/
inductive Node where
  | stub (hash : Digest)
  | leaf (segment : List Bool) (value : Digest)
  /-- A branch with a value and one child, after the bit `bit`. -/
  | one (segment : List Bool) (value : Digest) (bit : Bool) (child : Node)
  | two (segment : List Bool) (value : Option Digest) (left right : Node)

/-- A proof: `none` is the empty trie's, the empty array. -/
abbrev Proof := Option Node

/-! ### Hashing (section 3) -/

def valueTag : Digest := DomainTag.hash .sha256 ⟨"dilf4s/trie/value/v1", by decide⟩
def leafTag : Digest := DomainTag.hash .sha256 ⟨"dilf4s/trie/leaf/v1", by decide⟩
def branchTag : Digest := DomainTag.hash .sha256 ⟨"dilf4s/trie/branch/v1", by decide⟩
def emptyRoot : Digest := tagged .sha256 ⟨"dilf4s/trie/empty/v1", by decide⟩ []

def valueHash (b : List UInt8) : Digest := taggedFrom .sha256 valueTag b

def segmentValue (s : List Bool) : Value := Value.mapOf [("n", .int s.length), ("b", .bytes (pack s))]

def leafHash (segment : List Bool) (value : Digest) : Digest :=
  taggedFrom .sha256 leafTag (Cbor.encode (Value.mapOf [("s", segmentValue segment), ("v", .bytes value.val)]))

def branchHash (segment : List Bool) (value left right : Option Digest) : Digest :=
  let field (k : String) (d : Option Digest) := (d.map fun d => (k, Value.bytes d.val)).toList
  taggedFrom .sha256 branchTag (Cbor.encode
    (Value.mapOf ([("s", segmentValue segment)] ++ field "v" value ++ field "l" left ++ field "r" right)))

def Node.hash : Node → Digest
  | .stub h => h
  | .leaf s v => leafHash s v
  | .one s v false c => branchHash s v c.hash none
  | .one s v true c => branchHash s v none c.hash
  | .two s v l r => branchHash s v l.hash r.hash

def rootOf : Proof → Digest
  | none => emptyRoot
  | some n => n.hash

/-! ### Decoding (section 5) -/

/-- `trie-children`. -/
inductive Children where
  | left | right | both
  deriving DecidableEq, Repr

/-- A segment as its record gives it: its bit count and its bytes. -/
structure RawSegment where
  count : Nat
  bytes : List UInt8

/-- A node record of the schema's shape. -/
inductive Record where
  | stub (hash : List UInt8)
  | leaf (segment : RawSegment) (value : List UInt8)
  | branch (segment : RawSegment) (value : Option (List UInt8)) (children : Children)

def decodeSegment : Decoder RawSegment := fun v => do
  let es ← Decode.record ["n", "b"] v
  let count ← Decode.required es "n" (Decode.natUpTo (2 ^ 63 - 1))
  pure ⟨count.val, ← Decode.required es "b" Decode.bytes⟩

def decodeChildren : Decoder Children
  | .num q =>
    if q = 1 then .ok .left
    else if q = 2 then .ok .right
    else if q = 3 then .ok .both
    else if q.den = 1 then Decode.refuse (.unknownEnumInteger (.of "TrieChildren") (.of q.num))
    else Decode.mismatch .int (.num q)
  | v => Decode.mismatch .int v

/-- A record is the alternative its keys fit: exactly `h`, exactly `s` and `v`, or `s` and `c` with an optional `v`. -/
def decodeRecord : Decoder Record
  | .map es => do
    let has (k : String) : Bool := (Value.lookup es k).isSome
    let only (ks : List String) : Bool := es.all fun e => ks.contains e.1
    if has "h" && only ["h"] then
      .stub <$> Decode.required es "h" Decode.bytes
    else if has "s" && has "v" && only ["s", "v"] then
      let segment ← Decode.required es "s" decodeSegment
      pure (.leaf segment (← Decode.required es "v" Decode.bytes))
    else if has "s" && has "c" && only ["s", "v", "c"] then
      let segment ← Decode.required es "s" decodeSegment
      let value ← Decode.optional es "v" Decode.bytes
      pure (.branch segment value (← Decode.required es "c" decodeChildren))
    else Decode.refuse (.noMapAlternative es.length)
  | v => Decode.mismatch .map v

/-- A segment's bits: its bytes are as many as its bits need, and the bits past them are zero. -/
def segment (s : RawSegment) : Except TrieEncodingReason (List Bool) :=
  if s.bytes.length ≠ (s.count + 7) / 8 then .error (.segmentLength s.count s.bytes.length)
  else
    let all := bits s.bytes
    if (all.drop s.count).any id then .error .segmentPadding else .ok (all.take s.count)

def recordDigest (index : Nat) (field : TrieRecordField) (b : List UInt8) : Except TrieEncodingReason Digest :=
  (digestOf b).mapError (.invalidDigest (.record index field))

/-- The node whose record comes next, the `index`th in pre-order, and the records after its subtree. Each record is
checked as it is reached: its segment, its digests, then a branch's invariant. -/
def subtree (index : Nat) (records : List Record) :
    Except TrieEncodingReason (Node × Nat × { rest : List Record // rest.length < records.length }) :=
  match records with
  | [] => .error .unfinishedBranches
  | .stub h :: rest => do
    let h ← recordDigest index .stubHash h
    pure (.stub h, index + 1, ⟨rest, by simp⟩)
  | .leaf s v :: rest => do
    let s ← segment s
    let v ← recordDigest index .leafValue v
    pure (.leaf s v, index + 1, ⟨rest, by simp⟩)
  | .branch s v c :: rest => do
    let s ← segment s
    let v ← v.mapM (recordDigest index .branchValue)
    let one (value : Digest) (bit : Bool) := do
      let (child, next, ⟨after, h⟩) ← subtree (index + 1) rest
      pure (.one s value bit child, next, ⟨after, by simp only [List.length_cons]; omega⟩)
    match c, v with
    | .left, some value => one value false
    | .right, some value => one value true
    | .left, none | .right, none => throw .branchChildren
    | .both, _ =>
      let (left, next, ⟨after, h⟩) ← subtree (index + 1) rest
      let (right, next, ⟨last, h'⟩) ← subtree next after
      pure (.two s v left right, next, ⟨last, by simp only [List.length_cons]; omega⟩)
termination_by records.length

/-- The records' shapes first, all of them; then the nodes in pre-order; then nothing after the root's subtree. -/
def decodeProof (v : Weighed) : Except TrieError Proof := do
  let records ← (Decode.proof (Decode.array decodeRecord) v).mapError (.encoding ∘ .value)
  match records with
  | [] => pure none
  | r :: rs =>
    let (node, _, ⟨after, _⟩) ← (subtree 0 (r :: rs)).mapError .encoding
    if after.isEmpty then pure (some node) else throw (.encoding .trailingRecords)

/-! ### Verification (section 4) -/

/-- Whether a key of the mode may end at a bit. -/
def endsKey (mode : KeyMode) (bit : Nat) : Bool :=
  match mode with
  | .fixed n => bit = 8 * n
  | .variable n => bit % 8 = 0 && bit ≤ 8 * n

/-- Whether a branch may hold a value where its segment ends. -/
def endsBranchValue (mode : KeyMode) (bit : Nat) : Bool :=
  match mode with
  | .fixed _ => false
  | .variable _ => endsKey mode bit

/-- The bits of the mode's longest key. -/
def maxBits : KeyMode → Nat
  | .fixed n => 8 * n
  | .variable n => 8 * n

/-- A branch's own rules: its value, then the bit it leaves for a child. -/
def checkBranch (mode : KeyMode) (bit : Nat) (hasValue : Bool) : Except TrieProofReason Unit :=
  if hasValue && !endsBranchValue mode bit then .error (.branchValue (min bit satMax) mode)
  else if bit ≥ maxBits mode then .error (.branchDepth (min bit satMax) mode)
  else .ok ()

/-- The mode's rules, in pre-order; `start` is the bit where the node's segment starts. -/
def Node.checkMode (mode : KeyMode) (start : Nat) : Node → Except TrieProofReason Unit
  | .stub _ => .ok ()
  | .leaf s _ =>
    let bit := start + s.length
    if endsKey mode bit then .ok () else .error (.leafEnd (min bit satMax) mode)
  | .one s _ _ child => do
    checkBranch mode (start + s.length) true
    child.checkMode mode (start + s.length + 1)
  | .two s v left right => do
    checkBranch mode (start + s.length) v.isSome
    left.checkMode mode (start + s.length + 1)
    right.checkMode mode (start + s.length + 1)

/-- The proof's structure against the mode, then its hash against the root: nothing is hashed before the whole
structure has passed. -/
def verify (mode : KeyMode) (root : Digest) (proof : Proof) : Except TrieError Unit := do
  match proof with
  | none => pure ()
  | some n => (n.checkMode mode 0).mapError .invalidProof
  let computed := rootOf proof
  if computed = root then pure () else throw (.rootMismatch root computed)

/-! ### Answers from a verified proof (section 4) -/

inductive Answer where
  | present (value : Digest)
  | absent
  | notCovered
  deriving DecidableEq, Repr

/-- What is left of a path after a segment, if it starts with it. -/
def after : (segment path : List Bool) → Option (List Bool)
  | [], path => some path
  | _ :: _, [] => none
  | s :: ss, p :: ps => if s = p then after ss ps else none

def Node.lookup : Node → List Bool → Answer
  | .stub _, _ => .notCovered
  | .leaf s v, path =>
    match after s path with
    | some [] => .present v
    | some (_ :: _) | none => .absent
  | .one s v bit child, path =>
    match after s path with
    | none => .absent
    | some [] => .present v
    | some (b :: rest) => if b = bit then child.lookup rest else .absent
  | .two s v left right, path =>
    match after s path with
    | none => .absent
    | some [] => match v with
      | some v => .present v
      | none => .absent
    | some (b :: rest) => if b then right.lookup rest else left.lookup rest

def lookup : Proof → List Bool → Answer
  | none, _ => .absent
  | some n, path => n.lookup path

/-- A listing: each key's path and its value's hash, in key order. -/
abbrev Listing := List (List Bool × Digest)

/-- Bitwise lexicographic order, a proper prefix before its extensions. -/
def pathLt : List Bool → List Bool → Bool
  | _, [] => false
  | [], _ :: _ => true
  | a :: as, b :: bs => if a = b then pathLt as bs else b

/-- What a query asks for: which subtrees it must see expanded, by the path that starts all their keys, and which keys
it lists. -/
structure Query where
  meets : List Bool → Bool
  lists : List Bool → Bool

/-- The entries a query lists below a node whose path so far is `path`: `none` when a stub hides a subtree it meets.
A subtree the query does not meet holds no key it lists, and is not entered. -/
def Node.list (q : Query) (path : List Bool) (node : Node) : Option Listing :=
  if !q.meets path then some []
  else
    let entry (key : List Bool) (value : Digest) : Listing := if q.lists key then [(key, value)] else []
    match node with
    | .stub _ => none
    | .leaf s v => some (entry (path ++ s) v)
    | .one s v bit child => do
      let key := path ++ s
      pure (entry key v ++ (← child.list q (key ++ [bit])))
    | .two s v left right => do
      let key := path ++ s
      let below ← left.list q (key ++ [false])
      let above ← right.list q (key ++ [true])
      pure ((v.map (entry key)).getD [] ++ below ++ above)

def list (q : Query) : Proof → Option Listing
  | none => some []
  | some n => n.list q []

/-- The keys that start with a prefix. A subtree holds one only if its path and the prefix agree as far as both go. -/
def prefixQuery (p : List Bool) : Query where
  meets path := path.isPrefixOf p || p.isPrefixOf path
  lists key := p.isPrefixOf key

/-- The keys in `[from, until)`. A subtree is skipped only when it lies wholly below `from` or wholly above `until`,
each bound read alone. -/
def rangeQuery (lower : List Bool) (upper : Option (List Bool)) : Query where
  meets path := !(pathLt path lower && !path.isPrefixOf lower) && upper.all (pathLt path ·)
  lists key := !pathLt key lower && upper.all (pathLt key ·)

/-! ### The operations' checks, their arguments already read -/

/-- Claimed values over the proof weight together, refused before any is hashed and before the proof is decoded. -/
def checkClaims (values : List Weighed) : Except TrieError Unit :=
  if Weighed.total values > maxProofWeight then .error (.tooLarge maxProofWeight) else .ok ()

/-- A proof decoded and checked: `none` for a well-formed proof of another trie. -/
def verified (mode : KeyMode) (root : Digest) (proof : Weighed) : Except TrieError (Option Proof) := do
  let proof ← decodeProof proof
  match verify mode root proof with
  | .ok () => pure (some proof)
  | .error e => match e with
    | .rootMismatch _ _ => pure none
    | .invalidKey _ | .invalidProof _ | .encoding _ | .notCovered _ | .tooLarge _ => throw e

/-- Whether the key at `path` has the claimed value, or no value when none is claimed. -/
def keyHolds (mode : KeyMode) (root : Digest) (path : List Bool) (claim : Option Weighed) (proof : Weighed) :
    Except TrieError Bool := do
  checkClaims claim.toList
  match ← verified mode root proof with
  | none => pure false
  | some p => match lookup p path, claim with
    | .notCovered, _ => throw (.notCovered .key)
    | .absent, none => pure true
    | .absent, some _ => pure false
    | .present _, none => pure false
    | .present h, some v => pure (h = valueHash (commit v.value))

/-- Whether the claimed entries are exactly those the query lists. A stub the query meets is a refusal, whatever the
claim. -/
def listingHolds (mode : KeyMode) (root : Digest) (kind : TrieQuery) (q : Query) (claim : List (List Bool × Weighed))
    (proof : Weighed) : Except TrieError Bool := do
  checkClaims (claim.map (·.2))
  match ← verified mode root proof with
  | none => pure false
  | some p => match list q p with
    | none => throw (.notCovered kind)
    | some listing => pure (listing = claim.map fun (path, v) => (path, valueHash (commit v.value)))

def prefixHolds (mode : KeyMode) (root : Digest) (p : List UInt8) :=
  listingHolds mode root .prefix (prefixQuery (bits p))

def rangeHolds (mode : KeyMode) (root : Digest) (lower : List UInt8) (upper : Option (List UInt8)) :=
  listingHolds mode root .range (rangeQuery (bits lower) (upper.map bits))

/-! ### The library's entry points, over raw arguments (conformance.md section 6) -/

def argumentRoot (b : List UInt8) : Except TrieError Digest :=
  (digestOf b).mapError (.encoding ∘ .invalidDigest .root)

def argumentKey (mode : KeyMode) (key : List UInt8) : Except TrieError (List Bool) :=
  (keyPath mode key).mapError .invalidKey

/-- Claimed entries, in order: each one's null value, then its key. -/
def argumentEntries (mode : KeyMode) (entries : List (List UInt8 × Weighed)) :
    Except TrieError (List (List Bool × Weighed)) :=
  entries.mapM fun (k, v) => do
    if v.value.isNull then throw (.encoding .nullEntryValue)
    pure (← argumentKey mode k, v)

/-- `trie-lookup`: a proof checked, then a key looked up in it, so the key's own check comes after the proof's. -/
def checkLookup (mode : KeyMode) (root key : List UInt8) (proof : Weighed) : Except TrieError Answer := do
  let root ← argumentRoot root
  let proof ← decodeProof proof
  verify mode root proof
  match lookup proof (← argumentKey mode key) with
  | .notCovered => throw (.notCovered .key)
  | answer => pure answer

/-- `trie-verify`. -/
def checkVerify (mode : KeyMode) (root key : List UInt8) (claim : Option Weighed) (proof : Weighed) :
    Except TrieError Bool := do
  let root ← argumentRoot root
  keyHolds mode root (← argumentKey mode key) claim proof

/-- `trie-prefix-verify`. -/
def checkPrefix (mode : KeyMode) (root p : List UInt8) (entries : List (List UInt8 × Weighed)) (proof : Weighed) :
    Except TrieError Bool := do
  let root ← argumentRoot root
  prefixHolds mode root p (← argumentEntries mode entries) proof

/-- `trie-range-verify`. -/
def checkRange (mode : KeyMode) (root lower : List UInt8) (upper : Option (List UInt8))
    (entries : List (List UInt8 × Weighed)) (proof : Weighed) : Except TrieError Bool := do
  let root ← argumentRoot root
  rangeHolds mode root lower upper (← argumentEntries mode entries) proof

end Jlvm.Crypto.Trie
