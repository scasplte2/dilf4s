import Jlvm.Crypto.Axioms
import Jlvm.Crypto.CurveWire
import Jlvm.Crypto.Wire

/-
Runs the hash functions, the proof verifiers and the curve operations (Jlvm/Crypto) against published test values and the
shared vectors: every row whose arguments can be read without evaluating a program, each expected value and each refusal
compared whole. The rows left out are counted, and named where a file mixes them in, exactly.
-/

open Jlvm Jlvm.Crypto Jlvm.Json

/-! ### Reading rows -/

/-- Why a check fails. -/
inductive Failure where
  | unreadableRow
  /-- A row's bytes that are not canonical CBOR, or its text that is not JSON. -/
  | cbor (cause : Cbor.Error)
  | json (cause : Json.Error)
  | digest (cause : InvalidLength)
  | tag (cause : InvalidDomainTag)
  /-- A fixture's proof that its own mode and root refuse, or its key that its mode does. -/
  | trie (cause : TrieError)
  | trieKey (cause : TrieKeyReason)
  | unequal (got want : Value)
  /-- An outcome other than the one its rule states. -/
  | otherOutcome

/-- What a row holds, or why it cannot be read. -/
abbrev Read := Except Failure

instance : MonadLift Option Read where
  monadLift r := r.elim (.error .unreadableRow) .ok

def field (j : Json) (k : String) : Option Json :=
  match j with
  | .obj fs => fs.lookup k
  | _ => none

def text (j : Json) (k : String) : Option String :=
  match field j k with
  | some (.str s) => some s
  | _ => none

def int (j : Json) (k : String) : Option Int :=
  match field j k with
  | some (.num q) => if q.den = 1 then some q.num else none
  | _ => none

def nat (j : Json) (k : String) : Option Nat := do
  let n ← int j k
  if n ≥ 0 then some n.toNat else none

def rows (j : Json) (k : String) : Option (List Json) :=
  match field j k with
  | some (.arr xs) => some xs
  | _ => none

/-- A field that may be absent, read when it is there. -/
def fieldIf {α : Type} {m : Type → Type} [Monad m] (j : Json) (k : String) (read : Json → m α) : m (Option α) :=
  match field j k with
  | none => pure none
  | some x => some <$> read x

def fromHex (s : String) : Option (List UInt8) :=
  let rec go : List Char → List UInt8 → Option (List UInt8)
    | [], acc => some acc.reverse
    | a :: b :: rest, acc =>
      match hexVal a, hexVal b with
      | some x, some y => go rest (UInt8.ofNat (x * 16 + y) :: acc)
      | _, _ => none
    | [_], _ => none
  go s.toList []

def hexOf : Json → Option (List UInt8)
  | .str s => fromHex s
  | _ => none

def bytes (j : Json) (k : String) : Option (List UInt8) := (field j k).bind hexOf

def decimal : Json → Option Nat
  | .str s => s.toNat?
  | _ => none

def cbor (b : List UInt8) : Read Value := (Cbor.decode b).mapError .cbor

def digest (j : Json) (k : String) : Read Digest := do (digestOf (← bytes j k)).mapError .digest

def domainTag (s : String) : Read DomainTag := (DomainTag.parse s).mapError .tag

def element (n : Nat) : Option Poseidon.Fr := if h : n < Poseidon.modulus then some ⟨n, h⟩ else none

/-! ### Values built with shared parts -/

mutual
/-- `template` with every text `$` replaced by the value so far, its weight kept beside it. -/
def fill (hole : Weighed) : Value → Weighed
  | .text s => if s = "$" then hole else .of (.text s)
  | .arr xs => .arr (fillList hole xs)
  | .map es => .map (fillEntries hole es)
  | v => .of v
def fillList (hole : Weighed) : List Value → List Weighed
  | [] => []
  | x :: xs => fill hole x :: fillList hole xs
def fillEntries (hole : Weighed) : List (String × Value) → List (String × Weighed)
  | [] => []
  | (k, x) :: es => (k, fill hole x) :: fillEntries hole es
end

/-- A `built-value`: a leaf, then its steps in order. -/
def built (j : Json) : Read Weighed := do
  let leaf ← cbor (← bytes j "leaf")
  let steps ← fieldIf (m := Read) j "steps" fun | .arr xs => pure xs | _ => throw .unreadableRow
  (steps.getD []).foldlM (init := Weighed.of leaf) fun v step => do
    match field step "copies" with
    | some _ => pure (.arr (List.replicate (← nat step "copies") v))
    | none =>
      let template ← cbor (← bytes step "template")
      pure (Nat.fold (← nat step "times") (fun _ _ v => fill v template) v)

/-! ### Comparing -/

def Failure.render : Failure → String
  | .unreadableRow => "unreadable row"
  | .cbor cause => s!"not canonical CBOR: {cause.name}"
  | .json cause => s!"not JSON: {cause.name}"
  | .digest cause => s!"{cause.actual} bytes for a digest"
  | .tag cause => s!"no domain tag: {repr cause}"
  | .trie cause => s!"a refused trie proof: {repr cause}"
  | .trieKey cause => s!"a refused trie key: {repr cause}"
  | .unequal got want => s!"got {Wire.hex (Cbor.encode got)}, want {Wire.hex (Cbor.encode want)}"
  | .otherOutcome => "another outcome than the one stated"

structure Check where
  name : String
  failure : Option Failure

/-- What a row gave and what it should have. -/
def compare (name : String) (result : Read (Value × Value)) : Check where
  name
  failure := match result with
    | .error e => some e
    | .ok (got, want) => if got = want then none else some (.unequal got want)

def compareDigest (name : String) (result : Read (Digest × Digest)) : Check :=
  compare name (result.map fun (got, want) => (Wire.digest got, Wire.digest want))

/-- Prints a group's result; it passes when every check does and there are exactly `expected` of them. -/
def report (group : String) (expected : Nat) (checks : List Check) : IO Bool := do
  let failures := checks.filterMap fun c => c.failure.map (c.name, ·)
  IO.println s!"{group}: {checks.length} checks, {checks.length - failures.length} pass, {failures.length} fail"
  for (name, f) in failures.take 20 do IO.println s!"  FAIL {name}: {f.render}"
  if checks.length ≠ expected then IO.println s!"  FAIL count: got {checks.length}, want {expected}"
  pure (failures.isEmpty && checks.length = expected)

def exactly (label : String) (got want : Nat) : IO Bool := do
  if got ≠ want then IO.println s!"  FAIL {label}: got {got}, want {want}"
  pure (got = want)

/-- A set of names, or of what else tells its members apart, reported and matched exactly, in file order. -/
def exactNames {α : Type} [DecidableEq α] [Repr α] (label : String) (got want : List α) : IO Bool := do
  IO.println s!"  {label}: {got.length}"
  if got ≠ want then IO.println s!"  FAIL {label}: got {repr got}"
  pure (got = want)

/-- Why a vector file cannot be read. -/
inductive FileError where
  | file (path : String) (cause : IO.Error)
  | json (path : String) (cause : Json.Error)

def FileError.render : FileError → String
  | .file path cause => s!"{path}: {cause}"
  | .json path cause => s!"{path}: {cause.name}"

/-- A group of checks: whether they all pass, or the file that stopped it. -/
abbrev Run := ExceptT FileError IO

def readFile (path : String) : Run Json := do
  match ← (IO.FS.readFile path).toBaseIO with
  | .error e => throw (.file path e)
  | .ok text => match Json.parse text with
    | .ok j => pure j
    | .error e => throw (.json path e)

/-! ### Published values -/

def algorithms : List Algorithm := [.sha256, .sha3_256, .keccak256, .blake2b256]

/-- `hash-algorithm`: a function defined here, or one of the three with 64-byte digests, which are not. -/
inductive NamedAlgorithm where
  | here (algorithm : Algorithm)
  | wide

def NamedAlgorithm.named : String → Option NamedAlgorithm
  | "SHA-256" => some (.here .sha256)
  | "SHA3-256" => some (.here .sha3_256)
  | "Keccak-256" => some (.here .keccak256)
  | "BLAKE2b-256" => some (.here .blake2b256)
  | "SHA-512" | "SHA3-512" | "BLAKE2b-512" => some .wide
  | _ => none

/-- The messages of NIST's and the Keccak team's examples: empty, 24, 448 and 896 bits, and a million letters. -/
def exampleMessages : List (List UInt8) :=
  ["", "abc", "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq",
   "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"
  ].map (·.toUTF8.toList) ++ [List.replicate 1000000 0x61]

/-- Every message of 0 to 300 bytes, so every length around two block boundaries of each function, as one digest: the
digest of their digests in order. Byte `i` of a message is `i` modulo 251. -/
def everyLength (a : Algorithm) : Digest :=
  let message := (List.range 300).map fun i => UInt8.ofNat (i % 251)
  a.hash ((List.range 301).flatMap fun n => (a.hash (message.take n)).val)

/-- The examples' digests, then `everyLength`'s. SHA-256's and SHA3-256's examples are NIST's, Keccak-256's the Keccak
team's; RFC 7693 gives none for a 32-byte BLAKE2b. BLAKE2b's and every `everyLength` value were computed with
`@noble/hashes`, and all but Keccak-256's again with Python's `hashlib`. -/
def published : Algorithm → List String
  | .sha256 => [
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1",
    "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1",
    "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0",
    "b90e35153500e9a471591550ee25a954527c6b4448afff95f7949a2ca93300ce"]
  | .sha3_256 => [
    "a7ffc6f8bf1ed76651c14756a061d662f580ff4de43b49fa82d80a4b80f8434a",
    "3a985da74fe225b2045c172d6bd390bd855f086e3e9d525b46bfe24511431532",
    "41c0dba2a9d6240849100376a8235e2c82e1b9998a999e21db32dd97496d3376",
    "916f6061fe879741ca6469b43971dfdb28b1a32dc36cb3254e812be27aad1d18",
    "5c8875ae474a3634ba4fd55ec85bffd661f32aca75c6d699d0cdcb6c115891c1",
    "d4daa4ebbd2c645f86ba95b6e1826396ad89974ff4cd6581c57e362b4464286a"]
  | .keccak256 => [
    "c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470",
    "4e03657aea45a94fc7d47ba826c8d667c0d1e6e33a64a036ec44f58fa12d6c45",
    "45d3b367a6904e6e8d502ee04999a7c27647f91fa845d456525fd352ae3d7371",
    "f519747ed599024f3882238e5ab43960132572b7345fbeb9a90769dafd21ad67",
    "fadae6b49f129bbb812be8407b7b2894f34aecf6dbd1f9b0f0c7e9853098fc96",
    "4ac8a3b6d9ae989d0806e1dc0dca107b1b963d4123c8eefa4743ee2e4db1af28"]
  | .blake2b256 => [
    "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8",
    "bddd813c634239723171ef3fee98579b94964e3bb1cb3e427262c8c068d52319",
    "5f7a93da9c5621583f22e49e8e91a40cbba37536622235a380f434b9f68e49c4",
    "90a0bcf5e5a67ac1578c2754617994cfc248109275a809a0721feebd1e918738",
    "0741850f36cba4259628355d1073e24ddb9ca0e1bfac36fd39ae5dc2101e23a4",
    "2db48ecb8ff599010ec8327a3e0dc9e6e0ef71a7106acaeb81d1795587c31ab3"]

def checkPublished : Run Bool := do
  let checks := algorithms.flatMap fun a =>
    let got := exampleMessages.map a.hash ++ [everyLength a]
    let want := published a
    if got.length ≠ want.length then [compare s!"{repr a}" (throw .unreadableRow)]
    else (got.zip want).zipIdx.map fun ((got, want), i) =>
      compareDigest s!"{repr a} {i}" do pure (got, ← (digestOf (← fromHex want)).mapError .digest)
  let hashes ← report "published digests" 24 checks
  let usable := [Poseidon.params2, Poseidon.params3, Poseidon.params4, Poseidon.params5].map fun p =>
    compare s!"Poseidon width {p.width}" (pure (.bool p.usable, .bool true))
  let constants ← report "Poseidon constants usable" 4 usable
  pure (hashes && constants)

/-! ### Rules the vectors do not pin -/

instance {ε α : Type} [BEq ε] [BEq α] : BEq (Except ε α) where
  beq
    | .ok a, .ok b => a == b
    | .error a, .error b => a == b
    | .ok _, .error _ | .error _, .ok _ => false

/-- An outcome against the one a rule states. -/
def states {α : Type} [BEq α] (name : String) (got want : α) : Check :=
  ⟨name, if got == want then none else some .otherOutcome⟩

/-- Rules of the specs that no row of the shared vectors tells from a likely mistake, each stated with its outcome. -/
def checkRules : Run Bool := do
  let zeros : Digest := ⟨List.replicate 32 0, by decide⟩
  let ones : Digest := ⟨List.replicate 32 1, by decide⟩
  let hashing := Merkle.Profile.tagged
  let two := hashing.node zeros ones
  let consistency (o n : Digest) (oldSize newSize : Nat) (path : List Digest) (inOrder : oldSize ≤ newSize := by decide)
      (bounded : newSize ≤ Merkle.maxTreeIndex := by decide) :=
    Merkle.verifyConsistency hashing o n { oldSize, newSize, path, inOrder, bounded }
  let bad := Weighed.of .null
  let bytes (d : Digest) := Weighed.of (.bytes d.val)
  let int (n : Int) := Weighed.of (.int n)
  let words (n : Nat) := Weighed.of (.arr (List.replicate n (.bytes zeros.val)))
  let head := Weighed.of (Value.mapOf [("root", .bytes zeros.val), ("size", .int 1)])
  let fixed (n : Int) := Weighed.of (Value.mapOf [("fixed", .int n)])
  let heavy := Weighed.of (.bytes (List.replicate maxProofWeight 0))
  let poseidonMerkle (role : Role) (e : PoseidonMerkleError) := Refusal.crypto (.refused role (.poseidonMerkle e))
  let template := Value.mapOf [("k", .text "$")]
  let tag : DomainTag := ⟨"dilf4s/vectors/canonical/v1", by decide⟩
  let none0 : TooLarge := ⟨0⟩
  report "rules the vectors do not pin" 29 [
    -- conformance.md section 4: a negative limit is 0
    states "null encoded within -1" (encodeWithin bad (-1)) (.error none0),
    states "null committed within -1" (commitWithin bad (-1)) (.error none0),
    states "null hashed within -1" (contentHashWithin .sha256 tag bad (-1)) (.error none0),
    -- hash-errors.cddl: a refused tag by its first 32 code points and its length
    states "a tag of 40 capitals" ((DomainTag.parse (String.ofList (List.replicate 40 'A'))).map (·.text))
      (.error ⟨⟨String.ofList (List.replicate 32 'A'), 40⟩⟩),
    states "a tag of 33 letters of two bytes" ((DomainTag.parse (String.ofList (List.replicate 33 'é'))).map (·.text))
      (.error ⟨⟨String.ofList (List.replicate 32 'é'), 66⟩⟩),
    -- conformance.md section 6: trie-lookup checks its proof before the key, trie-verify the key before the proof
    states "trie-lookup: a short key and a proof that is no array" (Trie.checkLookup (.fixed 1) zeros.val [] bad)
      (.error (.encoding (.value { reason := .expectedType [.array] .null }))),
    states "trie-lookup: a short key and an empty proof of another root" (Trie.checkLookup (.fixed 1) ones.val []
        (Weighed.of (.arr [])))
      (.error (.rootMismatch ones Trie.emptyRoot)),
    states "trie-verify: a short key and a proof that is no array" (Trie.checkVerify (.fixed 1) zeros.val [] none bad)
      (.error (.invalidKey (.fixedLength 1 0))),
    -- canonical-encoding.md section 1: a map holds no null
    states "a null leaf in a map's template" (fill bad template).value (.map []),
    states "its weight" (fill bad template).weight 1,
    -- proofs-errors.cddl: a consistency proof between different sizes with no path, a perfect old tree's too
    states "sizes 1 to 2 with no path" (consistency zeros ones 1 2 []) (.error (.invalidProof .emptyPath)),
    states "sizes 3 to 4 with no path" (consistency zeros ones 3 4 []) (.error (.invalidProof .emptyPath)),
    -- merkle.md section 3
    states "size 0 with its empty root" (consistency hashing.empty ones 0 2 []) (.ok ()),
    states "size 0 with another old root" (consistency zeros ones 0 2 []) (.error (.invalidProof .emptyOldTree)),
    states "equal sizes with a path" (consistency zeros zeros 2 2 [ones]) (.error (.invalidProof .equalSizes)),
    states "a consistency path past the root" (consistency ones ones 1 2 [ones, zeros])
      (.error (.invalidProof (.pathTooLong .consistency))),
    states "an old and a new root, both wrong: the old one first"
      (consistency zeros zeros 3 4 [zeros, ones, two])
      (.error (.rootMismatch zeros (hashing.node two zeros))),
    -- jlvm.md section 6 and conformance.md section 5: a claim's weight before the proof is decoded
    states "a claim over the weight and a proof that is no record" (Merkle.inclusionHolds zeros 1 (.value heavy) bad)
      (.error (.tooLarge maxProofWeight)),
    -- trie.md section 4: fixed mode has no branch values, and a branch ends above the key's last bit
    states "a branch with a value at the end of a fixed key"
      ((Trie.Node.one (List.replicate 8 false) zeros false (.stub ones)).checkMode (.fixed 1) 0)
      (.error (.branchValue 8 (.fixed 1))),
    -- zk.md section 4
    states "a Poseidon Merkle depth of 0" (PoseidonMerkle.verify 0 0 ⟨[], 0⟩ 0) (.error (.depth (.of 0))),
    states "a Poseidon Merkle depth of 257" (PoseidonMerkle.verify 0 0 ⟨[], 0⟩ 257) (.error (.depth (.of 257))),
    states "a build at depth 4 with a position of 16" (PoseidonMerkle.build 4 [(15, 1), (16, 1)])
      (.error (.position (.of 16) 4)),
    -- jlvm.md section 6: one to four elements, as arguments or as one array
    states "poseidon: one empty array" (HashOp.poseidon.run [Weighed.of (.arr [])]) (.error (.arity (.between 1 4) 0)),
    states "poseidon: one array of five" (HashOp.poseidon.run [words 5]) (.error (.arity (.between 1 4) 5)),
    -- jlvm.md section 6: pmt_verify's number of siblings, then its index
    states "pmt_verify: too few siblings and an index past the depth"
      (HashOp.pmtVerify.run [bytes zeros, bytes zeros, int 4, words 1, int 2])
      (.error (poseidonMerkle .siblings (.depthMismatch 2 1))),
    -- jlvm.md section 6: three or four arguments
    states "merkle_verify: five arguments" (HashOp.merkleVerify.run [head, bad, bad, bad, bad])
      (.error (.arity (.between 3 4) 5)),
    -- conformance.md section 5: the caller's arguments in order; the profile decides what a leaf may be
    states "merkle_verify: an unknown profile and a leaf that is not bytes" (HashOp.merkleVerify.run [head, bad, bad, bad])
      (.error (.domain .merkleProfile)),
    states "trie_prefix_verify: a prefix that is not bytes and entries that are no array"
      (HashOp.triePrefixVerify.run [fixed 1, bytes zeros, bad, bad, bad])
      (.error (.type (.expected [.bytes] .null .prefix))),
    -- jlvm-errors.cddl: a width outside the trie's range, however wide the integer
    states "trie_verify: a fixed width of 2^31" (HashOp.trieVerify.run [fixed (2 ^ 31), bad, bad, bad, bad])
      (.error (.domain (.trieMode (.fixedWidth 1024))))]

/-! ### canonical_encoding_v4.json: digests, tagged hashes and content hashes -/

def outcome {ε α : Type} (refusal : ε → Value) (value : α → Value) : Except ε α → Value
  | .ok x => Value.mapOf [("value", value x)]
  | .error e => Value.mapOf [("error", refusal e)]

/-- The value a row's own field should give, in `outcome`'s form. -/
def wanted (key : String) (v : Value) : Value := Value.mapOf [(key, v)]

def accepted (_ : Unit) : Value := .text "accepted"

/-- What a value over a limit is refused with. -/
def withinOutcome : Except TooLarge (List UInt8) → Value := outcome (fun e => tooLargeWire e.limit) .bytes

/-- The outcome of a row that writes a value within a limit: the bytes under `key`, or the refusal. -/
def withinWanted (r : Json) (key : String) : Read Value := do
  match ← field r "outcome" with
  | .str "accepted" => (wanted "value" ∘ .bytes) <$> bytes r key
  | o => (wanted "error" ∘ Json.toCanonical) <$> field o "encodeError"

/-- The value of a row that writes one within a limit, with the shared parts its steps build. -/
def withinValue (r : Json) : Read Weighed := do
  built (.obj (("leaf", ← field r "value") :: ((field r "steps").toList.map ("steps", ·))))

/-- `limit-vector`'s encodings: those of canonical CBOR, and the JSON rendering, which these modules do not define. -/
inductive LimitEncoding where
  | cbor | contentHash | json
  deriving DecidableEq

def LimitEncoding.named : String → Option LimitEncoding
  | "cbor" => some .cbor
  | "contentHash" => some .contentHash
  | "json" => some .json
  | _ => none

def checkHashing (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/canonical_encoding_v4.json"
  let named (key : String) := ((rows file key).getD []).map fun r => (r, (text r "algorithm").bind NamedAlgorithm.named)
  let digests (key : String) (hash : Algorithm → Json → Read Digest) : List Check :=
    (named key).filterMap fun (r, a) => match a with
      | none => some (compareDigest key (throw .unreadableRow))
      | some .wide => none
      | some (.here a) => some <| compareDigest key do pure (← hash a r, ← digest r "digest")
  let wide (key : String) : Nat := ((named key).filter fun (_, a) => match a with
    | some .wide => true
    | some (.here _) | none => false).length
  let a ← report "canonical_encoding_v4.json digests" 12 <| digests "digests" fun a r => do
    pure (a.hash (← bytes r "message"))
  let b ← report "canonical_encoding_v4.json taggedHash" 12 <| digests "taggedHash" fun a r => do
    pure (tagged a (← domainTag (← text r "tag")) (← bytes r "message"))
  let c ← exactly "digests of the 64-byte functions" (wide "digests") 9
  let d ← exactly "tagged hashes of the 64-byte functions" (wide "taggedHash") 9
  let contentTag : Read DomainTag := do domainTag (← text file "contentHashTag")
  let (hashed, unhashed) := ((rows file "json").getD [] ++ (rows file "model").getD []).partition fun r =>
    (field r "contentHash").isSome
  let e ← report "canonical_encoding_v4.json contentHash" 82 <| hashed.map fun r =>
    compareDigest "content hash" do
      let v ← cbor (← bytes r "cbor")
      pure (tagged .sha256 (← contentTag) (Cbor.encode v), ← digest r "contentHash")
  let e ← (· && e) <$> exactly "refused texts, with no content hash" unhashed.length 67
  let limits := ((rows file "limits").getD []).map fun r => (r, (text r "encoding").bind LimitEncoding.named)
  let within (which : LimitEncoding) (write : Weighed → Int → Read (Except TooLarge (List UInt8))) : List Check :=
    (limits.filter (·.2 = some which)).map fun (r, _) => compare ((text r "name").getD "(unnamed)") do
      pure (withinOutcome (← write (← withinValue r) (← int r "maxBytes")), ← withinWanted r "output")
  let f ← report "canonical_encoding_v4.json limits, cbor" 11 <| within .cbor fun v n => pure (encodeWithin v n)
  let g ← report "canonical_encoding_v4.json limits, contentHash" 5 <| within .contentHash fun v n => do
    pure ((contentHashWithin .sha256 (← contentTag) v n).map (·.val))
  let h ← exactly "limits, JSON renderings" (limits.filter (·.2 = some .json)).length 12
  let i ← exactly "limits" limits.length 28
  let tags := ((rows file "domainTags").getD []).map fun r => (r, (text r "tag").map DomainTag.parse)
  let j ← report "canonical_encoding_v4.json domainTags" 18 <| tags.map fun (r, tag) =>
    compare s!"domain tag {repr (text r "tag")}" do
      let own ← text r "tag"
      let got := match ← tag with
        | .ok parsed => Value.mapOf [("accepted", .text parsed.text)]
        | .error refused => Value.mapOf [("InvalidDomainTag", refused.tag.wire)]
      -- the row names its outcome alone; what it holds is the row's own tag, whole or previewed
      let head := String.ofList (own.toList.take 32)
      let want ← match ← text r "outcome" with
        | "accepted" => pure (Value.mapOf [("accepted", .text own)])
        | "InvalidDomainTag" => pure (Value.mapOf [("InvalidDomainTag",
            Value.mapOf [("head", .text head), ("length", .int own.toUTF8.size)])])
        | _ => throw .unreadableRow
      pure (got, want)
  let k ← exactly "accepted domain tags" (tags.filter fun (_, tag) => match tag with
    | some (.ok _) => true
    | some (.error _) | none => false).length 5
  pure (a && b && c && d && e && f && g && h && i && j && k)

/-! ### merkle_v3.json -/

def checkMerkle (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/merkle_v3.json"
  let leaves := ((rows file "leaves").bind (·.mapM hexOf)).getD []
  let leafHashes := ((rows file "leafHashes").bind (·.mapM hexOf)).getD []
  let sizes ← report "merkle_v3.json leaves, and tree sizes" 2 [
    compare "a leaf hash for each leaf" (pure (.arr [.int leaves.length, .int leafHashes.length], .arr [.int 8, .int 8])),
    compare "sizes" do
      let sizes ← ((rows file "trees").getD []).mapM (int · "size")
      pure (.arr (sizes.map Value.int), .arr ((List.range 9).map fun (n : Nat) => Value.int n))]
  let a ← report "merkle_v3.json leafHashes" 8 <| (leaves.zip leafHashes).map fun (leaf, want) =>
    compareDigest "leaf hash" do pure (Merkle.Profile.tagged.leaf leaf, ← (digestOf want).mapError .digest)
  let trees := (rows file "trees").getD []
  let coordinates : Nat × Nat → Value := fun (i, n) => .arr [.int i, .int n]
  let hashes (p : Merkle.Profile) (n : Nat) := (leaves.take n).map p.leaf
  let profiles : List (Merkle.Profile × String × String × String) :=
    [(.tagged, "root", "inclusion", "consistency"),
     (.rfc6962, "rfc6962Root", "rfc6962Inclusion", "rfc6962Consistency")]
  let each (f : Merkle.Profile × String × String × String → Json → List Check) :=
    trees.flatMap fun t => profiles.flatMap (f · t)
  let b ← report "merkle_v3.json tree roots" 18 <| each fun (p, root, _, _) t =>
    [compareDigest root do pure (Merkle.treeHash p (hashes p (← nat t "size")), ← digest t root)]
  let c ← report "merkle_v3.json inclusion proofs" 72 <| each fun (p, root, inclusion, _) t =>
    ((rows t inclusion).getD []).zipIdx.map fun (proof, i) => compare inclusion do
      let proof ← cbor (← hexOf proof)
      let root ← digest t root
      let size ← nat t "size"
      let leaf ← (hashes p size)[i]?
      let checked : Except MerkleError (Nat × Nat) := do
        let proof ← Merkle.decodeInclusion (.of proof)
        Merkle.verifyInclusion p root leaf proof
        pure (proof.index, proof.size)
      pure (outcome MerkleError.wire coordinates checked, wanted "value" (coordinates (i, size)))
  let d ← report "merkle_v3.json consistency proofs" 90 <| each fun (p, root, _, consistency) t =>
    ((rows t consistency).getD []).zipIdx.map fun (proof, m) => compare consistency do
      let proof ← cbor (← hexOf proof)
      let root ← digest t root
      let size ← nat t "size"
      let checked : Except MerkleError (Nat × Nat) := do
        let proof ← Merkle.decodeConsistency (.of proof)
        Merkle.verifyConsistency p (Merkle.treeHash p (hashes p m)) root proof
        pure (proof.oldSize, proof.newSize)
      pure (outcome MerkleError.wire coordinates checked, wanted "value" (coordinates (m, size)))
  let e ← report "merkle_v3.json valueCommitments" 24 <| ((rows file "valueCommitments").getD []).flatMap fun r =>
    [compare "commitment" do
      pure (.bytes (commit (← cbor (← bytes r "cbor"))), .bytes (← bytes r "commitment")),
     compareDigest "its leaf hash" do
      pure (Merkle.Profile.tagged.leaf (commit (← cbor (← bytes r "cbor"))), ← digest r "leafHash")]
  let f ← report "merkle_v3.json commitmentLimits" 8 <| ((rows file "commitmentLimits").getD []).map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      pure (withinOutcome (commitWithin (← withinValue r) (← int r "maxBytes")), ← withinWanted r "commitment")
  let g ← report "merkle_v3.json malformed" 13 <| ((rows file "malformed").getD []).map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      let proof ← Weighed.of <$> cbor (← bytes r "cbor")
      let decoded ← match ← text r "kind" with
        | "inclusion" => pure ((Merkle.decodeInclusion proof).map fun _ => ())
        | "consistency" => pure ((Merkle.decodeConsistency proof).map fun _ => ())
        | _ => throw .unreadableRow
      pure (outcome MerkleError.wire accepted decoded, wanted "error" (Json.toCanonical (← field r "error")))
  pure (sizes && a && b && c && d && e && f && g)

/-! ### trie_v4.json -/

def modeOf (j : Json) : Option KeyMode := do
  match field j "fixed", field j "variable" with
  | some _, none => (Trie.fixedMode (← int j "fixed")).toOption
  | none, some _ => (Trie.variableMode (← int j "variable")).toOption
  | _, _ => none

/-- A listing as the vectors write it: keys as bytes, with their values' hashes. -/
def listingWire (l : Trie.Listing) : Value :=
  .arr (l.map fun (key, value) => .arr [.bytes (Trie.pack key), Wire.digest value])

def listed (r : Json) : Read Value := do
  let entries ← (← rows r "entries").mapM fun e => do
    pure (Value.arr [.bytes (← bytes e "key"), Wire.digest (← digest e "valueHash")])
  pure (.arr entries)

def notCovered : Value := .text "notCovered"

/-- The order of keys: bytewise, a proper prefix before its extensions. -/
def keyLt : List UInt8 → List UInt8 → Bool
  | _, [] => false
  | [], _ :: _ => true
  | a :: as, b :: bs => a < b || (a = b && keyLt as bs)

/-- The entries a fixture's trie holds at the keys chosen, in key order, as `listingWire` writes a listing. -/
def entriesWhere (f : Json) (chosen : List UInt8 → Bool) : Read Value := do
  let entries ← (← rows f "entries").mapM fun e => do pure (← bytes e "key", ← digest e "valueHash")
  let kept := (entries.filter (chosen ·.1)).mergeSort fun a b => !keyLt b.1 a.1
  pure (.arr (kept.map fun (key, value) => .arr [.bytes key, Wire.digest value]))

/-- What a fixture's own entries hold at a key, below a prefix and in a range. -/
def entryAt (f : Json) (key : List UInt8) : Read Value := do
  let entries ← (← rows f "entries").mapM fun e => do pure (← bytes e "key", ← digest e "valueHash")
  pure <| match entries.lookup key with
    | some h => Value.mapOf [("present", Wire.digest h)]
    | none => .text "absent"

def entriesUnder (f : Json) (start : List UInt8) : Read Value := entriesWhere f start.isPrefixOf

def entriesBetween (f : Json) (lower : List UInt8) (upper : Option (List UInt8)) : Read Value :=
  entriesWhere f fun key => !keyLt key lower && upper.all (keyLt key ·)

/-- A range's bounds. -/
def boundsOf (r : Json) : Read (List UInt8 × Option (List UInt8)) := do
  pure (← bytes r "from", ← fieldIf (m := Option) r "until" hexOf)

/-- Whether a row records an answer, and not that its proof does not cover the query. -/
def isCovered (r : Json) : Bool := text r "result" ≠ some "notCovered"

/-- The fixtures, in file order. -/
def trieFixtures : List String := [
  "fixed-2", "fixed-2-prefix", "variable-3", "variable-3-prefix", "fixed-2-range", "variable-3-range",
  "variable-3-everything", "fixed-2-twins"]

def checkTrie (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/trie_v4.json"
  let nodes := field file "nodeHashes"
  let bitsOf (r : Json) : Option (List Bool) := do
    let s ← field r "segment"
    (Trie.segment ⟨← nat s "bits", ← bytes s "bytes"⟩).toOption
  let a ← report "trie_v4.json node hashes" 3 [
    compareDigest "empty root" do pure (Trie.emptyRoot, ← digest file "emptyRoot"),
    compareDigest "leaf" do
      let r ← nodes.bind (field · "leaf")
      pure (Trie.leafHash (← bitsOf r) (← digest r "valueHash"), ← digest r "hash"),
    compareDigest "branch" do
      let r ← nodes.bind (field · "branch")
      pure (Trie.branchHash (← bitsOf r) (← digest r "valueHash") (← digest r "left") none, ← digest r "hash")]
  let fixtures := (rows file "fixtures").getD []
  let b ← report "trie_v4.json value hashes" 50 <| fixtures.flatMap fun f =>
    ((rows f "entries").getD []).map fun e =>
      compareDigest "value hash" do pure (Trie.valueHash (← bytes e "value"), ← digest e "valueHash")
  -- a fixture's proof, checked against its mode and root
  let proven (f : Json) : Read Trie.Proof := do
    let proof ← field f "proof"
    let decoded ← (Trie.decodeProof (.of (← cbor (← bytes proof "cbor")))).mapError .trie
    (Trie.verify (← modeOf (← field f "mode")) (← digest f "root") decoded).mapError .trie
    pure decoded
  let answersOf (key : String) (chosen : Json → Bool) (answer : Json → KeyMode → Trie.Proof → Json → Read (Value × Value)) :
      List Check :=
    fixtures.flatMap fun f =>
      ((((field f "proof").bind (rows · key))).getD []).filter chosen |>.map fun r =>
        compare s!"{(text f "name").getD "(unnamed)"} {key}" do
          answer f (← modeOf (← field f "mode")) (← proven f) r
  let every (_ : Json) := true
  let lookedUp (mode : KeyMode) (p : Trie.Proof) (key : List UInt8) : Read Value := do
    pure <| match Trie.lookup p (← (Trie.keyPath mode key).mapError .trieKey) with
      | .present h => Value.mapOf [("present", Wire.digest h)]
      | .absent => .text "absent"
      | .notCovered => notCovered
  let listing (q : Trie.Query) (p : Trie.Proof) : Value := ((Trie.list q p).map listingWire).getD notCovered
  let under (start : List UInt8) := listing (Trie.prefixQuery (Trie.bits start))
  let between (lower : List UInt8) (upper : Option (List UInt8)) :=
    listing (Trie.rangeQuery (Trie.bits lower) (upper.map Trie.bits))
  let named ← exactNames "trie_v4.json fixtures" (fixtures.map fun f => (text f "name").getD "(unnamed)") trieFixtures
  -- each request a proof is declared to cover, answered from it as the fixture's own entries answer it
  let declared ← report "trie_v4.json declared coverage" 15 <|
    (answersOf "keys" every fun f mode p r => do
      let key ← hexOf r
      pure (← lookedUp mode p key, ← entryAt f key)) ++
    (answersOf "prefixes" every fun f _ p r => do
      let start ← hexOf r
      pure (under start p, ← entriesUnder f start)) ++
    (answersOf "ranges" every fun f _ p r => do
      let (lower, upper) ← boundsOf r
      pure (between lower upper p, ← entriesBetween f lower upper))
  -- trie-vectors.cddl: `rangeListings` answers each of `ranges`, in order, then the further probes
  let listedFirst ← report "trie_v4.json declared ranges listed first" 8 <| fixtures.map fun f =>
    compare ((text f "name").getD "(unnamed)") do
      let proof ← field f "proof"
      let bounds (key : String) : Read (List Value) := do
        (← rows proof key).mapM fun r => do
          let (lower, upper) ← boundsOf r
          pure (.arr (.bytes lower :: (upper.map Value.bytes).toList))
      let ranges ← bounds "ranges"
      pure (.arr ((← bounds "rangeListings").take ranges.length), .arr ranges)
  let c ← report "trie_v4.json lookups" 29 <| answersOf "lookups" every fun _ mode p r => do
    pure (← lookedUp mode p (← bytes r "key"), Json.toCanonical (← field r "result"))
  let d ← report "trie_v4.json prefixListings" 2 <| answersOf "prefixListings" every fun _ _ p r => do
    pure (under (← bytes r "prefix") p, ← listed r)
  let e ← report "trie_v4.json rangeListings" 21 <| answersOf "rangeListings" every fun _ _ p r => do
    let (lower, upper) ← boundsOf r
    let want ← match ← field r "result" with
      | .str "notCovered" => pure notCovered
      | result => listed result
    pure (between lower upper p, want)
  -- each recorded answer again, from the fixture's own entries
  let held ← report "trie_v4.json covered answers, from the entries" 37 <|
    (answersOf "lookups" isCovered fun f mode p r => do
      let key ← bytes r "key"
      pure (← lookedUp mode p key, ← entryAt f key)) ++
    (answersOf "prefixListings" every fun f _ p r => do
      let start ← bytes r "prefix"
      pure (under start p, ← entriesUnder f start)) ++
    (answersOf "rangeListings" isCovered fun f _ p r => do
      let (lower, upper) ← boundsOf r
      pure (between lower upper p, ← entriesBetween f lower upper))
  let f ← report "trie_v4.json malformed" 18 <| ((rows file "malformed").getD []).map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      let proof ← Weighed.of <$> cbor (← bytes r "cbor")
      let mode ← modeOf (← field r "mode")
      let root ← digest r "root"
      let checked := do Trie.verify mode root (← Trie.decodeProof proof)
      pure (outcome TrieError.wire accepted checked, wanted "error" (Json.toCanonical (← field r "error")))
  pure (a && b && named && declared && listedFirst && held && c && d && e && f)

/-! ### poseidon_v1.json -/

def checkPoseidon (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/poseidon_v1.json"
  let number (j : Json) (k : String) : Option Poseidon.Fr := do element (← decimal (← field j k))
  let same (got want : Poseidon.Fr) : Value × Value := (.int got.val, .int want.val)
  let root (got : Except PoseidonMerkleError Poseidon.Fr) (want : Poseidon.Fr) : Value × Value :=
    (outcome PoseidonMerkleError.wire (.int ·.val) got, wanted "value" (.int want.val))
  let a ← report "poseidon_v1.json hashes" 5 <| ((rows file "poseidon").getD []).map fun r => compare "hash" do
    let inputs ← (← rows r "inputs").mapM fun x => (decimal x).bind element
    let inputs : Poseidon.Inputs ← match inputs with
      | [a] => some (.one a)
      | [a, b] => some (.two a b)
      | [a, b, c] => some (.three a b c)
      | [a, b, c, d] => some (.four a b c d)
      | _ => none
    pure (same (Poseidon.hash inputs) (← number r "output"))
  let tree := (field file "merkle").getD .null
  let leaves : Option (List (Nat × Poseidon.Fr)) := do
    match ← field tree "leaves" with
    | .obj fs => fs.mapM fun (k, v) => do pure (← k.toNat?, ← element (← decimal v))
    | _ => none
  let b ← report "poseidon_v1.json tree" 1 [compare "root" do
    pure (root (PoseidonMerkle.build (← nat tree "depth") ((← leaves).map fun (i, x) => (↑i, x))) (← number tree "root"))]
  let c ← report "poseidon_v1.json proofs" 3 <| ((rows tree "proofs").getD []).map fun r => compare "proof" do
    let position ← (field r "position").bind decimal
    let siblings ← (← rows r "siblings").mapM fun x => (decimal x).bind element
    let leaf := ((← leaves).lookup position).getD 0
    let expected ← number tree "root"
    let depth ← nat tree "depth"
    let holds := do PoseidonMerkle.verify expected leaf ⟨siblings, ← PoseidonMerkle.checkPosition _ position⟩ depth
    pure (outcome PoseidonMerkleError.wire .bool holds, wanted "value" (.bool true))
  let d ← report "poseidon_v1.json builds" 5 <| ((rows file "builds").getD []).map fun r => compare "build" do
    let entries ← (← rows r "entries").mapM fun e => do pure (↑(← decimal (← field e "position")), ← number e "leaf")
    pure (root (PoseidonMerkle.build (← nat r "depth") entries) (← number r "root"))
  pure (a && b && c && d)

/-! ### refusals_v3.json -/

/-- The checks of `refusal-check` that these modules define. -/
inductive ProofCheck where
  | merkleInclusion | merkleConsistency | merkleVerify | merkleConsistencyVerify
  | trieLookup | trieVerify | triePrefixVerify | trieRangeVerify
  | poseidonProof
  deriving DecidableEq, Repr

/-- `refusal-check`, read: a check of these modules, or one of the versioned trie's. -/
inductive RowCheck where
  | proof (check : ProofCheck)
  | versionedTrie

def RowCheck.named : String → Option RowCheck
  | "merkle-inclusion" => some (.proof .merkleInclusion)
  | "merkle-consistency" => some (.proof .merkleConsistency)
  | "merkle-verify" => some (.proof .merkleVerify)
  | "merkle-consistency-verify" => some (.proof .merkleConsistencyVerify)
  | "trie-lookup" => some (.proof .trieLookup)
  | "trie-verify" => some (.proof .trieVerify)
  | "trie-prefix-verify" => some (.proof .triePrefixVerify)
  | "trie-range-verify" => some (.proof .trieRangeVerify)
  | "poseidon-proof" => some (.proof .poseidonProof)
  | "vt-value" | "vt-chunk" | "vt-delta" | "vt-proof" | "vt-state" | "vt-historical" | "vt-replica" | "vt-commit" =>
    some .versionedTrie
  | _ => none

/-- A check's outcome as a row records it: `accepted`, with the verdict of a check that has one, or the refusal under
its family's name. -/
def rowOutcome {ε : Type} (family : String) (wire : ε → Value) : Except ε (Option Bool) → Value
  | .ok holds => Value.mapOf [("outcome", .text "accepted"), ("holds", (holds.map .bool).getD .null)]
  | .error e => Value.mapOf [("outcome", Value.mapOf [(family, wire e)])]

def runProofCheck (r : Json) : ProofCheck → Read Value
  | .merkleInclusion => do
    let checked := Merkle.checkInclusion (← bytes r "root") (← bytes r "leafHash") (← input)
    pure (merkle (checked.map fun _ => none))
  | .merkleConsistency => do
    let checked := Merkle.checkConsistency (← bytes r "oldRoot") (← bytes r "root") (← input)
    pure (merkle (checked.map fun _ => none))
  | .merkleVerify => do
    pure (merkle ((Merkle.checkVerify (← bytes r "root") (← int r "size") (← (← claim)) (← input)).map some))
  | .merkleConsistencyVerify => do
    let checked :=
      Merkle.checkConsistencyVerify (← bytes r "oldRoot") (← int r "oldSize") (← bytes r "root") (← int r "size") (← input)
    pure (merkle (checked.map some))
  | .trieLookup => do
    pure (trie ((Trie.checkLookup (← mode) (← bytes r "root") (← bytes r "key") (← input)).map fun _ => none))
  | .trieVerify => do
    pure (trie ((Trie.checkVerify (← mode) (← bytes r "root") (← bytes r "key") (← claim) (← input)).map some))
  | .triePrefixVerify => do
    pure (trie ((Trie.checkPrefix (← mode) (← bytes r "root") (← bytes r "prefix") (← entries) (← input)).map some))
  | .trieRangeVerify => do
    let upper ← fieldIf (m := Option) r "until" hexOf
    let checked := Trie.checkRange (← mode) (← bytes r "root") (← bytes r "from") upper (← entries) (← input)
    pure (trie (checked.map some))
  | .poseidonProof => do
    pure (rowOutcome "poseidonMerkle" PoseidonMerkleError.wire ((PoseidonMerkle.decodeProof (← input)).map fun _ => none))
where
  input : Read Weighed := do built (← field r "input")
  claim : Read (Option Weighed) := fieldIf r "claim" built
  mode : Option KeyMode := (field r "mode").bind modeOf
  entries : Read (List (List UInt8 × Weighed)) := do
    (← rows r "entries").mapM fun e => do pure (← bytes e "key", ← built (← field e "value"))
  merkle := rowOutcome "merkle" MerkleError.wire
  trie := rowOutcome "trie" TrieError.wire

def checkRefusals (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/refusals_v3.json"
  let cases := ((rows file "cases").getD []).map fun r => (r, (text r "check").bind RowCheck.named)
  let versioned := cases.filter fun (_, c) => match c with
    | some .versionedTrie => true
    | some (.proof _) | none => false
  let checks := cases.filterMap fun (r, c) =>
    let name := (text r "name").getD "(unnamed)"
    match c with
    | some .versionedTrie => none
    | none => some (compare name (throw .unreadableRow))
    | some (.proof check) => some <| compare name do
      let want := Value.mapOf
        [("outcome", Json.toCanonical (← field r "outcome")), ("holds", Json.toCanonical ((field r "holds").getD .null))]
      pure (← runProofCheck r check, want)
  let a ← report "refusals_v3.json proof checks" 80 checks
  let b ← exactly "the versioned trie's checks" versioned.length 43
  pure (a && b)

/-! ### BIP-340's own test vectors -/

structure Bip340Row where
  (key message signature : String)
  holds : Bool

/-- `bip-0340/test-vectors.csv`, all 19 rows: a public key, a message, a signature and whether it verifies. -/
def bip340Rows : List Bip340Row := [
  ⟨"f9308a019258c31049344f85f89d5229b531c845836f99b08601f113bce036f9",
   "0000000000000000000000000000000000000000000000000000000000000000",
   "e907831f80848d1069a5371b402410364bdf1c5f8307b0084c55f1ce2dca821525f66a4a85ea8b71e482a74f382d2ce5ebeee8fdb2172f477df4900d310536c0", true⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "6896bd60eeae296db48a229ff71dfe071bde413e6d43f917dc8dcf8c78de33418906d11ac976abccb20b091292bff4ea897efcb639ea871cfa95f6de339e4b0a", true⟩,
  ⟨"dd308afec5777e13121fa72b9cc1b7cc0139715309b086c960e18fd969774eb8",
   "7e2d58d8b3bcdf1abadec7829054f90dda9805aab56c77333024b9d0a508b75c",
   "5831aaeed7b44bb74e5eab94ba9d4294c49bcf2a60728d8b4c200f50dd313c1bab745879a5ad954a72c45a91c3a51d3c7adea98d82f8481e0e1e03674a6f3fb7", true⟩,
  ⟨"25d1dff95105f5253c4022f628a996ad3a0d95fbf21d468a1b33f8c160d8f517",
   "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff",
   "7eb0509757e246f19449885651611cb965ecc1a187dd51b64fda1edc9637d5ec97582b9cb13db3933705b32ba982af5af25fd78881ebb32771fc5922efc66ea3", true⟩,
  ⟨"d69c3509bb99e412e68b0fe8544e72837dfa30746d8be2aa65975f29d22dc7b9",
   "4df3c3f68fcc83b27e9d42c90431a72499f17875c81a599b566c9889b9696703",
   "00000000000000000000003b78ce563f89a0ed9414f5aa28ad0d96d6795f9c6376afb1548af603b3eb45c9f8207dee1060cb71c04e80f593060b07d28308d7f4", true⟩,
  ⟨"eefdea4cdb677750a420fee807eacf21eb9898ae79b9768766e4faa04a2d4a34",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "6cff5c3ba86c69ea4b7376f31a9bcb4f74c1976089b2d9963da2e5543e17776969e89b4c5564d00349106b8497785dd7d1d713a8ae82b32fa79d5f7fc407d39b", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "fff97bd5755eeea420453a14355235d382f6472f8568a18b2f057a14602975563cc27944640ac607cd107ae10923d9ef7a73c643e166be5ebeafa34b1ac553e2", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "1fa62e331edbc21c394792d2ab1100a7b432b013df3f6ff4f99fcb33e0e1515f28890b3edb6e7189b630448b515ce4f8622a954cfe545735aaea5134fccdb2bd", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "6cff5c3ba86c69ea4b7376f31a9bcb4f74c1976089b2d9963da2e5543e177769961764b3aa9b2ffcb6ef947b6887a226e8d7c93e00c5ed0c1834ff0d0c2e6da6", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "0000000000000000000000000000000000000000000000000000000000000000123dda8328af9c23a94c1feecfd123ba4fb73476f0d594dcb65c6425bd186051", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "00000000000000000000000000000000000000000000000000000000000000017615fbaf5ae28864013c099742deadb4dba87f11ac6754f93780d5a1837cf197", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "4a298dacae57395a15d0795ddbfd1dcb564da82b0f269bc70a74f8220429ba1d69e89b4c5564d00349106b8497785dd7d1d713a8ae82b32fa79d5f7fc407d39b", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "fffffffffffffffffffffffffffffffffffffffffffffffffffffffefffffc2f69e89b4c5564d00349106b8497785dd7d1d713a8ae82b32fa79d5f7fc407d39b", false⟩,
  ⟨"dff1d77f2a671c5f36183726db2341be58feae1da2deced843240f7b502ba659",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "6cff5c3ba86c69ea4b7376f31a9bcb4f74c1976089b2d9963da2e5543e177769fffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141", false⟩,
  ⟨"fffffffffffffffffffffffffffffffffffffffffffffffffffffffefffffc30",
   "243f6a8885a308d313198a2e03707344a4093822299f31d0082efa98ec4e6c89",
   "6cff5c3ba86c69ea4b7376f31a9bcb4f74c1976089b2d9963da2e5543e17776969e89b4c5564d00349106b8497785dd7d1d713a8ae82b32fa79d5f7fc407d39b", false⟩,
  ⟨"778caa53b4393ac467774d09497a87224bf9fab6f6e68b23086497324d6fd117",
   "",
   "71535db165ecd9fbbc046e5ffaea61186bb6ad436732fccc25291a55895464cf6069ce26bf03466228f19a3a62db8a649f2d560fac652827d1af0574e427ab63", true⟩,
  ⟨"778caa53b4393ac467774d09497a87224bf9fab6f6e68b23086497324d6fd117",
   "11",
   "08a20a0afef64124649232e0693c583ab1b9934ae63b4c3511f3ae1134c6a303ea3173bfea6683bd101fa5aa5dbc1996fe7cacfc5a577d33ec14564cec2bacbf", true⟩,
  ⟨"778caa53b4393ac467774d09497a87224bf9fab6f6e68b23086497324d6fd117",
   "0102030405060708090a0b0c0d0e0f1011",
   "5130f39a4059b43bc7cac09a19ece52b5d8699d1a71e3c52da9afdb6b50ac370c4a482b77bf960f8681540e25b6771ece1e5a37fd80e5a51897c5566a97ea5a5", true⟩,
  ⟨"778caa53b4393ac467774d09497a87224bf9fab6f6e68b23086497324d6fd117",
   "99999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999999",
   "403b12b0d8555a344175ea7ec746566303321e5dbfa8be6f091635163eca79a8585ed3e3170807e7c03b720fc54c7b23897fcba0e9d0b4a06894cfd249f22367", true⟩]

/-- BIP-340's `Verify`, for a message of any length: a key that is no point fails. -/
def checkBip340 : Run Bool :=
  report "BIP-340 test-vectors.csv" 19 <| bip340Rows.zipIdx.map fun (r, i) => compare s!"row {i}" do
    let key ← fromHex r.key
    let message ← fromHex r.message
    let sig ← fromHex r.signature
    let holds := match Secp256k1.decodeXOnly .bip340 key with
      | .ok q => Secp256k1.bip340Holds q key message sig
      | .error _ => false
    pure (.bool holds, .bool r.holds)

/-! ### SHA-512, Ed25519 and ECVRF: their standards' own values -/

/-- The digests of `exampleMessages` (NIST's) and of `everyLength`'s construction (computed with Python's `hashlib`). -/
def publishedSha512 : List String := [
  "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce" ++
    "47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e",
  "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a" ++
    "2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f",
  "204a8fc6dda82f0a0ced7beb8e08a41657c16ef468b228a8279be331a703c335" ++
    "96fd15c13b1b07f9aa1d3bea57789ca031ad85c7a71dd70354ec631238ca3445",
  "8e959b75dae313da8cf4f72814fc143f8f7779c6eb9f7fa17299aeadb6889018" ++
    "501d289e4900f7e4331b99dec4b5433ac7d329eeb6dd26545e96e55b874be909",
  "e718483d0ce769644e2e42c7bc15b4638e1f98b13b2044285632a803afa973eb" ++
    "de0ff244877ea60a4cb0432ce577c31beb009c5c2c49aa2e4eadb217ad8cc09b",
  "da20b3b598f77f25e2e2d1941e345bfe16543f32378fbc8447fbb64f038964ce" ++
    "a0808c9d450e5e83ac095f5656c102b2ff15a8e0501c7553a7afe1e0256b5e09"]

structure Ed25519Row where
  (key message signature : String)

/-- RFC 8032 section 7.1: TEST 1, 2, 3 and SHA(abc). -/
def rfc8032Rows : List Ed25519Row := [
  ⟨"d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a",
   "",
   ("e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595b" ++
    "be24655141438e7a100b")⟩,
  ⟨"3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c",
   "72",
   ("92a009a9f0d4cab8720e820b5f642540a2b27b5416503f8fb3762223ebdb69da085ac1e43e15996e458f3613d0f11d8c387b2eaeb430" ++
    "2aeeb00d291612bb0c00")⟩,
  ⟨"fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025",
   "af82",
   ("6291d657deec24024827e69c3abe01a30ce548a284743a445e3680d7db5ac3ac18ff9b538d16f290ae67f760984dc6594a7c15e9716e" ++
    "d28dc027beceea1ec40a")⟩,
  ⟨"ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf",
   ("ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643c" ++
    "e80e2a9ac94fa54ca49f"),
   ("dc2a4459e7369633a52b1bf277839a00201009a3efbf3ecb69bea2186c26b58909351fc9ac90b3ecfdfbc7c66431e0303dca179c138a" ++
    "c17ad9bef1177331a704")⟩]

structure VrfRow where
  (key alpha proof beta : String)

/-- RFC 9381 appendix B.3, examples 16 to 18. -/
def rfc9381Rows : List VrfRow := [
  ⟨"d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a",
   "",
   ("8657106690b5526245a92b003bb079ccd1a92130477671f6fc01ad16f26f723f26f8a57ccaed74ee1b190bed1f479d9727d2d0f9b005" ++
    "a6e456a35d4fb0daab1268a1b0db10836d9826a528ca76567805"),
   ("90cf1df3b703cce59e2a35b925d411164068269d7b2d29f3301c03dd757876ff66b71dda49d2de59d03450451af026798e8f81cd2e33" ++
    "3de5cdf4f3e140fdd8ae")⟩,
  ⟨"3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c",
   "72",
   ("f3141cd382dc42909d19ec5110469e4feae18300e94f304590abdced48aed5933bf0864a62558b3ed7f2fea45c92a465301b3bbf5e3e" ++
    "54ddf2d935be3b67926da3ef39226bbc355bdc9850112c8f4b02"),
   ("eb4440665d3891d668e7e0fcaf587f1b4bd7fbfe99d0eb2211ccec90496310eb5e33821bc613efb94db5e5b54c70a848a0bef4553a41" ++
    "befc57663b56373a5031")⟩,
  ⟨"fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025",
   "af82",
   ("9bc0f79119cc5604bf02d23b4caede71393cedfbb191434dd016d30177ccbf8096bb474e53895c362d8628ee9f9ea3c0e52c7a5c691b" ++
    "6c18c9979866568add7a2d41b00b05081ed0f58ee5e31b3a970e"),
   ("645427e5d00c62a23fb703732fa5d892940935942101e456ecca7bb217c61c452118fec1219202a0edcf038bb6373241578be7217ba8" ++
    "5a2687f7a0310b2df19f")⟩]

def checkEdwards : Run Bool := do
  let message := (List.range 300).map fun i => UInt8.ofNat (i % 251)
  let every := Sha512.hash ((List.range 301).flatMap fun n => (Sha512.hash (message.take n)).val)
  let got := exampleMessages.map Sha512.hash ++ [every]
  let a ← exactly "published SHA-512 digests" publishedSha512.length got.length
  let b ← report "published SHA-512 digests" 6 <| (got.zip publishedSha512).zipIdx.map fun ((got, want), i) =>
    compare s!"SHA-512 {i}" do pure (.bytes got.val, .bytes (← fromHex want))
  let rules : List Edwards25519.Rule := [.zip215, .strict, .libsodium]
  let c ← report "RFC 8032 section 7.1, under each rule" 12 <| rfc8032Rows.flatMap fun r => rules.map fun rule =>
    compare s!"{repr rule} {r.key}" do
      let verified := Edwards25519.verify rule (← fromHex r.key) (← fromHex r.message) (← fromHex r.signature)
      pure (outcome SigningError.wire .bool verified, wanted "value" (.bool true))
  let d ← report "RFC 9381 appendix B.3" 3 <| rfc9381Rows.map fun r => compare r.key do
    let beta := Ecvrf.verify (← fromHex r.key) (← fromHex r.alpha) (← fromHex r.proof)
    pure (outcome Ecvrf.VrfError.wire (.bytes ·.val) beta, wanted "value" (.bytes (← fromHex r.beta)))
  pure (a && b && c && d)

/-! ### BLS12-381: RFC 9380's and Ethereum's own values -/

/-- RFC 9380 appendix J.10.1: a message, and `P.x` and `P.y`, each its real part and then its imaginary part. -/
def rfc9380Rows : List (String × List String) := [
  ("",
   ["0141ebfbdca40eb85b87142e130ab689c673cf60f1a3e98d69335266f30d9b8d4ac44c1038e9dcdd5393faf5c41fb78a",
    "05cb8437535e20ecffaef7752baddf98034139c38452458baeefab379ba13dff5bf5dd71b72418717047f5b0f37da03d",
    "0503921d7f6a12805e72940b963c0cf3471c7b2a524950ca195d11062ee75ec076daf2d4bc358c4b190c0c98064fdd92",
    "12424ac32561493f3fe3c260708a12b7c620e7be00099a974e259ddc7d1f6395c3c811cdd19f1e8dbf3e9ecfdcbab8d6"]),
  ("abc",
   ["02c2d18e033b960562aae3cab37a27ce00d80ccd5ba4b7fe0e7a210245129dbec7780ccc7954725f4168aff2787776e6",
    "139cddbccdc5e91b9623efd38c49f81a6f83f175e80b06fc374de9eb4b41dfe4ca3a230ed250fbe3a2acf73a41177fd8",
    "1787327b68159716a37440985269cf584bcb1e621d3a7202be6ea05c4cfe244aeb197642555a0645fb87bf7466b2ba48",
    "00aa65dae3c8d732d10ecd2c50f8a1baf3001578f71c694e03866e9f3d49ac1e1ce70dd94a733534f106d4cec0eddd16"]),
  ("abcdef0123456789",
   ["121982811d2491fde9ba7ed31ef9ca474f0e1501297f68c298e9f4c0028add35aea8bb83d53c08cfc007c1e005723cd0",
    "190d119345b94fbd15497bcba94ecf7db2cbfd1e1fe7da034d26cbba169fb3968288b3fafb265f9ebd380512a71c3f2c",
    "05571a0f8d3c08d094576981f4a3b8eda0a8e771fcdcc8ecceaf1356a6acf17574518acb506e435b639353c2e14827c8",
    "0bb5e7572275c567462d91807de765611490205a941a5a6af3b1691bfe596c31225d3aabdf15faff860cb4ef17c7c3be"]),
  ("q128_" ++ String.ofList (List.replicate 128 'q'),
   ["19a84dd7248a1066f737cc34502ee5555bd3c19f2ecdb3c7d9e24dc65d4e25e50d83f0f77105e955d78f4762d33c17da",
    "0934aba516a52d8ae479939a91998299c76d39cc0c035cd18813bec433f587e2d7a4fef038260eef0cef4d02aae3eb91",
    "14f81cd421617428bc3b9fe25afbb751d934a00493524bc4e065635b0555084dd54679df1536101b2c979c0152d09192",
    "09bcccfa036b4847c9950780733633f13619994394c23ff0b32fa6b795844f4a0673e20282d07bc69641cee04f5e5662"]),
  ("a512_" ++ String.ofList (List.replicate 512 'a'),
   ["01a6ba2f9a11fa5598b2d8ace0fbe0a0eacb65deceb476fbbcb64fd24557c2f4b18ecfc5663e54ae16a84f5ab7f62534",
    "11fca2ff525572795a801eed17eb12785887c7b63fb77a42be46ce4a34131d71f7a73e95fee3f812aea3de78b4d01569",
    "0b6798718c8aed24bc19cb27f866f1c9effcdbf92397ad6448b5c9db90d2b9da6cbabf48adc1adf59a1a28344e79d57e",
    "03a47f8e6d1763ba0cad63d6114c0accbef65707825a511b251a660a9b3994249ae4e63fac38b23da0c398689ee2ab52"])]

/-- ethereum/bls12-381-tests v0.1.2, `deserialization_G1`: whether the bytes are a point's. -/
def ethereumG1 : List (String × String × Bool) := [
  ("fails_infinity_with_false_b_flag",
   "800000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000", false),
  ("fails_infinity_with_true_b_flag",
   "c01000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000", false),
  ("fails_not_in_G1",
   "8123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef", false),
  ("fails_not_in_curve",
   "8123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcde0", false),
  ("fails_too_few_bytes",
   "9a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaa", false),
  ("fails_too_many_bytes",
   "9a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaa900", false),
  ("fails_with_b_flag_and_a_flag_true",
   "e00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000", false),
  ("fails_with_b_flag_and_x_nonzero",
   "c123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef", false),
  ("fails_with_wrong_c_flag",
   "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef", false),
  ("fails_x_equal_to_modulus",
   "9a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaab", false),
  ("fails_x_greater_than_modulus",
   "9a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaac", false),
  ("succeeds_correct_point",
   "a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a", true),
  ("succeeds_infinity_with_true_b_flag",
   "c00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000", true)]

/-- `deserialization_G2`. -/
def ethereumG2 : List (String × String × Bool) := [
  ("fails_infinity_with_false_b_flag",
   ("800000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), false),
  ("fails_infinity_with_true_b_flag",
   ("c01000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), false),
  ("fails_not_in_G2",
   ("8123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789ab" ++
    "cdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"), false),
  ("fails_not_in_curve",
   ("8123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789ab" ++
    "cdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcde0"), false),
  ("fails_too_few_bytes",
   ("8123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789ab" ++
    "cdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcd"), false),
  ("fails_too_many_bytes",
   ("8123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789ab" ++
    "cdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdefff"), false),
  ("fails_with_b_flag_and_a_flag_true",
   ("e00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), false),
  ("fails_with_b_flag_and_x_nonzero",
   ("c123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789ab" ++
    "cdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"), false),
  ("fails_with_wrong_c_flag",
   ("0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789ab" ++
    "cdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"), false),
  ("fails_xim_equal_to_modulus",
   ("9a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaab000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), false),
  ("fails_xim_greater_than_modulus",
   ("9a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaac000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), false),
  ("fails_xre_equal_to_modulus",
   ("8000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001a0111ea397f" ++
    "e69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaab"), false),
  ("fails_xre_greater_than_modulus",
   ("8000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001a0111ea397f" ++
    "e69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaac"), false),
  ("succeeds_correct_point",
   ("b2cc74bc9f089ed9764bbceac5edba416bef5e73701288977b9cac1ccb6964269d4ebf78b4e8aa7792ba09d3e49c8e6a1351bdf58297" ++
    "1f796bbaf6320e81251c9d28f674d720cca07ed14596b96697cf18238e0e03ebd7fc1353d885a39407e0"), true),
  ("succeeds_infinity_with_true_b_flag",
   ("c00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), true)]

structure AggregateRow where
  name : String
  keys : List String
  (message signature : String)
  verifies : Bool

/-- `fast_aggregate_verify`. -/
def ethereumAggregates : List AggregateRow := [
  ⟨"extra_pubkey_4f079f946446fabf",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b301803f8b5ac4a1133581fc676dfedc60d891dd5fa99028805e5ea5b08d3491af75d0707adab3b70c6a6a580217bf81",
    "b53d21a4cfd562c469cc81514d4ce5a6b577d8403d32a394dc265dd190b47fa9f829fdd7963afdf972e5e77854051f6f"],
   "5656565656565656565656565656565656565656565656565656565656565656",
   ("912c3615f69575407db9392eb21fee18fff797eeb2fbe1816366ca2a08ae574d8824dbfafb4c9eaa1cf61b63c6f9b69911f269b664c4" ++
    "2947dd1b53ef1081926c1e82bb2a465f927124b08391a5249036146d6f3f1e17ff5f162f779746d830d1"), false⟩,
  ⟨"extra_pubkey_5a38e6b4017fe4dd",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b301803f8b5ac4a1133581fc676dfedc60d891dd5fa99028805e5ea5b08d3491af75d0707adab3b70c6a6a580217bf81",
    "b53d21a4cfd562c469cc81514d4ce5a6b577d8403d32a394dc265dd190b47fa9f829fdd7963afdf972e5e77854051f6f",
    "b53d21a4cfd562c469cc81514d4ce5a6b577d8403d32a394dc265dd190b47fa9f829fdd7963afdf972e5e77854051f6f"],
   "abababababababababababababababababababababababababababababababab",
   ("9712c3edd73a209c742b8250759db12549b3eaf43b5ca61376d9f30e2747dbcf842d8b2ac0901d2a093713e20284a7670fcf6954e9ab" ++
    "93de991bb9b313e664785a075fc285806fa5224c82bde146561b446ccfc706a64b8579513cfc4ff1d930"), false⟩,
  ⟨"extra_pubkey_a698ea45b109f303",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b53d21a4cfd562c469cc81514d4ce5a6b577d8403d32a394dc265dd190b47fa9f829fdd7963afdf972e5e77854051f6f"],
   "0000000000000000000000000000000000000000000000000000000000000000",
   ("b6ed936746e01f8ecf281f020953fbf1f01debd5657c4a383940b020b26507f6076334f91e2366c96e9ab279fb5158090352ea1c5b0c" ++
    "9274504f4f0e7053af24802e51e4568d164fe986834f41e55c8e850ce1f98458c0cfc9ab380b55285a55"), false⟩,
  ⟨"infinity_pubkey",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b301803f8b5ac4a1133581fc676dfedc60d891dd5fa99028805e5ea5b08d3491af75d0707adab3b70c6a6a580217bf81",
    "b53d21a4cfd562c469cc81514d4ce5a6b577d8403d32a394dc265dd190b47fa9f829fdd7963afdf972e5e77854051f6f",
    "c00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000"],
   "1212121212121212121212121212121212121212121212121212121212121212",
   ("afcb4d980f079265caa61aee3e26bf48bebc5dc3e7f2d7346834d76cbc812f636c937b6b44a9323d8bc4b1cdf71d6811035ddc263401" ++
    "7faab2845308f568f2b9a0356140727356eae9eded8b87fd8cb8024b440c57aee06076128bb32921f584"), false⟩,
  ⟨"na_pubkeys_and_infinity_signature",
   [],
   "abababababababababababababababababababababababababababababababab",
   ("c00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), false⟩,
  ⟨"na_pubkeys_and_na_signature",
   [],
   "abababababababababababababababababababababababababababababababab",
   ("000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000" ++
    "000000000000000000000000000000000000000000000000000000000000000000000000000000000000"), false⟩,
  ⟨"tampered_signature_3d7576f3c0e3570a",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b301803f8b5ac4a1133581fc676dfedc60d891dd5fa99028805e5ea5b08d3491af75d0707adab3b70c6a6a580217bf81",
    "b53d21a4cfd562c469cc81514d4ce5a6b577d8403d32a394dc265dd190b47fa9f829fdd7963afdf972e5e77854051f6f"],
   "abababababababababababababababababababababababababababababababab",
   ("9712c3edd73a209c742b8250759db12549b3eaf43b5ca61376d9f30e2747dbcf842d8b2ac0901d2a093713e20284a7670fcf6954e9ab" ++
    "93de991bb9b313e664785a075fc285806fa5224c82bde146561b446ccfc706a64b8579513cfcffffffff"), false⟩,
  ⟨"tampered_signature_5e745ad0c6199a6c",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a"],
   "0000000000000000000000000000000000000000000000000000000000000000",
   ("b6ed936746e01f8ecf281f020953fbf1f01debd5657c4a383940b020b26507f6076334f91e2366c96e9ab279fb5158090352ea1c5b0c" ++
    "9274504f4f0e7053af24802e51e4568d164fe986834f41e55c8e850ce1f98458c0cfc9ab380bffffffff"), false⟩,
  ⟨"tampered_signature_652ce62f09290811",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b301803f8b5ac4a1133581fc676dfedc60d891dd5fa99028805e5ea5b08d3491af75d0707adab3b70c6a6a580217bf81"],
   "5656565656565656565656565656565656565656565656565656565656565656",
   ("912c3615f69575407db9392eb21fee18fff797eeb2fbe1816366ca2a08ae574d8824dbfafb4c9eaa1cf61b63c6f9b69911f269b664c4" ++
    "2947dd1b53ef1081926c1e82bb2a465f927124b08391a5249036146d6f3f1e17ff5f162f7797ffffffff"), false⟩,
  ⟨"valid_3d7576f3c0e3570a",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b301803f8b5ac4a1133581fc676dfedc60d891dd5fa99028805e5ea5b08d3491af75d0707adab3b70c6a6a580217bf81",
    "b53d21a4cfd562c469cc81514d4ce5a6b577d8403d32a394dc265dd190b47fa9f829fdd7963afdf972e5e77854051f6f"],
   "abababababababababababababababababababababababababababababababab",
   ("9712c3edd73a209c742b8250759db12549b3eaf43b5ca61376d9f30e2747dbcf842d8b2ac0901d2a093713e20284a7670fcf6954e9ab" ++
    "93de991bb9b313e664785a075fc285806fa5224c82bde146561b446ccfc706a64b8579513cfc4ff1d930"), true⟩,
  ⟨"valid_5e745ad0c6199a6c",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a"],
   "0000000000000000000000000000000000000000000000000000000000000000",
   ("b6ed936746e01f8ecf281f020953fbf1f01debd5657c4a383940b020b26507f6076334f91e2366c96e9ab279fb5158090352ea1c5b0c" ++
    "9274504f4f0e7053af24802e51e4568d164fe986834f41e55c8e850ce1f98458c0cfc9ab380b55285a55"), true⟩,
  ⟨"valid_652ce62f09290811",
   ["a491d1b0ecd9bb917989f0e74f0dea0422eac4a873e5e2644f368dffb9a6e20fd6e10c1b77654d067c0618f6e5a7f79a",
    "b301803f8b5ac4a1133581fc676dfedc60d891dd5fa99028805e5ea5b08d3491af75d0707adab3b70c6a6a580217bf81"],
   "5656565656565656565656565656565656565656565656565656565656565656",
   ("912c3615f69575407db9392eb21fee18fff797eeb2fbe1816366ca2a08ae574d8824dbfafb4c9eaa1cf61b63c6f9b69911f269b664c4" ++
    "2947dd1b53ef1081926c1e82bb2a465f927124b08391a5249036146d6f3f1e17ff5f162f779746d830d1"), true⟩]

def checkBls : Run Bool := do
  let dst := "QUUX-V01-CS02-with-BLS12381G2_XMD:SHA-256_SSWU_RO_".toUTF8.toList
  let a ← report "RFC 9380 appendix J.10.1" 5 <| rfc9380Rows.map fun (message, want) =>
    compare s!"hash to G2 of {message.length} characters" do
      let point ← (Bls.hashToCurve message.toUTF8.toList dst).bind Weierstrass.affine
      let (x, y) := point
      let want ← want.mapM fun h => do pure (Value.bytes (← fromHex h))
      pure (.arr ([x.re, x.im, y.re, y.im].map fun c => .bytes (toBe 48 c.val)), .arr want)
  let decodes {α : Type} (decode : List UInt8 → Option α) (rows : List (String × String × Bool)) : List Check :=
    rows.map fun (name, bytes, want) => compare name do pure (.bool (decode (← fromHex bytes)).isSome, .bool want)
  let b ← report "Ethereum's deserialization_G1" 13 (decodes Bls.decodeG1 ethereumG1)
  let c ← report "Ethereum's deserialization_G2" 15 (decodes Bls.decodeG2 ethereumG2)
  -- their suite has one answer for an input refused and a signature that does not verify
  let d ← report "Ethereum's fast_aggregate_verify" 12 <| ethereumAggregates.map fun r => compare r.name do
    let keys ← r.keys.mapM fun k => do pure (← fromHex k)
    let holds := match Bls.verifyAggregate keys (← fromHex r.message) (← fromHex r.signature) with
      | .ok holds => holds
      | .error _ => false
    pure (.bool holds, .bool r.verifies)
  pure (a && b && c && d)

/-! ### Curve rules the vectors do not pin -/

/-- `k` as 32 big-endian bytes. -/
def word (k : Nat) : List UInt8 := toBe 32 k

def secp256k1Rules : List Check :=
  let (p, n) := (Secp256k1.p, Secp256k1.n)
  let g := (0x02 :: word 0x79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798)
  -- a key made so that the signature's point has x = n + 2, which is below p, and `r` is 2
  let wide := (0x02 :: word 0x625159af1865cd851dda09b014280e2a6d5d0fca2fb292c3418aaa4c1593ded0)
  let abc := "abc".toUTF8.toList
  let (int, words) := (Weighed.of (.int 1), Weighed.of (.text "x"))
  let badKey (s : Scheme) := SigningError.invalidKey (.notAPoint s)
  let kind (k : ValueKind) := CurveRefusal.type [.bytes] k .argument
  [ -- signing.md section 1.3
    states "ECDSA: r = 0 and a high s: the range first" (Secp256k1.verifyEcdsa g abc (word 0 ++ word (n - 1)))
      (.error (.invalidEncoding (.signature .secp256k1) .scalarRange)),
    states "ECDSA: a key whose x is p + 1, which reduces to a point's" (Secp256k1.verifyEcdsa (0x02 :: word (p + 1)) abc
      (word 1 ++ word 1)) (.error (badKey .secp256k1)),
    -- SEC 1 section 4.1.4 step 7: the coordinate is reduced modulo n
    states "ECDSA: the point's x is n + 2 and r is 2" (Secp256k1.verifyEcdsa wide abc (word 2 ++ word 5)) (.ok true),
    -- BIP-340's lift_x fails for x at least p
    states "BIP-340: a key whose x is p + 1" (Secp256k1.verifyBip340 (word (p + 1)) (word 0) (word 1 ++ word 1))
      (.error (badKey .bip340)),
    -- conformance.md section 5: the arguments' kinds in order
    states "ecrecover: an integer, then text" (CurveOp.ecrecover.run [int, words]) (.error (kind .int)),
    states "secp256k1_verify: an integer, then text twice" (CurveOp.secp256k1Verify.run [int, words, words])
      (.error (kind .int)),
    states "secp256k1_verify: bytes, an integer, then text"
      (CurveOp.secp256k1Verify.run [Weighed.of (.bytes []), int, words]) (.error (kind .int))]

def sigmaRules : List Check :=
  let g : List UInt8 := 0x02 :: word 0x79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798
  let leaf (pk : List UInt8) := Weighed.of (Value.mapOf [("type", .text "dlog"), ("pk", .bytes pk)])
  let tuple := Weighed.of
    (Value.mapOf (("type", .text "dhtuple") :: ["g", "h", "u", "v"].map fun k => (k, Value.bytes g)))
  let node (type : String) (children : List Weighed) := Weighed.map [("type", .of (.text type)), ("children", .arr children)]
  let threshold (k : Int) (children : List Weighed) :=
    Weighed.map [("k", .of (.int k)), ("type", .of (.text "threshold")), ("children", .arr children)]
  -- one-child connectives around a node
  let nested (n : Nat) (wrap : List Weighed → Weighed) (v : Weighed) := Nat.fold n (fun _ _ v => wrap [v]) v
  let decodes (v : Weighed) := (Sigma.decode v).map fun _ => ()
  let refused (reason : Sigma.PropositionReason) : Except Sigma.SigmaError Unit := .error (.invalidProposition reason)
  -- section 3's heaviest proposition: 255 thresholds over 4096 chains of 61 around a `dhtuple`
  let chain := nested 61 (threshold 1) tuple
  let heaviest := threshold 1 ((List.range 255).map fun i => threshold 1 (List.replicate (if i < 16 then 17 else 16) chain))
  -- 17 `or`s of 241 leaves, the 4097th of them no point
  let ors := List.replicate 16 (node "or" (List.replicate 241 (leaf g))) ++
    [node "or" (List.replicate 240 (leaf g) ++ [leaf []])]
  [ states "the heaviest proposition" heaviest.weight 7900416,
    states "it decodes" (decodes heaviest) (.ok ()),
    states "a leaf one heavier" (decodes (leaf (List.replicate 7900402 0))) (refused (.weight 7900416)),
    states "4097 leaves, the last no point" (decodes (node "and" ors)) (refused (.leaves 4096)),
    states "64 deep" (decodes (nested 63 (node "and") (leaf g))) (.ok ()),
    states "65 deep" (decodes (nested 64 (node "and") (leaf g))) (refused (.depth 64)),
    states "65 deep in the first of two children"
      (decodes (node "and" [nested 63 (node "and") (leaf g), leaf g])) (refused (.depth 64)),
    states "k = 0 at 65 deep: k first" (decodes (threshold 0 [nested 63 (node "and") (leaf g)]))
      (refused (.threshold 0 1)),
    states "k = -1" (decodes (threshold (-1) [leaf g])) (refused (.threshold (-1) 1)),
    states "k = 2^31" (decodes (threshold (2 ^ 31) [leaf g])) (refused .thresholdInteger),
    states "k and children both text: k first" (decodes (Weighed.of (Value.mapOf
      [("type", .text "threshold"), ("k", .text ""), ("children", .text "")]))) (refused .thresholdInteger),
    states "a dhtuple whose g is the identity and v no point: v first" (decodes (Weighed.of (Value.mapOf
      [("type", .text "dhtuple"), ("g", .bytes (List.replicate 33 0)), ("h", .bytes g), ("u", .bytes g), ("v", .bytes [])])))
      (.error (.invalidPoint .v (.width 33 0)))]

/-- Rules that no row of the shared vectors tells from a likely mistake, each stated with its outcome. -/
def edwardsRules : List Check :=
  let multiple (n : Nat) := Edwards25519.mul n Edwards25519.base.point
  let abc := "abc".toUTF8.toList
  let secret := 7
  let key := Edwards25519.encode (multiple secret)
  -- `S = nonce + k secret`, for an `R` given as bytes
  let signed (secret : Nat) (key r : List UInt8) (nonce : Nat) :=
    let k := Edwards25519.reduce (Sha512.hash (r ++ (key ++ abc))).val
    r ++ toLe 32 ((nonce + k.val * secret) % Edwards25519.order)
  let identity := toLe 32 1
  let underIdentity := signed 0 identity (Edwards25519.encode (multiple 5)) 5
  let identityAsR := signed secret key identity 0
  -- `[5]B` and a point of order 8
  let mixed := (Edwards25519.decode (word 0x26e8958fc2b227b045c3f489f2ef98f0d5dfac05d3c63339b13802886d53fc05)).map fun t =>
    signed secret key (Edwards25519.encode (Edwards25519.add (multiple 5) t.point)) 5
  let bytes (b : List UInt8) := Weighed.of (.bytes b)
  -- the identity with the sign of `x = 0`, not a strict encoding
  let signedZero := toLe 32 (2 ^ 255 + 1)
  let unsound (gamma : List UInt8) (s : Nat) := Ecvrf.verify key abc (gamma ++ (List.replicate 16 0 ++ toLe 32 s))
  [ -- signing.md section 1.1
    states "ZIP-215: the identity as the key" (Edwards25519.verify .zip215 identity abc underIdentity) (.ok true),
    states "libsodium: the identity as the key" (Edwards25519.verify .libsodium identity abc underIdentity) (.ok false),
    states "ZIP-215: the identity as R" (Edwards25519.verify .zip215 key abc identityAsR) (.ok true),
    states "libsodium: the identity as R" (Edwards25519.verify .libsodium key abc identityAsR) (.ok false),
    states "ZIP-215: R as p + 1, hashed as given"
      (Edwards25519.verify .zip215 key abc (signed secret key (toLe 32 (Edwards25519.p + 1)) 0)) (.ok true),
    states "ed25519_verify_strict: R with a part of order 8"
      (CurveOp.ed25519VerifyStrict.run [bytes key, bytes abc, bytes (mixed.getD [])]) (.ok (.bool true)),
    -- vrf.md section 1: strict decoding; section 3: the order
    states "VRF: a key with the sign of x = 0" (Ecvrf.verify signedZero abc (List.replicate 80 0))
      (.error .invalidPublicKey),
    states "VRF: a Gamma with the sign of x = 0" (unsound signedZero 0) (.error .invalidGamma),
    states "VRF: a Gamma that is no point and s = L: Gamma first" (unsound (toLe 32 2) Edwards25519.order)
      (.error .invalidGamma),
    states "VRF: a Gamma of small order is a point" (unsound identity 0) (.error .challengeMismatch),
    -- conformance.md section 5: the arguments in order, each its kind and then its width
    states "ecvrf_verify: an integer for alpha and a short proof"
      (CurveOp.ecvrfVerify.run [bytes key, Weighed.of (.int 1), bytes []]) (.error (.type [.bytes] .int .alpha))]

def bn254Rules : List Check :=
  let p := Bn254.p
  let g := word 1 ++ word 2
  let offCurve := word 1 ++ word 3
  let zeros (n : Nat) : List UInt8 := List.replicate n 0
  -- EIP-197's generator of the second group
  let q := word 0x198e9393920d483a7260bfb731fb5d25f1aa493335a9e71297e485b7aef312c2 ++
    word 0x1800deef121f1e76426a00665e5c4479674322d4f75edadd46debd5cd992f6ed ++
    word 0x090689d0585ff075ec9e99ad690c3395bc4b313370b38ef355acdadcd122975b ++
    word 0x12c85ea5db8c6deb4aab71808dcb408fe3d1e7690c43d37b4ce6cc0166fa7daa
  let malformed (r : Bn254.MalformedReason) := Bn254.ZkError.malformed r
  let off (group : Bn254.Group) := Bn254.ZkError.invalidPoint (.notOnCurve group)
  -- the key's `γ` and `δ` a byte short; else a key's encodings, whose points are not reached
  let build (gamma delta : Nat) := (Groth16.Key.build (zeros 64) (zeros 128) (zeros gamma) (zeros delta) []).map fun _ => ()
  let verify (proof : List UInt8) (inputs : List (List UInt8)) := Groth16.verify Groth16.sp1Key proof inputs
  let refused (r : Groth16.MalformedReason) : Except Groth16.Groth16Error Unit := .error (.malformed r)
  let int := Weighed.of (.int 1)
  [ -- zk.md section 1: a point's coordinates in their order, and infinity is all zeros
    states "G1: both coordinates p" (Bn254.add (word p ++ word p) g) (.error (malformed (.nonCanonical .g1X))),
    states "G2: both parts of x are p" (Bn254.pairing [(g, word p ++ (word p ++ zeros 64))])
      (.error (malformed (.nonCanonical .g2XImag))),
    states "G2: both parts of y are p" (Bn254.pairing [(g, zeros 64 ++ (word p ++ word p))])
      (.error (malformed (.nonCanonical .g2YImag))),
    states "G1: x = 0 and y = 1" (Bn254.add (word 0 ++ word 1) g) (.error (off .g1)),
    states "G2: x = 0 and y = 1" (Bn254.pairing [(g, zeros 96 ++ word 1)]) (.error (off .g2)),
    -- each operation's widths, then its points, in argument order
    states "a point and a scalar of the wrong widths" (Bn254.mul (zeros 63) (zeros 31))
      (.error (malformed (.width .g1Point 64 63))),
    states "a pair of the wrong widths" (Bn254.pairing [(zeros 63, zeros 127)])
      (.error (malformed (.width .g1Point 64 63))),
    states "a pair of points off their curves" (Bn254.pairing [(offCurve, zeros 96 ++ word 1)]) (.error (off .g1)),
    states "a pair with the second group's infinity" (Bn254.pairing [(g, zeros 128)]) (.ok true),
    states "the generators' pairing" (Bn254.pairing [(g, q)]) (.ok false),
    -- zk.md section 2: a key's widths in field order, and a proof's checks
    states "a key's gamma and delta of the wrong widths" (build 127 127) (refused (.width (.key .gamma) 128 127)),
    states "B and C the identity" (verify (g ++ zeros 192) []) (.error (.invalidProof (.identity .b))),
    states "A.y is p" (verify (word 1 ++ (word p ++ (q ++ g))) []) (refused (.nonCanonical .aY)),
    states "four inputs, the first of 31 bytes" (verify (g ++ (q ++ g)) (zeros 31 :: List.replicate 3 (zeros 32)))
      (refused (.inputCount 5 4)),
    states "five inputs, the second not below r and the third of 31 bytes"
      (verify (g ++ (q ++ g)) [zeros 32, word p, zeros 31, zeros 32, zeros 32]) (refused (.width (.input 2) 32 31)),
    -- jlvm.md section 6: one array whose elements are not all arrays is itself a pair
    states "bn254_pairing: a pair of an array and an integer" (CurveOp.bn254Pairing.run [Weighed.of (.arr [.arr [], .int 1])])
      (.error (.type [.bytes] .array (.pairG1 0))),
    states "bn254_pairing: a pair of integers" (CurveOp.bn254Pairing.run [Weighed.of (.arr [.int 1, .null])])
      (.error (.type [.bytes] .int (.pairG1 0))),
    states "bn254_pairing: 65 integers, the count first" (CurveOp.bn254Pairing.run (List.replicate 65 int))
      (.error (.crypto (.pairCount 64 65))),
    states "groth16_verify: a key, then an integer and text"
      (CurveOp.groth16Verify.run [Weighed.of (.bytes (zeros 32)), int, Weighed.of (.text "x")])
      (.error (.type [.bytes] .int .publicValues))]

def blsRules : List Check :=
  let abc := "abc".toUTF8.toList
  let zeros (n : Nat) : List UInt8 := List.replicate n 0
  let (identityKey, identity) := (0xc0 :: zeros 47, 0xc0 :: zeros 95)
  -- the generator, and its negative
  let x := (toBe 48 Bls.base.x.val).drop 1
  let (g, minusG) := (0x97 :: x, 0xb7 :: x)
  -- the x of 2 times the generator, small enough that its sum with the modulus has 381 bits, and RFC 9380's first point
  let small := ((Weierstrass.affine (Weierstrass.mul Bls.b 2 Bls.base.point)).map (·.1.val)).getD 0
  let hashed := (Bls.hashToCurve [] "QUUX-V01-CS02-with-BLS12381G2_XMD:SHA-256_SSWU_RO_".toUTF8.toList).bind Weierstrass.affine
  let (re, im) := (hashed.map fun (x, _) => (x.re.val, x.im.val)).getD (0, 0)
  -- a compressed encoding of coordinates, reduced or not, and whether it is a point's
  let compressed (n : Nat) := toBe 48 (2 ^ 383 + n)
  let g1 (x : Nat) : Except Unit Bool := .ok (Bls.decodeG1 (compressed x)).isSome
  let g2 (im re : Nat) : Except Unit Bool := .ok (Bls.decodeG2 (compressed im ++ toBe 48 re)).isSome
  let refused (e : SigningError) : Except SigningError Bool := .error e
  let notInGroup := refused (.invalidKey (.notInGroup .bls))
  let (int, text) := (Weighed.of (.int 1), Weighed.of (.text "x"))
  let bytes (b : List UInt8) := Weighed.of (.bytes b)
  let kind (k : ValueKind) := CurveRefusal.type [.bytes] k .argument
  let op (args : List Weighed) := CurveOp.blsAggregateVerify.run args
  [ -- a coordinate that is not below the modulus is no encoding, though it reduces to a point's
    states "a G1 point's x" (g1 small) (.ok true),
    states "its x and the modulus" (g1 (small + Bls.p)) (.ok false),
    states "a G2 point's x" (g2 im re) (.ok true),
    states "its imaginary part and the modulus" (g2 (im + Bls.p) re) (.ok false),
    states "its real part and the modulus" (g2 im (re + Bls.p)) (.ok false),
    -- signing.md section 1.6: an identity key never verifies, a sum of keys that is the identity included
    states "two keys whose sum is the identity" (Bls.verifyAggregate [g, minusG] abc identity) (.ok false),
    states "no keys and the identity signature" (Bls.verifyAggregate [] abc identity) (.ok false),
    states "no keys and a short signature" (Bls.verifyAggregate [] abc [])
      (refused (.invalidEncoding (.signature .bls) (.width 96 0))),
    states "no keys and a signature that is no point" (Bls.verifyAggregate [] abc (zeros 96))
      (refused (.invalidEncoding (.signature .bls) .notInGroup)),
    states "a short key and a short signature" (Bls.verifyAggregate [[]] abc [])
      (refused (.invalidEncoding (.verifyingKey .bls) (.width 48 0))),
    -- RFC 9380 section 6.6.2's exceptional case, at u = 0, and section 4.1
    states "the map's x at 0, times Z A'" ((Bls.mapToIsogenous 0).map fun (x, _) => x * (Bls.sswuZ * Bls.isoA))
      (some Bls.isoB),
    states "sgn0 of i" (Bls.sgn0 ⟨0, 1⟩) true,
    states "an identity key, then one that is no point" (Bls.verifyAggregate [identityKey, zeros 48] abc identity)
      (refused (.invalidKey (.identity .bls))),
    states "a key that is no point, then an identity" (Bls.verifyAggregate [zeros 48, identityKey] abc identity) notInGroup,
    -- conformance.md section 5: the arguments' kinds in order, a key's in its place
    states "bls_aggregate_verify: keys that are bytes, then an integer" (op [bytes g, int, int])
      (.error (.type [.array] .bytes .keys)),
    states "bls_aggregate_verify: a key that is an integer, then text" (op [Weighed.of (.arr [.int 1]), text, text])
      (.error (kind .int)),
    states "bls_aggregate_verify: an integer for the message, then text" (op [Weighed.of (.arr []), int, text])
      (.error (kind .int)),
    states "bls_aggregate_verify: a short key and an integer for the message"
      (op [Weighed.of (.arr [.bytes []]), int, bytes []]) (.error (kind .int)),
    states "bls_aggregate_verify: no keys" (op [Weighed.of (.arr []), bytes abc, bytes identity]) (.ok (.bool false))]

def checkCurveRules : Run Bool := do
  let a ← report "secp256k1 rules the vectors do not pin" 7 secp256k1Rules
  let b ← report "sigma rules the vectors do not pin" 12 sigmaRules
  let c ← report "Ed25519 and ECVRF rules the vectors do not pin" 11 edwardsRules
  let d ← report "BN254 and Groth16 rules the vectors do not pin" 19 bn254Rules
  let e ← report "BLS rules the vectors do not pin" 19 blsRules
  pure (a && b && c && d && e)

/-! ### signing_v3.json -/

/-- A verification rule of `signing_v3.json`: one defined here, or another scheme's. -/
inductive RowRule where
  | ed25519 (rule : Edwards25519.Rule)
  | secp256k1
  | bip340
  | taggedSchnorr
  | bls
  | other
  deriving DecidableEq, Repr

def RowRule.named : String → Option RowRule
  | "Ed25519" => some (.ed25519 .zip215)
  | "Ed25519-strict" => some (.ed25519 .strict)
  | "Ed25519-libsodium" => some (.ed25519 .libsodium)
  | "secp256k1-ECDSA" => some .secp256k1
  | "BIP-340" => some .bip340
  | "secp256k1-tagged-Schnorr" => some .taggedSchnorr
  | "BLS12-381-PoP" => some .bls
  | "P-256-ECDSA" | "ristretto255-Schnorr" => some .other
  | _ => none

/-- Verification over raw encodings under a rule, or `none` for a rule not defined here. -/
def RowRule.verify : RowRule → Option (List UInt8 → List UInt8 → List UInt8 → Except SigningError Bool)
  | .ed25519 rule => some (Edwards25519.verify rule)
  | .secp256k1 => some Secp256k1.verifyEcdsa
  | .bip340 => some Secp256k1.verifyBip340
  | .taggedSchnorr => some Secp256k1.verifyTagged
  | .bls => some Bls.verify
  | .other => none

/-- A verifying key's decoding alone: its width, then its rules. -/
def RowRule.decodeKey : RowRule → Option (List UInt8 → Except SigningError Unit)
  | .ed25519 _ => some fun key => do
    checkWidth (.verifyingKey .ed25519) 32 key
    discard <| Edwards25519.decodeKey key
  | .secp256k1 => some fun key => do
    checkWidth (.verifyingKey .secp256k1) 33 key
    discard <| (Secp256k1.decodeKey key).mapError .invalidKey
  | .bip340 => some fun key => do
    checkWidth (.verifyingKey .bip340) 32 key
    discard <| Secp256k1.decodeXOnly .bip340 key
  | .taggedSchnorr => some fun key => do
    checkWidth (.verifyingKey .taggedSchnorr) 32 key
    discard <| Secp256k1.decodeXOnly .taggedSchnorr key
  | .bls => some fun key => do
    checkWidth (.verifyingKey .bls) 48 key
    discard <| Bls.decodeKey key
  | .other => none

/-- The argument a refusal is about, as the vectors name it. -/
def partName : SigningError → String
  | .invalidKey _ => "verifyingKey"
  | .invalidEncoding subject _ => match subject with
    | .verifyingKey _ => "verifyingKey"
    | .signature _ | .ecrecoverSignature => "signature"
    | .bip340Message => "message"
    | .ecrecoverDigest => "digest"

def verdictWire : Except SigningError Bool → Value
  | .ok holds => .text (if holds then "valid" else "invalid")
  | .error e => Value.mapOf [("part", .text (partName e)), ("error", e.wire)]

/-- How many rows of a list each rule has; the rules not defined here are counted together. -/
def ruleCounts (label : String) (rules : List RowRule) (want : List (RowRule × Nat)) : IO Bool := do
  let mut ok := true
  for (rule, n) in want do
    let got := (rules.filter (· = rule)).length
    IO.println s!"    {repr rule} {got}"
    ok := (← exactly s!"{label} {repr rule}" got n) && ok
  pure ok

/-- `signing-part`, in a key's decoding: signing keys are not defined here. -/
inductive KeyPart where
  | verifyingKey | signingKey
  deriving DecidableEq

def KeyPart.named : String → Option KeyPart
  | "verifyingKey" => some .verifyingKey
  | "signingKey" => some .signingKey
  | _ => none

def checkSigning (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/signing_v3.json"
  let ruled (key : String) := ((rows file key).getD []).map fun r => (r, (text r "scheme").bind RowRule.named)
  let label (r : Json) := s!"{(text r "scheme").getD "?"} {(text r "name").getD "(unnamed)"}"
  let verification := ruled "verification"
  let a ← report "signing_v3.json verification" 683 <| verification.filterMap fun (r, rule) =>
    match rule with
    | none => some (compare (label r) (throw .unreadableRow))
    | some rule => rule.verify.map fun verify => compare (label r) do
      pure (verdictWire (verify (← bytes r "verifyingKey") (← bytes r "message") (← bytes r "signature")),
        Json.toCanonical (← field r "result"))
  let b ← ruleCounts "verification" (verification.filterMap (·.2))
    [(.ed25519 .zip215, 211), (.ed25519 .strict, 211), (.ed25519 .libsodium, 211), (.secp256k1, 14), (.bip340, 13),
     (.taggedSchnorr, 8), (.bls, 15), (.other, 25)]
  let signatures := (ruled "signing").flatMap fun (r, rule) =>
    ((rows r "keys").getD []).flatMap fun k => ((rows k "signatures").getD []).map fun s => (r, rule, k, s)
  let c ← report "signing_v3.json signatures" 45 <| signatures.filterMap fun (r, rule, k, s) =>
    match rule with
    | none => some (compare (label r) (throw .unreadableRow))
    | some rule => rule.verify.map fun verify => compare (label r) do
      pure (verdictWire (verify (← bytes k "verifyingKey") (← bytes s "message") (← bytes s "signature")), .text "valid")
  let d ← exactly "signatures of the other schemes" (signatures.filter (·.2.1 = some .other)).length 18
  let decodings := (ruled "keyDecoding").map fun row => (row, (text row.1 "part").bind KeyPart.named)
  let keys := (decodings.filter (·.2 ≠ some .signingKey)).map fun (row, part) => (row.1, part *> row.2)
  let e ← report "signing_v3.json verifying keys" 36 <| keys.filterMap fun (r, rule) =>
    match rule with
    | none => some (compare (label r) (throw .unreadableRow))
    | some rule => rule.decodeKey.map fun decode => compare (label r) do
      let got := match decode (← bytes r "bytes") with
        | .ok () => Value.text "accepted"
        | .error e => Value.mapOf [("error", e.wire)]
      pure (got, Json.toCanonical (← field r "result"))
  let f ← exactly "verifying keys of the other schemes" (keys.filter (·.2 = some .other)).length 21
  let j ← exactly "signing keys, left out" (decodings.filter (·.2 = some .signingKey)).length 48
  let derived := (field file "ed25519Bip32").getD .null
  let l ← report "signing_v3.json Ed25519-BIP32 signatures" 3 <| ((rows derived "signatures").getD []).map fun s =>
    compare "under the address's verifying key" do
      let key ← bytes derived "addressVerifyingKey"
      pure (verdictWire (Edwards25519.verify .zip215 key (← bytes s "message") (← bytes s "signature")), .text "valid")
  let h ← report "signing_v3.json proofs of possession" 3 <| ((rows file "blsPop").getD []).map fun r =>
    compare "proof of possession" do
      pure (verdictWire (Bls.verifyPossession (← bytes r "verifyingKey") (← bytes r "proof")), .text "valid")
  let recoveries := ((field file "ecrecover").bind (rows · "recoveries")).getD []
  let g ← report "signing_v3.json ecrecover" 38 <| recoveries.map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      let got := match Secp256k1.ecrecover (← bytes r "digest") (← bytes r "signature") with
        | .ok (some address) => Value.mapOf [("address", .text (Wire.hex address))]
        | .ok none => .text "noKey"
        | .error e => Value.mapOf [("error", e.wire)]
      pure (got, Json.toCanonical (← field r "result"))
  let i ← exactly "addresses of given public keys, left out"
    (((field file "ecrecover").bind (rows · "publicKeys")).getD []).length 34
  pure (a && b && c && d && e && f && g && h && i && j && l)

/-! ### zk_v3.json -/

def checkZk (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/zk_v3.json"
  let each (key : String) (check : Json → Read (Value × Value)) : List Check :=
    ((rows file key).getD []).map fun r => compare s!"{key}: {(text r "name").getD "(unnamed)"}" (check r)
  -- a result is `{field: value}` or `{"error": refusal}`
  let answered {α : Type} (field : String) (encode : α → Value) (r : Except Bn254.ZkError α) : Value :=
    match r with
    | .ok v => Value.mapOf [(field, encode v)]
    | .error e => Value.mapOf [("error", e.wire)]
  let recorded (r : Json) : Read Value := do pure (Json.toCanonical (← field r "result"))
  let recordedPoint (r : Json) : Read Value := do
    let result ← field r "result"
    match ← fieldIf (m := Option) result "point" hexOf with
    | some point => pure (Value.mapOf [("point", .bytes point)])
    | none => recorded r
  let a ← report "zk_v3.json add" 21 <| each "add" fun r => do
    pure (answered "point" .bytes (Bn254.add (← bytes r "a") (← bytes r "b")), ← recordedPoint r)
  let b ← report "zk_v3.json mul" 24 <| each "mul" fun r => do
    pure (answered "point" .bytes (Bn254.mul (← bytes r "point") (← bytes r "scalar")), ← recordedPoint r)
  let c ← report "zk_v3.json pairing" 22 <| each "pairing" fun r => do
    let pairs ← (← rows r "pairs").mapM fun p => do pure (← bytes p "g1", ← bytes p "g2")
    pure (answered "value" .bool (Bn254.pairing pairs), ← recorded r)
  let verified (r : Except Groth16.Groth16Error Unit) : Value :=
    match r with
    | .ok () => .text "verified"
    | .error e => Value.mapOf [("error", e.wire)]
  let d ← report "zk_v3.json sp1Groth16" 31 <| each "sp1Groth16" fun r => do
    let got := Groth16.verifySp1 (← bytes r "programVKey") (← bytes r "publicValues") (← bytes r "proofBytes")
    pure (verified got, ← recorded r)
  -- the one byte 8 has a digest whose low 254 bits are not below the group's order, and whose low 253 are
  let masked ← report "zk_v3.json, the digest's low 253 bits alone" 1 [
    compare "premium: other public values" do
      let r ← (← rows file "sp1Groth16").head?
      let got := Groth16.verifySp1 (← bytes r "programVKey") [8] (← bytes r "proofBytes")
      pure (verified got, verified (.error .pairingCheckFailed))]
  let e ← report "zk_v3.json groth16" 17 <| each "groth16" fun r => do
    let key ← field r "key"
    let ic ← (← rows key "ic").mapM fun b => do pure (← hexOf b)
    let inputs ← (← rows r "inputs").mapM fun b => do pure (← hexOf b)
    let proof ← bytes r "proof"
    let built := Groth16.Key.build (← bytes key "alpha") (← bytes key "beta") (← bytes key "gamma")
      (← bytes key "delta") ic
    pure (verified (do Groth16.verify (← built) proof inputs), ← recorded r)
  pure (a && b && c && d && masked && e)

/-! ### vrf_v3.json -/

/-- A suite: try-and-increment's, defined here, or another. -/
inductive VrfSuite where
  | tai | other
  deriving DecidableEq

def VrfSuite.named : String → Option VrfSuite
  | "ECVRF-EDWARDS25519-SHA512-TAI" => some .tai
  | "ECVRF-EDWARDS25519-SHA512-ELL2" | "ECVRF-ED25519-SHA512-Elligator2 (draft-03)" => some .other
  | _ => none

def checkVrf (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/vrf_v3.json"
  let suited (key : String) := ((rows file key).getD []).map fun r => (r, (text r "suite").bind VrfSuite.named)
  let proofs := (suited "suites").flatMap fun (r, suite) =>
    ((rows r "keys").getD []).flatMap fun k => ((rows k "proofs").getD []).map fun p => (k, p, suite)
  let a ← report "vrf_v3.json proofs" 9 <| (proofs.filter (·.2.2 ≠ some .other)).map fun (k, p, suite) =>
    compare "proof" do
      let .some .tai := suite | throw .unreadableRow
      let beta := Ecvrf.verify (← bytes k "verifyingKey") (← bytes p "alpha") (← bytes p "pi")
      pure (outcome Ecvrf.VrfError.wire (.bytes ·.val) beta, wanted "value" (.bytes (← bytes p "beta")))
  let b ← exactly "proofs of the other suites" (proofs.filter (·.2.2 = some .other)).length 18
  let rejections := suited "rejections"
  let c ← report "vrf_v3.json rejections" 12 <| (rejections.filter (·.2 ≠ some .other)).map fun (r, suite) =>
    compare ((text r "name").getD "(unnamed)") do
      let .some .tai := suite | throw .unreadableRow
      let got := match Ecvrf.verify (← bytes r "verifyingKey") (← bytes r "alpha") (← bytes r "pi") with
        | .ok _ => Value.text "valid"
        | .error e => Value.mapOf [("error", e.wire)]
      pure (got, Json.toCanonical (← field r "result"))
  let d ← exactly "rejections of the other suites" (rejections.filter (·.2 = some .other)).length 24
  pure (a && b && c && d)

/-! ### Sigma protocols: sigma_v1.json, sigma_dilf4s_v2.json and sigma_refusals_v3.json -/

/-- `sigma-kind`: a proof, or what was done to it. -/
inductive SigmaKind where
  | valid | otherMessage | flippedResponse | flippedChallenge | trailingByte | truncated

def SigmaKind.named : String → Option SigmaKind
  | "valid" => some .valid
  | "other-message" => some .otherMessage
  | "flipped-response" => some .flippedResponse
  | "flipped-challenge" => some .flippedChallenge
  | "trailing-byte" => some .trailingByte
  | "truncated" => some .truncated
  | _ => none

/-- Whether Ergo's verdict is ours: its verifier reads a proof of the wrong length, which is malformed here. -/
def SigmaKind.agrees : SigmaKind → Bool
  | .valid | .otherMessage | .flippedResponse | .flippedChallenge => true
  | .trailingByte | .truncated => false

def sigmaWire : Except Sigma.SigmaError Bool → Value
  | .ok holds => .text (if holds then "accepted" else "rejected")
  | .error e => Value.mapOf [("error", e.wire)]

def checkSigma (dir : String) : Run Bool := do
  let outcomes ← readFile s!"{dir}/sigma_refusals_v3.json"
  let surface (r : Json) (k : String) : Read Value := do pure (Json.toValue (← field r k))
  let bytesOf (r : Json) (k : String) : Read (List UInt8) := do
    let .bytes b ← surface r k | throw .unreadableRow
    pure b
  let result (r : Json) : Read (Except Sigma.SigmaError Bool) := do
    pure (Sigma.sigmaVerify (.of (← surface r "proposition")) (← bytesOf r "proof") (← bytesOf r "message"))
  let mut ok := true
  for (name, key) in [("sigma_v1.json", "ergoCases"), ("sigma_dilf4s_v2.json", "dilf4sCases")] do
    let cases := ((rows (← readFile s!"{dir}/{name}") "cases").getD []).map fun r =>
      (r, (text r "kind").bind SigmaKind.named, result r)
    let wants := (rows outcomes key).getD []
    ok := (← exactly s!"{name}, cases" cases.length 120) && ok
    ok := (← exactly key wants.length 120) && ok
    ok := (← report name 120 <| (cases.zip wants).map fun ((r, kind, got), want) =>
      compare s!"{(text r "name").getD "?"} {(text r "kind").getD "?"}" do
        discard <| (kind : Read SigmaKind)
        pure (sigmaWire (← got), Json.toCanonical want)) && ok
    let judged := cases.filter fun (_, kind, _) => kind.any SigmaKind.agrees
    ok := (← report s!"{name}, Ergo's verdicts" 80 <| judged.map fun (r, _, got) =>
      compare s!"{(text r "name").getD "?"} {(text r "kind").getD "?"}" do
        let .bool ergo := Json.toCanonical (← field r "ergo") | throw .unreadableRow
        pure (sigmaWire (← got), sigmaWire (.ok ergo))) && ok
  let refusals ← report "sigma_refusals_v3.json" 21 <| ((rows outcomes "cases").getD []).map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      let proposition ← cbor (← bytes r "proposition")
      pure (sigmaWire (Sigma.sigmaVerify (.of proposition) (← bytes r "proof") (← bytes r "message")),
        Json.toCanonical (← field r "outcome"))
  pure (ok && refusals)

/-! ### jlvm_v6.json -/

/-- An operation defined under Jlvm/Crypto. -/
inductive Operation where
  | hash (op : HashOp)
  | curve (op : CurveOp)
  deriving DecidableEq

def Operation.op : Operation → Op
  | .hash o => o.op
  | .curve o => o.op

def Operation.ofOp (o : Op) : Option Operation := (.hash <$> HashOp.ofOp o) <|> (.curve <$> CurveOp.ofOp o)

/-- An operation's result, or its refusal as `jlvm-error`. -/
def Operation.run (op : Operation) (args : List Weighed) : Except Value Value :=
  match op with
  | .hash o => (o.run args).mapError (Refusal.wire o)
  | .curve o => (o.run args).mapError (CurveRefusal.wire o)

mutual
/-- Whether a program's text names one of these operations, outside `literal`. -/
def namesOp : Json → Bool
  | .obj [(k, a)] => k ≠ "literal" && (((opNamed k).bind Operation.ofOp).isSome || namesOp a)
  | .obj fs => namesOpFields fs
  | .arr xs => namesOpList xs
  | _ => false
def namesOpList : List Json → Bool
  | [] => false
  | x :: xs => namesOp x || namesOpList xs
def namesOpFields : List (String × Json) → Bool
  | [] => false
  | (_, x) :: fs => namesOp x || namesOpFields fs
end

mutual
/-- An argument that needs no evaluator: a literal, a variable that names a member of the data or a binding, or an array
or a map of these. -/
def argument (lookup : VarRef → Option Weighed) : Json → Option Weighed
  | .obj [("literal", x)] => some (.of (Json.toValue x))
  | .obj [("var", .str path)] => (VarRef.parse path).bind lookup
  | .obj [_] => none
  | .obj fs => do pure (.of (Value.mapOf ((← argumentFields lookup fs).map fun (k, v) => (k, v.value))))
  | .arr xs => do pure (.arr (← argumentList lookup xs))
  | j => some (.of (Json.toValue j))
def argumentList (lookup : VarRef → Option Weighed) : List Json → Option (List Weighed)
  | [] => some []
  | x :: xs => do pure ((← argument lookup x) :: (← argumentList lookup xs))
def argumentFields (lookup : VarRef → Option Weighed) : List (String × Json) → Option (List (String × Weighed))
  | [] => some []
  | (k, x) :: fs => do pure ((k, ← argument lookup x) :: (← argumentFields lookup fs))
end

/-- A case that applies one of these operations to arguments that need no evaluator: the operation and them, or `none`
for another case. -/
def direct (c program : Json) : Read (Option (Operation × List Weighed)) := do
  let .obj [(name, .arr args)] := program | pure none
  let some op := (opNamed name).bind Operation.ofOp | pure none
  let data ← (Json.parse (← text c "data")).mapError .json
  if (field c "env").isSome then return none
  let bindings ← fieldIf (m := Read) c "built" fun
    | .obj fs => fs.mapM fun (k, v) => do pure (k, ← built v)
    | _ => throw .unreadableRow
  let lookup : VarRef → Option Weighed
    | .data [k] => some (.of (Json.toValue ((field data k).getD .null)))
    | .bound k [] => (bindings.getD []).lookup k
    | .data _ | .bound _ _ => none
  pure ((argumentList lookup args).map (op, ·))

/-- The cases that use one of these operations inside a contract or a `let`, whose arguments only an evaluator can
give. The last two are among `sigmaRules`. -/
def insideContracts : List String := [
  "contract multisig_wallet: 2 of 3 owners sign",
  "contract multisig_wallet: one owner twice is rejected",
  "contract multisig_wallet: a non-owner does not count",
  "contract multisig_wallet: an unrecoverable signature is an error",
  "contract multisig_wallet: signatures over one call do not authorise another call with the same bytes",
  "contract multisig_wallet: signatures over one call do not authorise other call data",
  "contract merkle_airdrop: a listed claim",
  "contract merkle_airdrop: another amount is rejected",
  "contract sealed_bid_auction: reveal a committed bid",
  "contract sealed_bid_auction: a bid that does not match is rejected",
  "contract crowdfunding: the project claims a funded campaign",
  "contract crowdfunding: a backer cannot claim",
  "contract crowdfunding: a backer refunds a missed goal",
  "contract oracle_pool: update to the median",
  "contract oracle_pool: one datapoint per oracle",
  "contract oracle_pool: datapoints signed for another pool are invalid",
  "contract stealth_address: the receiver spends",
  "contract stealth_address: the proof does not spend another transaction",
  "contract auction_house: a first bid at the reserve",
  "contract auction_house: a late bid extends the end",
  "contract auction_house: settle with no bids returns the item",
  "contract threshold_treasury: 2 of 3 sign",
  "contract threshold_treasury: no replay at the next nonce",
  "dilf4s sigma_verify: 4097 leaves, 17 ors of 241: refused at the 4097th leaf",
  "dilf4s sigma_verify: heavier than the heaviest valid proposition: refused before it is decoded"]

/-- What those that end in one of these operations' refusals record. -/
def insideRefusals : List (String × CurveOp × CurveReason) := [
  ("contract multisig_wallet: an unrecoverable signature is an error", .ecrecover, .noRecoveredKey),
  ("dilf4s sigma_verify: 4097 leaves, 17 ors of 241: refused at the 4097th leaf", .sigmaVerify,
    .refused .argument (.sigma (.invalidProposition (.leaves 4096)))),
  ("dilf4s sigma_verify: heavier than the heaviest valid proposition: refused before it is decoded", .sigmaVerify,
    .refused .argument (.sigma (.invalidProposition (.weight 7900416))))]

/-- A case that runs out of gas before the operation is applied: the limit it runs at, its own or the file's, and what
it records. -/
structure Exhausted where
  name : String
  limit : Nat
  available : Nat
  gasUsed : Nat
  deriving DecidableEq, Repr

/-- Each such case with its limit, all of which was available and is used. -/
def outOfGas : List Exhausted := [
  ("metakit gas oog: poseidon size pre-charge at 400", 32122),
  ("metakit gas oog: sigma_verify threshold below its base at 44999", 283473),
  ("dilf4s proof weight: merkle_verify, 508400 padded digests, at the default limit: out of gas", 16777216)
  ].map fun (name, limit) => ⟨name, limit, limit, limit⟩

/-- What a `jlvm_v6.json` row says the operation did. -/
inductive JlvmOutcome where
  | value (cbor : List UInt8)
  | refused (error : Value)
  | outOfGas (limit available gasUsed : Nat)

def jlvmOutcome (fileLimit : Option Nat) (c : Json) : Read JlvmOutcome := do
  let o ← field c "outcome"
  match field o "cbor", field o "error" with
  | some h, none => pure (.value (← hexOf h))
  | none, some e =>
    if text e "kind" = some "OutOfGas" then
      let limit ← if (field c "gasLimit").isSome then nat c "gasLimit" else fileLimit
      pure (.outOfGas limit (← nat e "available") (← nat c "gasUsed"))
    else pure (.refused (Json.toCanonical e))
  | _, _ => throw .unreadableRow

/-- A case that names one of these operations, read. -/
inductive JlvmCase where
  | run (op : Operation) (args : List Weighed) (want : JlvmOutcome)
  /-- Its arguments need an evaluator. -/
  | inside (want : JlvmOutcome)
  | exhausted (limit available gasUsed : Nat)

def jlvmCase (fileLimit : Option Nat) (c program : Json) : Read JlvmCase := do
  let outcome ← jlvmOutcome fileLimit c
  let some (op, args) ← direct c program | pure (.inside outcome)
  match outcome with
  | .outOfGas limit available gasUsed => pure (.exhausted limit available gasUsed)
  | want => pure (.run op args want)

/-! A program's text that the parser refuses decides its case. `Json.Error` is a kind alone, so each case's whole cause
is stated here: its kind is the parser's, and its rendering is what the row records. -/

/-- `json-syntax-reason`, those the cases have. -/
inductive SyntaxReason where
  | expectedCommaOrBrace | trailingContent

/-- `number-bound`, without the limit. -/
inductive NumberBound where
  | digits (n : Nat)
  | scale (n : Int)
  | exponents (n : Nat)

/-- A refusal of `Json.parse` with what its error holds. -/
inductive TextCause where
  | syntax (offset : Nat) (reason : SyntaxReason)
  | invalidNumber (offset length : Nat) (bound : NumberBound)
  | integerTooWide
  | unpairedSurrogate
  | duplicateKey (key : String)
  | depthExceeded

def TextCause.kind : TextCause → Json.Error
  | .syntax _ _ => .syntax
  | .invalidNumber _ _ _ => .invalidNumber
  | .integerTooWide => .integerTooWide
  | .unpairedSurrogate => .unpairedSurrogate
  | .duplicateKey _ => .duplicateKey
  | .depthExceeded => .depthExceeded

def SyntaxReason.wire : SyntaxReason → Value
  | .expectedCommaOrBrace => .text "expectedCommaOrBrace"
  | .trailingContent => .text "trailingContent"

def NumberBound.wire : NumberBound → Value
  | .digits n => Wire.kind "Digits" [("digits", .int n), ("limit", .int maxDigits)]
  | .scale n => Wire.kind "Scale" [("scale", .int n), ("limit", .int maxDigits)]
  | .exponents n => Wire.kind "Exponents" [("exponents", .int n), ("limit", .int maxJsonExponents)]

/-- The whole `jlvm-error` of a program refused for this cause. Its keys here are short enough to preview whole. -/
def TextCause.wire (cause : TextCause) : Value :=
  let malformed (name : String) (fields : List (String × Value)) :=
    Wire.kind "Malformed" [("reason", Wire.kind "Canonical" [("cause", Wire.kind name fields)])]
  match cause with
  | .syntax offset reason => malformed "JsonSyntax" [("offset", .int offset), ("reason", reason.wire)]
  | .invalidNumber offset length bound =>
    malformed "InvalidNumber" [("offset", .int offset), ("length", .int length), ("bound", bound.wire)]
  | .integerTooWide => malformed "IntegerTooWide" [("limit", .int maxIntegerBits)]
  | .unpairedSurrogate => malformed "UnpairedSurrogate" []
  | .duplicateKey key =>
    malformed "DuplicateKey" [("key", Value.mapOf [("head", .text key), ("length", .int key.utf8ByteSize)])]
  | .depthExceeded => Wire.kind "Limit" [("reason", Wire.kind "CanonicalDepth" [("max", .int maxDepth)])]

/-- Every case whose program the parser refuses, in file order. -/
def refusedTexts : List (String × TextCause) := [
  ("dilf4s input charges: a literal too wide for a value is refused after its exponent's charge: 9e9999",
    .integerTooWide),
  ("dilf4s input charges: a scale past the bound is refused before any exponent charge: 1e10001",
    .invalidNumber 0 7 (.scale (-10001))),
  ("dilf4s input charges: a program's text that is not JSON, at the byte charges, is Malformed",
    .syntax 10 .expectedCommaOrBrace),
  ("dilf4s input charges: the program is read before the data: both not JSON, the program's refusal",
    .syntax 10 .expectedCommaOrBrace),
  ("dilf4s surface: a repeated member name is refused", .duplicateKey "a"),
  ("dilf4s surface: a repeated member name is refused when its first value is null", .duplicateKey "a"),
  ("dilf4s surface: a repeated member name inside a literal is refused", .duplicateKey "a"),
  ("dilf4s surface: a repeated operation name is refused", .duplicateKey "+"),
  ("dilf4s surface: a repeated member name in an object expression is refused", .duplicateKey "k"),
  ("dilf4s surface: a member name with an unpaired surrogate is refused", .unpairedSurrogate),
  ("dilf4s surface: trailing content is refused", .syntax 14 .trailingContent),
  ("dilf4s surface: a literal of 10,001 significant digits is refused", .invalidNumber 22 10001 (.digits 10001)),
  ("dilf4s surface: a path of 10,001 digits is refused", .invalidNumber 8 10001 (.digits 10001)),
  ("dilf4s surface: a literal with a 10,001-digit exponent is refused", .invalidNumber 22 10003 (.digits 10001)),
  ("dilf4s surface: a literal 9e9999, of 33220 bits, is refused", .integerTooWide),
  ("dilf4s surface: a literal -9e9999, of 33220 bits, is refused", .integerTooWide),
  ("dilf4s surface: a literal 1e10000 is refused", .integerTooWide),
  ("dilf4s surface: a literal of 10,000 nines, of 33220 bits, is refused", .integerTooWide),
  ("dilf4s surface: a literal of 10,000 digits times 10^10000 is refused", .integerTooWide),
  ("dilf4s surface: a path written 9e9999 is refused", .integerTooWide),
  ("dilf4s surface: text nested 257 levels deep is Limit", .depthExceeded),
  ("dilf4s JSON exponent budget: a program past it is refused", .invalidNumber 11740 6 (.exponents 16778322))]

/-- The cases run, by operation. -/
def operationCounts : List (Operation × Nat) := [
  (.hash (.digest .sha256), 29), (.hash (.digest .sha3_256), 29), (.hash (.digest .keccak256), 29),
  (.hash (.digest .blake2b256), 29), (.hash .poseidon, 38), (.hash .pmtVerify, 55), (.hash .merkleVerify, 34),
  (.hash .merkleConsistencyVerify, 29), (.hash .trieVerify, 69), (.hash .triePrefixVerify, 32),
  (.hash .trieRangeVerify, 36),
  (.curve .secp256k1Verify, 29), (.curve .bip340Verify, 30), (.curve .ecrecover, 27), (.curve .schnorrVerify, 36),
  (.curve .sigmaVerify, 76), (.curve .ed25519Verify, 34), (.curve .ed25519VerifyStrict, 34), (.curve .ecvrfVerify, 33),
   (.curve .bn254Add, 31), (.curve .bn254Mul, 33), (.curve .bn254Pairing, 34), (.curve .groth16Verify, 37),
   (.curve .blsVerify, 34), (.curve .blsAggregateVerify, 35)]

def checkJlvm (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/jlvm_v6.json"
  let programs := ((rows file "cases").getD []).map fun c => (c, (text c "program").map Json.parse)
  let unparsed := programs.filterMap fun (c, program) => match program with
    | some (.ok _) => none
    | some (.error e) => some ((text c "name").getD "(unnamed)", c, some e)
    | none => some ((text c "name").getD "(unnamed)", c, none)
  let named := programs.filterMap fun (c, program) => match program with
    | some (.ok program) => if namesOp program then some (c, program) else none
    | some (.error _) | none => none
  let cases := named.map fun (c, program) =>
    ((text c "name").getD "(unnamed)", jlvmCase (nat file "gasLimit") c program)
  let inside := cases.filterMap fun (name, c) => match c with
    | .ok (.inside want) => some (name, want)
    | .ok (.run _ _ _) | .ok (.exhausted _ _ _) | .error _ => none
  let exhausted := cases.filterMap fun (name, c) => match c with
    | .ok (.exhausted limit available gasUsed) => some (Exhausted.mk name limit available gasUsed)
    | .ok (.run _ _ _) | .ok (.inside _) | .error _ => none
  let run := cases.filterMap fun (name, c) => match c with
    | .ok (.run op args want) => some (name, op, args, want)
    | .ok (.inside _) | .ok (.exhausted _ _ _) | .error _ => none
  let unread := cases.filterMap fun (name, c) => match c with
    | .error e => some (Check.mk name (some e))
    | .ok _ => none
  let result (op : Operation) (args : List Weighed) : Value := outcome id (.bytes ∘ Cbor.encode) (op.run args)
  let checks := run.map fun (name, op, args, want) => compare name <| match want with
    | .value b => pure (result op args, wanted "value" (.bytes b))
    | .refused e => pure (result op args, wanted "error" e)
    | .outOfGas _ _ _ => throw .otherOutcome
  let a ← report "jlvm_v6.json operations" 912 (checks ++ unread)
  let values := (run.filter fun (_, _, _, o) => match o with
    | .value _ => true
    | .refused _ | .outOfGas _ _ _ => false).length
  IO.println s!"  {values} values, {run.length - values} refusals; by operation:"
  let mut ok ← exactly "values" values 150
  for (op, want) in operationCounts do
    let got := (run.filter fun (_, o, _, _) => o = op).length
    IO.println s!"    {op.op.wire} {got}"
    ok := (← exactly op.op.wire got want) && ok
  let b ← exactly "cases that name one of these operations" named.length 940
  let c ← exactNames "inside contracts, not run" (inside.map (·.1)) insideContracts
  let e ← report "jlvm_v6.json refusals inside contracts, as recorded" 3 <| inside.filterMap fun (name, want) =>
    match want with
    | .value _ => none
    | .refused recorded => some <| compare name do
      let (op, reason) ← insideRefusals.lookup name
      pure (recorded, CurveRefusal.wire op (.crypto reason))
    | .outOfGas _ _ _ => some (compare name (throw .otherOutcome))
  let f ← exactNames "programs refused as text" (unparsed.map (·.1)) (refusedTexts.map (·.1))
  let g ← report "jlvm_v6.json programs refused as text" 22 <| unparsed.map fun (name, c, parsed) => compare name do
    let cause ← refusedTexts.lookup name
    unless cause.kind = (← parsed) do throw .otherOutcome
    let .refused recorded ← jlvmOutcome (nat file "gasLimit") c | throw .otherOutcome
    pure (cause.wire, recorded)
  let d ← exactNames "out of gas, not run" exhausted outOfGas
  pure (a && ok && b && c && d && e && f && g)

/-! ### zk_jlvm_v6.json -/

/-- The calls whose proof is pinned. -/
def provedCalls : List String := ["contract multisig_wallet: 2 of 3 owners sign"]

/-- Each pinned proof of the guest verifies under the guest's key, and only for its own public values. -/
def checkZkJlvm (dir : String) : Run Bool := do
  let file ← readFile s!"{dir}/zk_jlvm_v6.json"
  let calls := (rows file "calls").getD []
  let proved := calls.filter fun c => (field c "proofBytes").isSome
  let named ← exactNames "calls with a proof" (proved.map fun c => (text c "name").getD "(unnamed)") provedCalls
  let count ← exactly "calls" calls.length 10
  let flipped (b : List UInt8) := b.dropLast ++ (b.getLast?.map (· ^^^ 1)).toList
  let checks := proved.flatMap fun c =>
    let verify (what : String) (key values : List UInt8 → List UInt8) (holds : Bool) := compare what do
      let args := [key (← bytes file "programVKey"), values (← bytes c "publicValues"), ← bytes c "proofBytes"]
      let got := (Operation.curve .groth16Verify).run (args.map fun b => .of (.bytes b))
      pure (outcome id id got, wanted "value" (.bool holds))
    [verify "the guest's proof" id id true, verify "other public values" id flipped false,
      verify "another key" flipped id false]
  let a ← report "zk_jlvm_v6.json groth16_verify" 3 checks
  pure (named && count && a)

def main (args : List String) : IO UInt32 := do
  let dir := args.headD "../shared/vectors"
  let start ← IO.monoMsNow
  let results ← [checkPublished, checkRules, checkHashing dir, checkMerkle dir, checkTrie dir, checkPoseidon dir,
    checkRefusals dir, checkBip340, checkEdwards, checkBls, checkCurveRules, checkSigning dir, checkVrf dir, checkZk dir,
    checkSigma dir, checkJlvm dir, checkZkJlvm dir].mapM fun check => do
      let ok ← match ← check.run with
        | .ok ok => pure ok
        | .error e => IO.println s!"  FAIL {e.render}"; pure false
      IO.println s!"  ({(← IO.monoMsNow) - start} ms)"
      pure ok
  let ok := results.all id
  IO.println (if ok then "all checks pass" else "FAILED")
  pure (if ok then 0 else 1)
