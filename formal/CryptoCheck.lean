import Jlvm.Crypto.Wire

/-
Runs the hash functions and the hash-based proof verifiers (Jlvm/Crypto) against published test values and the shared
vectors: every row whose arguments can be read without evaluating a program, each expected value and each refusal
compared whole. The rows left out are counted, and named where a file mixes them in, exactly.
-/

open Jlvm Jlvm.Crypto Jlvm.Json

/-! ### Reading rows -/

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

/-- A field that may be absent: `none` only when it is there and cannot be read. -/
def fieldIf {α : Type} (j : Json) (k : String) (read : Json → Option α) : Option (Option α) :=
  match field j k with
  | none => some none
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

def cbor (b : List UInt8) : Option Value := (Cbor.decode b).toOption

def digest (j : Json) (k : String) : Option Digest := do (digestOf (← bytes j k)).toOption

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
def built (j : Json) : Option Weighed := do
  let leaf ← cbor (← bytes j "leaf")
  let steps ← fieldIf j "steps" fun | .arr xs => some xs | _ => none
  (steps.getD []).foldlM (init := Weighed.of leaf) fun v step => do
    match field step "copies" with
    | some _ => pure (.arr (List.replicate (← nat step "copies") v))
    | none =>
      let template ← cbor (← bytes step "template")
      pure (Nat.fold (← nat step "times") (fun _ _ v => fill v template) v)

/-! ### Comparing -/

/-- A row's comparison: its name, and what it gave and what it should have, `none` for a row that cannot be read. -/
structure Check where
  name : String
  result : Option (Value × Value)

def Check.failure (c : Check) : Option String :=
  match c.result with
  | none => some s!"{c.name}: unreadable row"
  | some (got, want) =>
    if got = want then none else some s!"{c.name}: got {Wire.hex (Cbor.encode got)}, want {Wire.hex (Cbor.encode want)}"

def compare (name : String) (result : Option (Value × Value)) : Check := ⟨name, result⟩

def compareDigest (name : String) (result : Option (Digest × Digest)) : Check :=
  ⟨name, result.map fun (got, want) => (Wire.digest got, Wire.digest want)⟩

/-- Prints a group's result; it passes when every check does and there are exactly `expected` of them. -/
def report (group : String) (expected : Nat) (checks : List Check) : IO Bool := do
  let failures := checks.filterMap Check.failure
  IO.println s!"{group}: {checks.length} checks, {checks.length - failures.length} pass, {failures.length} fail"
  for f in failures.take 20 do IO.println s!"  FAIL {f}"
  if checks.length ≠ expected then IO.println s!"  FAIL count: got {checks.length}, want {expected}"
  pure (failures.isEmpty && checks.length = expected)

def exactly (label : String) (got want : Nat) : IO Bool := do
  if got ≠ want then IO.println s!"  FAIL {label}: got {got}, want {want}"
  pure (got = want)

/-- A set of names, reported and matched exactly, in file order. -/
def exactNames (label : String) (got want : List String) : IO Bool := do
  IO.println s!"  {label}: {got.length}"
  if got ≠ want then IO.println s!"  FAIL {label}: got {got}"
  pure (got = want)

def readFile (path : String) : IO Json := do
  match Json.parse (← IO.FS.readFile path) with
  | .ok j => pure j
  | .error e => throw (IO.userError s!"{path}: {e.name}")

/-! ### Published values -/

def algorithms : List Algorithm := [.sha256, .sha3_256, .keccak256, .blake2b256]

/-- An algorithm by the name the specs and vectors write (`hash-algorithm`). -/
def algorithmNamed : String → Option Algorithm
  | "SHA-256" => some .sha256
  | "SHA3-256" => some .sha3_256
  | "Keccak-256" => some .keccak256
  | "BLAKE2b-256" => some .blake2b256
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

def checkPublished : IO Bool := do
  let checks := algorithms.flatMap fun a =>
    let got := exampleMessages.map a.hash ++ [everyLength a]
    let want := published a
    if got.length ≠ want.length then [compare s!"{repr a}" none]
    else (got.zip want).zipIdx.map fun ((got, want), i) =>
      compareDigest s!"{repr a} {i}" do pure (got, ← (digestOf (← fromHex want)).toOption)
  let hashes ← report "published digests" 24 checks
  let usable := [Poseidon.params2, Poseidon.params3, Poseidon.params4, Poseidon.params5].map fun p =>
    compare s!"Poseidon width {p.width}" (some (.bool p.usable, .bool true))
  let constants ← report "Poseidon constants usable" 4 usable
  pure (hashes && constants)

/-! ### Rules the vectors do not pin -/

/-- An outcome against the one a rule states. -/
def states {ε α : Type} [BEq ε] [BEq α] (name : String) (got want : Except ε α) : Check :=
  let same := match got, want with
    | .ok a, .ok b => a == b
    | .error a, .error b => a == b
    | .ok _, .error _ | .error _, .ok _ => false
  compare name (some (.bool same, .bool true))

/-- Rules of the specs that no row of the shared vectors tells from a likely mistake, each stated with its outcome. -/
def checkRules : IO Bool := do
  let zeros : Digest := ⟨List.replicate 32 0, by decide⟩
  let ones : Digest := ⟨List.replicate 32 1, by decide⟩
  let hashing := Merkle.Profile.tagged
  let two := hashing.node zeros ones
  let consistency (o n : Digest) (oldSize newSize : Nat) (path : List Digest) :=
    Merkle.verifyConsistency hashing o n { oldSize, newSize, path }
  let bad := Weighed.of .null
  let bytes (d : Digest) := Weighed.of (.bytes d.val)
  let int (n : Int) := Weighed.of (.int n)
  let words (n : Nat) := Weighed.of (.arr (List.replicate n (.bytes zeros.val)))
  let head := Weighed.of (Value.mapOf [("root", .bytes zeros.val), ("size", .int 1)])
  let fixed (n : Int) := Weighed.of (Value.mapOf [("fixed", .int n)])
  let heavy := Weighed.of (.bytes (List.replicate maxProofWeight 0))
  let poseidonMerkle (role : Role) (e : PoseidonMerkleError) := Refusal.crypto (.refused role (.poseidonMerkle e))
  report "rules the vectors do not pin" 14 [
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
    states "a Poseidon Merkle depth of 0" (PoseidonMerkle.verify 0 0 ⟨0, []⟩ 0) (.error (.depth (.of 0))),
    states "a Poseidon Merkle depth of 257" (PoseidonMerkle.verify 0 0 ⟨0, []⟩ 257) (.error (.depth (.of 257))),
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

def checkHashing (dir : String) : IO Bool := do
  let file ← readFile s!"{dir}/canonical_encoding_v4.json"
  let digests := (rows file "digests").getD []
  let taggedRows := (rows file "taggedHash").getD []
  let ours (r : Json) : Bool := ((text r "algorithm").bind algorithmNamed).isSome
  let a ← report "canonical_encoding_v4.json digests" 12 <| (digests.filter ours).map fun r =>
    compareDigest "digest" do
      pure ((← algorithmNamed (← text r "algorithm")).hash (← bytes r "message"), ← digest r "digest")
  let b ← report "canonical_encoding_v4.json taggedHash" 12 <| (taggedRows.filter ours).map fun r =>
    compareDigest "tagged hash" do
      pure (tagged (← algorithmNamed (← text r "algorithm")) (← text r "tag") (← bytes r "message"), ← digest r "digest")
  let c ← exactly "digests of the 64-byte functions" (digests.filter (!ours ·)).length 9
  let d ← exactly "tagged hashes of the 64-byte functions" (taggedRows.filter (!ours ·)).length 9
  let accepted := ((rows file "json").getD [] ++ (rows file "model").getD []).filter fun r => (field r "contentHash").isSome
  let e ← report "canonical_encoding_v4.json contentHash" 82 <| accepted.map fun r =>
    compareDigest "content hash" do
      let v ← cbor (← bytes r "cbor")
      pure (tagged .sha256 (← text file "contentHashTag") (Cbor.encode v), ← digest r "contentHash")
  pure (a && b && c && d && e)

/-! ### merkle_v3.json -/

def outcome {ε α : Type} (refusal : ε → Value) (value : α → Value) : Except ε α → Value
  | .ok x => Value.mapOf [("value", value x)]
  | .error e => Value.mapOf [("error", refusal e)]

/-- The value a row's own field should give, in `outcome`'s form. -/
def wanted (key : String) (v : Value) : Value := Value.mapOf [(key, v)]

def accepted (_ : Unit) : Value := .text "accepted"

def checkMerkle (dir : String) : IO Bool := do
  let file ← readFile s!"{dir}/merkle_v3.json"
  let leaves := ((rows file "leaves").bind (·.mapM hexOf)).getD []
  let leafHashes := ((rows file "leafHashes").bind (·.mapM hexOf)).getD []
  let a ← report "merkle_v3.json leafHashes" 8 <| (leaves.zip leafHashes).map fun (leaf, want) =>
    compareDigest "leaf hash" do pure (Merkle.Profile.tagged.leaf leaf, ← (digestOf want).toOption)
  let trees := (rows file "trees").getD []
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
      let checked : Except MerkleError Nat := do
        let proof ← Merkle.decodeInclusion (.of proof)
        Merkle.verifyInclusion p root leaf proof
        pure proof.index
      pure (outcome MerkleError.wire (.int ·) checked, wanted "value" (.int i))
  let d ← report "merkle_v3.json consistency proofs" 90 <| each fun (p, root, _, consistency) t =>
    ((rows t consistency).getD []).zipIdx.map fun (proof, m) => compare consistency do
      let proof ← cbor (← hexOf proof)
      let root ← digest t root
      let checked : Except MerkleError Nat := do
        let proof ← Merkle.decodeConsistency (.of proof)
        Merkle.verifyConsistency p (Merkle.treeHash p (hashes p m)) root proof
        pure proof.oldSize
      pure (outcome MerkleError.wire (.int ·) checked, wanted "value" (.int m))
  let e ← report "merkle_v3.json valueCommitments" 24 <| ((rows file "valueCommitments").getD []).flatMap fun r =>
    [compare "commitment" do
      pure (.bytes (commit (← cbor (← bytes r "cbor"))), .bytes (← bytes r "commitment")),
     compareDigest "its leaf hash" do
      pure (Merkle.Profile.tagged.leaf (commit (← cbor (← bytes r "cbor"))), ← digest r "leafHash")]
  let f ← report "merkle_v3.json commitmentLimits" 8 <| ((rows file "commitmentLimits").getD []).map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      let v ← cbor (← bytes r "value")
      let steps := (field r "steps").toList.map ("steps", ·)
      let v ← built (.obj (("leaf", .str (Wire.hex (Cbor.encode v))) :: steps))
      let want ← match field r "outcome" with
        | some (.str "accepted") => (wanted "value" ∘ .bytes) <$> bytes r "commitment"
        | some o => (wanted "error" ∘ Json.toCanonical) <$> field o "encodeError"
        | none => none
      pure (outcome (fun e => tooLargeWire e.limit) .bytes (commitWithin v (← nat r "maxBytes")), want)
  let g ← report "merkle_v3.json malformed" 13 <| ((rows file "malformed").getD []).map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      let proof ← Weighed.of <$> cbor (← bytes r "cbor")
      let decoded ← match ← text r "kind" with
        | "inclusion" => some ((Merkle.decodeInclusion proof).map fun _ => ())
        | "consistency" => some ((Merkle.decodeConsistency proof).map fun _ => ())
        | _ => none
      pure (outcome MerkleError.wire accepted decoded, wanted "error" (Json.toCanonical (← field r "error")))
  pure (a && b && c && d && e && f && g)

/-! ### trie_v4.json -/

def modeOf (j : Json) : Option KeyMode := do
  match field j "fixed", field j "variable" with
  | some _, none => (Trie.fixedMode (← int j "fixed")).toOption
  | none, some _ => (Trie.variableMode (← int j "variable")).toOption
  | _, _ => none

/-- A listing as the vectors write it: keys as bytes, with their values' hashes. -/
def listingWire (l : Trie.Listing) : Value :=
  .arr (l.map fun (key, value) => .arr [.bytes (Trie.pack key), Wire.digest value])

def listed (r : Json) : Option Value := do
  let entries ← (← rows r "entries").mapM fun e => do
    pure (Value.arr [.bytes (← bytes e "key"), Wire.digest (← digest e "valueHash")])
  pure (.arr entries)

def notCovered : Value := .text "notCovered"

def checkTrie (dir : String) : IO Bool := do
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
  let proven (f : Json) : Option Trie.Proof := do
    let proof ← field f "proof"
    let decoded ← (Trie.decodeProof (.of (← cbor (← bytes proof "cbor")))).toOption
    (Trie.verify (← modeOf (← field f "mode")) (← digest f "root") decoded).toOption
    pure decoded
  let answers (key : String) (answer : KeyMode → Trie.Proof → Json → Option (Value × Value)) : List Check :=
    fixtures.flatMap fun f =>
      ((((field f "proof").bind (rows · key))).getD []).map fun r =>
        compare s!"{(text f "name").getD "(unnamed)"} {key}" do
          answer (← modeOf (← field f "mode")) (← proven f) r
  let c ← report "trie_v4.json lookups" 29 <| answers "lookups" fun mode p r => do
    let got := match Trie.lookup p (← (Trie.keyPath mode (← bytes r "key")).toOption) with
      | .present h => Value.mapOf [("present", Wire.digest h)]
      | .absent => .text "absent"
      | .notCovered => notCovered
    pure (got, Json.toCanonical (← field r "result"))
  let listing (q : Trie.Query) (p : Trie.Proof) : Value := ((Trie.list q p).map listingWire).getD notCovered
  let d ← report "trie_v4.json prefixListings" 2 <| answers "prefixListings" fun _ p r => do
    pure (listing (Trie.prefixQuery (Trie.bits (← bytes r "prefix"))) p, ← listed r)
  let e ← report "trie_v4.json rangeListings" 21 <| answers "rangeListings" fun _ p r => do
    let upper ← fieldIf r "until" hexOf
    let want ← match ← field r "result" with
      | .str "notCovered" => some notCovered
      | result => listed result
    pure (listing (Trie.rangeQuery (Trie.bits (← bytes r "from")) (upper.map Trie.bits)) p, want)
  let f ← report "trie_v4.json malformed" 18 <| ((rows file "malformed").getD []).map fun r =>
    compare ((text r "name").getD "(unnamed)") do
      let proof ← Weighed.of <$> cbor (← bytes r "cbor")
      let mode ← modeOf (← field r "mode")
      let root ← digest r "root"
      let checked := do Trie.verify mode root (← Trie.decodeProof proof)
      pure (outcome TrieError.wire accepted checked, wanted "error" (Json.toCanonical (← field r "error")))
  pure (a && b && c && d && e && f)

/-! ### poseidon_v1.json -/

def checkPoseidon (dir : String) : IO Bool := do
  let file ← readFile s!"{dir}/poseidon_v1.json"
  let number (j : Json) (k : String) : Option Poseidon.Fr := do element (← decimal (← field j k))
  let same (got want : Poseidon.Fr) : Value × Value := (.int got.val, .int want.val)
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
    pure (same (PoseidonMerkle.treeRoot (← nat tree "depth") (← leaves)) (← number tree "root"))]
  let c ← report "poseidon_v1.json proofs" 3 <| ((rows tree "proofs").getD []).map fun r => compare "proof" do
    let position ← (field r "position").bind decimal
    let siblings ← (← rows r "siblings").mapM fun x => (decimal x).bind element
    let leaf := ((← leaves).lookup position).getD 0
    let holds := PoseidonMerkle.verify (← number tree "root") leaf ⟨position, siblings⟩ (← nat tree "depth")
    pure (outcome PoseidonMerkleError.wire .bool holds, wanted "value" (.bool true))
  let d ← report "poseidon_v1.json builds" 5 <| ((rows file "builds").getD []).map fun r => compare "build" do
    let entries ← (← rows r "entries").mapM fun e => do pure (← decimal (← field e "position"), ← number e "leaf")
    -- a later entry for a position replaces an earlier one
    let last := entries.foldl (fun acc (i, x) => (i, x) :: acc.filter (·.1 ≠ i)) []
    pure (same (PoseidonMerkle.treeRoot (← nat r "depth") last) (← number r "root"))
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

def runProofCheck (r : Json) : ProofCheck → Option Value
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
    let upper ← fieldIf r "until" hexOf
    let checked := Trie.checkRange (← mode) (← bytes r "root") (← bytes r "from") upper (← entries) (← input)
    pure (trie (checked.map some))
  | .poseidonProof => do
    pure (rowOutcome "poseidonMerkle" PoseidonMerkleError.wire ((PoseidonMerkle.decodeProof (← input)).map fun _ => none))
where
  input : Option Weighed := (field r "input").bind built
  claim : Option (Option Weighed) := fieldIf r "claim" built
  mode : Option KeyMode := (field r "mode").bind modeOf
  entries : Option (List (List UInt8 × Weighed)) := do
    (← rows r "entries").mapM fun e => do pure (← bytes e "key", ← built (← field e "value"))
  merkle := rowOutcome "merkle" MerkleError.wire
  trie := rowOutcome "trie" TrieError.wire

def checkRefusals (dir : String) : IO Bool := do
  let file ← readFile s!"{dir}/refusals_v3.json"
  let cases := ((rows file "cases").getD []).map fun r => (r, (text r "check").bind RowCheck.named)
  let versioned := cases.filter fun (_, c) => match c with
    | some .versionedTrie => true
    | some (.proof _) | none => false
  let checks := cases.filterMap fun (r, c) =>
    let name := (text r "name").getD "(unnamed)"
    match c with
    | some .versionedTrie => none
    | none => some (compare name none)
    | some (.proof check) => some <| compare name do
      let want := Value.mapOf
        [("outcome", Json.toCanonical (← field r "outcome")), ("holds", Json.toCanonical ((field r "holds").getD .null))]
      pure (← runProofCheck r check, want)
  let a ← report "refusals_v3.json proof checks" 80 checks
  let b ← exactly "the versioned trie's checks" versioned.length 43
  pure (a && b)

/-! ### jlvm_v6.json -/

mutual
/-- Whether a program's text names one of these operations, outside `literal`. -/
def namesOp : Json → Bool
  | .obj [(k, a)] => k ≠ "literal" && (((opNamed k).bind HashOp.ofOp).isSome || namesOp a)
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

/-- A case that applies one of these operations to arguments that need no evaluator: the operation and them. -/
def direct (c program : Json) : Option (HashOp × List Weighed) := do
  let .obj [(name, .arr args)] := program | none
  let op ← (opNamed name).bind HashOp.ofOp
  let data ← (Json.parse (← text c "data")).toOption
  if (field c "env").isSome then none
  let bindings ← fieldIf c "built" fun
    | .obj fs => fs.mapM fun (k, v) => do pure (k, ← built v)
    | _ => none
  let lookup : VarRef → Option Weighed
    | .data [k] => some (.of (Json.toValue ((field data k).getD .null)))
    | .bound k [] => (bindings.getD []).lookup k
    | .data _ | .bound _ _ => none
  pure (op, ← argumentList lookup args)

/-- The cases that use one of these operations inside a contract, whose arguments only an evaluator can give. -/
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
  "contract oracle_pool: update to the median",
  "contract oracle_pool: one datapoint per oracle",
  "contract oracle_pool: datapoints signed for another pool are invalid",
  "contract threshold_treasury: 2 of 3 sign",
  "contract threshold_treasury: no replay at the next nonce"]

/-- The cases that run out of gas before the operation is applied. -/
def outOfGas : List String := [
  "metakit gas oog: poseidon size pre-charge at 400",
  "dilf4s proof weight: merkle_verify, 508400 padded digests, at the default limit: out of gas"]

/-- What a `jlvm_v6.json` row says the operation did. -/
inductive JlvmOutcome where
  | value (cbor : List UInt8)
  | refused (error : Value)
  | outOfGas

def jlvmOutcome (c : Json) : Option JlvmOutcome := do
  let o ← field c "outcome"
  match field o "cbor", field o "error" with
  | some h, none => .value <$> hexOf h
  | none, some e =>
    if text e "kind" = some "OutOfGas" then some .outOfGas else some (.refused (Json.toCanonical e))
  | _, _ => none

def checkJlvm (dir : String) : IO Bool := do
  let file ← readFile s!"{dir}/jlvm_v6.json"
  let named := ((rows file "cases").getD []).filterMap fun c => do
    let program ← (Json.parse (← text c "program")).toOption
    if namesOp program then some (c, program) else none
  let name (c : Json) := (text c "name").getD "(unnamed)"
  let split := named.map fun (c, program) => (c, direct c program, jlvmOutcome c)
  let inside := split.filterMap fun (c, d, _) => if d.isNone then some (name c) else none
  let exhausted := split.filterMap fun (c, d, o) => match d, o with
    | some _, some .outOfGas => some (name c)
    | _, _ => none
  let run := split.filterMap fun (c, d, o) => match d, o with
    | none, _ | some _, some .outOfGas => none
    | some (op, args), o => some (c, op, args, o)
  let result (op : HashOp) (args : List Weighed) : Value := outcome (Refusal.wire op) (.bytes ∘ Cbor.encode) (op.run args)
  let checks := run.map fun (c, op, args, o) => compare (name c) <| o.bind fun
    | .value b => some (result op args, wanted "value" (.bytes b))
    | .refused e => some (result op args, wanted "error" e)
    | .outOfGas => none
  let a ← report "jlvm_v6.json operations" 409 checks
  let values := (run.filter fun (_, _, _, o) => match o with
    | some (.value _) => true
    | some (.refused _) | some .outOfGas | none => false).length
  IO.println s!"  {values} values, {run.length - values} refusals; by operation:"
  let mut ok := true
  for (op, want) in ([(.digest .sha256, 29), (.digest .sha3_256, 29), (.digest .keccak256, 29), (.digest .blake2b256, 29),
      (.poseidon, 38), (.pmtVerify, 55), (.merkleVerify, 34), (.merkleConsistencyVerify, 29), (.trieVerify, 69),
      (.triePrefixVerify, 32), (.trieRangeVerify, 36)] : List (HashOp × Nat)) do
    let got := (run.filter fun (_, o, _, _) => o = op).length
    IO.println s!"    {op.op.wire} {got}"
    ok := (← exactly op.op.wire got want) && ok
  let b ← exactly "cases that name one of these operations" named.length 426
  let c ← exactNames "inside contracts, not run" inside insideContracts
  let d ← exactNames "out of gas, not run" exhausted outOfGas
  pure (a && ok && b && c && d)

def main (args : List String) : IO UInt32 := do
  let dir := args.headD "../shared/vectors"
  let start ← IO.monoMsNow
  let results ← [checkPublished, checkRules, checkHashing dir, checkMerkle dir, checkTrie dir, checkPoseidon dir, checkRefusals dir,
    checkJlvm dir].mapM fun check => do
      let ok ← check
      IO.println s!"  ({(← IO.monoMsNow) - start} ms)"
      pure ok
  let ok := results.all id
  IO.println (if ok then "all checks pass" else "FAILED")
  pure (if ok then 0 else 1)
