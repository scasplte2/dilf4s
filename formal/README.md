# formal: a Lean 4 model of the JLVM

A Lean 4 executable model of the JLVM (docs/specs/jlvm.md): the semantics and proofs in Lean, with the model as an oracle
for the production implementations. It evaluates all 92 operations with their gas, and runs every case of the pinned JLVM
vectors. Lean core only (no Batteries, no Mathlib), toolchain pinned in `lean-toolchain`.

What is proved is about the evaluator (that it ends, what its gas bounds, how values are measured, what a name reads),
the canonical encoding (that a value or a program has one encoding, which reads back) and the proofs built on hashes
(what an accepted Merkle, trie or Poseidon proof means: [Proofs built on hashes](#proofs-built-on-hashes)). The rest of
the cryptography is defined and tested, not proved sound. No theorem says that a hash resists collisions, that a curve's
points form a group, that a pairing is bilinear, or that a signature or a Groth16 proof that verifies could not be
forged. It is checked by running it on the shared vectors and on published values.

```
lake build                              # builds the model and checks every proof
lake exe vectorcheck ../shared/vectors  # runs the vectors (exit code 1 on any mismatch)
lake exe cryptocheck ../shared/vectors  # the same for the cryptography on its own
```

## What is modelled

| File | What |
|---|---|
| `Jlvm/Value.lean` | The canonical value model (canonical-encoding.md section 1): null, booleans, one exact number kind (`Rat`), text, bytes, arrays, maps in canonical key order. Weight (saturating), the node count and payload units that split it (saturating), depth, elements, truthiness, kinds, and the data model's invariants (`WF`). |
| `Jlvm/Cbor.lean` | The canonical CBOR encoder (section 2), and the strict decoder with the normative refusal order. The decoder recurses on the depth it still allows, so it needs no fuel; it runs in its caller's monad, where each rational pays for its units before its gcd. The length of an encoding, measured without writing it, and its proof. |
| `Jlvm/Json.lean` | The strict JSON parser (section 3), refusal order included: digit, exponent and scale bounds counted on the text, a repeated member name refused as it is read, unpaired surrogates refused (a member name's when its object closes), depth 256. A parse reports the exponent units its literals spent, a refusal's included (each literal's charge comes after its budget check and before its width check).  Then the JLVM's surface values (`0x`-hex strings are bytes). `Lean.Json` is not used: it keeps the last of repeated names, bounds neither depth nor digits, and loses member order. |
| `Jlvm/Refusal.lean` | Why a canonical value, encoding or JSON text is refused, whole (`canonical-error` in `shared/schemas/codec-errors.cddl`): the readers' offsets, bounds and previews included. |
| `Jlvm/Op.lean` | The operations as a closed type (`Op`, the rules of `jlvm-op` in `shared/schemas/jlvm.cddl`, in its order), and their wire names, each of which `Op.ofWire_wire` proves reads back as its own operation. |
| `Jlvm/Reason.lean`, `ErrorWire.lean` | The JLVM's errors, whole, as closed types (`Err`): each kind's typed reason, its payload and its retained cause (`shared/schemas/jlvm-errors.cddl`); and the one rendering of each to the schema's record. |
| `Jlvm/Program.lean` | Operations are read from text only here, at the surface, where a name or an alias becomes an `Op`. How each is evaluated is one exhaustive match (`Op.form`), with closed types for the strict (the cryptographic ones among them), logic, callback and lookup operations; an error names its site as the schema does (`Site`: an operation, or `var`). The program surface (jlvm.md section 1) for every operation name, keyword, alias and removed name; the bounds on size, nesting, and the depths of the surface and canonical forms; which literals have a surface form; a program's canonical form, written and read; compilation, with `let`'s scope and the shapes of `if`, `let` and the callbacks. |
| `Jlvm/Identity.lean` | A program's identity (section 1): the tagged hash of its canonical CBOR, under any of the four 32-byte hashes modelled. |
| `Jlvm/Ops.lean` | What each strict operation and lookup computes on evaluated arguments, with its bounds and the order of its refusals (sections 2, 3 and 5). Nothing here is metered. |
| `Jlvm/Eval.lean` | Metered evaluation (sections 2, 4, 5 and 7): literals, arrays and map expressions, `var` (data paths, bindings, defaults, computed paths), control flow and `let`, the callbacks (`map`, `filter`, `reduce`, `all`, `some`, `none`, `find`, `count`), `missing` and `missing_some`, every comparison, arithmetic, array, map, text and byte operation, and the cryptographic operations of `Jlvm/Crypto`. Gas schedule v5 for these, and an evaluation of a program and data, each given as text or as canonical CBOR (`evaluateInputs`), in the order of section 7: the limit, each input's bytes, the program read and then the data, each literal's exponent or encoded rational charged, compilation, the run, and the result's charge per node and then per byte of its canonical CBOR. |
| `Jlvm/Statement.lean` | What a proved call commits (zk-jlvm.md section 2): the digests of the program, data, bindings and result, the gas, and of an error its kind, `op` and cause. |
| `Jlvm/Theorems.lean` | The theorems about the evaluator and its measures. |
| `Jlvm/NameTheorems.lean` | The theorems about what a name reads: a plain path the data, and a callback's body only what it reads of its element. |
| `Jlvm/SlotTheorems.lean` | A program with its names resolved to the slots of the bindings they read, from the program and the names in scope alone, and the proof that running it is evaluating the program. |
| `Jlvm/GetTheorems.lean` | The theorem that `get` of an array and an integer reads what a path to that element reads. |
| `Jlvm/CborTheorems.lean`, `InputTheorems.lean`, `IdentityTheorems.lean`, `ProgramTheorems.lean` | The theorems about the canonical encoding, as `decode` and as an evaluation read it, and about programs' identities and canonical forms. |
| `VectorCheck.lean` | The vector run. |
| `Jlvm/Crypto/*.lean` | SHA-256, SHA-512, SHA3-256, Keccak-256, BLAKE2b-256 and Poseidon; the Merkle, trie and Poseidon Merkle verifiers; the JLVM operations over them (`Ops.lean`), with typed refusals in order; and the families of operations the evaluator runs (`Family.lean`). |
| `Jlvm/Crypto/Field.lean`, `Weierstrass.lean`, `Pairing.lean` | Prime fields, short Weierstrass curves by one complete addition formula, and the ate pairing. |
| `Jlvm/Crypto/Secp256k1.lean`, `Sigma.lean`, `Edwards25519.lean`, `Ecvrf.lean`, `Bn254.lean`, `Groth16.lean`, `Bls.lean` | ECDSA, BIP-340, tagged Schnorr and signer recovery; sigma protocols; Ed25519 under its three rules; the VRF's try-and-increment suite; the EVM's BN254 operations; Groth16 and SP1's wrapper; BLS signatures and RFC 9380's hash to G2. |
| `Jlvm/Crypto/*Theorems.lean`, `Commitment.lean`, `Collision.lean`, `Results.lean`, `TrieEncoding.lean`, `TrieBuild.lean` | The theorems about the proofs built on hashes, and what they rest on. |
| `Jlvm/Crypto/CurveOps.lean` | The JLVM's 14 signature and curve operations over them. |
| `Jlvm/VectorFile.lean` | Reading a vector file, for both runs. |
| `CryptoCheck.lean` | The cryptography's own run. |

`Jlvm/Crypto` gives results and refusals exactly, in the order the specs state, by the plainest definitions. The bounds
the specs put on an implementation's work do not apply to it, since it never runs on a node: it lists a trie before it
compares a claim, walks a trie by recursion, and writes an encoding before it measures it.

Not modelled: the text of a rendered program (its depth is), the checks of host binding names (section 7, step 2), and
inputs given as values.

Every error is modelled whole: its kind, `op`, typed reason and retained cause. Ten of the schema's cases have no
counterpart, since nothing the model reads can reach them (jlvm.md section 3): `NotJson`, `MissingSubexpression`,
`UnsupportedOperation`, `IndexFault` and `ObjectKey` (`Malformed`), `Render` holding `TooLarge`, `ResultText` (`Type`),
`NegativeGas` and `ProgramEncoding` (`Limit`), and `Unavailable` (`Crypto`). Neither has `canonical-error`'s
`TypeMismatch`, a caller's typed accessor's. `NullDefault`, `UnspellablePath` and `ProgramDepth` are modelled, though only
a program built by hand reaches them; the model bounds such a program's size before its depth, where the reference takes
both in one walk. Offsets into JSON text count UTF-16 code units, as Scala's and TypeScript's do.

The model holds three payloads that the schema leaves out, so no vector shows them: why a rational has no decimal
(`NonTerminatingDecimal`'s cause), a decode refusal's path past its first 16 steps (its whole length is shown), and the
`required` of an `OutOfGas`.

One order of work is not modelled either, though its outcome and gas are exact: a text's exponents are charged together
once it is parsed, where section 7 charges each before its literal is converted. (A rational in canonical CBOR is
charged before its gcd, as section 7 has it.) Only the `required` of an `OutOfGas` there can differ, which is
informative. And the reader of a canonical form parses a path before a shape refusal elsewhere in the form wins, where
section 1 reads every shape first: the refusal is the same, and reading a form is not metered.

To add a strict operation, give it a `StrictOp` constructor and an `Op.form` case, its semantics as a function from
arguments to a value or an `Err`, and its `StrictOp.base`, `rates` and `operate` cases in `Eval.lean`. The compiler
points at each missing case, and the theorems cover it as soon as it compiles.

To add a family of cryptographic operations, define it in `Jlvm/Crypto` as `Ops.lean` does the hash operations: a closed
type of operations with its `op`, a typed refusal, a `run` from weighed arguments (`Weighed`) to a value or that refusal,
and the refusal's `wire`. Then:
1. in `Crypto/Family.lean`, give `CryptoOp` and `CryptoRefusal` a constructor each for it, and `op` and `run` their cases;
2. give `CryptoRefusal.wire` (`Crypto/FamilyWire.lean`) and `CryptoRefusal.committed` (`Statement.lean`) their cases;
3. in `Eval.lean`, give `cryptoBase` and `cryptoRates` its rows of the gas table (jlvm.md section 7). "Other rates" there
   may replace an argument's rate or, after "plus", add to every argument's;
4. in `Program.lean`, give its operations `.strict (.crypto ...)` in `Op.form`, and add the family to the proof of
   `cryptoOp_form`, which fails for an operation crossed with another;
5. in `VectorCheck.lean`, update the counts.

Steps 1 to 4 do not compile until each case is there. Nothing else changes: the metering, the theorems and the
comparison of whole refusals go by `CryptoOp`.

## Theorems

No `sorry`, and no axiom beyond Lean's standard three (`propext`, `Classical.choice`, `Quot.sound`). `lake build` prints
the axioms of the main theorems below and of `cryptoOp_form` (those of `Jlvm/Crypto` from `Axioms.lean`), and CI
compares the whole of what it prints with an exact list.

- **Termination.** The evaluator is defined by well-founded recursion on the program, with no `partial` and no fuel.
  The measure is the size of the node, then the elements a callback has left: a callback runs its body, a subterm,
  once per element of a finite list. Lean's kernel accepts the definition only with that proof, so every evaluation
  terminates. Two readings of the inputs take fuel, a bound on their steps given beforehand: the JSON parser, twice its
  input's length plus two, and `stripFactor`, which divides the 2s and 5s out of a denominator, its bit length.
- **Theorem 1, gas within the limit** (`gas_within_limit`). Take any program, data, bindings and gas limit. The gas
  an evaluation uses never exceeds the limit, and an evaluation that runs out of gas reports the whole limit as used
  (jlvm.md section 7, zk-jlvm.md section 2). `gas_within_limit_inputs` states the same of an evaluation of a program and
  data as given, text or canonical CBOR, its input and result charges included: they are charged as everything else is.
  `gas_within_limit_text` is its case for text.
- **Theorem 2, gas bounds paid work** (`steps_bounded_by_gas`). `steps` counts the node evaluations that paid their
  charge, each at least 10 gas, so there are at most `gasUsed / 10` of them, and so at most `limit / 10`, whatever
  the program and its data. Every node pays before it evaluates any part, except a computed path (`{"var": e}`),
  which pays once `e` is evaluated (jlvm.md section 7). So an evaluation that fails inside computed paths may also
  have entered the computed-path nodes around the failure without paying for them. There is one chain of them, at
  most the program's nesting (256), which is bounded before anything runs. That second bound is **not** proved here:
  50 nested computed paths around `true` enter 51 nodes for 10 gas, and `vectorcheck` checks this as a regression.
  The theorem counts node evaluations. Nothing here bounds the time the model itself takes, which never runs on a node.

Both theorems are properties of the evaluation monad `Ev`. A computation in it carries a proof that it keeps the meter
sound (`Sound`). Only `pure`, `bind`, `charge`, `chargeStep`, `gasLeft` and `fail` build one, and each is proved sound
once. The evaluator is written only with these, so the compiler checks that every evaluation is sound. `chargeStep`
takes a proof that its charge is at least 10. Every node starts with one except a computed path, which pays its own once
its path is evaluated, as above.

Gas saturates at `2^63 - 1`, and at a limit of exactly `2^63 - 1` a saturated charge would still fit the limit, making
further charges free. No evaluation reaches that point: a limit over `2^53 - 1` (`maxGasLimit`, `jlvm-max-gas-limit`)
is refused as `Limit` with no gas used, as in every implementation, and `maxGasLimit_lt_satMax` proves the largest
accepted limit lies below the saturation point. So both theorems hold for every limit.

- **Theorem 3, the node count** (`node_count`, from `Jlvm/Value.lean`). A value's node count (`Value.nodes`) is its
  weight with every payload term removed: a null, boolean, integer, text or byte string is one node, a rational two,
  an array 1 plus its elements' counts, and a map 1 plus, per entry, 1 for the key and its value's count. Its payload
  units (`Value.payload`) are the terms removed: the UTF-8 bytes of texts and keys, the bytes of byte strings, and the
  64-bit limbs of each number part beyond its first. Both saturate at `2^63 - 1`, as the weight does. Every value is
  at least one node and at most its weight. Its weight is its node count plus its payload units, added as weights add
  (saturating), so exactly that sum below `2^63 - 1`. An array's or map's count is the saturating sum, from 1, of its
  parts' counts, as its weight is (`Value.weight_arr`, `Value.weight_map`). Schedule 5 charges equality and the
  result per node (`rates`, `inputEv`).
- **Theorem 4, a split charge is a lowering** (`mixed_le`). Charging `rn` per node and `rw` per unit of weight never
  exceeds `rn + rw` per unit of weight, and never falls below `rw` per unit of weight, since a value weighs at least
  its node count. `eq_size_le` applies it to schedule 5's equality, 14 per node and 1 per unit of weight, with
  saturation: no argument pays more than 15 per unit of weight, the sum of the two rates.
- **Theorem 5, the encoded length** (`encoded_length`). The length the result charge measures (`Cbor.encodedLength`) is
  exactly that of the value's canonical CBOR, which the model therefore never writes to charge for it, and no encoding is
  shorter than its value's weight, as jlvm.md section 2 states.
- **Theorem 6, the round trip** (`Cbor.decode_encode`). Decoding a value's canonical CBOR gives back that value. The
  hypotheses are canonical-encoding.md's limits: the value is one the data model allows (`WF`: every integer, numerator
  and denominator at most 33219 bits wide, map keys in canonical order, no null map value), it is at most 256 deep, and
  its encoding is within the encoding ceiling, 2^31 - 9 bytes.
- **Theorem 7, canonicity** (`Cbor.encode_decode`). Whatever bytes the decoder accepts are exactly the encoding of the
  value it gives, and that value is one the data model allows, at most 256 deep. It has no hypothesis: the bytes may be
  of any length. So no two byte strings decode to one value (`Cbor.decode_injective`), and no two values within theorem
  6's limits have one encoding (`Cbor.encode_injective`).
- **Theorem 8, the decoder an evaluation runs** (`decodeCharged_ok`). An evaluation pays for each rational as its
  decoder reaches it. When the gas pays for them all, what it reads is what `decode` gives, value or refusal, so theorems
  6 and 7 are about it too. `Cbor.decodePaying_eq` states this for a decoder in any lawful monad, and
  `Cbor.decodePaying_encode` which payments a canonical encoding takes: one for each rational that is not an integer, in
  order.
- **Theorem 9, programs read back** (`read_back`, `canonicalForm_ofCanonical`). Take a program read from text, or from
  any bytes that decode to a value that reads as a program (`IsProgram`). The canonical CBOR of its canonical form
  decodes to that form, and the form reads back as the same program; bytes it was read from are that CBOR. In particular
  every such form is within the decoder's limits and the heaviest form read, 2^24. And a canonical value that reads as a
  program is that program's own form, so no two canonical values read as one program.
- **Theorem 10, identities** (`identity_program`). If two such programs have one identity, they are the same program,
  **or** there is a collision of the hash function, which the theorem gives: the two inputs hashed for them, which
  differ and have one digest. It does not say that no collision exists. `identity_eq_or_collision` says the same of any
  two syntax trees, but only that their canonical bytes are equal, since one built by hand can hold a data path no
  program has, whose rendering another path shares.
- **Theorem 11, names** (`NameTheorems.lean`, `SlotTheorems.lean`). What a name means is fixed by the program, and no
  value changes it (jlvm.md section 4.1). These theorems equate whole computations, so they hold of the value or the
  error, the gas and the steps together, at every gas limit:
  - every node, in any scope, is the computation of the same node with its names replaced by slots (`eval_resolve`). A
    slot counts the bindings outwards from the innermost, and `Node.resolve` finds it from the program and the names in
    scope alone: it is given no data, no binding's value and no element. What it gives (`Slotted`) reads a binding by
    its slot only, so nothing is left to look up by name;
  - a plain path is the same computation in every scope with the same data, a callback's body included
    (`plain_path_reads_data`);
  - a callback's body that reads neither `$current` nor `$index` is, on every element, the computation it is outside the
    callback (`body_ignores_element`), and so is `reduce`'s body when it does not read `$accumulator` either
    (`body_ignores_reduction`);
  - the last two follow from one statement about every node: in two scopes with the same data, which bind alike every
    name the node reads, it is one computation (`eval_agree`).

  Whether a node reads a name (`Node.avoids`) is decided by the names written in it. A `let` or a callback inside it
  binds its own names. A computed path reads the data only: text that starts with `$` is refused.

- **Theorem 12, `get` of an array** (`get_element`, `GetTheorems.lean`). `get` of an array and an integer index gives what
  a path's read of that element gives, a default included, whether the index is negative, past the end or on a null. It
  pays one segment's charge, whatever the index (`get_index_charge`). A path's step pays the same up to 31 UTF-16 units of
  written index, and more for a longer one. The array has at most 10^9 elements: a path's index has
  at most 9 digits, so in a longer array `get` reads elements that no path names. An integer past 64 bits names nothing to
  `get`, and is a `Domain` error as a computed path's segment.

Weight, node count and encoded length run as loops (`measureWeight`, `measureNodes`, `measureLength`), so that a list of
millions of elements is measured in constant stack. Each is proved equal to the definition the theorems use, and the
compiler takes it from that proof (`@[csimp]`). An element that is the same object as the one before it is not measured
again (core's `withPtrEq`), so `[x, x]` nested to any depth takes one step a level. That is all the sharing they see: a
shared part reached any other way, from a map's values or from two neighbours that differ around it, is measured each
time it is reached, and such parts nested in one another take time exponential in their depth. `Value.depth` sees no
sharing at all. The definitions are the specification; the production implementations keep each value's measures with it.

### Proofs built on hashes

These theorems (`Jlvm/Crypto/*Theorems.lean`) are about the verifiers the evaluator runs. None assumes that a hash
resists collisions. Each soundness theorem says what an accepted proof means, **or else** gives a collision: two
distinct inputs with equal hashes (`Collides`, `Collision.lean`), one from each of two lists the theorem names. One list
is the inputs hashed for the honest tree, the other those the verifier hashed. Two theorems compare two trees instead:
`rootOf_binds`, and consistency in one of its two alternatives. The lists are the point. Some collision always exists,
so a theorem ending in that would say nothing; here a search of the two named lists returns the pair (`Collides.found`).

- **Leaves and nodes** (`Profile.leafInput_ne_nodeInput`). Under either Merkle profile, no leaf and inner node hash the
  same input, so a leaf cannot be passed off as a node, or a node as a leaf, without a collision.
- **Merkle inclusion is sound** (`inclusion_sound`; `inclusionHolds_sound` for the check `merkle_verify` runs). If a
  proof is accepted against the root **and the size** of one tree, the claimed bytes are that tree's leaf at the proof's
  index, or there is a collision. That root and size belong together is a hypothesis: a proof cannot show it, and the
  caller has it from a trusted head (merkle.md section 3).
- **Merkle inclusion is complete** (`inclusion_complete`). The RFC 9162 path of any leaf of any tree of at most
  `2^63 - 1` leaves is accepted by the check of a decoded proof against a leaf's digest (`verifyInclusion`).
  `merkle_verify` can still refuse the leaf for its weight, before that check.
- **A Merkle root and size bind the leaves** (`rootOf_binds`). Two lists of leaves of one length with one root are the
  same list, or there is a collision.
- **Merkle consistency is sound** (`consistency_sound`; `consistencyHolds_sound` for the check
  `merkle_consistency_verify` runs). If a proof is accepted between the root and size of one tree and those of another,
  the first tree's leaves are the first leaves of the second, or there is a collision: between the second tree and what
  the verifier hashed, or between the first tree and the tree over as many of the second's first leaves. The latter can
  come with a proof that hashes nothing, as between equal sizes. An old size of 0 is covered: the empty tree is the
  start of every tree, as merkle.md section 3 has it. `consistency_sound_hashes` assumes nothing of the old root: it is
  the root of the new tree's first leaves, or there is a collision between the new tree and what the verifier hashed.
  Each root and its size must be one tree's, which the caller has from a trusted head. Acceptance does not show it:
  `consistency_needs_head` has a proof from size 2 to size 3 accepted against the root of any four leaves.
- **Merkle consistency is complete** (`consistency_complete`). For any tree of at most `2^63 - 1` leaves and any number of
  its first leaves, the RFC 9162 proof between the two (`consistencyPath`) is accepted by the check of a decoded proof
  (`verifyConsistency`). `merkle_consistency_verify` can still refuse a proof for its weight, before that check.
- **A Poseidon Merkle path is sound** (`fold_sound`; `verify_sound` for a decoded proof, `runPmt_sound` for the whole
  `pmt_verify`). If a leaf folds to a tree's root along as many siblings as the tree is deep, it is the tree's leaf at
  that position, or two distinct pairs of children, one of the tree's and one of the fold of the siblings given, have
  one Poseidon hash. The depth must be the tree's own, which the caller knows: a leaf and an inner node are the same
  kind of value, so a shorter path would prove a node (zk.md section 4). A position nothing was inserted at has the leaf
  0, which is also how absence is proved.
- **Every honest Poseidon path folds to the root** (`fold_complete`), an empty leaf's included, at any depth.
  `pmt_verify` takes only the depths zk.md allows, so not a tree of depth 0.
- **A trie's root binds its nodes** (`leafInput_inj`, `branchInput_inj`, `leafInput_ne_branchInput`). The canonical CBOR a
  node hashes determines its segment, its value and its children, and a leaf and a branch never hash the same input.
- **An accepted trie proof is a part of the trie** (`verify_sound`). If a proof is accepted against the root of a whole
  trie (one with no stubs, keeping its mode's rules), it is that trie with some subtrees replaced by their hashes, or
  there is a collision. Every such part is accepted against the root (`verify_complete`). Whether it answers a lookup is
  another matter: a part whose stub hides the key is accepted, and the lookup says it is not covered.
- **Trie lookups are sound, absence included** (`lookup_sound`; `keyHolds_sound` for the check `trie_verify` runs). When
  the check answers `true`, a claimed value is the one the trie was made with for that key, and a claimed absence means
  it was made with none; or there is a collision, among nodes or values. The hypothesis on the root (`Holds`) is that it
  is the root of a whole trie of the given mode whose entries are the given keys and values, the mode being one the
  specification allows (`fixedMode_width`, `variableMode_width`). `build_holds` below gives such a trie.
- **Trie listings leave nothing out** (`list_sound`; `prefixHolds_sound` and `rangeHolds_sound` for the checks
  `trie_prefix_verify` and `trie_range_verify` run). Under the same hypothesis, when a check answers `true` the claimed
  entries are exactly those the trie was made with whose keys start with the prefix, or lie in `[from, until)`: none
  added, none missing, each with its own value; or there is a collision. They are in key order, and no key has two
  (`Holds.sorted`). Keys are paths of bits here. `bits_prefix` and `pathLt_bits` carry prefixes and order back to bytes:
  one key starts with another, or sorts before it bytewise, exactly when their paths do. The theorems over values below
  speak of keys as bytes.
- **A commitment is of one value** (`commit_injective`, `Commitment.lean`, from theorem 6). Two values with one
  commitment are the same value. The first must be one a tree can hold (`Committable`: allowed by the data model, at
  most 256 deep, its commitment within the ceiling, the tag byte counted), the second allowed by the data model and at
  most 256 deep (`Canonical`). Of the canonical values, `Committable` ones are exactly those that `commitWithin` commits
  at the ceiling (`committable_iff`). With it the theorems above speak of values, for trees and tries built from values:
  `inclusionHolds_values`, `consistencyHolds_values`, `keyHolds_values`, `prefixHolds_values` and `rangeHolds_values`. A
  claimed value must be `Canonical`; that every value an evaluation makes is so is not proved.
- **A trie built from its entries meets the hypothesis** (`build_holds`; `build_values` over keys and values,
  `TrieBuild.lean`). For keys the mode takes, distinct and in bytewise order, and values a trie can hold, `Trie.build`
  gives a whole trie of the mode that holds exactly them. So the hypothesis `Holds` can be met for any such data. That
  this trie is the one an implementation builds is checked, not proved: `cryptocheck` compares its root with each
  fixture's.
- **The whole operations are sound** (`OpsTheorems.lean`), the reading of their arguments included, over trees and tries
  of values. When the operation answers `true`, what its arguments claim is true, or there is a collision:
  `merkleVerify_sound` (the leaf argument is the tree's value at the proof's index), `merkleConsistencyVerify_sound`
  (the old tree's values are the first of the new one's), `trieVerify_sound` (the key has the value, or none when the
  value is null), `triePrefixVerify_sound` and `trieRangeVerify_sound` (the entries argument is exactly the array of the
  trie's entries that the query asks for). `merkleVerify_rfc6962_sound` and `merkleConsistencyVerify_rfc6962_sound` are
  the forms that name RFC 6962's profile, over trees of byte strings. The hypotheses are on the trusted arguments: a
  head argument reads as the root and the size of one tree (its two entries in either order, `head_reads`), a root
  argument is that of a trie of these keys and values in the mode given (`HoldsValues`). The claimed value or entries
  must be `Canonical`.

## How it is checked against the vectors

`vectorcheck` reads the vector files with the model's own strict JSON parser, then checks three files. A file with a null
member is refused, here and in `cryptocheck`: none has one, and comparing records as canonical values would drop it.

**`canonical_encoding_v5.json`:**
- every `json` row: parse, then encode to canonical CBOR, or refuse with the row's error, whole;
- every accepted row's encoding, decoded back to the value;
- every `cborRejections` row, refused with its error, whole;
- every `renderRejections` row: why JSON cannot write its value, whole.

Not checked: the 12 rows of `limits` that bound a JSON rendering, since the model writes no JSON text. `cryptocheck`
counts them.

**`jlvm_v8.json`**, every case, run as every harness runs it: each binding's text first, the first refusal
the outcome with no gas, then one evaluation of the program and the data as given (`evaluateInputs`):
- the outcome: the result's canonical CBOR, or the error whole, the model's rendered as the schema writes it and equal
  to the row's record in every field: kind, `op`, typed reason, payload and cause, and an `OutOfGas`'s `available`;
- the gas used.

The gas an `OutOfGas` would have needed is not compared: it is informative (jlvm.md section 3), so the schema has no
field for it and no row records it. Guards in `Jlvm/Eval.lean` pin the model's where a charge stops at its first
unpayable part: the result's bytes, a computed array path's segments and a spread's elements.

Every `decodings` row is read as a program from its canonical form, and gives the row's canonical CBOR or its
refusal, whole. Every `aliases` row's two programs have the row's canonical form and its identity. And every program of the
file that reads from text is written as its canonical form and read back.

**`zk_jlvm_v8.json`**, every call, its program and data given as canonical CBOR, as the guest reads them: the whole
statement (the language and schedule, the digests of the program, the data and the bindings, the gas limit, the gas
used, and the result's digest or the error's kind, `op` and cause), and its canonical CBOR, the public values. An error's
typed reason is not in a statement, so these rows do not check them.

Current shared-corpus checks:
- encoding: all 138 JSON rows, 67 of them refusals, the 71 accepted encodings decoded back, all 89 CBOR refusals and the
  3 rendering refusals pass;
- `jlvm_v8.json`: all 3764 cases pass, with none left out: 1283 expect a value and 2481 an error, every one compared
  whole: 249 `Malformed`, 780 `Type`, 1185 `Arity`, 17 `Arithmetic`, 43 `Domain`, 130 `Crypto`, 36 `Limit` and 41
  `OutOfGas`. 836 of them are a cryptographic operation's; 22 programs are refused as JSON text; 22 cases give an input
  as canonical CBOR and 35 have `built` bindings. The number of cases that call each of the 25 cryptographic operations
  is pinned too, and so are every case's name, by a digest of them all, and what six cases record, by name. The file's
  version, language, schedule and gas limit are compared too;
- its 38 `decodings` (5 programs, 26 `Malformed` and 7 `Limit`) and 6 `aliases` pass, with 12 identities compared (both
  programs of each alias), and all 3685 programs that read from text read back from their canonical form;
- `zk_jlvm_v8.json`: all 10 calls pass.

The run takes 15 to 20 seconds and 300 MB.

### The cryptography on its own

`cryptocheck` runs `Jlvm/Crypto` against published digests, against rules stated directly, and against the
vectors that call it outside a program. It compares each value and each whole refusal, typed reason included.
The rows and sections it leaves out are pinned whole, by a digest or by name and outcome, and a section no list names
fails, in every file but `zk_jlvm_v8.json`, whose other fields describe the guest's build.
`vectorcheck` alone runs `jlvm_v8.json`.

- `canonical_encoding_v5.json`: the 32-byte digests, tagged hashes and content hashes, the domain tags, and the
  encodings and content hashes within a limit. The 64-byte functions' rows and the JSON renderings within a limit are
  left out.
- `merkle_v3.json`, `trie_v4.json` and `poseidon_v1.json`. A Merkle proof's index and sizes are compared with its
  tree's, and its path with the one the completeness theorems are about (`inclusionPath`, `consistencyPath`), and a trie
  proof answers every query it covers as its fixture's entries do, whose root is that of the trie `Trie.build` makes of
  them.
- `refusals_v4.json`: 100 proof checks. The 43 rows of the versioned trie are left out.
- `signing_v4.json`: verification, signatures and verifying keys of the schemes defined here (694, 45 and 39 rows), the
  three signatures of the Ed25519-BIP32 key, the proofs of possession, the fast aggregate verifications and the signer recoveries. P-256, ristretto255,
  signing keys and the addresses of given public keys are left out. Signing and key derivation are not
  modelled.
- `vrf_v4.json`: the 9 proofs and 16 rejections of the try-and-increment suite. The two Elligator 2 suites and
  the signing keys are left out.
- `zk_v4.json`: every row (134).
- `sigma_v1.json`, `sigma_dilf4s_v2.json` and `sigma_refusals_v4.json`: every verification, with Ergo's verdict where it
  must agree.
- `zk_jlvm_v8.json`: the guest's pinned proof verifies through `groth16_verify`, and does not for other public values or
  another key. The other nine calls have no proof.

The standards' own values run too: BIP-340's, RFC 8032's, RFC 9381's and RFC 9380's, and Ethereum's for decoding BLS
points and for fast aggregate verification.

All of them pass.

### Random programs

`lake exe difffuzz` is a runner of the differential fuzzer (`tools/difffuzz/README.md`, "The Lean model"): a case line in,
a record line out, over `evaluateInputs`. The fuzzer compares it with Scala, Rust and TypeScript on random programs. This
tests that they agree with the model on those programs, and proves nothing about them.
