# formal: a Lean 4 model of a JLVM slice

A spike towards a Lean 4 executable specification of the JLVM (docs/specs/jlvm.md): the semantics and proofs in Lean,
with the Lean model as an oracle for the production implementations. It covers a slice of the language, proves four
theorems about it, and runs the pinned vectors through it. Lean core only (no Batteries, no Mathlib), toolchain
pinned in `lean-toolchain`.

```
lake build                              # builds the model and checks every proof
lake exe vectorcheck ../shared/vectors  # runs the vectors (exit code 1 on any mismatch)
lake exe cryptocheck ../shared/vectors  # the same for the hashes, the verifiers and the curves
```

## What is modelled

| File | What |
|---|---|
| `Jlvm/Value.lean` | The canonical value model (canonical-encoding.md section 1): null, booleans, one exact number kind (`Rat`), text, bytes, arrays, maps in canonical key order. Weight (saturating), the node count and payload units that split it (saturating), depth, elements, truthiness, kinds, and the data model's invariants (`WF`). |
| `Jlvm/Cbor.lean` | The canonical CBOR encoder (section 2), and the strict decoder with the normative refusal order. The decoder recurses on the depth it still allows, so it needs no fuel. |
| `Jlvm/Json.lean` | The strict JSON parser (section 3), refusal order included: digit, exponent and scale bounds counted on the text, a repeated member name refused as it is read, unpaired surrogates refused (a member name's when its object closes), depth 256. A parse reports the exponent units its literals spent, a refusal's included (each literal's charge comes after its budget check and before its width check).  Then the JLVM's surface values (`0x`-hex strings are bytes). `Lean.Json` is not used: it keeps the last of repeated names, bounds neither depth nor digits, and loses member order. |
| `Jlvm/Program.lean` | The operations as a closed type (`Op`, the rules of `jlvm-op` in `shared/schemas/jlvm.cddl`, in its order), read from text only at the surface: a name or an alias becomes an `Op` there, and `Op.ofWire_wire` proves each wire name reads back as its own operation. The slice is defined once, by an exhaustive match (`Op.form`), with its own closed types for the strict, logic and callback operations; an error names its site as the schema does (`Site`: an operation, or `var`). The program surface (jlvm.md section 1) for every operation name, keyword, alias and removed name; the size, nesting and canonical-depth bounds; compilation, with the shapes of `if` and the callbacks. |
| `Jlvm/Eval.lean` | Metered evaluation (sections 2, 4, 5 and 7) of the slice: literals, arrays and map expressions, `var` (data paths, bindings, defaults, computed paths, callback frames and `AmbiguousPath` warnings), `if`, `and`, `or`, `default`, `!`, `!!`, `==`, `!=`, `===`, `!==`, `<`, `<=`, `>`, `>=`, `+`, `-`, `*` (exact rationals, with their gas), `cat` (text, numbers rendered as exact decimals, arrays, bytes), `merge`, `map` and `all`. Gas schedule v4 for these, the equality family charged per node and per unit of weight, and an evaluation of a program and data given as text (`evaluateText`) in the order of section 7: the limit, each input's bytes, the program read and then the data, each literal's exponent charged, compilation, the run, and the result's charge per node and then per byte of its canonical CBOR. |
| `Jlvm/Theorems.lean` | The theorems. |
| `VectorCheck.lean` | The vector run. |
| `Jlvm/Crypto/*.lean` | SHA-256, SHA-512, SHA3-256, Keccak-256, BLAKE2b-256 and Poseidon; the Merkle, trie and Poseidon Merkle verifiers; and the JLVM operations over them (`Ops.lean`), with typed refusals in order. |
| `Jlvm/Crypto/Field.lean`, `Weierstrass.lean`, `Pairing.lean` | Prime fields, short Weierstrass curves by one complete addition formula, and the ate pairing. |
| `Jlvm/Crypto/Secp256k1.lean`, `Sigma.lean`, `Edwards25519.lean`, `Ecvrf.lean`, `Bn254.lean`, `Groth16.lean`, `Bls.lean` | ECDSA, BIP-340, tagged Schnorr and signer recovery; sigma protocols; Ed25519 under its three rules; the VRF's try-and-increment suite; the EVM's BN254 operations; Groth16 and SP1's wrapper; BLS signatures and RFC 9380's hash to G2. |
| `Jlvm/Crypto/CurveOps.lean` | The JLVM's 14 signature and curve operations over them. |
| `CryptoCheck.lean` | Their vector run. |

The evaluator does not call the operations of `Jlvm/Crypto` yet, so their gas is not modelled.

`Jlvm/Crypto` gives results and refusals exactly, in the order the specs state, by the plainest definitions. The bounds
the specs put on an implementation's work do not apply to it, since it never runs on a node: it lists a trie before it
compares a claim, walks a trie by recursion, and writes an encoding before it measures it. The curve formulas are
checked by running them, not proved: no theorem says that a point's operations form a group or that the pairing is
bilinear.

Not modelled: every other operation, `let`, the depth of the rendered surface (`Parser.surfaceDepth`), program
rendering and identity, decoding a program's canonical form, and so an input given as canonical CBOR and its
rational charges.

## Theorems

No `sorry`, and no axiom beyond Lean's standard three (`propext`, `Classical.choice`, `Quot.sound`). `lake build`
prints the axioms of each theorem below and of each theorem of `Jlvm/Crypto` (`Axioms.lean`), and CI compares the
whole of what it prints with an exact list.

- **Termination.** The evaluator is defined by well-founded recursion on the program, with no `partial` and no fuel.
  The measure is the size of the node, then the elements a callback has left: a callback runs its body, a subterm,
  once per element of a finite list. Lean's kernel accepts the definition only with that proof, so every evaluation
  terminates. The JSON parser alone takes fuel, twice its input's length.
- **Theorem 1, gas within the limit** (`gas_within_limit`). Take any program, data, bindings and gas limit. The gas
  an evaluation uses never exceeds the limit, and an evaluation that runs out of gas reports the whole limit as used
  (jlvm.md section 7, zk-jlvm.md section 2). `gas_within_limit_text` states the same of an evaluation of a program and
  data given as text, its input and result charges included: they are charged as everything else is.
- **Theorem 2, gas bounds paid work** (`steps_bounded_by_gas`). `steps` counts the node evaluations that paid their
  charge, each at least 10 gas, so there are at most `gasUsed / 10` of them, and so at most `limit / 10`, whatever
  the program and its data. Every node pays before it evaluates any part, except a computed path (`{"var": e}`),
  which pays once `e` is evaluated (jlvm.md section 7). So an evaluation that fails inside computed paths may also
  have entered the computed-path nodes around the failure without paying for them. There is one chain of them, at
  most the program's nesting (256), which is bounded before anything runs. That second bound is **not** proved here:
  50 nested computed paths around `true` enter 51 nodes for 10 gas, and `vectorcheck` checks this as a regression.
  The theorem counts node evaluations. Nothing here bounds the time the model itself takes, which never runs on a node.

Both theorems are properties of the evaluation monad `Ev`. A computation in it carries a proof that it keeps the meter
sound (`Sound`). Only `pure`, `bind`, `charge`, `chargeStep`, `fail` and `warn` build one, and each is proved sound
once. The evaluator is written only with these, so the compiler checks that every evaluation is sound. `chargeStep`
takes a proof that its charge is at least 10, and every node starts with one.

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
  parts' counts, as its weight is (`Value.weight_arr`, `Value.weight_map`). Schedule 4 charges the equality family
  and the result per node (`rates`, `textEv`).
- **Theorem 4, a split charge is a lowering** (`mixed_le`). Charging `rn` per node and `rw` per unit of weight never
  exceeds `rn + rw` per unit of weight, and never falls below `rw` per unit of weight, since a value weighs at least
  its node count. `eq_size_le` applies it to schedule 4's equality family, 14 per node and 1 per unit of weight, with
  saturation: no argument pays more than 15 per unit of weight, the sum of the two rates.

## How it is checked against the vectors

`vectorcheck` reads the vector files with the model's own strict JSON parser, then checks two files.

**`canonical_encoding_v4.json`:**
- every `json` row: parse, then encode to canonical CBOR, or refuse with the kind of the error the row holds whole;
- every accepted row's encoding, decoded back to the value;
- every `cborRejections` row, refused with its error's kind.

**`jlvm_v6.json`**, every case in scope, run as every harness runs it: each binding's text first, the first refusal
the outcome with no gas, then one evaluation of the program and the data as text (`evaluateText`):
- the outcome: the result's canonical CBOR, or the error's kind and `op` (its typed reason is not modelled), the
  row's kind and `op` read into the model's closed types, so an unknown kind or site is a failure; an `OutOfGas`'s
  `available`;
- the gas used and every warning’s kind, preview text and full UTF-8 length, in order.

The gas an `OutOfGas` would have needed is not compared: it is informative (jlvm.md section 3), so the schema has no
field for it and no row records it. Guards in `Jlvm/Eval.lean` pin the model's where a charge stops at its first
unpayable part: the result's bytes, a computed array path's segments and a spread's elements.

A case is in scope when it has no `built` binding, gives its program and data as text (no `programCbor` or
`dataCbor`), and its program text names only the slice's operations. Every key
of a single-key object outside a `{"literal": ...}` is checked, aliases included. The test reads the program's text,
never its expected outcome. A program whose text is not JSON is in scope, since its outcome is the parser's alone.

Current shared-corpus checks:
- encoding: 296 of 296 checks pass;
- `jlvm_v6.json`: 3615 cases, 940 in scope; 22 given as canonical CBOR, exactly the set `givenAsCborCases` names, and
  2653 excluded by the operation/binding scope filter. Of those in scope, 506 expect a value and 434 an error, 23 of
  them `OutOfGas`. All 940 pass.

### The hashes, the verifiers and the curves

`cryptocheck` runs `Jlvm/Crypto` against published digests, against cases for rules no vector pins, and against every
row whose arguments can be read without evaluating a program. It compares each value and each whole refusal, typed
reason included.

- `canonical_encoding_v4.json`: the 32-byte digests, tagged hashes and content hashes, the domain tags, and the
  encodings and content hashes within a limit. The 64-byte functions' rows and the JSON renderings within a limit are
  counted and left out.
- `merkle_v3.json`, `trie_v4.json` and `poseidon_v1.json`. A Merkle proof's index and sizes are compared with its
  tree's, and a trie proof answers every query it covers as its fixture's entries do.
- `refusals_v3.json`: 80 proof checks. The 43 rows of the versioned trie are counted and left out.
- `signing_v3.json`: verification, signatures and verifying keys of the schemes defined here (683, 45 and 36 rows), the
  three signatures of the Ed25519-BIP32 key, the proofs of possession and the signer recoveries. P-256, ristretto255,
  signing keys and the addresses of given public keys are counted and left out. Signing and key derivation are not
  modelled.
- `vrf_v3.json`: the 9 proofs and 12 rejections of the try-and-increment suite. The two Elligator 2 suites are counted
  and left out.
- `zk_v3.json`: every row (115).
- `sigma_v1.json`, `sigma_dilf4s_v2.json` and `sigma_refusals_v3.json`: every verification, with Ergo's verdict where it
  must agree.
- `jlvm_v6.json`: 912 of the 940 cases that name one of the 25 operations. Left out by exact name are 25 inside
  contracts and 3 that run out of gas, whose limit is all available and all used. The 3 refusals among the 25 are
  compared as recorded, and so are those of the 22 programs that the JSON parser refuses, each of the parser's kind.
- `zk_jlvm_v6.json`: the guest's pinned proof verifies through `groth16_verify`, and does not for other public values or
  another key. The other nine calls have no proof.

The standards' own values run too: BIP-340's, RFC 8032's, RFC 9381's and RFC 9380's, and Ethereum's for decoding BLS
points and for fast aggregate verification.

All of them pass.
