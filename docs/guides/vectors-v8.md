# Shared vectors, version 8

Version 8 of the shared vectors (`shared/vectors`) adds rows for rules that the specifications state and no vector
held, and settles the few places where a specification and the SDKs, or two texts of a specification, differed. No row
of an earlier version is removed, and none changes its inputs, its outcome or its gas.

The previous version is the file on `main` at 4e7481d3 (#340).

This note says what changes from the previous version, file by file. The repository has no changelog, so this note is
the record. `vectors-v7.md` records version 7.

## What a version is

The rule is the one in `vectors-v2.md`. A file whose rows changed takes the next version's name, and its schema's
`"version"` literal is the same number. A file whose bytes did not change keeps its name and version.

## The files

| File | Now | What changes |
|---|---|---|
| `jlvm_v7.json` | `jlvm_v8.json` | `cases` 3630 to 3764 (below) |
| `jlvm_parse_refusals_v3.tsv` | `jlvm_parse_refusals_v4.tsv` | 77 rows to 79: the two new `cases` whose text the parser refuses, `dilf4s rules: a program that renders 257 levels deep, from 256 of text, is Limit` and `dilf4s rules: a program of size 2^18 + 1 is Limit` |
| `zk_jlvm_v7.json` | `zk_jlvm_v8.json` | the same 10 calls, statements and outcomes, proved again (below) |
| `canonical_encoding_v4.json` | `canonical_encoding_v5.json` | `cborRejections` 87 to 89 (below) |
| `refusals_v3.json` | `refusals_v4.json` | `cases` 123 to 143 (below) |
| `signing_v3.json` | `signing_v4.json` | 27 rows (below) |
| `vrf_v3.json` | `vrf_v4.json` | 12 rows (below) |
| `zk_v3.json` | `zk_v4.json` | 19 rows (below) |
| `sigma_refusals_v3.json` | `sigma_refusals_v4.json` | 9 rows (below) |
| every other file | unchanged | |

## What an SDK changes

An SDK that passes version 7 can differ from version 8 in these calls:

- **A consistency proof from 0 to 0** also requires the new root to be the empty tree's (`merkle.md` §3): `EqualSizes`,
  and `false` from the Boolean forms. Before, the SDKs checked the old root alone.
- **A consistency proof from m to n, 0 < m < n, with no path** is `EmptyPath` for every m. Before, a perfect old tree's
  was `PathTooShort`.
- **`merkle_verify` and `merkle_consistency_verify` with five arguments or more** are `Arity`, 3 to 4, once their
  arguments are paid for and before any is read. Before, a call whose heads read was `Domain` `MerkleProfile`, and one
  whose heads did not was refused for the head.
- **A trie mode's width past 32 bits** is `TrieMode`, the range's refusal, as every other integer out of range is.
  Before, it was `TrieModeShape`.
- **`poseidon` of one empty array** is `Arity`: it has no element. Before, it was `Type`.

The reference's API changes with the trie modes: `KeyMode.fixedWidth` and `KeyMode.variableWidth` take a `BigInt`, and
`KeyReason.FixedWidth` and `KeyReason.VariableWidth` hold the bound alone, in Scala and in Java's
`TrieError.KeyReason`, as on the wire. Code that read the refused width from them has it already: it is the caller's own
argument.

## `jlvm_v8.json`: 134 added rows

| Row | Outcome | Gas |
|---|---|---|
| `dilf4s trim: every White_Space code point, at both ends` | a value | 17086 |
| `dilf4s trim: White_Space alone is empty text` | `""` | 9308 |
| `dilf4s trim: no code point beside White_Space, each alone at both ends` | a value | 19601 |
| `dilf4s pmt_verify: depth binding: one sibling and an index of 4 at depth 2: the number of siblings first` | `Crypto` `Refused` | 75550 |
| `dilf4s poseidon: one empty array is no element: Arity` | `Arity` | 8066 |
| `dilf4s poseidon: an array holding an empty array is Type at its element` | `Type`, `Expected` `["bytes"]`, not `array` | 12072 |
| `dilf4s poseidon: an empty array and an element are two elements: Type at the first` | `Type`, `Expected` `["bytes"]`, not `array` | 18799 |
| `dilf4s merkle_verify: five arguments are Arity` | `Arity` | 27072 |
| `dilf4s merkle_verify: five arguments are Arity, before the head` | `Arity` | 21109 |
| `dilf4s merkle_verify: six arguments are Arity` | `Arity` | 29852 |
| `dilf4s merkle_consistency_verify: five arguments are Arity` | `Arity` | 33645 |
| `dilf4s merkle_consistency_verify: five arguments are Arity, before the heads` | `Arity` | 22624 |
| `dilf4s merkle_verify: another profile and a leaf that is not bytes: the profile first` | `Domain` `MerkleProfile` | 23777 |
| `dilf4s merkle_verify: a profile that is not text is Domain` | `Domain` `MerkleProfile` | 23262 |
| `dilf4s merkle_verify: a head that is no head and another profile: the head first` | `Crypto` `TreeHead` | 18261 |
| `dilf4s merkle_verify: an rfc6962 leaf 2 of 5` | `true` | 38066 |
| `dilf4s merkle_verify: another rfc6962 leaf is false` | `false` | 38066 |
| `dilf4s merkle_verify: an rfc6962 leaf under the default profile is false` | `false` | 34205 |
| `dilf4s merkle_consistency_verify: rfc6962, 2 to 5` | `true` | 39677 |
| `dilf4s merkle_consistency_verify: rfc6962, 2 to 5, another old root is false` | `false` | 39677 |
| `dilf4s merkle_consistency_verify: rfc6962, 2 to 5, under the default profile is false` | `false` | 35856 |
| `dilf4s merkle_consistency_verify: another profile and a proof that is no record: the profile first` | `Domain` `MerkleProfile` | 30355 |
| `dilf4s merkle_consistency_verify: two heads that are no heads: the old head first` | `Crypto` `TreeHead` | 16027 |
| `dilf4s merkle_consistency_verify: a new head that is no head and another profile: the new head first` | `Crypto` `TreeHead` | 25059 |
| `dilf4s merkle_verify: a head of a negative size and another profile: the head first` | `Crypto` `TreeSize` | 23830 |
| `dilf4s merkle_consistency_verify: a new head of a negative size and a proof that is no record: the new head first` | `Crypto` `TreeSize` | 26587 |
| `dilf4s merkle_consistency_verify: 0 to 0` | `true` | 28067 |
| `dilf4s merkle_consistency_verify: 0 to 0, another new root is false` | `false` | 28067 |
| `dilf4s merkle_consistency_verify: 0 to 1` | `true` | 28067 |
| `dilf4s merkle_consistency_verify: 0 to 1, another old root is false` | `false` | 28067 |
| `dilf4s merkle_consistency_verify: 0 to 1, with a path, is false` | `false` | 31935 |
| `dilf4s merkle_consistency_verify: 1 to 1, with a path, is false` | `false` | 31935 |
| `dilf4s trie_prefix_verify: a prefix that is not bytes and entries that are not an array: the prefix first` | `Type`, `Expected` `["bytes"]`, not `int` | 46284 |
| `dilf4s merkle_verify: a leaf over the proof weight and a proof that is no record: the leaf first` | `Crypto` `Refused` | 218122632 |
| `dilf4s trie_verify: a fixed width of 2^31 is TrieMode` | `Domain` `TrieMode` | 25717 |
| `dilf4s trie_verify: a variable width of 2^31 is TrieMode` | `Domain` `TrieMode` | 25921 |
| `dilf4s trie_verify: a fixed width of 2^32 + 1 is TrieMode` | `Domain` `TrieMode` | 25717 |
| `dilf4s trie_verify: a variable width of 2^32 + 1 is TrieMode` | `Domain` `TrieMode` | 25921 |
| `dilf4s trie_verify: a fixed width of 2^64 + 1 is TrieMode` | `Domain` `TrieMode` | 26262 |
| `dilf4s trie_verify: a variable width of 2^64 + 1 is TrieMode` | `Domain` `TrieMode` | 26466 |
| `dilf4s trie_verify: a fixed width of -2^31 - 1 is TrieMode` | `Domain` `TrieMode` | 25770 |
| `dilf4s trie_verify: a variable width of -2^31 - 1 is TrieMode` | `Domain` `TrieMode` | 25974 |
| `dilf4s trie_verify: a fixed width of 1 - 2^64 is TrieMode` | `Domain` `TrieMode` | 26315 |
| `dilf4s trie_verify: a variable width of 1 - 2^64 is TrieMode` | `Domain` `TrieMode` | 26519 |
| `dilf4s trie_verify: a fixed width of 2^4096 is TrieMode` | `Domain` `TrieMode` | 91549 |
| `dilf4s trie_verify: a variable width of 2^4096 is TrieMode` | `Domain` `TrieMode` | 91753 |
| `dilf4s trie_prefix_verify: a fixed width of 2^31 is TrieMode` | `Domain` `TrieMode` | 46761 |
| `dilf4s trie_range_verify: a variable width of 2^31 is TrieMode` | `Domain` `TrieMode` | 50062 |
| `dilf4s trie_verify: a width of 2^31 under another name is TrieModeShape` | `Domain` `TrieModeShape` | 25717 |
| `dilf4s trie_verify: a rational width is TrieModeShape` | `Domain` `TrieModeShape` | 25361 |
| `dilf4s rules: pow of 5 bits to 819 is within the size estimate, 4095 bits` | a value | 24829 |
| `dilf4s rules: pow of 5 bits to 820 is Limit by the estimate, 4100 bits, though the result has 3281` | `Limit` `NumberBits` | 23976 |
| `dilf4s rules: pow of -256 to 512 is Limit by its result, 4097 bits, though the estimate is 4096` | `Limit` `NumberBits` | 24392 |
| `dilf4s rules: pow to -820 estimates by the exponent's size and the wider part, the denominator here` | `Limit` `NumberBits` | 27034 |
| `dilf4s rules: pow of 4096 bits to 1 is itself` | `true` | 43177 |
| `dilf4s rules: pow of 0 to 999 is 0` | `0` | 23795 |
| `dilf4s rules: startsWith of a null string is false, whatever the affix` | `false` | 5511 |
| `dilf4s rules: startsWith of text and a null affix is false` | `false` | 5928 |
| `dilf4s rules: startsWith of a number and a null affix is Type: the string's kind` | `Type`, `Expected` `["text"]`, not `int` | 5484 |
| `dilf4s rules: endsWith of a null string is false, whatever the affix` | `false` | 5095 |
| `dilf4s rules: endsWith of text and a null affix is false` | `false` | 5512 |
| `dilf4s rules: endsWith of a number and a null affix is Type: the string's kind` | `Type`, `Expected` `["text"]`, not `int` | 5068 |
| `dilf4s rules: a substr start past the number bound is past the end` | `""` | 14240 |
| `dilf4s rules: a negative substr start past the number bound is the beginning` | `"hello"` | 14458 |
| `dilf4s rules: a substr length past the number bound is the rest` | `"ello"` | 14883 |
| `dilf4s rules: a negative substr length past the number bound is nothing` | `""` | 15083 |
| `dilf4s rules: a slice start past the number bound is past the end` | `[]` | 14510 |
| `dilf4s rules: slice bounds past the number bound are the whole array` | `[1,2,3]` | 24280 |
| `dilf4s rules: + of text, then a too-wide integer, is Type: the first operand whole first` | `Type`, `Expected` `["int", "rational"]`, not `text` | 66594 |
| `dilf4s rules: * of text, then a too-wide integer, is Type: the first operand whole first` | `Type`, `Expected` `["int", "rational"]`, not `text` | 69726 |
| `dilf4s rules: - of text, then a too-wide integer, is Type: the first operand whole first` | `Type`, `Expected` `["int", "rational"]`, not `text` | 66112 |
| `dilf4s rules: * of two 4096-bit integers, then text, is Type: before the too-wide product` | `Type`, `Expected` `["int", "rational"]`, not `text` | 22342 |
| `dilf4s rules: - of a too-wide integer, then text, is Limit: the first operand whole first` | `Limit` `NumberBits` | 66112 |
| `dilf4s rules: intersect of text and null is Type: only an array's null superset is false` | `Type`, `Expected` `["array"]`, not `text` | 6666 |
| `dilf4s rules: intersect of null and text is true, whatever the superset` | `true` | 6693 |
| `dilf4s rules: in of null and an array holding null is false` | `false` | 4997 |
| `dilf4s rules: in of null and a number is false, whatever the haystack` | `false` | 3913 |
| `dilf4s rules: in of a number and null is Type` | `Type` `Membership` | 3886 |
| `dilf4s rules: join renders null as empty` | `"1--2"` | 6680 |
| `dilf4s rules: intersect of text and a number is Type: the first argument's kind first` | `Type`, `Expected` `["array"]`, not `text` | 6042 |
| `dilf4s rules: cat of a too-wide integer, then a map, is Limit: the first piece whole first` | `Limit` `NumberBits` | 616462 |
| `dilf4s rules: cat of a map, then a too-wide integer, is Type: the first piece whole first` | `Type` `TextRendering` | 616462 |
| `dilf4s rules: join of a too-wide integer, then a map, is Limit: the first piece whole first` | `Limit` `NumberBits` | 618226 |
| `dilf4s rules: join of a map, then a too-wide integer, is Type: the first piece whole first` | `Type` `TextRendering` | 618226 |
| `dilf4s rules: join of text by a number is Type: the array's kind first` | `Type`, `Expected` `["array"]`, not `text` | 4117 |
| `dilf4s rules: join of a map by a number is Type: the separator's kind before any piece's` | `Type`, `Expected` `["text"]`, not `int` | 4346 |
| `dilf4s rules: missing_some of keys that are not an array is Arity` | `Arity` | 5760 |
| `dilf4s rules: missing_some of keys that are not an array is Arity, before the minimum's kind` | `Arity` | 6176 |
| `dilf4s rules: a missing key is split on each dot and read as written: an empty part is a key, and a leading $ names no binding` | `["$current.k",".","a.b"]` | 13897 |
| `dilf4s rules: a let name spelled as bytes is BindingShape in the array form` | `Malformed` `BindingShape` | 8948 |
| `dilf4s rules: a let's one binding in the object form, its name led by an underscore` | `1` | 7917 |
| `dilf4s rules: a let name spelled as bytes is a name in the object form` | `1` | 10434 |
| `dilf4s rules: a program that renders 256 levels deep, from 255 of text` | `0` | 319362 |
| `dilf4s rules: a program that renders 257 levels deep, from 256 of text, is Limit` | `Limit` `SurfaceDepth` | 319700 |
| `dilf4s rules: a program of size 2^18, its one key counted by its length and one more` | `0` | 54532274 |
| `dilf4s rules: a program of size 2^18 + 1 is Limit` | `Limit` `ProgramSize` | 54532404 |
| `dilf4s rules: entries bounds each pair before the array of them: the weight, not the depth` | `Limit` `ValueWeight` | 184555744 |
| `dilf4s ed25519_verify_strict: an R of mixed order verifies: the equation takes the cofactor` | `true` | 47564 |
| `dilf4s ed25519_verify: a number for the key and text for the message: the key's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 41179 |
| `dilf4s ed25519_verify: a number for the message and text for the signature: the message's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 37755 |
| `dilf4s ed25519_verify: a 1-byte key and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 38021 |
| `dilf4s ed25519_verify_strict: a number for the key and text for the message: the key's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 43635 |
| `dilf4s ed25519_verify_strict: a number for the message and text for the signature: the message's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 40211 |
| `dilf4s ed25519_verify_strict: a 1-byte key and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 40477 |
| `dilf4s secp256k1_verify: a number for the key and text for the message: the key's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 28795 |
| `dilf4s secp256k1_verify: a number for the message and text for the signature: the message's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 25371 |
| `dilf4s secp256k1_verify: a 1-byte key and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 25637 |
| `dilf4s bip340_verify: a number for the key and text for the message: the key's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 29971 |
| `dilf4s bip340_verify: a number for the message and text for the signature: the message's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 26547 |
| `dilf4s bip340_verify: a 1-byte key and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 26813 |
| `dilf4s bls_verify: a number for the key and text for the message: the key's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 310347 |
| `dilf4s bls_verify: a number for the message and text for the signature: the message's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 306923 |
| `dilf4s bls_verify: a 1-byte key and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 307189 |
| `dilf4s schnorr_verify: a number for the key and text for the message: the key's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 55813 |
| `dilf4s schnorr_verify: a number for the message and text for the signature: the message's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 38919 |
| `dilf4s schnorr_verify: a 1-byte key and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 25266 |
| `dilf4s ecrecover: a number for the digest and text for the signature: the digest's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 42362 |
| `dilf4s ecrecover: a 31-byte digest and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 45807 |
| `dilf4s bls_aggregate_verify: text for the keys and a number for the message: the keys' kind first` | `Type`, `Expected` `["array"]`, not `text` | 341751 |
| `dilf4s bls_aggregate_verify: a number among the keys and text for the message: the key's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 341859 |
| `dilf4s bls_aggregate_verify: a number for the message and text for the signature: the message's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 336769 |
| `dilf4s bls_aggregate_verify: a 1-byte key and a number for the message: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `int` | 341963 |
| `dilf4s bls_aggregate_verify: a 1-byte key and text for the signature: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `text` | 335370 |
| `dilf4s bls_aggregate_verify: a 1-byte key, then a number among the keys: every kind before any width` | `Type`, `Expected` `["bytes"]`, not `int` | 378652 |
| `dilf4s ecvrf_verify: a number for alpha and a 1-byte proof: alpha's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 147444 |
| `dilf4s ecvrf_verify: a number for alpha and text for the proof: alpha's kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 147339 |
| `dilf4s ecvrf_verify: a 31-byte key and a number for alpha: the key's width first` | `Crypto` `ByteWidth` | 155790 |
| `dilf4s groth16_verify: a number for the public values and text for the proof: the public values' kind first` | `Type`, `Expected` `["bytes"]`, not `int` | 497755 |
| `dilf4s groth16_verify: a 31-byte key and a number for the public values: the key's width first` | `Crypto` `ByteWidth` | 497753 |
| `dilf4s bn254_add: a 1-byte first point and a number for the second: the first's width first` | `Crypto` `ByteWidth` | 10668 |
| `dilf4s bn254_mul: a 1-byte point and a number for the scalar: the point's width first` | `Crypto` `ByteWidth` | 24468 |
| `dilf4s bn254_pairing: a 1-byte G1 point and a number for the G2 point: the G1 point's width first` | `Crypto` `ByteWidth` | 145186 |
| `dilf4s bn254_pairing: a 1-byte G1 point in the first pair, then a number: the first pair whole first` | `Crypto` `ByteWidth` | 149097 |
| `dilf4s bn254_pairing: one array of a pair and a number is itself a pair: Type at its G1 point` | `Type`, `Expected` `["bytes"]`, not `array` | 146497 |

## `zk_jlvm_v8.json`: the guest

The same 10 calls, with the same programs, data, gas limits, statements and outcomes as in version 7. The guest links
the evaluator and the proof verifiers, so the changes above move its ELF and its key. It was then proved once more, when the
vector files' models and the harness moved out of what the proved program compiles (`lang/rust/zk/README.md`): the same
statements, under the key below.

The one proved call, `contract multisig_wallet: 2 of 3 owners sign`, is proved again (6,515,837 cycles), under:

- `programVKey` `0x00e8a3cc103860a91b837b36435f43dc3211890b396e51948400c457efc37076`;
- `elfSha256` `f497f222cd386e91b2c5082c38a3d0bb49b56bc9862e58e066ce5c797a4dedec`.

## `canonical_encoding_v5.json`: 2 added rows

`cborRejections` gains `a18000` and `a1a000`: a map whose key is an empty array, and one whose key is an empty map. Each
is `Unsupported` `NonTextKey` at offset 1. A key that is a container is refused where it ends, and an empty one ends
at its head.

## `refusals_v4.json`: 20 added rows

| Row | Outcome |
|---|---|
| `merkle consistency: 0 to 0` | accepted |
| `merkle consistency: 0 to 0, against another new root` | `InvalidProof` `EqualSizes` |
| `merkle consistency: 0 to 0, two equal roots that are not the empty tree's` | `InvalidProof` `EmptyOldTree` |
| `merkle consistency: 0 to 0, with a path: the empty old tree's reason, not equal sizes'` | `InvalidProof` `EmptyOldTree` |
| `merkle consistency: 0 to 3` | accepted |
| `merkle consistency: 0 to 3, against another old root` | `InvalidProof` `EmptyOldTree` |
| `merkle consistency: 0 to 3, with a path` | `InvalidProof` `EmptyOldTree` |
| `merkle consistency: 2 to 2` | accepted |
| `merkle consistency: 2 to 2, with a path` | `InvalidProof` `EqualSizes` |
| `merkle consistency: 2 to 2, against another new root` | `InvalidProof` `EqualSizes` |
| `merkle consistency: 1 to 2, no path: a perfect old tree's root is not one` | `InvalidProof` `EmptyPath` |
| `merkle consistency: 3 to 4, no path` | `InvalidProof` `EmptyPath` |
| `merkle consistency: 1 to 4, a path one digest short` | `InvalidProof` `PathTooShort` |
| `merkle consistency: 3 to 4, a path one digest short` | `InvalidProof` `PathTooShort` |
| `merkle consistency: 1 to 4, a path one digest long` | `InvalidProof` `PathTooLong` |
| `merkle consistency: 3 to 4, against another old root and another new one: the old first` | `RootMismatch` |
| `merkle consistency: 3 to 4, against another new root` | `RootMismatch` |
| `trie: precedence: a branch with a value at the end of a fixed(1) key: its value first, then its depth` | `InvalidProof` `BranchValue` |
| `merkle verify: precedence: a leaf over the cap, and a proof that is no record: the leaf first` | `TooLarge` |
| `merkle consistency verify: 0 to 0, against another new root: false` | accepted, `false` |

## `signing_v4.json`: 27 added rows

One section is new, `blsFastAggregate`: `verifyingKeys`, `message`, `signature`, and the `result` as a `verification`
row holds it (`bls-fast-aggregate-case` in `signing-vectors.cddl`).

| Section | Rows | What they pin |
|---|---|---|
| `verification` (708 to 721) | `small-order-a-cofactorless`, `identity-r-cofactorless`, under each of the three Ed25519 rules | a small-order key, and a small-order `R` under an honest key, each with a signature whose equation holds without the cofactor, so ZIP-215 gives `valid` and the strict and libsodium rules refuse the point |
| | `r-point-x-not-below-n`, `r-zero-high-s`, under secp256k1 and P-256 | ECDSA: a signature whose point has `x` at least `n`, reduced before it is compared; and `r = 0` beside a high `s` |
| | `key-x-plus-p`, `signature-x-c1-plus-p`, `signature-x-c0-plus-p`, under BLS | a coordinate that is a valid point's plus `p` is refused, not reduced |
| `keyDecoding` (105 to 109) | `x-plus-p`, for P-256, secp256k1, BIP-340 and tagged Schnorr | the same, for the other curves' keys |
| `blsFastAggregate` (10, new) | `two-keys`, `wrong-message`, `one-key-missing` | the verdicts |
| | `key-and-its-negative-identity-signature`, `no-keys-identity-signature` | keys whose sum is the identity, and no keys, are `invalid` even with the identity as the signature |
| | `no-keys-short-signature`, `no-keys-signature-not-in-G2` | with no keys the signature is still refused if it is malformed |
| | `key-not-in-G1-later-short-key`, `identity-key-short-signature`, `identity-key-signature-not-in-G2` | the order: every width, then the keys, then the signature |

## `vrf_v4.json`: 12 added rows

`rejections` goes from 36 to 48, with the same four rows in each of the three suites:

| Row | What it pins |
|---|---|
| `key-x-zero-sign-bit`, `gamma-x-zero-sign-bit` | `x = 0` with the sign bit set: the RFC 9381 suites refuse the encoding (`InvalidPublicKey`, `InvalidGamma`); draft-03 decodes it, so the key is `SmallOrderPublicKey` and the Gamma `ChallengeMismatch` |
| `gamma-order-8` | a Gamma of small order decodes: `ChallengeMismatch`, not `InvalidGamma` |
| `gamma-not-a-point-s-is-l` | Gamma is decoded before `s` is compared with `L`: `InvalidGamma` |

## `zk_v4.json`: 19 added rows

| Section | Rows |
|---|---|
| `add` | 21 to 24 |
| `mul` | 24 to 25 |
| `pairing` | 22 to 30 |
| `sp1Groth16` | 31 to 32: `public values whose SHA-256 has bit 253 set`, whose digest an implementation that clears two bits and not three gets wrong |
| `groth16` | 17 to 23: `A.y equal to p`, `B and C the identity: B first`, `gamma 129 bytes and delta 127 bytes: gamma first`, `a 255-byte proof and four inputs: the proof's width first`, `beta 127 bytes and gamma 129 bytes: beta first`, `gamma and delta the identity: gamma first` |

## `sigma_refusals_v4.json`: 9 added rows

`cases` goes from 21 to 30:

| Row | What it pins |
|---|---|
| `depth-64`, `depth-65` | the deepest proposition accepted, and one level more, the deep part not last |
| `threshold-k-negative`, `threshold-k-2^31` | a `k` below 1 is `Threshold`; one that a signed 32-bit integer can't hold is `ThresholdInteger` |
| `threshold-k-and-children-of-the-wrong-kind` | `k` is read first: `ThresholdInteger` |
| `threshold-k-0-at-depth-65` | an outer node's `k` is refused before the depth of its children: `Threshold` |
| `dhtuple-identity-g-and-off-curve-h` | every point is decoded before any is refused as the identity: `NotOnCurve` of `h` |
| `dhtuple-off-curve-u-and-v`, `dhtuple-off-curve-v` | the refusal names the point: `u` before `v`, then `v` |

The bound on leaves and the heaviest proposition have no rows here: a row takes about 400 KB. Each implementation's own
tests cover them.
