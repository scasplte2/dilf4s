/-
The operations of the language and their names (shared/schemas/jlvm.cddl), apart from what any of them does: the
evaluator and each family of Jlvm/Crypto name them by this one type.
-/

namespace Jlvm

/-- The operations of language version 1, by the rules of `jlvm-op` (shared/schemas/jlvm.cddl), in its order: a closed
type, so a name that is not an identifier (`!`, `===`) is still a typed member (`not`, `strictEq`). Text names an
operation only at the surface, where `Op.ofWire` and `opNamed` read it. -/
inductive Op where
  | «if» | and | or | not | truthy | «default» | «let» | eq | ne | strictEq | strictNe | lt | le | gt | ge | add | sub
  | mul | div | mod | min | max | abs | round | roundHalfUp | floor | ceil | pow | map | filter | reduce | all | «some»
  | «none» | find | count | merge | «in» | intersect | unique | slice | reverse | flatten | length | cat | substr | lower
  | upper | join | split | trim | startsWith | endsWith | keys | values | entries | get | has | set | unset | «exists»
  | missing | missingSome | typeOf | hex | unhex | hexToInt | bytesToInt | intToBytes | sha256 | sha3_256 | keccak256
  | blake2b256 | ed25519Verify | ed25519VerifyStrict | secp256k1Verify | bip340Verify | ecrecover | blsVerify
  | blsAggregateVerify | poseidon | pmtVerify | groth16Verify | ecvrfVerify | bn254Add | bn254Mul | bn254Pairing
  | schnorrVerify | sigmaVerify | merkleVerify | merkleConsistencyVerify | trieVerify | triePrefixVerify
  | trieRangeVerify
  deriving DecidableEq, Repr, Inhabited

/-- An operation's wire name (`jlvm-op`). -/
def Op.wire : Op → String
  | .«if» => "if" | .and => "and" | .or => "or" | .not => "!" | .truthy => "!!" | .«default» => "default"
  | .«let» => "let" | .eq => "==" | .ne => "!=" | .strictEq => "===" | .strictNe => "!==" | .lt => "<" | .le => "<="
  | .gt => ">" | .ge => ">=" | .add => "+" | .sub => "-" | .mul => "*" | .div => "/" | .mod => "%" | .min => "min"
  | .max => "max" | .abs => "abs" | .round => "round" | .roundHalfUp => "round_half_up" | .floor => "floor"
  | .ceil => "ceil" | .pow => "pow" | .map => "map" | .filter => "filter" | .reduce => "reduce" | .all => "all"
  | .«some» => "some" | .«none» => "none" | .find => "find" | .count => "count" | .merge => "merge" | .«in» => "in"
  | .intersect => "intersect" | .unique => "unique" | .slice => "slice" | .reverse => "reverse"
  | .flatten => "flatten" | .length => "length" | .cat => "cat" | .substr => "substr" | .lower => "lower"
  | .upper => "upper" | .join => "join" | .split => "split" | .trim => "trim" | .startsWith => "startsWith"
  | .endsWith => "endsWith" | .keys => "keys" | .values => "values" | .entries => "entries" | .get => "get"
  | .has => "has" | .set => "set" | .unset => "unset" | .«exists» => "exists" | .missing => "missing"
  | .missingSome => "missing_some" | .typeOf => "typeof" | .hex => "hex" | .unhex => "unhex"
  | .hexToInt => "hex_to_int" | .bytesToInt => "bytes_to_int" | .intToBytes => "int_to_bytes" | .sha256 => "sha256"
  | .sha3_256 => "sha3_256" | .keccak256 => "keccak256" | .blake2b256 => "blake2b256"
  | .ed25519Verify => "ed25519_verify" | .ed25519VerifyStrict => "ed25519_verify_strict"
  | .secp256k1Verify => "secp256k1_verify" | .bip340Verify => "bip340_verify" | .ecrecover => "ecrecover"
  | .blsVerify => "bls_verify" | .blsAggregateVerify => "bls_aggregate_verify" | .poseidon => "poseidon"
  | .pmtVerify => "pmt_verify" | .groth16Verify => "groth16_verify" | .ecvrfVerify => "ecvrf_verify"
  | .bn254Add => "bn254_add" | .bn254Mul => "bn254_mul" | .bn254Pairing => "bn254_pairing"
  | .schnorrVerify => "schnorr_verify" | .sigmaVerify => "sigma_verify" | .merkleVerify => "merkle_verify"
  | .merkleConsistencyVerify => "merkle_consistency_verify" | .trieVerify => "trie_verify"
  | .triePrefixVerify => "trie_prefix_verify" | .trieRangeVerify => "trie_range_verify"

/-- Every operation, in `jlvm-op`'s order. -/
def Op.every : List Op :=
  [.«if», .and, .or, .not, .truthy, .«default», .«let», .eq, .ne, .strictEq, .strictNe, .lt, .le, .gt, .ge, .add, .sub,
   .mul, .div, .mod, .min, .max, .abs, .round, .roundHalfUp, .floor, .ceil, .pow, .map, .filter, .reduce, .all, .«some»,
   .«none», .find, .count, .merge, .«in», .intersect, .unique, .slice, .reverse, .flatten, .length, .cat, .substr,
   .lower, .upper, .join, .split, .trim, .startsWith, .endsWith, .keys, .values, .entries, .get, .has, .set, .unset,
   .«exists», .missing, .missingSome, .typeOf, .hex, .unhex, .hexToInt, .bytesToInt, .intToBytes, .sha256, .sha3_256,
   .keccak256, .blake2b256, .ed25519Verify, .ed25519VerifyStrict, .secp256k1Verify, .bip340Verify, .ecrecover,
   .blsVerify, .blsAggregateVerify, .poseidon, .pmtVerify, .groth16Verify, .ecvrfVerify, .bn254Add, .bn254Mul,
   .bn254Pairing, .schnorrVerify, .sigmaVerify, .merkleVerify, .merkleConsistencyVerify, .trieVerify,
   .triePrefixVerify, .trieRangeVerify]

/-- `every` lists every operation. -/
theorem Op.mem_every (o : Op) : o ∈ Op.every := by cases o <;> decide

/-- The operation a wire name names: `none` for text that names none. -/
def Op.ofWire (s : String) : Option Op := Op.every.find? (·.wire == s)

/-- Reading an operation's wire name gives the operation back: the wire names are distinct, so reading one is exact. -/
theorem Op.ofWire_wire (o : Op) : Op.ofWire o.wire = Option.some o := by cases o <;> decide +kernel

/-- How many arguments an operation takes (`jlvm-argument-count`). -/
inductive ArgumentCount where
  | exactly (count : Nat)
  | between (min max : Nat)
  | atLeast (min : Nat)
  deriving DecidableEq, Repr, Inhabited

end Jlvm
