import Jlvm.Crypto.Commitment
import Jlvm.Crypto.ConsistencyTheorems
import Jlvm.Crypto.CurveOps
import Jlvm.Crypto.MerkleTheorems
import Jlvm.Crypto.OpsTheorems
import Jlvm.Crypto.PoseidonMerkleTheorems
import Jlvm.Crypto.TrieBuild
import Jlvm.Crypto.TrieListingTheorems

/-
The main theorems of Jlvm/Crypto, with the axioms each rests on. CI compares what the build prints here with the exact list.
-/

#print axioms Jlvm.Crypto.length_beBytes
#print axioms Jlvm.Crypto.Algorithm.length_hash
#print axioms Jlvm.Crypto.commit_bytes_ne
#print axioms Jlvm.Crypto.HashOp.run_digest
#print axioms Jlvm.Crypto.Sigma.sizeOf_lookup
#print axioms Jlvm.Crypto.Collides.found
#print axioms Jlvm.Crypto.Merkle.Profile.leafInput_ne_nodeInput
#print axioms Jlvm.Crypto.Merkle.inclusion_sound
#print axioms Jlvm.Crypto.Merkle.inclusionHolds_sound
#print axioms Jlvm.Crypto.Merkle.inclusion_complete
#print axioms Jlvm.Crypto.Merkle.rootOf_binds
#print axioms Jlvm.Crypto.Merkle.consistency_sound_hashes
#print axioms Jlvm.Crypto.Merkle.consistency_sound
#print axioms Jlvm.Crypto.Merkle.consistencyHolds_sound
#print axioms Jlvm.Crypto.Merkle.consistency_empty
#print axioms Jlvm.Crypto.Merkle.consistency_needs_head
#print axioms Jlvm.Crypto.PoseidonMerkle.fold_sound
#print axioms Jlvm.Crypto.PoseidonMerkle.fold_complete
#print axioms Jlvm.Crypto.PoseidonMerkle.verify_sound
#print axioms Jlvm.Crypto.PoseidonMerkle.runPmt_sound
#print axioms Jlvm.Crypto.Trie.leafInput_inj
#print axioms Jlvm.Crypto.Trie.branchInput_inj
#print axioms Jlvm.Crypto.Trie.leafInput_ne_branchInput
#print axioms Jlvm.Crypto.Trie.verify_sound
#print axioms Jlvm.Crypto.Trie.verify_complete
#print axioms Jlvm.Crypto.Trie.lookup_sound
#print axioms Jlvm.Crypto.Trie.keyHolds_sound
#print axioms Jlvm.Crypto.Trie.list_sound
#print axioms Jlvm.Crypto.Trie.Holds.sorted
#print axioms Jlvm.Crypto.Trie.bits_prefix
#print axioms Jlvm.Crypto.Trie.prefixHolds_sound
#print axioms Jlvm.Crypto.Trie.rangeHolds_sound
#print axioms Jlvm.Crypto.committable_iff
#print axioms Jlvm.Crypto.commit_injective
#print axioms Jlvm.Crypto.Merkle.inclusionHolds_values
#print axioms Jlvm.Crypto.Merkle.consistencyHolds_values
#print axioms Jlvm.Crypto.Trie.keyHolds_values
#print axioms Jlvm.Crypto.Trie.prefixHolds_values
#print axioms Jlvm.Crypto.Trie.rangeHolds_values
#print axioms Jlvm.Crypto.merkleVerify_sound
#print axioms Jlvm.Crypto.merkleVerify_rfc6962_sound
#print axioms Jlvm.Crypto.merkleConsistencyVerify_sound
#print axioms Jlvm.Crypto.merkleConsistencyVerify_rfc6962_sound
#print axioms Jlvm.Crypto.trieVerify_sound
#print axioms Jlvm.Crypto.triePrefixVerify_sound
#print axioms Jlvm.Crypto.trieRangeVerify_sound
#print axioms Jlvm.Crypto.Trie.pathLt_bits
#print axioms Jlvm.Crypto.Trie.HoldsValues.sorted
#print axioms Jlvm.Crypto.Merkle.consistency_complete
#print axioms Jlvm.Crypto.Trie.build_holds
#print axioms Jlvm.Crypto.Trie.build_values
