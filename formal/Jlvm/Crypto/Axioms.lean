import Jlvm.Crypto.Ops

/-
Every theorem of Jlvm/Crypto, with the axioms it rests on. CI compares what the build prints here with the exact list.
-/

#print axioms Jlvm.Crypto.length_beBytes
#print axioms Jlvm.Crypto.Algorithm.length_hash
#print axioms Jlvm.Crypto.commit_bytes_ne
#print axioms Jlvm.Crypto.HashOp.mem_every
#print axioms Jlvm.Crypto.HashOp.ofOp_op
#print axioms Jlvm.Crypto.HashOp.run_digest
