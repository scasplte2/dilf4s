import Jlvm.Crypto.Hash
import Jlvm.Program

/-
A program's identity (jlvm.md section 1, "Canonical form and identity").
-/

namespace Jlvm

def programTag : Crypto.DomainTag := ⟨"dilf4s/jlvm/program/v1", by decide⟩

/-- The tagged hash of a program's canonical CBOR, for a program that `readProgram` or `ofCanonical` gives. An `Expr` built
by hand can hold a data path no program has (section 1), whose rendering another path shares. -/
def identity (a : Crypto.Algorithm) (e : Expr) : Crypto.Digest :=
  Crypto.tagged a programTag (Cbor.encode (canonicalForm e))

end Jlvm
