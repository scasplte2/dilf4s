import Jlvm.Crypto.CurveOps

/-
The families of cryptographic operations the evaluator runs, each a closed type of its own with its own refusals. The
evaluator knows them only by `CryptoOp`; formal/README.md gives the steps that add one.
-/

namespace Jlvm.Crypto

/-- An operation of one of the families. -/
inductive CryptoOp where
  | hash (op : HashOp)
  | curve (op : CurveOp)
  deriving DecidableEq, Repr

/-- A family's refusal of an operation's arguments, whole. -/
inductive CryptoRefusal where
  | hash (op : HashOp) (refusal : Refusal)
  | curve (op : CurveOp) (refusal : CurveRefusal)
  deriving DecidableEq, Repr

def CryptoOp.op : CryptoOp → Op
  | .hash o => o.op
  | .curve o => o.op

/-- An operation applied to its evaluated arguments, once their gas is paid. -/
def CryptoOp.run (op : CryptoOp) (args : List Weighed) : Except CryptoRefusal Value :=
  match op with
  | .hash o => (o.run args).mapError (.hash o)
  | .curve o => (o.run args).mapError (.curve o)

end Jlvm.Crypto
