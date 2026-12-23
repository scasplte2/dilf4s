import Jlvm.Crypto.Family

/-
The JLVM's errors, each with its typed reason (shared/schemas/jlvm-errors.cddl). A reason no input can reach has no case
here: jlvm.md section 3 lists the evaluator's own faults, a gas limit is a `Nat`, and every text and encoding the model
writes is within its bounds.
-/

namespace Jlvm

/-- `jlvm-removed-op`: names that read like operations but are not (jlvm.md section 1). -/
inductive RemovedOp where
  | proveDlogVerify | proveDhtupleVerify | mptVerify | mptPrefixVerify | smtVerify | noop
  deriving DecidableEq, Repr

def RemovedOp.wire : RemovedOp → String
  | .proveDlogVerify => "prove_dlog_verify"
  | .proveDhtupleVerify => "prove_dhtuple_verify"
  | .mptVerify => "mpt_verify"
  | .mptPrefixVerify => "mpt_prefix_verify"
  | .smtVerify => "smt_verify"
  | .noop => "noop"

/-- A removed operation, read from its name. -/
def RemovedOp.ofWire (s : String) : Option RemovedOp :=
  [.proveDlogVerify, .proveDhtupleVerify, .mptVerify, .mptPrefixVerify, .smtVerify, .noop].find? (·.wire == s)

/-- `jlvm-call-name`: what the text heading an array names, an operation with its spelling, which may be an alias. -/
inductive CallName where
  | operation (op : Op) (name : Preview)
  | variable
  | removed (op : RemovedOp)
  deriving DecidableEq, Repr

/-- `jlvm-path-refusal`: why a `var` path does not parse, or a computed one names a binding. -/
inductive PathRefusal where
  | emptyPathSegment (path : Preview)
  | emptyBindingName (path : Preview)
  | computedBinding (path : Preview)
  deriving DecidableEq, Repr

/-- `jlvm-malformed-reason`. -/
inductive MalformedReason where
  | canonical (cause : CanonicalError)
  | data (cause : CanonicalError)
  | render (cause : NotJson)
  | decode (refusal : Crypto.DecodeRefusal)
  | hexTextSurface
  | objectShape
  | varPathShape
  | varArguments
  | unquotedDefault
  | varPath (refusal : PathRefusal)
  | unspellablePath (path : Preview)
  | nullDefault
  | spreadUnsupported (op : Op)
  | spreadArgumentList (op : Op)
  | spreadKind (op : Op) (actual : ValueKind)
  | bindingShadow (path name : Preview)
  | formArguments (op : Op) (expected : ArgumentCount) (actual : Nat)
  | bindingName (name : Preview)
  | bindingShape
  | bindingsShape
  | duplicateBinding
  | unboundBinding (name : Preview)
  | arrayCall (call : CallName)
  | removedOperation (op : RemovedOp)
  | unknownOperation (name : Preview)
  deriving DecidableEq, Repr

/-- Where an operation-level error arose (`jlvm-site`): an operation, or `var`, a computed path's read. -/
inductive Site where
  | op (o : Op)
  | var
  deriving DecidableEq, Repr, Inhabited

/-- A site's wire text: the operation's name, or `var`. -/
def Site.wire : Site → String
  | .op o => o.wire
  | .var => "var"

/-- `jlvm-role`, but for the cryptographic operations' arguments, whose families have their own roles. -/
inductive Role where
  | argument | key | path | segment | spread
  deriving DecidableEq, Repr

/-- `jlvm-type-reason`, but for `Entry`, a trie operation's. -/
inductive TypeReason where
  | expected (kinds : List ValueKind) (actual : ValueKind) (role : Role)
  | ordering (left right : ValueKind)
  | length (actual : ValueKind)
  | textRendering (actual : ValueKind)
  | membership (needle haystack : ValueKind)
  deriving DecidableEq, Repr

/-- `jlvm-arithmetic-reason`. -/
inductive ArithmeticReason where
  | divisionByZero
  | exponentRange (limit : Nat)
  /-- `cause` is the renderer's, which the schema has no field for. -/
  | nonTerminatingDecimal (numerator : Magnitude) (denominatorBits : Nat) (cause : NotJson)
  deriving DecidableEq, Repr

/-- `jlvm-domain-reason`, but for a Merkle profile's and a trie mode's, which their families hold. -/
inductive DomainReason where
  | emptySeparator
  | invalidHex
  | negativeInteger
  | pathSegmentWidth
  | integerWidth (max : Nat)
  | integerDoesNotFit (width : Nat)
  | computedPath (refusal : PathRefusal)
  deriving DecidableEq, Repr

/-- `jlvm-construct`: what built a value past a bound. -/
inductive Construct where
  | operation (op : Op)
  | arrayLiteral
  | objectLiteral
  deriving DecidableEq, Repr

/-- `jlvm-limit-reason`. -/
inductive LimitReason where
  | numberBits (op : Op) (max : Nat)
  | valueWeight (construct : Construct) (max : Nat)
  | canonical (construct : Construct) (cause : CanonicalError)
  | valueEncoding (op : Op) (max : Nat)
  | dedupElements (op : Op) (max : Nat)
  | gasRange (bits max : Nat)
  | surfaceDepth (actual max : Nat)
  | programSize (max : Nat)
  | programDepth (max : Nat)
  | canonicalDepth (max : Nat)
  | canonicalWeight (max : Nat)
  deriving DecidableEq, Repr

/-- Parse and run-time errors (jlvm.md section 3), whole: each operation-level one with its site (the error's `op`). A
cryptographic operation's refusal of its arguments is its family's. `Fault` adds `OutOfGas`. -/
inductive Err where
  | malformed (reason : MalformedReason)
  | type (site : Site) (reason : TypeReason)
  | arity (site : Site) (expected : ArgumentCount) (actual : Nat)
  | arithmetic (site : Site) (reason : ArithmeticReason)
  | domain (site : Site) (reason : DomainReason)
  | limit (reason : LimitReason)
  | crypto (refusal : Crypto.CryptoRefusal)
  deriving DecidableEq, Repr

end Jlvm
