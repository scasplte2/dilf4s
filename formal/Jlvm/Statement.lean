import Jlvm.Eval
import Jlvm.Identity

/-
A proved call's statement (docs/specs/zk-jlvm.md section 2; shared/schemas/zk-jlvm.cddl): what the guest commits of the
call it ran and of what came of it.
-/

namespace Jlvm

/-- `jlvm-error-kind` (jlvm-errors.cddl). -/
inductive ErrorKind where
  | malformed | type | arity | arithmetic | domain | crypto | limit | outOfGas
  deriving DecidableEq, Repr

def ErrorKind.wire : ErrorKind → String
  | .malformed => "Malformed"
  | .type => "Type"
  | .arity => "Arity"
  | .arithmetic => "Arithmetic"
  | .domain => "Domain"
  | .crypto => "Crypto"
  | .limit => "Limit"
  | .outOfGas => "OutOfGas"

namespace Crypto

/-- `zk-jlvm-cause`: a cause's family, as the one key, and that family's kind. -/
def Cause.committed : Cause → Value
  | .hash _ => cause "hash" "InvalidLength"
  | .merkle e => cause "merkle" <| match e with
    | .indexOutOfRange _ _ => "IndexOutOfRange"
    | .invalidSizes _ _ => "InvalidSizes"
    | .invalidProof _ => "InvalidProof"
    | .rootMismatch _ _ => "RootMismatch"
    | .encoding _ => "Encoding"
    | .tooLarge _ => "TooLarge"
  | .trie e => cause "trie" <| match e with
    | .invalidKey _ => "InvalidKey"
    | .invalidProof _ => "InvalidProof"
    | .rootMismatch _ _ => "RootMismatch"
    | .encoding _ => "Encoding"
    | .notCovered _ => "NotCovered"
    | .tooLarge _ => "TooLarge"
  | .poseidon _ => cause "poseidon" "NonCanonical"
  | .poseidonMerkle e => cause "poseidonMerkle" <| match e with
    | .position _ _ => "Position"
    | .depth _ => "Depth"
    | .encoding _ => "Encoding"
    | .depthMismatch _ _ => "DepthMismatch"
where cause (family kind : String) : Value := .map [(family, .text kind)]

def CurveCause.committed : CurveCause → Value
  | .signing e => cause "signing" <| match e with
    | .invalidEncoding _ _ => "InvalidEncoding"
    | .invalidKey _ => "InvalidKey"
  | .sigma e => cause "sigma" <| match e with
    | .invalidProposition _ => "InvalidProposition"
    | .invalidPoint _ _ => "InvalidPoint"
    | .proofLength _ _ => "ProofLength"
    | .responseOutOfRange => "ResponseOutOfRange"
  | .vrf e => cause "vrf" <| match e with
    | .malformed _ _ _ => "Malformed"
    | .invalidPublicKey => "InvalidPublicKey"
    | .smallOrderPublicKey => "SmallOrderPublicKey"
    | .invalidGamma => "InvalidGamma"
    | .nonCanonicalScalar => "NonCanonicalScalar"
    | .hashToCurveFailed => "HashToCurveFailed"
    | .challengeMismatch => "ChallengeMismatch"
  | .zk e => cause "zk" <| match e with
    | .malformed _ => "Malformed"
    | .invalidPoint _ => "InvalidPoint"
  | .groth16 e => cause "groth16" <| match e with
    | .malformed _ => "Malformed"
    | .invalidProof _ => "InvalidProof"
    | .pairingCheckFailed => "PairingCheckFailed"
    | .rejected _ => "Rejected"
where cause (family kind : String) : Value := .map [(family, .text kind)]

/-- The operation that refused, the error's kind, and the cause it wraps. -/
def CryptoRefusal.committed : CryptoRefusal → Op × ErrorKind × Option Value
  | .hash op r => (op.op, match r with
    | .type _ => (.type, none)
    | .arity _ _ => (.arity, none)
    | .domain _ => (.domain, none)
    | .crypto (.refused _ cause) => (.crypto, some cause.committed)
    | .crypto _ => (.crypto, none))
  | .curve op r => (op.op, match r with
    | .type _ _ _ => (.type, none)
    | .arity _ _ => (.arity, none)
    | .crypto (.refused _ cause) => (.crypto, some cause.committed)
    | .crypto _ => (.crypto, none))

end Crypto

/-- `zk-jlvm-error`: an error's kind, its `op`, and its cause's family and kind. A reason is never committed. -/
def Fault.committed (f : Fault) : Value :=
  let error (kind : ErrorKind) (site : Option Site) (cause : Option Value) := Value.mapOf <|
    ("error", .text kind.wire) :: (site.map fun s => ("op", .text s.wire)).toList ++ (cause.map (("cause", ·))).toList
  match f with
  | .outOfGas _ _ => error .outOfGas none none
  | .err e => match e with
    | .malformed _ => error .malformed none none
    | .limit _ => error .limit none none
    | .type site _ => error .type (some site) none
    | .arity site _ _ => error .arity (some site) none
    | .arithmetic site _ => error .arithmetic (some site) none
    | .domain site _ => error .domain (some site) none
    | .crypto refusal =>
      let (op, kind, cause) := refusal.committed
      error kind (some (.op op)) cause

/-- The language version, and the gas schedule `Eval.lean` charges by. -/
def language : Nat := 1
def schedule : Nat := 6

structure Statement where
  program : Crypto.Digest
  input : Crypto.Digest
  bindings : Crypto.Digest
  gasLimit : Nat
  gasUsed : Nat
  outcome : Except Fault Crypto.Digest

def inputTag : Crypto.DomainTag := ⟨"dilf4s/zk/jlvm/input/v1", by decide⟩
def bindingTag : Crypto.DomainTag := ⟨"dilf4s/zk/jlvm/binding/v1", by decide⟩
def bindingsTag : Crypto.DomainTag := ⟨"dilf4s/zk/jlvm/bindings/v1", by decide⟩
def resultTag : Crypto.DomainTag := ⟨"dilf4s/zk/jlvm/result/v1", by decide⟩

/-- Why a call has no statement (zk-jlvm.md section 1). -/
inductive NoStatement where
  | gasLimit | duplicateBinding
  deriving DecidableEq, Repr

/-- A call run as the guest runs it, its program and data given as their canonical CBOR (zk-jlvm.md section 1), and what
it commits. A gas limit is a 64-bit unsigned integer, and then no binding is named twice (section 3's order). -/
def statement (program : Expr) (data : Value) (bindings : List (String × Value)) (gasLimit : Nat) :
    Except NoStatement Statement :=
  if 2 ^ 64 ≤ gasLimit then .error .gasLimit
  else if ¬(bindings.map (·.1)).Nodup then .error .duplicateBinding
  else
  let run := evaluateInputs (.cbor (Cbor.encode (canonicalForm program))) (.cbor (Cbor.encode data)) bindings gasLimit
  let binding := fun (name, v) =>
    (Crypto.tagged .sha256 bindingTag (Cbor.encode (.text name) ++ Crypto.commit v)).val
  .ok {
    program := identity .sha256 program
    input := Crypto.tagged .sha256 inputTag (Crypto.commit data)
    bindings := Crypto.tagged .sha256 bindingsTag ((sortFields bindings).flatMap binding)
    gasLimit
    gasUsed := run.gasUsed
    outcome := run.result.map (Crypto.tagged .sha256 resultTag <| Crypto.commit ·) }

/-- What a statement of the program `1` says of its outcome, or why there is none. -/
def statementOfOne (bindings : List (String × Value)) (gasLimit : Nat) : Except NoStatement (Option Fault) :=
  (statement (.lit (.int 1)) .null bindings gasLimit).map fun s => match s.outcome with
    | .ok _ => none
    | .error f => some f

#guard statementOfOne [] 100000 matches .ok none
#guard statementOfOne [] (2 ^ 64 - 1) matches .ok (some (.err (.limit (.gasRange 64 _))))
#guard statementOfOne [] (2 ^ 64) matches .error .gasLimit
#guard statementOfOne [("a", .int 1), ("b", .int 1)] 100000 matches .ok none
#guard statementOfOne [("a", .int 1), ("a", .int 2)] 100000 matches .error .duplicateBinding
#guard statementOfOne [("a", .int 1), ("a", .int 2)] (2 ^ 64) matches .error .gasLimit

/-- A statement's fields but `version`, each digest written by `digest`. -/
def Statement.fields (digest : Crypto.Digest → Value) (s : Statement) : List (String × Value) :=
  [("language", .int language), ("schedule", .int schedule), ("program", digest s.program), ("input", digest s.input),
   ("bindings", digest s.bindings), ("gasLimit", .int s.gasLimit), ("gasUsed", .int s.gasUsed),
   ("outcome", match s.outcome with
     | .ok d => .map [("result", digest d)]
     | .error f => f.committed)]

/-- `zk-jlvm-statement`'s canonical CBOR: the guest's public values. -/
def Statement.publicValues (s : Statement) : List UInt8 :=
  Cbor.encode (Value.mapOf (("version", .int 1) :: s.fields (.bytes ·.val)))

end Jlvm
