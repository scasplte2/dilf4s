import Jlvm.Crypto.Ops
import Jlvm.Crypto.Ecvrf
import Jlvm.Crypto.Secp256k1
import Jlvm.Crypto.Sigma

/-
The JLVM's signature and curve operations (docs/specs/jlvm.md section 6) over evaluated arguments: every argument's
kind in order, then every width in order, then what the bytes hold (conformance.md section 5).
-/

namespace Jlvm.Crypto

/-- The operations defined here. -/
inductive CurveOp where
  | secp256k1Verify
  | bip340Verify
  | ecrecover
  | schnorrVerify
  | sigmaVerify
  | ed25519Verify
  | ed25519VerifyStrict
  | ecvrfVerify
  deriving DecidableEq, Repr

def CurveOp.every : List CurveOp :=
  [.secp256k1Verify, .bip340Verify, .ecrecover, .schnorrVerify, .sigmaVerify, .ed25519Verify, .ed25519VerifyStrict,
   .ecvrfVerify]

theorem CurveOp.mem_every (o : CurveOp) : o ∈ CurveOp.every := by cases o <;> decide

/-- The language's operation. -/
def CurveOp.op : CurveOp → Op
  | .secp256k1Verify => .secp256k1Verify
  | .bip340Verify => .bip340Verify
  | .ecrecover => .ecrecover
  | .schnorrVerify => .schnorrVerify
  | .sigmaVerify => .sigmaVerify
  | .ed25519Verify => .ed25519Verify
  | .ed25519VerifyStrict => .ed25519VerifyStrict
  | .ecvrfVerify => .ecvrfVerify

def CurveOp.ofOp (o : Op) : Option CurveOp := CurveOp.every.find? (·.op = o)

theorem CurveOp.ofOp_op (o : CurveOp) : CurveOp.ofOp o.op = some o := by cases o <;> decide

/-! ### Refusals (shared/schemas/jlvm-errors.cddl) -/

/-- `jlvm-role`, the roles of these operations' arguments. -/
inductive CurveRole where
  | argument
  | publicKey
  | alpha
  | proof
  deriving DecidableEq, Repr

/-- `jlvm-crypto-cause`: the family that refused, and its error. -/
inductive CurveCause where
  | signing (error : SigningError)
  | sigma (error : Sigma.SigmaError)
  deriving DecidableEq, Repr

/-- `jlvm-crypto-reason`, a family's refusal with the cause the error holds beside it. -/
inductive CurveReason where
  | refused (role : CurveRole) (cause : CurveCause)
  | noRecoveredKey
  | byteWidth (role : CurveRole) (expected actual : Nat)
  deriving DecidableEq, Repr

/-- Why an operation refused its arguments. The error's `op` is the operation itself. -/
inductive CurveRefusal where
  | type (expected : List ValueKind) (actual : ValueKind) (role : CurveRole)
  | arity (expected : ArgumentCount) (actual : Nat)
  | crypto (reason : CurveReason)
  deriving DecidableEq, Repr

abbrev CurveChecked (α : Type) := Except CurveRefusal α

namespace CurveArgs

def mismatch {α : Type} (kind : ValueKind) (role : CurveRole) (v : Value) : CurveChecked α :=
  .error (.type [kind] (.of v) role)

def refusedBy {ε α : Type} (role : CurveRole) (cause : ε → CurveCause) (r : Except ε α) : CurveChecked α :=
  r.mapError fun e => .crypto (.refused role (cause e))

def bytes (role : CurveRole) : Value → CurveChecked (List UInt8)
  | .bytes b => .ok b
  | v => mismatch .bytes role v

/-- Bytes of one width. -/
def fixed (role : CurveRole) (width : Nat) (v : Value) : CurveChecked (List UInt8) := do
  let b ← bytes role v
  if b.length = width then pure b else throw (.crypto (.byteWidth role width b.length))

/-- Three arguments, each bytes, in order. -/
def three {α : Type} (run : List UInt8 → List UInt8 → List UInt8 → CurveChecked α) : List Value → CurveChecked α
  | [a, b, c] => do run (← bytes .argument a) (← bytes .argument b) (← bytes .argument c)
  | args => .error (.arity (.exactly 3) args.length)

end CurveArgs

/-! ### The operations -/

open CurveArgs

/-- `[key, message, signature]` under a scheme's verification over raw encodings. -/
def runSignature (verify : List UInt8 → List UInt8 → List UInt8 → Except SigningError Bool) :
    List Value → CurveChecked Value :=
  three fun key message sig => .bool <$> refusedBy .argument .signing (verify key message sig)

def runEcrecover : List Value → CurveChecked Value
  | [digest, sig] => do
    let digest ← bytes .argument digest
    let sig ← bytes .argument sig
    match ← refusedBy .argument .signing (Secp256k1.ecrecover digest sig) with
    | some address => pure (.bytes address)
    | none => throw (.crypto .noRecoveredKey)
  | args => .error (.arity (.exactly 2) args.length)

/-- `[key, message, proof]`: one `dlog` leaf. -/
def runSchnorr : List Value → CurveChecked Value :=
  three fun key message proof => .bool <$> refusedBy .argument .sigma (Sigma.schnorrVerify key message proof)

/-- `[proposition, proof, message]`: the proof's kind and the message's before the proposition is read. -/
def runSigma : List Weighed → CurveChecked Value
  | [proposition, proof, message] => do
    let proof ← bytes .argument proof.value
    let message ← bytes .argument message.value
    .bool <$> refusedBy .argument .sigma (Sigma.sigmaVerify proposition proof message)
  | args => .error (.arity (.exactly 3) args.length)

/-- `[key, alpha, proof]`: a map of `valid`, and of `beta` when it is. Widths alone are refused. -/
def runEcvrf : List Value → CurveChecked Value
  | [key, alpha, proof] => do
    let key ← fixed .publicKey 32 key
    let alpha ← bytes .alpha alpha
    let proof ← fixed .proof 80 proof
    pure <| match Ecvrf.verify key alpha proof with
      | .ok beta => Value.mapOf [("valid", .bool true), ("beta", .bytes beta.val)]
      | .error _ => Value.mapOf [("valid", .bool false)]
  | args => .error (.arity (.exactly 3) args.length)

/-- An operation applied to its evaluated arguments. -/
def CurveOp.run (op : CurveOp) (args : List Weighed) : CurveChecked Value :=
  let values := args.map (·.value)
  match op with
  | .secp256k1Verify => runSignature Secp256k1.verifyEcdsa values
  | .bip340Verify => runSignature Secp256k1.verifyBip340 values
  | .ecrecover => runEcrecover values
  | .schnorrVerify => runSchnorr values
  | .sigmaVerify => runSigma args
  | .ed25519Verify => runSignature (Edwards25519.verify .zip215) values
  | .ed25519VerifyStrict => runSignature (Edwards25519.verify .strict) values
  | .ecvrfVerify => runEcvrf values

end Jlvm.Crypto
