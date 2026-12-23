import Jlvm.Crypto.Ops
import Jlvm.Crypto.Bls
import Jlvm.Crypto.Ecvrf
import Jlvm.Crypto.Groth16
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
  | bn254Add
  | bn254Mul
  | bn254Pairing
  | groth16Verify
  | blsVerify
  | blsAggregateVerify
  deriving DecidableEq, Repr

def CurveOp.every : List CurveOp :=
  [.secp256k1Verify, .bip340Verify, .ecrecover, .schnorrVerify, .sigmaVerify, .ed25519Verify, .ed25519VerifyStrict,
   .ecvrfVerify, .bn254Add, .bn254Mul, .bn254Pairing, .groth16Verify, .blsVerify,
   .blsAggregateVerify]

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
  | .bn254Add => .bn254Add
  | .bn254Mul => .bn254Mul
  | .bn254Pairing => .bn254Pairing
  | .groth16Verify => .groth16Verify
  | .blsVerify => .blsVerify
  | .blsAggregateVerify => .blsAggregateVerify

def CurveOp.ofOp (o : Op) : Option CurveOp := CurveOp.every.find? (·.op = o)

theorem CurveOp.ofOp_op (o : CurveOp) : CurveOp.ofOp o.op = some o := by cases o <;> decide

/-! ### Refusals (shared/schemas/jlvm-errors.cddl) -/

/-- `jlvm-role`, the roles of these operations' arguments. -/
inductive CurveRole where
  | argument
  | keys
  | publicKey
  | alpha
  | proof
  | a
  | b
  | point
  | scalar
  | sum
  | pairing
  | pair (index : Nat)
  | pairG1 (index : Nat)
  | pairG2 (index : Nat)
  | vkey
  | publicValues
  deriving DecidableEq, Repr

/-- `jlvm-crypto-cause`: the family that refused, and its error. -/
inductive CurveCause where
  | signing (error : SigningError)
  | sigma (error : Sigma.SigmaError)
  | vrf (error : Ecvrf.VrfError)
  | zk (error : Bn254.ZkError)
  | groth16 (error : Groth16.Groth16Error)
  deriving DecidableEq, Repr

/-- `jlvm-crypto-reason`, a family's refusal with the cause the error holds beside it. -/
inductive CurveReason where
  | refused (role : CurveRole) (cause : CurveCause)
  | noRecoveredKey
  | byteWidth (role : CurveRole) (expected actual : Nat)
  | pairCount (max actual : Nat)
  | pairWidth (index actual : Nat)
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
    match Ecvrf.verify key alpha proof with
    | .ok beta => pure (Value.mapOf [("valid", .bool true), ("beta", .bytes beta.val)])
    | .error e => match e with
      | .malformed _ _ _ => throw (.crypto (.refused .argument (.vrf e)))
      | .invalidPublicKey | .smallOrderPublicKey | .invalidGamma | .nonCanonicalScalar | .hashToCurveFailed
      | .challengeMismatch => pure (Value.mapOf [("valid", .bool false)])
  | args => .error (.arity (.exactly 3) args.length)

def runAdd : List Value → CurveChecked Value
  | [a, b] => do
    let a ← fixed .a 64 a
    let b ← fixed .b 64 b
    .bytes <$> refusedBy .sum .zk (Bn254.add a b)
  | args => .error (.arity (.exactly 2) args.length)

def runMul : List Value → CurveChecked Value
  | [point, scalar] => do
    let point ← fixed .point 64 point
    let scalar ← fixed .scalar 32 scalar
    .bytes <$> refusedBy .point .zk (Bn254.mul point scalar)
  | args => .error (.arity (.exactly 2) args.length)

def maxPairs : Nat := 64

/-- One argument that is an array of arrays is the list of pairs; else each argument is a pair. -/
def pairsOf : List Value → List Value
  | [.arr es] => if es.all (ValueKind.of · = .array) then es else [.arr es]
  | args => args

/-- The number of pairs, then each pair's shape in turn, then the points. -/
def runPairing (args : List Value) : CurveChecked Value := do
  let pairs := pairsOf args
  if pairs.length > maxPairs then throw (.crypto (.pairCount maxPairs pairs.length))
  let points ← pairs.zipIdx.mapM fun (pair, i) => match pair with
    | .arr [g1, g2] => do pure (← fixed (.pairG1 i) 64 g1, ← fixed (.pairG2 i) 128 g2)
    | .arr es => throw (.crypto (.pairWidth i es.length))
    | v => mismatch .array (.pair i) v
  .bool <$> refusedBy .pairing .zk (Bn254.pairing points)

/-- `[vkey, publicValues, proof]`: a malformed proof is refused, and an invalid or rejected one is `false`. -/
def runGroth16 : List Value → CurveChecked Value
  | [vkey, publicValues, proof] => do
    let vkey ← fixed .vkey 32 vkey
    let publicValues ← bytes .publicValues publicValues
    let proof ← bytes .proof proof
    match Groth16.verifySp1 vkey publicValues proof with
    | .ok () => pure (.bool true)
    | .error e => match e with
      | .malformed _ => throw (.crypto (.refused .argument (.groth16 e)))
      | .invalidProof _ | .pairingCheckFailed | .rejected _ => pure (.bool false)
  | args => .error (.arity (.exactly 3) args.length)

/-- `[[key, ...], message, signature]`: every argument's kind in order, each key's in its place. -/
def runBlsAggregate : List Value → CurveChecked Value
  | [keys, message, sig] => do
    let keys ← match keys with
      | .arr es => es.mapM (bytes .argument)
      | v => mismatch .array .keys v
    let message ← bytes .argument message
    let sig ← bytes .argument sig
    .bool <$> refusedBy .argument .signing (Bls.verifyAggregate keys message sig)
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
  | .bn254Add => runAdd values
  | .bn254Mul => runMul values
  | .bn254Pairing => runPairing values
  | .groth16Verify => runGroth16 values
  | .blsVerify => runSignature Bls.verify values
  | .blsAggregateVerify => runBlsAggregate values

end Jlvm.Crypto
