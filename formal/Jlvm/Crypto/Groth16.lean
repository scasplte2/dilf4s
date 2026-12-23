import Jlvm.Crypto.Bn254
import Jlvm.Crypto.Sha256

/-
Groth16 over BN254, and SP1's wrapper of it (docs/specs/zk.md section 2).
-/

namespace Jlvm.Crypto.Groth16

open Bn254 (Encoding G1 TwistPoint ZkError p b twistB)

/-! ### Refusals (`groth16-error`, shared/schemas/crypto-errors.cddl) -/

/-- `groth16-key-point`: where a key's point is. -/
inductive KeyPoint where
  | alpha
  | beta
  | gamma
  | delta
  | ic (index : Nat)
  deriving DecidableEq, Repr

/-- `groth16-subject`, with a position where the schema has one. -/
inductive Subject where
  | proof
  | programVKey
  | proofBytes
  | key (point : KeyPoint)
  | input (index : Nat)
  deriving DecidableEq, Repr

/-- `groth16-proof-point`. -/
inductive ProofPoint where
  | a
  | b
  | c
  deriving DecidableEq, Repr

/-- `groth16-coordinate`. -/
inductive Coordinate where
  | aX
  | aY
  deriving DecidableEq, Repr

/-- `groth16-framing`. -/
inductive Framing where
  | selector
  | exitCode
  | vkRoot
  deriving DecidableEq, Repr

/-- `groth16-malformed-reason`. -/
inductive MalformedReason where
  | width (subject : Subject) (expected actual : Nat)
  | emptyIc
  | keyIdentity (point : KeyPoint)
  | nonCanonical (coordinate : Coordinate)
  | inputCount (expected actual : Nat)
  | curve (reason : Bn254.MalformedReason)
  deriving DecidableEq, Repr

/-- `groth16-invalid-reason`. -/
inductive InvalidReason where
  | identity (point : ProofPoint)
  | inputNotInField (index : Nat)
  | curve (reason : Bn254.PointReason)
  deriving DecidableEq, Repr

inductive Groth16Error where
  | malformed (reason : MalformedReason)
  | invalidProof (reason : InvalidReason)
  | pairingCheckFailed
  | rejected (framing : Framing)
  deriving DecidableEq, Repr

def ofZk : ZkError → Groth16Error
  | .malformed reason => .malformed (.curve reason)
  | .invalidPoint reason => .invalidProof (.curve reason)

def checkWidth (subject : Subject) (expected : Nat) (bytes : List UInt8) : Except Groth16Error Unit :=
  if bytes.length = expected then .ok () else .error (.malformed (.width subject expected bytes.length))

/-- A decoded point that is not the identity. -/
def finite {α : Type} (identity : Groth16Error) (decoded : Except ZkError (Option α)) : Except Groth16Error α := do
  match ← decoded.mapError ofZk with
  | some a => pure a
  | none => throw identity

/-! ### Keys and proofs -/

/-- A verifying key. No point is the identity, and there is a first `IC` point. -/
structure Key where
  alpha : G1
  beta : TwistPoint
  gamma : TwistPoint
  delta : TwistPoint
  constant : G1
  /-- The `IC` points after the first, one for each public input. -/
  inputs : List G1

/-- A key from its points' encodings: every width in field order, then an empty `IC`, then each point whole. -/
def Key.build (alpha beta gamma delta : List UInt8) (ic : List (List UInt8)) : Except Groth16Error Key := do
  let g1 (at_ : KeyPoint) (bytes : List UInt8) := finite (.malformed (.keyIdentity at_)) (Bn254.decodeG1 bytes)
  let g2 (at_ : KeyPoint) (bytes : List UInt8) := finite (.malformed (.keyIdentity at_)) (Bn254.decodeG2 bytes)
  checkWidth (.key .alpha) 64 alpha
  checkWidth (.key .beta) 128 beta
  checkWidth (.key .gamma) 128 gamma
  checkWidth (.key .delta) 128 delta
  ic.zipIdx.forM fun (bytes, i) => checkWidth (.key (.ic i)) 64 bytes
  match ic with
  | [] => throw (.malformed .emptyIc)
  | constant :: inputs =>
    pure {
      alpha := ← g1 .alpha alpha
      beta := ← g2 .beta beta
      gamma := ← g2 .gamma gamma
      delta := ← g2 .delta delta
      constant := ← g1 (.ic 0) constant
      inputs := ← inputs.zipIdx.mapM fun (bytes, i) => g1 (.ic (i + 1)) bytes }

/-- A proof's points, none the identity. -/
structure Proof where
  a : G1
  b : TwistPoint
  c : G1

/-- The public inputs: as many as the key has points for, then each one's width, then each below the order. -/
def decodeInputs (key : Key) (inputs : List (List UInt8)) : Except Groth16Error (List Nat) := do
  if inputs.length ≠ key.inputs.length then throw (.malformed (.inputCount key.inputs.length inputs.length))
  inputs.zipIdx.forM fun (bytes, i) => checkWidth (.input i) 32 bytes
  inputs.zipIdx.mapM fun (bytes, i) =>
    if ofBe bytes < Bn254.order then pure (ofBe bytes) else throw (.invalidProof (.inputNotInField i))

/-- `e(-A, B) e(α, β) e(L, γ) e(C, δ) = 1`, with `L = IC₀ + Σ xᵢ ICᵢ₊₁`. -/
def equationHolds (key : Key) (proof : Proof) (inputs : List Nat) : Bool :=
  let l := (inputs.zip key.inputs).foldl (init := key.constant.point) fun sum (x, point) =>
    Weierstrass.add b sum (Weierstrass.mul b x point.point)
  Bn254.productIsOne
    [(Weierstrass.neg proof.a.point, proof.b), (key.alpha.point, key.beta), (l, key.gamma), (proof.c.point, key.delta)]

/-- Section 2's order: the proof's width, its identities, `A`'s coordinates, the inputs, then the points whole. -/
def verify (key : Key) (proof : List UInt8) (inputs : List (List UInt8)) : Except Groth16Error Unit := do
  checkWidth .proof 256 proof
  let (a, b, c) := (proof.take 64, (proof.drop 64).take 128, proof.drop 192)
  let parts : List (ProofPoint × List UInt8) := [(.a, a), (.b, b), (.c, c)]
  parts.forM fun (name, bytes) =>
    if bytes.all (· = 0) then throw (.invalidProof (.identity name)) else pure ()
  if ofBe (a.take 32) ≥ p then throw (.malformed (.nonCanonical .aX))
  if ofBe (a.drop 32) ≥ p then throw (.malformed (.nonCanonical .aY))
  let inputs ← decodeInputs key inputs
  let a ← finite (.invalidProof (.identity .a)) (Bn254.decodeG1 a)
  let b ← finite (.invalidProof (.identity .b)) (Bn254.decodeG2 b)
  let c ← finite (.invalidProof (.identity .c)) (Bn254.decodeG1 c)
  if equationHolds key { a, b, c } inputs then pure () else throw .pairingCheckFailed

/-! ### SP1's verifier (`SP1VerifierGroth16.sol`, circuit v6.1.0) -/

/-- The contract's verifying key, its negated points negated back. -/
def sp1Key : Key where
  alpha := ⟨Fin.ofNat p 0x21c7d728a5fd961fc179ec5eab938f564deba5b271e1c90c2c29a79648418fc1,
    Fin.ofNat p 0x2317bd9b644830ef5ffec1c2d46b5442aa8029d41eb58fb8fc939fb03365e00e, by decide⟩
  beta := ⟨⟨Fin.ofNat p 0x0d964538da2653f2e62499571e6c78afb8909d3ea8107f306bd6928253680a3a,
    Fin.ofNat p 0x1c3c9339849225980c7d3f824f80d19e2a9c2554b6ab2160fa9635528f693fc0⟩,
   ⟨Fin.ofNat p 0x2677b02e199903c8131b8e9fafaa7d5b0eeda406cf3d190e01cfdce881ab30ca,
    Fin.ofNat p 0x2c8e3c3c5153ef35c01baddac0d2e24dfee9dd922d819aae54fa90e175f9625e⟩, by decide⟩
  gamma := ⟨⟨Fin.ofNat p 0x1800deef121f1e76426a00665e5c4479674322d4f75edadd46debd5cd992f6ed,
    Fin.ofNat p 0x198e9393920d483a7260bfb731fb5d25f1aa493335a9e71297e485b7aef312c2⟩,
   ⟨Fin.ofNat p 0x12c85ea5db8c6deb4aab71808dcb408fe3d1e7690c43d37b4ce6cc0166fa7daa,
    Fin.ofNat p 0x090689d0585ff075ec9e99ad690c3395bc4b313370b38ef355acdadcd122975b⟩, by decide⟩
  delta := ⟨⟨Fin.ofNat p 0x1723616533dd6ae53502c9c506a81f23f543d68750b5133ebfbe1f4746b3b011,
    Fin.ofNat p 0x11b7e9276171bb0efd647fc63e38bbfba3076f20daca8cd52bcc7284d9b1c6eb⟩,
   ⟨Fin.ofNat p 0x05865c701a782e7a81549613e8f8832f6a6d86a809ca794fd7e99b54e626080c,
    Fin.ofNat p 0x0c4684810202d51d39e2b093a0a9187afacb75e203000170f23687b2cc786b26⟩, by decide⟩
  constant := ⟨Fin.ofNat p 0x2cd6bf7f164af0b6b0bbbe0fdcb06ee0c1ba07f8e6eb2f9f3943a90cb1d40290,
    Fin.ofNat p 0x0a76f7e6e8a78d71649eb7e3132018885e2f57ccca64394738e746c63c9fa83b, by decide⟩
  inputs := [
    ⟨Fin.ofNat p 0x0f5460f3b7221705435e745da21e276536379c0113c13c4255e7ae101f1e90bf,
    Fin.ofNat p 0x022b4d6c4b7dbdeed528d5abe6eddd6f2bd4ae4b9b0450dc18901fc727da799c, by decide⟩,
    ⟨Fin.ofNat p 0x0b0ae6e491bc04c544da9e8cd4857d201b4cfa0222dbe96aac97f044fdf1c922,
    Fin.ofNat p 0x123e064d2ffdb7f8094b727cde1c0beea6d4d551e5743a336804f8effb7f07ac, by decide⟩,
    ⟨Fin.ofNat p 0x097c875a6ebd0999b06e7267ff3d8a6bf859bb9635abae07cb6b3534ba409a83,
    Fin.ofNat p 0x2d84b73fb0f397e356b524f2d0e9ddc9d0f6ac75e566041147ee8554879183ec, by decide⟩,
    ⟨Fin.ofNat p 0x1807204ddcd27506ba72e17b55227b0bf310136ecb40c74acd52f3ccfbcba9f7,
    Fin.ofNat p 0x011078b5c7767fe73bb54241dcd143ee805ea4383d48d46bced129482c8c2021, by decide⟩,
    ⟨Fin.ofNat p 0x008c7b7c98d78c07a2c4be5f6be7082ba41021611f9a2dfc016f8bbb37d36bee,
    Fin.ofNat p 0x09ce6d246baeac24b5a404ca175c2cc4a974e217176fe2ec2a6c22eb60fd65c1, by decide⟩]

def sp1Selector : List UInt8 := [0x43, 0x88, 0xa2, 0x1c]

def sp1VkRoot : Nat := 0x002f850ee998974d6cc00e50cd0814b098c05bfade466d28573240d057f25352

/-- `selector ‖ exitCode ‖ vkRoot ‖ nonce ‖ proof`, against a program's key and public values. -/
def verifySp1 (programVKey publicValues proofBytes : List UInt8) : Except Groth16Error Unit := do
  checkWidth .programVKey 32 programVKey
  checkWidth .proofBytes 356 proofBytes
  let word (i : Nat) := Bn254.wordAt (proofBytes.drop 4) i
  let (exitCode, vkRoot, nonce) := (word 0, word 1, word 2)
  if proofBytes.take 4 ≠ sp1Selector then throw (.rejected .selector)
  if ofBe exitCode ≠ 0 then throw (.rejected .exitCode)
  if ofBe vkRoot ≠ sp1VkRoot then throw (.rejected .vkRoot)
  let digest := toBe 32 (ofBe (Sha256.hash publicValues).val % 2 ^ 253)
  verify sp1Key (proofBytes.drop 100) [programVKey, digest, exitCode, vkRoot, nonce]

end Jlvm.Crypto.Groth16
