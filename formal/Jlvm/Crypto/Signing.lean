import Jlvm.Crypto.Bytes

/-
The signature schemes' typed refusals (docs/specs/signing.md section 1): `crypto-error` of
shared/schemas/crypto-errors.cddl, with the cases verification over raw encodings can reach.
-/

namespace Jlvm.Crypto

/-- `signing-scheme`, the schemes verified here. -/
inductive Scheme where
  | ed25519
  | secp256k1
  | bip340
  | taggedSchnorr
  | bls
  deriving DecidableEq, Repr

/-- `ecrecover-error`. -/
inductive RecoveryError where
  | digestLength (actual : Nat)
  | signatureLength (actual : Nat)
  | invalidRecoveryId (actual : UInt8)
  deriving DecidableEq, Repr

/-- `crypto-subject`. -/
inductive SigningSubject where
  | verifyingKey (scheme : Scheme)
  | signature (scheme : Scheme)
  | bip340Message
  | ecrecoverDigest
  | ecrecoverSignature
  deriving DecidableEq, Repr

/-- `crypto-encoding-reason`. -/
inductive SigningEncodingReason where
  | width (expected actual : Nat)
  | scalarRange
  | highS
  | notInGroup
  | recovery (error : RecoveryError)
  deriving DecidableEq, Repr

/-- `crypto-key-reason`. -/
inductive SigningKeyReason where
  | notCompressed (scheme : Scheme)
  | notAPoint (scheme : Scheme)
  | notInGroup (scheme : Scheme)
  | identity (scheme : Scheme)
  deriving DecidableEq, Repr

/-- `crypto-error`. -/
inductive SigningError where
  | invalidEncoding (subject : SigningSubject) (reason : SigningEncodingReason)
  | invalidKey (reason : SigningKeyReason)
  deriving DecidableEq, Repr

/-- Bytes of one width, or their subject's `Width`. -/
def checkWidth (subject : SigningSubject) (expected : Nat) (b : List UInt8) : Except SigningError Unit :=
  if b.length = expected then .ok () else .error (.invalidEncoding subject (.width expected b.length))

end Jlvm.Crypto
