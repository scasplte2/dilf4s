import Jlvm.Crypto.CurveOps
import Jlvm.Crypto.Wire

/-
The curve operations' refusals as their schemas write them (shared/schemas/crypto-errors.cddl, jlvm-errors.cddl). For
the boundary alone: nothing reads them back.
-/

namespace Jlvm.Crypto

open Wire

def Scheme.wire : Scheme → Value
  | .secp256k1 => .text "secp256k1-ECDSA"
  | .bip340 => .text "BIP-340"
  | .taggedSchnorr => .text "secp256k1-tagged-Schnorr"

def RecoveryError.wire : RecoveryError → Value
  | .digestLength n => kind "DigestLength" [("actual", nat n)]
  | .signatureLength n => kind "SignatureLength" [("actual", nat n)]
  | .invalidRecoveryId v => kind "InvalidRecoveryId" [("actual", nat v.toNat)]

def SigningSubject.wire : SigningSubject → Value
  | .verifyingKey s => kind "VerifyingKey" [("scheme", s.wire)]
  | .signature s => kind "Signature" [("scheme", s.wire)]
  | .bip340Message => kind "Bip340Message"
  | .ecrecoverDigest => kind "EcrecoverDigest"
  | .ecrecoverSignature => kind "EcrecoverSignature"

def SigningEncodingReason.wire : SigningEncodingReason → Value
  | .width expected actual => kind "Width" [("expected", nat expected), ("actual", nat actual)]
  | .scalarRange => kind "ScalarRange"
  | .highS => kind "HighS"
  | .recovery e => kind "Recovery" [("error", e.wire)]

def SigningKeyReason.wire : SigningKeyReason → Value
  | .notCompressed s => kind "NotCompressed" [("scheme", s.wire)]
  | .notAPoint s => kind "NotAPoint" [("scheme", s.wire)]

def SigningError.wire : SigningError → Value
  | .invalidEncoding subject reason =>
    kind "InvalidEncoding" [("subject", subject.wire), ("reason", reason.wire)]
  | .invalidKey reason => kind "InvalidKey" [("reason", reason.wire)]

def CurveRole.wire : CurveRole → Value
  | .argument => kind "Argument"

def CurveCause.wire : CurveCause → Value
  | .signing e => kind "Signing" [("error", e.wire)]

/-- `jlvm-error`, whose `op` is the operation's wire name. -/
def CurveRefusal.wire (op : CurveOp) (r : CurveRefusal) : Value :=
  let error (name : String) (fields : List (String × Value)) := kind name (("op", .text op.op.wire) :: fields)
  match r with
  | .type expected actual role =>
    let fields := [("expected", .arr (expected.map ValueKind.wire)), ("actual", actual.wire), ("role", role.wire)]
    error "Type" [("reason", kind "Expected" fields)]
  | .arity expected actual => error "Arity" [("expected", expected.wire), ("actual", nat actual)]
  | .crypto reason => match reason with
    | .refused role cause => error "Crypto" [("reason", kind "Refused" [("role", role.wire)]), ("cause", cause.wire)]
    | .noRecoveredKey => error "Crypto" [("reason", kind "NoRecoveredKey")]

end Jlvm.Crypto
