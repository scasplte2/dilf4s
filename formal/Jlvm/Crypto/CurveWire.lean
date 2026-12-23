import Jlvm.Crypto.CurveOps
import Jlvm.Crypto.Wire

/-
The curve operations' refusals as their schemas write them (shared/schemas/crypto-errors.cddl, jlvm-errors.cddl). For
the boundary alone: nothing reads them back.
-/

namespace Jlvm.Crypto

open Wire

def Scheme.wire : Scheme → Value
  | .ed25519 => .text "Ed25519"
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

def Sigma.PointRole.wire : Sigma.PointRole → Value
  | .pk => .text "pk"
  | .g => .text "g"
  | .h => .text "h"
  | .u => .text "u"
  | .v => .text "v"

def Sigma.PropositionType.wire : Sigma.PropositionType → Value
  | .dlog => .text "dlog"
  | .dhtuple => .text "dhtuple"
  | .and => .text "and"
  | .or => .text "or"
  | .threshold => .text "threshold"

def Sigma.GroupReason.wire : Sigma.GroupReason → Value
  | .width expected actual => kind "Width" [("expected", nat expected), ("actual", nat actual)]
  | .invalidPrefix b => kind "InvalidPrefix" [("actual", nat b.toNat)]
  | .coordinateRange => kind "CoordinateRange"
  | .notOnCurve => kind "NotOnCurve"

def Sigma.PropositionReason.wire : Sigma.PropositionReason → Value
  | .identity role => kind "Identity" [("role", role.wire)]
  | .depth max => kind "Depth" [("max", nat max)]
  | .leaves max => kind "Leaves" [("max", nat max)]
  | .threshold k count => kind "Threshold" [("k", .int k), ("children", nat count)]
  | .emptyChildren => kind "EmptyChildren"
  | .children max => kind "Children" [("max", nat max)]
  | .weight max => kind "Weight" [("max", nat max)]
  | .pointBytes role actual =>
    kind "PointBytes" (("role", role.wire) :: (actual.map fun k => ("actual", k.wire)).toList)
  | .childrenArray => kind "ChildrenArray"
  | .thresholdInteger => kind "ThresholdInteger"
  | .unknownType => kind "UnknownType"
  | .expectedObject => kind "ExpectedObject"
  | .fields t count => kind "Fields" [("proposition", t.wire), ("count", nat count)]

def Sigma.SigmaError.wire : Sigma.SigmaError → Value
  | .invalidProposition reason => kind "InvalidProposition" [("reason", reason.wire)]
  | .invalidPoint role reason => kind "InvalidPoint" [("role", role.wire), ("reason", reason.wire)]
  | .proofLength expected actual => kind "ProofLength" [("expected", nat expected), ("actual", nat actual)]
  | .responseOutOfRange => kind "ResponseOutOfRange"

def Ecvrf.VrfError.wire : Ecvrf.VrfError → Value
  | .malformed subject expected actual =>
    let subject := match subject with
      | .publicKey => "publicKey"
      | .proof => "proof"
    kind "Malformed" [("subject", .text subject), ("expected", nat expected), ("actual", nat actual)]
  | .invalidPublicKey => kind "InvalidPublicKey"
  | .smallOrderPublicKey => kind "SmallOrderPublicKey"
  | .invalidGamma => kind "InvalidGamma"
  | .nonCanonicalScalar => kind "NonCanonicalScalar"
  | .hashToCurveFailed => kind "HashToCurveFailed" [("reason", .text "countersExhausted")]
  | .challengeMismatch => kind "ChallengeMismatch"

def CurveRole.wire : CurveRole → Value
  | .argument => kind "Argument"
  | .publicKey => kind "PublicKey"
  | .alpha => kind "Alpha"
  | .proof => kind "Proof"

def CurveCause.wire : CurveCause → Value
  | .signing e => kind "Signing" [("error", e.wire)]
  | .sigma e => kind "Sigma" [("error", e.wire)]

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
    | .byteWidth role expected actual =>
      error "Crypto"
        [("reason", kind "ByteWidth" [("role", role.wire), ("expected", nat expected), ("actual", nat actual)])]
    | .noRecoveredKey => error "Crypto" [("reason", kind "NoRecoveredKey")]

end Jlvm.Crypto
