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
  | .bls => .text "BLS12-381-PoP"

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
  | .notInGroup => kind "NotInGroup"
  | .recovery e => kind "Recovery" [("error", e.wire)]

def SigningKeyReason.wire : SigningKeyReason → Value
  | .notCompressed s => kind "NotCompressed" [("scheme", s.wire)]
  | .notAPoint s => kind "NotAPoint" [("scheme", s.wire)]
  | .notInGroup s => kind "NotInGroup" [("scheme", s.wire)]
  | .identity s => kind "Identity" [("scheme", s.wire)]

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

def Bn254.Encoding.wire : Bn254.Encoding → Value
  | .g1Point => .text "g1Point"
  | .g2Point => .text "g2Point"
  | .scalar => .text "scalar"

def Bn254.Coordinate.wire : Bn254.Coordinate → Value
  | .g1X => .text "g1X"
  | .g1Y => .text "g1Y"
  | .g2XImag => .text "g2XImag"
  | .g2XReal => .text "g2XReal"
  | .g2YImag => .text "g2YImag"
  | .g2YReal => .text "g2YReal"

def Bn254.MalformedReason.wire : Bn254.MalformedReason → Value
  | .width encoding expected actual =>
    kind "Width" [("encoding", encoding.wire), ("expected", nat expected), ("actual", nat actual)]
  | .nonCanonical coordinate => kind "NonCanonical" [("coordinate", coordinate.wire)]

def Bn254.PointReason.wire : Bn254.PointReason → Value
  | .notOnCurve group =>
    let group := match group with
      | .g1 => "g1"
      | .g2 => "g2"
    kind "NotOnCurve" [("group", .text group)]
  | .notInSubgroup => kind "NotInSubgroup"

def Bn254.ZkError.wire : Bn254.ZkError → Value
  | .malformed reason => kind "Malformed" [("reason", reason.wire)]
  | .invalidPoint reason => kind "InvalidPoint" [("reason", reason.wire)]

/-- The point's name, and its position for an `IC` point alone. -/
def Groth16.KeyPoint.wire : Groth16.KeyPoint → Value × List (String × Value)
  | .alpha => (.text "alpha", [])
  | .beta => (.text "beta", [])
  | .gamma => (.text "gamma", [])
  | .delta => (.text "delta", [])
  | .ic i => (.text "ic", [("index", nat i)])

def Groth16.Subject.wire : Groth16.Subject → Value × List (String × Value)
  | .proof => (.text "proof", [])
  | .programVKey => (.text "programVKey", [])
  | .proofBytes => (.text "proofBytes", [])
  | .key point => point.wire
  | .input i => (.text "input", [("index", nat i)])

def Groth16.MalformedReason.wire : Groth16.MalformedReason → Value
  | .width subject expected actual =>
    let (name, position) := subject.wire
    kind "Width" (("subject", name) :: ("expected", nat expected) :: ("actual", nat actual) :: position)
  | .emptyIc => kind "EmptyIc"
  | .keyIdentity point =>
    let (name, position) := point.wire
    kind "KeyIdentity" (("point", name) :: position)
  | .nonCanonical coordinate =>
    let coordinate := match coordinate with
      | .aX => "aX"
      | .aY => "aY"
    kind "NonCanonical" [("coordinate", .text coordinate)]
  | .inputCount expected actual => kind "InputCount" [("expected", nat expected), ("actual", nat actual)]
  | .curve reason => kind "Curve" [("reason", reason.wire)]

def Groth16.InvalidReason.wire : Groth16.InvalidReason → Value
  | .identity point =>
    let point := match point with
      | .a => "a"
      | .b => "b"
      | .c => "c"
    kind "Identity" [("point", .text point)]
  | .inputNotInField index => kind "InputNotInField" [("index", nat index)]
  | .curve reason => kind "Curve" [("reason", reason.wire)]

def Groth16.Framing.wire : Groth16.Framing → Value
  | .selector => .text "selector"
  | .exitCode => .text "exitCode"
  | .vkRoot => .text "vkRoot"

def Groth16.Groth16Error.wire : Groth16.Groth16Error → Value
  | .malformed reason => kind "Malformed" [("reason", reason.wire)]
  | .invalidProof reason => kind "InvalidProof" [("reason", reason.wire)]
  | .pairingCheckFailed => kind "PairingCheckFailed"
  | .rejected framing => kind "Rejected" [("framing", framing.wire)]

def CurveRole.wire : CurveRole → Value
  | .argument => kind "Argument"
  | .keys => kind "Keys"
  | .publicKey => kind "PublicKey"
  | .alpha => kind "Alpha"
  | .proof => kind "Proof"
  | .a => kind "A"
  | .b => kind "B"
  | .point => kind "Point"
  | .scalar => kind "Scalar"
  | .sum => kind "Sum"
  | .pairing => kind "Pairing"
  | .pair i => kind "Pair" [("index", nat i)]
  | .pairG1 i => kind "PairG1" [("index", nat i)]
  | .pairG2 i => kind "PairG2" [("index", nat i)]
  | .vkey => kind "Vkey"
  | .publicValues => kind "PublicValues"

def CurveCause.wire : CurveCause → Value
  | .signing e => kind "Signing" [("error", e.wire)]
  | .sigma e => kind "Sigma" [("error", e.wire)]
  | .vrf e => kind "Vrf" [("error", e.wire)]
  | .zk e => kind "Zk" [("error", e.wire)]
  | .groth16 e => kind "Groth16" [("error", e.wire)]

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
    | .pairCount max actual =>
      error "Crypto" [("reason", kind "PairCount" [("max", nat max), ("actual", nat actual)])]
    | .pairWidth index actual =>
      error "Crypto" [("reason", kind "PairWidth" [("index", nat index), ("actual", nat actual)])]
    | .noRecoveredKey => error "Crypto" [("reason", kind "NoRecoveredKey")]

end Jlvm.Crypto
