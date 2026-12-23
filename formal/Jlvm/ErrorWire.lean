import Jlvm.Crypto.FamilyWire
import Jlvm.Eval

/-
The JLVM's errors, and the canonical model's refusals, as their schemas write them (shared/schemas/jlvm-errors.cddl,
codec-errors.cddl). For the boundary alone: nothing reads them back.
-/

namespace Jlvm

open Crypto.Wire

def JsonSyntax.wire : JsonSyntax → Value
  | .expectedValue => .text "expectedValue"
  | .expectedMemberName => .text "expectedMemberName"
  | .expectedColon => .text "expectedColon"
  | .expectedCommaOrBracket => .text "expectedCommaOrBracket"
  | .expectedCommaOrBrace => .text "expectedCommaOrBrace"
  | .trailingContent => .text "trailingContent"
  | .unterminatedString => .text "unterminatedString"
  | .controlCharacter => .text "controlCharacter"
  | .invalidEscape => .text "invalidEscape"

def NumberBound.wire : NumberBound → Value
  | .digits n limit => kind "Digits" [("digits", nat n), ("limit", nat limit)]
  | .scale n limit => kind "Scale" [("scale", .int n), ("limit", nat limit)]
  | .exponents n limit => kind "Exponents" [("exponents", nat n), ("limit", nat limit)]

def NonCanonicalReason.wire : NonCanonicalReason → Value
  | .nonShortestArgument => .text "nonShortestArgument"
  | .keyOrder => .text "keyOrder"
  | .nullMapValue => .text "nullMapValue"
  | .bignumLeadingZero => .text "bignumLeadingZero"
  | .bignumInRange => .text "bignumInRange"
  | .bignumNotBytes => .text "bignumNotBytes"
  | .rationalNotPair => .text "rationalNotPair"
  | .rationalNotInteger => .text "rationalNotInteger"
  | .rationalDenominator => .text "rationalDenominator"
  | .rationalNotReduced => .text "rationalNotReduced"

def UnsupportedItem.wire : UnsupportedItem → Value
  | .floatOrSimple info => kind "FloatOrSimple" [("info", nat info)]
  | .simpleValue v => kind "SimpleValue" [("value", nat v)]
  | .indefiniteLength => kind "IndefiniteLength"
  | .reservedInfo info => kind "ReservedInfo" [("info", nat info)]
  | .tag t => kind "Tag" [("tag", nat t)]
  | .nonTextKey => kind "NonTextKey"

def NotJson.wire : NotJson → Value
  | .nonTerminating => .text "non-terminating rational"
  | .overLong => .text "over-long number"

def CanonicalError.wire : CanonicalError → Value
  | .unpairedSurrogate => kind "UnpairedSurrogate"
  | .duplicateKey key => kind "DuplicateKey" [("key", key.wire)]
  | .rationalTooWide limit => kind "RationalTooWide" [("limit", nat limit)]
  | .integerTooWide limit => kind "IntegerTooWide" [("limit", nat limit)]
  | .jsonSyntax offset reason => kind "JsonSyntax" [("offset", nat offset), ("reason", reason.wire)]
  | .invalidNumber length offset bound =>
    kind "InvalidNumber" ([("length", nat length), ("offset", nat offset)] ++ (bound.map (("bound", ·.wire))).toList)
  | .notJsonRepresentable what => kind "NotJsonRepresentable" [("what", what.wire)]
  | .unexpectedEnd offset => kind "UnexpectedEnd" [("offset", nat offset)]
  | .trailingBytes offset => kind "TrailingBytes" [("offset", nat offset)]
  | .depthExceeded limit => kind "DepthExceeded" [("limit", nat limit)]
  | .nonCanonical offset reason => kind "NonCanonical" [("offset", nat offset), ("reason", reason.wire)]
  | .unsupported offset item => kind "Unsupported" [("offset", nat offset), ("item", item.wire)]
  | .invalidUtf8 offset => kind "InvalidUtf8" [("offset", nat offset)]

private def opWire (o : Op) : String × Value := ("op", .text o.wire)

private def removedWire (o : RemovedOp) : String × Value := ("op", .text o.wire)

def CallName.wire : CallName → Value
  | .operation o name => kind "Operation" [opWire o, ("name", name.wire)]
  | .variable => kind "Variable"
  | .removed o => kind "Removed" [removedWire o]

def PathRefusal.wire : PathRefusal → Value
  | .emptyPathSegment path => kind "EmptyPathSegment" [("path", path.wire)]
  | .emptyBindingName path => kind "EmptyBindingName" [("path", path.wire)]
  | .computedBinding path => kind "ComputedBinding" [("path", path.wire)]

def MalformedReason.wire : MalformedReason → Value
  | .canonical cause => kind "Canonical" [("cause", cause.wire)]
  | .data cause => kind "Data" [("cause", cause.wire)]
  | .render cause =>
    kind "Render" [("cause", kind "Canonical" [("cause", (CanonicalError.notJsonRepresentable cause).wire)])]
  | .decode refusal => refusal.wire
  | .hexTextSurface => kind "HexTextSurface"
  | .objectShape => kind "ObjectShape"
  | .varPathShape => kind "VarPathShape"
  | .varArguments => kind "VarArguments"
  | .unquotedDefault => kind "UnquotedDefault"
  | .varPath refusal => kind "VarPath" [("refusal", refusal.wire)]
  | .unspellablePath path => kind "UnspellablePath" [("path", path.wire)]
  | .nullDefault => kind "NullDefault"
  | .spreadUnsupported o => kind "SpreadUnsupported" [opWire o]
  | .spreadArgumentList o => kind "SpreadArgumentList" [opWire o]
  | .spreadKind o actual => kind "SpreadKind" [opWire o, ("actual", actual.wire)]
  | .bindingShadow path name => kind "BindingShadow" [("path", path.wire), ("name", name.wire)]
  | .formArguments o expected actual =>
    kind "FormArguments" [opWire o, ("expected", expected.wire), ("actual", nat actual)]
  | .bindingName name => kind "BindingName" [("name", name.wire)]
  | .bindingShape => kind "BindingShape"
  | .bindingsShape => kind "BindingsShape"
  | .duplicateBinding => kind "DuplicateBinding"
  | .unboundBinding name => kind "UnboundBinding" [("name", name.wire)]
  | .arrayCall call => kind "ArrayCall" [("call", call.wire)]
  | .removedOperation o => kind "RemovedOperation" [removedWire o]
  | .unknownOperation name => kind "UnknownOperation" [("name", name.wire)]

def Role.wire : Role → Value
  | .argument => kind "Argument"
  | .key => kind "Key"
  | .path => kind "Path"
  | .segment => kind "Segment"
  | .spread => kind "Spread"

def TypeReason.wire : TypeReason → Value
  | .expected kinds actual role =>
    kind "Expected" [("expected", .arr (kinds.map ValueKind.wire)), ("actual", actual.wire), ("role", role.wire)]
  | .ordering left right => kind "Ordering" [("left", left.wire), ("right", right.wire)]
  | .length actual => kind "Length" [("actual", actual.wire)]
  | .textRendering actual => kind "TextRendering" [("actual", actual.wire)]
  | .membership needle haystack => kind "Membership" [("needle", needle.wire), ("haystack", haystack.wire)]

def ArithmeticReason.wire : ArithmeticReason → Value
  | .divisionByZero => kind "DivisionByZero"
  | .exponentRange limit => kind "ExponentRange" [("limit", nat limit)]
  | .nonTerminatingDecimal n d _ =>
    kind "NonTerminatingDecimal"
      [("negative", .bool n.negative), ("numeratorBits", nat n.bits), ("denominatorBits", nat d)]

def DomainReason.wire : DomainReason → Value
  | .emptySeparator => kind "EmptySeparator"
  | .invalidHex => kind "InvalidHex"
  | .negativeInteger => kind "NegativeInteger"
  | .pathSegmentWidth => kind "PathSegmentWidth"
  | .integerWidth max => kind "IntegerWidth" [("max", nat max)]
  | .integerDoesNotFit width => kind "IntegerDoesNotFit" [("width", nat width)]
  | .computedPath refusal => kind "ComputedPath" [("refusal", refusal.wire)]

def Construct.wire : Construct → Value
  | .operation o => kind "Operation" [opWire o]
  | .arrayLiteral => kind "ArrayLiteral"
  | .objectLiteral => kind "ObjectLiteral"

def LimitReason.wire : LimitReason → Value
  | .numberBits o max => kind "NumberBits" [opWire o, ("max", nat max)]
  | .valueWeight built max => kind "ValueWeight" [("construct", built.wire), ("max", nat max)]
  | .canonical built cause => kind "Canonical" [("construct", built.wire), ("cause", cause.wire)]
  | .valueEncoding o max => kind "ValueEncoding" [opWire o, ("max", nat max)]
  | .dedupElements o max => kind "DedupElements" [opWire o, ("max", nat max)]
  | .gasRange bits max => kind "GasRange" [("bits", nat bits), ("max", nat max)]
  | .surfaceDepth actual max => kind "SurfaceDepth" [("actual", nat actual), ("max", nat max)]
  | .programSize max => kind "ProgramSize" [("max", nat max)]
  | .programDepth max => kind "ProgramDepth" [("max", nat max)]
  | .canonicalDepth max => kind "CanonicalDepth" [("max", nat max)]
  | .canonicalWeight max => kind "CanonicalWeight" [("max", nat max)]

/-- `jlvm-error`. -/
def Err.wire : Err → Value
  | .malformed reason => kind "Malformed" [("reason", reason.wire)]
  | .type site reason => at_ "Type" site [("reason", reason.wire)]
  | .arity site expected actual => at_ "Arity" site [("expected", expected.wire), ("actual", nat actual)]
  | .arithmetic site reason => at_ "Arithmetic" site [("reason", reason.wire)]
  | .domain site reason => at_ "Domain" site [("reason", reason.wire)]
  | .limit reason => kind "Limit" [("reason", reason.wire)]
  | .crypto refusal => refusal.wire
where at_ (name : String) (site : Site) (fields : List (String × Value)) : Value :=
  kind name (("op", .text site.wire) :: fields)

/-- `jlvm-error`. An `OutOfGas` holds what was available, and not what was required. -/
def Fault.wire : Fault → Value
  | .err e => e.wire
  | .outOfGas _ available => kind "OutOfGas" [("available", nat available)]

end Jlvm
