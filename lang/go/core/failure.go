package core

import (
	"slices"
	"strconv"
	"strings"
)

// DecodeFailure is why a canonical value is not a model's shape, and where: the path runs from the root (map keys and
// [i]). A key may be the caller's, so each segment is a Preview; the reason is typed (codec-errors.cddl's
// decode-reason), and quotes caller input only through a Preview (docs/specs/conformance.md section 8). The zero
// DecodeFailure is a failure at the root with no reason.
type DecodeFailure struct {
	path   []Preview
	reason DecodeReason
}

// Failure is a decode failure at the value itself.
func Failure(reason DecodeReason) DecodeFailure { return DecodeFailure{reason: reason} }

// Path is a copy of the path, from the root.
func (f DecodeFailure) Path() []Preview { return slices.Clone(f.path) }

// Reason is what is wrong there.
func (f DecodeFailure) Reason() DecodeReason { return f.reason }

// At is f one level further down: segment, previewed, is prepended to the path.
func (f DecodeFailure) At(segment string) DecodeFailure { return f.under(PreviewOf(segment)) }

// under is f one level further down, under the segment p.
func (f DecodeFailure) under(p Preview) DecodeFailure {
	path := make([]Preview, 0, len(f.path)+1)
	path = append(path, p)
	return DecodeFailure{path: append(path, f.path...), reason: f.reason}
}

// Error is the path from the root (<root> when empty), each segment in its short form, then the reason's message.
func (f DecodeFailure) Error() string {
	var b strings.Builder
	if len(f.path) == 0 {
		b.WriteString("<root>")
	}
	for i, p := range f.path {
		if i > 0 {
			b.WriteByte('.')
		}
		b.WriteString(p.Short())
	}
	b.WriteString(": ")
	b.WriteString(describe(f.reason))
	return b.String()
}

// describe is a decode reason's message: presentation only, rendered from the typed reason, never read back.
func describe(r DecodeReason) string {
	switch r := r.(type) {
	case DecodeReasonExpectedType:
		names := make([]string, 0, len(r.Expected))
		for _, k := range r.Expected {
			names = append(names, string(k))
		}
		return "expected " + strings.Join(names, " or ") + ", got " + string(r.Actual)
	case DecodeReasonIntegerRange:
		return "integer of " + strconv.FormatUint(r.Bits, 10) + " bits outside " + showBound(r.Lower) + ".." + showBound(r.Upper)
	case DecodeReasonByteLength:
		return "byte string of " + strconv.FormatUint(r.Actual, 10) + " bytes, expected " + showSize(r.Lower, r.Upper)
	case DecodeReasonTextLength:
		return "text of " + strconv.FormatUint(r.Actual, 10) + " UTF-8 bytes, expected " + showSize(r.Lower, r.Upper)
	case DecodeReasonArrayLength:
		return "array of " + strconv.FormatUint(r.Actual, 10) + " elements, expected " + showSize(r.Lower, r.Upper)
	case DecodeReasonMissingKey:
		return "missing required key " + quoted(r.Key)
	case DecodeReasonUnknownKeys:
		noun := "keys"
		if r.Count == 1 {
			noun = "key"
		}
		return strconv.FormatUint(r.Count, 10) + " unknown " + noun + ", the first " + r.First.String()
	case DecodeReasonIntegerLiteral:
		return "expected " + showEnd(r.Expected) + ", got an integer of " + strconv.FormatUint(r.ActualBits, 10) + " bits"
	case DecodeReasonTextLiteral:
		return "expected " + quoted(r.Expected) + ", got " + r.Actual.String()
	case DecodeReasonPatternMismatch:
		return r.Actual.String() + " does not match " + string(r.Pattern)
	case DecodeReasonUnknownTextAlternative:
		return r.Actual.String() + " is not an alternative"
	case DecodeReasonNoMapAlternative:
		return "no alternative fits a map of " + strconv.FormatUint(r.Keys, 10) + " keys"
	case DecodeReasonUnknownEnumInteger:
		return "an integer of " + strconv.FormatUint(r.ActualBits, 10) + " bits is not a " + r.EnumName.Short()
	case DecodeReasonInvalidPreview:
		return "not a preview: " + string(r.Refusal)
	case DecodeReasonOverWeight:
		return "the value weighs over " + strconv.FormatUint(r.Limit, 10)
	case DecodeReasonCanonical:
		if r.Cause == nil {
			return ""
		}
		return r.Cause.Error()
	case DecodeReasonMisuse:
		return describeMisuse(r.Misuse)
	}
	return ""
}

// describeMisuse is a codec misuse's message.
func describeMisuse(m CodecMisuse) string {
	switch m {
	case CodecMisuseSchemaFunctions:
		return "the schema's functions are not functions"
	case CodecMisuseSchemaIntegerBounds:
		return "the schema's integer bounds are not integers"
	case CodecMisuseSchemaSizeBounds:
		return "the schema's size bounds are not numbers"
	case CodecMisuseSchemaPattern:
		return "the schema's pattern is not one of the shared patterns"
	case CodecMisuseSchemaTextLiteral:
		return "the schema's literal is not a string"
	case CodecMisuseSchemaIntegerLiteral:
		return "the schema's literal is not a bigint"
	case CodecMisuseSchemaName:
		return "the schema's name is not a string"
	case CodecMisuseSchemaCases:
		return "the schema's enumeration cases are not [label, integer] pairs"
	case CodecMisuseSchemaFields:
		return "the schema's fields are not an object of record fields"
	case CodecMisuseSchemaNames:
		return "the schema's names are not arrays of strings"
	case CodecMisuseRevokedFunction:
		return "the schema's function is a revoked Proxy"
	case CodecMisuseNotAValue:
		return "expected a canonical value"
	case CodecMisuseWeightBudget:
		return "the weight budget is not an integer"
	case CodecMisuseNotAResult:
		return "a hand-made codec gave what is not a Result"
	case CodecMisuseNotACodec:
		return "the schema's codec is not a codec"
	case CodecMisuseCircularCodec:
		return "the codec refers to itself without reading a container"
	case CodecMisuseNoDecoder:
		return "a codec without a decoder"
	}
	return string(m)
}

// showBound is a range's end as a message shows it (showEnd), nothing when absent.
func showBound(o Optional[IntegerBound]) string {
	b, ok := o.Get()
	if !ok {
		return ""
	}
	return showEnd(b)
}

// showEnd is an integer bound as a message shows it: exact, or a wider one by its sign and bit length.
func showEnd(b IntegerBound) string {
	switch b := b.(type) {
	case IntegerBoundExact:
		return b.Value.String()
	case IntegerBoundWide:
		sign := ""
		if b.Negative {
			sign = "-"
		}
		return sign + "<" + strconv.FormatUint(b.Bits, 10) + "-bit integer>"
	}
	return ""
}

// showSize is a size bound as a message shows it: lo..hi (hi empty when unbounded), or one size when they are equal.
func showSize(lo uint64, hi Optional[uint64]) string {
	h, ok := hi.Get()
	switch {
	case !ok:
		return strconv.FormatUint(lo, 10) + ".."
	case h == lo:
		return strconv.FormatUint(lo, 10)
	}
	return strconv.FormatUint(lo, 10) + ".." + strconv.FormatUint(h, 10)
}

// quoted is a schema text (a key, a literal) as a message quotes it: a Go string literal, then "…" when truncated.
func quoted(p Preview) string {
	if p.Truncated() {
		return strconv.Quote(p.Head()) + "…"
	}
	return strconv.Quote(p.Head())
}

// at places err, a decoder's refusal, under segment, a canonical value's key, a schema's key or an index ([i]), all
// well-formed text: a DecodeFailure gets the segment prepended. Any other error (none of this package's decoders give
// one) is returned as it is, never flattened to its text.
func at(err error, segment string) error {
	if f, ok := err.(DecodeFailure); ok {
		return f.under(previewOfText(segment))
	}
	return err
}

// atIndex is at for the array element i.
func atIndex(err error, i int) error { return at(err, "["+strconv.Itoa(i)+"]") }

// TooLarge is a value whose canonical encoding, commitment or JSON is longer than a limit, found without producing
// more than the limit (docs/specs/conformance.md section 4). It carries the limit as applied (a negative limit is 0,
// a limit past the ceiling is the ceiling), never a measured size.
type TooLarge struct {
	Limit int
}

func (t TooLarge) Error() string { return "the encoding is over " + strconv.Itoa(t.Limit) + " bytes" }

// typeMismatch is a value outside its schema, or an argument outside its type.
func typeMismatch(reason string) error { return CanonicalErrorTypeMismatch{Reason: reason} }

// MaxEncodedBytes is the longest encoding this SDK builds: 2^31 - 9 bytes, the reference's and the TypeScript SDK's
// ceiling (the JVM's largest array). Encode is EncodeWithin at it, and the content hash and value commitments refuse
// past it as TooLarge, so the Go SDK refuses exactly what the reference refuses (docs/specs/conformance.md section 4).
const MaxEncodedBytes = 1<<31 - 9
