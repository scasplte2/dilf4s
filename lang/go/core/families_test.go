package core_test

import (
	"errors"
	"math/big"
	"reflect"
	"strings"
	"testing"

	"github.com/scasplte2/dilf4s/lang/go/core"
)

// renderOf is the canonical JSON of x, encoded by enc.
func renderOf[T any](t *testing.T, x T, enc func(T, core.Encoding) (core.Value, error)) string {
	t.Helper()
	v, err := enc(x, core.Encoding{})
	if err != nil {
		t.Fatalf("%v does not encode: %v", x, err)
	}
	text, err := core.RenderJSONWithin(v, core.MaxEncodedBytes)
	if err != nil {
		t.Fatalf("%v does not render: %v", x, err)
	}
	return text
}

// roundTrip checks x encodes to the canonical JSON want, and that it and its CBOR decode back to x, field for field.
func roundTrip[T any](t *testing.T, x T, want string, enc func(T, core.Encoding) (core.Value, error), dec func(core.Value) (T, error)) {
	t.Helper()
	if got := renderOf(t, x, enc); got != want {
		t.Errorf("%T renders as %s, want %s", x, got, want)
	}
	fromJSON, err := core.FromJSON(want, dec)
	if err != nil || !reflect.DeepEqual(fromJSON, x) {
		t.Errorf("%s decodes from JSON as %#v, %v; want %#v", want, fromJSON, err, x)
	}
	b, err := core.ToCBOR(x, enc)
	if err != nil {
		t.Fatalf("%v: %v", x, err)
	}
	fromCBOR, err := core.FromCBOR(b, dec)
	if err != nil || !reflect.DeepEqual(fromCBOR, x) {
		t.Errorf("%x decodes from CBOR as %#v, %v; want %#v", b, fromCBOR, err, x)
	}
}

// refusal is err as a DecodeFailure, its path's heads and its reason.
func refusal(t *testing.T, err error) ([]string, core.DecodeReason) {
	t.Helper()
	var f core.DecodeFailure
	if !errors.As(err, &f) {
		t.Fatalf("not a DecodeFailure: %T %v", err, err)
	}
	heads := []string{}
	for _, p := range f.Path() {
		heads = append(heads, p.Head())
	}
	return heads, f.Reason()
}

// expectRefusal checks err is the DecodeFailure at path with exactly reason.
func expectRefusal(t *testing.T, what string, err error, path []string, reason core.DecodeReason) {
	t.Helper()
	gotPath, gotReason := refusal(t, err)
	if !reflect.DeepEqual(gotPath, path) || !reflect.DeepEqual(gotReason, reason) {
		t.Errorf("%s: refused at %q with %#v, want at %q with %#v", what, gotPath, gotReason, path, reason)
	}
}

func mustJSON(t *testing.T, text string) core.Value {
	t.Helper()
	v, err := core.ParseJSON(text)
	if err != nil {
		t.Fatalf("%s: %v", text, err)
	}
	return v
}

// A family is a map of its "kind" and that kind's fields, in CBOR and JSON alike: a preview by its normative fields,
// a nested family as its own map, an absent optional field left out.
func TestAFamilyRoundTripsAsItsKindAndFields(t *testing.T) {
	roundTrip[core.CanonicalError](t, core.CanonicalErrorDuplicateKey{Key: core.PreviewOf("abc")},
		`{"key":{"head":"abc","length":3},"kind":"DuplicateKey"}`, core.EncodeCanonicalError, core.DecodeCanonicalError)
	long := strings.Repeat("é", 40)
	roundTrip[core.CanonicalError](t, core.CanonicalErrorDuplicateKey{Key: core.PreviewOf(long)},
		`{"key":{"head":"`+strings.Repeat("é", 32)+`","length":80},"kind":"DuplicateKey"}`, core.EncodeCanonicalError, core.DecodeCanonicalError)
	roundTrip[core.CanonicalError](t,
		core.CanonicalErrorInvalidNumber{Length: core.Some(uint64(6)), Offset: core.Some(uint64(2)), Bound: core.Some[core.NumberBound](core.NumberBoundDigits{Digits: 5, Limit: 4})},
		`{"bound":{"digits":5,"kind":"Digits","limit":4},"kind":"InvalidNumber","length":6,"offset":2}`, core.EncodeCanonicalError, core.DecodeCanonicalError)
	roundTrip[core.CanonicalError](t, core.CanonicalErrorInvalidNumber{},
		`{"kind":"InvalidNumber"}`, core.EncodeCanonicalError, core.DecodeCanonicalError)
	roundTrip[core.CanonicalError](t, core.CanonicalErrorUnpairedSurrogate{},
		`{"kind":"UnpairedSurrogate"}`, core.EncodeCanonicalError, core.DecodeCanonicalError)
	roundTrip[core.IntegerBound](t, core.IntegerBoundExact{Value: core.IntOf(-5)},
		`{"kind":"Exact","value":-5}`, core.EncodeIntegerBound, core.DecodeIntegerBound)
	roundTrip[core.IntegerBound](t, core.IntegerBoundWide{Negative: true, Bits: 200},
		`{"bits":200,"kind":"Wide","negative":true}`, core.EncodeIntegerBound, core.DecodeIntegerBound)
	roundTrip[core.DecodeReason](t, core.DecodeReasonExpectedType{Expected: []core.ValueKind{core.ValueKindMap, core.ValueKindText}, Actual: core.ValueKindInt},
		`{"actual":"int","expected":["map","text"],"kind":"ExpectedType"}`, core.EncodeDecodeReason, core.DecodeDecodeReason)
	roundTrip[core.DecodeRefusal](t,
		core.DecodeRefusalDecode{
			Reason: core.DecodeReasonMissingKey{Key: core.PreviewOf("x")},
			Path:   []core.PathSegment{core.PathSegmentKey{Key: core.PreviewOf("a")}, core.PathSegmentIndex{Index: 3}},
			Depth:  2,
		},
		`{"depth":2,"kind":"Decode","path":[{"key":{"head":"a","length":1},"kind":"Key"},{"index":3,"kind":"Index"}],"reason":{"key":{"head":"x","length":1},"kind":"MissingKey"}}`,
		core.EncodeDecodeRefusal, core.DecodeDecodeRefusal)
	roundTrip[core.DecodeRefusal](t, core.DecodeRefusalCanonical{Cause: core.CanonicalErrorTrailingBytes{Offset: 9}},
		`{"cause":{"kind":"TrailingBytes","offset":9},"kind":"Canonical"}`, core.EncodeDecodeRefusal, core.DecodeDecodeRefusal)
	roundTrip[core.HashError](t, core.HashErrorInvalidHex{Offset: 4},
		`{"kind":"InvalidHex","offset":4}`, core.EncodeHashError, core.DecodeHashError)
}

// A bounded array is refused past its maximum on both sides: an ExpectedType lists at most 8 kinds.
func TestAFamilyArrayIsBounded(t *testing.T) {
	nine := make([]core.ValueKind, 9)
	for i := range nine {
		nine[i] = core.ValueKindNull
	}
	if _, err := core.EncodeDecodeReason(core.DecodeReasonExpectedType{Expected: nine, Actual: core.ValueKindInt}, core.Encoding{}); !errors.As(err, new(core.CanonicalErrorTypeMismatch)) {
		t.Errorf("nine kinds encode: %v", err)
	}
	_, err := core.DecodeDecodeReason(mustJSON(t, `{"kind":"ExpectedType","actual":"int","expected":[]}`))
	expectRefusal(t, "no kinds", err, []string{"expected"}, core.DecodeReasonArrayLength{Actual: 0, Lower: 1, Upper: core.Some(uint64(8))})
	seventeen := make([]core.PathSegment, 17)
	for i := range seventeen {
		seventeen[i] = core.PathSegmentIndex{Index: uint64(i)}
	}
	deep := core.DecodeRefusalDecode{Reason: core.DecodeReasonOverWeight{Limit: 1}, Path: seventeen, Depth: 17}
	if _, err := core.EncodeDecodeRefusal(deep, core.Encoding{}); !errors.As(err, new(core.CanonicalErrorTypeMismatch)) {
		t.Errorf("a path of 17 segments encodes: %v", err)
	}
	segments := strings.Repeat(`{"kind":"Index","index":0},`, 17)
	_, err = core.DecodeDecodeRefusal(mustJSON(t, `{"kind":"Decode","depth":17,"reason":{"kind":"OverWeight","limit":1},"path":[`+segments[:len(segments)-1]+`]}`))
	expectRefusal(t, "a path of 17 segments", err, []string{"path"}, core.DecodeReasonArrayLength{Actual: 17, Lower: 0, Upper: core.Some(uint64(16))})
}

// A family's kind is checked before anything else of its map, cheapest first: a map, "kind" present, a text, one of
// the kinds; the map's other keys only then, against that kind's fields.
func TestKindOfChecksTheKindFirst(t *testing.T) {
	kinds := []string{"Exact", "Wide"}
	cases := []struct {
		what   string
		json   string
		path   []string
		reason core.DecodeReason
	}{
		{"not a map", `[1]`, []string{}, core.DecodeReasonExpectedType{Expected: []core.ValueKind{core.ValueKindMap}, Actual: core.ValueKindArray}},
		{"no kind", `{"value":1}`, []string{}, core.DecodeReasonMissingKey{Key: core.PreviewOf("kind")}},
		{"a kind that is no text", `{"kind":7}`, []string{"kind"}, core.DecodeReasonExpectedType{Expected: []core.ValueKind{core.ValueKindText}, Actual: core.ValueKindInt}},
		{"an unknown kind", `{"kind":"Narrow"}`, []string{"kind"}, core.DecodeReasonUnknownTextAlternative{Actual: core.PreviewOf("Narrow")}},
		{"an unknown kind beside an unknown key", `{"kind":"Narrow","zz":1}`, []string{"kind"}, core.DecodeReasonUnknownTextAlternative{Actual: core.PreviewOf("Narrow")}},
	}
	for _, c := range cases {
		_, err := core.KindOf(mustJSON(t, c.json), kinds)
		expectRefusal(t, c.what, err, c.path, c.reason)
		_, err = core.DecodeIntegerBound(mustJSON(t, c.json))
		expectRefusal(t, c.what+" (decoding)", err, c.path, c.reason)
	}
	if i, err := core.KindOf(mustJSON(t, `{"kind":"Wide","zz":1}`), kinds); i != 1 || err != nil {
		t.Errorf("a known kind is found before the keys are read: %d, %v", i, err)
	}
	_, err := core.DecodeIntegerBound(mustJSON(t, `{"kind":"Wide","zz":1,"negative":false,"bits":1}`))
	expectRefusal(t, "an unknown key, once the kind is known", err, []string{}, core.DecodeReasonUnknownKeys{Count: 1, First: core.PreviewOf("zz")})
	_, err = core.DecodeIntegerBound(mustJSON(t, `{"kind":"Wide","bits":1}`))
	expectRefusal(t, "a kind's missing field", err, []string{}, core.DecodeReasonMissingKey{Key: core.PreviewOf("negative")})
	_, err = core.DecodeIntegerBound(mustJSON(t, `{"kind":"Wide","negative":false,"bits":-1}`))
	expectRefusal(t, "a kind's field out of range", err, []string{"bits"}, core.DecodeReasonIntegerRange{
		Bits:  0,
		Lower: core.Some[core.IntegerBound](core.IntegerBoundExact{Value: core.IntOf(129)}),
		Upper: core.Some[core.IntegerBound](core.IntegerBoundExact{Value: core.IntOf(1<<63 - 1)}),
	})
}

// A wide bound is wider than 128 bits, as a narrower one is exact: 128 is refused at its bits, 129 accepted.
func TestAWideBoundIsWiderThan128Bits(t *testing.T) {
	_, err := core.DecodeIntegerBound(mustJSON(t, `{"kind":"Wide","negative":false,"bits":128}`))
	expectRefusal(t, "128 bits", err, []string{"bits"}, core.DecodeReasonIntegerRange{
		Bits:  8,
		Lower: core.Some[core.IntegerBound](core.IntegerBoundExact{Value: core.IntOf(129)}),
		Upper: core.Some[core.IntegerBound](core.IntegerBoundExact{Value: core.IntOf(1<<63 - 1)}),
	})
	got, err := core.DecodeIntegerBound(mustJSON(t, `{"kind":"Wide","negative":false,"bits":129}`))
	if err != nil || got != core.IntegerBound(core.IntegerBoundWide{Negative: false, Bits: 129}) {
		t.Errorf("129 bits: %#v, %v", got, err)
	}
	if _, err := core.EncodeIntegerBound(core.IntegerBoundWide{Bits: 128}, core.Encoding{}); !errors.As(err, new(core.CanonicalErrorTypeMismatch)) {
		t.Errorf("128 bits encodes: %v", err)
	}
}

// A string a caller passes (a literal, a key, an enumeration's name) is previewed by PreviewOf, so an ill-formed one is
// held as U+FFFD counting 3, and the refusal holding it round trips through the reason's codec.
func TestACallersStringIsPreviewedByPreviewOf(t *testing.T) {
	ill := core.PreviewOf("\xff")
	if ill.Head() != "\ufffd" || ill.Length() != 3 {
		t.Fatalf("PreviewOf(\"\\xff\") is %q %d", ill.Head(), ill.Length())
	}
	text, _ := core.Text("a")
	empty, _ := core.Map()
	fields, err := core.RecordFields(empty, "\xff")
	if err != nil {
		t.Fatal(err)
	}
	_, missing := core.Required(fields, "\xff", core.DecodeText)
	cases := []struct {
		what   string
		err    error
		reason core.DecodeReason
	}{
		{"a text literal", core.DecodeLiteralText(text, "\xff"), core.DecodeReasonTextLiteral{Expected: ill, Actual: core.PreviewOf("a")}},
		{"a required key", missing, core.DecodeReasonMissingKey{Key: ill}},
		{"an enumeration's name", func() error {
			_, err := core.DecodeEnum(core.Int64(9), []int{1}, func(c int) core.Int { return core.IntOf(int64(c)) }, "\xff")
			return err
		}(), core.DecodeReasonUnknownEnumInteger{EnumName: ill, ActualBits: 4}},
	}
	for _, c := range cases {
		expectRefusal(t, c.what, c.err, []string{}, c.reason)
		v, err := core.EncodeDecodeReason(c.reason, core.Encoding{})
		if err != nil {
			t.Fatalf("%s: %v", c.what, err)
		}
		back, err := core.DecodeDecodeReason(v)
		if err != nil || !reflect.DeepEqual(back, c.reason) {
			t.Errorf("%s round trips as %#v, %v", c.what, back, err)
		}
	}
}

// A choice, family or enumeration of no alternatives is the codec's misuse, refused before the value is read.
func TestAnEmptyChoiceIsAMisuse(t *testing.T) {
	// the same tags in every SDK: a choice of nothing names no names; a family or an enumeration has no cases
	names := core.DecodeReasonMisuse{Misuse: core.CodecMisuseSchemaNames}
	cases := core.DecodeReasonMisuse{Misuse: core.CodecMisuseSchemaCases}
	for _, v := range []core.Value{core.Null(), core.Bool(true), core.Int64(1), mustJSON(t, `{"kind":"A"}`)} {
		_, err := core.SelectAlternative(v, nil, nil)
		expectRefusal(t, "a choice of nothing", err, []string{}, names)
		_, err = core.KindOf(v, nil)
		expectRefusal(t, "a family of no kinds", err, []string{}, cases)
		_, err = core.DecodeEnum(v, []int{}, func(c int) core.Int { return core.IntOf(int64(c)) }, "E")
		expectRefusal(t, "an enumeration of no cases", err, []string{}, cases)
	}
}

// A decoded preview is exactly one PreviewOf could have built: refused, in order, for a head past 32 code points, a
// length below the head's, and a head of fewer code points whose length says the text was longer.
func TestADecodedPreviewIsOneThatPreviewOfBuilds(t *testing.T) {
	head32 := strings.Repeat("é", 32)
	head33 := strings.Repeat("é", 33)
	preview := func(head string, length uint64) string {
		return `{"head":"` + head + `","length":` + new(big.Int).SetUint64(length).String() + `}`
	}
	invalid := func(r core.PreviewRefusal) core.DecodeReason { return core.DecodeReasonInvalidPreview{Refusal: r} }
	refused := []struct {
		what   string
		json   string
		path   []string
		reason core.DecodeReason
	}{
		{"a head of 33 code points, its length below it too", preview(head33, 1), []string{}, invalid(core.PreviewRefusalHeadTooLong)},
		{"a head of 33 code points", preview(head33, 66), []string{}, invalid(core.PreviewRefusalHeadTooLong)},
		{"a length below the head, the head short too", preview("abc", 2), []string{}, invalid(core.PreviewRefusalLengthBelowHead)},
		{"a length below a full head", preview(head32, 63), []string{}, invalid(core.PreviewRefusalLengthBelowHead)},
		{"a short head of a longer text", preview("abc", 4), []string{}, invalid(core.PreviewRefusalHeadNotFull)},
		{"a length past 2^53 - 1", preview(head32, 1<<53), []string{"length"}, core.DecodeReasonIntegerRange{
			Bits:  54,
			Lower: core.Some[core.IntegerBound](core.IntegerBoundExact{Value: core.IntOf(0)}),
			Upper: core.Some[core.IntegerBound](core.IntegerBoundExact{Value: core.IntOf(1<<53 - 1)}),
		}},
		{"a head that is no text", `{"head":1,"length":1}`, []string{"head"}, core.DecodeReasonExpectedType{Expected: []core.ValueKind{core.ValueKindText}, Actual: core.ValueKindInt}},
		{"another key", `{"head":"a","length":1,"tail":"b"}`, []string{}, core.DecodeReasonUnknownKeys{Count: 1, First: core.PreviewOf("tail")}},
	}
	for _, c := range refused {
		_, err := core.DecodePreview(mustJSON(t, c.json))
		expectRefusal(t, c.what, err, c.path, c.reason)
	}
	accepted := []struct {
		json      string
		preview   core.Preview
		truncated bool
	}{
		{preview("", 0), core.PreviewOf(""), false},
		{preview("abc", 3), core.PreviewOf("abc"), false},
		{preview(head32, 64), core.PreviewOf(head32), false},
		{preview(head32, 1<<53-1), core.Preview{}, true},
		{preview("�x", 4), core.PreviewOf("\xed\xa0\x80x"), false},
	}
	for _, c := range accepted {
		p, err := core.DecodePreview(mustJSON(t, c.json))
		if err != nil {
			t.Errorf("%s refused: %v", c.json, err)
			continue
		}
		if p.Truncated() != c.truncated {
			t.Errorf("%s: truncated %v", c.json, p.Truncated())
		}
		if !c.truncated && p != c.preview {
			t.Errorf("%s decodes as %#v, want %#v", c.json, p, c.preview)
		}
		if again := renderOf(t, p, core.EncodePreview); again != c.json {
			t.Errorf("%s encodes back as %s", c.json, again)
		}
	}
	if p, _ := core.DecodePreview(mustJSON(t, preview(head32, 1<<53-1))); p.Head() != head32 || p.Length() != 1<<53-1 {
		t.Errorf("the longest length: %q %d", p.Head(), p.Length())
	}
}

// A nil family, or a kind held through a pointer, is no kind of the family: a TypeMismatch, never a panic.
func TestAFamilyEncodesOnlyItsKindsByValue(t *testing.T) {
	for _, x := range []core.CanonicalError{nil, &core.CanonicalErrorTrailingBytes{Offset: 1}} {
		_, err := core.EncodeCanonicalError(x, core.Encoding{})
		var mismatch core.CanonicalErrorTypeMismatch
		if !errors.As(err, &mismatch) || mismatch.Reason != "no alternative of CanonicalError fits" {
			t.Errorf("%#v encodes: %v", x, err)
		}
	}
}

// An enumeration's unknown integer names the enumeration and the integer's bit length.
func TestAnEnumerationsUnknownIntegerIsTyped(t *testing.T) {
	_, err := core.DecodeEnum(core.Int64(-9), []int{1, 2}, func(c int) core.Int { return core.IntOf(int64(c)) }, "Small")
	expectRefusal(t, "an unknown case", err, []string{}, core.DecodeReasonUnknownEnumInteger{EnumName: core.PreviewOf("Small"), ActualBits: 4})
}

// Every reason renders the message the runtime has always written: presentation only, rendered from the type.
func TestAReasonRendersItsMessage(t *testing.T) {
	exact := func(n int64) core.Optional[core.IntegerBound] {
		return core.Some[core.IntegerBound](core.IntegerBoundExact{Value: core.IntOf(n)})
	}
	cases := []struct {
		reason core.DecodeReason
		want   string
	}{
		{core.DecodeReasonExpectedType{Expected: []core.ValueKind{core.ValueKindMap, core.ValueKindText}, Actual: core.ValueKindInt}, "<root>: expected map or text, got int"},
		{core.DecodeReasonIntegerRange{Bits: 9, Lower: exact(0), Upper: exact(255)}, "<root>: integer of 9 bits outside 0..255"},
		{core.DecodeReasonIntegerRange{Bits: 300, Upper: core.Some[core.IntegerBound](core.IntegerBoundWide{Negative: true, Bits: 200})}, "<root>: integer of 300 bits outside ..-<200-bit integer>"},
		{core.DecodeReasonByteLength{Actual: 3, Lower: 4, Upper: core.Some(uint64(4))}, "<root>: byte string of 3 bytes, expected 4"},
		{core.DecodeReasonTextLength{Actual: 3, Lower: 4}, "<root>: text of 3 UTF-8 bytes, expected 4.."},
		{core.DecodeReasonArrayLength{Actual: 3, Lower: 0, Upper: core.Some(uint64(2))}, "<root>: array of 3 elements, expected 0..2"},
		{core.DecodeReasonMissingKey{Key: core.PreviewOf("x")}, `<root>: missing required key "x"`},
		{core.DecodeReasonUnknownKeys{Count: 2, First: core.PreviewOf("a")}, `<root>: 2 unknown keys, the first "a" (UTF-8 length 1)`},
		{core.DecodeReasonIntegerLiteral{Expected: core.IntegerBoundExact{Value: core.IntOf(1)}, ActualBits: 3}, "<root>: expected 1, got an integer of 3 bits"},
		{core.DecodeReasonTextLiteral{Expected: core.PreviewOf("v"), Actual: core.PreviewOf("w")}, `<root>: expected "v", got "w" (UTF-8 length 1)`},
		{core.DecodeReasonPatternMismatch{Pattern: core.ProfilePatternHex, Actual: core.PreviewOf("z")}, `<root>: "z" (UTF-8 length 1) does not match ([0-9a-f]{2})*`},
		{core.DecodeReasonUnknownTextAlternative{Actual: core.PreviewOf("z")}, `<root>: "z" (UTF-8 length 1) is not an alternative`},
		{core.DecodeReasonNoMapAlternative{Keys: 2}, "<root>: no alternative fits a map of 2 keys"},
		{core.DecodeReasonUnknownEnumInteger{EnumName: core.PreviewOf("Small"), ActualBits: 4}, "<root>: an integer of 4 bits is not a Small"},
		{core.DecodeReasonInvalidPreview{Refusal: core.PreviewRefusalHeadNotFull}, "<root>: not a preview: headNotFull"},
		{core.DecodeReasonOverWeight{Limit: 8}, "<root>: the value weighs over 8"},
		{core.DecodeReasonCanonical{Cause: core.CanonicalErrorTrailingBytes{Offset: 9}}, "<root>: TrailingBytes (offset: 9)"},
		{core.DecodeReasonMisuse{Misuse: core.CodecMisuseNoDecoder}, "<root>: a codec without a decoder"},
	}
	if len(cases) != len(core.AllDecodeReasonKind())+1 {
		t.Fatalf("%d cases for %d kinds", len(cases), len(core.AllDecodeReasonKind()))
	}
	for _, c := range cases {
		if got := core.Failure(c.reason).Error(); got != c.want {
			t.Errorf("%#v renders %q, want %q", c.reason, got, c.want)
		}
	}
	if got := core.Failure(core.DecodeReasonOverWeight{Limit: 1}).At("[0]").At("a").Error(); got != "a.[0]: the value weighs over 1" {
		t.Errorf("a path: %q", got)
	}
}

// A preview of ill-formed UTF-8 counts each ill-formed sequence 3 bytes, as its U+FFFD in the head does, so its codec
// writes what its decoder accepts; a well-formed text's length is its byte length.
func TestAPreviewOfIllFormedTextRoundTrips(t *testing.T) {
	cases := []struct {
		text      string
		head      string
		length    uint64
		truncated bool
	}{
		{"\xff", "\ufffd", 3, false},
		{"a\xc3\x41b", "a\ufffdb", 5, false},
		{"\xe2\x82", "\ufffd", 3, false},
		{"\xed\xa0\x80x", "\ufffdx", 4, false},
		{strings.Repeat("\xff", 40), strings.Repeat("\ufffd", 32), 120, true},
		{"héllo", "héllo", 6, false},
		{strings.Repeat("é", 40), strings.Repeat("é", 32), 80, true},
	}
	for _, c := range cases {
		p := core.PreviewOf(c.text)
		if p.Head() != c.head || p.Length() != c.length || p.Truncated() != c.truncated {
			t.Errorf("%q previews as %q %d %v, want %q %d %v", c.text, p.Head(), p.Length(), p.Truncated(), c.head, c.length, c.truncated)
		}
		v, err := core.EncodePreview(p, core.Encoding{})
		if err != nil {
			t.Fatalf("%q: %v", c.text, err)
		}
		back, err := core.DecodePreview(v)
		if err != nil || back != p {
			t.Errorf("%q round trips as %#v, %v", c.text, back, err)
		}
	}
}

// Every codec misuse renders its own message.
func TestEveryMisuseRendersItsMessage(t *testing.T) {
	want := map[core.CodecMisuse]string{
		core.CodecMisuseSchemaFunctions:      "the schema's functions are not functions",
		core.CodecMisuseSchemaIntegerBounds:  "the schema's integer bounds are not integers",
		core.CodecMisuseSchemaSizeBounds:     "the schema's size bounds are not numbers",
		core.CodecMisuseSchemaPattern:        "the schema's pattern is not one of the shared patterns",
		core.CodecMisuseSchemaTextLiteral:    "the schema's literal is not a string",
		core.CodecMisuseSchemaIntegerLiteral: "the schema's literal is not a bigint",
		core.CodecMisuseSchemaName:           "the schema's name is not a string",
		core.CodecMisuseSchemaCases:          "the schema's enumeration cases are not [label, integer] pairs",
		core.CodecMisuseSchemaFields:         "the schema's fields are not an object of record fields",
		core.CodecMisuseSchemaNames:          "the schema's names are not arrays of strings",
		core.CodecMisuseRevokedFunction:      "the schema's function is a revoked Proxy",
		core.CodecMisuseNotAValue:            "expected a canonical value",
		core.CodecMisuseWeightBudget:         "the weight budget is not an integer",
		core.CodecMisuseNotAResult:           "a hand-made codec gave what is not a Result",
		core.CodecMisuseNotACodec:            "the schema's codec is not a codec",
		core.CodecMisuseCircularCodec:        "the codec refers to itself without reading a container",
		core.CodecMisuseNoDecoder:            "a codec without a decoder",
	}
	all := core.AllCodecMisuse()
	if len(all) != len(want) {
		t.Fatalf("%d misuses, %d messages", len(all), len(want))
	}
	for _, m := range all {
		if got := core.Failure(core.DecodeReasonMisuse{Misuse: m}).Error(); got != "<root>: "+want[m] {
			t.Errorf("%s renders %q, want %q", m, got, "<root>: "+want[m])
		}
	}
}

// An integer literal's refusal holds the literal as an integer bound, exactly, and the integer by its bit length.
func TestAnIntegerLiteralIsRefusedByItsBound(t *testing.T) {
	err := core.DecodeLiteralInt(core.Int64(2), 1)
	expectRefusal(t, "2 for the literal 1", err, []string{}, core.DecodeReasonIntegerLiteral{Expected: core.IntegerBoundExact{Value: core.IntOf(1)}, ActualBits: 2})
	if got := err.Error(); got != "<root>: expected 1, got an integer of 2 bits" {
		t.Errorf("message %q", got)
	}
	wide, _ := core.IntFromBig(new(big.Int).Lsh(big.NewInt(1), 64))
	err = core.DecodeLiteralInt(core.IntValue(wide), -9223372036854775808)
	expectRefusal(t, "2^64 for the least literal", err, []string{}, core.DecodeReasonIntegerLiteral{Expected: core.IntegerBoundExact{Value: core.IntOf(-9223372036854775808)}, ActualBits: 65})
	if err := core.DecodeLiteralInt(core.Int64(1), 1); err != nil {
		t.Errorf("the literal itself: %v", err)
	}
}

// One rule for a choice's value of a wrong kind: ExpectedType naming map when the choice has records and text when it has
// texts; a map no record fits is NoMapAlternative, a text none of the texts UnknownTextAlternative.
func TestAChoiceRefusesAWrongKindByWhatItHas(t *testing.T) {
	m := mustJSON(t, `{"a":1}`)
	text := mustJSON(t, `"z"`)
	both := mustJSON(t, `true`)
	records := []core.Keys{{Required: []string{"b"}, Allowed: []string{"b"}}}
	kinds := func(ks ...core.ValueKind) []core.ValueKind { return ks }
	cases := []struct {
		what    string
		value   core.Value
		records []core.Keys
		texts   []string
		reason  core.DecodeReason
	}{
		{"a map, texts only", m, nil, []string{"y"}, core.DecodeReasonExpectedType{Expected: kinds(core.ValueKindText), Actual: core.ValueKindMap}},
		{"a text, records only", text, records, nil, core.DecodeReasonExpectedType{Expected: kinds(core.ValueKindMap), Actual: core.ValueKindText}},
		{"a boolean, both", both, records, []string{"y"}, core.DecodeReasonExpectedType{Expected: kinds(core.ValueKindMap, core.ValueKindText), Actual: core.ValueKindBool}},
		{"a boolean, texts only", both, nil, []string{"y"}, core.DecodeReasonExpectedType{Expected: kinds(core.ValueKindText), Actual: core.ValueKindBool}},
		{"a map no record fits", m, records, []string{"y"}, core.DecodeReasonNoMapAlternative{Keys: 1}},
		{"a text that is none of the texts", text, records, []string{"y"}, core.DecodeReasonUnknownTextAlternative{Actual: core.PreviewOf("z")}},
	}
	for _, c := range cases {
		_, err := core.SelectAlternative(c.value, c.records, c.texts)
		expectRefusal(t, c.what, err, []string{}, c.reason)
	}
	_, err := core.DecodePreviewRefusal(both)
	expectRefusal(t, "a text choice given a boolean", err, []string{}, core.DecodeReasonExpectedType{Expected: kinds(core.ValueKindText), Actual: core.ValueKindBool})
	_, err = core.DecodePreviewRefusal(m)
	expectRefusal(t, "a text choice given a map", err, []string{}, core.DecodeReasonExpectedType{Expected: kinds(core.ValueKindText), Actual: core.ValueKindMap})
	_, err = core.DecodePreviewRefusal(text)
	expectRefusal(t, "a text choice given another text", err, []string{}, core.DecodeReasonUnknownTextAlternative{Actual: core.PreviewOf("z")})
	_, err = core.DecodeDecodeReason(mustJSON(t, `{"kind":"InvalidPreview","refusal":true}`))
	expectRefusal(t, "a reason's text choice given a boolean", err, []string{"refusal"}, core.DecodeReasonExpectedType{Expected: kinds(core.ValueKindText), Actual: core.ValueKindBool})
}

// A sized pattern (`(text .size (lo..hi)) .regexp`) checks the size before the pattern, decoding and encoding alike.
func TestASizedPatternChecksItsSizeFirst(t *testing.T) {
	codec := core.SizedMatching{Pattern: core.PatternHex, Lo: 0, Hi: 4}
	long, _ := core.Text("zzzzzz")
	_, err := codec.Decode(long)
	expectRefusal(t, "a long text that does not match", err, []string{}, core.DecodeReasonTextLength{Actual: 6, Lower: 0, Upper: core.Some[uint64](4)})
	odd, _ := core.Text("abc")
	_, err = codec.Decode(odd)
	expectRefusal(t, "a short text that does not match", err, []string{}, core.DecodeReasonPatternMismatch{Pattern: core.ProfilePatternHex, Actual: core.PreviewOf("abc")})
	fits, _ := core.Text("abcd")
	if s, err := codec.Decode(fits); s != "abcd" || err != nil {
		t.Errorf("a fitting text decodes: %q, %v", s, err)
	}
	if v, err := codec.Encode("abcd", core.Encoding{}); err != nil || !v.Equal(fits) {
		t.Errorf("a fitting text encodes: %v, %v", v, err)
	}
	var mismatch core.CanonicalErrorTypeMismatch
	if _, err := codec.Encode("zzzzzz", core.Encoding{}); !errors.As(err, &mismatch) {
		t.Errorf("a long text is refused on encoding: %v", err)
	}
	if _, err := codec.Encode("abc", core.Encoding{}); !errors.As(err, &mismatch) {
		t.Errorf("a short text that does not match is refused on encoding: %v", err)
	}
}
