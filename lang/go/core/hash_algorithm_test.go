package core_test

import (
	"slices"
	"testing"

	"github.com/scasplte2/dilf4s/lang/go/core"
)

// A hash refusal names its algorithm as a member of the generated HashAlgorithm, with every payload field exact.
func TestHashRefusalsNameTheirAlgorithmAsATypedMember(t *testing.T) {
	_, err := core.DigestFromHex(core.SHA3_512, "ab")
	if want := (core.HashErrorInvalidLength{Algorithm: core.HashAlgorithmSha3_512, Expected: 64, Actual: 1}); err != error(want) {
		t.Errorf("short SHA3-512 digest: %#v, want %#v", err, want)
	}
	_, err = core.DigestFromBytes(core.SHA3_512, []byte{1})
	if want := (core.HashErrorInvalidLength{Algorithm: core.HashAlgorithmSha3_512, Expected: 64, Actual: 1}); err != error(want) {
		t.Errorf("short SHA3-512 bytes: %#v, want %#v", err, want)
	}
	_, err = core.ExpandMessageXmd(core.BLAKE2b512, [][]byte{{}}, nil, 32)
	want := core.HashErrorInvalidExpansion{Refusal: core.ExpansionRefusalEmptyDst, Algorithm: core.HashAlgorithmBlake2b512, Limit: 16320}
	if err != error(want) {
		t.Errorf("empty DST under BLAKE2b-512: %#v, want %#v", err, want)
	}
	if !slices.Equal(core.HashAlgorithms(), core.AllHashAlgorithm()) {
		t.Errorf("HashAlgorithms %v, want the generated members %v", core.HashAlgorithms(), core.AllHashAlgorithm())
	}
}
