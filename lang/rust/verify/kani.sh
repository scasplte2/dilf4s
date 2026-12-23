#!/usr/bin/env bash
# Runs every Kani harness, and fails unless exactly the harnesses named here verify, each once: one missing, renamed,
# added or refused fails. CI's kani job runs it; what each harness proves is in src/proofs.rs.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../native"
log="$(mktemp)"
trap 'rm -f "$log"' EXIT

# verify <package> <harness>...
verify() {
  local package="$1"
  shift
  cargo kani -p "$package" | tee "$log"
  grep -Fxq "Complete - $# successfully verified harnesses, 0 failures, $# total." "$log" || {
    echo "$package: not $# harnesses verified" >&2
    return 1
  }
  # every harness started, each with its one successful verdict, against the names expected
  diff -u --label "$package expected" --label "$package verified" <(printf '%s\n' "$@" | LC_ALL=C sort) <(
    awk 'function unverified() { if (name != "") print name " (no verdict)" }
         /^Checking harness / { unverified(); name = $3; sub(/\.\.\.$/, "", name) }
         $0 == "VERIFICATION:- SUCCESSFUL" { print (name == "" ? "(no harness)" : name); name = "" }
         END { unverified() }' "$log" | LC_ALL=C sort
  ) >&2
}

verify dilf4s-verify \
  proofs::bit_length \
  proofs::gas_clamp \
  proofs::gas_meter \
  proofs::gas_rendered \
  proofs::op_wire \
  proofs::text_measures

verify dilf4s-core \
  cbor::proofs::bignum_is_canonical \
  cbor::proofs::count_fits_the_input \
  cbor::proofs::head_is_canonical \
  cbor::proofs::head_reads_back \
  cbor::proofs::magnitude_bits_is_the_bit_length \
  cbor::proofs::small_integer_reads_back \
  cbor::proofs::span_is_the_bytes_asked_for \
  cbor::proofs::text_length_reads_back \
  cbor::proofs::text_reads_back
