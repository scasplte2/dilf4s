#!/usr/bin/env bash
# Runs every Fuzz target of the module for a fixed number of executions (FUZZTIME, default 300000x), one invocation
# each, as `go test -fuzz` takes one target at a time. Each is seeded from the shared vectors, so a plain `go test`
# replays the seeds too; a failure leaves its input under the package's testdata/fuzz. Run from lang/go.
#
# A count, not a duration: a duration puts a deadline on the fuzzing context, and when it expires while a worker is
# answering, Go can report "context deadline exceeded" as a failure (seen on a slowed runner). A count sets no such
# deadline, so a slow runner only takes longer; CI bounds a stall with the step's own timeout. Go's mutator cannot be
# seeded, so the inputs still differ between runs.
# FUZZFRESH=1 first clears Go's fuzz cache (every module's), so a run starts from the committed seeds alone (CI does).
set -euo pipefail

fuzztime="${FUZZTIME:-300000x}"
# the models target is seeded with whole vector files, so minimizing each new input (60s by default) would take most
# of a short run; a minimization that runs out of time is not a failure
minimizetime="${FUZZMINIMIZETIME:-2s}"
if [ "${FUZZFRESH:-0}" = "1" ]; then
  go clean -fuzzcache
fi
# listings are captured first, so a failed `go list` or `go test -list` stops the script instead of skipping a package
listed="$(go list ./...)"
mapfile -t packages <<<"$listed"
ran=0
for pkg in "${packages[@]}"; do
  tests="$(go test -list '^Fuzz' "$pkg")"
  # grep's status 1 is a package without Fuzz targets; any other failure stops the script
  fuzz="$(grep '^Fuzz' <<<"$tests")" || [ "$?" -eq 1 ]
  targets=()
  if [ -n "$fuzz" ]; then
    mapfile -t targets <<<"$fuzz"
  fi
  for target in "${targets[@]}"; do
    echo "fuzzing $pkg $target for $fuzztime"
    go test -run '^$' -fuzz "^${target}\$" -fuzztime "$fuzztime" -fuzzminimizetime "$minimizetime" "$pkg"
    ran=$((ran + 1))
  done
done
if [ "$ran" -eq 0 ]; then
  echo "no Fuzz targets found" >&2
  exit 1
fi
echo "fuzzed $ran targets"
