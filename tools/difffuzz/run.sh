#!/usr/bin/env bash
# The JLVM differential fuzzing harness, in one command (tools/difffuzz/README.md): builds the Rust runner (release)
# and the TypeScript packages, compiles the Scala driver, and runs it with the given options from the repository root.
#
#   tools/difffuzz/run.sh --seed 42 --cases 20000
#
# DIFFFUZZ_MODEL adds the Lean model (formal/) as a runner, built with lake: `with` beside the three implementations, or
# `only` with the Scala reference alone, which needs neither cargo nor npm. Without it, or as `none`, it does not run.
#
# DIFFFUZZ_PREBUILT=1 skips the builds and runs on what CI's build jobs left: the Rust binary in place, the TypeScript
# packages' dist, and the Scala classpath bundled by bundle.sh in target/difffuzz-bundle.
set -euo pipefail

root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"

lean=formal/.lake/build/bin/difffuzz
case "${DIFFFUZZ_MODEL:-none}" in
  none) sdks=1 runners=() ;;
  with) sdks=1 runners=(--lean "$lean") ;;
  only) sdks=0 runners=(--rust none --ts none --lean "$lean") ;;
  *) echo "DIFFFUZZ_MODEL is with, only or none" >&2; exit 2 ;;
esac

if [[ "${#runners[@]}" -gt 0 ]]; then
  # the runner alone: the proofs are lean.yml's to check
  (cd formal && lake build --quiet difffuzz)
fi

if [[ "${DIFFFUZZ_PREBUILT:-0}" == 1 ]]; then
  classpath=$(tr ':' '\n' < target/difffuzz-bundle/classpath | sed "s#^#$root/target/difffuzz-bundle/#" | paste -sd ':' -)
else
  if [[ "$sdks" == 1 ]]; then
    (cd lang/rust/native && cargo build --locked --release --quiet -p dilf4s-difffuzz)
    [[ -d node_modules ]] || npm ci --silent
    npm run build --prefix lang/ts --silent
  fi
  # sbt can print after the exported line on a runner, so the classpath is the line that starts with the JLVM's test
  # classes, found as CI's Scala job finds it, not the last line printed
  # sbt writes build errors to standard output too, so a failed export prints what it captured before stopping
  status=0
  exported=$(tools/sbt -batch -error "export jlvm/Test/fullClasspath") || status=$?
  if [[ "$status" -ne 0 ]]; then
    printf 'tools/sbt "export jlvm/Test/fullClasspath" failed (%s):\n%s\n' "$status" "$exported" >&2
    exit "$status"
  fi
  classpath=$(grep -m 1 -E '^/.*/jlvm/target/scala-[^/]+/test-classes' <<<"$exported") || {
    printf 'no JLVM test classpath in the output of tools/sbt "export jlvm/Test/fullClasspath":\n%s\n' "$exported" >&2
    exit 1
  }
fi

exec java -Xss8m -Xmx4g -cp "$classpath" xyz.kd5ujc.jlvm.difffuzz.DiffFuzz "${runners[@]}" "$@"
