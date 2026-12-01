#!/usr/bin/env bash
# The JLVM differential fuzzing harness, in one command (tools/difffuzz/README.md): builds the Rust runner (release)
# and the TypeScript packages, compiles the Scala driver, and runs it with the given options from the repository root.
#
#   tools/difffuzz/run.sh --seed 42 --cases 20000
#
# DIFFFUZZ_PREBUILT=1 skips the builds and runs on what CI's build jobs left: the Rust binary in place, the TypeScript
# packages' dist, and the Scala classpath bundled by bundle.sh in target/difffuzz-bundle.
set -euo pipefail

root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"

if [[ "${DIFFFUZZ_PREBUILT:-0}" == 1 ]]; then
  classpath=$(tr ':' '\n' < target/difffuzz-bundle/classpath | sed "s#^#$root/target/difffuzz-bundle/#" | paste -sd ':' -)
else
  (cd lang/rust/native && cargo build --locked --release --quiet -p dilf4s-difffuzz)
  [[ -d node_modules ]] || npm ci --silent
  npm run build --prefix lang/ts --silent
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

exec java -Xss8m -Xmx4g -cp "$classpath" xyz.kd5ujc.jlvm.difffuzz.DiffFuzz "$@"
