#!/usr/bin/env bash
# Builds what a measuring job needs, once, so every job times the same binaries: the benchmarks' test classpath (jars
# and class directories copied under lib/, listed relative to the bundle in `classpath`), the Rust harness, every case
# (`GasRatios export`) and the commit they were built from.
#
# usage: tools/gas/bundle.sh <out dir>
set -euo pipefail
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$(realpath -m "${1:?usage: tools/gas/bundle.sh OUT}")
[[ ! -e $out ]] || { echo "$out exists: a bundle is built into a fresh directory, so no stale class survives" >&2; exit 2; }
cd "$root"
mkdir -p "$out/lib"
tools/sbt -batch 'export benchmarks/Test/fullClasspath' > "$out/build-scala.log" 2>&1 || { cat "$out/build-scala.log" >&2; exit 1; }
# the exported classpath is the line naming the benchmarks' test classes, with a terminal's escape codes stripped; awk
# reads the whole log, so no writer is cut off early
classpath=$(awk '{ gsub(/\033\[[0-9;]*[A-Za-z]/, "") } !found && /^\/.*\/benchmarks\/target\/[^:]*\/test-classes(:|$)/ { print; found = 1 }' "$out/build-scala.log")
[[ -n $classpath ]] || { echo "no benchmarks classpath in $out/build-scala.log" >&2; exit 1; }
IFS=: read -ra entries <<< "$classpath"
relative=()
for i in "${!entries[@]}"; do
  name=$(printf 'lib/%03d-%s' "$i" "$(basename "${entries[$i]}")")
  cp -r "${entries[$i]}" "$out/$name"
  relative+=("$name")
done
(IFS=:; echo "${relative[*]}") > "$out/classpath"
(cd lang/rust/native && cargo build --locked --release -p dilf4s-jlvm --example gas_ratios)
cp lang/rust/native/target/release/examples/gas_ratios "$out/gas_ratios"
absolute=""
for e in "${relative[@]}"; do absolute+="${absolute:+:}$out/$e"; done
java -Xmx4g -cp "$absolute" xyz.kd5ujc.benchmarks.GasRatios export "$out/all-cases.tsv"
git rev-parse HEAD > "$out/commit"
echo "bundle: $out ($(wc -l < "$out/all-cases.tsv") cases, commit $(cat "$out/commit"))"
