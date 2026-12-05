#!/usr/bin/env bash
# Isolated unique/intersect measurements of one shape on this machine, both operations and both backends, one job
# (job.sh) each; see README.md. HEAP sets the JVM heap in GiB (default 4, the reference configuration).
set -euo pipefail
root=$(cd "$(dirname "$0")/../.." && pwd)
out=$(realpath -m "${1:?usage: tools/gas/dedup.sh OUT KIND COUNT [ORDER] [ROUNDS] [PROCESSES]}")
kind=${2:?int, short or prefix}
count=${3:?number of input values}
order=${4:-permuted}
rounds=${5:-101}
processes=${6:-3}
heap=${HEAP:-4}
"$root/tools/gas/bundle.sh" "$out/bundle"
for op in unique intersect; do
  for backend in jvm rust; do
    "$root/tools/gas/job.sh" "$out/bundle" "$out/jobs/$op-$backend" measure "$backend" "dedup:$kind:$count:$order:$op" \
      "$rounds" "$processes" "$heap"
  done
done
python3 "$root/tools/gas/campaign.py" "$out/jobs" > "$out/campaign.tsv"
