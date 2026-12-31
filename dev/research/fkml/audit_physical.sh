#!/usr/bin/env bash
# Replay the fixed-truth FKML checks from #142. Pass Lake options as arguments.
set -euo pipefail
cd "$(dirname "$0")/../../lean"
export LEAN_NUM_THREADS=1
scratch=$(mktemp -d)
echo "FKML physical limit logs in $scratch"
python3 -B ../research/fkml/physical_limits.py > "$scratch/Physical.lean"
# Include the mixed report and the other consumers of the shared FKML bounds.
mapfile -t targets < <(awk '/^import Asymptotics\./ {print $2}' "$scratch/Physical.lean")
targets+=(Asymptotics.Families.FKML{MultiReport,BothLimit,PivotLimit,ScaleUnboundedJoint})
targets+=(Asymptotics.Families.FKML{ShiftLimit,StretchLimit,TransitionFixed,TransitionLinked})
lake "$@" build "${targets[@]}" > "$scratch/build.log" 2>&1 || {
  grep -A12 '^error:' "$scratch/build.log"
  exit 1
}
tail -1 "$scratch/build.log"
lake "$@" env lean "$scratch/Physical.lean" 2>&1 | tee "$scratch/cases.log"
python3 - "$scratch/cases.log" <<'PY'
from itertools import product
from pathlib import Path
import re
import sys

expected = {
    f"{regime}_{side}_{bits:04b}"
    for regime, side, bits in product(("RC", "CC", "CF", "RE", "CE", "FE"),
                                      ("left", "right"), range(1, 16))
    if regime != "CC" or side != "right"
}
log = Path(sys.argv[1]).read_text()
reports = re.findall(r"'PhysicalChecks\.(\w+)' depends on axioms:\s*\[([^]]*)\]", log)
names = {name for name, _ in reports}
if names != expected or len(reports) != len(expected):
    raise SystemExit(f"Unexpected coverage. Missing {expected - names}, extra {names - expected}")
for name, axioms in reports:
    if set(axioms.replace(",", " ").split()) - {"propext", "Classical.choice", "Quot.sound"}:
        raise SystemExit(f"{name} depends on {axioms}")
print(f"{len(names)} distinct physical limit applications passed")
PY
{
  printf 'import %s\n' "${targets[@]}"
  sed -n '/^import Lean$/,$p' AsymptoticsAudit.lean
} > "$scratch/PhysicalAudit.lean"
lake "$@" env lean "$scratch/PhysicalAudit.lean" 2>&1 | tee "$scratch/axioms.log"
grep -Eq 'modules [1-9][0-9]*, theorems [1-9][0-9]*, bad 0$' "$scratch/axioms.log"
