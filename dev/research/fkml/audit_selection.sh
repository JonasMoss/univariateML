#!/usr/bin/env bash
# Exact prefix uniqueness, single-contact faces and uniform comparisons (#165).
set -euo pipefail
cd "$(dirname "$0")/../../lean"
export LEAN_NUM_THREADS=1
scratch=$(mktemp -d)
echo "FKML selection logs in $scratch"
python3 -B ../research/fkml/selection_checks.py > "$scratch/Selection.lean"
mapfile -t targets < <(awk '/^import Asymptotics\./ {print $2}' "$scratch/Selection.lean")
lake "$@" build "${targets[@]}" > "$scratch/build.log" 2>&1 || {
  grep -A10 '^error:' "$scratch/build.log"
  exit 1
}
tail -1 "$scratch/build.log"
lake "$@" env lean "$scratch/Selection.lean" 2>&1 | tee "$scratch/cases.log"
python3 - "$scratch/cases.log" <<'PY'
from pathlib import Path
import re
import sys

expected = {f"shape_{kind}_{bits}" for kind in ("lower", "gain") for bits in ("0010", "0001")}
for i in range(1, 16):
    bits = f"{i:04b}"
    expected.add(f"unique_{bits}")
    expected.add(("interval_" if bits.startswith("10") else "uniform_") + bits)
    if bits.startswith("01"):
        expected.add(f"centered_{bits}")
    if i >= 4 and i & 2:
        expected.add(f"coordinate_contact_{bits}")
    if i >= 4 and i & 1:
        expected.add(f"coordinate_opposite_{bits}")
    for side in ("left", "right"):
        if i & 1:
            expected.add(f"mixed_critical_{side}_{bits}")
            expected.add(f"mixed_fractional_{side}_{bits}")
        if i & (2 if side == "left" else 1):
            expected.add(f"regular_single_{side}_{bits}")
        if i & 3 == 3:
            expected.add(f"regular_pair_{side}_{bits}")
            expected.add(f"regular_joint_{bits}")
        if i >= 4 and i & 2:
            expected.add(f"moving_upper_{side}_{bits}")
        if i >= 4 and i & 1:
            expected.add(f"moving_lower_{side}_{bits}")
        if i >= 4 and i & 3 == 3:
            expected.add(f"moving_joint_{side}_{bits}")
        if i in (1, 3):
            expected.add(f"lower_{side}_{bits}")
        if i in (5, 9):
            expected.add(f"shift_{side}_{bits}")
        if i in (6, 10):
            expected.add(f"linked_critical_{side}_{bits}")
            expected.add(f"linked_fractional_{side}_{bits}")
        if i in (7, 11, 14, 15):
            expected.add(f"fast_face_{side}_{bits}")
        if i >= 4 and i & 2:
            expected.add(f"clearance_{side}_{bits}")
            expected.add(f"leading_{side}_{bits}")
log = Path(sys.argv[1]).read_text()
reports = re.findall(r"'SelectionChecks\.(\w+)' depends on axioms:\s*\[([^]]*)\]", log)
names = {name for name, _ in reports}
if names != expected or len(reports) != len(expected):
    raise SystemExit(f"Unexpected coverage. Missing {expected - names}, extra {names - expected}")
for name, axioms in reports:
    if set(axioms.replace(",", " ").split()) - {"propext", "Classical.choice", "Quot.sound"}:
        raise SystemExit(f"{name} depends on {axioms}")
print(f"{len(names)} distinct selection applications passed")
PY
{
  printf 'import %s\n' "${targets[@]}"
  sed -n '/^import Lean$/,$p' AsymptoticsAudit.lean
} > "$scratch/SelectionAudit.lean"
lake "$@" env lean "$scratch/SelectionAudit.lean" 2>&1 | tee "$scratch/axioms.log"
grep -Eq 'modules [1-9][0-9]*, theorems [1-9][0-9]*, bad 0$' "$scratch/axioms.log"
