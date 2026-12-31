#!/usr/bin/env bash
# Regular, critical, mixed and contact contrasts and linked inversion in physical units (#164).
set -euo pipefail
cd "$(dirname "$0")/../../lean"
export LEAN_NUM_THREADS=1
scratch=$(mktemp -d)
echo "FKML gain logs in $scratch"
python3 -B ../research/fkml/gain_checks.py > "$scratch/Gain.lean"
mapfile -t targets < <(awk '/^import Asymptotics\./ {print $2}' "$scratch/Gain.lean")
lake "$@" build "${targets[@]}" > "$scratch/build.log" 2>&1 || {
  grep -A10 '^error:' "$scratch/build.log"
  exit 1
}
tail -1 "$scratch/build.log"
lake "$@" env lean "$scratch/Gain.lean" 2>&1 | tee "$scratch/cases.log"
python3 - "$scratch/cases.log" <<'PY'
from pathlib import Path
import re
import sys

expected = {f"{pair}_{i:04b}" for pair in ("ratio", "cr", "rc", "fr", "rf") for i in range(15)}
expected.update(f"{param}{suffix}_{order}"
                for param in ("location", "scale") for suffix in ("", "_mirror")
                for order in ("lt", "gt", "eq"))
expected.update(f"{pair}_{i:04b}" for pair in ("cc", "cf", "fc") for i in range(1, 15))
expected.update(f"contact_{kind}_{side}" for kind in ("gain", "zero", "location", "scale", "shared") for side in ("left", "right"))
expected.update(f"{pair}{suffix}_{i:04b}" for pair in ("er", "re", "ec", "ce", "ef", "fe")
                for suffix in ("", "_ratio") for i in range(16))
expected.update(f"window_{side}_{i:04b}" for side in ("left", "right") for i in range(16))
log = Path(sys.argv[1]).read_text()
reports = re.findall(r"'GainChecks\.(\w+)' depends on axioms:\s*\[([^]]*)\]", log)
names = {name for name, _ in reports}
if names != expected or len(reports) != len(expected):
    raise SystemExit(f"Unexpected coverage. Missing {expected - names}, extra {names - expected}")
for name, axioms in reports:
    if set(axioms.replace(",", " ").split()) - {"propext", "Classical.choice", "Quot.sound"}:
        raise SystemExit(f"{name} depends on {axioms}")
print(f"{len(names)} distinct gain applications passed")
PY
{
  printf 'import %s\n' "${targets[@]}"
  sed -n '/^import Lean$/,$p' AsymptoticsAudit.lean
} > "$scratch/GainAudit.lean"
lake "$@" env lean "$scratch/GainAudit.lean" 2>&1 | tee "$scratch/axioms.log"
grep -Eq 'modules [1-9][0-9]*, theorems [1-9][0-9]*, bad 0$' "$scratch/axioms.log"
