#!/usr/bin/env bash
# Replay the targeted mixed FKML check from #114 in a configured Lean checkout.
# Pass any Lake options as script arguments, e.g. --packages=/path/to/packages.json.
set -euo pipefail
cd "$(dirname "$0")/../../../lean"
export LEAN_NUM_THREADS=1
mode=mixed
if [[ ${1:-} == --all-fkml ]]; then
  mode=all
  shift
fi
mapfile -t modules < <(awk -v mode="$mode" '
  /^public import Asymptotics\.Families\.FKML/ {
    if (mode == "all" || $3 ~ /FKML(Multi|Mixed|Fast|Scale|Slow|Shift|Stretch|Both|Pivot)/) print $3
  }' Asymptotics.lean)
if [[ ${#modules[@]} == 0 ]]; then
  echo "No FKML imports found in Asymptotics.lean." >&2
  exit 1
fi
scratch=$(mktemp -d)
echo "Checking ${#modules[@]} modules. Audit files in $scratch"
audit="$scratch/MixedAudit.lean"
{
  printf 'import %s\n' "${modules[@]}"
  echo 'open Asymptotics.FKMLMixed Asymptotics.FKMLRegular'
  printf '#print axioms %s\n' slow_normal_law slow_boundary_atom location_peak \
    fast_shape_limit mixed_held_scale_limit mixed_scale_joint slow_shape_limit
  awk '/^theorem / {
    name = $2
    if (name == "uniform" || name == "on_path") name = "Asymptotics.FKMLMixed.PivotLeft." name
    print "#print axioms " name
  }' Asymptotics/Families/FKML{Shift,Stretch,Both,Pivot}*.lean
  printf '#print axioms %s\n' mixed_global_limit exists_mixed_global_limit mixed_physical_limit
  printf '#check %s\n' pivot_limit exists_pivot_limit pivot_joint_limit
} > "$audit"
lake "$@" build "${modules[@]}" 2>&1 | tee "$scratch/build.log"
lake "$@" env lean "$audit" 2>&1 | tee "$scratch/axioms.log"
awk '
  /depends on axioms:/ {
    count++
    if ($0 !~ /depends on axioms: \[propext, Classical.choice, Quot.sound\]$/) bad++
  }
  END {
    printf "Saw %d axiom reports, %d differing from the recorded set.\n", count, bad
    if (count != 141 || bad) exit 1
  }' "$scratch/axioms.log"
