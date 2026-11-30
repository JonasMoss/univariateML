#!/usr/bin/env bash
# TASK-599 checks of the reviewed and wired Taylor certificate. Run from the
# worktree root. Builds into build/scratch/wired-check; writes *-wired-* files here.
set -euo pipefail
root=$PWD
here="$root/dev/research/evaluations/2026-11-29-binom-fastcert-data"
review="$root/dev/research/evaluations/2026-11-30-binom-fastcert-review-data"
scratch="$root/build/scratch/wired-check"
export TMPDIR="$root/build/tmp" JUST_TEMPDIR="$root/build/tmp" XDG_RUNTIME_DIR="$root/build/tmp"
mkdir -p "$TMPDIR" "$scratch/cert" "$scratch/fit"
boost=$(/tmp/umvl-cpu/run Rscript -e 'cat(system.file("include", package="BH"))')
/tmp/umvl-cpu/run4 bash -euo pipefail -c '
  root=$1 here=$2 review=$3 scratch=$4 boost=$5
  for mode in native double; do
    flags=""; [[ $mode == double ]] && flags=-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS
    for t in "$here/bench" "$here/stress" "$here/audit" "$here/limits" "$here/wired_fit" \
             "$review/probe" "$review/enclosure_counterexample"; do
      g++ -std=c++17 -O2 $flags -I"$root/univariateML-cpp/include" -I"$boost" "$t.cpp" \
        -o "$scratch/$(basename $t)-$mode" &
    done
    wait
  done' _ "$root" "$here" "$review" "$scratch" "$boost"
for mode in native double; do
  "$scratch/enclosure_counterexample-$mode" > "$scratch/counterexample-$mode.txt" && exit 1 || true
  cat "$scratch/counterexample-$mode.txt"
  /tmp/umvl-cpu/run nice -n 10 "$scratch/bench-$mode" 400000 < "$here/bench-cases.txt" > "$here/bench-wired-$mode.txt"
  cat "$here/stress-cases.txt" "$here/hard-cases.txt" |
    /tmp/umvl-cpu/run nice -n 10 "$scratch/stress-$mode" > "$here/stress-wired-$mode.txt"
  /tmp/umvl-cpu/run "$scratch/limits-$mode" < "$here/limits-cases.txt" > "$here/limits-wired-$mode.txt"
  /tmp/umvl-cpu/run "$scratch/audit-$mode" < "$here/audit-cases.txt" > "$scratch/audit-$mode.txt"
  /tmp/umvl-cpu/run nice -n 10 python3 -B "$here/audit.py" "$scratch/audit-$mode.txt" \
    "$here/audit-cases.txt" > "$here/audit-wired-$mode-summary.txt"
done
python3 -B "$here/wired_compare.py" > "$here/wired-compare.txt"
# The review's panels: the Taylor certificate itself (cert) and the wired fitter (fit).
/tmp/umvl-cpu/run python3 -B "$review/review.py" generate "$scratch/cert" > /dev/null
cp "$scratch/cert/cases.txt" "$scratch/cert/published-expectations.txt" "$scratch/fit/"
for mode in native double; do
  /tmp/umvl-cpu/run nice -n 10 "$scratch/probe-$mode" cert < "$scratch/cert/cases.txt" > "$scratch/cert/cert-$mode.txt"
  /tmp/umvl-cpu/run nice -n 10 "$scratch/wired_fit-$mode" < "$scratch/cert/cases.txt" > "$scratch/fit/cert-$mode.txt"
  /tmp/umvl-cpu/run nice -n 10 "$scratch/probe-$mode" fit < "$scratch/cert/fit-cases.txt" > "$scratch/cert/fit-$mode.txt"
done
/tmp/umvl-cpu/run nice -n 10 python3 -B "$review/review.py" fit_checks "$scratch/cert" > "$here/panels-wired-fit-checks.txt"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$review/review.py" solve "$scratch/cert" > "$scratch/solve-cert.json" || echo "reference mismatch (cert)"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$review/review.py" solve "$scratch/fit" > "$scratch/solve-fit.json" || echo "reference mismatch (fit)"
python3 -B "$here/wired_panels.py" "$scratch" "$here/panels-wired.json"
