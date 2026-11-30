#!/usr/bin/env bash
# Run from the review worktree root. All generated files stay under build/.
set -euo pipefail
root=$PWD
data="$root/dev/research/evaluations/2026-11-30-binom-fastcert-review-data"
original="$root/dev/research/evaluations/2026-11-29-binom-fastcert-data"
scratch="${1:-$root/build/scratch/fastcert-replay}"
scratch=$(realpath -m "$scratch")
case "$scratch" in "$root"/build/*) ;; *) echo "Use a scratch directory under build/" >&2; exit 2;; esac
export TMPDIR="$root/build/tmp" JUST_TEMPDIR="$root/build/tmp" XDG_RUNTIME_DIR="$root/build/tmp"
mkdir -p "$TMPDIR" "$scratch/wired"

git archive 22cf0266 univariateML-cpp | tar -x -C "$scratch/wired"
(
  cd "$scratch/wired"
  patch -p1 < "$original/wire-taylor-certificate.patch"
  python3 - <<'PY'
from pathlib import Path
p = Path("univariateML-cpp/tests/CMakeLists.txt")
s = p.read_text()
lines = 'list(FILTER DISTRIBUTION_TEST_SOURCES INCLUDE REGEX "/binom/test[.]cpp$")\nset(MODIFIER_TEST_SOURCES "")\n'
p.write_text(s.replace("add_executable(distribution_tests", lines+"add_executable(distribution_tests", 1))
PY
)
boost_inc=$(/tmp/umvl-cpu/run Rscript -e 'cat(system.file("include", package="BH"))')
/tmp/umvl-cpu/run python3 -B "$data/review.py" generate "$scratch" > "$scratch/probability-roots.txt"
/tmp/umvl-cpu/run4 bash -euo pipefail -c '
    scratch=$1 data=$2 original=$3 boost_inc=$4
    for mode in native double; do
      flags=()
      if [[ "$mode" == double ]]; then flags+=(-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS); fi
      cmake -S "$scratch/wired/univariateML-cpp" -B "$scratch/wired/build/$mode" \
        -DCPPUNIV_TEST_OPTIMIZE=ON -DCMAKE_CXX_COMPILER_LAUNCHER=ccache \
        -DBoost_INCLUDE_DIR="$boost_inc" "-DCMAKE_CXX_FLAGS=${flags[*]}"
      cmake --build "$scratch/wired/build/$mode" --target distribution_tests \
        -j "${CMAKE_BUILD_PARALLEL_LEVEL:-4}"
      status=0
      (cd "$scratch/wired/univariateML-cpp/tests" && "$scratch/wired/build/$mode/tests/distribution_tests") \
        > "$scratch/patched-$mode.txt" 2>&1 || status=$?
      [[ "$status" == 1 ]]
      rg -q "53.*50 passed.*3 failed" "$scratch/patched-$mode.txt"

      g++ -std=c++17 -O2 "${flags[@]}" -IunivariateML-cpp/include -I"$boost_inc" \
        "$original/audit.cpp" -o "$scratch/original-audit-$mode"
      "$scratch/original-audit-$mode" < "$original/audit-cases.txt" > "$scratch/original-$mode.txt"

      g++ -std=c++17 -O2 "${flags[@]}" -IunivariateML-cpp/include -I"$boost_inc" \
        "$data/enclosure_counterexample.cpp" -o "$scratch/counterexample-$mode"
      "$scratch/counterexample-$mode" > "$scratch/counterexample-$mode.txt"

      g++ -std=c++17 -O2 "${flags[@]}" -I"$scratch/wired/univariateML-cpp/include" -I"$boost_inc" \
        "$data/probe.cpp" -o "$scratch/probe-$mode"
      "$scratch/probe-$mode" cert < "$scratch/cases.txt" > "$scratch/cert-$mode.txt"
      "$scratch/probe-$mode" audit < "$scratch/bounds-cases.txt" > "$scratch/audit-$mode.txt"
      "$scratch/probe-$mode" fit < "$scratch/fit-cases.txt" > "$scratch/fit-$mode.txt"
    done
' _ "$scratch" "$data" "$original" "$boost_inc"
/tmp/umvl-cpu/run bash -euo pipefail -c '
    scratch=$1 data=$2 original=$3
    for mode in native double; do
      python3 -B "$original/audit.py" "$scratch/original-$mode.txt" "$original/audit-cases.txt" \
        > "$scratch/original-audit-$mode-summary.txt"
    done
    python3 -B "$data/review.py" identities > "$scratch/identities.txt"
    python3 -B "$data/review.py" cost_examples > "$scratch/cost-examples.txt"
    python3 -B "$data/adjacent_ties.py" > "$scratch/adjacent-ties.json"
    for check in solve bounds fit_checks; do
      python3 -B "$data/review.py" "$check" "$scratch" > "$scratch/$check.txt"
    done
' _ "$scratch" "$data" "$original"
