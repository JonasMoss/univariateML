#!/usr/bin/env bash
# Compare identical source packages with two installed univariateML builds.
# See dev/roadmap/2026-11-23-revdep-and-package-name.md (#128).
set -euo pipefail
if (( $# < 4 )); then
  echo "usage: $0 baseline-library candidate-library new-output-dir package_version.tar.gz ..." >&2
  exit 2
fi
baseline=$(cd "$1" && pwd -P)
candidate=$(cd "$2" && pwd -P)
mkdir "$3"
out=$(cd "$3" && pwd -P)
shift 3

# All other dependencies are shared. Check resolution in a fresh R process
# before testing each build, so the candidate cannot silently fall back.
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export _R_CHECK_FORCE_SUGGESTS_=false
unset NOT_CRAN R_TESTS UMVL_DISTRIBUTIONS_DIR UMVL_DOSSIER_DIR UMVL_TEST_TIER
shared=${R_LIBS:-}
select_build() {
  export R_LIBS="$1${shared:+:$shared}"
  Rscript -e '
    path <- normalizePath(file.path(commandArgs(TRUE)[1L], "univariateML"), mustWork = TRUE)
    stopifnot(identical(normalizePath(find.package("univariateML")), path))
    cat(as.character(packageVersion("univariateML")))
  ' "$1"
}
old=$(select_build "$baseline")
new=$(select_build "$candidate")
if [[ "$old" == "$new" ]]; then
  echo "The two installed versions are identical ($old)." >&2
  exit 2
fi
printf 'Source\tVersion\tExit\tResult\n' | tee "$out/results.tsv"
failed=0
for archive in "$@"; do
  src=$(cd "$(dirname "$archive")" && pwd -P)/$(basename "$archive")
  test -f "$src"
  file=$(basename "$src")
  name=${file%%_*}
  [[ "$file" == *_*.tar.gz && "$name" =~ ^[A-Za-z][A-Za-z0-9.]*$ ]]
  for build in baseline candidate; do
    if [[ "$build" == baseline ]]; then
      version=$old
    else
      version=$new
    fi
    dir="$out/$build/$name"
    mkdir -p "$out/$build"
    mkdir "$dir"
    export R_LIBS="${!build}${shared:+:$shared}"
    rc=0
    (cd "$dir" && R CMD check --no-manual "$src") > "$dir/output.log" 2>&1 || rc=$?
    log="$dir/$name.Rcheck/00check.log"
    result=$(sed -n 's/^Status: //p' "$log" 2>/dev/null || true)
    if [[ -z "$result" ]]; then
      result="Incomplete check"
      failed=1
    elif (( rc )); then
      failed=1
    fi
    printf '%s\t%s\t%d\t%s\n' "$file" "$version" "$rc" "$result" | tee -a "$out/results.tsv"
  done
done
exit "$failed"
