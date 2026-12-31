#!/usr/bin/env bash
# Rerun the study. Rewrites the CSV files here and prints the summary tables.
# Usage: run.sh [library containing univariateML]
# Without the argument the check of this repository's own fits is skipped.
set -euo pipefail
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 LC_ALL=C.UTF-8 PYTHONDONTWRITEBYTECODE=1
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
python3 "$here/samples.py" "$work/samples.csv"
Rscript "$here/fit_r.R" "$work/samples.csv" "$work/r.csv"
python3 "$here/fit_scipy.py" "$work/samples.csv" "$work/scipy.csv"
fits=("$work/r.csv" "$work/scipy.csv")
if [ $# -gt 0 ]; then
  Rscript "$here/fit_univariateML.R" "$work/samples.csv" "$work/uml.csv" "$1"
  fits+=("$work/uml.csv")
fi
python3 "$here/classify.py" "$work/samples.csv" "${fits[@]}" "$here"
