#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
export TMPDIR="$PWD/build/tmp" JUST_TEMPDIR="$PWD/build/tmp" XDG_RUNTIME_DIR="$PWD/build/tmp"
mkdir -p "$TMPDIR" build/js
source "${EMSDK:-$HOME/emsdk}/emsdk_env.sh" >/dev/null
export EM_CACHE="$PWD/build/em-cache" EMCC_CORES="${EMCC_CORES:-4}"
python3 bindings/js/generate.py ${JS_FAMILIES:+--families "$JS_FAMILIES"}
# Distribution packages of BH may ship no headers (Debian, Ubuntu).
boost=${BOOST_INCLUDE_DIR:-$(Rscript -e 'cat(system.file("include", package="BH"))')}
test -f "$boost/boost/version.hpp" || { echo "No Boost headers in '$boost'; set BOOST_INCLUDE_DIR" >&2; exit 1; }
affinity=()
if command -v taskset >/dev/null; then
  js_build_cpus=$(python3 -c 'import os; print(",".join(map(str, sorted(os.sched_getaffinity(0))[:4])))')
  affinity=(taskset -c "$js_build_cpus")
fi
# Nested certificate fits with inline maximizer sets can exceed the default
# 64 KiB stack. Check stack adjustments before they can overwrite static data.
"${affinity[@]}" em++ bindings/js/bindings.cpp -std=c++17 "-${1:-O2}" -Ibindings -Ibuild/js -IunivariateML-cpp/include -I"$boost" --bind -sMODULARIZE -sEXPORT_ES6 -sALLOW_MEMORY_GROWTH -sSTACK_SIZE=262144 -sSTACK_OVERFLOW_CHECK=2 -sENVIRONMENT=web,node --emit-tsd "${2:-univariateML}.d.ts" "${@:3}" -o "build/js/${2:-univariateML}.mjs"
# Native reference for Node covariance parity checks (same source estimates).
mkdir -p build/scratch
c++ -std=c++17 -O2 -IunivariateML-cpp/include -I"$boost" bindings/js/validation/vcov-native.cpp -o build/scratch/vcov-native
