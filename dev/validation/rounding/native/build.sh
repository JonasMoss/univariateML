#!/bin/sh
set -eu
cd "$(dirname "$0")"
output=${1:-/tmp/profile32}
if [ "$#" -gt 0 ]; then shift; fi
exec "${CXX:-g++}" "$@" -std=c++17 -O3 -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem "${BOOST_INCLUDE:-/usr/include}" bench.cpp -o "$output"
