#!/usr/bin/env bash
# Setup script for the Claude Code cloud environment (paste into the
# environment settings at claude.ai/code). The environment snapshots the
# result, so this runs once, not per session.
set -euo pipefail

# C++ core: compiler, CMake, Boost headers, ccache, just. Python for truth tables.
(
  sudo apt-get update -qq
  sudo DEBIAN_FRONTEND=noninteractive apt-get install -y -qq \
    build-essential cmake ccache libboost-dev just python3-mpmath >/dev/null \
  || sudo DEBIAN_FRONTEND=noninteractive apt-get install -y -qq \
    build-essential cmake ccache libboost-dev python3-mpmath >/dev/null
  command -v just >/dev/null || curl -fsSL https://just.systems/install.sh \
    | sudo bash -s -- --to /usr/local/bin
) &
apt_pid=$!

# Lean: elan plus the toolchain pinned in dev/lean/lean-toolchain (v4.36.0).
curl -fsSL https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh \
  | sh -s -- -y --default-toolchain none
export PATH="$HOME/.elan/bin:$PATH"
elan toolchain install leanprover/lean4:v4.36.0
echo 'export PATH="$HOME/.elan/bin:$PATH"' >> ~/.bashrc

# Prefetch Mathlib's compiled cache into ~/.cache/mathlib when the repo is
# already checked out; the SessionStart hook unpacks it otherwise.
if [ -f dev/lean/lakefile.toml ]; then
  (cd dev/lean && lake exe cache get) || true
fi

wait "$apt_pid"
