#!/usr/bin/env bash
# Setup script for cloud agents. Paste it (or `bash dev/cloud/setup.sh`) into
#   - Claude Code: environment settings at claude.ai/code
#   - Codex Cloud: chatgpt.com/codex -> Settings -> Environments -> setup script
# Both snapshot the result, so this runs once per environment, not per task.
# Runs from the repository root with internet access.
set -euo pipefail
cd "$(git rev-parse --show-toplevel 2>/dev/null || pwd)"
SUDO=""; [ "$(id -u)" = 0 ] || SUDO="sudo"

# C++ core: compiler, CMake, Boost headers, ccache, just. Python for truth tables.
(
  $SUDO apt-get update -qq
  $SUDO env DEBIAN_FRONTEND=noninteractive apt-get install -y -qq \
    build-essential cmake ccache libboost-dev just python3-mpmath >/dev/null \
  || $SUDO env DEBIAN_FRONTEND=noninteractive apt-get install -y -qq \
    build-essential cmake ccache libboost-dev python3-mpmath >/dev/null
  command -v just >/dev/null || curl -fsSL https://just.systems/install.sh \
    | $SUDO bash -s -- --to /usr/local/bin
) &
apt_pid=$!

# Lean: elan plus the toolchain pinned in dev/lean/lean-toolchain (v4.36.0).
curl -fsSL https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh \
  | sh -s -- -y --default-toolchain none
export PATH="$HOME/.elan/bin:$PATH"
elan toolchain install leanprover/lean4:v4.36.0
echo 'export PATH="$HOME/.elan/bin:$PATH"' >> ~/.bashrc

# Fetch and unpack Mathlib's prebuilt cache now: Codex tasks have no internet
# by default and do not run Claude hooks. Claude's SessionStart hook repeats it.
if [ -f dev/lean/lakefile.toml ]; then
  (cd dev/lean && lake exe cache get) || true
fi

wait "$apt_pid"
