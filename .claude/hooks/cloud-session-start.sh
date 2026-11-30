#!/usr/bin/env bash
# Cloud sessions only: make sure Mathlib's prebuilt cache is unpacked so
# `lake build` in dev/lean does not compile Mathlib. A no-op on local machines.
[ "${CLAUDE_CODE_REMOTE:-}" = "true" ] || exit 0
export PATH="$HOME/.elan/bin:$PATH"
command -v lake >/dev/null || exit 0
cd "${CLAUDE_PROJECT_DIR:-.}/dev/lean" || exit 0
LEAN_NUM_THREADS=4 lake exe cache get >/dev/null 2>&1 || echo "mathlib cache get failed" >&2
exit 0
