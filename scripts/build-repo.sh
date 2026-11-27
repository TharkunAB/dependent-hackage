#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

if command -v uv >/dev/null 2>&1; then
  exec uv run scripts/publish-all.py "$@"
else
  exec python3 scripts/publish-all.py "$@"
fi
