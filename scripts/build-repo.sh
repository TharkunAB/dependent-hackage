#!/usr/bin/env bash
# Build _repo/ using scripts/PublishAll.hs.
#
# Usage:
#   ./scripts/build-repo.sh [--haddock | --no-haddock] [--with-ghc PATH] [--validate-only] [...]
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

RUNGHC_BIN="${RUNGHC_BIN:-$(command -v runghc || echo "$HOME/.ghcup/bin/runghc")}"
exec "$RUNGHC_BIN" \
  --ghc-arg=-package-env=- \
  --ghc-arg=-Wall \
  --ghc-arg=-package=base \
  --ghc-arg=-package=bytestring \
  --ghc-arg=-package=containers \
  --ghc-arg=-package=directory \
  --ghc-arg=-package=filepath \
  --ghc-arg=-package=process \
  --ghc-arg=-package=time \
  --ghc-arg=-package=unix \
  scripts/PublishAll.hs "$@"
