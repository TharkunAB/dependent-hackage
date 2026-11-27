#!/usr/bin/env bash
set -euo pipefail

usage() {
  cat <<'EOF'
Usage:
  scripts/subtree-helper.sh add  <name> <upstream-git-url> <ref>
  scripts/subtree-helper.sh pull <name> <upstream-git-url> <ref>

Manage ecosystem package forks under subtrees/<name> with git subtree.
EOF
}

if [[ $# -lt 4 ]]; then
  usage >&2
  exit 1
fi

ACTION="$1"
NAME="$2"
URL="$3"
REF="$4"

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

case "$ACTION" in
  add)
    git subtree add --prefix="subtrees/${NAME}" "$URL" "$REF" --squash
    ;;
  pull)
    git subtree pull --prefix="subtrees/${NAME}" "$URL" "$REF" --squash
    ;;
  *)
    usage >&2
    exit 1
    ;;
esac
