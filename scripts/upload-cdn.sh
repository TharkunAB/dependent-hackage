#!/usr/bin/env bash
set -euo pipefail

# Upload _repo/ to a static file host via rsync or AWS S3 compatible storage.
# Set CDN_RSYNC_TARGET (for example, deploy@cdn.tharkun.se:/var/www/dependent-head.hackage/)
# or CDN_S3_URI (for example, s3://cdn.tharkun.se/dependent-head.hackage/).

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
REPO_DIR="${1:-${ROOT_DIR}/_repo}"

if [[ ! -f "${REPO_DIR}/01-index.tar.gz" ]]; then
  echo "Error: ${REPO_DIR}/01-index.tar.gz does not exist. Run scripts/build-repo.sh first." >&2
  exit 1
fi

if [[ -n "${CDN_RSYNC_TARGET:-}" ]]; then
  rsync -avz --delete "${REPO_DIR}/" "${CDN_RSYNC_TARGET}"
elif [[ -n "${CDN_S3_URI:-}" ]]; then
  aws s3 sync --delete "${REPO_DIR}/" "${CDN_S3_URI}"
else
  echo "Set CDN_RSYNC_TARGET or CDN_S3_URI before running upload-cdn.sh." >&2
  exit 1
fi
