#!/usr/bin/env bash
# Build and publish dependent-hackage (_repo/) to Cloudflare R2 in TUF-safe order.
#
# Usage:
#   ./release.sh [--no-build] [--force] [--dry-run]
set -euo pipefail

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)

CF_BIN="${CF_BIN:-$(command -v cf || echo "$HOME/.npm-global/bin/cf")}"
REPO_DIR="${DEPENDENT_HACKAGE_REPO_DIR:-$SCRIPT_DIR/_repo}"
BUCKET="${DEPENDENT_HACKAGE_R2_BUCKET:-tharkun-cdn}"
CDN_BASE="${DEPENDENT_HACKAGE_CDN_BASE:-https://cdn.tharkun.se}"
KEY_PREFIX="${DEPENDENT_HACKAGE_R2_PREFIX:-dependent-hackage}"
CF_ZONE="${DEPENDENT_HACKAGE_CF_ZONE:-tharkun.se}"

RUN_BUILD=1
FORCE=0
DRY_RUN=0

for arg in "$@"; do
  case "$arg" in
    --no-build) RUN_BUILD=0 ;;
    --force)    FORCE=1 ;;
    --dry-run)  DRY_RUN=1 ;;
    -h|--help)
      sed -n '2,5p' "$0" | sed 's/^# \{0,1\}//'
      exit 0
      ;;
    *)
      echo "ERROR: unknown option: $arg" >&2
      exit 2
      ;;
  esac
done

if [[ ! -x "$CF_BIN" ]]; then
  echo "ERROR: cf CLI not found at $CF_BIN" >&2
  exit 1
fi

if [[ "$RUN_BUILD" -eq 1 ]]; then
  if [[ "$DRY_RUN" -eq 1 ]]; then
    echo "[dry-run] $SCRIPT_DIR/scripts/build-repo.sh"
  else
    "$SCRIPT_DIR/scripts/build-repo.sh"
  fi
fi

if [[ ! -f "${REPO_DIR}/01-index.tar.gz" ]]; then
  echo "ERROR: ${REPO_DIR}/01-index.tar.gz does not exist. Run ./scripts/build-repo.sh first." >&2
  exit 1
fi

upload_one() {
  local rel="$1"
  local mime="$2"
  local key="${KEY_PREFIX}/${rel}"
  local file="${REPO_DIR}/${rel}"
  if [[ "$DRY_RUN" -eq 1 ]]; then
    echo "[dry-run] $CF_BIN r2 objects put \"$key\" --bucket-name \"$BUCKET\" --file \"$file\" --content-type \"$mime\""
  else
    echo "Uploading r2://${BUCKET}/${key}..."
    "$CF_BIN" -q r2 objects put "$key" \
      --bucket-name "$BUCKET" \
      --file "$file" \
      --content-type "$mime"
  fi
}

purge_urls=()

# 1. Upload package tarballs first. Skip unchanged tarballs unless --force is set.
while IFS= read -r -d '' f; do
  rel="${f#"${REPO_DIR}/"}"
  public_url="${CDN_BASE%/}/${KEY_PREFIX}/${rel}"
  local_size=$(stat -c '%s' "$f")
  if [[ "$FORCE" -eq 0 ]] && remote_headers=$(curl -fsSI "$public_url" 2>/dev/null); then
    remote_size=$(awk 'tolower($1) == "content-length:" { gsub("\r", "", $2); print $2 }' <<<"$remote_headers" | tail -n 1)
    if [[ "$remote_size" == "$local_size" ]]; then
      echo "Skipping unchanged tarball $public_url (${local_size} bytes; pass --force to overwrite)."
      continue
    fi
  fi
  upload_one "$rel" "application/gzip"
  purge_urls+=("$public_url")
done < <(find "${REPO_DIR}/package" -type f -name '*.tar.gz' -print0 | sort -z)

# 2. Upload the Cabal package index before TUF metadata.
upload_one "01-index.tar.gz" "application/gzip"
purge_urls+=("${CDN_BASE%/}/${KEY_PREFIX}/01-index.tar.gz")

# 3. Upload TUF metadata last, with timestamp.json strictly last.
for meta in mirrors.json root.json snapshot.json timestamp.json; do
  if [[ -f "${REPO_DIR}/${meta}" ]]; then
    upload_one "$meta" "application/json"
    purge_urls+=("${CDN_BASE%/}/${KEY_PREFIX}/${meta}")
  fi
done

# 4. Purge Cloudflare edge cache (up to 25 URLs per call), then verify HTTP 200.
batch_size=25
total_urls=${#purge_urls[@]}
for ((i = 0; i < total_urls; i += batch_size)); do
  chunk=("${purge_urls[@]:i:batch_size}")
  json_files=$(printf '"%s",' "${chunk[@]}")
  json_files="[${json_files%,}]"
  purge_body="{\"files\":${json_files}}"
  if [[ "$DRY_RUN" -eq 1 ]]; then
    echo "[dry-run] $CF_BIN cache purge --zone \"$CF_ZONE\" --force --body '$purge_body'"
  else
    echo "Purging Cloudflare cache on zone ${CF_ZONE} (${#chunk[@]} URLs)..."
    "$CF_BIN" -q cache purge --zone "$CF_ZONE" --force --body "$purge_body" >/dev/null
  fi
done

if [[ "$DRY_RUN" -eq 0 ]]; then
  echo "Verifying HTTPS reachability at ${CDN_BASE%/}/${KEY_PREFIX}/..."
  for check_rel in root.json timestamp.json 01-index.tar.gz; do
    check_url="${CDN_BASE%/}/${KEY_PREFIX}/${check_rel}"
    headers=$(curl -fsSI "$check_url")
    echo "  $check_url -> $(head -n 1 <<<"$headers" | tr -d '\r')"
  done
fi
