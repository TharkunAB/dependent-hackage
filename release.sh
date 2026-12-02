#!/usr/bin/env bash
# Build and publish dependent-hackage (_repo/) to Cloudflare R2 in TUF-safe order,
# then garbage-collect orphaned package tarballs and stale Haddock files in R2.
#
# Usage:
#   ./release.sh [--no-build] [--haddock | --no-haddock] [--with-ghc PATH] [--force] [--no-gc] [--dry-run] [--legacy-cdn]
set -euo pipefail

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)

CF_BIN="${CF_BIN:-$(command -v cf || echo "$HOME/.npm-global/bin/cf")}"
REPO_DIR="${DEPENDENT_HACKAGE_REPO_DIR:-$SCRIPT_DIR/_repo}"
BUCKET="${DEPENDENT_HACKAGE_R2_BUCKET:-dh-hackage}"
CDN_BASE="${DEPENDENT_HACKAGE_CDN_BASE:-https://dh-hackage.tharkun.se}"
KEY_PREFIX="${DEPENDENT_HACKAGE_R2_PREFIX-}"
CF_ZONE="${DEPENDENT_HACKAGE_CF_ZONE:-tharkun.se}"

CACHE_IMMUTABLE="public, max-age=31536000, immutable"
CACHE_MUTABLE="public, max-age=300"

RUN_BUILD=1
RUN_HADDOCK=1
RUN_GC=1
WITH_GHC=""
STORE_DIR=""
FORCE=0
DRY_RUN=0

while [[ $# -gt 0 ]]; do
  case "$1" in
    --no-build)    RUN_BUILD=0; shift ;;
    --haddock)     RUN_HADDOCK=1; shift ;;
    --no-haddock)  RUN_HADDOCK=0; shift ;;
    --no-gc)       RUN_GC=0; shift ;;
    --with-ghc)
      if [[ $# -lt 2 ]]; then
        echo "ERROR: --with-ghc requires a PATH argument" >&2
        exit 2
      fi
      WITH_GHC="$2"
      shift 2
      ;;
    --with-ghc=*)
      WITH_GHC="${1#--with-ghc=}"
      shift
      ;;
    --store-dir)
      if [[ $# -lt 2 ]]; then
        echo "ERROR: --store-dir requires a PATH argument" >&2
        exit 2
      fi
      STORE_DIR="$2"
      shift 2
      ;;
    --store-dir=*)
      STORE_DIR="${1#--store-dir=}"
      shift
      ;;
    --force)       FORCE=1; shift ;;
    --dry-run)     DRY_RUN=1; shift ;;
    --legacy-cdn)
      BUCKET="tharkun-cdn"
      CDN_BASE="https://cdn.tharkun.se"
      KEY_PREFIX="dependent-hackage"
      shift
      ;;
    -h|--help)
      sed -n '2,6p' "$0" | sed 's/^# \{0,1\}//'
      exit 0
      ;;
    *)
      echo "ERROR: unknown option: $1" >&2
      exit 2
      ;;
  esac
done

PREFIX_PATH="${KEY_PREFIX:+${KEY_PREFIX%/}/}"
PUBLIC_ROOT="${CDN_BASE%/}/${PREFIX_PATH}"

if [[ ! -x "$CF_BIN" ]]; then
  echo "ERROR: cf CLI not found at $CF_BIN" >&2
  exit 1
fi

SUPPORTS_CACHE_CONTROL=0
if "$CF_BIN" r2 objects put --help 2>/dev/null | grep -q -- '--cache-control'; then
  SUPPORTS_CACHE_CONTROL=1
else
  echo "Note: $(basename "$CF_BIN") r2 objects put does not expose --cache-control; relying on Cloudflare Cache Rules + explicit purge (immutable=${CACHE_IMMUTABLE}; mutable=${CACHE_MUTABLE})."
fi

if [[ "$RUN_BUILD" -eq 1 ]]; then
  build_args=()
  if [[ "$RUN_HADDOCK" -eq 1 ]]; then
    build_args+=(--haddock)
  else
    build_args+=(--no-haddock)
  fi
  if [[ -n "$WITH_GHC" ]]; then
    build_args+=(--with-ghc "$WITH_GHC")
  fi
  if [[ -n "$STORE_DIR" ]]; then
    build_args+=(--store-dir "$STORE_DIR")
  fi
  if [[ "$DRY_RUN" -eq 1 ]]; then
    echo "[dry-run] $SCRIPT_DIR/scripts/build-repo.sh ${build_args[*]}"
  else
    "$SCRIPT_DIR/scripts/build-repo.sh" "${build_args[@]}"
  fi
fi

if [[ ! -f "${REPO_DIR}/01-index.tar.gz" ]]; then
  echo "ERROR: ${REPO_DIR}/01-index.tar.gz does not exist. Run ./scripts/build-repo.sh first." >&2
  exit 1
fi

mime_for_file() {
  case "$1" in
    *.html)    echo "text/html; charset=utf-8" ;;
    *.css)     echo "text/css; charset=utf-8" ;;
    *.js|*.mjs) echo "application/javascript; charset=utf-8" ;;
    *.json)    echo "application/json" ;;
    *.svg)     echo "image/svg+xml" ;;
    *.png)     echo "image/png" ;;
    *.ico)     echo "image/x-icon" ;;
    *.tar.gz|*.tgz) echo "application/gzip" ;;
    *.txt|*.snippet|*.cabal|*.stamp) echo "text/plain; charset=utf-8" ;;
    *)         echo "application/octet-stream" ;;
  esac
}

upload_one() {
  local rel="$1"
  local mime="$2"
  local cache_ctrl="$3"
  local key="${PREFIX_PATH}${rel}"
  local file="${REPO_DIR}/${rel}"
  local cc_args=()
  if [[ "$SUPPORTS_CACHE_CONTROL" -eq 1 ]]; then
    cc_args+=(--cache-control "$cache_ctrl")
  fi
  if [[ "$DRY_RUN" -eq 1 ]]; then
    echo "[dry-run] $CF_BIN r2 objects put \"$key\" --bucket-name \"$BUCKET\" --file \"$file\" --content-type \"$mime\"${cc_args:+ --cache-control \"$cache_ctrl\"}"
  else
    echo "Uploading r2://${BUCKET}/${key}..."
    "$CF_BIN" -q r2 objects put "$key" \
      --bucket-name "$BUCKET" \
      --file "$file" \
      --content-type "$mime" \
      "${cc_args[@]}"
  fi
}

purge_url_list() {
  local urls=("$@")
  local batch_size=25
  local total_urls=${#urls[@]}
  local i
  for ((i = 0; i < total_urls; i += batch_size)); do
    local chunk=("${urls[@]:i:batch_size}")
    local json_files
    json_files=$(printf '"%s",' "${chunk[@]}")
    json_files="[${json_files%,}]"
    local purge_body="{\"files\":${json_files}}"
    if [[ "$DRY_RUN" -eq 1 ]]; then
      echo "[dry-run] $CF_BIN cache purge --zone \"$CF_ZONE\" --force --body '$purge_body'"
    else
      echo "Purging Cloudflare cache on zone ${CF_ZONE} (${#chunk[@]} URLs)..."
      "$CF_BIN" -q cache purge --zone "$CF_ZONE" --force --body "$purge_body" >/dev/null
    fi
  done
}

list_r2_package_keys() {
  local start_after=""
  local raw_out page_json count last_key
  local page_keys=()
  while true; do
    local args=(-q r2 objects list --bucket-name "$BUCKET" --prefix "${PREFIX_PATH}package/" --per-page 1000)
    if [[ -n "$start_after" ]]; then
      args+=(--start-after "$start_after")
    fi
    if ! raw_out=$("$CF_BIN" "${args[@]}" 2>/dev/null); then
      return 1
    fi
    page_json=$(awk 'found || /^\[/ { found=1; print }' <<<"$raw_out")
    [[ -n "$page_json" ]] || break
    mapfile -t page_keys < <(jq -r '.[].key' <<<"$page_json")
    count=${#page_keys[@]}
    (( count == 0 )) && break
    printf '%s\n' "${page_keys[@]}"
    (( count < 1000 )) && break
    last_key="${page_keys[$((count - 1))]}"
    [[ -n "$last_key" && "$last_key" != "$start_after" ]] || break
    start_after="$last_key"
  done
}

purge_urls=()

# 1. Upload package tarballs first (immutable Cache-Control policy). Skip unchanged tarballs unless --force is set.
while IFS= read -r -d '' f; do
  rel="${f#"${REPO_DIR}/"}"
  public_url="${PUBLIC_ROOT}${rel}"
  local_size=$(stat -c '%s' "$f")
  local_md5=$(md5sum "$f" | awk '{print $1}')
  if [[ "$FORCE" -eq 0 ]] && remote_headers=$(curl -fsSI "$public_url" 2>/dev/null); then
    remote_size=$(awk 'tolower($1) == "content-length:" { gsub("\r", "", $2); print $2 }' <<<"$remote_headers" | tail -n 1)
    remote_etag=$(awk 'tolower($1) == "etag:" { val = $2; gsub(/[\r"]/, "", val); sub(/^W\//, "", val); print tolower(val) }' <<<"$remote_headers" | tail -n 1)
    if [[ "$remote_size" == "$local_size" && ( -z "$remote_etag" || "$remote_etag" == "$local_md5" ) ]]; then
      echo "Skipping unchanged tarball $public_url (${local_size} bytes, md5=${local_md5:0:12}; pass --force to overwrite)."
      continue
    fi
    echo "ERROR: refusing to overwrite immutable published tarball $public_url (remote size=${remote_size} etag=${remote_etag}, local size=${local_size} md5=${local_md5}). Bump the package version instead of mutating an existing release archive." >&2
    exit 1
  fi
  upload_one "$rel" "application/gzip" "$CACHE_IMMUTABLE"
  purge_urls+=("$public_url")
done < <(find "${REPO_DIR}/package" -maxdepth 1 -type f -name '*.tar.gz' -print0 | sort -z)

# 2. Upload per-package Haddock trees (package/<pkg>-<ver>/docs/**) in parallel unless --no-haddock was set.
#    Check remote docs/.stamp first and upload docs/.stamp strictly last per package.
doc_jobs=8
if [[ "$DRY_RUN" -eq 1 ]]; then
  doc_jobs=1
fi
first_docs_rel=""

if [[ "$RUN_HADDOCK" -eq 1 ]]; then
  while IFS= read -r -d '' docs_dir; do
    [[ -f "$docs_dir/index.html" ]] || continue
    rel_docs="${docs_dir#"${REPO_DIR}/"}"
    if [[ -z "$first_docs_rel" ]]; then
      first_docs_rel="$rel_docs"
    fi
    local_stamp=""
    if [[ -f "$docs_dir/.stamp" ]]; then
      local_stamp=$(tr -d '\r\n' < "$docs_dir/.stamp")
    fi
    stamp_url="${PUBLIC_ROOT}${rel_docs}/.stamp"
    if [[ "$FORCE" -eq 0 && -n "$local_stamp" ]] && remote_stamp=$(curl -fsSL "$stamp_url" 2>/dev/null | tr -d '\r\n') && [[ "$remote_stamp" == "$local_stamp" ]]; then
      echo "Skipping unchanged docs ${PUBLIC_ROOT}${rel_docs}/ (.stamp=${local_stamp:0:16}...; pass --force to overwrite)."
      continue
    fi

    find "$docs_dir" -type f ! -name '.stamp' -print0 | sort -z | \
      CF_BIN="$CF_BIN" BUCKET="$BUCKET" PREFIX_PATH="$PREFIX_PATH" REPO_DIR="$REPO_DIR" \
      DRY_RUN="$DRY_RUN" SUPPORTS_CACHE_CONTROL="$SUPPORTS_CACHE_CONTROL" CACHE_MUTABLE="$CACHE_MUTABLE" \
      xargs -0 -r -P"$doc_jobs" -n 1 bash -c '
        set -euo pipefail
        f="$1"
        rel="${f#"${REPO_DIR}/"}"
        case "$f" in
          *.html)    mime="text/html; charset=utf-8" ;;
          *.css)     mime="text/css; charset=utf-8" ;;
          *.js|*.mjs) mime="application/javascript; charset=utf-8" ;;
          *.json)    mime="application/json" ;;
          *.svg)     mime="image/svg+xml" ;;
          *.png)     mime="image/png" ;;
          *.ico)     mime="image/x-icon" ;;
          *.txt|*.snippet|*.cabal|*.stamp) mime="text/plain; charset=utf-8" ;;
          *)         mime="application/octet-stream" ;;
        esac
        key="${PREFIX_PATH}${rel}"
        cc_args=()
        if [[ "$SUPPORTS_CACHE_CONTROL" -eq 1 ]]; then
          cc_args+=(--cache-control "$CACHE_MUTABLE")
        fi
        if [[ "$DRY_RUN" -eq 1 ]]; then
          echo "[dry-run] $CF_BIN r2 objects put \"$key\" --bucket-name \"$BUCKET\" --file \"$f\" --content-type \"$mime\"${cc_args:+ --cache-control \"$CACHE_MUTABLE\"}"
        else
          echo "Uploading r2://${BUCKET}/${key}..."
          "$CF_BIN" -q r2 objects put "$key" \
            --bucket-name "$BUCKET" \
            --file "$f" \
            --content-type "$mime" \
            "${cc_args[@]}"
        fi
      ' _

    if [[ -f "$docs_dir/.stamp" ]]; then
      upload_one "${rel_docs}/.stamp" "text/plain; charset=utf-8" "$CACHE_MUTABLE"
    fi
    purge_urls+=(
      "${PUBLIC_ROOT}${rel_docs}/"
      "${PUBLIC_ROOT}${rel_docs}/index.html"
    )
    if [[ -f "$docs_dir/.stamp" ]]; then
      purge_urls+=("${PUBLIC_ROOT}${rel_docs}/.stamp")
    fi
  done < <(find "${REPO_DIR}/package" -mindepth 2 -maxdepth 2 -type d -name 'docs' -print0 2>/dev/null | sort -z)
fi

# 3. Upload static landing page and Cabal snippet before repository index/TUF metadata.
if [[ -f "${REPO_DIR}/index.html" ]]; then
  upload_one "index.html" "text/html; charset=utf-8" "$CACHE_MUTABLE"
  purge_urls+=("${PUBLIC_ROOT}" "${PUBLIC_ROOT}index.html")
fi
if [[ -f "${REPO_DIR}/cabal.project.snippet" ]]; then
  upload_one "cabal.project.snippet" "text/plain; charset=utf-8" "$CACHE_MUTABLE"
  purge_urls+=("${PUBLIC_ROOT}cabal.project.snippet")
fi

# 4. Upload the Cabal package index before TUF metadata.
upload_one "01-index.tar.gz" "application/gzip" "$CACHE_MUTABLE"
purge_urls+=("${PUBLIC_ROOT}01-index.tar.gz")

# 5. Upload TUF metadata last, with timestamp.json strictly last.
for meta in mirrors.json root.json snapshot.json timestamp.json; do
  if [[ -f "${REPO_DIR}/${meta}" ]]; then
    upload_one "$meta" "application/json" "$CACHE_MUTABLE"
    purge_urls+=("${PUBLIC_ROOT}${meta}")
  fi
done

# 6. Purge Cloudflare edge cache (up to 25 URLs per call), then verify HTTP 200.
if (( ${#purge_urls[@]} > 0 )); then
  purge_url_list "${purge_urls[@]}"
fi

if [[ "$DRY_RUN" -eq 0 ]]; then
  echo "Verifying HTTPS reachability at ${PUBLIC_ROOT}..."
  for check_rel in root.json timestamp.json 01-index.tar.gz; do
    check_url="${PUBLIC_ROOT}${check_rel}"
    headers=$(curl -fsSI "$check_url")
    echo "  $check_url -> $(head -n 1 <<<"$headers" | tr -d '\r')"
  done
  if [[ -f "${REPO_DIR}/index.html" ]]; then
    headers=$(curl -fsSI "${PUBLIC_ROOT}")
    echo "  ${PUBLIC_ROOT} -> $(head -n 1 <<<"$headers" | tr -d '\r')"
  fi
  if [[ -n "$first_docs_rel" ]]; then
    docs_check_url="${PUBLIC_ROOT}${first_docs_rel}/"
    headers=$(curl -fsSI "$docs_check_url")
    echo "  $docs_check_url -> $(head -n 1 <<<"$headers" | tr -d '\r')"
  fi
fi

# 7. Post-release R2 garbage collection (strictly after timestamp.json is live and verified).
repo_size=$(du -sh "$REPO_DIR" | awk '{print $1}')
if [[ "$RUN_GC" -eq 1 ]]; then
  if ! command -v jq >/dev/null 2>&1; then
    echo "WARN: jq not found; skipping R2 garbage collection (local _repo size=${repo_size})." >&2
  elif remote_keys_raw=$(list_r2_package_keys); then
    gc_keys=()
    gc_purge_urls=()
    while IFS= read -r key; do
      [[ -n "$key" ]] || continue
      rel="${key#"${PREFIX_PATH}"}"
      if [[ "$rel" =~ ^package/([^/]+)\.tar\.gz$ ]]; then
        if [[ ! -f "${REPO_DIR}/${rel}" ]]; then
          gc_keys+=("$key")
          gc_purge_urls+=("${PUBLIC_ROOT}${rel}")
        fi
      elif [[ "$rel" =~ ^package/([^/]+)/docs/(.+)$ ]]; then
        pkg_id="${BASH_REMATCH[1]}"
        if [[ ! -f "${REPO_DIR}/package/${pkg_id}.tar.gz" ]]; then
          # Package version was removed from _repo/package/: prune orphaned docs.
          gc_keys+=("$key")
          gc_purge_urls+=("${PUBLIC_ROOT}${rel}")
        elif [[ "$RUN_HADDOCK" -eq 1 && -f "${REPO_DIR}/package/${pkg_id}/docs/index.html" ]]; then
          # Docs were built for this active package: prune stale files removed from its docs/ tree.
          if [[ ! -f "${REPO_DIR}/${rel}" ]]; then
            gc_keys+=("$key")
            gc_purge_urls+=("${PUBLIC_ROOT}${rel}")
          fi
        fi
        # Safety guard: when --no-haddock is set or docs were not built for an active package,
        # never delete existing package/<current-id>/docs/** objects in R2.
      fi
    done <<<"$remote_keys_raw"

    gc_total=${#gc_keys[@]}
    gc_batch=500
    for ((i = 0; i < gc_total; i += gc_batch)); do
      chunk=("${gc_keys[@]:i:gc_batch}")
      if [[ "$DRY_RUN" -eq 1 ]]; then
        for k in "${chunk[@]}"; do
          echo "[dry-run] prune r2://${BUCKET}/${k}"
        done
        json_keys=$(jq -nc '$ARGS.positional' --args "${chunk[@]}")
        echo "[dry-run] $CF_BIN r2 objects bulk-delete --bucket-name \"$BUCKET\" --force --body '$json_keys'"
      else
        echo "Pruning ${#chunk[@]} orphaned object(s) from r2://${BUCKET}..."
        json_keys=$(jq -nc '$ARGS.positional' --args "${chunk[@]}")
        "$CF_BIN" -q r2 objects bulk-delete --bucket-name "$BUCKET" --force --body "$json_keys" >/dev/null
      fi
    done
    if (( ${#gc_purge_urls[@]} > 0 )); then
      purge_url_list "${gc_purge_urls[@]}"
    fi
    echo "GC summary: local _repo size=${repo_size}, pruned=${gc_total} orphaned object(s) in r2://${BUCKET}/${PREFIX_PATH}."
  else
    if [[ "$DRY_RUN" -eq 1 ]]; then
      echo "[dry-run] WARN: unable to list r2://${BUCKET}/${PREFIX_PATH}package/ for GC preview (local _repo size=${repo_size}, pruned=0)."
    else
      echo "ERROR: failed to list r2://${BUCKET}/${PREFIX_PATH}package/ during R2 garbage collection" >&2
      exit 1
    fi
  fi
else
  echo "GC skipped (--no-gc): local _repo size=${repo_size}, pruned=0."
fi
