#!/usr/bin/env python3
"""Build the static Hackage overlay repository in _repo/.

This script packages companion repositories, git subtrees under subtrees/*, and
patched Hackage entries under _sources/*/*/meta.toml into a TUF-signed static
Hackage repository using hackage-repo-tool.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass
from datetime import datetime, timezone
import gzip
import hashlib
import io
import os
from pathlib import Path
import re
import shutil
import subprocess
import tarfile
import tempfile
import tomllib
from typing import Any
import urllib.request


CABAL_NAME_RE = re.compile(r"^\s*name\s*:\s*([A-Za-z0-9-]+)\s*$", re.IGNORECASE | re.MULTILINE)
CABAL_VERSION_RE = re.compile(r"^\s*version\s*:\s*([0-9]+(?:\.[0-9]+)*)\s*$", re.IGNORECASE | re.MULTILINE)
DEFAULT_EPOCH = datetime(2026, 11, 27, 0, 0, 0, tzinfo=timezone.utc)


@dataclass(frozen=True)
class CompanionSpec:
    name: str
    local_path: str
    github_repo: str | None
    subdirs: list[str]
    optional: bool


@dataclass(frozen=True)
class SubtreeSpec:
    name: str
    path: str
    subdirs: list[str]


@dataclass(frozen=True)
class BuiltPackage:
    name: str
    version: str
    tarball: Path
    cabal_bytes: bytes
    timestamp: datetime


def run_cmd(
    args: list[str],
    *,
    cwd: Path | None = None,
    check: bool = True,
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        args,
        cwd=str(cwd) if cwd is not None else None,
        check=check,
        text=True,
        capture_output=True,
    )


def parse_cabal_identity(cabal_text: str, source_desc: str) -> tuple[str, str]:
    name_match = CABAL_NAME_RE.search(cabal_text)
    ver_match = CABAL_VERSION_RE.search(cabal_text)
    if name_match is None or ver_match is None:
        raise RuntimeError(f"Cannot parse name/version from {source_desc}")
    return name_match.group(1), ver_match.group(1)


def find_single_cabal(pkg_dir: Path) -> Path:
    candidates = sorted(p for p in pkg_dir.glob("*.cabal") if p.is_file())
    if len(candidates) != 1:
        raise RuntimeError(f"Expected 1 .cabal file in {pkg_dir}, found {len(candidates)}")
    return candidates[0]


def format_utc_toml(dt: datetime) -> str:
    utc_dt = dt.astimezone(timezone.utc).replace(microsecond=0)
    return utc_dt.strftime("%Y-%m-%dT%H:%M:%SZ")


def parse_git_commit_info(repo_dir: Path, rel_path: str | None = None) -> tuple[str, datetime] | None:
    cmd = ["git", "log", "-1", "--format=%H %cI"]
    if rel_path is not None:
        cmd.extend(["--", rel_path])
    proc = run_cmd(cmd, cwd=repo_dir, check=False)
    if proc.returncode != 0 or not proc.stdout.strip():
        return None
    parts = proc.stdout.strip().split(" ", 1)
    if len(parts) != 2:
        return None
    rev, iso_ts = parts
    dt = datetime.fromisoformat(iso_ts).astimezone(timezone.utc)
    return rev, dt


def write_companion_meta(
    sources_dir: Path,
    pkg_name: str,
    pkg_version: str,
    timestamp: datetime,
    github_repo: str | None,
    rev: str | None,
    subdir: str,
) -> None:
    meta_dir = sources_dir / pkg_name / pkg_version
    meta_dir.mkdir(parents=True, exist_ok=True)
    lines = [f"timestamp = {format_utc_toml(timestamp)}"]
    if subdir != ".":
        lines.append(f'subdir = "{subdir}"')
    if github_repo is not None and rev is not None:
        lines.extend(
            [
                "",
                "[github]",
                f'repo = "{github_repo}"',
                f'rev = "{rev}"',
            ]
        )
    (meta_dir / "meta.toml").write_text("\n".join(lines) + "\n", encoding="utf-8")


def write_subtree_meta(
    sources_dir: Path,
    pkg_name: str,
    pkg_version: str,
    timestamp: datetime,
    subtree_rel: str,
) -> None:
    meta_dir = sources_dir / pkg_name / pkg_version
    meta_dir.mkdir(parents=True, exist_ok=True)
    content = (
        f"# Built from monorepo subtree: {subtree_rel}\n"
        f"timestamp = {format_utc_toml(timestamp)}\n"
        f'subtree = "{subtree_rel}"\n'
    )
    (meta_dir / "meta.toml").write_text(content, encoding="utf-8")


def normalize_tarball(src_tar_gz: Path, dst_tar_gz: Path, timestamp: datetime) -> bytes:
    """Normalize a source tarball for deterministic output and return .cabal bytes."""
    epoch = int(timestamp.timestamp())
    cabal_bytes: bytes | None = None
    members_data: list[tuple[tarfile.TarInfo, bytes | None]] = []

    with tarfile.open(src_tar_gz, mode="r:gz") as in_tar:
        for member in in_tar.getmembers():
            extracted = in_tar.extractfile(member) if member.isfile() else None
            payload = extracted.read() if extracted is not None else None
            parts = Path(member.name).parts
            if len(parts) == 2 and parts[1].endswith(".cabal") and payload is not None:
                cabal_bytes = payload
            members_data.append((member, payload))

    if cabal_bytes is None:
        raise RuntimeError(f"No top-level .cabal file found in {src_tar_gz}")

    members_data.sort(key=lambda item: item[0].name)
    dst_tar_gz.parent.mkdir(parents=True, exist_ok=True)

    raw_buf = io.BytesIO()
    with tarfile.open(fileobj=raw_buf, mode="w", format=tarfile.PAX_FORMAT) as out_tar:
        for orig, payload in members_data:
            info = tarfile.TarInfo(name=orig.name)
            info.type = orig.type
            info.mtime = epoch
            info.uid = 0
            info.gid = 0
            info.uname = ""
            info.gname = ""
            info.pax_headers = {}
            if orig.isdir():
                info.mode = 0o755
                info.size = 0
                out_tar.addfile(info)
            elif payload is not None:
                info.mode = 0o755 if (orig.mode & 0o111) else 0o644
                info.size = len(payload)
                out_tar.addfile(info, io.BytesIO(payload))
            elif orig.issym():
                info.mode = 0o777
                info.linkname = orig.linkname
                out_tar.addfile(info)

    with dst_tar_gz.open("wb") as raw_out:
        with gzip.GzipFile(filename="", mode="wb", fileobj=raw_out, mtime=0) as gz_out:
            gz_out.write(raw_buf.getvalue())

    return cabal_bytes


def pack_directory_as_sdist(
    pkg_root: Path,
    pkg_name: str,
    pkg_version: str,
    dst_tar_gz: Path,
    timestamp: datetime,
) -> bytes:
    """Pack an unpacked and patched Hackage package directory deterministically."""
    prefix = f"{pkg_name}-{pkg_version}"
    epoch = int(timestamp.timestamp())
    cabal_path = find_single_cabal(pkg_root)
    cabal_bytes = cabal_path.read_bytes()

    all_paths = sorted(pkg_root.rglob("*"), key=lambda p: p.relative_to(pkg_root).as_posix())
    dst_tar_gz.parent.mkdir(parents=True, exist_ok=True)

    raw_buf = io.BytesIO()
    with tarfile.open(fileobj=raw_buf, mode="w", format=tarfile.PAX_FORMAT) as out_tar:
        root_info = tarfile.TarInfo(name=prefix)
        root_info.type = tarfile.DIRTYPE
        root_info.mode = 0o755
        root_info.mtime = epoch
        root_info.uid = 0
        root_info.gid = 0
        out_tar.addfile(root_info)

        for path in all_paths:
            if path.is_symlink():
                continue
            rel = path.relative_to(pkg_root).as_posix()
            arcname = f"{prefix}/{rel}"
            info = tarfile.TarInfo(name=arcname)
            info.mtime = epoch
            info.uid = 0
            info.gid = 0
            info.uname = ""
            info.gname = ""
            if path.is_dir():
                info.type = tarfile.DIRTYPE
                info.mode = 0o755
                out_tar.addfile(info)
            elif path.is_file():
                data = path.read_bytes()
                info.type = tarfile.REGTYPE
                info.mode = 0o755 if os.access(path, os.X_OK) else 0o644
                info.size = len(data)
                out_tar.addfile(info, io.BytesIO(data))

    with dst_tar_gz.open("wb") as raw_out:
        with gzip.GzipFile(filename="", mode="wb", fileobj=raw_out, mtime=0) as gz_out:
            gz_out.write(raw_buf.getvalue())

    return cabal_bytes


def run_cabal_sdist_isolated(
    work_pkg_dir: Path,
    dist_out_dir: Path,
    timestamp: datetime,
) -> BuiltPackage:
    cabal_file = find_single_cabal(work_pkg_dir)
    pkg_name, pkg_version = parse_cabal_identity(
        cabal_file.read_text(encoding="utf-8"),
        str(cabal_file),
    )
    with tempfile.TemporaryDirectory(prefix=f"sdist-{pkg_name}-") as tmp_out:
        tmp_out_path = Path(tmp_out)
        run_cmd(
            [
                "cabal",
                "sdist",
                "--ignore-project",
                f"--builddir={tmp_out_path / 'dist-sdist'}",
                f"--output-directory={tmp_out_path / 'out'}",
            ],
            cwd=work_pkg_dir,
        )
        raw_tarball = tmp_out_path / "out" / f"{pkg_name}-{pkg_version}.tar.gz"
        if not raw_tarball.is_file():
            raise RuntimeError(f"Expected cabal sdist output at {raw_tarball}")
        final_tarball = dist_out_dir / f"{pkg_name}-{pkg_version}.tar.gz"
        cabal_bytes = normalize_tarball(raw_tarball, final_tarball, timestamp)
    return BuiltPackage(
        name=pkg_name,
        version=pkg_version,
        tarball=final_tarball,
        cabal_bytes=cabal_bytes,
        timestamp=timestamp,
    )


def copy_clean_worktree(src_dir: Path, dst_dir: Path) -> None:
    shutil.copytree(
        src_dir,
        dst_dir,
        ignore=shutil.ignore_patterns(
            ".git",
            "dist-newstyle",
            "_build",
            ".ghc.environment.*",
            "__pycache__",
        ),
    )


def extract_git_head(repo_dir: Path, dst_dir: Path) -> None:
    dst_dir.mkdir(parents=True, exist_ok=True)
    archive = subprocess.Popen(
        ["git", "-C", str(repo_dir), "archive", "--format=tar", "HEAD"],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    assert archive.stdout is not None
    with tarfile.open(fileobj=archive.stdout, mode="r|*") as tf:
        tf.extractall(path=dst_dir, filter="data")
    _, stderr_bytes = archive.communicate()
    if archive.returncode != 0:
        raise RuntimeError(
            f"git archive failed in {repo_dir}: {stderr_bytes.decode('utf-8', errors='replace')}"
        )


def build_companions(
    repo_root: Path,
    specs: list[CompanionSpec],
    dist_dir: Path,
    sources_dir: Path,
    *,
    include_optional: bool,
    allow_dirty: bool,
    write_metadata: bool,
) -> dict[tuple[str, str], BuiltPackage]:
    built: dict[tuple[str, str], BuiltPackage] = {}
    for spec in specs:
        if spec.optional and not include_optional:
            continue
        src_repo = (repo_root / spec.local_path).resolve()
        if not src_repo.is_dir():
            if spec.optional:
                print(f"[skip] optional companion {spec.name} not present at {src_repo}")
            else:
                print(f"[info] companion {spec.name} not at {src_repo}; deferring to _sources/")
            continue

        commit_info = parse_git_commit_info(src_repo)
        if commit_info is None and not allow_dirty:
            if spec.optional:
                print(f"[skip] optional companion {spec.name} has no commits yet")
                continue
            raise RuntimeError(
                f"Companion {spec.name} at {src_repo} has no commits (pass --allow-dirty to package working tree)"
            )

        rev = commit_info[0] if commit_info is not None else None
        ts = commit_info[1] if commit_info is not None else DEFAULT_EPOCH

        with tempfile.TemporaryDirectory(prefix=f"comp-{spec.name}-") as tmp_dir:
            work_root = Path(tmp_dir) / "src"
            if commit_info is not None and not allow_dirty:
                extract_git_head(src_repo, work_root)
            else:
                copy_clean_worktree(src_repo, work_root)

            for subdir in spec.subdirs:
                pkg_dir = work_root if subdir == "." else work_root / subdir
                if not pkg_dir.is_dir():
                    if spec.optional:
                        continue
                    raise RuntimeError(f"Missing subdir {subdir} in {src_repo}")
                pkg = run_cabal_sdist_isolated(pkg_dir, dist_dir, ts)
                built[(pkg.name, pkg.version)] = pkg
                print(f"[companion] packaged {pkg.name}-{pkg.version}")
                if write_metadata:
                    write_companion_meta(
                        sources_dir,
                        pkg.name,
                        pkg.version,
                        ts,
                        spec.github_repo,
                        rev,
                        subdir,
                    )
    return built


def discover_subtrees(repo_root: Path, explicit_specs: list[SubtreeSpec]) -> list[SubtreeSpec]:
    by_path = {spec.path: spec for spec in explicit_specs}
    subtrees_root = repo_root / "subtrees"
    if subtrees_root.is_dir():
        for child in sorted(subtrees_root.iterdir()):
            if not child.is_dir() or child.name.startswith("."):
                continue
            rel = f"subtrees/{child.name}"
            if rel not in by_path:
                cabals = list(child.glob("*.cabal"))
                if cabals:
                    by_path[rel] = SubtreeSpec(name=child.name, path=rel, subdirs=["."])
    return [by_path[k] for k in sorted(by_path)]


def build_subtrees(
    repo_root: Path,
    specs: list[SubtreeSpec],
    dist_dir: Path,
    sources_dir: Path,
    *,
    write_metadata: bool,
) -> dict[tuple[str, str], BuiltPackage]:
    built: dict[tuple[str, str], BuiltPackage] = {}
    for spec in specs:
        subtree_dir = repo_root / spec.path
        if not subtree_dir.is_dir():
            continue
        commit_info = parse_git_commit_info(repo_root, spec.path)
        ts = commit_info[1] if commit_info is not None else DEFAULT_EPOCH

        with tempfile.TemporaryDirectory(prefix=f"subtree-{spec.name}-") as tmp_dir:
            work_root = Path(tmp_dir) / "src"
            copy_clean_worktree(subtree_dir, work_root)
            for subdir in spec.subdirs:
                pkg_dir = work_root if subdir == "." else work_root / subdir
                pkg = run_cabal_sdist_isolated(pkg_dir, dist_dir, ts)
                built[(pkg.name, pkg.version)] = pkg
                print(f"[subtree] packaged {pkg.name}-{pkg.version} from {spec.path}")
                if write_metadata:
                    rel_meta = spec.path if subdir == "." else f"{spec.path}/{subdir}"
                    write_subtree_meta(sources_dir, pkg.name, pkg.version, ts, rel_meta)
    return built


def download_cached(url: str, cache_dir: Path) -> Path:
    cache_dir.mkdir(parents=True, exist_ok=True)
    digest = hashlib.sha256(url.encode("utf-8")).hexdigest()[:16]
    basename = Path(url.split("?", 1)[0]).name or "archive.tar.gz"
    target = cache_dir / f"{digest}-{basename}"
    if target.is_file():
        return target

    headers = {"User-Agent": "dependent-head-hackage/0.1"}
    token = os.environ.get("GITHUB_TOKEN")
    if token and "github.com" in url:
        headers["Authorization"] = f"Bearer {token}"

    req = urllib.request.Request(url, headers=headers)
    with urllib.request.urlopen(req, timeout=60) as resp:
        data = resp.read()
    target.write_bytes(data)
    return target


def parse_meta_timestamp(raw_ts: Any) -> datetime:
    if isinstance(raw_ts, datetime):
        if raw_ts.tzinfo is None:
            return raw_ts.replace(tzinfo=timezone.utc)
        return raw_ts.astimezone(timezone.utc)
    if isinstance(raw_ts, str):
        return datetime.fromisoformat(raw_ts).astimezone(timezone.utc)
    return DEFAULT_EPOCH


def build_external_sources(
    sources_dir: Path,
    cache_dir: Path,
    dist_dir: Path,
    already_built: set[tuple[str, str]],
) -> dict[tuple[str, str], BuiltPackage]:
    built: dict[tuple[str, str], BuiltPackage] = {}
    if not sources_dir.is_dir():
        return built

    for meta_file in sorted(sources_dir.glob("*/*/meta.toml")):
        pkg_version = meta_file.parent.name
        pkg_name = meta_file.parent.parent.name
        if (pkg_name, pkg_version) in already_built:
            continue

        meta = tomllib.loads(meta_file.read_text(encoding="utf-8"))
        if "subtree" in meta:
            continue

        ts = parse_meta_timestamp(meta.get("timestamp"))
        subdir = str(meta.get("subdir", "."))
        is_github = False
        hackage_revised_cabal: Path | None = None

        if "url" in meta:
            url = str(meta["url"])
            if url.startswith("file://"):
                archive_path = Path(url.removeprefix("file://"))
            else:
                archive_path = download_cached(url, cache_dir / "downloads")
                if url.startswith("https://hackage.haskell.org/package/"):
                    cabal_url = f"https://hackage.haskell.org/package/{pkg_name}-{pkg_version}/{pkg_name}.cabal"
                    hackage_revised_cabal = download_cached(cabal_url, cache_dir / "downloads")
        elif "github" in meta:
            gh = meta["github"]
            repo = str(gh["repo"])
            rev = str(gh["rev"])
            url = f"https://github.com/{repo}/archive/{rev}.tar.gz"
            archive_path = download_cached(url, cache_dir / "downloads")
            is_github = True
        else:
            raise RuntimeError(f"Unsupported source specification in {meta_file}")

        with tempfile.TemporaryDirectory(prefix=f"ext-{pkg_name}-") as tmp_dir:
            unpack_dir = Path(tmp_dir) / "unpacked"
            unpack_dir.mkdir(parents=True, exist_ok=True)
            with tarfile.open(archive_path, mode="r:*") as tf:
                tf.extractall(path=unpack_dir, filter="data")

            top_entries = [p for p in unpack_dir.iterdir() if not p.name.startswith(".")]
            base_dir = top_entries[0] if len(top_entries) == 1 and top_entries[0].is_dir() else unpack_dir
            pkg_root = base_dir if subdir == "." else base_dir / subdir

            if hackage_revised_cabal is not None:
                cabal_target = find_single_cabal(pkg_root)
                shutil.copyfile(hackage_revised_cabal, cabal_target)

            patches_dir = meta_file.parent / "patches"
            if patches_dir.is_dir():
                for patch_file in sorted(patches_dir.glob("*.patch")):
                    run_cmd(["patch", "-p1", "-i", str(patch_file)], cwd=pkg_root)

            revisions_dir = meta_file.parent / "revisions"
            if revisions_dir.is_dir():
                revs = sorted(revisions_dir.glob("*.cabal"), key=lambda p: int(p.stem))
                if revs:
                    cabal_target = find_single_cabal(pkg_root)
                    shutil.copyfile(revs[-1], cabal_target)

            if is_github:
                pkg = run_cabal_sdist_isolated(pkg_root, dist_dir, ts)
            else:
                final_tarball = dist_dir / f"{pkg_name}-{pkg_version}.tar.gz"
                cabal_bytes = pack_directory_as_sdist(
                    pkg_root,
                    pkg_name,
                    pkg_version,
                    final_tarball,
                    ts,
                )
                pkg = BuiltPackage(
                    name=pkg_name,
                    version=pkg_version,
                    tarball=final_tarball,
                    cabal_bytes=cabal_bytes,
                    timestamp=ts,
                )

            built[(pkg.name, pkg.version)] = pkg
            print(f"[source] packaged {pkg.name}-{pkg.version}")

    return built


def run_hackage_repo_tool(args: list[str]) -> None:
    if shutil.which("hackage-repo-tool") is not None:
        run_cmd(["hackage-repo-tool", *args])
    else:
        quoted = " ".join(f"'{a}'" for a in ["hackage-repo-tool", *args])
        run_cmd(
            [
                "nix-shell",
                "-p",
                "haskellPackages.hackage-repo-tool",
                "--run",
                quoted,
            ]
        )


def read_root_keys(keys_dir: Path) -> list[str]:
    root_dir = keys_dir / "root"
    if not root_dir.is_dir():
        raise RuntimeError(f"Missing TUF root keys directory: {root_dir}")
    return sorted(p.stem for p in root_dir.glob("*.private"))


def render_cabal_snippet(repo_dir: Path, root_keys: list[str]) -> str:
    keys_lines = "\n".join(f"    {k}" for k in root_keys)
    threshold = min(3, len(root_keys))
    return f"""-- cabal.project configuration for dependent-hackage

-- Option 1: Hosted TUF-signed overlay (GitHub Pages or cdn.tharkun.se)
-- Replace url with file://{repo_dir} for local TUF-verified testing, then run:
--   cabal update dependent.head.hackage
repository head.hackage.ghc.haskell.org
  url: https://ghc.gitlab.haskell.org/head.hackage/
  secure: True
  key-threshold: 3
  root-keys:
    f76d08be13e9a61a377a85e2fb63f4c5435d40f8feb3e12eb05905edb8cdea89
    26021a13b401500c8eb2761ca95c61f2d625bfef951b939a8124ed12ecf07329
    7541f32a4ccca4f97aea3b22f5e593ba2c0267546016b992dfadcd2fe944e55d

repository dependent.head.hackage
  url: https://tharkunab.github.io/dependent-hackage/
  secure: True
  key-threshold: {threshold}
  root-keys:
{keys_lines}

active-repositories:
  hackage.haskell.org,
  head.hackage.ghc.haskell.org:merge,
  dependent.head.hackage:override

-- Option 2: Zero-update local file+noindex overlay for local development:
-- repository dependent.head.hackage
--   url: file+noindex://{repo_dir}/package
"""


def write_index_html(repo_dir: Path, packages: list[BuiltPackage], root_keys: list[str]) -> None:
    rows = "\n".join(
        f"      <li><code>{p.name}-{p.version}</code> "
        f"(<a href=\"package/{p.name}-{p.version}.tar.gz\">tarball</a>, "
        f"{format_utc_toml(p.timestamp)})</li>"
        for p in packages
    )
    keys_text = "\n".join(f"    {k}" for k in root_keys)
    html = f"""<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <title>dependent-hackage</title>
</head>
<body>
  <h1>dependent-hackage</h1>
  <p>Static Hackage overlay repository for Dependent Haskell (GHC 10.1).</p>
  <h2>Packages ({len(packages)})</h2>
  <ul>
{rows}
  </ul>
  <h2>cabal.project</h2>
  <pre>repository dependent.head.hackage
  url: https://tharkunab.github.io/dependent-hackage/
  secure: True
  key-threshold: {min(3, len(root_keys))}
  root-keys:
{keys_text}

active-repositories:
  hackage.haskell.org,
  head.hackage.ghc.haskell.org:merge,
  dependent.head.hackage:override</pre>
</body>
</html>
"""
    (repo_dir / "index.html").write_text(html, encoding="utf-8")


def parse_manifest(manifest_path: Path) -> tuple[list[CompanionSpec], list[SubtreeSpec]]:
    raw = tomllib.loads(manifest_path.read_text(encoding="utf-8"))
    companions: list[CompanionSpec] = []
    for item in raw.get("companions", []):
        companions.append(
            CompanionSpec(
                name=str(item["name"]),
                local_path=str(item["local_path"]),
                github_repo=str(item["github_repo"]) if "github_repo" in item else None,
                subdirs=[str(s) for s in item.get("subdirs", ["."])],
                optional=bool(item.get("optional", False)),
            )
        )

    subtrees: list[SubtreeSpec] = []
    for item in raw.get("subtrees", []):
        subtrees.append(
            SubtreeSpec(
                name=str(item["name"]),
                path=str(item["path"]),
                subdirs=[str(s) for s in item.get("subdirs", ["."])],
            )
        )
    return companions, subtrees


def assemble_repo(
    repo_dir: Path,
    keys_dir: Path,
    packages: list[BuiltPackage],
) -> list[str]:
    if not packages:
        raise RuntimeError("Cannot build repository index with zero packages")

    if repo_dir.exists():
        shutil.rmtree(repo_dir)
    pkg_out = repo_dir / "package"
    idx_out = repo_dir / "index"
    pkg_out.mkdir(parents=True, exist_ok=True)
    idx_out.mkdir(parents=True, exist_ok=True)

    for pkg in packages:
        dst_tar = pkg_out / f"{pkg.name}-{pkg.version}.tar.gz"
        shutil.copyfile(pkg.tarball, dst_tar)
        cabal_dir = idx_out / pkg.name / pkg.version
        cabal_dir.mkdir(parents=True, exist_ok=True)
        cabal_file = cabal_dir / f"{pkg.name}.cabal"
        cabal_file.write_bytes(pkg.cabal_bytes)
        epoch = pkg.timestamp.timestamp()
        os.utime(dst_tar, (epoch, epoch))
        os.utime(cabal_file, (epoch, epoch))

    if not (keys_dir / "root").is_dir():
        keys_dir.mkdir(parents=True, exist_ok=True)
        print(f"[keys] generating TUF key set in {keys_dir}")
        run_hackage_repo_tool(["create-keys", "--keys", str(keys_dir)])

    run_hackage_repo_tool(["bootstrap", "--keys", str(keys_dir), "--repo", str(repo_dir)])

    # Re-apply deterministic cabal entry timestamps and refresh TUF signatures if needed.
    for pkg in packages:
        cabal_file = idx_out / pkg.name / pkg.version / f"{pkg.name}.cabal"
        if cabal_file.is_file():
            epoch = pkg.timestamp.timestamp()
            os.utime(cabal_file, (epoch, epoch))
    run_hackage_repo_tool(["update", "--keys", str(keys_dir), "--repo", str(repo_dir)])

    root_keys = read_root_keys(keys_dir)
    write_index_html(repo_dir, packages, root_keys)
    return root_keys


def main() -> None:
    parser = argparse.ArgumentParser(description="Build dependent-head.hackage static repository.")
    parser.add_argument(
        "--repo-dir",
        type=Path,
        default=None,
        help="Output static repository directory (default: <root>/_repo)",
    )
    parser.add_argument(
        "--keys-dir",
        type=Path,
        default=None,
        help="TUF signing keys directory (default: <root>/_keys)",
    )
    parser.add_argument(
        "--include-optional",
        action="store_true",
        help="Include optional companion repositories from manifest.toml",
    )
    parser.add_argument(
        "--allow-dirty",
        action="store_true",
        help="Allow packaging uncommitted companion working trees",
    )
    parser.add_argument(
        "--no-write-metadata",
        action="store_true",
        help="Do not update _sources/*/*/meta.toml or cabal.project.snippet",
    )
    args = parser.parse_args()

    repo_root = Path(__file__).resolve().parent.parent
    manifest_path = repo_root / "manifest.toml"
    sources_dir = repo_root / "_sources"
    cache_dir = repo_root / "_cache"
    dist_dir = repo_root / "_dist"
    repo_dir = (args.repo_dir or (repo_root / "_repo")).resolve()
    keys_dir = (args.keys_dir or (repo_root / "_keys")).resolve()
    write_meta = not args.no_write_metadata

    dist_dir.mkdir(parents=True, exist_ok=True)
    companion_specs, explicit_subtrees = parse_manifest(manifest_path)
    subtree_specs = discover_subtrees(repo_root, explicit_subtrees)

    all_packages: dict[tuple[str, str], BuiltPackage] = {}
    all_packages.update(
        build_companions(
            repo_root,
            companion_specs,
            dist_dir,
            sources_dir,
            include_optional=args.include_optional,
            allow_dirty=args.allow_dirty,
            write_metadata=write_meta,
        )
    )
    all_packages.update(
        build_subtrees(
            repo_root,
            subtree_specs,
            dist_dir,
            sources_dir,
            write_metadata=write_meta,
        )
    )
    all_packages.update(
        build_external_sources(
            sources_dir,
            cache_dir,
            dist_dir,
            set(all_packages.keys()),
        )
    )

    ordered = sorted(all_packages.values(), key=lambda p: (p.name, p.version))
    root_keys = assemble_repo(repo_dir, keys_dir, ordered)
    snippet = render_cabal_snippet(repo_dir, root_keys)
    (repo_dir / "cabal.project.snippet").write_text(snippet, encoding="utf-8")
    if write_meta:
        (repo_root / "cabal.project.snippet").write_text(snippet, encoding="utf-8")

    print(f"[done] built {len(ordered)} package(s) into {repo_dir}")


if __name__ == "__main__":
    main()
