# dependent-head.hackage

`dependent-head.hackage` is a static Hackage overlay repository for Dependent Haskell (GHC 10.1).
It layers companion libraries and ecosystem compatibility fixes on top of Hackage and `head.hackage`.

## Repository layout

- `manifest.toml`: Lists companion repositories and multi-package subtrees.
- `subtrees/<pkg>/`: Holds third-party ecosystem packages imported with `git subtree`.
- `_sources/<pkg>/<version>/meta.toml`: Stores Foliage-compatible release timestamps, upstream URLs, and patch metadata.
- `_sources/<pkg>/<version>/patches/*.patch`: Holds `patch -p1` diffs for upstream Hackage tarballs.
- `scripts/publish-all.py`: Packages tarballs and builds the TUF-signed static repository in `_repo/`.
- `scripts/build-repo.sh`: Runs `scripts/publish-all.py` through `uv`.
- `scripts/subtree-helper.sh`: Adds or updates package trees under `subtrees/`.
- `scripts/upload-cdn.sh`: Syncs `_repo/` to `cdn.tharkun.se` via `rsync` or S3.
- `cabal.project.snippet`: Provides ready-to-copy `repository` and `active-repositories` declarations.

## Build the repository

Run the build script from the repository root:

```sh
./scripts/build-repo.sh
```

The script writes the static repository to `_repo/`:

- `_repo/01-index.tar.gz`: Cabal package index with deterministic release timestamps.
- `_repo/package/*.tar.gz`: Normalized source distribution tarballs.
- `_repo/root.json`, `mirrors.json`, `snapshot.json`, `timestamp.json`: Hackage Security (TUF) metadata signed by keys in `_keys/`.

## Use the overlay in a Cabal project

Add `head.hackage.ghc.haskell.org` and `dependent.head.hackage` to `cabal.project` (see [cabal.project.snippet](cabal.project.snippet) for the current `root-keys`):

```cabal
active-repositories:
  hackage.haskell.org,
  head.hackage.ghc.haskell.org:merge,
  dependent.head.hackage:override
```

For local development without `cabal update`, point a `file+noindex` repository at `_repo/package`:

```cabal
repository dependent.head.hackage
  url: file+noindex:///home/tritlo/Code/dependent-head-hackage/_repo/package
```

For TUF-verified local or remote testing (`secure: True`), run `cabal update dependent.head.hackage` before `cabal build`.

## Manage ecosystem subtrees

Import an upstream tag into `subtrees/<name>`:

```sh
./scripts/subtree-helper.sh add fourmolu https://github.com/fourmolu/fourmolu.git v0.21.0.0
```

Edit and test the package directly inside `subtrees/<name>`, then run `./scripts/build-repo.sh` to publish the updated tarball into `_repo/`.
