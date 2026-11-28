# dependent-hackage

`dependent-hackage` is the static Hackage overlay repository for Dependent Haskell (GHC 10.1).
It layers Dependent Haskell companion libraries, patched ecosystem tools, and source overrides on top of central Hackage and `head.hackage`.
The signed static repository is served at `https://cdn.tharkun.se/dependent-hackage/`.

## Use the overlay in a Cabal project

Add `head.hackage.ghc.haskell.org` and `dependent.head.hackage` to `cabal.project` (see [cabal.project.snippet](cabal.project.snippet)):

```cabal
repository head.hackage.ghc.haskell.org
  url: https://ghc.gitlab.haskell.org/head.hackage/
  secure: True
  key-threshold: 3
  root-keys:
    f76d08be13e9a61a377a85e2fb63f4c5435d40f8feb3e12eb05905edb8cdea89
    26021a13b401500c8eb2761ca95c61f2d625bfef951b939a8124ed12ecf07329
    7541f32a4ccca4f97aea3b22f5e593ba2c0267546016b992dfadcd2fe944e55d

repository dependent.head.hackage
  url: https://cdn.tharkun.se/dependent-hackage/
  secure: True
  key-threshold: 3
  root-keys:
    1ad4d9522ed07750746d4c5fca5fe2dc72f47ba643f9eb337a7b332cb50db4c3
    650abe1aaf95bfe819c0b6d5f41f756ac71652ea3e62064ad4eb00805bcec45d
    fc14639fb76e8b8d3e6b9fcfbdc16c8a095483438642a8291a6da37c8d9643cb

active-repositories:
  hackage.haskell.org,
  head.hackage.ghc.haskell.org:merge,
  dependent.head.hackage:override
```

Fetch the overlay index, then build with a Dependent Haskell compiler:

```sh
cabal update dependent.head.hackage
cabal build -w /path/to/ghc/_build/stage1/bin/ghc
```

For local iteration before publishing, point Cabal directly at `_repo/package`:

```cabal
repository dependent.head.hackage
  url: file+noindex:///path/to/dependent-hackage/_repo/package
```

## Included packages

- Companion libraries and plugins: `dependent-base`, `dependent-obs-eq`, `dependent-proof-search`, `dependent-liquid-haskell-plugin`.
- Ecosystem tools (`subtrees/`): `fourmolu`, `cabal-gild`, `ghc-exactprint`, `liquidhaskell` (`liquid-fixpoint`, `liquidhaskell-boot`, `liquid-prelude`, `liquidhaskell`), and `haskell-language-server` (`hls-graph`, `hls-plugin-api`, `ghcide`, `haskell-language-server`).
- Upstream overrides (`_sources/`): GHC 10.1 compatibility patches (`Cabal-syntax`, `hiedb`, `hie-bios`, `lsp-types`, `lens-aeson`, `process-extras`, `rest-rewrite`, `sqlite-simple`, `th-abstraction`, `crypton`, `blaze-markup`, `serialise`, `text-show`, and transitive dependencies).

## Repository layout

- `manifest.toml`: Declares companion repositories (`../dependent-*` or `$DEPENDENT_CODE_DIR`) and multi-package `subtrees/*` forks.
- `subtrees/<pkg>/`: Holds third-party ecosystem packages (`fourmolu`, `cabal-gild`, `ghc-exactprint`, `liquidhaskell`, `haskell-language-server`).
- `_sources/<pkg>/<version>/meta.toml`: Stores Foliage-compatible release timestamps, upstream tarball URLs, and SHA-256 digests.
- `_sources/<pkg>/<version>/patches/*.patch`: Holds `patch -p1` diffs applied to upstream Hackage tarballs.
- `scripts/PublishAll.hs`: Packages normalized source tarballs and builds the TUF-signed static repository in `_repo/` with `hackage-repo-tool`.
- `scripts/build-repo.sh`: Runs `scripts/PublishAll.hs` with `runghc`.
- `scripts/subtree-helper.sh`: Imports or updates upstream repositories under `subtrees/`.
- `release.sh`: Builds `_repo/`, uploads tarballs, index, and TUF metadata in TUF-safe order to Cloudflare R2 (`https://cdn.tharkun.se/dependent-hackage/`), and purges cached mutable metadata.

## Build and verify locally

1. Build and sign `_repo/` (requires local TUF keys in `_keys/`, or generates ephemeral keys when `--ephemeral-keys` is set):

   ```sh
   ./scripts/build-repo.sh
   ```

   This writes `_repo/package/*.tar.gz`, `_repo/01-index.tar.gz`, and the TUF metadata files (`root.json`, `mirrors.json`, `snapshot.json`, `timestamp.json`).

2. Verify a subtree or patched package against Stage 1 GHC in `cabal.project.local` (gitignored):

   ```cabal
   with-compiler: /path/to/ghc/_build/stage1/bin/ghc
   repository dependent.head.hackage
     url: file+noindex:///path/to/dependent-hackage/_repo/package
   ```

## Publish to `cdn.tharkun.se`

Run `./release.sh` from the repository root:

```sh
./release.sh
```

`./release.sh` runs `./scripts/build-repo.sh`, uploads any new `_repo/package/*.tar.gz` archives to `r2://tharkun-cdn/dependent-hackage/package/`, uploads `01-index.tar.gz`, uploads `mirrors.json`, `root.json`, `snapshot.json`, and `timestamp.json` last, purges Cloudflare edge cache entries for the mutable index and JSON metadata, and verifies HTTP 200 responses from `https://cdn.tharkun.se/dependent-hackage/`.
Pass `--dry-run` to preview commands, `--no-build` to publish an existing `_repo/`, or `--force` to re-upload immutable package tarballs.

## Manage ecosystem subtrees

Import an upstream tag or branch into `subtrees/<name>`:

```sh
./scripts/subtree-helper.sh add fourmolu https://github.com/fourmolu/fourmolu.git v0.21.0.0
```

Edit and verify the package inside `subtrees/<name>`, then run `./release.sh` to re-index and publish the updated package.
