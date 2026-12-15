# dependent-hackage

`dependent-hackage` is the static Hackage overlay repository for [Dependent Haskell (`TharkunAB/dependent-ghc`)](https://github.com/TharkunAB/dependent-ghc) (GHC 10.1).
It layers Dependent Haskell companion libraries, patched ecosystem tools, and source overrides on top of central Hackage and `head.hackage`.
The signed static repository is served at `https://dh-hackage.tharkun.se/`.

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
  url: https://dh-hackage.tharkun.se/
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

Fetch the overlay index, then build with a Dependent Haskell compiler (`TharkunAB/dependent-ghc`):

```sh
cabal update dependent.head.hackage
cabal build -w /path/to/dependent-ghc/_build/stage1/bin/ghc
```

For local iteration before publishing, point Cabal directly at `_repo/package`:

```cabal
repository dependent.head.hackage
  url: file+noindex:///path/to/dependent-hackage/_repo/package
```

## Dependent Haskell tools

Use [the cabal-dh build instructions](cabal-dh/README.md) to build a
separate Cabal executable with Cabal-syntax 3.18.2.2. It recognises
`LogicalData`, `Logical` and `GAcoDTs` in package descriptions. An
existing Cabal executable keeps the parser that it was built with.

Build Fourmolu 0.21.0.2 with the same compiler that you use for your
project. Cabal selects the copattern printer when that compiler supports
`GAcoDTs`. Enable the syntax in the module or in `default-extensions`.
For a standalone file you can also pass `--ghc-opt=-XGAcoDTs`.

## Included packages

- Companion libraries ([`TharkunAB/dependent-libraries`](https://github.com/TharkunAB/dependent-libraries) and [`TharkunAB/cfta`](https://github.com/TharkunAB/cfta)): `dependent-base`, `dependent-math`, `dependent-containers`, `dependent-linear`, `dependent-array`, `dependent-transformers`, `dependent-mtl`, `dependent-stm`, and `cfta` (`cfta:egraph` proof-producing and slotted e-graphs).
- Companion plugins ([`TharkunAB/dependent-plugins`](https://github.com/TharkunAB/dependent-plugins), [`dependent-proof-search`](https://github.com/TharkunAB/dependent-proof-search), and [`core-eqsat-plugin`](https://github.com/TharkunAB/core-eqsat-plugin)): `dependent-obs-eq`, `dependent-liquid-haskell-plugin`, `dependent-eqsat`, `dependent-proof-search`, and `core-eqsat-plugin`.
- Ecosystem tools (`subtrees/`): `fourmolu`, `cabal-gild`, `ghc-exactprint`, `liquidhaskell` (`liquid-fixpoint`, `liquidhaskell-boot`, `liquid-prelude`, `liquidhaskell`), and `haskell-language-server` (`hls-graph`, `hls-plugin-api`, `ghcide`, `haskell-language-server`).
- Upstream overrides (`_sources/`): GHC 10.1 compatibility patches (`Cabal-syntax`, `hiedb`, `hie-bios`, `lsp-types`, `lens-aeson`, `process-extras`, `rest-rewrite`, `sqlite-simple`, `th-abstraction`, `crypton`, `blaze-markup`, `serialise`, `text-show`, and transitive dependencies).

## Repository layout

- `manifest.toml`: Declares companion repositories (`../dependent-*` or `$DEPENDENT_CODE_DIR`) and multi-package `subtrees/*` forks.
- `subtrees/<pkg>/`: Holds third-party ecosystem packages (`fourmolu`, `cabal-gild`, `ghc-exactprint`, `liquidhaskell`, `haskell-language-server`).
- `_sources/<pkg>/<version>/meta.toml`: Stores Foliage-compatible release timestamps, upstream tarball URLs, and SHA-256 digests.
- `_sources/<pkg>/<version>/patches/*.patch`: Holds `patch -p1` diffs applied to upstream Hackage tarballs.
- `scripts/PublishAll.hs`: Packages normalized source tarballs, optionally builds cross-linked Haddock trees (`--haddock`, `--with-ghc PATH`) into `_dist/docs/<pkg>-<ver>/`, copies valid Haddock trees into `_repo/package/<pkg>-<ver>/docs/`, and builds the TUF-signed static repository in `_repo/` with `hackage-repo-tool`.
- `scripts/build-repo.sh`: Runs `scripts/PublishAll.hs` with `runghc` (`--haddock`, `--no-haddock`, `--with-ghc PATH`, `--validate-only`).
- `scripts/subtree-helper.sh`: Imports or updates upstream repositories under `subtrees/`.
- `release.sh`: Builds `_repo/` with `--haddock` enabled by default, uploads tarballs, `.stamp`-checked parallel Haddock documentation (`xargs -0 -P8`), `index.html`, index, and TUF metadata in TUF-safe order to Cloudflare R2 (`r2://dh-hackage/` at `https://dh-hackage.tharkun.se/`), and purges cached mutable metadata.

## Build and verify locally

1. Build and sign `_repo/` (requires local TUF keys in `_keys/`; pass `--haddock` to also generate companion Haddock HTML using `$DEPENDENT_GHC` or `--with-ghc PATH`):

   ```sh
   ./scripts/build-repo.sh --haddock
   ```

   This writes `_repo/package/*.tar.gz`, `_repo/package/<pkg>-<ver>/docs/`, `_repo/index.html`, `_repo/01-index.tar.gz`, and the TUF metadata files (`root.json`, `mirrors.json`, `snapshot.json`, `timestamp.json`).

2. Verify a subtree or patched package against Stage 1 GHC in `cabal.project.local` (gitignored):

   ```cabal
   with-compiler: /path/to/dependent-ghc/_build/stage1/bin/ghc
   repository dependent.head.hackage
     url: file+noindex:///path/to/dependent-hackage/_repo/package
   ```

## Publish to `dh-hackage.tharkun.se`

Run `./release.sh` from the repository root:

```sh
./release.sh
```

`./release.sh` runs `./scripts/build-repo.sh --haddock`, uploads any new `_repo/package/*.tar.gz` archives and `.stamp`-checked `_repo/package/*/docs/**` trees to `r2://dh-hackage/`, uploads `index.html`, `cabal.project.snippet`, and `01-index.tar.gz`, uploads `mirrors.json`, `root.json`, `snapshot.json`, and `timestamp.json` last, purges Cloudflare edge cache entries on `tharkun.se`, verifies HTTP 200 responses from `https://dh-hackage.tharkun.se/`, and garbage-collects orphaned tarballs and stale Haddock files from R2.
Pass `--dry-run` to preview uploads and R2 garbage collection, `--no-build` to publish an existing `_repo/`, `--no-haddock` to skip Haddock generation while preserving existing active-package docs in R2, `--no-gc` to skip R2 garbage collection, `--force` to re-upload immutable package tarballs and docs, or `--legacy-cdn` to mirror to `https://cdn.tharkun.se/dependent-hackage/`.

## Manage ecosystem subtrees

Import an upstream tag or branch into `subtrees/<name>`:

```sh
./scripts/subtree-helper.sh add fourmolu https://github.com/fourmolu/fourmolu.git v0.21.0.0
```

Edit and verify the package inside `subtrees/<name>`, then run `./release.sh` to re-index and publish the updated package.
