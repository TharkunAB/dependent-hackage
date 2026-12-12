# Build `cabal-dh` from source

This recipe builds Cabal-install 3.18.2.0 with Cabal 3.18.2.0, cabal-install-solver 3.18.1.0 and the overlay's Cabal-syntax 3.18.2.2. Use stock GHC 9.14.1 and Cabal-install 3.18.1.0 for the build. The resulting `cabal-dh` can select a Dependent Haskell compiler with `-w` when building user packages.

From this directory, fetch the inputs and verify their hashes. To use a local overlay archive, set `OVERLAY_DIST` to the absolute path of its `_dist` directory. You can also put any of the pinned archives in `src/` before running this block.

```sh
(
  set -eu
  mkdir -p src
  for package in Cabal-3.18.2.0 cabal-install-3.18.2.0 cabal-install-solver-3.18.1.0 semaphore-compat-2.0.1; do
    archive=$package.tar.gz
    if [ ! -f "src/$archive" ]; then
      curl -fLSs "https://hackage.haskell.org/package/$package/$archive" -o "src/$archive"
    fi
  done
  archive=Cabal-syntax-3.18.2.2.tar.gz
  if [ -n "${OVERLAY_DIST:-}" ]; then
    cp "$OVERLAY_DIST/$archive" "src/$archive"
  elif [ ! -f "src/$archive" ]; then
    curl -fLSs "https://dh-hackage.tharkun.se/package/$archive" -o "src/$archive"
  fi
  shasum -a 256 -c <<'HASHES'
0da948608f6bd6b37a1cd35990068ac390e3b192841677413757244cc3ff79ff  src/Cabal-3.18.2.0.tar.gz
8d0bb5f1f425b315299d8e5a3bbdabd6302a0bae0dc6d6631e9090111c125cfb  src/Cabal-syntax-3.18.2.2.tar.gz
1d55fea99bf82b2f4a2ae51bd47313167048ba05aac6290a30752d91cd5f7cb8  src/cabal-install-3.18.2.0.tar.gz
c6cb1247a8a5ddd65fb340a39a85751ad9caad0811bd3c1add734dfcd0592cc6  src/cabal-install-solver-3.18.1.0.tar.gz
ec8764d146db62e8a5dc56fa78fffd2487931235df0e16519c6f993c81420919  src/semaphore-compat-2.0.1.tar.gz
HASHES
)
```

Set the tool paths and check the plan with your cached Hackage index. If the index is missing, run `"$bootstrap_cabal" update hackage.haskell.org` before the dry run.

```sh
bootstrap_cabal=/path/to/cabal-3.18.1.0
ghc_bin=/path/to/ghc-9.14.1/bin
prefix=${CABAL_DH_PREFIX:-"$HOME/.local/cabal-dh"}

bootstrap() {
  action=$1
  shift
  GHC_ENVIRONMENT=- "$bootstrap_cabal" --store-dir="$PWD/store" "$action" \
    --project-file=cabal.project --builddir=dist --with-compiler="$ghc_bin/ghc" \
    --with-hc-pkg="$ghc_bin/ghc-pkg" -O0 --disable-shared "$@"
}
bootstrap build --offline --dry-run -j1 exe:cabal
```

Build and install under a separate name and prefix.

```sh
bootstrap build -j1 exe:cabal
binary=$(bootstrap list-bin -v0 exe:cabal)
mkdir -p "$prefix/bin"
install -m 755 "$binary" "$prefix/bin/cabal-dh"
```

From a package directory, run `"$prefix/bin/cabal-dh" check`. A manifest can put `GAcoDTs` in `default-extensions` and `Logical, LogicalData` in `other-extensions`. Use `LANGUAGE` pragmas in the modules that opt in to `other-extensions`. The checker should accept those spellings without an `unknown-extension` diagnostic. The version output still reports Cabal-install 3.18.2.0.
