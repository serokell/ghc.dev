#!/usr/bin/env bash
# The Hackage packages that the playground offers, built as the boot
# packages are (shared libraries and their interfaces), for the rootfs:
#
#   <target>/libHS*.so       the libraries, to go next to the boot
#                            packages' (where dyld looks for a library's
#                            dependencies)
#   hackage/<unit>/          their interfaces (*.dyn_hi)
#   package.conf.d/*.conf    their entries for GHC's global package DB
#
# Usage: build-hackage.sh --out DIR --src DIR --packages "P1 P2 …"
#        [--allow-newer "P1, P2, …"]
#   --src: the output of fetch-hackage.sh
# Needs wasm32-wasi-cabal, wasm32-wasi-ghc-pkg and python3 on PATH.
set -euo pipefail

allow_newer=

while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    --src) src=$2; shift 2 ;;
    --packages) packages=$2; shift 2 ;;
    --allow-newer) allow_newer=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done

# No repository: every package is a local one.
export CABAL_DIR=$TMPDIR/cabal
mkdir -p "$CABAL_DIR"
cat > "$CABAL_DIR/config" <<EOF
jobs: \$ncpus
shared: True
library-for-ghci: False
library-stripping: False
executable-stripping: False
EOF

project=$TMPDIR/project
mkdir -p "$project"
cp -r "$src/src" "$project/src"
chmod -R u+w "$project"
cd "$project"
{
  echo "packages: src/*/*.cabal"
  echo "active-repositories: :none"
  for p in $(wasm32-wasi-ghc-pkg list --global --simple-output --names-only); do
    echo "constraints: $p installed"
  done
  echo "package *"
  echo "  ghc-options: -fobject-determinism"
  # For a GHC that the packages' bounds don't allow yet (flake.nix).
  if [[ -n $allow_newer ]]; then
    echo "allow-newer: $allow_newer"
  fi
} > cabal.project
cp "$src/cabal.project.freeze" .

# Local packages are copied into the store and built there, like ones from
# a repository; --lib leaves executables out.
# shellcheck disable=SC2086
wasm32-wasi-cabal install --lib --package-env "$TMPDIR/env" $packages

store=$(echo "$CABAL_DIR"/store/ghc-*)
target=$(cd "$(wasm32-wasi-ghc --print-libdir)" && echo wasm32-wasi-ghc-*)
mkdir -p "$out/$target" "$out/hackage" "$out/package.conf.d"
for conf in "$store"/package.db/*.conf; do
  unit=$(basename "$conf" .conf)
  # Only what the interpreter needs, as for the boot packages.
  cp "$store/$unit"/lib/*.so "$out/$target/"
  (
    cd "$store/$unit/lib"
    find . -type f -name '*.dyn_hi' -print0 | cpio --null --quiet -pd "$out/hackage/$unit"
  )
  # The paths, relative to the package DB, without "..", which dyld can't
  # follow (see assemble-rootfs.sh).
  python3 - "$conf" "$store/$unit" "$target" > "$out/package.conf.d/$unit.conf" <<'PY'
import re, sys
conf, unit_dir, target = sys.argv[1:]
unit = unit_dir.rsplit("/", 1)[1]
paths = {
    "import-dirs": f"${{pkgroot}}/hackage/{unit}",
    "library-dirs": f"${{pkgroot}}/hackage/{unit}",
    "library-dirs-static": f"${{pkgroot}}/hackage/{unit}",
    "dynamic-library-dirs": f"${{pkgroot}}/{target}",
}
# A field is a line that starts with its name, and the indented lines after.
fields = re.split(r"\n(?=\S)", open(conf).read().strip())
for field in fields:
    name = field.split(":", 1)[0]
    if name in paths:
        print(f"{name}: {paths[name]}")
    elif unit_dir not in field:  # data-dir, haddock-*: not in the rootfs
        print(field)
PY
done

if grep -rlI -e "$TMPDIR" -e /nix/store "$out/package.conf.d"; then
  echo "build paths remain in the package DB (above)" >&2
  exit 1
fi
