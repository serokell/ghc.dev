#!/usr/bin/env bash
# The driver, libplayground.so: GHC as a library that the worker calls.
#
# Usage: build-driver.sh --out DIR --src DIR
# Needs wasm32-wasi-ghc on PATH.
set -euo pipefail

while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    --src) src=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done

build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT
mkdir -p "$out"
wasm32-wasi-ghc -package-env - -package ghc -package containers \
  -shared -dynamic -fPIC \
  -Wall -Werror -fobject-determinism \
  -outputdir "$build" \
  "$src/Playground.hs" -o "$out/libplayground.so"
