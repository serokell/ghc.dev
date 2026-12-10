#!/usr/bin/env bash
# The JavaScript half of GHC's WebAssembly runtime, for the browser:
# dyld.mjs, post-link.mjs and prelude.mjs from the compiler's libdir, and
# browser_wasi_shim bundled into one module that dyld.mjs imports instead
# of fetching it from esm.sh.
#
# Usage: build-js-runtime.sh --out DIR --shim-src DIR
# Needs wasm32-wasi-ghc and esbuild on PATH.
set -euo pipefail

while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    --shim-src) shim_src=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done

libdir=$(wasm32-wasi-ghc --print-libdir)
mkdir -p "$out"
for f in dyld.mjs post-link.mjs prelude.mjs; do
  install -m 644 "$libdir/$f" "$out/$f"
done

esbuild "$shim_src/src/index.ts" --bundle --format=esm --log-level=warning \
  --outfile="$out/browser_wasi_shim.mjs"

esm='await import("https://esm.sh/gh/haskell-wasm/browser_wasi_shim")'
grep -qF "$esm" "$out/dyld.mjs" || {
  echo "dyld.mjs no longer imports browser_wasi_shim as expected" >&2
  exit 1
}
sed -i "s|${esm//\//\\/}|await import(\"./browser_wasi_shim.mjs\")|" "$out/dyld.mjs"
if grep -q 'esm\.sh' "$out"/*.mjs; then
  echo "the JS runtime still fetches from esm.sh" >&2
  exit 1
fi
