#!/usr/bin/env bash
# Every compiler's bundle (pack-bundle.sh), in the layout that the site
# serves next to the playground. Every file but bundles.json is named by a
# hash of its contents, so that a browser may keep it forever:
#
#   rootfs-<sha256-12>.tgz      the compilers' rootfs layers, a layer that
#                               two compilers share once
#   wasm-<sha256-12>/           each JS runtime, shared by the compilers
#                               that have the same one
#   bundles-<sha256-12>.json    [bundle.json of each, plus "wasm": its JS
#                               runtime's directory], in the menu's order
#   bundles.json                the same, for the dev server; the site
#                               names bundles-<sha256-12>.json in its
#                               index.html instead
#
# Usage: combine-bundles.sh --out DIR BUNDLE…
# Needs python3 on PATH.
set -euo pipefail

bundles=()
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    *) bundles+=("$1"); shift ;;
  esac
done

# A hash of a directory's files: their names and contents.
dir_hash() {
  (cd "$1" && sha256sum -- *) | sha256sum | cut -c1-12
}

mkdir -p "$out"
wasm_dirs=()
for bundle in "${bundles[@]}"; do
  for layer in $(python3 -c 'import json, sys; print(*(l["file"] for l in json.load(open(sys.argv[1]))["rootfs"]))' "$bundle/bundle.json"); do
    install -m 644 "$bundle/$layer" "$out/$layer"
  done
  wasm="wasm-$(dir_hash "$bundle/wasm")"
  if [[ ! -d $out/$wasm ]]; then
    mkdir "$out/$wasm"
    install -m 644 "$bundle"/wasm/*.mjs "$out/$wasm/"
  fi
  wasm_dirs+=("$wasm/")
done

python3 - "${bundles[@]}" -- "${wasm_dirs[@]}" > "$out/bundles.json" <<'PY'
import json, sys

args = sys.argv[1:]
split = args.index("--")
compilers = [
    {**json.load(open(f"{bundle}/bundle.json")), "wasm": wasm}
    for bundle, wasm in zip(args[:split], args[split + 1:])
]
json.dump(compilers, sys.stdout, indent=2)
print()
PY

cp "$out/bundles.json" "$out/bundles-$(sha256sum "$out/bundles.json" | cut -c1-12).json"
