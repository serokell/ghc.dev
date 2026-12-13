#!/usr/bin/env bash
# One compiler's bundle, which the playground downloads:
#
#   rootfs-<sha256-12>.tgz      the rootfs, named by its hash (not .tar.gz:
#                               servers send that with Content-Encoding: gzip)
#   bundle.json                 what the playground shows and needs, below
#   wasm/                       the JS runtime
#
# bundle.json: { id, ghcVersion, release, rootfs, size, indexState, packages },
# where release is what the playground calls the GHC: --release if given,
# else its version up to the patch (9.14.1.20261206 -> 9.14.1); packages
# lists what a program can import, as { name, version, hackage }.
# indexState is null for a compiler without Hackage packages.
#
# Usage: pack-bundle.sh --out DIR --tree DIR --js DIR --id ID [--release NAME]
#        [--index-state TIME]
# Needs wasm32-wasi-ghc and python3 on PATH.
set -euo pipefail

index_state=
release=
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    --tree) tree=$2; shift 2 ;;
    --js) js=$2; shift 2 ;;
    --id) id=$2; shift 2 ;;
    --release) release=$2; shift 2 ;;
    --index-state) index_state=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done

ghc_version=$(wasm32-wasi-ghc --numeric-version)
release=${release:-$(cut -d. -f1-3 <<< "$ghc_version")}
mkdir -p "$out"
tmp="$out/rootfs.tgz.tmp"
LC_ALL=C tar -C "$tree" --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner \
  --format=gnu -cf - . | gzip -n -9 > "$tmp"
sha=$(sha256sum "$tmp" | cut -c1-12)
rootfs="rootfs-$sha.tgz"
mv "$tmp" "$out/$rootfs"

python3 - "$tree/ghc/lib/package.conf.d" "$id" "$ghc_version" "$release" "$rootfs" "$(stat -c %s "$out/$rootfs")" "$index_state" \
  > "$out/bundle.json" <<'PY'
import json, pathlib, re, sys

db, id, ghc_version, release, rootfs, size, index_state = sys.argv[1:]
packages = []
for conf in sorted(pathlib.Path(db).glob("*.conf")):
    # A field is a line that starts with its name, and the indented lines after.
    fields = {}
    for field in re.split(r"\n(?=\S)", conf.read_text().strip()):
        name, _, value = field.partition(":")
        fields[name] = value.strip()
    # Only what a program can import: an exposed package's main library
    # with modules. That leaves out the ghc package, which is hidden, the
    # RTS, and sublibraries such as vector's benchmarks.
    if fields.get("exposed") != "True" or "lib-name" in fields or not fields.get("exposed-modules"):
        continue
    packages.append({
        "name": fields["name"],
        "version": fields["version"],
        # build-hackage.sh puts the Hackage packages' interfaces there.
        "hackage": "${pkgroot}/hackage/" in fields.get("import-dirs", ""),
    })
packages.sort(key=lambda p: p["name"].lower())
json.dump({
    "id": id,
    "ghcVersion": ghc_version,
    "release": release,
    "rootfs": rootfs,
    "size": int(size),
    "indexState": index_state or None,
    "packages": packages,
}, sys.stdout, indent=2)
print()
PY

mkdir -p "$out/wasm"
cp "$js"/*.mjs "$out/wasm/"
