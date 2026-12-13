#!/usr/bin/env bash
# One compiler's bundle, which the playground downloads:
#
#   rootfs-<sha256-12>.tgz      the rootfs in layers, each named by its hash
#                               (not .tar.gz: servers send that with
#                               Content-Encoding: gzip)
#   bundle.json                 what the playground shows and needs, below
#   wasm/                       the JS runtime
#
# The rootfs is two layers, the compiler and the driver (libplayground.so),
# so that a new driver doesn't make the browser download the compiler again.
# With --base, those are the base tree's, and a third has the files of the
# tree that the base lacks or has otherwise. A compiler with packages has
# the one without as its base, so the two share the first two layers, which
# a browser then downloads once.
#
# bundle.json: { id, ghcVersion, release, rootfs, size, indexState, packages },
# where release is what the playground calls the GHC: --release if given,
# else its version up to the patch (9.14.1.20261206 -> 9.14.1); rootfs
# lists the layers, as { file, size }, to unpack in order, and size is
# theirs added up; packages lists what a program can import, as
# { name, version, hackage }. indexState is null for a compiler without
# Hackage packages.
#
# Usage: pack-bundle.sh --out DIR --tree DIR [--base DIR] --js DIR --id ID
#        [--release NAME] [--index-state TIME]
# Needs wasm32-wasi-ghc and python3 on PATH.
set -euo pipefail

index_state=
release=
base=
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    --tree) tree=$2; shift 2 ;;
    --base) base=$2; shift 2 ;;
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
layers=()
# A layer: the files of DIR that the arguments after it name, as tar takes
# them.
pack() {
  local dir=$1 tmp="$out/rootfs.tgz.tmp" name
  shift
  LC_ALL=C tar -C "$dir" --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner \
    --format=gnu -cf - "$@" | gzip -n -9 > "$tmp"
  name="rootfs-$(sha256sum "$tmp" | cut -c1-12).tgz"
  mv "$tmp" "$out/$name"
  layers+=("$name")
}
files() {
  (cd "$1" && find . -type f | sort)
}
# The compiler, then the driver.
pack_base() {
  pack "$1" --exclude=./libplayground.so .
  pack "$1" ./libplayground.so
}
if [[ -n $base ]]; then
  # A layer adds and replaces files, but can't remove them.
  if comm -23 <(files "$base") <(files "$tree") | grep .; then
    echo "the base has files that the tree doesn't (above)" >&2
    exit 1
  fi
  pack_base "$base"
  list=$(mktemp)
  files "$tree" | while IFS= read -r f; do
    cmp -s "$tree/$f" "$base/$f" || printf '%s\0' "$f"
  done > "$list"
  pack "$tree" --null -T "$list"
else
  pack_base "$tree"
fi

python3 - "$out" "$tree/ghc/lib/package.conf.d" "$id" "$ghc_version" "$release" "$index_state" "${layers[@]}" \
  > "$out/bundle.json" <<'PY'
import json, os, pathlib, re, sys

out, db, id, ghc_version, release, index_state, *layers = sys.argv[1:]
rootfs = [{"file": f, "size": os.path.getsize(os.path.join(out, f))} for f in layers]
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
    "size": sum(layer["size"] for layer in rootfs),
    "indexState": index_state or None,
    "packages": packages,
}, sys.stdout, indent=2)
print()
PY

mkdir -p "$out/wasm"
cp "$js"/*.mjs "$out/wasm/"
