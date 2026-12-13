#!/usr/bin/env bash
# Writes the lock file of the Hackage packages that the playground offers:
# every package that cabal's plan takes from Hackage, as of the index state,
# with the hashes that Nix fetches them by, and the flags that cabal chose.
#
# Boot packages are held at the versions that come with GHC, so that the
# Hackage packages link against the ones in the rootfs.
#
# Run as `nix run .#lockHackage` after changing the packages or the index
# state in flake.nix, which passes them. Uses the network, and the cabal
# directory of wasm32-wasi-cabal (~/.ghc-wasm/.cabal), for its index.
#
# Usage: lock-hackage.sh --out FILE --index-state TIME --packages "P1 P2 …"
#        [--allow-newer "P1, P2, …"]
# Needs wasm32-wasi-cabal, wasm32-wasi-ghc-pkg, curl and python3 on PATH.
set -euo pipefail

allow_newer=

while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    --index-state) index_state=$2; shift 2 ;;
    --packages) packages=$2; shift 2 ;;
    --allow-newer) allow_newer=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done

out=$(realpath -m "$out")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

wasm32-wasi-cabal update "hackage.haskell.org,$index_state"

# A package that depends on the ones offered, for cabal to solve.
mkdir "$work/project"
cd "$work/project"
{
  echo "cabal-version: 3.0"
  echo "name: playground-packages"
  echo "version: 0"
  echo "library"
  echo "  build-depends: ${packages// /, }"
} > playground-packages.cabal
{
  echo "packages: ."
  echo "index-state: $index_state"
  for p in $(wasm32-wasi-ghc-pkg list --global --simple-output --names-only); do
    echo "constraints: $p installed"
  done
  # For a GHC that the packages' bounds don't allow yet (flake.nix).
  if [[ -n $allow_newer ]]; then
    echo "allow-newer: $allow_newer"
  fi
} > cabal.project
wasm32-wasi-cabal freeze
wasm32-wasi-cabal build --dry-run all >/dev/null

# Every package the plan takes from Hackage, including those that only a
# package's tests or internal libraries need: the build solves again, and
# the solver considers every component.
cd "$work"
python3 - "$index_state" "$packages" project/dist-newstyle/cache/plan.json project/cabal.project.freeze \
  > "$work/lock.json" <<'EOF'
import base64, hashlib, json, re, subprocess, sys

index_state, packages, plan, freeze = sys.argv[1:]
hackage = "https://hackage.haskell.org/package"

def curl(url, *args):
    return subprocess.run(["curl", "-fsSL", "--retry", "3", *args, url], check=True, capture_output=True).stdout

def sri(digest):
    return "sha256-" + base64.b64encode(digest).decode()

# The flags cabal chose: "pkg +a -b" lines.
flags = {}
for m in re.finditer(r"^\s*(?:constraints:\s*)?([A-Za-z0-9-]+)((?: [+-][A-Za-z0-9_-]+)+),?$", open(freeze).read(), re.M):
    flags[m[1]] = m[2].strip()

ids = sorted({(u["pkg-name"], u["pkg-version"])
              for u in json.load(open(plan))["install-plan"]
              if (u.get("pkg-src") or {}).get("type") == "repo-tar"})
if not ids:
    sys.exit("the plan takes nothing from Hackage")

sources = []
for name, version in ids:
    pkg = f"{name}-{version}"
    print(pkg, file=sys.stderr)
    # The latest revision of the .cabal file as of the index state, which is
    # the one that cabal solved with.
    revisions = json.loads(curl(f"{hackage}/{pkg}/revisions/", "-H", "Accept: application/json"))
    revision = max((r for r in revisions if r["time"] <= index_state), key=lambda r: r["number"])
    source = {
        "name": name,
        "version": version,
        "hash": sri(hashlib.sha256(curl(f"{hackage}/{pkg}/{pkg}.tar.gz")).digest()),
        "revision": revision["number"],
        "cabalHash": sri(bytes.fromhex(revision["sha256"])),
    }
    if name in flags:
        source["flags"] = flags[name]
    sources.append(source)

json.dump({"indexState": index_state, "packages": packages, "sources": sources}, sys.stdout, indent=2)
print()
EOF
mv "$work/lock.json" "$out"
