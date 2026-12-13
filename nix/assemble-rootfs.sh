#!/usr/bin/env bash
# The file system that GHC sees in the browser:
#
#   ghc/lib/           the compiler's libdir, pruned to what the interpreter needs,
#                      with the Hackage packages added if given (build-hackage.sh)
#   clib/              the C libraries that the RTS and the libraries link against
#   libplayground.so   the driver
#
# Usage: assemble-rootfs.sh --out DIR --driver DIR [--hackage DIR] --sysroot DIR
# Needs wasm32-wasi-ghc and wasm32-wasi-ghc-pkg on PATH.
set -euo pipefail

while [[ $# -gt 0 ]]; do
  case $1 in
    --out) out=$2; shift 2 ;;
    --driver) driver=$2; shift 2 ;;
    --hackage) hackage=$2; shift 2 ;;
    --sysroot) sysroot=$2; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done

libdir=$(wasm32-wasi-ghc --print-libdir)
mkdir -p "$out/ghc/lib" "$out/clib"

# The libdir must be called lib: the package DB refers to it as ${pkgroot}/../lib.
(
  cd "$libdir"
  find -L . \( -path ./doc -o -path ./html -o -path ./latex \) -prune -o -type f \( \
      \( -name '*.so' ! -name '*_p-ghc*.so' \) \
      -o -name '*.dyn_hi' \
      -o -name 'DerivedConstants.h' \
      -o -path './package.conf.d/*.conf' \
      -o -name settings -o -name 'llvm-*' \
      -o -path './targets/*.target' \
    \) -print0 \
  | cpio --null --quiet -pdL "$out/ghc/lib"
)
if [[ -n ${hackage:-} ]]; then
  cp -r "$hackage"/. "$out/ghc/lib/"
fi
chmod -R u+w "$out"

# Store paths mean nothing in the browser (the C toolchain in settings, or
# from 10.0 in targets/default.target, the C++ library in the package DB);
# the interpreter never uses them.
find "$out/ghc/lib" -maxdepth 2 \( -name settings -o -name '*.target' -o -name '*.conf' \) -print0 \
  | xargs -0 sed -i -E 's|/nix/store/[a-z0-9]{32}-[^/" ]*|/unavailable|g'
# Nor can dyld follow "..": GHC passes it a library's path as the package DB
# has it, and the boot packages have ${pkgroot}/../lib, which is ${pkgroot}.
sed -i 's|\${pkgroot}/\.\./lib/|${pkgroot}/|g' "$out"/ghc/lib/package.conf.d/*.conf
# unix asks for libdl, which GHC then looks for where it isn't (dyld has it
# in clib, and loads it with libHSunix.so, which needs it), and fails to
# load anything that depends on unix.
sed -i -E 's/^(extra-libraries:.*) dl\b/\1/' "$out"/ghc/lib/package.conf.d/unix-*.conf
# Likewise libc++ and libc++abi, which 9.12 looks for as liblibc++abi.so,
# with a warning that any program using a package that needs them prints.
# dyld loads them with the libraries that need them.
sed -i -E '/^extra-libraries:/d' "$out"/ghc/lib/package.conf.d/system-cxx-std-lib-*.conf
wasm32-wasi-ghc-pkg --global-package-db "$out/ghc/lib/package.conf.d" recache

for lib in libc.so libc++.so libc++abi.so libdl.so libffi.so; do
  install -m 644 "$sysroot/lib/wasm32-wasi/$lib" "$out/clib/$lib"
done

install -m 644 "$driver/libplayground.so" "$out/libplayground.so"

if grep -rlI /nix/store "$out"; then
  echo "store paths remain in the rootfs (above)" >&2
  exit 1
fi
