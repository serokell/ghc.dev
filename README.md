Specify a path to GHC in `cabal.project.local`, for example:

```
with-compiler: /Users/int-index/.stack/programs/x86_64-osx/ghc-8.6.4/bin/ghc
```

Then generate `out/index.html` and `out/playground/` with:

```
make
```

The playground needs the compiler bundles, which `make` copies from
`playground/frontend/public` (see below). `nix build` makes the site as
deployed, with the bundles and every file named by its hash.

For a different output directory `CUSTOM_OUT`:

```
cabal v2-run ghc-dev-webgen CUSTOM_OUT
```

## Preview the site locally

Run `nix run .#serve` to preview the full site at <http://127.0.0.1:8080/>.
Nix builds the site if needed and Caddy serves it directly from the Nix store.

To use a different port, run `nix run .#serve -- 9090`.
Stop any other server on that port first. Caddy uses `SO_REUSEPORT`, so Linux can load-balance connections between both servers.

## Playground

The playground at `/playground/` is a Svelte app in `playground/frontend/`,
built with Vite. It needs Node.js (included in `nix develop`). To work on
it with live reloading:

```
cd playground/frontend
npm install
npm run dev
```

`npm run check` type-checks it. After changing its dependencies, update
`npmDepsHash` in `flake.nix` to the hash that this prints:

```
nix shell --inputs-from . nixpkgs#prefetch-npm-deps -c prefetch-npm-deps playground/frontend/package-lock.json
```

GHC runs in the visitor's browser: GHC compiled to WebAssembly, in a Web
Worker. The playground offers several compilers (`compilers` in `flake.nix`):
GHC 9.14, 9.12 and 10.0 (an alpha), each with or without packages from
Hackage. Each is a
bundle that the page downloads when it is picked, built from `playground/driver/`
and `nix/`; `.#wasmBundle` has them all, with `bundles.json` listing them, and
the site serves it next to the playground. There, every file but
`index.html` is named by its hash, so that browsers can keep them: the list
is `bundles-<hash>.json`, which `index.html` names. For the dev server, link it into
`public/`, which Vite serves:

```
nix build .#wasmBundle -o playground/frontend/public
```

The packages from Hackage (`hackagePackages` in `flake.nix`, as of
`hackageIndexState`) are built for WebAssembly with their dependencies,
once per GHC. Nix fetches them by the hashes in `nix/hackage-<ver>.json`.
After changing the packages or the index state, regenerate them from the
repository's root:

```
nix run .#lockHackage-9_14
nix run .#lockHackage-9_12
nix run .#lockHackage-10_0
```

For a GHC that the packages don't support yet (`headHackageGhcs`), they are
built as head.hackage builds them: with its patches, and with newer boot
packages allowed.

`nix flake check` runs `tests/smoke.mjs` for each compiler, booting its
bundle in Node the way the browser does and checking loading, running and
GHCi. To run it by hand for one:
`node tests/smoke.mjs $(nix build .#wasmBundle-9_12-packages --print-out-paths)`.
How the playground works is in `playground/DESIGN.md`, and what it
doesn't fix is in `playground/WONTFIX.md`.
