{
  description = "ghc-dev";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

    terranix = {
      url = "github:terranix/terranix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    serokell-nix = {
      url = "github:serokell/serokell.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # WebAssembly GHC bindists, for the playground. Inputs from
    # gitlab.haskell.org are fetched with git to work around a misconfigured
    # bot check.
    ghc-wasm-meta.url = "git+https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta.git";
    # The WASI implementation that GHC's dyld.mjs uses in the browser, at
    # the fork it otherwise fetches from esm.sh.
    browser-wasi-shim = {
      url = "github:haskell-wasm/browser_wasi_shim";
      flake = false;
    };
    # Patches to Hackage packages for GHCs that they don't support yet.
    head-hackage = {
      url = "git+https://gitlab.haskell.org/ghc/head.hackage.git";
      flake = false;
    };

  };

  outputs =
    { self, nixpkgs, serokell-nix, terranix, ghc-wasm-meta, browser-wasi-shim, head-hackage }:
    let
      system = "x86_64-linux";
      ghc = "ghc912";
      pkgs = import nixpkgs {
        inherit system;
        config.allowUnfreePredicate = pkg: builtins.elem (pkg.pname) [ "terraform" ];
      };
      haskellPackages =
        pkgs.haskell.packages.${ghc}.extend(hself: hsuper: {
          ghc-dev-webgen = haskellPackages.callCabal2nix "ghc-dev-webgen" "${self}/src/" {};
        });
      lib = pkgs.lib;
      # The WebAssembly GHCs that run in the playground, with their toolchains
      # (wasi-sdk, node, wasmtime), by major version.
      wasmGhcs = {
        # ghc-wasm-meta leaves the shebangs of 10.0's dyld.mjs and
        # post-link.mjs to patchShebangs, which can't find node, so the
        # external interpreter (dyld.mjs) doesn't start, and nor does
        # Template Haskell. With the GHC that it fixes ahead, the rest of the
        # toolchain as it is.
        "10.0" =
          let
            ghc = ghc-wasm-meta.packages.${system}.wasm32-wasi-ghc-10_0.overrideAttrs (old: {
              preConfigure = ''
                substituteInPlace lib/dyld.mjs lib/post-link.mjs --replace-fail "/usr/bin/env" "${pkgs.coreutils}/bin/env"
              '' + old.preConfigure;
            });
          in pkgs.symlinkJoin {
            name = "ghc-wasm";
            paths = [ ghc ghc-wasm-meta.packages.${system}.all_10_0 ];
          };
        "9.14" = ghc-wasm-meta.packages.${system}.all_9_14;
        "9.12" = ghc-wasm-meta.packages.${system}.all_9_12;
      };
      # The release a GHC is built on, where its version doesn't say:
      # ghc-wasm-meta builds a branch past the release (and the haskell-wasm
      # fork's commits), and a branch before its first release, such as
      # 10.0's alphas, has the version x.y.0. Otherwise the playground names
      # 9.14.1.20261206 as 9.14.1. On updating ghc-wasm-meta, see which tag
      # `ghc --info`'s commit is past.
      releases = {
        "10.0" = "10.0.1-alpha2";
      };
      # The compilers that the playground offers, in the order of its menu;
      # the first is the default. A compiler's id goes in links, so it stays.
      compilers = [
        { id = "9.14"; ghc = "9.14"; hackage = false; }
        { id = "9.14+packages"; ghc = "9.14"; hackage = true; }
        { id = "9.12"; ghc = "9.12"; hackage = false; }
        { id = "9.12+packages"; ghc = "9.12"; hackage = true; }
        { id = "10.0"; ghc = "10.0"; hackage = false; }
        { id = "10.0+packages"; ghc = "10.0"; hackage = true; }
      ];
      # Whether any of a GHC's compilers offers the Hackage packages: only
      # then does it have a lock file, and Hackage builds.
      hasHackage = ghc: lib.any (c: c.ghc == ghc && c.hackage) compilers;
      # "9.14+packages" -> "9_14-packages", for attribute names.
      attrName = id: builtins.replaceStrings [ "." "+" ] [ "_" "-" ] id;
      wasiSdk = ghc-wasm-meta.packages.${system}.wasi-sdk;
      # Runs one of the scripts under nix/, which take their inputs as
      # arguments and write only to --out.
      runScript = name: { inputs ? [ ], script, args ? "" }:
        pkgs.runCommand name {
          nativeBuildInputs = inputs;
          env = { LC_ALL = "C"; SOURCE_DATE_EPOCH = "0"; };
        } ''
          export HOME=$TMPDIR
          bash ${script} --out "$out" ${args}
        '';
      # The Hackage packages that the playground offers, besides the boot
      # packages, as of the index state.
      hackagePackages = "vector unordered-containers hashable primitive random QuickCheck aeson lens singletons singletons-th singletons-base";
      hackageIndexState = "2026-12-01T00:00:00Z";
      # The GHCs that the Hackage packages don't support yet, which build
      # them as head.hackage does: with its patches, and with newer boot
      # packages allowed, as it doesn't bump their bounds (allowNewerPkgs
      # in its ci/MakeConstraints.hs).
      headHackageGhcs = [ "10.0" ];
      headHackageAllowNewer = "base, template-haskell, ghc, ghc-prim, integer-gmp, ghc-bignum, time, binary, bytestring, Cabal, containers, deepseq, text, ghc-boot, ghc-boot-th";
      # Everything built with one GHC: the parts that its compilers share.
      perGhc = lib.mapAttrs (ghc: wasm:
        let
          suffix = attrName ghc;
          headHackage = lib.elem ghc headHackageGhcs;
          allowNewerArg = lib.optionalString headHackage " --allow-newer '${headHackageAllowNewer}'";
          lockFile = ./nix + "/hackage-${ghc}.json";
          # The sources of the Hackage packages and their dependencies', from
          # the lock file that `nix run .#lockHackage-<ver>` writes
          # (nix/lock-hackage.sh). Each GHC has its own, since the boot
          # packages that the solver holds fixed differ.
          hackageLock =
            let lock = builtins.fromJSON (builtins.readFile lockFile);
            in assert lib.assertMsg
              (lock.packages == hackagePackages && lock.indexState == hackageIndexState)
              "nix/hackage-${ghc}.json is for other packages or another index state: run `nix run .#lockHackage-${suffix}`";
              lock;
          # Each package unpacked, with its .cabal file at the locked
          # revision and head.hackage's patch if it has one (made against
          # the first revision: should a later one conflict, patch fails),
          # and the versions and flags to build them with.
          hackageSrc = pkgs.runCommand "ghc-playground-hackage-src-${ghc}" { } (''
            mkdir -p "$out/src"
          '' + lib.concatMapStrings (p:
            let
              id = "${p.name}-${p.version}";
              sdist = pkgs.fetchurl {
                url = "https://hackage.haskell.org/package/${id}/${id}.tar.gz";
                inherit (p) hash;
              };
              cabal = pkgs.fetchurl {
                url = "https://hackage.haskell.org/package/${id}/revision/${toString p.revision}.cabal";
                hash = p.cabalHash;
              };
            in ''
              tar -xzf ${sdist} -C "$out/src"
              install -m 644 ${cabal} "$out/src/${id}/${p.name}.cabal"
            '' + lib.optionalString (headHackage && builtins.pathExists "${head-hackage}/patches/${id}.patch") ''
              patch -p1 -d "$out/src/${id}" < ${head-hackage}/patches/${id}.patch
            '' + ''
              echo "constraints: any.${p.name} ==${p.version}" >> "$out/cabal.project.freeze"
            '' + lib.optionalString (p ? flags) ''
              echo "constraints: ${p.name} ${p.flags}" >> "$out/cabal.project.freeze"
            '') hackageLock.sources);
        in {
          inherit wasm;
          jsRuntime = runScript "ghc-playground-js-runtime-${ghc}" {
            inputs = [ wasm pkgs.esbuild ];
            script = ./nix/build-js-runtime.sh;
            args = "--shim-src ${browser-wasi-shim}";
          };
          driver = runScript "ghc-playground-driver-${ghc}" {
            inputs = [ wasm ];
            script = ./nix/build-driver.sh;
            args = "--src ${./playground/driver}";
          };
        } // lib.optionalAttrs (hasHackage ghc) {
          inherit hackageSrc;
          hackage = runScript "ghc-playground-hackage-${ghc}" {
            inputs = [ wasm pkgs.cpio pkgs.python3 ];
            script = ./nix/build-hackage.sh;
            args = "--src ${hackageSrc} --packages '${hackagePackages}'" + allowNewerArg;
          };
          lockHackage = pkgs.writeShellApplication {
            name = "lock-hackage-${suffix}";
            runtimeInputs = [ wasm pkgs.python3 pkgs.curl ];
            text = ''
              bash ${./nix/lock-hackage.sh} --out nix/hackage-${ghc}.json \
                --index-state ${hackageIndexState} --packages '${hackagePackages}'${allowNewerArg}
            '';
          };
        }) wasmGhcs;
      # A GHC's rootfs, with the Hackage packages or without.
      mkRootfs = ghc: hackage:
        let g = perGhc.${ghc};
        in runScript "ghc-playground-rootfs-${attrName ghc}${lib.optionalString hackage "-packages"}" {
          inputs = [ g.wasm pkgs.cpio ];
          script = ./nix/assemble-rootfs.sh;
          args = "--driver ${g.driver} --sysroot ${wasiSdk}/share/wasi-sysroot"
            + lib.optionalString hackage " --hackage ${g.hackage}";
        };
      # One compiler's bundle and its bundle.json. With the Hackage
      # packages, its rootfs is the one without them and a layer that adds
      # them, so that switching between the two downloads only that.
      mkBundle = { id, ghc, hackage }:
        let g = perGhc.${ghc};
        in runScript "ghc-playground-bundle-${attrName id}" {
          inputs = [ g.wasm pkgs.python3 ];
          script = ./nix/pack-bundle.sh;
          args = "--tree ${mkRootfs ghc hackage} --js ${g.jsRuntime} --id '${id}'"
            + lib.optionalString hackage " --base ${mkRootfs ghc false}"
            + lib.optionalString (releases ? ${ghc}) " --release '${releases.${ghc}}'"
            + lib.optionalString hackage " --index-state ${hackageIndexState}";
        };
      bundles = lib.listToAttrs (map (c: lib.nameValuePair c.id (mkBundle c)) compilers);
      # Every compiler's bundle, for the site: the rootfs files and the JS
      # runtimes side by side, and bundles-<hash>.json, which lists the
      # compilers in order (nix/combine-bundles.sh).
      wasmBundle = runScript "ghc-playground-bundles" {
        inputs = [ pkgs.python3 ];
        script = ./nix/combine-bundles.sh;
        args = lib.escapeShellArgs (map (c: bundles.${c.id}) compilers);
      };
      tfConfigAst = terranix.lib.terranixConfiguration {
        inherit system pkgs;
        modules = [ ./deployment/main.nix ];
      };
      tfLib = serokell-nix.lib.terraform { inherit pkgs tfConfigAst; };
      # The playground at ghc.dev/playground/, a Svelte app built with Vite.
      playground = pkgs.buildNpmPackage {
        pname = "ghc-dev-playground";
        version = "0.1.0";
        src = ./playground/frontend;
        npmDepsHash = "sha256-WGKpuJNtis/HZ7wV+noU+LY3qqeY356v1/rSzD0+nng=";
        # The commit the page shows in its header.
        VITE_COMMIT = self.shortRev or self.dirtyShortRev or "dev";
        installPhase = ''
          runHook preInstall
          cp -r dist "$out"
          runHook postInstall
        '';
      };
      # nix run .#deploy, with the bucket and distribution that
      # deployment/main.nix outputs as CDN_BUCKET and CDN_DISTRIBUTION_ID.
      deploy = pkgs.writeShellApplication {
        name = "ghc-dev-deploy";
        runtimeInputs = [ pkgs.awscli2 pkgs.coreutils ];
        runtimeEnv.SITE = "${self.packages.${system}.ghc-dev}/out";
        text = builtins.readFile ./deployment/deploy.sh;
      };
    in
    {
      packages.${system} = {
        default = self.packages.${system}.ghc-dev;
        ghc-dev-webgen = haskellPackages.ghc-dev-webgen;
        inherit playground wasmBundle deploy;
        serve = pkgs.writeShellApplication {
          name = "serve";
          runtimeInputs = [ pkgs.caddy ];
          runtimeEnv.SITE = "${self.packages.${system}.ghc-dev}/out";
          text = ''
            exec caddy file-server --root "$SITE" --listen "127.0.0.1:''${1:-8080}"
          '';
        };
        # The model of the playground's concurrency, typeset by TLATeX. In
        # landscape, as its longest lines don't fit the width of a page.
        playground-spec-pdf =
          let
            latex = pkgs.writeShellScript "pdflatex-landscape" ''
              exec pdflatex "\PassOptionsToClass{landscape}{article}\input{$1}"
            '';
          in
          pkgs.runCommand "ghc-playground-spec-pdf" { nativeBuildInputs = [ pkgs.tlaplus pkgs.texliveSmall ]; } ''
            cp ${./playground/spec}/Playground.tla .
            tlatex -shade -number -latexCommand ${latex} \
              -textwidth 690 -textheight 500 -hoffset -140 -voffset -50 Playground.tla
            mkdir -p "$out"
            cp Playground.pdf "$out"
          '';
        ghc-dev =
          pkgs.stdenv.mkDerivation {
            name = "ghc-dev";
            buildCommand = ''
              mkdir -p "$out/out"
              "${haskellPackages.ghc-dev-webgen}"/bin/ghc-dev-webgen "$out/out"
              cp -r "${playground}" "$out/out/playground"
              chmod u+w "$out/out/playground"
              cp -r "${wasmBundle}"/. "$out/out/playground/"
              # Every file but index.html is named by its hash, so that a
              # browser can keep it forever: index.html names the bundle list.
              cd "$out/out/playground"
              chmod u+w . index.html
              list=$(echo bundles-*.json)
              grep -q '<meta name="ghc-bundles" content="bundles.json">' index.html
              sed -i "s|<meta name=\"ghc-bundles\" content=\"bundles.json\">|<meta name=\"ghc-bundles\" content=\"$list\">|" index.html
              rm bundles.json
            '';
          };
      }
      // lib.mapAttrs' (id: bundle: lib.nameValuePair "wasmBundle-${attrName id}" bundle) bundles
      // lib.concatMapAttrs (ghc: g:
        let s = attrName ghc; in {
          "wasmJsRuntime-${s}" = g.jsRuntime;
          "wasmDriver-${s}" = g.driver;
        } // lib.optionalAttrs (hasHackage ghc) {
          "wasmHackageSrc-${s}" = g.hackageSrc;
          "wasmHackage-${s}" = g.hackage;
          "lockHackage-${s}" = g.lockHackage;
        }) perGhc;
      # Each compiler, booted from its bundle in Node the way the browser
      # boots it; and TLC on the model of the playground's concurrency.
      checks.${system} =
        let
          src = lib.fileset.toSource {
            root = ./.;
            # smoke.mjs and the files it imports. Node runs the .ts as it
            # is, stripping its types.
            fileset = lib.fileset.unions [
              ./tests/smoke.mjs
              ./playground/frontend/src/wasm/boot-core.mjs
              ./playground/frontend/src/lib/completion.ts
              ./playground/frontend/src/lib/ghc-flags.ts
              ./playground/frontend/src/lib/notebook-text.ts
            ];
          };
        in
        lib.mapAttrs' (id: bundle: lib.nameValuePair "smoke-${attrName id}"
          (pkgs.runCommand "ghc-playground-smoke-${attrName id}" { nativeBuildInputs = [ pkgs.nodejs ]; } ''
            node ${src}/tests/smoke.mjs ${bundle}
            touch "$out"
          '')) bundles
        // {
          playground-spec = pkgs.runCommand "ghc-playground-spec" { nativeBuildInputs = [ pkgs.tlaplus ]; } ''
            cp ${./playground/spec}/Playground.{tla,cfg} .
            # The last line of the log is what nix shows while the check
            # runs: TLC's progress goes to a file, so that this stays.
            echo "Model checking... (takes about 10m)"
            if ! tlc -workers auto -metadir tlc -config Playground.cfg Playground.tla > tlc.log 2>&1; then
              cat tlc.log
              exit 1
            fi
            grep -E "^Model checking completed|^[0-9]+ states generated|^Finished in" tlc.log
            touch "$out"
          '';
        };
      devShells.${system}.default = pkgs.mkShell {
        buildInputs = [
          (haskellPackages.ghcWithPackages(p: p.ghc-dev-webgen.getCabalDeps.executableHaskellDepends))
          haskellPackages.hie-bios
          haskellPackages.haskell-language-server
          haskellPackages.cabal-install
          pkgs.nodejs
          perGhc."9.14".wasm
        ] ++ haskellPackages.ghc-dev-webgen.getCabalDeps.executableToolDepends;
      };

      # nix run .#tf-plan
      # nix run .#tf-apply
      apps.${system} = tfLib.mkApps [ "plan" "apply" ] // {
        deploy = {
          type = "app";
          program = lib.getExe deploy;
          meta.description = "Upload the site to S3 and have CloudFront drop its old copies";
        };
      };
    };
}
