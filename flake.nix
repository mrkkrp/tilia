{
  description = "A formatter for Haskell source code";

  inputs = {
    haskellNix.url = "github:input-output-hk/haskell.nix";
    # Stackage is not used here; pointing it at an empty flake stops
    # nix-direnv from downloading the snapshot on every shell entry.
    haskellNix.inputs.stackage.follows = "emptyFlake";
    emptyFlake.url = "github:input-output-hk/empty-flake";
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { nixpkgs, haskellNix, flake-utils, ... }:
    let
      inherit (nixpkgs) lib;

      compilers = [ "ghc9103" "ghc9124" "ghc9142" ];
      baseCompiler = "ghc9142";

      # Files that participate in the build. Anything outside this set can
      # change without forcing a rebuild.
      sourceDirs = [ "src" "app" "tests" "bench" "corpora" ];
      sourceFiles = [ "cabal.project" "tilia.cabal" ];

      # Cabal insists the license file exists, but its contents never affect
      # the build, so it is staged as an empty placeholder.
      placeholders = [ "LICENSE.md" ];
    in
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          inherit (haskellNix) config;
          overlays = [ haskellNix.overlay ];
        };

        src =
          let
            root = toString ./.;
            wanted = path:
              let rel = lib.removePrefix "${root}/" (toString path); in
              lib.elem rel sourceFiles
              || lib.any (d: rel == d || lib.hasPrefix "${d}/" rel) sourceDirs;
            pruned = pkgs.haskell-nix.haskellLib.cleanSourceWith {
              name = "tilia-source";
              src = ./.;
              filter = path: _type: wanted path;
            };
          in
          pkgs.runCommand "tilia-source-staged" { } ''
            cp -r ${pruned} $out
            chmod -R u+w $out
            touch ${lib.concatMapStringsSep " " (f: "$out/${f}") placeholders}
          '';

        optimizedParser = { packages.ghc-lib-parser.ghcOptions = [ "-O2" ]; };

        projects = lib.genAttrs compilers (compiler:
          pkgs.haskell-nix.cabalProject {
            inherit src;
            compiler-nix-name = compiler;
            modules = [
              { packages.tilia.writeHieFiles = true; }
              optimizedParser
            ];
          });

        weeder =
          let
            project = projects.${baseCompiler};
            inherit (project.tilia.components) library exes tests benchmarks;
            # The benchmarks compile some modules of the test suite as well,
            # and weeder would report what their copies define and only the
            # tests use. So only the benchmarks' own modules are scanned; the
            # shared ones are scanned as part of the test suite.
            bench = pkgs.runCommand "tilia-bench-hie" { } ''
              mkdir -p $out/Tilia
              cp ${benchmarks.bench.hie}/Main.hie $out
              cp -r ${benchmarks.bench.hie}/Tilia/Bench $out/Tilia
            '';
            scanned = [ library.hie exes.tilia.hie tests.tests.hie bench ];
          in
          pkgs.runCommand "tilia-weeder"
            { nativeBuildInputs = [ (project.tool "weeder" "2.10.0") ]; }
            ''
              weeder --config ${./weeder.toml} \
                ${lib.concatMapStringsSep " \\\n    "
                    (d: "--hie-directory ${d}") scanned}
              touch $out
            '';

        perGHC = lib.genAttrs compilers (compiler:
          let
            inherit (projects.${compiler}) tilia;
            built = {
              tilia = tilia.components.exes.tilia;
              tests-exe = tilia.components.tests.tests;
              bench-exe = tilia.components.benchmarks.bench;
            }
            // lib.optionalAttrs (compiler == baseCompiler) { inherit weeder; };
          in
          built // { ci = pkgs.linkFarm "tilia-ci-${compiler}" built; });

        base = perGHC.${baseCompiler};

        release = pkgs.haskell-nix.cabalProject {
          inherit src;
          compiler-nix-name = baseCompiler;
          modules = [
            {
              packages.tilia.components.exes.tilia = {
                configureFlags = [ "--ghc-option=-optl=-static" ];
                dontStrip = false;
              };
            }
            optimizedParser
          ];
        };

        releaseBinary =
          release.projectCross.musl64.hsPkgs.tilia.components.exes.tilia;

        selfFormat =
          let
            project = projects.${baseCompiler};
            inherit (project.tilia.components) library exes tests benchmarks;
            checked = target: component: component.overrideAttrs (_: {
              buildPhase = ''
                ${base.tilia}/bin/tilia check ${target} \
                  --check-ast \
                  --check-idempotence \
                  --no-cache \
                  --no-downloads \
                  --must-not-decline
              '';
              installPhase = ''
                for output in $outputs; do mkdir -p "''${!output}"; done
              '';
              doCheck = false;
              doInstallCheck = false;
              dontFixup = true;
            });
          in
          pkgs.linkFarm "tilia-self-format" {
            library = checked "lib:tilia" library;
            exe = checked "exe:tilia" exes.tilia;
            tests = checked "test:tests" tests.tests;
            bench = checked "bench:bench" benchmarks.bench;
          };

        checking = name: tools: run:
          pkgs.runCommand "tilia-${name}" { nativeBuildInputs = tools; } ''
            ${run}
            touch $out
          '';

        nixSource = lib.cleanSourceWith {
          name = "tilia-nix-source";
          src = ./.;
          filter = path: type: type == "directory" || lib.hasSuffix ".nix" path;
        };

        tidy = {
          cabal-gild = checking "cabal-gild" [ pkgs.haskellPackages.cabal-gild ] ''
            cabal-gild --input=${./tilia.cabal} --mode=check
          '';
          nixpkgs-fmt = checking "nixpkgs-fmt" [ pkgs.nixpkgs-fmt ] ''
            nixpkgs-fmt --check ${nixSource}
          '';
          deadnix = checking "deadnix" [ pkgs.deadnix ] ''
            deadnix --fail ${nixSource}
          '';
        };

        shellFor = compiler: projects.${compiler}.shellFor {
          tools.cabal = "latest";
          nativeBuildInputs = [
            pkgs.haskellPackages.cabal-gild
            pkgs.nixpkgs-fmt
            pkgs.deadnix
          ];
          withHoogle = false;
          exactDeps = false;
        };

        format = pkgs.writeShellApplication {
          name = "tilia-format";
          runtimeInputs = [
            base.tilia
            pkgs.haskell-nix.compiler.${baseCompiler}
            pkgs.haskellPackages.cabal-gild
            pkgs.nixpkgs-fmt
          ];
          text = ''
            export LANG=C.UTF-8
            tilia inplace all --check-ast --check-idempotence --must-not-decline
            cabal-gild --io=tilia.cabal --mode=format
            nixpkgs-fmt ./*.nix
          '';
        };

        # What a Hackage scan runs the formatters with: the base compiler
        # with nothing but its own packages, and Cabal.
        scanEnvironment = pkgs.buildEnv {
          name = "tilia-scan-environment";
          paths = [
            pkgs.haskell-nix.compiler.${baseCompiler}
            pkgs.cabal-install
          ];
          pathsToLink = [ "/bin" ];
        };
      in
      {
        packages = {
          default = base.tilia;
          lint = pkgs.linkFarm "tilia-lint" tidy;
          self-format = selfFormat;
          release = releaseBinary;
          scan-environment = scanEnvironment;
        };

        checks = { inherit weeder; self-format = selfFormat; } // tidy;

        apps = {
          default = {
            type = "app";
            program = "${base.tilia}/bin/tilia";
          };
          format = {
            type = "app";
            program = "${format}/bin/tilia-format";
          };
        };

        devShells = { default = shellFor baseCompiler; }
          // lib.genAttrs compilers shellFor;

        legacyPackages = base // perGHC;
      });

  nixConfig = {
    extra-substituters = [
      "https://cache.zw3rk.com?priority=41"
      "https://tilia.cachix.org"
      "https://cache.iog.io?priority=42"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
      "tilia.cachix.org-1:bxzzQCOu9D/Suuzll8oRj2RaOb37KVTsETMiTDMLiJ4="
    ];
  };
}
