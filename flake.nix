{
  description = "http-env";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixpkgs-26_05.url = "github:NixOS/nixpkgs/nixos-26.05";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    weeder-nix.url = "github:NorfairKing/weeder-nix";
    weeder-nix.flake = false;
    validity.url = "github:NorfairKing/validity";
    validity.flake = false;
    autodocodec.url = "github:NorfairKing/autodocodec";
    autodocodec.flake = false;
    safe-coloured-text.url = "github:NorfairKing/safe-coloured-text";
    safe-coloured-text.flake = false;
    sydtest.url = "github:NorfairKing/sydtest";
    sydtest.flake = false;
    opt-env-conf.url = "github:NorfairKing/opt-env-conf";
    opt-env-conf.flake = false;
    token-limiter-concurrent.url = "github:NorfairKing/token-limiter-concurrent";
    token-limiter-concurrent.flake = false;
    dekking.url = "github:NorfairKing/dekking";
    dekking.flake = false;
    hopinion.url = "github:NorfairKing/hopinion";
    hopinion.flake = false;
    release-to-hackage.url = "github:NorfairKing/release-to-hackage";
    marginalia.url = "github:NorfairKing/marginalia";
  };

  outputs =
    { self
    , nixpkgs
    , nixpkgs-26_05
    , pre-commit-hooks
    , weeder-nix
    , validity
    , autodocodec
    , safe-coloured-text
    , sydtest
    , opt-env-conf
    , token-limiter-concurrent
    , dekking
    , hopinion
    , marginalia
    , release-to-hackage
    }:
    let
      system = "x86_64-linux";
      pkgsFor = nixpkgs: import nixpkgs {
        inherit system;
        overlays = [
          self.overlays.default
          (import (validity + "/nix/overlay.nix"))
          (import (autodocodec + "/nix/overlay.nix"))
          (import (safe-coloured-text + "/nix/overlay.nix"))
          (import (sydtest + "/nix/overlay.nix"))
          (import (opt-env-conf + "/nix/overlay.nix"))
          (import (token-limiter-concurrent + "/nix/overlay.nix"))
          (import (dekking + "/nix/overlay.nix"))
          (import (weeder-nix + "/nix/overlay.nix"))
          (import (hopinion + "/nix/overlay.nix"))
        ];
      };
      pkgs = pkgsFor nixpkgs;
      # Only .nix files, and never the cabal2nix-generated ones, which the nix
      # linters have no say over.
      nixSources = pkgs.lib.cleanSourceWith {
        src = ./.;
        filter = path: type:
          let
            baseName = baseNameOf path;
          in
          (type == "directory" || pkgs.lib.hasSuffix ".nix" baseName) &&
          baseName != "default.nix";
      };
      haskellSources = name: pkgs.lib.cleanSourceWith {
        src = ./${name};
        filter = path: type:
          type == "directory" || pkgs.lib.hasSuffix ".hs" (baseNameOf path);
      };
    in
    {
      overlays.default = import ./nix/overlay.nix;
      packages.${system} = {
        default = pkgs.haskellPackages.http-env;
        # Uploads exactly those packages whose version is not on Hackage yet,
        # so a push that bumps no version releases nothing. Run from master
        # by the deploy job in nix-ci.nix.
        release-to-hackage = release-to-hackage.lib.${system}.makeHackageRelease {
          packages = pkgs.haskellPackages.httpEnvPackages;
        };
      };
      checks.${system} = {
        nixpkgs-26_05 = (pkgsFor nixpkgs-26_05).haskellPackages.http-env-gen;
        library = self.packages.${system}.default;
        tests = pkgs.haskellPackages.http-env-gen;
        shell = self.devShells.${system}.default;
        # Mutation testing over the one instrumented library.
        # The test suite lives in http-env-gen, so that package supplies the
        # coverage rather than being instrumented itself.
        mutation = pkgs.haskellPackages.sydtest.mutationCheck {
          name = "http-env";
          configFile = ./mutation.yaml;
          libraries = [ "http-env" ];
          tests = [ "http-env-gen" ];
          coverageJobs = 8;
          mutationJobs = 16;
        };
        coverage-report = pkgs.dekking.makeCoverageReport {
          name = "http-env-coverage-report";
          packages = [ "http-env" ];
          coverage = [ "http-env-gen" ];
          threshold = 95; # %
        };
        # Hackage's own lint, failing on every warning but the two chosen:
        # the licence, and the missing upper bounds.
        cabal-check = pkgs.runCommand "cabal-check"
          {
            nativeBuildInputs = [ pkgs.cabal-install ];
          } ''
          export HOME=$TMPDIR
          for package in ${pkgs.lib.concatStringsSep " " (map (name: "${./${name}}") (builtins.attrNames pkgs.haskellPackages.httpEnvPackages))}; do
            cd "$package"
            output=$(cabal check --ignore=missing-upper-bounds --ignore=all-rights-reserved 2>&1)
            echo "$output"
            if echo "$output" | grep -qE "Warning|Error"; then
              exit 1
            fi
          done
          touch $out
        '';
        weeder-check = pkgs.weeder-nix.makeWeederCheck {
          weederToml = ./weeder.toml;
          packages = builtins.attrNames pkgs.haskellPackages.httpEnvPackages;
          # The test suites count as users, so an export that only the tests
          # reach for is still an export something uses, and the exception
          # list stays about things nothing uses at all.
          includeTests = true;
        };
        hopinion = pkgs.hopinion.makeHopinionCheck {
          src = ./.;
          packages = builtins.attrNames pkgs.haskellPackages.httpEnvPackages;
        };
        hlint-check =
          let
            mkHlintCheck = name:
              pkgs.runCommand "hlint-check-${name}"
                {
                  nativeBuildInputs = [ pkgs.haskellPackages.hlint ];
                } ''
                hlint --hint=${./.hlint.yaml} ${haskellSources name}
                touch $out
              '';
          in
          pkgs.linkFarm "hlint-check" (builtins.listToAttrs (map
            (name: {
              name = "hlint-${name}";
              value = mkHlintCheck name;
            })
            (builtins.attrNames pkgs.haskellPackages.httpEnvPackages)));
        statix-check = pkgs.runCommand "statix-check"
          {
            nativeBuildInputs = [ pkgs.statix ];
          } ''
          statix check --config ${./statix.toml} ${nixSources}
          touch $out
        '';
        deadnix-check = pkgs.runCommand "deadnix-check"
          {
            nativeBuildInputs = [ pkgs.deadnix ];
          } ''
          cd ${nixSources}
          deadnix --fail .
          touch $out
        '';
        pre-commit = pre-commit-hooks.lib.${system}.run {
          src = ./.;
          hooks = {
            # Only formatters here. The linters are separate checks above, with
            # filtered sources, so that a formatting hook cannot block a commit
            # for a reason that is not formatting.
            hpack.enable = true;
            ormolu.enable = true;
            nixpkgs-fmt.enable = true;
            nixpkgs-fmt.excludes = [
              ".*/default.nix"
            ];
            cabal2nix.enable = true;
            tagref.enable = true;
            marginalia = {
              enable = true;
              name = "marginalia";
              description = "Show [check] annotations near changed lines";
              package = marginalia.packages.${system}.default;
              entry = "${marginalia.packages.${system}.default}/bin/marginalia --base master";
              language = "system";
              pass_filenames = false;
              stages = [ "pre-commit" ];
              verbose = true;
            };
          };
        };
      };
      devShells.${system}.default = pkgs.haskellPackages.shellFor {
        name = "http-env-shell";
        packages = p: builtins.attrValues p.httpEnvPackages;
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          cabal-install
          git
          haskellPackages.weeder
          zlib
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
