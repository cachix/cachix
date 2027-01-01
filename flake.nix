{
  description = "CLI for Hosted Nix binary caches";

  nixConfig = {
    extra-substituters = "https://cachix.cachix.org";
    extra-trusted-public-keys = "cachix.cachix.org-1:eWNHQldwUO7G2VkjpnjDbWwy4KQ/HNxht7H4SSoMckM=";
  };

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-compat.follows = "flake-compat";
    };
    devenv = {
      url = "github:cachix/devenv";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-compat.follows = "flake-compat";
      inputs.git-hooks.follows = "git-hooks";
    };
    flake-compat = {
      url = "github:edolstra/flake-compat";
      flake = false;
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      git-hooks,
      ...
    }@inputs:
    let
      systems = [
        "x86_64-linux"
        "i686-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs systems;

      # Keep in sync with the Stackage snapshot in cabal.project
      ghcVersion = "910";

      # Build traces (build-trace-v2) require Nix >= 2.35 and
      # hercules-ci-cnix-store >= 0.4.2.0.
      getNix =
        {
          pkgs,
          ...
        }:
        pkgs.nixVersions.nix_2_35;

      customHaskellPackages =
        {
          pkgs,
          haskellPackages ? pkgs.haskellPackages,
        }@args:
        let
          hlib = pkgs.haskell.lib;
          nixPkg = getNix args;
          hercules-ci-cnix-store =
            (
              if pkgs.lib.versionAtLeast (haskellPackages.hercules-ci-cnix-store.version or "0") "0.4.2.0" then
                haskellPackages.hercules-ci-cnix-store
              else
                hlib.overrideCabal haskellPackages.hercules-ci-cnix-store (old: {
                  version = "0.4.2.0";
                  src = pkgs.fetchzip {
                    url = "https://hackage.haskell.org/package/hercules-ci-cnix-store-0.4.2.0/hercules-ci-cnix-store-0.4.2.0.tar.gz";
                    hash = "sha256-qIHQBEE+nBxB6PSkflEt7RX+2C21J3cVOPemneOH/Co=";
                  };
                })
            ).override
              {
                nix = nixPkg;
              };
          cachix-api = haskellPackages.callPackage ./cachix-api { };
          secretspec-ipc = haskellPackages.callPackage ./secretspec-ipc { };

          cachix =
            hlib.overrideCabal
              (haskellPackages.callPackage ./cachix {
                inherit cachix-api secretspec-ipc hercules-ci-cnix-store;
                hnix-store-core = haskellPackages.hnix-store-core_0_8_0_0 or haskellPackages.hnix-store-core;
                hnix-store-nar = haskellPackages.callPackage ./nix/hnix-store-nar.nix {
                  src = pkgs.fetchzip {
                    url = "https://hackage.haskell.org/package/hnix-store-nar-0.1.2.0/hnix-store-nar-0.1.2.0.tar.gz";
                    hash = "sha256-0l2YghkU4H/A8ujcpIpF7Qxx9rr455NIyp2edDc2crk=";
                  };
                };
                nix = nixPkg;
              })
              # Apply a fix for a bug in GHC 9.10.3 that fails to load libraries using weak references on macOS 26.
              # https://github.com/NixOS/nixpkgs/pull/469906
              (
                old: {
                  # Setup's test runner does not add internal build tools to PATH.
                  preCheck = ''
                    export PATH="$PWD/dist/build/cachix:$PATH"
                  ''
                  + (old.preCheck or "");
                  preBuild = ''
                    DYLD_INSERT_LIBRARIES="''${DYLD_INSERT_LIBRARIES:+$DYLD_INSERT_LIBRARIES:}$(pkg-config --variable=libdir nix-store)/libnixstore.dylib:$(pkg-config --variable=libdir nix-util)/libnixutil.dylib"
                    export DYLD_INSERT_LIBRARIES
                    echo "DYLD_INSERT_LIBRARIES=$DYLD_INSERT_LIBRARIES"
                  ''
                  + (old.preBuild or "");
                }
              );
        in
        {
          inherit cachix cachix-api secretspec-ipc;
        };
    in
    {
      packages = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          hlib = pkgs.haskell.lib;
          inherit (customHaskellPackages { inherit pkgs; })
            cachix
            cachix-api
            secretspec-ipc
            ;
          release = {
            cachix = hlib.sdistTarball cachix;
            cachix-api = hlib.sdistTarball cachix-api;
            secretspec-ipc = hlib.sdistTarball secretspec-ipc;
          };
        in
        {
          inherit secretspec-ipc;
          cachix = hlib.justStaticExecutables cachix;
          release = pkgs.symlinkJoin {
            name = "release";
            paths = builtins.attrValues release;
          };
        }
        // {
          ci = self.devShells.${system}.default.ci;
          default = self.packages.${system}.cachix;
        }
      );

      checks =
        nixpkgs.lib.genAttrs (builtins.filter (system: builtins.hasAttr system git-hooks.lib) systems)
          (system: {
            pre-commit-check = git-hooks.lib.${system}.run {
              src = ./.;
              inherit ((import ./git-hooks.nix).git-hooks) hooks;
            };
          });

      devShells = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          default = inputs.devenv.lib.mkShell {
            inherit inputs pkgs;
            modules = [
              ({ _module.args = { inherit ghcVersion getNix; }; })
              ./devenv.nix
            ];
          };
        }
      );

      lib = {
        # Let downstream haskell packages such as hercules-ci-agent use the
        # overrides we declare in their CI.
        inherit customHaskellPackages;
      };
    };
}
