{
  inputs = {
    nixpkgs.follows = "lean4-nix/nixpkgs";
    flake-parts.url = "github:hercules-ci/flake-parts";
    lean4-nix = {
      url = "github:lenianiva/lean4-nix";
      inputs.flake-parts.follows = "flake-parts";
    };
  };

  outputs = inputs @ {
    nixpkgs,
    flake-parts,
    lean4-nix,
    ...
  }:
    flake-parts.lib.mkFlake {inherit inputs;} {
      systems = [
        "x86_64-linux"
      ];

      perSystem = {
        config,
        system,
        pkgs,
        ...
      }: {
        _module.args.pkgs = import nixpkgs {
          inherit system;
          overlays = [(lean4-nix.readToolchainFile ./lean-toolchain)];
        };

        packages = {
          default = (pkgs.lean.buildLeanPackage {
              name = "ModuleSystem";
              roots = ["Main"];
              src = pkgs.lib.cleanSource ./.;
            })
            .executable;

          rnix-json = pkgs.rustPlatform.buildRustPackage {
            pname = "rnix-json";
            version = "0.1.0";
            src = ./rnix-json;
            cargoLock.lockFile = ./rnix-json/Cargo.lock;
          };
        };

        devShells.default = pkgs.mkShell {
          packages = with pkgs.lean; [lean-all];
          nativeBuildInputs = [config.packages.rnix-json];
        };
      };
    };
}
