{
  description = "Haskell interface to the Lockness chain-reading seam";

  nixConfig = {
    extra-substituters = [ "https://cache.iog.io" ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
    ];
  };

  inputs = {
    hackageNix = {
      url = "github:input-output-hk/hackage.nix";
      flake = false;
    };
    haskellNix = {
      url = "github:input-output-hk/haskell.nix/04f3b8ad4063be341cb773e79c3ff3d88f2cb6d7";
      inputs.hackage.follows = "hackageNix";
    };
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    iohkNix = {
      url = "github:input-output-hk/iohk-nix/0ce7cc21b9a4cfde41871ef486d01a8fafbf9627";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    lockness = {
      url = "github:lambdasistemi/lockness/105fca23168283c2da40859d7c69094e524c946a";
      flake = false;
    };
    CHaP = {
      url = "github:intersectmbo/cardano-haskell-packages/8479db771a3186eb326e42d8480eddc20a208275";
      flake = false;
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
      haskellNix,
      iohkNix,
      CHaP,
      lockness,
      ...
    }:
    flake-utils.lib.eachSystem [ "x86_64-linux" ] (
      system:
      let
        pkgs = import nixpkgs {
          overlays = [
            iohkNix.overlays.crypto
            haskellNix.overlay
            iohkNix.overlays.haskell-nix-crypto
          ];
          inherit system;
        };

        project = import ./nix/project.nix { inherit CHaP pkgs lockness; };
        components = project.hsPkgs.haskell-lockness.components;

        allChecks = import ./nix/checks.nix {
          inherit pkgs components lockness;
          plan = project.plan-nix;
          ghc = project.shell.ghc;
          src = ./.;
        };
      in
      {
        packages = {
          default = components.library;
          library = components.library;
          unit-tests = components.tests.unit-tests;
        };
        devShells.default = project.shell;
        # The internal `apps` attribute holds the scripts the checks
        # invoke; it is not a derivation, so it stays out of `checks`.
        checks = builtins.removeAttrs allChecks [ "apps" ];
        apps = import ./nix/apps.nix {
          inherit pkgs;
          checks = allChecks;
        };
      }
    );
}
