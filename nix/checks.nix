# One script per concern. Each is a writeShellApplication (the app that
# `nix run .#<name>` and the hosted job run) and a runCommand check that
# invokes that same app, so `nix flake check` executes it too.
{
  pkgs,
  components,
  lockness,
  src,
}:
let
  scripts = {
    unit-tests = {
      runtimeInputs = [ ];
      text = ''
        export LOCKNESS_SEAM_CORPUS=${lockness}/contracts/seam/v1
        ${pkgs.lib.getExe components.tests.unit-tests}
      '';
    };

    lint = {
      runtimeInputs = [
        pkgs.diffutils
        pkgs.findutils
        pkgs.haskellPackages.cabal-fmt
        pkgs.haskellPackages.fourmolu
        pkgs.haskellPackages.hlint
      ];
      text = ''
        diff -u haskell-lockness.cabal <(cabal-fmt haskell-lockness.cabal)
        find . -type f -name '*.hs' -not -path '*/dist-newstyle/*' \
          -exec fourmolu --mode check {} +
        find . -type f -name '*.hs' -not -path '*/dist-newstyle/*' \
          -exec hlint {} +
      '';
    };

    cabal-check = {
      runtimeInputs = [
        pkgs.cabal-install
        pkgs.coreutils
      ];
      text = ''
        HOME=$(mktemp -d)
        export HOME
        cabal check
      '';
    };
  };

  mkApp =
    name: spec:
    pkgs.writeShellApplication {
      inherit name;
      inherit (spec) runtimeInputs text;
    };

  apps = builtins.mapAttrs mkApp scripts;

  mkCheck =
    name: app:
    pkgs.runCommand name
      {
        nativeBuildInputs = [ pkgs.glibcLocales ];
        LANG = "C.UTF-8";
        LC_ALL = "C.UTF-8";
      }
      ''
        cd ${src}
        ${pkgs.lib.getExe app}
        touch $out
      '';
in
{
  library = components.library;
  unit-tests-built = components.tests.unit-tests;
  unit-tests = mkCheck "unit-tests" apps.unit-tests;
  lint = mkCheck "lint" apps.lint;
  cabal-check = mkCheck "cabal-check" apps.cabal-check;
  inherit apps;
}
