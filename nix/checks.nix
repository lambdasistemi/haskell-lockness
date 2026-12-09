# One script per concern. Each is a writeShellApplication (the app that
# `nix run .#<name>` and the hosted job run) and a runCommand check that
# invokes that same app, so `nix flake check` executes it too.
{
  pkgs,
  components,
  ghc,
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

    # Haddock of every module of every component. The documentation is
    # generated, so that a missing comment fails here and not in a review: any
    # module below 100% fails, and so does a run that covered fewer modules
    # than there are source files.
    haddock = {
      runtimeInputs = [
        ghc
        pkgs.coreutils
        pkgs.findutils
        pkgs.gawk
        pkgs.gnugrep
      ];
      text = ''
        HOME=$(mktemp -d)
        export HOME
        work=$(mktemp -d)
        mapfile -t files < <(find src koios -name '*.hs' | sort)
        haddock --html --hoogle --package-name=haskell-lockness \
          --odir "$work/html" \
          --optghc=-hide-package=base16 \
          --optghc=-XGHC2021 \
          --optghc=-XDerivingStrategies \
          --optghc=-XImportQualifiedPost \
          --optghc=-XLambdaCase \
          --optghc=-XNamedFieldPuns \
          --optghc=-XOverloadedStrings \
          --optghc=-XStrictData \
          --optghc=-isrc --optghc=-ikoios --optghc=-ikoios/core \
          "''${files[@]}" 2>&1 | tee "$work/log"
        covered=$(grep -cE '^ *[0-9]+% \( *[0-9]+ / *[0-9]+\) in ' "$work/log" || true)
        if [ "$covered" -ne "''${#files[@]}" ]; then
          echo "haddock covered $covered of ''${#files[@]} modules"
          exit 1
        fi
        if grep -E '^ *[0-9]+% ' "$work/log" | grep -qv '^ *100%'; then
          echo "undocumented exports: see the lists above"
          exit 1
        fi
        # Haddock's coverage does not count record selectors or constructors.
        # Its hoogle listing shows the documentation of each export above it,
        # so a selector or constructor line that no comment line precedes is
        # undocumented.
        listing=$(find "$work/html" -name '*.txt')
        if [ -z "$listing" ]; then
          echo "haddock wrote no hoogle listing"
          exit 1
        fi
        undocumented=$(awk '
          /^module / { module = $2 }
          /^(\[[A-Za-z0-9_'"'"']+\]|[A-Z][A-Za-z0-9_'"'"']*) ::/ && previous !~ /^--/ { print module ": " $1 }
          { previous = $0 }
        ' "$listing")
        if [ -n "$undocumented" ]; then
          echo "undocumented record selectors or constructors:"
          echo "$undocumented"
          exit 1
        fi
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
  haddock = mkCheck "haddock" apps.haddock;
  inherit apps;
}
