# One script per concern. Each is a writeShellApplication (the app that
# `nix run .#<name>` and the hosted job run) and a runCommand check that
# invokes that same app, so `nix flake check` executes it too.
{
  pkgs,
  components,
  ghc,
  lockness,
  plan,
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

    # The package's planned dependency closure holds no package of the node,
    # ouroboros or ledger families. The closure is read from the plan the
    # project resolved, a file given as the first argument for the controls.
    # A closure that is empty, or that misses a package the libraries
    # certainly use, is refused too: a plan that was not read must not pass.
    dependency-closure = {
      runtimeInputs = [
        pkgs.coreutils
        pkgs.gnugrep
        pkgs.jq
      ];
      text = ''
        plan=''${1:-${plan}/plan.json}
        names=$(jq -r '.["install-plan"][] | select(.["pkg-name"] != "haskell-lockness") | .["pkg-name"]' "$plan" | sort -u)
        if [ -z "$names" ]; then
          echo "dependency-closure: the closure read from $plan is empty"
          exit 1
        fi
        for required in aeson bytestring cborg crypton http-client text; do
          if ! grep -qx "$required" <<<"$names"; then
            echo "dependency-closure: the closure read from $plan misses $required, which the libraries use"
            exit 1
          fi
        done
        forbidden=$(grep -E '^(cardano-ledger-.*|cardano-node.*|cardano-api.*|ouroboros-.*|cardano-protocol-tpraos|cardano-submit-api|plutus-.*)$' <<<"$names" || true)
        if [ -n "$forbidden" ]; then
          echo "dependency-closure: a node, ouroboros or ledger package is in the closure:"
          echo "$forbidden"
          exit 1
        fi
        echo "dependency-closure: $(wc -l <<<"$names") packages, none of the node, ouroboros or ledger families"
      '';
    };

    # The closure check run over closures made from the real plan that it must
    # refuse, and over the real plan that it must accept.
    dependency-closure-controls = {
      runtimeInputs = [
        apps.dependency-closure
        pkgs.coreutils
        pkgs.jq
      ];
      text = ''
        real=${plan}/plan.json
        work=$(mktemp -d)

        # Refused, with a plan made from the real one by one edit.
        refused() {
          name=$1
          if dependency-closure "$work/$name.json" >"$work/$name.log" 2>&1; then
            echo "control $name: the closure check accepted a plan it must refuse"
            exit 1
          fi
          echo "control $name: refused: $(tail -n 1 "$work/$name.log")"
        }
        # The real plan with one more package, of the given name.
        with_package() {
          jq --arg name "$2" \
            '.["install-plan"] += [{"pkg-name": $name, "type": "configured", "style": "global", "id": ($name + "-0")}]' \
            "$real" >"$work/$1.json"
          refused "$1"
        }

        echo "control real plan: accepted"
        dependency-closure "$real"

        for family in \
          cardano-ledger-core cardano-ledger-conway cardano-node \
          cardano-node-api cardano-api cardano-api-gen ouroboros-network \
          ouroboros-consensus cardano-protocol-tpraos cardano-submit-api \
          plutus-core plutus-ledger-api; do
          with_package "forbidden-$family" "$family"
        done

        echo '{"install-plan": []}' >"$work/empty.json"
        refused empty

        jq '.["install-plan"] |= map(select(.["pkg-name"] == "haskell-lockness"))' \
          "$real" >"$work/only-the-package.json"
        refused only-the-package

        for required in cborg aeson http-client crypton; do
          jq --arg name "$required" \
            '.["install-plan"] |= map(select(.["pkg-name"] != $name))' \
            "$real" >"$work/missing-$required.json"
          refused "missing-$required"
        done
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
  dependency-closure = mkCheck "dependency-closure" apps.dependency-closure;
  dependency-closure-controls = mkCheck "dependency-closure-controls" apps.dependency-closure-controls;
  inherit apps;
}
