# shellcheck shell=bash

set unstable := true

default:
    @just --list

# Format Haskell sources, the cabal file and the Nix files
format:
    #!/usr/bin/env bash
    set -euo pipefail
    find . -type f -name '*.hs' -not -path '*/dist-newstyle/*' \
        -exec fourmolu --mode inplace {} +
    cabal-fmt --inplace haskell-lockness.cabal
    nixfmt flake.nix nix/*.nix

# Build every component
build:
    #!/usr/bin/env bash
    set -euo pipefail
    cabal build all -O0

# Run the unit tests, optionally narrowed with a match pattern
unit match="":
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ '{{ match }}' == "" ]]; then
        cabal test unit-tests -O0 --test-show-details=direct
    else
        cabal test unit-tests -O0 --test-show-details=direct \
            --test-option=--match --test-option="{{ match }}"
    fi

# Run the hosted continuous integration jobs locally
ci:
    #!/usr/bin/env bash
    set -euo pipefail
    nix flake check --quiet
    nix run --quiet .#unit-tests
    nix run --quiet .#lint
    nix run --quiet .#cabal-check
    nix run --quiet .#haddock
    nix develop --quiet -c cabal build all -O0
