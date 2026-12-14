#!/usr/bin/env bash
# Build Graphos with the Lean critique backend linked from the pinned release
# and run the parity suite (AVI-1677, 5.3 / 6.1 / 6.2 / V.2c / V.3).
# CI-independent: run it from the repository root inside the dev shell:
#
#   devenv shell -- scripts/lean-critique/test.sh [extra hspec args]
#
# It uses its own build directory (dist-newstyle-lean-critique), so the
# default dist-newstyle keeps its flag-off configuration. Extra arguments go
# to the test runner, e.g. `-m "golden"`.
#
# Environment:
#   LEAN_CRITIQUE_DIR           where the release is staged (.lean-critique)
#   GRAPHOS_LEAN_PARITY_GRAPHS  colon-separated graph.json files to compare as
#                               well (optional; e.g. a real project graph)
set -euo pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo=$(cd "$here/../.." && pwd)
cd "$repo"

prefix=$("$here/fetch.sh")
builddir=${LEAN_CRITIQUE_BUILDDIR:-dist-newstyle-lean-critique}

# --enable-tests: a clean checkout (CI) has no cabal.project.local turning
# test suites on, and the solver then refuses to build graphos-lean-parity.
cabal_args=(
  --builddir="$builddir"
  --enable-tests
  --flags=+lean-critique
  --extra-lib-dirs="$prefix/static"
  --extra-include-dirs="$prefix/include"
)

cabal build "${cabal_args[@]}" graphos-lean-parity
bin=$(cabal list-bin "${cabal_args[@]}" graphos-lean-parity)
"$bin" "$@" +RTS -T -RTS
