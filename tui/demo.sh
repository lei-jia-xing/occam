#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."

build_dir=dist-newstyle-tui
cabal_options=(--project-file=cabal.tui.project --builddir="$build_dir")

cabal build "${cabal_options[@]}" exe:occam-tui
OCCAM_BIN="$(cabal list-bin "${cabal_options[@]}" exe:occam)"
export OCCAM_BIN
tui_bin="$(cabal list-bin "${cabal_options[@]}" exe:occam-tui)"

exec "$tui_bin" run --save-trace "$build_dir/demo.jsonl" -- \
  tui/demo.sql --dialect sqlite --result-oracle --intra-statement --jobs 4 \
  --quiet --out "$build_dir/demo.min.sql"
