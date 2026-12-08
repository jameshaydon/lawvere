#!/usr/bin/env bash
# scripts/build-egglog.sh: builds the pinned egglog into .tools/egglog/bin/egglog, where lawvere
# and the test scripts look for it when LAWVERE_EGGLOG is not set. Nothing is installed outside
# this directory: cargo's home and build directory are under .tools/ as well. Needs cargo and a C
# compiler on the path, or nix to provide them, and network access to crates.io.
set -euo pipefail

EGGLOG_VERSION=3.0.0

root="$(cd "$(dirname "$0")/.." && pwd)"
tools="$root/.tools"
mkdir -p "$tools"

export CARGO_HOME="$tools/cargo-home"
export CARGO_TARGET_DIR="$tools/cargo-target"

install=(cargo install egglog --version "$EGGLOG_VERSION" --locked --root "$tools/egglog")
if command -v cargo >/dev/null; then
  "${install[@]}"
else
  nix shell nixpkgs#cargo nixpkgs#rustc nixpkgs#gcc --command "${install[@]}"
fi

"$tools/egglog/bin/egglog" --version
