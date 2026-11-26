#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")"
flake_dir=$(mktemp -d)
trap 'rm -r -- "$flake_dir"' EXIT
cp -- flake.nix flake.lock "$flake_dir/"
nix develop "path:$flake_dir" -c python aoc.py "$@"
