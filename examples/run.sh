#!/usr/bin/env bash
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$root"

nix develop -c dune build bin/main.exe

for file in examples/*.ml; do
  echo "=== $file ==="
  _build/default/bin/main.exe < "$file"
done

echo "=============="
