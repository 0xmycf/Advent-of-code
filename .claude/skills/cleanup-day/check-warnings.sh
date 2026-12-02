#!/bin/sh
# Compile one day's Haskell sources and fail on any warning, including implicit
# import lists. Compiler flags come from the editor cradle, so they match HLS.
# Usage (inside the Nix shell): sh check-warnings.sh <year>/dayNN[/haskell]/Solution.hs
set -eu
[ "$#" -eq 1 ] && [ -f "$1" ] || { echo "usage: $0 path/to/Solution.hs" >&2; exit 2; }
source=$(CDPATH= cd -- "$(dirname -- "$1")" && pwd)/$(basename -- "$1")
root=$(CDPATH= cd -- "$(dirname -- "$0")/../../.." && pwd)
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT

cd "$root"
HIE_BIOS_OUTPUT="$build/flags" runner/haskell/hie-bios "$source"
ghc @"$build/flags" -Wall -Wcompat -Wmissing-export-lists -Wmissing-signatures \
  -Wmissing-import-lists -Werror -fforce-recomp -no-link -outputdir "$build/objects"
echo "No warnings."
