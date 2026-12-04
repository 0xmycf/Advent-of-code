#!/bin/sh
# Print the most general type of every top-level binding that has no signature.
# The monomorphism restriction is off for this query only, so that point-free and
# argument-less bindings are not narrowed to one type. Edits and builds nothing.
# Usage (inside the Nix shell): sh suggest-types.sh <year>/dayNN[/haskell]/Solution.hs
set -eu
[ "$#" -eq 1 ] && [ -f "$1" ] || { echo "usage: $0 path/to/Solution.hs" >&2; exit 2; }
source=$(CDPATH= cd -- "$(dirname -- "$1")" && pwd)/$(basename -- "$1")
root=$(CDPATH= cd -- "$(dirname -- "$0")/../../.." && pwd)
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT

cd "$root"
HIE_BIOS_OUTPUT="$build/flags" runner/haskell/hie-bios "$source"
ghc @"$build/flags" -XNoMonomorphismRestriction -Wmissing-signatures \
  -fforce-recomp -fno-code -outputdir "$build/objects"
