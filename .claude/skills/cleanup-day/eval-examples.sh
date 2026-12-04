#!/bin/sh
# Evaluate every `>>> expr` example in a Haskell source file against that file's
# current code and print the results. Nothing is edited. Compiler flags come from
# the editor cradle, and examples see all top-level definitions and imports.
# Usage (inside the Nix shell): sh eval-examples.sh path/to/Source.hs
set -eu
[ "$#" -eq 1 ] && [ -f "$1" ] || { echo "usage: $0 path/to/Source.hs" >&2; exit 2; }
directory=$(CDPATH= cd -- "$(dirname -- "$1")" && pwd)
source=$directory/$(basename -- "$1")
root=$(CDPATH= cd -- "$(dirname -- "$0")/../../.." && pwd)
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT

# One "line number<TAB>expression" row per example.
awk '/^[[:space:]]*(--[[:space:]]*(\|[[:space:]]*)?)?>>>/ {
  line = $0; sub(/^[^>]*>>>[[:space:]]*/, "", line); print NR "\t" line
}' "$source" >"$build/examples"
[ -s "$build/examples" ] || { echo "No examples."; exit 0; }

# `:load *` interprets the file, which puts its private definitions in scope.
awk -F '\t' -v source="$source" 'BEGIN {
    print ":set prompt \"\""; print ":set prompt-cont \"\""; print ":load *" source }
  { expression = $0; sub(/^[0-9]+\t/, "", expression)
    print "Prelude.putStrLn \"@@line " $1 "\""; print expression }
  END { print "Prelude.putStrLn \"@@end\"" }' "$build/examples" >"$build/script"

cd "$root"
HIE_BIOS_OUTPUT="$build/flags" runner/haskell/hie-bios "$source"
# The alarm stops examples that never finish, such as printing an infinite list.
perl -e 'alarm 120; exec @ARGV or die' ghc --interactive @"$build/flags" \
  -ignore-dot-ghci -v0 <"$build/script" >"$build/output" 2>&1 || status=$?

awk -v examples="$build/examples" '
  BEGIN { while ((getline row < examples) > 0) { split(row, part, "\t")
            text = row; sub(/^[0-9]+\t/, "", text); expression[part[1]] = text } }
  /^@@line / { print "== line " $2 ": >>> " expression[$2]; next }
  /^@@end$/ { complete = 1; next }
  { print }
  END { if (!complete) { print "Evaluation did not finish."; exit 1 } }
' "$build/output"
exit "${status:-0}"
