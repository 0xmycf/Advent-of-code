#!/bin/sh
# Check the actual HLS setup for all adapted days and the framework examples.
# Keep verification caches in the ignored build directory.
set -eu
runner_test_directory=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$runner_test_directory/../../.."
export XDG_CACHE_HOME="$PWD/dist-newstyle/editor-cache"
haskell-language-server typecheck \
  runner/haskell/examples/2099/day01/haskell/Solution.hs \
  runner/haskell/examples/2099/day02/haskell/Solution.hs \
  2024/day03/dfa/Solution.hs \
  2024/day07/Solution.hs \
  2024/day09/Solution.hs \
  2024/day11/Solution.hs

# Starting inside a year must still find the shared library and day helpers.
cd 2024
exec haskell-language-server typecheck day07/Solution.hs
