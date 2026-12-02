---
name: cleanup-day
description: Tidy up a finished Advent of Code day in this repository - move marked code into the runner library, remove warnings and unused code, format, benchmark, record the results in the solution file and link the day in the README. Use for "/cleanup-day", "clean up day N" or "wrap up today's puzzle".
argument-hint: "[day] [year] [reflection text]"
---

# Clean up a day

Arguments (all optional): `$ARGUMENTS`

- **Day and year**: use what the user gave. Otherwise take them from the computer's
  clock (`date '+%Y %m %d'`). Strip leading zeros for Make (`DAY=2`); directories
  are usually `day02`. If no year was given and the month is not December, or the
  day's directory does not exist, ask which day is meant. Never guess another day.
- **Reflection**: free text for the README's Reflection column (see step 7).

Invoking this skill is the explicit request that `AGENTS.md` requires for touching
that one day's solution. It covers nothing else under the year directories.

## Rules

- **Do not change or optimise the solution.** No algorithm changes, no restructuring,
  no "nicer" rewrites, no bug fixes. If you notice a bug or a slow spot, leave it
  and do not hint at how to solve the puzzle better.
- Use `jj`, never `git`. Do not commit, describe or push.
- Do not read or print real inputs or `cookie.txt`. Do not install or download anything.
- Run the commands from the repository root, inside the offline Nix shell:
  `nix develop --offline path:./runner/haskell --command <command>`.
  If that cannot start without downloading, stop and ask.

## 1. Locate and take a baseline

The Haskell entry is `<year>/dayNN/haskell/Solution.hs` or `<year>/dayNN/Solution.hs`
(numeric day directories also occur). Solutions in other languages get a README link
only; steps 2-6 apply to Haskell. Say so if a day has no Haskell entry.

Check `jj st` so you know what was already modified, then run:

```sh
make run YEAR=<year> DAY=<day> ARGS=--plain
```

Keep both answers and the test result for comparison. If it already fails, stop and
report it.

## 2. Move marked code into the library

Search the day's `.hs` files for markers:

```
-- AGENT: To Lib <optional Module Name>
```

- A marker covers the next top-level declaration, together with its type signature,
  equations, Haddock comment and pragmas. For a `class`, `data` or `newtype` it covers
  that declaration only; instances for day-local types stay in the day.
- No module name means `Lib` (`runner/haskell/src/Lib.hs`). A name such as `Grid` or
  `AOC.Grid` means `runner/haskell/src/Grid.hs` or `runner/haskell/src/AOC/Grid.hs`.
- Move the code as written. Allowed additions: an export, a missing type signature,
  a short Haddock comment, imports, and what is needed to compile without warnings
  under the library's flags. Remove the marker.
- A new module goes into `exposed-modules` in `runner/haskell/aoc-runner.cabal`.
  Add or extend its row in the "Existing solutions and shared library" table in
  `runner/haskell/README.md`.
- Import it back into the day with an explicit import list.
- Follow `runner/haskell/AGENTS.md`: add a test for the moved code under
  `runner/haskell/test/`, then run `make test`.
- Stop and ask if the code depends on unmarked day-local definitions, if its name
  clashes with an existing library export, or if it is unclear what the marker covers.

## 3. Remove warnings and unused code

```sh
sh .claude/skills/cleanup-day/check-warnings.sh <path/to/Solution.hs>
```

Repeat until it prints `No warnings.`; removing one thing often exposes another.

- Give every import an explicit list or make it qualified. For types whose
  constructors, fields or methods are used, list them (`State`, `T (..)`).
- Delete unused imports, bindings, definitions and pragmas. This includes unused
  classes and instances that GHC does not report: check with a search, delete, and
  recompile. Keep `solution`, `tests`, `benches`, and ordinary comments and notes.
- Something used only indirectly (a record field read through a `#label`, an instance
  used by deriving) is not unused. Keep it and silence the warning without changing
  behaviour, or ask.
- Fix the other warnings with the smallest behaviour-preserving edit: a type
  annotation, a rename for shadowing, an extra error branch for an incomplete pattern.
- Do not hide warnings with `-Wno-*` pragmas. If a warning cannot be fixed without
  changing behaviour, leave it and ask.
- Warnings from library files you did not touch are out of scope; mention them.

## 4. Format

Format the day's `.hs` files, and any library module you created, with the Nix shell's
`ormolu`:

```sh
ormolu --ghc-opt -XGHC2021 --ghc-opt -XImportQualifiedPost --ghc-opt -XOverloadedLabels \
  --ghc-opt -XBlockArguments --mode inplace <files>
```

If ormolu rejects other syntax, pass that extension from `aoc-runner.cabal` the same way.

Do not reformat existing library modules as a whole. If `ormolu` is unavailable, say
that the file was not formatted rather than installing it.

## 5. Verify

Run the warning check and `make run` again. Both answers must match the baseline and
tests must pass. If library code moved, `make build` and `make test` must pass too.
If anything differs, fix your edit before continuing.

## 6. Benchmark

Benchmark after the cleanup, so the numbers describe the final code:

```sh
make bench YEAR=<year> DAY=<day> TIMEOUT=300 ARGS=--plain
```

Run it alone, with nothing else of yours building or running. If the solution
registers no benchmarks, add them in the shape of
`runner/haskell/templates/Solution.hs` (`AOC.withBenchmarks benches` with
`bench "Part A" (nf partA input)` and the same for B), then repeat steps 3-5.

Put the benchmark section of the output, verbatim, in a block comment at the very
**top** of `Solution.hs`, above any pragmas and the module header:

```haskell
{-
== <year> -- Day NN ==
Benchmarks: benchmarking Part A
  time                 ...
  ... [took 10.28s]
-}
```

Replace an earlier benchmark block wherever it is in the file, so only one remains.
Never invent or reuse numbers: if the benchmark fails, report that and add no block.
Run the warning check once more afterwards.

## 7. Link it in the README

Edit the `# <year>` table in the root `README.md`
(`| Day | Language | Solution | Reflection |`). Create the section (newest year first)
or the row (days ascending) if missing, and leave other rows alone.

- Solution links have the form
  `https://github.com/0xmycf/Advent-of-code/blob/main/<path>`. A row lists one link
  per language, labelled by language, for example `[wyrm](...) [haskell](...)`.
  Keep the Language column in step.
- Reflection, first match wins:
  1. text the user supplied;
  2. a `reflections.md` next to the solution or in the day directory:
     `[Reflection](https://github.com/0xmycf/Advent-of-code/blob/main/<path>)`;
  3. reflection text already in the row - it is the user's writing, so keep it;
  4. `-`.

## 8. Report

Say which day you cleaned, what moved to the library, what you removed, the part and
benchmark timings, the README row, and anything skipped or left for the user. Leave
the changes uncommitted.
