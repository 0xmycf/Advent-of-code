# Haskell runner maintenance

These notes supplement the repository's root `AGENTS.md`. Keep real puzzle
solutions and historical code unchanged unless the user specifically requests it.

## Layout and contracts

- `src/AOC/Runner/` contains discovery, CLI parsing, scaffolding/downloads, process
  supervision, progress rendering and the embedded guide.
- `src/AOC/Solution.hs` is the public day/worker interface. The shared `Search`,
  `Lib` and `Debug` modules are also exported by the Cabal library. Finite values
  use `Data.Finite` from `finite-typelits`; enumeration derives through `Data.Finitary`.
- `app/Main.hs` is the executable entry point. `templates/` contains the empty
  solution and year Makefile embedded by the scaffolder.
- `test/` contains runner regressions and Make/HLS checks. `examples/2099/`
  contains runnable QuickCheck/HUnit examples with synthetic input/sample files.
- `README.md` is embedded by `aoc guide`. Rebuild after changing it. Keep examples
  and commands accurate, including the `runner/haskell/` prefix from the root.

`finite-typelits`, `finitary` and `foldl` are direct solution dependencies. Do not
restore the old runner `Finite.hs` copy: the import fixture checks bounds,
enumeration, generic Finitary conversion, sized-vector interoperability and folds
against upstream packages. Historical year-local `Finite.hs` files remain separate
and must not be deleted or migrated without a request covering those projects.

Discover years dynamically; do not add a year registry. Support
`<year>/<day>/Solution.hs` and `<year>/<day>/<language>/Solution.hs`, including
`dayNN` and numeric day names. Reject ambiguous Haskell entries. Display results
by numeric year, then day, independent of completion order.

Read real inputs before execution. Parts and each registered test action run in
separate processes, concurrently. Registered tests always run, including under a
part filter or with missing real inputs. Test failures must produce a nonzero
final exit code without cancelling unrelated parts. Keep tests framework-independent
(`IO ()`); frameworks returning counts/results need an explicit success check.
`withTestInput` supplies a complete sample string; `readTestInput` supports multiple
files. Prefer source-local samples, then day-local samples, without substituting
the real input. Keep the default 60-second task deadline and red timings over
15 seconds, with the existing CLI overrides.

Optional `String -> IO ()` benchmarks are registered with `withBenchmarks` and
run only through `aoc bench` / `make bench`, which runs tests but never parts.
Finish all tests before the serial benchmark phase; stop the progress thread first.
Failed tests/compilation warn in yellow; `--strict` skips the benchmarks instead.
Keep the original three-field `Solution` constructor compatible with existing days.
Dependencies retain the useful 2019/2022/2023 packages and the owner's selected
additions, including Hspec and Criterion. Use Megaparsec and Optics; `parsec` and
`lens` are not direct dependencies. Keep `pipes`, `conduit`, `monoid-extras` and
the maintained `nonempty-containers` package names. The shared import fixture
checks direct availability in workers and HLS; extend it when changing the set.

The common stanza in `aoc-runner.cabal` is the single source of language defaults.
`tools/LanguageOptions.hs` reads it through Cabal's parser. The worker embeds these
flags through `AOC.Runner.Language`, and the editor cradle reads the same profile.
Do not maintain separate extension lists for runtime compilation or HLS. The
fixture's Template Haskell assertion checks the requested baseline, including
disabled `StarIsType`.

The new-day command must preserve existing work. Never read credentials or make
requests during verification: use `--no-input`, fake transports and synthetic
tokens. Keep session tokens out of logs and process arguments. Preserve the
generic User-Agent, official-host-only HTTPS policy and ignored real-input paths.

## Development and verification

Work test-first for behavior changes. Use existing libraries rather than adding
custom infrastructure. Give every top-level function a type signature and document
its purpose, inputs and result; keep comments plain and close to the owner's style.
Avoid incidental changes to shared search algorithms when adjusting the runner.

Run from the repository root:

```sh
make build
make test          # Make checks plus the Cabal regression suite
make test YEAR=2099 DAY=1 PUZZLE_ROOT=runner/haskell/examples # Selected sample tests only
make example       # Real CLI, synthetic QuickCheck/HUnit fixtures
make bench YEAR=... DAY=... # Tests, then explicit user benchmarks (--strict: only if tests pass)
make check-editor  # Real HLS checks from root and a year directory
cabal --config-file=runner/haskell/cabal.config build all --offline --ghc-options=-Werror
```

`cabal.project` selects this package. Its Cabal configuration has no remote
repositories. An ignored `cabal.project.local` may refer to an approved local
package database; preserve it. Do not install missing packages without approval.

Use the pinned flake when the matching compiler/dependencies are available:

```sh
nix develop --offline .
nix flake check --offline --no-write-lock-file .
```

If offline Nix lacks dependencies, obtain approval before allowing downloads.
Nix checks cover installed-library worker compilation, framework examples and
scaffolding; only claim platform coverage actually verified.

The root `hie.yaml`, `hie-bios` and `tools/EditorCradle.hs` must work when the editor
opens the repository or just a year directory inside it. Keep day module paths
isolated, expose the shared library, and write generated state only under ignored
`dist-newstyle/`. When moving files, update Make, Cabal, HLS, runtime compiler
lookup, Nix commands, tests and documentation together.
