# Haskell Advent of Code runner

Run these commands from the repository root (GHC 9.4+ and Cabal 3.8+ on macOS/Linux).
The checked-in Cabal configuration has **no remote repositories**, so these
commands cannot download dependencies. Missing dependencies must be provided
explicitly by your environment. The current machine already supplies them.

## Nix environment and package

The runner has its own pinned `flake.nix` and `flake.lock` at the repository root, using
GHC 9.10.3 with matching Haskell Language Server. It supports Apple Silicon and
Intel macOS, and aarch64/x86_64 Linux. From the repository root:

```sh
# Enter the environment, then use the existing Make/Cabal commands.
nix develop .
make example
make test
make check-editor

# Alternatively, run a command in the environment without entering a shell.
nix develop . --command make new YEAR=2026 DAY=1
make new YEAR=2026 DAY=1 NO_INPUT=1
make run YEAR=2024 DAY=11 PART=b

# Build or run the packaged executable with its runtime compiler and library.
nix build .
nix run . -- guide
nix run . -- --root runner/haskell/examples --plain

# Run the regression suite and the QuickCheck/HUnit examples through Nix.
nix flake check .
```

The explicit `path:` form also works while the flake files are uncommitted.
The development shell supplies the dependencies declared in `aoc-runner.cabal`,
including QuickCheck, HUnit and the existing Tasty-based tests, plus Cabal, Make, curl
and HLS. It does not depend on the earlier manual HUnit installation. If your
local `cabal.project.local` points at an old package database, that database is
still read by Cabal; remove its `package-dbs` entry when retiring that manual
installation or changing compiler versions.

Nix may download dependencies on the first use; obtain explicit approval before
doing so under this repository's instructions. It does not install a global
profile. The Cabal commands inside the shell remain offline and use the packages
provided by Nix. Launch your editor from this environment, or configure its Nix
integration to use it, so the editor sees the same GHC and HLS.

The packaged `aoc` carries a GHC environment containing the installed shared
library and its dependencies: runtime compilation of new years still works
without a checkout of the runner. Its guide is embedded as usual. The flake's
regression check runs after the library is installed because those tests compile
worker programs against that library. `checks.framework-examples` also runs the
packaged executable against the two included framework examples.
`checks.new-day-scaffold` creates a day without credentials, typechecks the
generated module and verifies that repeating the command preserves it.

The flake allows the local `aoc-runner` package's existing noncommercial license
in Nixpkgs, without enabling unrelated unfree packages.

## Create a new day

From the repository root, enter the Nix environment once and create a Haskell day:

```sh
nix develop .
make new YEAR=2026 DAY=1
```

The equivalent binary command is:

```sh
aoc new --year 2026 --day 1
# Or through Cabal:
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- new --year 2026 --day 1
# Or through the Nix package:
nix run . -- new --year 2026 --day 1
```

This creates `2026/day01/haskell/Solution.hs` and, when the input is released and
you have supplied a session token, saves `2026/input/day01.txt`. The scaffold is
embedded in the binary, so it also works outside the runner checkout using
`--root DIR`. It registers `partA`, `partB`, `tests` and `benches` immediately,
with typed `undefined` bodies for you to implement. `tests` receives the contents
of `./input.test.txt`; an existing sample is linked beside the solution as described
below. The scaffold does not create an empty sample file. Until the functions
are implemented, executing them fails; these placeholders do not report success.
Benchmarks remain opt-in through `make bench`.

When a same-day test input already exists, `new` creates a relative symlink named
`input.test.txt` beside the selected `Solution.hs`. It checks these locations in order:

1. `test.txt` beside the solution.
2. `input.test.txt` in the day directory.
3. `test.txt` in the day directory.
4. `<year>/input/dayNN.test.txt` for the selected day.

For example, `2026/day02/test.txt` becomes
`2026/day02/haskell/input.test.txt -> ../test.txt`. A language subdirectory is
optional; numeric day directories work too. Existing `input.test.txt` files,
directories and symlinks are preserved, including dangling links. No sample means
no generated sample file/link, and real `input.txt` files are never used as samples.
Sample contents are not read or copied. Relative links remain valid when moving
the checkout or year directory with its samples.

The linking step also runs with `--no-input` and when reusing an existing solution.
If you add a sample later, rerun `make new YEAR=2026 DAY=2 NO_INPUT=1` (or omit
`YEAR` inside that year directory); your solution is preserved and the link is added.

If you prefer to register only implemented parts, you can still construct the
record explicitly. For example, once `solveA :: String -> Integer` and
`puzzleTests :: IO ()` exist, register part A while leaving B unavailable:

```haskell
solution :: AOC.Solution
solution = AOC.Solution
  { AOC.partA = Just (pure . show . solveA)
  , AOC.partB = Nothing
  , AOC.tests = Just puzzleTests
  }
```

Then use `make run YEAR=2026 DAY=1 PART=a`. When both parts are ready, you can
register them with `AOC.withTests puzzleTests (AOC.solution solveA solveB)`.

### Input authentication

Use your browser's developer tools on Advent of Code to obtain the **value** of
the `session` cookie. Store only that value in a local `cookie.txt` at the puzzle
repository root; `session=VALUE` is also accepted. The command expects the
hexadecimal session token, not a full browser cookie export or account details.
Create/edit it locally, with owner-only permissions:

```sh
touch cookie.txt
chmod 600 cookie.txt
# Open cookie.txt in your editor and paste the session token value.
make new YEAR=2026 DAY=1
```

Downloading an authenticated input sends this credential to
`https://adventofcode.com` as a cookie. It sends no email or other account/profile
fields, uses the generic `Mozilla/5.0` User-Agent, passes the token to curl on
stdin instead of its process arguments, and does not log it. Requests use only
the official HTTPS host, ignore curlrc settings, do not follow redirects, and
have a 30-second transfer limit. `cookie.txt` and the input directory are ignored
by version control. A custom token file can live outside the checkout:

```sh
make new YEAR=2026 DAY=1 COOKIE_FILE=/path/to/session-token
# Binary equivalent:
aoc new --year 2026 --day 1 --cookie-file /path/to/session-token
```

`--cookie-file` paths are relative to `--root` unless absolute. The runner never
asks you to paste a token into chat, and it never obtains one from your browser.

### Creating files without a download, or retrying later

```sh
make new YEAR=2026 DAY=1 NO_INPUT=1
# Binary equivalent:
aoc new --year 2026 --day 1 --no-input
```

This mode neither reads credentials nor makes requests. Without `--no-input`,
the command still skips requests before the selected day's December unlock at
05:00 UTC; see the [official AoC unlock-time explanation](https://adventofcode.com/about).
A future day can therefore be scaffolded without a cookie. Run the same command
after unlock to fetch its input. Day arguments remain 1–25 across years; a
server-side HTTP 404 also means unavailable, including days an event does not
publish. These unavailable cases succeed after preserving the scaffold and
explain how to retry; there is no background polling or bulk download.

Existing solutions and inputs are preserved. Any supported cached input location
(source-local, day-local or year-level) suppresses the request. A pre-existing
standard solution is reused rather than adding a second conflicting Haskell
entry. A legacy standalone Haskell program needs its own adapter instead of an
automatically generated second solution.

Only a successful, nonempty, non-HTML response becomes an input file. HTTP failures,
partial transfers, HTML login/error pages and redirects are discarded. Files are installed
atomically without replacing existing work, including if another process creates
the input during the request. Missing/invalid credentials, transport errors and
HTTP errors other than 404 produce a nonzero exit code while keeping the
scaffold. Fix the cause and run `new` again; it will not overwrite your edits.

Cabal's `--offline` still prevents dependency downloads. It does **not** disable
the explicit input request made by `aoc new`; use `--no-input`/`NO_INPUT=1` for
that. Curl is supplied by the Nix shell and packaged runner, or can be provided
by your existing environment.

## Make shortcuts

The root Makefile wraps the Cabal commands below:

```sh
make run YEAR=2024 DAY=11 PART=b
make run YEAR=2024                 # Every Haskell day, both parts
make run YEAR=2024 DAY=9 TIMEOUT=180
make run YEAR=2026 TIMEOUT=none    # No runtime deadline
make bench YEAR=2026 DAY=1        # Tests first, then serial benchmarks
make run PUZZLE_ROOT=runner/haskell/examples ARGS=--plain
make example                     # Self-contained example, including its tests
make guide
make build
make test
make check-editor
```

To run only a puzzle's registered tests, use `make test YEAR=2026 DAY=1`,
or `make test DAY=1` inside `2026/`. The binary equivalent is
`aoc test --year 2026 --day 1`. Tests use their registered sample files;
this command never reads real puzzle inputs, downloads inputs, runs puzzle
parts or invokes benchmarks. Selected test suites run concurrently. Missing
registrations, test failures and timeouts produce a nonzero exit code.

At the repository root, `make test` without year/day filters runs the runner's
regression suite. Its download tests use fake transports and synthetic tokens;
their simulated download messages are not Advent of Code requests. Inside a
year directory, the inferred year selects that year's puzzle tests.

You can also run these shortcuts inside a year directory. Its small Makefile
includes the root shortcuts and defaults `YEAR` to the directory name:

```sh
cd 2026
make new DAY=1 NO_INPUT=1
make run DAY=1
make run DAY=1 PART=b
make bench DAY=1                 # Tests, then optional registered benchmarks (ARGS=--strict: skip on failure)
make run                         # Every Haskell day in 2026
make run YEAR=2024 DAY=7          # Explicit YEAR overrides the directory
make test
make guide
```

The existing year directories, including 2026, have wrappers. `aoc new` adds one
for future years when the puzzle root contains a Makefile, and preserves any
existing year Makefile. Standalone puzzle roots without a root Makefile get no
wrapper. Cabal builds still run from the repository root; relative `PUZZLE_ROOT`
and `COOKIE_FILE` values keep the same meaning as root invocations. `make example`
always selects the bundled examples. Plain `make` prints help in either location.

At the repository root, omitted `YEAR`, `DAY` and `PART` values match everything.
Inside a year directory, omitted `YEAR` selects that year. Selected days always
run their registered tests. `TIMEOUT` overrides the runner's default; `ARGS`
passes additional flags, for example `ARGS="--plain --build-timeout 180"`.
Run `make` or `make help` to list shortcuts. These targets retain the offline,
repository-free Cabal setup and do not install dependencies. `make new` also
performs the selected authenticated input request unless disabled or unnecessary.

## Direct Cabal commands

```sh
# Build the executable and library.
cabal --config-file=runner/haskell/cabal.config build all --offline

# Print this complete guide from the binary (also works outside the checkout).
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- guide

# Run all discovered Haskell days in a year, both parts and their tests.
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- --year 2024

# Restrict the day and part; the day's tests still run.
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- --year 2024 --day 11 --part b

# Set a longer per-part/test-suite deadline, or explicitly disable it.
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- --year 2026 --timeout 180
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- --year 2026 --timeout none

# Self-contained QuickCheck and HUnit examples, with language subdirectories.
cabal --config-file=runner/haskell/cabal.config run aoc --offline -- --root runner/haskell/examples --year 2099

# Verify the runner itself.
cabal --config-file=runner/haskell/cabal.config test all --offline --test-show-details=direct
```

Omit `--year`, `--day`, or `--part` to match every corresponding value. Days are
1–25. Years are discovered from numeric directory names without a year registry.
`--root DIR` changes the puzzle root, independently of the runner's own Cabal
project. `--plain` disables redraw and colour; redirected output is also plain.
`--build-timeout SECONDS` overrides the separate 120-second compilation limit.

## Day contract

Place a `Solution.hs` in either `<year>/dayNN/` or
`<year>/dayNN/<language>/`. Plain numeric day names such as `04/` are also supported. Use exactly one Haskell entry per day; multiple entries
are rejected as ambiguous. When a standard entry exists, legacy-looking helper directories are ignored. Helper `.hs` files may live beside the solution and
are compiled with it. Filesystem enumeration is sorted, and display order is
numeric year ascending, then day ascending, regardless of completion order.

```haskell
-- | Example puzzle with two pure solutions and input-independent tests.
module Solution (solution) where

import qualified AOC.Solution as AOC
import Search (bfs)
import Control.Monad (unless)

-- | Solve both parts from the complete input; tests run independently.
solution :: AOC.Solution
solution = AOC.withTests puzzleTests
  (AOC.solution (length . lines) length)

-- | Check fixed examples; an IO exception makes the test job fail.
puzzleTests :: IO ()
puzzleTests = do
  unless (length (lines "a\nb\n") == 2) (fail "Line count example failed")
  unless (bfs (const []) (const True) (1 :: Int) == Just [1])
    (fail "Shared BFS example failed")
```

`AOC.solution` accepts two pure input-to-answer functions and uses `Show` for
answers. Parsing belongs inside these functions and is timed. Each part gets its
own input and process; parsed values are not shared between parts. For textual
answers that should not have `Show` quotes, IO solvers, or a missing part,
construct the record directly:

```haskell
solution :: AOC.Solution
solution = AOC.Solution
  { AOC.partA = Just (pure . unlines . reverse . lines)
  , AOC.partB = Nothing
  , AOC.tests = Nothing
  }
```

Parts receive the complete input as a `String` and return `IO String`. They
should return their answer instead of printing it. An unavailable requested part
fails clearly; available parts and tests still execute. Register a framework-independent
`IO ()` action using `withTests`, or set `tests = Just puzzleTests` directly.
`Nothing` means no suite. Tests in helper modules can be called from that action.
There is no flag to skip registered tests. Each day's action runs in a separate
process alongside its selected parts, even under a part filter and even when the
real input is missing. A failed test does not cancel either puzzle part.

The test action's contract is explicit:

- Returning normally means success; the runner prints `Tests: Passed`.
- An uncaught exception or nonzero process exit means failure, and the final
  runner command also exits nonzero after independent work finishes.
- If a framework returns a result or counts instead of throwing, the action must
  check them. The runner does not infer success from printed text.
- Internal worker arguments are removed before the action runs. The same
  configurable deadline applies to each day's complete test action.

## Test-input files and contents

Use `withTestInput` to give a test runner the complete contents of a named file.
The callback remains framework-independent:

```haskell
import qualified AOC.Solution as AOC
import Control.Monad (unless)

-- | Parse whitespace-separated integers.
numbers :: String -> [Integer]
numbers = map read . words

-- | Check sample answers using the supplied file contents.
puzzleTests :: String -> IO ()
puzzleTests sample = do
  unless (sum (numbers sample) == 10) (fail "Part A sample failed")
  unless (product (numbers sample) == 30) (fail "Part B sample failed")

-- | Parts receive the real puzzle input; the test callback receives test.txt.
solution :: AOC.Solution
solution = AOC.withTestInput "test.txt" puzzleTests
  (AOC.solution (sum . numbers) (product . numbers))
```

For this example, put `2`, `3` and `5` in the sample file.
For `2026/day01/haskell/Solution.hs`, `"test.txt"` resolves in this order:

1. `2026/day01/haskell/test.txt`
2. `2026/day01/test.txt`

A solution directly in `2026/day01/` reads its local file. Numeric day directory
names such as `2026/01/haskell/` work too. Absolute paths and paths containing
`..` are read exactly as specified, without a second fallback. The first existing
file wins; its contents, including newlines, are read fully before the callback
runs. Sample names are explicit; the runner never substitutes the real puzzle
input for a missing sample.

For multiple files, use `readTestInput` inside an ordinary test action:

```haskell
import qualified AOC.Solution as AOC
import Control.Monad (unless)

-- | Read both fixtures and check their parsed contents.
puzzleTests :: IO ()
puzzleTests = do
  first <- AOC.readTestInput "test.txt"
  second <- AOC.readTestInput "test.2.txt"
  unless (words first == ["2", "3", "5"] && words second == ["7"])
    (fail "Sample inputs differ from the expected examples")
```

Keep registering that action with `withTests puzzleTests`. You can pass these
strings to QuickCheck properties, HUnit assertions, or a Tasty tree. Missing or
unreadable required files fail the test job and the final command, while puzzle
parts continue running. Sample-based tests also run when the real input is
missing, and still run under `--part a` or `--part b`. Existing test actions that
don't need files keep working unchanged.

The QuickCheck example reads a **source-local** sample from
`runner/haskell/examples/2099/day01/haskell/test.txt`; the HUnit example reads a
**day-local** sample from `runner/haskell/examples/2099/day02/test.txt`. Both are synthetic
example fixtures. The 2024 day 7 Tasty adapter reads its existing day-local
`test.txt` as well. `aoc new` does not download puzzle examples or create empty
sample files. It links an available same-day sample to the template's
`input.test.txt`; otherwise create the sample files needed by your tests.

## Packages available to day solutions

Days can directly import the packages declared under the library's `build-depends`
in `aoc-runner.cabal`, both in the runner and in HLS. For example:

```haskell
import Linear.V2 (V2(..))
import qualified Optics
```

The supported set starts from the active library, executable, test and benchmark
packages in the historical projects, with the owner's explicit replacements:
Megaparsec replaces the direct Parsec dependency, and Optics replaces direct Lens
usage. The additional solution packages below are available too. Historical
projects retain their own manifests and implementations.

- [2019](../../2019/aoc19hs/aoc19hs.cabal), also described in its `package.yaml`.
- [2022](../../2022/aoc22/aoc22.cabal), also described in its `package.yaml`.
- [2023](../../2023/haskell/aoc23/aoc23.cabal), also described in its `package.yaml`.

| Purpose | Packages available directly |
| --- | --- |
| Finite types and folds | `finite-typelits`, `finitary`, `foldl` |
| Grids, vectors and matrices | `linear`, `vector`, `vector-algorithms`, `vector-sized`, `bitvec`, `matrix` |
| Optics | `optics`, `generic-lens` |
| Collections, queues and ranges | `containers`, `unordered-containers`, `nonempty-containers`, `hashable`, `psqueues`, `range`, `data-interval`, `extended-reals` |
| Parsing and serialization | `megaparsec`, `aeson`, `yaml`, `neat-interpolation` |
| Text and files | `text`, `bytestring`, `split`, `directory`, `filepath` |
| Effects and execution | `mtl`, `transformers`, `effectful`, `errors`, `async`, `stm`, `parallel`, `deepseq`, `say`, `data-default` |
| Streaming | `pipes`, `conduit` |
| Functional abstractions | `comonad`, `data-category`, `free`, `free-algebras`, `monad-loops`, `monoid-extras`, `monoidal-containers`, `profunctors`, `witherable`, `safe` |
| Tests and benchmarks | `QuickCheck`, `hspec`, `criterion`, `HUnit`, `tasty`, `tasty-hunit` |

`base` and the runner's additional implementation packages remain available too.
`pipes` is the package name for Pipes; `vector` is included once. The selected
package names are `monoid-extras` and the maintained `nonempty-containers`, rather
than `monoid-extra` or the older `non-empty-containers` package.

Lens and Parsec are no longer direct dependencies. Other packages can still bring
them in transitively; this does not change the default APIs used by new solutions.
The existing `generic-lens` package is retained from the historical inventory.
`test/DependencyFixture.hs` imports the supported solution packages and calculates
with Linear, Optics and Matrix; real workers and the editor check use this fixture.

Add future packages to the same library dependency list, then rebuild and refresh
the Nix/editor environment. Merely having a package installed globally is not the
contract; day code must see it through the runner's declared environment. Installing
or downloading missing dependencies still needs explicit approval.

## Default language extensions

`aoc-runner.cabal` is the single source of the language profile. Its common stanza
uses GHC2021 plus these 45 explicitly requested extensions:

```text
AllowAmbiguousTypes
ApplicativeDo
BangPatterns
BlockArguments
DataKinds
DeriveAnyClass
DeriveFoldable
DeriveFunctor
DeriveGeneric
DeriveTraversable
DerivingStrategies
DerivingVia
EmptyCase
FlexibleContexts
FlexibleInstances
FunctionalDependencies
GADTs
GeneralizedNewtypeDeriving
ImplicitParams
KindSignatures
LambdaCase
MonadComprehensions
MultiParamTypeClasses
MultiWayIf
NoStarIsType
NumDecimals
NumericUnderscores
OverloadedLabels
OverloadedStrings
ParallelListComp
PartialTypeSignatures
PatternGuards
PatternSynonyms
PolyKinds
RankNTypes
RecordWildCards
ScopedTypeVariables
StandaloneDeriving
TemplateHaskell
TupleSections
TypeApplications
TypeFamilies
TypeOperators
UndecidableInstances
ViewPatterns
```

The runtime worker compiler embeds that profile when the runner is built, so an
installed binary applies the same flags without a checkout. The editor bridge
reads the same manifest using Cabal's parser. Cabal builds, freshly created days,
real workers and HLS therefore use the same profile. A day can still override an
individual extension with a local `LANGUAGE` pragma. `NoStarIsType` disables
`StarIsType`; the import fixture checks that explicitly with Template Haskell,
along with all the requested positive extensions.

## Megaparsec helpers

The shared `Lib` now uses Megaparsec. `Parser'` is a `String` parser with `Void`
as its custom-error type. `Parser errorComponent result` and
`IdentityParser stream errorComponent result` accept a Megaparsec custom-error
component; that parameter no longer represents Parsec's old user state. Use a
state transformer explicitly if a parser needs additional mutable parser state.

```haskell
import Lib (Parser', int, parse)
import Text.Megaparsec (eof, sepBy)
import Text.Megaparsec.Char (char)

-- | Parse every comma-separated integer, requiring the complete input.
numbersParser :: Parser' [Int]
numbersParser = (int `sepBy` char ',') <* eof
```

`Lib.parse` accepts Megaparsec parsers on `String` or `Text` streams and returns
`Either (ParseErrorBundle stream Void) result`. It retains the old prefix-parsing
behavior; add `eof` when the entire input must match. `Lib.int` retains its optional
minus sign and `commaListParser` still reads a named file and returns parsed values
or parse errors. Historical year-local `Lib` copies are unchanged.

## Using different test frameworks

The runner interface imports no testing framework. Its own regression suite still
uses Tasty; puzzle authors can choose QuickCheck, HUnit, Tasty, ordinary IO, or a
combination. Framework packages must be available in the Cabal environment;
`aoc-runner.cabal` currently declares QuickCheck, HUnit and the dependencies used
by the existing Tasty-based days. No test run downloads or installs packages.

### QuickCheck directly

Use `quickCheckResult` and check `isSuccess`. Calling `quickCheck` alone prints
failures but returns normally, which would make an unchecked action look
successful. Treat discarded/given-up properties as failures too. See the
[QuickCheck result API](https://hackage-content.haskell.org/package/QuickCheck-2.15.0.1/docs/Test-QuickCheck.html).

```haskell
import Control.Monad (unless)
import System.Exit (exitFailure)
import Test.QuickCheck (isSuccess, quickCheckResult)

-- | Check that rendering and parsing integers preserves their values and order.
propRoundTrip :: [Integer] -> Bool
propRoundTrip values = map read (words (unwords (map show values))) == values

-- | Check the sample contents and convert unsuccessful properties into a failing exit.
puzzleTests :: String -> IO ()
puzzleTests sample = do
  let values = map read (words sample) :: [Integer]
  unless (sum values == 10 && product values == 30) (fail "Sample answers differ")
  result <- quickCheckResult propRoundTrip
  unless (isSuccess result) exitFailure

-- | Register this action on an existing two-part solution.
solution :: AOC.Solution
solution = AOC.withTestInput "test.txt" puzzleTests
  (AOC.solution (sum . numbers) (product . numbers))

-- | Parse the numbers consumed by both parts.
numbers :: String -> [Integer]
numbers = map read . words
```

A complete runnable example, including a sample-file callback and shared BFS check, is in
`runner/haskell/examples/2099/day01/haskell/Solution.hs`:

```sh
make run PUZZLE_ROOT=runner/haskell/examples YEAR=2099 DAY=1
```

### HUnit directly

`runTestTT` runs the whole HUnit tree and returns `Counts`; check **both** errors
and assertion failures before returning success. See the
[HUnit runner API](https://hackage-content.haskell.org/package/HUnit-1.6.2.0/docs/Test-HUnit-Text.html).

```haskell
import Control.Monad (unless)
import System.Exit (exitFailure)
import qualified Test.HUnit as H

-- | Run every case and propagate either assertion failures or test exceptions.
puzzleTests :: String -> IO ()
puzzleTests sample = do
  counts <- H.runTestTT (H.TestList
    [ H.TestLabel "line count" (H.TestCase
        (H.assertEqual "lines" 2 (length (lines sample))))
    , H.TestLabel "character count" (H.TestCase
        (H.assertEqual "characters" 5 (length sample)))
    ])
  unless (H.errors counts == 0 && H.failures counts == 0) exitFailure

-- | Attach the HUnit action using the same framework-independent interface.
solution :: AOC.Solution
solution = AOC.withTestInput "test.txt" puzzleTests (AOC.solution (length . lines) length)
```

The complete HUnit example uses a sample-file callback and is in `runner/haskell/examples/2099/day02/haskell/Solution.hs`:

```sh
make run PUZZLE_ROOT=runner/haskell/examples YEAR=2099 DAY=2
```

For this checkout, the approved HUnit installation lives in the ignored
`dist-newstyle/approved-dependencies/` directory. The ignored `cabal.project.local`
adds its package database to Cabal. Those local files survive editor/app restarts;
if that build directory is removed, provide HUnit again through your environment
or an explicitly approved local installation. Package databases depend on the GHC
version; they should not be copied between different compiler installations.

### Tasty, other frameworks, and mixed suites

Existing Tasty trees migrate by wrapping them in their normal runner:

```haskell
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

-- | Tasty owns its assertions and translates their outcome into an exit code.
puzzleTests :: IO ()
puzzleTests = defaultMain (testGroup "examples"
  [testCase "sample" (length (lines "a\nb\n") @?= 2)])
```

All four 2024 adapters use this form. The old `withTests tree` registration is now
`withTests (defaultMain tree)`. A different framework can supply any `IO ()` runner
with the same failure contract. Ordinary IO checks use `unless condition (fail
"description")`; external test commands can use `System.Process.callProcess`,
which raises an exception for a nonzero exit code.

You can sequence QuickCheck and HUnit actions in a `do` block. Check each result
as above; the first failing action stops that day's remaining actions. A framework
runner that calls `exitSuccess` also ends the worker, so place such a runner (for
example Tasty's `defaultMain`) last when mixing frameworks. This does not stop
other days or puzzle parts, which run in their own processes.

The runnable examples are in `runner/haskell/examples/2099/`. Additional solution library
dependencies can be declared in `aoc-runner.cabal`; they must already be installed
or be explicitly approved before obtaining them. Worker compilation inherits the
Cabal package environment through `cabal exec`, including the in-place shared
library. The checked-in runner is intended to run from its Cabal checkout.

## User benchmarks

Register an optional framework-independent `String -> IO ()` action using
`AOC.withBenchmarks`. It receives the complete real input, fully read before the
action starts. Existing three-field `AOC.Solution` constructors keep working.
You can combine `withBenchmarks`, `withTests` and `withTestInput` in either order.

This complete synthetic example uses Criterion directly:

```haskell
module Solution (solution) where

import qualified AOC.Solution as AOC
import Control.Monad (unless)
import Criterion.Main (bench, defaultMain, nf)

-- | Count lines in the complete input.
solveA :: String -> Int
solveA = length . lines

-- | Count characters in the complete input.
solveB :: String -> Int
solveB = length

-- | Check fixed synthetic examples before benchmarking.
puzzleTests :: IO ()
puzzleTests = unless (solveA "a\nbb\n" == 2 && solveB "a\nbb\n" == 5)
  (fail "Sample answers differ")

-- | Measure fully evaluated answers, including each solver's parsing work.
puzzleBenchmarks :: String -> IO ()
puzzleBenchmarks input = defaultMain
  [ bench "part A" (nf solveA input)
  , bench "part B" (nf solveB input)
  ]

-- | Attach independent tests and opt-in benchmarks to both parts.
solution :: AOC.Solution
solution = AOC.withBenchmarks puzzleBenchmarks
  (AOC.withTests puzzleTests (AOC.solution solveA solveB))
```

From a year directory, run `make bench DAY=1`; from the repository root, specify
the year as well:

```sh
make bench YEAR=2026 DAY=1
make bench YEAR=2026 DAY=1 PART=a TIMEOUT=180
# Binary equivalent:
aoc bench --year 2026 --day 1 --timeout 180
```

`make run` does not invoke benchmarks. The explicit `bench` command first compiles
all selected workers and runs their registered tests in parallel; it never runs the
parts themselves. It waits for the tests to finish, then stops the progress
thread and runs one day's benchmark action at a time in year/day order. Results
and static announcements are printed between benchmark workers, never by a redraw
thread during measurement. Other parts, tests, builds and benchmark actions from
this runner are not competing with the measured action.

By default, failed compilation or tests only print a yellow warning and the
benchmarks still run. With `--strict` (`make bench ARGS=--strict`) they skip the
benchmark phase and return nonzero.
A failing or timed-out benchmark returns nonzero after later registered benchmarks
finish. The normal per-worker timeout applies to the complete day's benchmark
action too: 60 seconds by default, configurable with `TIMEOUT`/`--timeout`, including
`none`. The registered benchmark action controls its own benchmark cases. If no selected day registers benchmarks,
the command reports that after the normal phase.

Callbacks receive no internal worker arguments, so Criterion's `defaultMain` does
not consume runner flags. Configure Criterion inside the callback, for example
with `defaultMainWith`, and use `nf` for pure results or `nfIO` for IO computations
that must be fully evaluated. Another framework can provide the same IO callback;
check returned results explicitly if it does not signal failure itself. You can
also load named samples with `AOC.readTestInput` in the callback when needed.

## Editor and language-server support

The root `hie.yaml` uses a [hie-bios custom cradle](https://github.com/haskell/hie-bios#bios).
Open the repository in an editor with Haskell Language Server and a matching GHC.
Opening just a year directory also works: HLS finds the repository's `hie.yaml`
in its parent directories, and the helper resolves the runner from its own path.
The year must remain inside this checkout; copying it elsewhere does not carry
the library or editor configuration with it. For example, from the repository root:

```sh
nix develop .
make new YEAR=2026 DAY=1 NO_INPUT=1
cd 2026
# Open this directory with your editor's command, e.g. `code .` or `zed .`.
make run DAY=1
```

New `<year>/dayNN/Solution.hs` and `<year>/dayNN/<language>/Solution.hs` files
need no Cabal component entries or per-year configuration. Imports such as
`Search`, `Lib` and `AOC.Solution` resolve through the runner's Cabal library.

The cradle builds the local library with the repository-free Cabal configuration,
then captures Cabal's package environment in `dist-newstyle/aoc-hls/`. It isolates
each day's module search path so multiple `Solution` or `Main` modules do not
collide. Historical `Main` sources with unconventional filenames get symlink
aliases in that ignored build directory; the originals stay untouched. Changes
to library sources, Cabal configuration and the guide invalidate the cradle.
It requires only the existing GHC/Cabal tools and never downloads dependencies.

An older year's nested `hie.yaml` takes precedence over this root configuration.
HLS is disabled for the archived 2022 tree using `cradle: none`, both at its year
root and in `2022/aoc22/hie.yaml`, which previously selected Stack. Those files
are ignored by HLS even when the editor opens that project directly. This does
not affect running its historical build commands or the runner's discovery.

If HLS was already running before this configuration was added, restart it once.
To check editor integration from the console:

```sh
./runner/haskell/test/check-editor.sh
```

`aoc guide` prints the Markdown embedded in the executable at build time, without
reading the current directory or discovering/running puzzles. Rebuild after guide
edits to update the embedded copy.

## Inputs and execution

Before building or running anything, the runner discovers the full selection and
strictly reads the first available input for each puzzle, in this order:

1. `<source-directory>/input.txt`
2. `<year>/dayNN/input.txt`
3. `<year>/input/dayNN.txt` (the historical 2024 layout)

Sample files such as `test.txt` are never substituted for missing real inputs.
Every missing input is reported with the attempted paths. Source/build failures,
missing inputs, unavailable parts, failed tests, crashes and timeouts produce a
nonzero final exit code while independent work continues. No matches also exits
nonzero. Normal puzzle execution never contacts Advent of Code. The explicit `new`
command performs the selected input request as described above.

Compilation is a separate sequential preparation phase, with isolated temporary
build directories and `-O2`. Once preparation is complete, **all selected parts
and all registered test suites start concurrently**, with no job-count cap.
A test action may manage its own internal concurrency. Worker build products,
input staging files, captured output and timing records are removed afterward.
Child processes run in their day/source directory, preserving relative paths
used by existing tests.

Per-part timings use a monotonic clock **inside the worker**. They include
parsing, evaluation and fully rendering the answer, excluding compilation,
process startup, input transfer and console printing. The displayed parts total
is the sum of individual part durations; wall time spans the earliest part start
to the latest part completion. With parallel parts these differ. Tests and
failed/timed-out workers report their complete job lifetime. No runtime is
claimed for parts rejected before execution.

Live terminal output shows completed/total puzzles, remaining puzzles, running
job count, and fixed chronological puzzle slots with separate part/test states.
It refreshes every 100ms in the terminal's alternate screen, restores the screen
and cursor, and prints the full final results to scrollback. Long runs may exceed
the visible terminal height; final output still contains every result. Plain or
redirected output contains preparation diagnostics and the complete final table.
Durations use microseconds, milliseconds, seconds or minutes; values strictly
over 15 seconds turn red in live terminals and final coloured terminal output.

The default deadline is **60 seconds per part and per test suite**, covering the
whole worker process, including startup. A deadline or cancellation kills the
worker's process group and reaps the child, including code that ignores SIGTERM.
Timeout cleanup uses Unix process groups, so macOS and Linux are supported.

## Existing solutions and shared library

The inventory found standalone Haskell programs in 2024 days 3 (DFA), 7, 9 and 11.
Each now has an adapter and official sample tests, while the original programs
remain intact. Day 3's DFA only implements B; request `--part b` for that day.
Real inputs are absent from this checkout and are deliberately not downloaded.

The shared library exposes these earlier-year module names so future solutions
can import them directly:

| Module | Contents and compatibility |
| --- | --- |
| `Search` | `bfs`, `bfsParents`, `bfsWithCount`; paths remain **goal to start**, as in 2022/2023. Duplicate neighbours are enqueued only once. The count excludes the start and discovered goal nodes. |
| `Lib` | Megaparsec helpers, `FromChar`/`FromString` parsing classes, linear `V2`/`V3` points and grids, neighbourhoods, frequencies, `pointsWhere` grid point sets, chunking, tuples, ranges, set operations, base conversion (`toBase`/`fromBase`), bitmask helpers (`bitmask`, `applyMask`, `allIndexes`), the Gauss sum `gauss` and inclusive range checks (`contains`, `containsV2`). `groupNs n []` correctly returns `Just []` for positive `n`. |
| `Debug` | `js`, `ts` and `ghciSol` for interactive debugging. |
| `AOC.Solution` | The year-independent part and test registration contract. |

Neighbour helper names use a dimension suffix. `IncludingCenter` makes it
explicit when the input point is part of the result; existing ordering and
returned points are preserved.

| Previous name | Unified name | Points returned |
| --- | --- | --- |
| `getNeighbors` | `getNeighbors2D` | 4 axis neighbours |
| `getNeighbors3` | `getNeighbors3D` | 6 axis neighbours |
| `getAllNeighbs` | `getAllNeighbors2D` | 8 neighbours, including diagonals |
| `getNine` | `getAllNeighborsIncludingCenter2D` | Full 3×3 square, 9 points |
| `getAllNeighbors3` | `getAllNeighborsIncludingCenter3D` | Full 3×3×3 cube, 27 points |

These helpers were inventoried from the identical 2022/2023 libraries; the old
projects keep their own copies to preserve their builds. The 2019 helpers are
an older subset; notably, its grid coordinates were one-based, while the shared
library follows the zero-based 2022/2023 convention. The runner now uses the upstream
Finite/Finitary packages; historical copies retain their attribution headers.
Repository licensing otherwise follows the root README.

An unadapted standalone `.hs` entry can be run explicitly with `--legacy`. It is
compiled and its original `main` runs, returning combined output and one wall
time. It receives stdin but may still use its original hardcoded file paths.
Part filtering and test-action registration require a `Solution.hs` adapter.
The pre-2024 project layouts are not automatically migrated or discovered.

## Verification approach

Tests preceded the initial discovery/rendering/helper implementation. The suite
covers filters, future-year and language-directory discovery, input failures,
numeric ordering, progress/timing rendering, CLI validation, BFS compatibility,
forced subprocess termination, and overlapping execution. End-to-end fixtures
compile real workers using the shared Cabal library, verify that a failing test
does not suppress the selected part, verify that part B is not invoked under an
A filter, and use a three-way barrier to prove both parts and tests overlap. Direct
QuickCheck failures, HUnit failures/errors and explicit nonzero test exits are
also checked without cancelling either puzzle part.
The dependency fixture imports the supported solution package set and checks all language defaults and executes
real Criterion measurements. Benchmark regressions verify the phase barrier,
sequential execution, opt-in behavior, clean worker arguments, input delivery,
failure propagation and the configured deadline. HLS checks the same import fixture.
The 2024 adapters also run their own sample assertions through the runner.
