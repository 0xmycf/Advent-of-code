{
  description = "Advent of Code Haskell runner, shared library and editor environment";

  # Pin a cached Nixpkgs revision providing the GHC 9.10.3 package set.
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/439482a76222eff9b245e5510a9cb0f1c9e0c589";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "aarch64-darwin" "x86_64-darwin" "aarch64-linux" "x86_64-linux" ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
      environments = forAllSystems (system:
        let
          # The repository's noncommercial license is classified as unfree by Nixpkgs.
          # Permit this local package without allowing unrelated unfree dependencies.
          pkgs = import nixpkgs {
            inherit system;
            config.allowUnfreePredicate = package: nixpkgs.lib.getName package == "aoc-runner";
          };
          haskell = pkgs.haskell.packages.ghc9103;
          source = pkgs.lib.cleanSourceWith {
            src = ./runner/haskell;
            filter = pkgs.lib.cleanSourceFilter;
          };
          definition = haskell.callCabal2nix "aoc-runner" source { };

          # Integration tests compile workers against the installed library. Run
          # them as a separate check after installation, rather than during Setup test.
          library = pkgs.haskell.lib.dontCheck definition;
          workerGhc = haskell.ghcWithPackages (_: [ library ]);

          # The executable compiles arbitrary future days at runtime, so its
          # runtime PATH needs the compiler and registered shared library too.
          runner = pkgs.runCommand "aoc-runner" {
            nativeBuildInputs = [ pkgs.makeWrapper ];
            meta.mainProgram = "aoc";
          } ''
            mkdir -p "$out/bin"
            makeWrapper ${library}/bin/aoc "$out/bin/aoc" \
              --prefix PATH : ${pkgs.lib.makeBinPath [ workerGhc pkgs.cabal-install pkgs.curl ]}
          '';
        in {
          inherit runner library workerGhc;

          shell = haskell.shellFor {
            packages = _: [ definition ];
            nativeBuildInputs = [
              pkgs.cabal-install
              pkgs.gnumake
              pkgs.curl
              haskell.haskell-language-server
            ];

            # Open the editor on the repository root when entering the shell.
            # Skipped for non-interactive uses such as `--command`, and when
            # already inside a shell started from here.
            shellHook = ''
              if [ -t 0 ] && [ -z "$AOC_ZED_OPENED" ] && command -v zed >/dev/null 2>&1; then
                export AOC_ZED_OPENED=1
                zed . >/dev/null 2>&1 || true
              fi
            '';
          };

          tests = pkgs.runCommand "aoc-runner-tests" {
            nativeBuildInputs = [ workerGhc pkgs.bash pkgs.coreutils ];
          } ''
            ghc -package aoc-runner -e 'mapM_ putStrLn AOC.Runner.Language.languageOptions' > language-options
            ghc @language-options -threaded -O1 -i${./runner/haskell/test} -outputdir . ${./runner/haskell/test}/Spec.hs -o runner-tests
            ./runner-tests
            touch "$out"
          '';

          scaffold = pkgs.runCommand "aoc-runner-scaffold" {
            nativeBuildInputs = [ runner workerGhc ];
          } ''
            mkdir -p "$TMPDIR/puzzles/2099/day01"
            printf 'synthetic-sample\n' > "$TMPDIR/puzzles/2099/day01/test.txt"
            aoc new --year 2099 --day 1 --root "$TMPDIR/puzzles" --no-input
            test -L "$TMPDIR/puzzles/2099/day01/haskell/input.test.txt"
            test "$(readlink "$TMPDIR/puzzles/2099/day01/haskell/input.test.txt")" = '../test.txt'
            grep -Fx synthetic-sample "$TMPDIR/puzzles/2099/day01/haskell/input.test.txt"
            ghc -package aoc-runner -e 'mapM_ putStrLn AOC.Runner.Language.languageOptions' > language-options
            ghc @language-options -fno-code -outputdir . "$TMPDIR/puzzles/2099/day01/haskell/Solution.hs"
            cat > metadata.hs <<'HASKELL'
            import qualified AOC.Solution as AOC
            import qualified Solution
            import System.Environment (withArgs)
            main :: IO ()
            main = withArgs ["--describe"] (AOC.workerMain Solution.solution)
            HASKELL
            ghc @language-options -v0 -i"$TMPDIR/puzzles/2099/day01/haskell" metadata.hs -o metadata
            ./metadata > metadata.txt
            grep -Fx '(True,True,True,True)' metadata.txt
            aoc new --year 2099 --day 1 --root "$TMPDIR/puzzles" --no-input
            test ! -e "$TMPDIR/puzzles/2099/input/day01.txt"
            touch "$out"
          '';

          example = pkgs.runCommand "aoc-runner-framework-examples" {
            nativeBuildInputs = [ runner ];
          } ''
            aoc --root ${./runner/haskell/examples} --plain > results.txt
            grep -F '2/2 puzzles finished' results.txt
            grep -F '+++ OK, passed 100 tests.' results.txt
            grep -F 'Errors: 0  Failures: 0' results.txt
            cp results.txt "$out"
          '';

          benchmarks = pkgs.runCommand "aoc-runner-registered-benchmarks" {
            nativeBuildInputs = [ runner workerGhc ];
          } ''
            mkdir -p "$TMPDIR/puzzles/2099/day01/haskell"
            runghc ${./runner/haskell/test/DependencyFixture.hs} > "$TMPDIR/puzzles/2099/day01/haskell/Solution.hs"
            printf abc > "$TMPDIR/puzzles/2099/day01/haskell/input.txt"
            aoc bench --root "$TMPDIR/puzzles" --year 2099 --day 1 --plain > results.txt
            grep -F 'Benchmarks 1/1: 2099/day1' results.txt
            grep -F 'Tests: Passed' results.txt
            grep -Fx abc "$TMPDIR/puzzles/2099/day01/haskell/benchmarks-ran"
            cp results.txt "$out"
          '';
        });
    in {
      packages = forAllSystems (system: {
        default = environments.${system}.runner;
        aoc-runner = environments.${system}.runner;
        library = environments.${system}.library;
      });
      apps = forAllSystems (system: {
        default = {
          type = "app";
          meta.description = "Run Advent of Code solutions and their tests";
          program = "${environments.${system}.runner}/bin/aoc";
        };
      });
      devShells = forAllSystems (system: {
        default = environments.${system}.shell;
      });
      checks = forAllSystems (system: {
        runner-tests = environments.${system}.tests;
        new-day-scaffold = environments.${system}.scaffold;
        framework-examples = environments.${system}.example;
        registered-benchmarks = environments.${system}.benchmarks;
      });
    };
}
