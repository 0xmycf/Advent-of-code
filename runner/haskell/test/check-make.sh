#!/bin/sh
# Exercise real Make recipes with a fake Cabal; no builds or requests are made.
set -eu
# Check defaults independently of flags/variables supplied to the outer make test.
unset MAKEFLAGS MFLAGS MAKEOVERRIDES YEAR DAY PART TIMEOUT PUZZLE_ROOT COOKIE_FILE NO_INPUT ARGS CABAL
test_directory=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repository=$(CDPATH= cd -- "$test_directory/../../.." && pwd)
fixture=$(mktemp -d)
fixture=$(CDPATH= cd -- "$fixture" && pwd -P)
trap 'rm -rf "$fixture"' EXIT HUP INT TERM
cp "$repository/Makefile" "$fixture/Makefile"
mkdir "$fixture/2026"
mkdir -p "$fixture/runner/haskell/test"
# Stub the test preflight in the fixture to avoid recursively running this check.
printf '%s\n' '#!/bin/sh' 'printf "Make preflight ran\\n"' > "$fixture/runner/haskell/test/check-make.sh"
cp "$repository/runner/haskell/templates/YearMakefile" "$fixture/2026/Makefile"
cat > "$fixture/cabal" <<'CABAL'
#!/bin/sh
printf 'cwd=%s\n' "$PWD"
printf 'arg=%s\n' "$@"
CABAL
chmod +x "$fixture/cabal"

# Check a complete argument line without interpreting spaces or shell syntax.
expect_line() {
    case "
$output
" in
        *"
$1
"*) ;;
        *) printf 'Missing line: %s\nOutput:\n%s\n' "$1" "$output" >&2; exit 1 ;;
    esac
}

output=$(make -s -C "$fixture/2026" run DAY=1 CABAL="$fixture/cabal")
expect_line "cwd=$fixture"
expect_line 'arg=--config-file=runner/haskell/cabal.config'
expect_line 'arg=--year'
expect_line 'arg=2026'
expect_line 'arg=--day'
expect_line 'arg=1'

output=$(make -s -C "$fixture/2026" bench DAY=1 CABAL="$fixture/cabal")
expect_line "cwd=$fixture"
expect_line 'arg=bench'
expect_line 'arg=2026'
expect_line 'arg=1'

output=$(make -s -C "$fixture/2026" new DAY=2 NO_INPUT=1 CABAL="$fixture/cabal")
expect_line 'arg=new'
expect_line 'arg=2026'
expect_line 'arg=--no-input'
expect_line 'arg=cookie.txt'

output=$(make -s -C "$fixture/2026" run YEAR=2024 PART=b PUZZLE_ROOT="puzzles with ' quotes" CABAL="$fixture/cabal")
expect_line 'arg=2024'
expect_line 'arg=b'
expect_line "arg=puzzles with ' quotes"

output=$(make -s -C "$fixture/2026" example CABAL="$fixture/cabal")
expect_line "cwd=$fixture"
expect_line 'arg=runner/haskell/examples'
expect_line 'arg=2099'

for target in build test guide; do
    output=$(make -s -C "$fixture/2026" "$target" CABAL="$fixture/cabal")
    expect_line "cwd=$fixture"
done

output=$(make -s -C "$fixture" run DAY=1 CABAL="$fixture/cabal")
case "$output" in
    *arg=--year*) printf 'Root invocation unexpectedly inferred a year\n' >&2; exit 1 ;;
esac
printf 'Make shortcuts passed from root and year directories.\n'
