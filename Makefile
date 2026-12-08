# Small wrapper around offline Cabal builds and the Haskell runner commands.
.DEFAULT_GOAL := help

# Resolve paths from this file, including when a year Makefile includes it.
AOC_ROOT := $(abspath $(dir $(lastword $(MAKEFILE_LIST))))

CABAL ?= cabal
PUZZLE_ROOT ?= .
YEAR ?=
DAY ?=
PART ?=
TIMEOUT ?=
COOKIE_FILE ?= cookie.txt
NO_INPUT ?= 0
ARGS ?=

CABAL_PROJECT = $(CABAL) --config-file=runner/haskell/cabal.config
AOC = $(CABAL_PROJECT) run aoc --offline --

# Preserve spaces and apostrophes in individual option values passed to the shell.
quote = '$(subst ','"'"',$(1))'
RUN_FLAGS = --root $(call quote,$(PUZZLE_ROOT)) \
	$(if $(strip $(YEAR)),--year $(call quote,$(YEAR))) \
	$(if $(strip $(DAY)),--day $(call quote,$(DAY))) \
	$(if $(strip $(PART)),--part $(call quote,$(PART))) \
	$(if $(strip $(TIMEOUT)),--timeout $(call quote,$(TIMEOUT)))

.PHONY: help new run bench example guide build test check-editor

help:
	@printf '%s\n' \
	  'make new YEAR=2026 DAY=1           Scaffold Haskell and fetch its released input' \
	  'make new YEAR=2026 DAY=1 NO_INPUT=1 Scaffold without input download' \
	  'make new YEAR=2026 DAY=1 COOKIE_FILE=/path/token Use another token file' \
	  'make run YEAR=2024 DAY=11 PART=b   Run a selection, including its tests' \
	  'Inside a year: make run DAY=1     Infer YEAR from that directory' \
	  'make bench DAY=1                 Tests first (no parts), then serial benchmarks; ARGS=--strict' \
	  'Inside a year: make new DAY=2     Create a Haskell day in that year' \
	  'make run YEAR=2024                Run both parts of every Haskell day' \
	  'make run TIMEOUT=180              Override the 60-second deadline' \
	  'make run TIMEOUT=none             Disable the runtime deadline' \
	  'make run ARGS="--plain --legacy"  Pass additional runner flags' \
	  'make run PUZZLE_ROOT=/path        Use another puzzle root' \
	  'make example                     Run the self-contained example' \
	  'make guide                       Print the complete runner guide' \
	  'make build                       Build the runner and shared library' \
	  'make test                        Run the runner regression suite' \
	  'make test YEAR=2026 DAY=1         Run selected puzzle tests; no input download' \
	  'make check-editor                Verify HLS support for solutions' \
	  'At the repository root, omitted filters select all matching puzzles.' \
	  'Puzzle and cookie paths are relative to the repository root.'

# new downloads an input unless NO_INPUT=1; YEAR and DAY are required by the CLI.
new:
	cd $(call quote,$(AOC_ROOT)) && $(AOC) new --root $(call quote,$(PUZZLE_ROOT)) \
	  $(if $(strip $(YEAR)),--year $(call quote,$(YEAR))) \
	  $(if $(strip $(DAY)),--day $(call quote,$(DAY))) \
	  --cookie-file $(call quote,$(COOKIE_FILE)) $(if $(filter 1,$(NO_INPUT)),--no-input) $(ARGS)

# Day tests always run alongside selected puzzle parts; ARGS is a shell flag list.
run:
	cd $(call quote,$(AOC_ROOT)) && $(AOC) $(RUN_FLAGS) $(ARGS)

# Benchmarks are opt-in: tests run first, then benchmarks (--strict skips them on failure).
bench:
	cd $(call quote,$(AOC_ROOT)) && $(AOC) bench $(RUN_FLAGS) $(ARGS)

example:
	+$(MAKE) --no-print-directory -C $(call quote,$(AOC_ROOT)) run PUZZLE_ROOT=runner/haskell/examples YEAR=2099

guide:
	cd $(call quote,$(AOC_ROOT)) && $(AOC) guide

build:
	cd $(call quote,$(AOC_ROOT)) && $(CABAL_PROJECT) build all --offline

test:
ifneq ($(strip $(YEAR)$(DAY)),)
	cd $(call quote,$(AOC_ROOT)) && $(AOC) test $(RUN_FLAGS) $(ARGS)
else
	cd $(call quote,$(AOC_ROOT)) && sh runner/haskell/test/check-make.sh
	cd $(call quote,$(AOC_ROOT)) && $(CABAL_PROJECT) test all --offline --test-show-details=direct
endif

check-editor:
	cd $(call quote,$(AOC_ROOT)) && ./runner/haskell/test/check-editor.sh
