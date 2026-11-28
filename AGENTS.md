# Working in this repository

This is a personal Advent of Code workspace. The owner wants to solve the puzzles
themselves. Agents normally work on the runner and its tooling, not puzzle answers.

## Scope

- Do not implement, finish, optimize, refactor or reformat puzzle solutions under
  the year directories unless the user explicitly asks for that work. This also
  applies to historical helpers, tests, inputs and code in other languages.
- Keep changes outside `runner/haskell/` limited to integration needed for the
  requested tooling: root/year Makefiles, Cabal/editor configuration, ignore rules
  and documentation. Do not clean up unrelated code.
- The existing 2024 `Solution.hs` files are adapters around the owner's solutions.
  Preserve their algorithms. Synthetic examples inside the runner are available
  for testing tooling without solving a real puzzle.
- Scaffolding an empty solution when requested is fine. Leave the puzzle logic
  and answers to the owner.

## Version control and external access

- Use `jj` for all version control; never run Git directly.
- Never commit or push without the user's explicit approval. A request to organize
  or split changes permits the requested local history work; pushing still needs
  its own instruction.
- Never install packages or download dependencies/files without explicit approval.
  This includes Nix downloads. Prefer the offline commands below.
- Use a generic User-Agent such as `Mozilla/5.0`. Never put an email address or
  personal information in a request. If work would send personal information to
  an external service, stop and tell the user before proceeding.
- Do not read, print or commit real inputs or session credentials. Keep inputs
  ignored by the existing directory/glob rules, not individual filename entries.
  The checked-in runner examples contain synthetic fixtures, not private inputs.
- To inspect reported code issues, run `code_tickets` from the repository root.
  `uuid list` is globally scoped; filter out unrelated projects.

## Runner entry points

The Haskell implementation, shared library, examples, tests and pinned Nix flake
live in `runner/haskell/`. Read its [agent notes](runner/haskell/AGENTS.md) and
[user guide](runner/haskell/README.md) before changing it.

From the repository root, use `make build`, `make test`, `make example`,
`make check-editor` and `make guide`. Inside a year directory, the same shortcuts
work; `make run DAY=1` infers the year. Explicit `YEAR=...` overrides that default.
2022 is intentionally ignored by HLS; do not re-enable its old Stack cradle.
