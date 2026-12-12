# Agent Instructions

Advent of Code solutions in Common Lisp: `src/<year>/dayNN.lisp`, shared
helpers in `src/utils.lisp`, vendored libraries in `vendor/`.

## Interactive Shell

```bash
make start              # SBCL REPL (sbcl-vlime) with ./.env and the AOC system loaded
```

## Tests

```bash
make test               # Load :aoc/tests and run (asdf:test-system :aoc) on SBCL
make test-ros           # Same, through Roswell
make report-warnings    # Report compiler warnings
```

`make vendor` regenerates `vendor/quickutils.lisp`.  `make mlutils` re-vendors
`vendor/mlutils` from ~/Workspace/mlutils: the only copy of MLUTILS and
`:MLUTILS-SYNTAX` loaded (classified uses it too; `make cl-classified` does not
vendor cl-encrypted's own copy).

## Issue Tracking

Work is tracked with **bd (beads)**. Run `bd prime` for workflow context.

- Use `bd` for all task tracking; no markdown TODO lists.
- Use `bd remember` for persistent knowledge; no MEMORY.md files.
- Do not commit, push, or run `bd dolt push` unless explicitly asked.
