# Advent of Code solutions in Common Lisp

Open work is tracked with beads: run `bd ready` to see what can be worked on.

## Prerequisites

- SBCL with Quicklisp, for example through [Roswell](https://github.com/roswell/roswell).
  Lisp libraries are fetched by Quicklisp when the `aoc` system is loaded.
- [GLPK](https://www.gnu.org/software/glpk/), the GNU Linear Programming Kit.
  `linear-programming-glpk` (used by 2025/10) loads `libglpk` at load time, so
  `aoc` fails to load without it.

macOS:

```bash
brew bundle             # installs everything listed in ./Brewfile
```

Debian / Ubuntu:

```bash
sudo apt-get install libglpk-dev
```

CI installs the same package in `.github/workflows/ci.yml`; keep that step,
the `Brewfile` and this list in step.
