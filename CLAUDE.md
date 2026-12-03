# tmuxel

tmux sessions/windows from Emacs as an ICR app on VOMPECCC. Read DESIGN.org first.

## Build & Test

Everything goes through the Makefile; CI (.github/workflows/test.yml) runs
the same targets:

```sh
make compile            # byte-compile, warnings are errors
make test               # unit + feature tests, bare emacs -Q
make test-degrade       # proves no optional package is needed
make deps               # Consult/Marginalia/Embark + linters into .deps/
make test-integration   # with Consult/Marginalia/Embark present
make test-backends      # ghostel/vterm/eat/term (test/run-backend-tests.sh)
make lint               # package-lint, checkdoc, relint
```

Tests run their own tmux server (`-L tmuxel-test-<pid>`) with the `term`
backend; never point tests at the default server.  Panes in tests run fixed
commands (`respawn-pane -k`), never a login shell: shell banners race the
assertions.

## Rules

- No hard dependency beyond Emacs 29.1. Consult/Marginalia/Embark/ghostel are
  optional: guard with `featurep`/`fboundp`, declare with `declare-function`
  and `defvar`, never `require` them at top level.
- Keep state keyed by tmux ids (`$N`, `@N`, `%N`), never names.
- Actions are functions of one canonical target string; add them to
  `tmuxel-actions` so Embark and the fallback menu both get them.
- Never set `destroy-unattached` on a helper (tmux destroys an unattached
  session at once) and never kill helpers asynchronously (races a reopen).
- Conventional commits (`feat:`, `fix:`, `chore:`); `tmuxel-` public,
  `tmuxel--` private; docstrings on everything public;
  `lexical-binding: t` on every file.
