# AGENTS.md

Notes for coding agents that work on test-check.el itself. To use test-check in another project, read `skills/test-check-el/SKILL.md`.

## Commands

- `make deps` installs package-lint, pkg-info and buttercup into `.elpa/`.
- `make test` runs the ERT suite (`test/*-tests.el`), then the buttercup specs (`test/test-check-buttercup.el`).
- `make lint` runs package-lint and checkdoc, `make check-compile` byte-compiles with warnings as errors, and `make melpazoid` runs the checks a MELPA reviewer runs.
- Every target starts Emacs with `--init-directory .sandbox`. Do the same for any Emacs you start: `-Q` and `--batch` alone still write into `~/.emacs.d`.

## Rules

- Behavior follows test.check 1.1.3, learned from its documentation and from runs of the clojure CLI. Never translate test.check's source: it is EPL-1.0, which is not compatible with the GPL.
- Names and behavior stay test.check's. An Elisp addition is opt-in, or named after a library Clojure users know, such as test.chuck's `checking`.
- A test that asserts over random values uses a fixed seed, unless its failure odds are below 1e-12.
- Catch an expected ERT failure outside `should`. On Emacs 29, an `ert-test-failed` raised while a `should` evaluates its arguments fails the test, even inside `condition-case`.
- CI runs Emacs 29.4 and 31.1. `make lint` turns on checkdoc's verb check, which Emacs 29 and 30 run by default and 31 does not.
- The examples in README.org come from real runs. Rerun an example when a change alters what it shows.
- Every change gets a test and an entry under Unreleased in changelog.org.
