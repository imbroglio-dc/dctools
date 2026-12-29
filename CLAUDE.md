# dctools

A personal R package of tested helper functions for prediction- and causal-inference research.
Orientation is in `OVERVIEW.md`; current status in `STATUS.md` (refresh it with `/update-status`).

## Data sensitivity: none

This repo is public. Code, tests, examples and fixtures use synthetic data only, because a real
value pushed here can't be recalled.

## What belongs here

`dctools` holds mechanics; the biostat skills hold judgment, so keep "when and why" out of
roxygen. Add a function when a real analysis or biostat skill needs it, not because `ROADMAP.md`
lists it. Project-specific logic stays in the project. Friction with a dctools function or its
tooling goes in `workflow-feedback.md`.

## Package rules

- Call imports as `pkg::fn()` so `NAMESPACE` stays export-only; keep `Imports` minimal. Optional
  packages go in `Suggests` behind `requireNamespace()`.
- Every export has a test; R CMD check won't notice a missing one.
- Before pushing, run `devtools::document()`, `test()` and `check()`. CI fails on warnings,
  including non-ASCII in `R/`. Never hand-edit `man/`.
- A fresh worktree has no built package state, so run `document()` and `test()` there before
  trusting any result.
- Run `air format .` before every commit and keep whatever it changes, even in files the change did
  not touch. A large pure-formatting diff goes in its own `style:` commit, listed in
  `.git-blame-ignore-revs`.

## Conventions

- **Data manipulation:** `dplyr` surface grammar; `arrow`/`dbplyr` for large data (same
  verbs); `data.table` only for profiled hot paths.
- **Naming:** `snake_case` vars/columns; `.dot_prefixed` internals. Functions are verbs,
  `verb_noun()`: a constructor is `create_report()`, never `report_new()`. The one exception is
  ggplot2 themes, `theme_*()`. When renaming an export, keep the old name as a silent alias
  (`#' @rdname <new name>`), because analysis projects call it, and test it in `test-old-names.R`.

## CI and frozen files

- R-CMD-check runs on PRs only (Windows and Ubuntu, both required). Add a job only if it would
  catch a real failure.
- Files under `frozen` in `.github/workflows/trust/trust.yaml` wait for the owner's approval;
  change them in their own PR.
- Never edit the `ownership*` or `trust/` workflows here: `biostat-trust apply` writes and
  hash-pins them. Change them in the biostat plugin.
