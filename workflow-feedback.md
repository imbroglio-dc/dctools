# Workflow feedback - dctools

**Tooling friction only** - devtools/R CMD check quirks, CI problems, formatting-tool
issues. Kept distinct from `memos/decisions.md` (decisions).

Format: `YYYY-MM-DD - <tool> - friction - -> action`

---

2026-07-10 - air - `air` binary not on PATH in this environment; could not run `air format .` before commit -> hand-matched surrounding style; install air (cargo/binary) to restore the format step.
2026-12-01 - R libraries - the default `Rscript` (R 4.5.3) lacks `gert` (an Import) and R 4.6.1 lacks `devtools`, `dbplyr`, `gtsummary` and `janitor` -> ran `roxygen2::roxygenise()`, `testthat::test_local()` and `rcmdcheck::rcmdcheck(args = c("--no-manual", "--as-cran"))` with `_R_CHECK_FORCE_SUGGESTS_=false` under `/opt/R/4.6.1`; install devtools and the three Suggests there to restore the documented commands.
2026-12-01 - air - the air on PATH (Positron bundle 0.32) reformats ~30 files on `main` that no PR touched, so `air format R tests` turns a focused change into a 3000-line diff -> did not run it; edits match surrounding style. Pin one air version (air.toml or CI `air format --check`) and format `main` once.
