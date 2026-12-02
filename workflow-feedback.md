# Workflow feedback - dctools

**Tooling friction only** - devtools/R CMD check quirks, CI problems, formatting-tool
issues. Kept distinct from `memos/decisions.md` (decisions).

Format: `YYYY-MM-DD - <tool> - friction - -> action`

---

2026-07-10 - air - `air` binary not on PATH in this environment; could not run `air format .` before commit -> hand-matched surrounding style; install air (cargo/binary) to restore the format step.
2026-12-01 - R libraries - the default `Rscript` (R 4.5.3) lacks `gert` (an Import) and R 4.6.1 lacks `devtools`, `dbplyr`, `gtsummary` and `janitor` -> ran `roxygen2::roxygenise()`, `testthat::test_local()` and `rcmdcheck::rcmdcheck(args = c("--no-manual", "--as-cran"))` with `_R_CHECK_FORCE_SUGGESTS_=false` under `/opt/R/4.6.1`; install devtools and the three Suggests there to restore the documented commands.
2026-12-01 - air - `air format .` reformats ~40 files on `main` that no PR touched (same air 0.13.0 as Positron's bundle; main was simply never formatted). Resolved 2026-12-02: owner made formatting the default; one `style:` commit formats everything and is listed in `.git-blame-ignore-revs`.
