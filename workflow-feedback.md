# Workflow feedback - dctools

**Tooling friction only** - devtools/R CMD check quirks, CI problems, formatting-tool
issues. Kept distinct from `memos/decisions.md` (decisions).

Format: `YYYY-MM-DD - <tool> - friction - -> action`

---

2026-07-10 - air - `air` binary not on PATH in this environment; could not run `air format .` before commit -> hand-matched surrounding style; install air (cargo/binary) to restore the format step.
2026-12-01 - R libraries - the default `Rscript` (R 4.5.3) lacks `gert` (an Import) and R 4.6.1 lacks `devtools`, `dbplyr`, `gtsummary` and `janitor` -> ran `roxygen2::roxygenise()`, `testthat::test_local()` and `rcmdcheck::rcmdcheck(args = c("--no-manual", "--as-cran"))` with `_R_CHECK_FORCE_SUGGESTS_=false` under `/opt/R/4.6.1`; install devtools and the three Suggests there to restore the documented commands.
2026-12-01 - air - `air format .` reformats ~40 files on `main` that no PR touched (same air 0.13.0 as Positron's bundle; main was simply never formatted). Resolved 2026-12-02: owner made formatting the default; one `style:` commit formats everything and is listed in `.git-blame-ignore-revs`.
2026-12-03 - trust CI - from 2026-12-01 to 2026-12-03, `ownership-review` failed ~7 times without a rules verdict ("GitHub refused to rerun ownership run ... (HTTP 403)", "no ownership run on <sha>; close and reopen the PR"), `ownership` hit `startup_failure` 3 times, and once flagged a commit "pushed by an unknown identity" (run 46960634027) -> left as is in dctools (the files are hash-pinned by `biostat-trust apply`); fix in the biostat plugin's trustlib (`rerun.py`, attribution of pushers). The gate-tag rulesets and the `tests/audit/**` rule are analysis-project gates with nothing to guard in dctools; whether to apply them only to analysis repos is also a plugin decision.
2026-12-03 - GitHub App - the support App cannot push `.github/workflows/` changes ("refusing to allow a GitHub App to create or update workflow ... without `workflows` permission") -> by design; the owner pushes CI changes.
