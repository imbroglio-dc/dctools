# Project scaffolding ---------------------------------------------------------

#' Create the standard project directory skeleton
#'
#' Idempotent. Creates `code/`, `data/`, `output/`, `docs/`, and `tests/`
#' subtrees under `path` (only those requested), each with a `.gitkeep` marker,
#' and ensures `scratch/` is git-ignored.
#'
#' @param path Project root (default current directory).
#' @param code,data,output,docs,tests Logical; create that subtree.
#' @param extra Optional character vector of additional relative dirs to create.
#' @return `path`, invisibly.
#' @export
make_file_dirs <- function(
  path = ".",
  code = TRUE,
  data = TRUE,
  output = TRUE,
  docs = TRUE,
  tests = TRUE,
  extra = NULL
) {
  subtrees <- c(
    if (code) c("code/functions", "code/analysis"),
    if (data) c("data/raw", "data/processed", "data/metadata"),
    if (output) c("output/tables", "output/figures", "output/models"),
    if (docs) "docs",
    if (tests) "tests/testthat",
    extra
  )
  for (d in subtrees) {
    abs <- fs::path(path, d)
    fs::dir_create(abs)
    keep <- fs::path(abs, ".gitkeep")
    if (!fs::file_exists(keep)) fs::file_create(keep)
  }
  .ensure_gitignore_entry(path, "scratch/")
  fs::dir_create(fs::path(path, "scratch"))
  invisible(path)
}

#' Scaffold a new research project
#'
#' Creates a project of one of two archetypes:
#' * `"analysis"` - builds the `code/` + `data/` + `output/` skeleton via
#'   [make_file_dirs()] and writes the project mechanics directly (a PHI-aware
#'   `.gitignore`, an initialised `renv` project (lockfile, which records the R
#'   version, and a guarded activation `.Rprofile`), `<name>.Rproj`, a README
#'   stub, the `memos/` state stack, `contracts/requirements.yml` declaring
#'   `docs/sap/sap.qmd` as a decision document, a content-free placeholder
#'   at that path when none exists (no headings or guidance, which are the
#'   `project-setup` skill's template; one open item, so a release blocks
#'   until the plan is written; a `dctools-sap-placeholder` marker comment
#'   says it may be replaced), and an
#'   optional `targets` pipeline stub that attaches no packages and names the
#'   disclosure-safe runner).
#'   If `renv` isn't installed, initialisation is skipped with a warning rather
#'   than failing the scaffold.
#'   No per-project feedback log is written: feedback about a reusable
#'   capability (a skill, plugin, or command) belongs in the repo that owns
#'   that capability (e.g. this package's own `workflow-feedback.md`, or
#'   `biostat-support`'s), not scattered across every analysis project that
#'   happens to use it. It writes **no** `CLAUDE.md` and **no** `.claude/`:
#'   the `project-setup` skill (biostat plugin) writes both the router and the
#'   traveling `.claude/hooks/` guard set, copied from the plugin's own canonical
#'   copy (`plugins/biostat/hooks/`) - not from an installed kernel. PHI
#'   protection that must travel with the repo regardless lives in the
#'   `.gitignore` (raw/derived data and data extensions are ignored).
#' * `"package"` - wraps [usethis::create_package()] and layers the package
#'   best-practices set (MIT license, testthat 3, roxygen markdown, pkgdown,
#'   R-CMD-check + coverage + pkgdown GitHub Actions, NEWS, self-contained
#'   `.claude/`).
#'
#' @param name Project name (also the new directory name).
#' @param path Parent directory in which to create the project (default ".").
#' @param type `"analysis"` or `"package"`.
#' @param targets Logical; for analysis projects, scaffold a `_targets.R` stub.
#' @param git Logical; initialise a fresh git repository (default `TRUE`).
#' @return The created project path, invisibly.
#' @seealso The `project-setup` skill (biostat marketplace), which calls this to
#'   scaffold mechanics and then generates the project router.
#' @export
create_project <- function(
  name,
  path = ".",
  type = c("analysis", "package"),
  targets = FALSE,
  git = TRUE
) {
  type <- match.arg(type)
  dest <- fs::path(path, name)
  if (fs::dir_exists(dest) && length(fs::dir_ls(dest)) > 0L) {
    cli::cli_abort("{.path {dest}} already exists and is not empty.")
  }
  switch(
    type,
    analysis = .create_analysis_project(name, dest, targets, git),
    package = .create_package_project(name, dest, git)
  )
  cli::cli_alert_success("Created {type} project at {.path {dest}}.")
  invisible(dest)
}

# --- internals ----------------------------------------------------------------

.create_analysis_project <- function(name, dest, targets, git) {
  make_file_dirs(dest) # code/ data/ output/ docs/ tests/ skeleton + scratch/
  .write_analysis_gitignore(dest) # PHI-aware; overwrites the scratch-only stub
  .init_renv(dest)
  .write_rprofile(dest) # overwrites renv::init()'s own .Rprofile with our guarded line
  .write_rproj(dest, name)
  .write_analysis_readme(dest, name)
  .write_state_stack(dest)
  .write_requirements_stub(dest)
  if (isTRUE(targets)) {
    .write_targets_stub(dest)
  }
  if (isTRUE(git)) .git_init(dest)
}

.create_package_project <- function(name, dest, git) {
  usethis::create_package(dest, open = FALSE, rstudio = FALSE)
  usethis::with_project(dest, quiet = TRUE, code = {
    .try("MIT license", usethis::use_mit_license("David Chen"))
    .try("roxygen markdown", usethis::use_roxygen_md())
    .try("testthat 3", usethis::use_testthat(3))
    .try("package doc", usethis::use_package_doc())
    .try("NEWS", usethis::use_news_md())
    .try("readme", usethis::use_readme_md())
    .try("pkgdown", usethis::use_pkgdown())
    .try("R-CMD-check CI", usethis::use_github_action("check-standard"))
    .try("coverage CI", usethis::use_github_action("test-coverage"))
    .try("pkgdown CI", usethis::use_github_action("pkgdown"))
  })
  .write_air_toml(dest)
  .write_claude_package(dest)
  if (isTRUE(git)) .git_init(dest)
}

.try <- function(label, expr) {
  tryCatch(force(expr), error = function(e) {
    cli::cli_alert_warning("Skipped {label}: {conditionMessage(e)}")
  })
}

#' @keywords internal
#' @noRd
.write_state_stack <- function(dest) {
  # Directory + pure-mechanical stub only. The *content* template
  # (memos/decisions.md seed) is biostat-owned and dropped in by the
  # project-setup skill, same as its README.md orientation content and
  # STATUS.md - one home per fact, not duplicated here. No
  # workflow-feedback.md: tooling/capability feedback belongs in the repo
  # that owns the capability being given feedback about, not in every
  # scaffolded analysis project (see create_project() docs).
  memos <- fs::path(dest, "memos")
  fs::dir_create(memos)
  keep <- fs::path(memos, ".gitkeep")
  if (!fs::file_exists(keep)) fs::file_create(keep)
}

.init_renv <- function(dest) {
  if (!requireNamespace("renv", quietly = TRUE)) {
    cli::cli_alert_warning(
      "renv not installed; skipping renv::init() (run it manually later)."
    )
    return(invisible(NULL))
  }
  .try("renv init", renv::init(project = dest, restart = FALSE, load = FALSE))
}

.write_rprofile <- function(dest) {
  writeLines(
    c(
      "# renv activation - guarded so the project loads cleanly *before*",
      "# renv::init() has been run.",
      "if (file.exists(\"renv/activate.R\")) source(\"renv/activate.R\")"
    ),
    fs::path(dest, ".Rprofile")
  )
}

.write_rproj <- function(dest, name) {
  writeLines(
    c(
      "Version: 1.0",
      "",
      "RestoreWorkspace: No",
      "SaveWorkspace: No",
      "AlwaysSaveHistory: No",
      "",
      "EnableCodeIndexing: Yes",
      "UseSpacesForTab: Yes",
      "NumSpacesForTab: 2",
      "Encoding: UTF-8",
      "",
      "RnwWeave: knitr",
      "LaTeX: XeLaTeX"
    ),
    fs::path(dest, paste0(name, ".Rproj"))
  )
}

.write_analysis_readme <- function(dest, name) {
  writeLines(
    c(
      paste0("# ", name),
      "",
      "{{ONE-LINE description of the project.}}",
      "",
      "## Layout",
      "",
      "```",
      "code/functions/   pure, documented, reusable functions (no library() calls)",
      "code/analysis/    scripts or _targets.R that orchestrate the functions",
      "data/raw/         read-only raw inputs (git-ignored - PHI)",
      "data/processed/   derived analysis datasets (git-ignored); processed means it went",
      "                   through some pipeline step, NOT that it is de-identified",
      "data/metadata/    publishable, paper-shaped codebooks / dictionaries (versioned)",
      "output/           tables, figures, models (git-ignored; markers kept)",
      "docs/             rendered deliverables (reports, slides) - versioned",
      "tests/testthat/   tests, run with testthat::test_dir(\"tests/testthat\")",
      "```",
      "",
      "## Reproducibility",
      "",
      "Package versions, and the R version, are pinned in `renv.lock` by",
      "[`renv`](https://rstudio.github.io/renv/): already initialised - run",
      "`renv::restore()` after cloning, and `renv::snapshot()` after adding",
      "dependencies.",
      "",
      .r_version_pin_line(),
      "",
      "## PHI constraint",
      "",
      "Never commit, print, or transmit individual-level patient data. `data/raw/`",
      "and `data/processed/` are git-ignored. `data/processed/` is not automatically",
      "de-identified just because it has been processed - verify before treating it",
      "as safe. Suppress table cells with counts below the project's threshold before",
      "any output leaves the project."
    ),
    fs::path(dest, "README.md")
  )
}

#' @keywords internal
#' @noRd
.r_version_pin_line <- function() {
  v <- as.character(getRversion())
  if (nzchar(Sys.which("rig"))) {
    sprintf(
      "R version: `%s`, managed via [`rig`](https://github.com/r-lib/rig) (`rig add %s && rig default %s` to match).",
      v,
      v,
      v
    )
  } else {
    sprintf(
      "R version: `%s`. Match it with [`rig`](https://github.com/r-lib/rig) (`rig add %s`) or your R version manager of choice.",
      v,
      v
    )
  }
}

.write_analysis_gitignore <- function(dest) {
  writeLines(
    c(
      "# --- R ---",
      ".Rproj.user/",
      ".Rhistory",
      ".RData",
      ".Ruserdata",
      "*-Ex.R",
      "/*.tar.gz",
      "/*.Rcheck/",
      "",
      "# --- Quarto / RMarkdown ---",
      "/.quarto/",
      "*_cache/",
      "*_files/",
      "*.knit.md",
      "*.utf8.md",
      "",
      "# --- Python ---",
      "__pycache__/",
      "*.py[cod]",
      ".ipynb_checkpoints/",
      ".venv/",
      "venv/",
      "",
      "# --- renv (commit renv.lock + renv/activate.R + renv/settings.json only) ---",
      "renv/library/",
      "renv/local/",
      "renv/cellar/",
      "renv/staging/",
      "renv/python/",
      "",
      "# --- targets ---",
      "_targets/",
      "",
      "# --- scratch (throwaway working files) ---",
      "scratch/",
      "",
      "# --- OS ---",
      ".DS_Store",
      "Thumbs.db",
      "*.swp",
      "*~",
      "",
      "# --- Data: NEVER commit individual-level data (PHI) ---",
      "data/raw/*",
      "data/processed/*",
      "!data/raw/.gitkeep",
      "!data/processed/.gitkeep",
      "!data/raw/README.md",
      "!data/processed/README.md",
      "*.rds",
      "*.RData",
      "*.rda",
      "*.qs",
      "*.qs2",
      "*.parquet",
      "*.feather",
      "*.sas7bdat",
      "*.dta",
      "*.xpt",
      "# Keep publishable, paper-shaped metadata (codebooks, variable dictionaries)",
      "!data/metadata/*.csv",
      "!data/metadata/*.xlsx",
      "!data/metadata/*.yml",
      "",
      "# --- Output: keep generated artifacts out of git; keep dir markers ---",
      "output/**/*",
      "!output/**/",
      "!output/**/.gitkeep",
      "# but DO version rendered deliverables placed under docs/",
      "!docs/**/*.pdf",
      "!docs/**/*.html",
      "!docs/**/*.docx",
      "",
      "# --- Logs / temp ---",
      "*.log",
      "*.tmp",
      "Rplots.pdf",
      "",
      "# --- Secrets / environment ---",
      ".Renviron",
      ".env",
      "*.key",
      "*.token",
      "*.secret",
      "credentials.*",
      "",
      "# --- Claude Code local (personal) overrides ---",
      ".claude/settings.local.json",
      "",
      "# --- Always keep .gitkeep markers ---",
      "!.gitkeep"
    ),
    fs::path(dest, ".gitignore")
  )
}

.write_targets_stub <- function(dest) {
  writeLines(
    c(
      "# _targets.R - pipeline definition.",
      "# Run with: Rscript code/pipeline/run_pipeline_safe.R (the disclosure-safe",
      "# runner, dctools::run_targets_safe()), not targets::tar_make() directly.",
      "library(targets)",
      "tar_source(\"code/functions\")",
      "# Nothing is attached, so nothing masks: call every non-base function",
      "# as pkg::fn().",
      "tar_option_set(packages = character(), format = \"qs2\")",
      "",
      "list(",
      "  # tar_target(raw,   load_raw()),",
      "  # tar_target(clean, prepare(raw)),",
      "  # tar_target(fit,   analyze(clean))",
      ")"
    ),
    fs::path(dest, "_targets.R")
  )
}

# contracts/requirements.yml with the decision documents declared, and a
# placeholder at the declared SAP path when none exists, so the declaration
# never dangles. The placeholder has no content: the plan's structure is the
# project-setup skill's template, which replaces it (the marker comment says
# so). Its one open item blocks a release until the plan is written.
.write_requirements_stub <- function(dest) {
  fs::dir_create(fs::path(dest, "contracts"))
  fs::dir_create(fs::path(dest, "docs", "sap"))
  sap <- fs::path(dest, "docs", "sap", "sap.qmd")
  if (!fs::file_exists(sap)) {
    writeLines(.sap_placeholder, sap)
  }
  writeLines(
    c(
      "# Project requirements: frozen from the plan-v* tag. The release",
      "# requirements (release_approver, audit_plan, checks) are added when the",
      "# project is set up for release.",
      "requirements_schema_version: 1",
      "# The documents whose decision chunks the pipeline, the computation lock",
      "# and the release checklist read.",
      "decision_documents:",
      "  - docs/sap/sap.qmd"
    ),
    fs::path(dest, "contracts", "requirements.yml")
  )
}

.write_air_toml <- function(dest) {
  writeLines(
    c(
      "# Air formatter configuration (https://posit-dev.github.io/air/)",
      "[format]",
      "line-width = 80",
      "indent-width = 2"
    ),
    fs::path(dest, "air.toml")
  )
}

.write_claude_package <- function(dest) {
  cl <- fs::path(dest, ".claude")
  fs::dir_create(fs::path(cl, "hooks"))
  writeLines(
    c(
      "#!/usr/bin/env bash",
      "# Block direct pushes to main/master; encourage PR workflow.",
      "set -euo pipefail",
      "payload=\"$(cat)\"",
      "cmd=\"$(printf '%s' \"$payload\" | sed -n 's/.*\\\"command\\\"[[:space:]]*:[[:space:]]*\\\"\\(.*\\)\\\".*/\\1/p')\"",
      "case \"$cmd\" in",
      "  *\"git push\"*) printf '%s' \"$cmd\" | grep -qE '\\\\b(main|master)\\\\b' && { echo 'GUARD: push to main/master blocked; use a PR.' >&2; exit 2; } ;;",
      "esac",
      "exit 0"
    ),
    fs::path(cl, "hooks", "git-guard.sh")
  )
  fs::file_chmod(fs::path(cl, "hooks", "git-guard.sh"), "0755")
  writeLines(
    '{\n  "hooks": {\n    "PreToolUse": [\n      { "matcher": "Bash", "hooks": [ { "type": "command", "command": "bash .claude/hooks/git-guard.sh" } ] }\n    ]\n  }\n}',
    fs::path(cl, "settings.json")
  )
}

.ensure_gitignore_entry <- function(path, entry) {
  gi <- fs::path(path, ".gitignore")
  lines <- if (fs::file_exists(gi)) {
    readLines(gi, warn = FALSE)
  } else {
    character(0)
  }
  if (!any(grepl(entry, lines, fixed = TRUE))) {
    writeLines(c(lines, entry), gi)
  }
}

.git_init <- function(dest) {
  .try("git init", {
    gert::git_init(dest)
    gert::git_add(".", repo = dest)
    gert::git_commit("Initial project scaffold", repo = dest)
  })
}

.sap_placeholder <- c(
  "---",
  "title: \"Statistical analysis plan (placeholder)\"",
  "---",
  "",
  "<!-- dctools-sap-placeholder: written by dctools::create_project() so the",
  "     declared decision document exists. The project-setup skill replaces",
  "     this file with the SAP template. -->",
  "",
  "```{r}",
  "#| label: sap_not_written",
  "#| kind: open",
  "sap_not_written <- list(",
  "  question = \"Write the statistical analysis plan from the project-setup template\",",
  "  owner = \"statistician\",",
  "  disposition = \"unresolved\"",
  ")",
  "```"
)
