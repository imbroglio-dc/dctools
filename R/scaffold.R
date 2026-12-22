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
    if (code) c("code/functions", "code/workbooks"),
    if (data) c("data/raw", "data/processed", "data/metadata"),
    if (output) {
      paste0(
        "output/",
        c("tables", "figures", "reports", "workbooks", "runs")
      )
    },
    if (docs) c("docs/references", "docs/reports"),
    if (tests) "tests/testthat/fixtures",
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
#'   stub, a `_quarto.yml` in `docs/reports/` and `code/workbooks/` that sends
#'   renders to `output/`, `contracts/requirements.yml` declaring
#'   `docs/sap/sap.qmd` as a decision document, the two data-zone notes
#'   (`data/raw/README.md`, `data/processed/README.md`), a `_dependencies.R`
#'   declaring testthat, dctools and (with `targets = TRUE`) targets so the
#'   lockfile records them, a first test (`tests/testthat/test-data-zones.R`),
#'   so the first commit passes the trust setup's tests check on its own,
#'   a content-free placeholder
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
#'   R-CMD-check + coverage + pkgdown GitHub Actions, NEWS, Air formatter
#'   config). Like `"analysis"`, it writes no `.claude/`.
#'
#' @param name Project name (also the new directory name).
#' @param path Parent directory in which to create the project (default ".").
#' @param type `"analysis"` or `"package"`.
#' @param targets Logical; for analysis projects, scaffold a `_targets.R` stub.
#' @param git Logical; initialise a fresh git repository with the scaffold as
#'   its first commit, on branch `main` (default `TRUE`).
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
  .write_zone_notes(dest)
  .write_rproj(dest, name)
  .write_analysis_readme(dest, name)
  .write_quarto_projects(dest)
  .write_requirements_stub(dest)
  if (isTRUE(targets)) {
    .write_targets_stub(dest)
  }
  .write_dependencies(dest, targets)
  .write_first_test(dest)
  # renv::init() snapshots only the packages it sees code use, so it runs
  # after every file that declares one. The first commit on main is what the
  # trust setup's tests check restores; a lockfile without these packages
  # fails that check before any project work can merge.
  .init_renv(dest)
  .write_rprofile(dest) # overwrites renv::init()'s own .Rprofile with our guarded line
  .warn_unlocked(dest, .declared_packages(targets))
  if (isTRUE(git)) .git_init(dest)
}

.declared_packages <- function(targets) {
  c("testthat", "dctools", if (isTRUE(targets)) "targets")
}

# testthat and dctools are never called from project code, so renv's implicit
# snapshot cannot see them; this file is how it does.
.write_dependencies <- function(dest, targets) {
  writeLines(
    c(
      "# Declares packages renv's implicit snapshot cannot see from the code alone.",
      "# Never sourced. testthat runs the suite in tests/testthat/; dctools runs the",
      "# pipeline and verifies releases.",
      paste0("library(", .declared_packages(targets), ")")
    ),
    fs::path(dest, "_dependencies.R")
  )
}

.write_zone_notes <- function(dest) {
  notes <- list(
    raw = c(
      "# data/raw/",
      "",
      "Untouched source extracts. Read-only; nothing here is committed except this note. Results meant",
      "for a paper go in `output/`; the guards check everything outside `data/raw/` and",
      "`data/processed/` as publishable."
    ),
    processed = c(
      "# data/processed/",
      "",
      "Processed data that is not publishable: cleaned extracts, analysis datasets, anything row-level.",
      "Nothing in this folder is committed except this note. Results meant for a paper go in `output/`;",
      "the guards check everything outside `data/raw/` and `data/processed/` as publishable."
    )
  )
  for (zone in names(notes)) {
    note <- fs::path(dest, "data", zone, "README.md")
    if (!fs::file_exists(note)) writeLines(notes[[zone]], note)
  }
}

# testthat aborts on a tests/testthat/ with no test files, so the project
# starts with one that guards what matters most from day one.
.write_first_test <- function(dest) {
  test <- fs::path(dest, "tests", "testthat", "test-data-zones.R")
  if (fs::file_exists(test)) {
    return(invisible(NULL))
  }
  writeLines(
    c(
      "# The data zones hold individual-level data; .gitignore is what keeps their",
      "# contents out of commits.",
      "ignored <- function(path) {",
      "  root <- testthat::test_path(\"..\", \"..\")",
      "  status <- system2(\"git\", c(\"-C\", root, \"check-ignore\", \"-q\", path))",
      "  identical(status, 0L)",
      "}",
      "",
      "test_that(\"files in the data zones are ignored\", {",
      "  expect_true(ignored(\"data/raw/extract.csv\"))",
      "  expect_true(ignored(\"data/processed/analysis.rds\"))",
      "})",
      "",
      "test_that(\"the zone notes stay committable\", {",
      "  expect_false(ignored(\"data/raw/README.md\"))",
      "  expect_false(ignored(\"data/processed/README.md\"))",
      "})"
    ),
    test
  )
}

.warn_unlocked <- function(dest, packages) {
  lockfile <- fs::path(dest, "renv.lock")
  if (!fs::file_exists(lockfile) || !requireNamespace("renv", quietly = TRUE)) {
    return(invisible(NULL))
  }
  locked <- names(renv::lockfile_read(lockfile)$Packages)
  missing <- setdiff(packages, locked)
  if (length(missing) > 0L) {
    cli::cli_alert_warning(paste0(
      "{.file renv.lock} lacks {.pkg {missing}}, so the trust setup's tests ",
      "check will fail. Install {cli::qty(missing)}{?it/them} into the project ",
      "(dctools: {.code renv::install(\"imbroglio-dc/dctools\")}), then run ",
      "{.code renv::snapshot()}."
    ))
  }
  invisible(missing)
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
  if (isTRUE(git)) .git_init(dest)
}

.try <- function(label, expr) {
  tryCatch(force(expr), error = function(e) {
    cli::cli_alert_warning("Skipped {label}: {conditionMessage(e)}")
  })
}

# Each folder of Quarto documents is a small project whose renders go to the
# git-ignored output/. tarchetypes::tar_quarto() finds a project's output
# folder; for a single document it only looks beside the source.
.write_quarto_projects <- function(dest) {
  folders <- c("docs/reports" = "reports", "code/workbooks" = "workbooks")
  for (folder in names(folders)) {
    writeLines(
      c(
        "project:",
        paste0("  output-dir: ../../output/", folders[[folder]]),
        "format:",
        "  html:",
        "    embed-resources: true"
      ),
      fs::path(dest, folder, "_quarto.yml")
    )
  }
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
      "_targets.R        the pipeline, from data pull to report",
      "code/             works on the data",
      "  functions/      all R code the pipeline runs (no library() calls)",
      "  workbooks/      decision workbooks, one per dataset: how it is cleaned and why",
      "  pipeline/       the script that runs the pipeline",
      "  contracts/      the script that writes the computation lock",
      "data/",
      "  raw/            untouched extracts and restricted documents (git-ignored - PHI)",
      "  processed/      derived datasets, and patient-level examples in <dataset>/review/",
      "                  (git-ignored); processed does NOT mean de-identified",
      "  metadata/       publishable codebooks, code lists and notes about one dataset",
      "docs/             explains the analysis, computes nothing",
      "  sap/            the statistical analysis plan",
      "  references/     protocol, meeting notes and other project-wide documents",
      "  reports/        report, manuscript and slide sources",
      "output/           everything generated (git-ignored): tables, figures, rendered",
      "                  reports and workbooks, run records",
      "evidence/         frozen copies of released results (committed)",
      "contracts/        release requirements and the computation lock",
      "tests/testthat/   tests, with synthetic data in fixtures/; run them with",
      "                  testthat::test_dir(\"tests/testthat\")",
      "scratch/          throwaway work (git-ignored)",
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
      ".quarto/",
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
    # libgit2 names the first branch from init.defaultBranch, else "master";
    # the trust rulesets and every guard expect "main".
    branch <- gert::git_branch(repo = dest)
    if (!identical(branch, "main")) {
      gert::git_branch_move(branch, "main", repo = dest)
    }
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
