# A committed copy of the ledger fixture project with a runner shim that
# writes and audits a ledger. Under load_all, dctools has no RemoteSha, so C9
# fails and a clean run exits 3: that is the expected, correct outcome here.
make_ledger_runner_project <- function(dir_expr = NULL, env = parent.frame()) {
  proj <- copy_fixture(env = env)
  unlink(file.path(proj, c("_targets", "docs", "output")), recursive = TRUE)
  dir.create(file.path(proj, "code", "pipeline"), recursive = TRUE)
  writeLines(
    c(
      load_dctools_line,
      "quit(status = run_targets_safe(",
      "  commandArgs(trailingOnly = TRUE),",
      "  ledger = list(",
      if (!is.null(dir_expr)) paste0("    dir = ", dir_expr, ","),
      "    reportable = 'evidence',",
      "    links = data.frame(decision_id = 'D1', decision_status = 'decided',",
      "                       target = 'values', role = 'args'),",
      "    documents = 'decisions.yml',",
      "    records = 'output/record.html'",
      "  )",
      "), save = 'no')"
    ),
    file.path(proj, "code", "pipeline", "run_pipeline_safe.R")
  )
  system2("git", c("-C", proj, "add", "-A"), stdout = TRUE)
  system2("git", c("-C", proj, "commit", "-q", "-m", "runner"), stdout = TRUE)
  proj
}

test_that("a ledgered run prints the audit block and exits 3 when only C9 fails", {
  skip_ledger_fixture()
  proj <- make_ledger_runner_project()
  res <- run_rscript(proj, "code/pipeline/run_pipeline_safe.R")
  lines <- strsplit(res$stdout, "\n")[[1]]
  expect_identical(res$status, 3L, info = res$stdout)
  expect_identical(res$stderr, "")
  expect_true("== audit ==" %in% lines, info = res$stdout)
  for (check in c(
    "C1 Code: PASS",
    "C2 Ledger matches store: PASS",
    "C5 Inputs: PASS",
    "C7 Records: PASS",
    "C8 Provenance: PASS",
    "C9 Engine: FAIL",
    "C10 Input stability: PASS",
    "C11 Environment: PASS"
  )) {
    expect_true(check %in% lines, info = res$stdout)
  }
  expect_true("verdict: FAIL" %in% lines)
  expect_match(res$stdout, "ledger: output/runs/[0-9]{8}-[0-9]{6}\\.json")
  runs <- list.files(file.path(proj, "output", "runs"))
  expect_length(grep("\\.json$", runs), 1L)
  expect_length(grep("[0-9]\\.md$", runs), 1L)
  expect_length(grep("\\.provenance\\.md$", runs), 1L)
})

test_that("a dirty working tree is refused before the pipeline runs", {
  skip_ledger_fixture()
  proj <- make_ledger_runner_project()
  writeLines("scratch", file.path(proj, "R", "untracked.R"))
  res <- run_rscript(proj, "code/pipeline/run_pipeline_safe.R")
  expect_identical(res$status, 2L)
  expect_identical(
    res$stdout,
    "== dctools runner output schema 1 ==\nrunner failed: dctools_runner_dirty_tree_error\n== end of runner output ==\n"
  )
  expect_false(dir.exists(file.path(proj, "_targets")))
})

test_that(".check_ledger_config fills defaults and rejects unknown elements", {
  cfg <- .check_ledger_config(list(reportable = "x"))
  expect_identical(cfg$dir, "output/runs")
  expect_identical(cfg$reportable, "x")
  expect_error(
    .check_ledger_config(list(nope = 1)),
    class = "dctools_runner_usage_error"
  )
  expect_error(
    .check_ledger_config("docs"),
    class = "dctools_runner_usage_error"
  )
})

test_that("an absolute ledger dir does not make the next run refuse the previous ledger", {
  skip_ledger_fixture()
  proj <- make_ledger_runner_project("file.path(getwd(), 'docs/runs')")
  first <- run_rscript(proj, "code/pipeline/run_pipeline_safe.R")
  expect_identical(first$status, 3L, info = first$stdout)
  Sys.sleep(1.1)
  second <- run_rscript(proj, "code/pipeline/run_pipeline_safe.R")
  expect_identical(second$status, 3L, info = second$stdout)
  expect_length(
    grep("\\.json$", list.files(file.path(proj, "docs", "runs"))),
    2L
  )
})

test_that(".ledger_dir_in_repo gives the repo-relative dir for every spelling", {
  skip_ledger_fixture()
  proj <- copy_fixture()
  old <- setwd(proj)
  on.exit(setwd(old), add = TRUE)
  expect_identical(.ledger_dir_in_repo("docs/runs", "."), "docs/runs")
  expect_identical(.ledger_dir_in_repo("./docs/runs", "."), "docs/runs")
  expect_identical(.ledger_dir_in_repo("docs/runs/", "."), "docs/runs")
  expect_identical(
    .ledger_dir_in_repo(file.path(getwd(), "docs/runs"), "."),
    "docs/runs"
  )
  expect_identical(.ledger_dir_in_repo("new/deeper/dir", "."), "new/deeper/dir")
  dir.create("sub")
  setwd("sub")
  expect_identical(.ledger_dir_in_repo("../docs/runs", ".."), "docs/runs")
})

test_that("a ledgered run is a release candidate: its record says so, C7 passes, the run kind is restored", {
  skip_ledger_fixture()
  proj <- make_ledger_runner_project()
  withr::local_dir(proj)
  withr::local_envvar(DCTOOLS_RUN_KIND = "before")
  out <- utils::capture.output(
    status <- run_targets_safe(
      run_id = "20260301-000000",
      ledger = list(
        reportable = "evidence",
        links = data.frame(
          decision_id = "D1",
          decision_status = "decided",
          target = "values",
          role = "args"
        ),
        documents = "decisions.yml",
        records = "output/record.html"
      )
    )
  )
  info <- paste(out, collapse = "\n")
  # Under load_all dctools has no RemoteSha, so C9 fails and the run exits 3.
  expect_true(status %in% c(0L, 3L), info = info)
  expect_true("C7 Records: PASS" %in% out, info = info)
  record <- readLines("output/record.html")
  expect_identical(
    record[1],
    paste0(
      "**Release candidate.** A released result only if a results-v* ",
      "release lists run 20260301-000000."
    )
  )
  expect_identical(
    .parse_stamps("output/record.html")[[1]]$run_kind,
    "release_candidate"
  )
  expect_identical(Sys.getenv("DCTOOLS_RUN_KIND"), "before")
})
test_that("a ledgered run lists the decisions not yet decided, and does not fail on them", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  proj <- make_ledger_runner_project()
  dir.create(file.path(proj, "contracts"))
  dir.create(file.path(proj, "docs", "sap"), recursive = TRUE)
  writeLines(
    c("decision_documents:", "  - docs/sap/sap.qmd"),
    file.path(proj, "contracts", "requirements.yml")
  )
  writeLines(
    c(
      "```{r}",
      "#| label: trim_bounds",
      "#| status: proposed",
      "#| authority: PI",
      "trim_bounds_args <- list(lower = 0.01)",
      "```"
    ),
    file.path(proj, "docs", "sap", "sap.qmd")
  )
  system2("git", c("-C", proj, "add", "-A"), stdout = TRUE)
  system2("git", c("-C", proj, "commit", "-q", "-m", "sap"), stdout = TRUE)
  res <- run_rscript(proj, "code/pipeline/run_pipeline_safe.R")
  lines <- strsplit(res$stdout, "\n")[[1]]
  # Only C9 fails under load_all, as above: the proposed chunk does not.
  expect_identical(res$status, 3L, info = res$stdout)
  expect_true("C9 Engine: FAIL" %in% lines, info = res$stdout)
  expect_true(
    "1 decision not yet decided: trim_bounds" %in% lines,
    info = res$stdout
  )
  ledger <- jsonlite::read_json(
    list.files(file.path(proj, "output", "runs"), "\\.json$", full.names = TRUE)
  )
  expect_identical(ledger$undecided[[1]]$decision_id, "trim_bounds")
  expect_identical(ledger$undecided[[1]]$status, "proposed")
})
