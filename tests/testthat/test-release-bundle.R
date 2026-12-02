release_requirements <- function(...) {
  checks <- list(
    contract_checked = "required",
    execution_recorded = "required",
    extraction_rechecked = "optional",
    reproduced = "optional",
    disclosure_approved = "required",
    known_answer_checked = "required",
    diagnostics_checked = "not_applicable"
  )
  overrides <- list(...)
  checks[names(overrides)] <- overrides
  list(
    requirements_schema_version = 1L,
    release_approver = "owner-login",
    release_scope = "Synthetic counts",
    audit_plan = "none",
    audit_rationale = "Synthetic fixture.",
    checks = Filter(Negate(is.null), checks),
    not_applicable_reasons = list(diagnostics_checked = "No model is fitted."),
    known_answer_tests = list("tests/known"),
    deliverables = list("output/record.html"),
    decision_documents = list("docs/sap/sap.qmd")
  )
}

# An open item, written as a kind: open chunk labelled `id` (its item id is
# the label).
release_item <- function(id, disposition = "unresolved") {
  c(
    "```{r}",
    paste0("#| label: ", id),
    "#| kind: open",
    sprintf(
      "%s <- list(question = 'Item %s', owner = 'owner-login', disposition = '%s')",
      id,
      id,
      disposition
    ),
    "```",
    ""
  )
}

write_sap <- function(proj, chunks = list()) {
  dir.create(
    file.path(proj, "docs", "sap"),
    recursive = TRUE,
    showWarnings = FALSE
  )
  writeLines(
    c("# Plan (synthetic)", "", unlist(chunks)),
    file.path(proj, "docs", "sap", "sap.qmd")
  )
}

commit_all <- function(proj, message) {
  system2(
    "git",
    c("-C", proj, "add", "-A", "--", "contracts", "docs", "tests", "R"),
    stdout = TRUE,
    stderr = TRUE
  )
  system2(
    "git",
    c("-C", proj, "commit", "-q", "-m", shQuote(message)),
    stdout = TRUE,
    stderr = TRUE
  )
}

# Commits the release inputs as A and reruns the pipeline from A, as a
# release candidate run would (the engine is mocked by the caller).
# `before_plan(proj)` edits the inputs before they are committed; with
# `plan = TRUE` they are tagged plan-v1, and `after_plan(proj)` then edits
# them before A is committed.
release_fixture <- function(
  requirements = release_requirements(),
  items = list(),
  known_test = "expect_true(TRUE)",
  lock = TRUE,
  plan = TRUE,
  before_plan = NULL,
  after_plan = NULL,
  env = parent.frame()
) {
  proj <- copy_fixture(env = env)
  dir.create(file.path(proj, "contracts"))
  dir.create(file.path(proj, "tests", "known"), recursive = TRUE)
  yaml::write_yaml(
    requirements,
    file.path(proj, "contracts", "requirements.yml")
  )
  write_sap(proj, items)
  writeLines(
    sprintf("test_that('known answer', { %s })", known_test),
    file.path(proj, "tests", "known", "test-known.R")
  )
  if (!is.null(before_plan)) {
    before_plan(proj)
  }
  if (lock) {
    write_computation_lock(fixture_links(), script = "_targets.R", repo = proj)
  }
  commit_all(proj, "release-inputs")
  if (plan) {
    system2(
      "git",
      c("-C", proj, "tag", "plan-v1"),
      stdout = TRUE,
      stderr = TRUE
    )
  }
  if (!is.null(after_plan)) {
    after_plan(proj)
    if (lock) {
      write_computation_lock(
        fixture_links(),
        script = "_targets.R",
        repo = proj
      )
    }
    commit_all(proj, "after the plan")
  }
  # The release candidate run, from A with a fresh store (architecture 10.1):
  # every target is rebuilt, the record's stamp names A, and the ledger is
  # written afresh.
  unlink(file.path(proj, "_targets"), recursive = TRUE)
  unlink(file.path(proj, "output", "record.html"))
  before <- withr::with_dir(
    proj,
    .inputs_before(
      "_targets.R",
      documents = "decisions.yml",
      input_dirs = "data/raw"
    )
  )
  res <- run_rscript(
    proj,
    "run.R",
    env = c(DCTOOLS_RUN_ID = fixture_run_id, FIXTURE_FAIL = "0")
  )
  if (res$status != 0L) {
    stop("release fixture run failed: ", res$stderr)
  }
  withr::with_dir(
    proj,
    write_run_ledger(
      path = "docs/runs",
      run_id = fixture_run_id,
      reportable = "evidence",
      links = fixture_links(),
      documents = "decisions.yml",
      records = "output/record.html",
      store = "_targets",
      script = "_targets.R",
      exit_code = 0L,
      inputs_before = before,
      input_dirs = "data/raw",
      env_packages = "jsonlite"
    )
  )
  # A file that is not a run record; the bundle copies a deliverable and does
  # not inspect it.
  writeLines(
    "<html><head><title>Counts</title></head><body><h1>Counts</h1></body></html>",
    file.path(proj, "output", "flow.html")
  )
  proj
}

build_copy <- function(proj, release_id = "rel-20261105-abcdef", lock = TRUE) {
  build_release_bundle(
    release_id,
    fixture_ledger_path(proj),
    lock = if (lock) list(links = fixture_links()) else NULL,
    store = "_targets",
    script = "_targets.R",
    repo = proj
  )
}

bundle_json <- function(proj, file, release_id = "rel-20261105-abcdef") {
  jsonlite::read_json(
    file.path(proj, "evidence", "releases", release_id, file),
    simplifyVector = FALSE
  )
}

blocker_ids <- function(proj) {
  vapply(bundle_json(proj, "checklist.json")$blockers, `[[`, "", "id")
}

test_that("release IDs are opaque and well formed", {
  ids <- replicate(20, allocate_release_id(as.Date("2026-11-05")))
  expect_true(all(grepl(.release_id_pattern, ids)))
  expect_true(all(startsWith(ids, "rel-20261105-")))
  expect_gt(length(unique(ids)), 1L)
})

test_that("a clean candidate gives passing receipts, no blockers and a manifest written last", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture()
  out <- build_copy(proj)
  dir <- file.path(proj, out$dir)
  receipts <- bundle_json(proj, "receipts.json")$receipts
  outcomes <- stats::setNames(
    vapply(receipts, `[[`, "", "outcome"),
    vapply(receipts, `[[`, "", "check")
  )
  expect_identical(
    outcomes[c(
      "contract_checked",
      "execution_recorded",
      "known_answer_checked",
      "reproduced",
      "disclosure_approved"
    )],
    c(
      contract_checked = "pass",
      execution_recorded = "pass",
      known_answer_checked = "pass",
      reproduced = "not_run",
      disclosure_approved = "not_run"
    )
  )
  expect_false("render_checked" %in% names(outcomes))
  expect_identical(blocker_ids(proj), character(0))
  expect_identical(out$n_blockers, 0L)
  diag <- Filter(function(r) r$check == "diagnostics_checked", receipts)[[1]]
  expect_identical(
    diag[c("outcome", "reason")],
    list(outcome = "not_run", reason = "not applicable: No model is fitted.")
  )

  manifest <- bundle_json(proj, "manifest.json")
  files <- sort(
    list.files(dir, recursive = TRUE, all.files = TRUE),
    method = "radix"
  )
  expect_identical(
    vapply(manifest$artifacts, `[[`, "", "path"),
    setdiff(files, "manifest.json")
  )
  for (a in manifest$artifacts) {
    expect_identical(
      a$sha256,
      digest::digest(file = file.path(dir, a$path), algo = "sha256"),
      info = a$path
    )
  }
  expect_true("deliverables/output/record.html" %in% files)
  expect_false(any(startsWith(files, "render/")))
  expect_true(all(
    c(
      "run/ledger.json",
      "run/audit.md",
      "receipts.json",
      "checklist.md",
      ".gitattributes"
    ) %in%
      files
  ))
  # The digest is of the blob git committed at A (on Windows the working-tree
  # copy may have CRLF line endings).
  blob <- tempfile()
  system2(
    "git",
    c(
      "-C",
      shQuote(proj),
      "cat-file",
      "blob",
      "HEAD:contracts/requirements.yml"
    ),
    stdout = blob
  )
  expect_identical(
    manifest$requirements_sha256,
    digest::digest(file = blob, algo = "sha256")
  )
  expect_identical(manifest$manifest_schema_version, 2L)
  expect_identical(manifest$documents[[1]]$path, "docs/sap/sap.qmd")
  expect_null(manifest$unresolved_sha256)
  checklist <- bundle_json(proj, "checklist.json")
  expect_identical(checklist$checklist_schema_version, 2L)
  expect_identical(checklist$information$plan_tag, "plan-v1")
  expect_length(checklist$changes_since_plan$files, 0L)
  expect_identical(
    manifest$analysis_commit,
    system2("git", c("-C", proj, "rev-parse", "HEAD"), stdout = TRUE)
  )
  expect_identical(
    out$manifest_sha256,
    digest::digest(file = file.path(dir, "manifest.json"), algo = "sha256")
  )
  manifest_text <- paste(
    readLines(file.path(dir, "manifest.json")),
    collapse = "\n"
  )
  expect_false(grepl("manifest.json|approval|tag", manifest_text))
  expect_true(any(grepl(
    "proposes no acceptances",
    readLines(file.path(dir, "checklist.md"))
  )))

  expect_error(build_copy(proj), class = "dctools_release_exists_error")
})

test_that("a required check that did not pass and each item not resolved are waivable blockers", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture(
    items = list(
      release_item("lab_unit_field"),
      release_item(
        "data_agreement_amendment",
        disposition = "accepted_limitation"
      ),
      release_item("keep_transfers", disposition = "resolved")
    ),
    known_test = "expect_equal(1 + 1, 3)"
  )
  build_copy(proj)
  blockers <- bundle_json(proj, "checklist.json")$blockers
  ids <- vapply(blockers, `[[`, "", "id")
  expect_setequal(
    ids,
    c(
      "check:known_answer_checked",
      "item:lab_unit_field",
      "item:data_agreement_amendment"
    )
  )
  expect_false(any(vapply(blockers, `[[`, logical(1), "nonwaivable")))
  reasons <- stats::setNames(vapply(blockers, `[[`, "", "reason"), ids)
  expect_identical(reasons[["item:lab_unit_field"]], "unresolved")
  # An accepted limitation still blocks: only an accept: entry clears it.
  expect_identical(
    reasons[["item:data_agreement_amendment"]],
    "accepted_limitation: cleared only by an accept: entry in the release approval"
  )
  items <- bundle_json(proj, "checklist.json")$unresolved_items
  expect_identical(
    vapply(items, `[[`, "", "id"),
    c("lab_unit_field", "data_agreement_amendment", "keep_transfers")
  )
  expect_null(items[[1]]$relevant_to_release)
})

test_that("the checklist blocks on every item that is not resolved", {
  item <- function(id, disposition, source = "open") {
    list(
      id = id,
      title = id,
      owner = "PI",
      disposition = disposition,
      source = source,
      location = "docs/sap/sap.qmd:1"
    )
  }
  checklist <- .release_checklist(
    receipts = list(),
    requirements = list(data = list(), problems = character(0)),
    unresolved = list(
      items = list(
        item("open_question", "unresolved"),
        item("known_limitation", "accepted_limitation"),
        item("settled_question", "resolved"),
        item("primary_estimand", "unresolved", source = "decision")
      ),
      documents = "docs/sap/sap.qmd",
      problems = character(0)
    ),
    audit = data.frame(check = character(0), status = character(0)),
    deliverables_missing = character(0),
    repo = withr::local_tempdir(),
    plan_tag = "plan-v1"
  )
  expect_identical(
    vapply(checklist$blockers, `[[`, "", "id"),
    c("item:open_question", "item:known_limitation", "item:primary_estimand")
  )
  expect_false(any(vapply(checklist$blockers, `[[`, logical(1), "nonwaivable")))
})

test_that("a missing lock is a blocker only when the contract check is required", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture(lock = FALSE)
  build_copy(proj, lock = FALSE)
  expect_identical(blocker_ids(proj), "check:contract_checked")
  proj2 <- release_fixture(
    requirements = release_requirements(contract_checked = "optional"),
    lock = FALSE
  )
  build_copy(proj2, lock = FALSE)
  expect_identical(blocker_ids(proj2), character(0))
})

test_that("missing requirements, a missing deliverable and failed input checks are nonwaivable", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  reqs <- release_requirements(reproduced = NULL)
  reqs$deliverables <- list("output/flow.html", "output/missing.html")
  reqs$checks$diagnostics_checked <- "not_applicable"
  reqs$not_applicable_reasons <- list()
  proj <- release_fixture(requirements = reqs)
  edit_ledger(fixture_ledger_path(proj), function(l) {
    l$input_stability[[1]]$sha256_before <- strrep("0", 64)
    l
  })
  build_copy(proj)
  blockers <- bundle_json(proj, "checklist.json")$blockers
  nonwaivable <- vapply(
    Filter(function(b) isTRUE(b$nonwaivable), blockers),
    `[[`,
    "",
    "id"
  )
  expect_true(all(
    c("requirements:missing", "deliverable:missing", "inputs:unidentified") %in%
      nonwaivable
  ))
  reasons <- vapply(blockers, `[[`, "", "reason")
  expect_true(any(grepl("check reproduced is not declared", reasons)))
  expect_true(any(grepl(
    "diagnostics_checked is not_applicable without a reason",
    reasons
  )))
  expect_true(any(grepl("output/missing.html does not exist", reasons)))
})

test_that("a release is built only from a clean tree at the ledgered commit", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture()
  writeLines("x", file.path(proj, "R", "scratch.R"))
  expect_error(build_copy(proj), class = "dctools_release_dirty_error")
  unlink(file.path(proj, "R", "scratch.R"))
  edit_ledger(fixture_ledger_path(proj), function(l) {
    l$code$sha <- strrep("a", 40)
    l
  })
  expect_error(build_copy(proj), class = "dctools_release_origin_error")
  expect_false(dir.exists(file.path(proj, "evidence")))
  expect_error(
    build_copy(proj, release_id = "abc123"),
    class = "dctools_release_id_error"
  )
})

# AUD-004: a known-answer directory where a test skipped, or made no
# expectation, has not established its answer; it is never `pass`.
known_answer_dir <- function(lines, env = parent.frame()) {
  repo <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(repo, "tests", "approved"), recursive = TRUE)
  writeLines(lines, file.path(repo, "tests", "approved", "test-known.R"))
  repo
}

test_that("a known-answer directory whose tests all skip is not established, with its counts", {
  skip_if_not_installed("callr")
  repo <- known_answer_dir(c(
    'test_that("conversion", { skip("written later") })',
    'test_that("join", { testthat::skip_if(TRUE, "fixture missing") })'
  ))
  r <- .known_answer_receipt("tests/approved", repo)
  expect_identical(r$outcome, "not_established")
  expect_match(r$reason, "tests/approved: 2 of 2 tests skipped", fixed = TRUE)
  expect_match(r$reason, "2 tests, 0 expectations, 2 skipped", fixed = TRUE)
})

test_that("a known-answer test with no expectation, or a skip after one, is not established", {
  skip_if_not_installed("callr")
  empty <- .known_answer_receipt(
    "tests/approved",
    known_answer_dir('test_that("estimate", { x <- 0.25 })')
  )
  expect_identical(empty$outcome, "not_established")
  expect_match(
    empty$reason,
    "1 of 1 tests without an expectation",
    fixed = TRUE
  )
  partial <- .known_answer_receipt(
    "tests/approved",
    known_answer_dir(c(
      'test_that("a", { expect_equal(1 + 1, 2) })',
      'test_that("b", { expect_true(TRUE); skip("rest later") })'
    ))
  )
  expect_identical(partial$outcome, "not_established")
  expect_match(partial$reason, "1 of 2 tests skipped", fixed = TRUE)
})

test_that("known-answer controls: expectations that hold pass with counts, a failure or error fails", {
  skip_if_not_installed("callr")
  ok <- .known_answer_receipt(
    "tests/approved",
    known_answer_dir(
      'test_that("conversion", { expect_equal(300 / 88.4, 3.393665, tolerance = 1e-6) })'
    )
  )
  expect_identical(ok$outcome, "pass")
  expect_identical(
    ok$reason,
    "tests/approved: 1 tests, 1 expectations, 0 skipped, 0 without an expectation"
  )
  bad <- known_answer_dir(c(
    'test_that("conversion", { expect_equal(300 / 1, 300 / 88.4, tolerance = 1e-6) })',
    'test_that("later", { skip("written later") })'
  ))
  failed <- .known_answer_receipt("tests/approved", bad)
  expect_identical(failed$outcome, "fail")
  expect_match(failed$reason, "fail, 1 failed and 0 errored", fixed = TRUE)
  errored <- .known_answer_receipt(
    "tests/approved",
    known_answer_dir('test_that("x", { stop("boom") })')
  )
  expect_identical(errored$outcome, "fail")
  expect_match(errored$reason, "0 failed and 1 errored", fixed = TRUE)
})

test_that("a skipped known-answer test in a candidate is a not-established receipt and a blocker", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture(known_test = "skip('fixture missing')")
  build_copy(proj)
  receipts <- bundle_json(proj, "receipts.json")$receipts
  known <- Filter(function(r) r$check == "known_answer_checked", receipts)[[1]]
  expect_identical(known$outcome, "not_established")
  expect_match(known$reason, "tests/known: 1 of 1 tests skipped", fixed = TRUE)
  expect_identical(blocker_ids(proj), "check:known_answer_checked")
})

test_that("render_checked is retired: requirements that declare it are invalid", {
  skip_if_not_installed("yaml")
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "contracts"))
  reqs <- release_requirements(render_checked = "optional")
  yaml::write_yaml(reqs, file.path(repo, "contracts", "requirements.yml"))
  res <- .read_requirements("contracts/requirements.yml", repo)
  expect_identical(res$problems, "unknown checks: render_checked")
  yaml::write_yaml(
    release_requirements(),
    file.path(repo, "contracts", "requirements.yml")
  )
  expect_identical(
    .read_requirements("contracts/requirements.yml", repo)$problems,
    character(0)
  )
})
# Decided settings, release side (design 3.7, 3.8, 4.1) ------------------------------

proposed_chunk <- c(
  "```{r}",
  "#| label: primary_estimand",
  "#| status: proposed",
  "#| authority: PI",
  "#| rule: fit_primary",
  "primary_estimand_args <- list(trim = 0.01)",
  "```",
  ""
)

decided_unwired_chunk <- c(
  "```{r}",
  "#| label: ps_trim_bounds",
  "#| status: decided",
  "#| decided-by: B. Owner",
  "#| decided-on: 2026-11-20",
  "#| authority: PI",
  "#| rule: fit_secondary",
  "ps_trim_bounds_args <- list(alpha = 0.05)",
  "```",
  ""
)

test_that("a proposed chunk and an open chunk at release are unresolved items", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture(
    items = list(proposed_chunk, release_item("pi_question"))
  )
  build_copy(proj)
  checklist <- bundle_json(proj, "checklist.json")
  items <- checklist$unresolved_items
  expect_identical(
    vapply(items, `[[`, "", "id"),
    c("primary_estimand", "pi_question")
  )
  expect_identical(
    items[[1]][c("source", "owner", "disposition", "location")],
    list(
      source = "decision",
      owner = "PI",
      disposition = "unresolved",
      location = "docs/sap/sap.qmd:3"
    )
  )
  expect_setequal(
    blocker_ids(proj),
    c("item:primary_estimand", "item:pi_question")
  )
  md <- readLines(file.path(
    proj,
    "evidence",
    "releases",
    "rel-20261105-abcdef",
    "checklist.md"
  ))
  expect_true(
    "| primary_estimand | docs/sap/sap.qmd:3 | decision primary_estimand is proposed | PI | unresolved |" %in%
      md
  )
})

test_that("no plan-v* tag is a waivable blocker", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture(plan = FALSE)
  build_copy(proj)
  checklist <- bundle_json(proj, "checklist.json")
  plan <- Filter(
    function(b) identical(b$id, "plan:missing"),
    checklist$blockers
  )
  expect_length(plan, 1L)
  expect_false(plan[[1]]$nonwaivable)
  expect_null(checklist$changes_since_plan)
  md <- readLines(file.path(
    proj,
    "evidence",
    "releases",
    "rel-20261105-abcdef",
    "checklist.md"
  ))
  expect_true(
    "No plan-v* baseline: no plan-v* tag is an ancestor of A, so there is nothing to compare." %in%
      md
  )
})

test_that("the lock's coverage items are waivable blockers", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  proj <- release_fixture(items = list(decided_unwired_chunk))
  build_copy(proj)
  blockers <- bundle_json(proj, "checklist.json")$blockers
  coverage <- Filter(function(b) startsWith(b$id, "lock:"), blockers)
  expect_identical(
    vapply(coverage, `[[`, "", "id"),
    c(
      "lock:no_target:ps_trim_bounds:no-args-target",
      "lock:no_target:ps_trim_bounds:rule-fit-secondary-is-not-a-project-function"
    )
  )
  expect_identical(
    vapply(coverage, `[[`, "", "reason"),
    c(
      "lock coverage: no args target",
      "lock coverage: rule fit_secondary is not a project function"
    )
  )
  expect_false(any(vapply(coverage, `[[`, logical(1), "nonwaivable")))
})

test_that("config values and citations to nothing in the lock are waivable blockers", {
  lock <- list(
    entries = list(
      list(
        decision_id = "cohort_inclusion",
        target = "cohort",
        role = "args",
        call_status = "supported",
        arguments = list(
          list(
            name = "min_age",
            expression = "18",
            status = "literal",
            value = 18
          ),
          list(
            name = "window_days",
            expression = "config$window$days",
            status = "unresolved",
            reason = "config",
            config_key = "window.days",
            value = 28L
          ),
          list(
            name = "cut",
            expression = "egfr_cutoff",
            status = "unresolved",
            reason = "global"
          )
        )
      ),
      list(
        decision_id = "no_such_label",
        target = "ckd",
        role = "description",
        call_status = "unlinked",
        reason = "the target's description cites it; the label matches no decision chunk",
        arguments = list()
      )
    )
  )
  blockers <- .lock_coverage_blockers(lock)
  expect_identical(
    vapply(blockers, `[[`, "", "id"),
    c(
      "lock:config:cohort_inclusion/cohort/window.days",
      "lock:unlinked:no_such_label/ckd:the-target-s-description-cites-it-the-label-matches-no-decision-chunk"
    )
  )
  expect_identical(
    vapply(blockers, `[[`, "", "reason"),
    c(
      "lock: config$window$days reads the config, which is not a settings channel",
      "lock coverage: the target's description cites it; the label matches no decision chunk"
    )
  )
  expect_false(any(vapply(blockers, `[[`, logical(1), "nonwaivable")))
})

test_that("an unreadable inventory is nonwaivable", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  reqs <- release_requirements()
  reqs$decision_documents <- NULL
  proj <- release_fixture(requirements = reqs, lock = FALSE)
  build_copy(proj, lock = FALSE)
  blockers <- bundle_json(proj, "checklist.json")$blockers
  invalid <- Filter(function(b) identical(b$id, "inventory:invalid"), blockers)
  expect_length(invalid, 1L)
  expect_true(invalid[[1]]$nonwaivable)
  expect_match(
    invalid[[1]]$reason,
    "declares no decision_documents",
    fixed = TRUE
  )
})

builder_tests_at_plan <- c(
  "test_that('conversion', { expect_equal(1, 1); expect_equal(2, 2) })",
  "test_that('join', { expect_true(TRUE) })",
  "test_that('counts', { expect_equal(3, 3) })",
  "test_that('kept', { expect_true(TRUE) })"
)

test_that("changes since plan-v*: files by area, and weakened builder tests as blockers (AUD-010)", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  # Builder tests committed and tagged with the plan, then weakened.
  proj <- release_fixture(
    after_plan = function(proj) {
      writeLines(
        c(
          "test_that('conversion', { expect_equal(1, 1) })",
          "test_that('counts', { skip('later'); expect_equal(3, 3) })",
          "test_that('kept', { expect_true(TRUE) })",
          "test_that('new', { expect_true(TRUE) })"
        ),
        file.path(proj, "tests", "testthat", "test-rules.R")
      )
      writeLines(
        c("skip_on_ci()", "test_that('other', { expect_true(TRUE) })"),
        file.path(proj, "tests", "testthat", "test-other.R")
      )
      writeLines("g <- function() 2", file.path(proj, "R", "extra.R"))
    },
    before_plan = function(proj) {
      dir.create(
        file.path(proj, "tests", "testthat"),
        recursive = TRUE,
        showWarnings = FALSE
      )
      writeLines(
        builder_tests_at_plan,
        file.path(proj, "tests", "testthat", "test-rules.R")
      )
      writeLines(
        "test_that('other', { expect_true(TRUE) })",
        file.path(proj, "tests", "testthat", "test-other.R")
      )
    }
  )
  build_copy(proj)
  checklist <- bundle_json(proj, "checklist.json")
  changes <- checklist$changes_since_plan
  expect_identical(changes$tag, "plan-v1")
  paths <- vapply(changes$files, `[[`, "", "path")
  expect_setequal(
    paths,
    c("R/extra.R", "tests/testthat/test-other.R", "tests/testthat/test-rules.R")
  )
  expect_identical(
    unique(vapply(changes$files, `[[`, "", "area")),
    c("R", "tests")
  )
  tests <- stats::setNames(
    vapply(changes$test_changes, `[[`, "", "change"),
    vapply(changes$test_changes, `[[`, "", "id")
  )
  expect_identical(
    tests[["test:tests/testthat/test-rules.R:conversion"]],
    "modified; fewer expectations (2 -> 1)"
  )
  expect_identical(tests[["test:tests/testthat/test-rules.R:join"]], "removed")
  expect_identical(
    tests[["test:tests/testthat/test-rules.R:counts"]],
    "modified; skip added (0 -> 1)"
  )
  expect_identical(
    tests[["test:tests/testthat/test-other.R"]],
    "file-level skip added (0 -> 1)"
  )
  expect_false(any(grepl(":kept$|:new$", names(tests))))
  ids <- vapply(checklist$blockers, `[[`, "", "id")
  expect_true(all(names(tests) %in% ids))
  test_blockers <- Filter(
    function(b) startsWith(b$id, "test:"),
    checklist$blockers
  )
  expect_false(any(vapply(test_blockers, `[[`, logical(1), "nonwaivable")))
  expect_identical(changes$lock_changes, list())
  md <- readLines(file.path(
    proj,
    "evidence",
    "releases",
    "rel-20261105-abcdef",
    "checklist.md"
  ))
  expect_true("Compared with `plan-v1`." %in% md)
  expect_true("| R/extra.R | 1 | 0 |" %in% md)
  expect_true("| test:tests/testthat/test-rules.R:join | removed |" %in% md)
})

test_that("test blocks are compared by parse, with expectations and skips counted", {
  old <- .test_blocks(
    "test_that('a', {\n  x <- d[, 1]\n  expect_equal(x, 1) # note\n  testthat::expect_true(TRUE)\n})"
  )
  expect_identical(
    old$blocks$a[c("expectations", "skips")],
    list(expectations = 2L, skips = 0L)
  )
  same <- .test_blocks(
    "test_that('a', { x <- d[, 1]; expect_equal(x, 1); testthat::expect_true(TRUE) })"
  )
  expect_identical(same$blocks$a$code, old$blocks$a$code)
  expect_null(.test_blocks("test_that('a', {"))
  expect_identical(
    .test_id("tests/testthat/test-x.R", "Handles NA: well!"),
    "test:tests/testthat/test-x.R:handles-na-well"
  )
})

# AUD-028, AUD-029: nothing checks a deliverable's numbers, and a deliverable
# that is not a run record has no tie to the run.
test_that("each deliverable gets a read-it line, and one that is not a run record is a waivable blocker", {
  skip_ledger_fixture()
  skip_if_not_installed("yaml")
  local_engine()
  reqs <- release_requirements()
  reqs$deliverables <- list("./output/record.html", "output/flow.html")
  proj <- release_fixture(requirements = reqs)
  out <- build_copy(proj)
  blockers <- bundle_json(proj, "checklist.json")$blockers
  expect_identical(
    vapply(blockers, `[[`, "", "id"),
    "deliverable:unrecorded:output/flow.html"
  )
  expect_false(blockers[[1]]$nonwaivable)
  expect_match(
    blockers[[1]]$reason,
    "not among the run ledger's records",
    fixed = TRUE
  )
  md <- readLines(file.path(proj, out$dir, "checklist.md"))
  info <- md[seq(which(md == "## Information (not a gate)"), length(md))]
  expect_true(
    "- ./output/record.html: numbers not checked by tooling; read it." %in% info
  )
  expect_true(
    "- output/flow.html: numbers not checked by tooling; read it." %in% info
  )
  expect_identical(
    unlist(bundle_json(proj, "checklist.json")$information$deliverables),
    c("./output/record.html", "output/flow.html")
  )
  receipts <- bundle_json(proj, "receipts.json")$receipts
  linked <- Filter(function(r) r$check == "document_linked", receipts)[[1]]
  expect_identical(
    linked[c("outcome", "reason")],
    list(
      outcome = "not_established",
      reason = "no report target check in this dctools version: read each deliverable"
    )
  )
  checks <- bundle_json(proj, "checklist.json")$checks
  expect_identical(
    Filter(function(c) c$check == "document_linked", checks)[[1]]$requirement,
    "optional"
  )
})

test_that("an undeclared document_linked check is optional; a required one that is not established blocks", {
  skip_if_not_installed("yaml")
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "contracts"))
  write_reqs <- function(r) {
    yaml::write_yaml(r, file.path(repo, "contracts", "requirements.yml"))
  }
  write_reqs(release_requirements())
  r <- .read_requirements("contracts/requirements.yml", repo)
  expect_identical(r$problems, character(0))
  expect_identical(r$data$checks$document_linked, "optional")
  write_reqs(release_requirements(
    document_linked = "required",
    render_checked = "optional"
  ))
  r <- .read_requirements("contracts/requirements.yml", repo)
  expect_identical(r$problems, "unknown checks: render_checked")
  expect_identical(r$data$checks$document_linked, "required")
  checklist <- .release_checklist(
    receipts = list(.receipt(
      "document_linked",
      "not_established",
      "read each deliverable"
    )),
    requirements = list(
      data = list(checks = list(document_linked = "required")),
      problems = character(0)
    ),
    unresolved = list(
      items = list(),
      documents = character(0),
      problems = character(0)
    ),
    audit = data.frame(check = character(0), status = character(0)),
    deliverables_missing = character(0),
    repo = repo,
    plan_tag = "plan-v1"
  )
  expect_identical(
    vapply(checklist$blockers, `[[`, "", "id"),
    "check:document_linked"
  )
})

# AUD-032: test_dir() does not recurse, so a test file in a subdirectory of a
# known-answer directory never runs; that is a failure, not a pass.
test_that("a known-answer test file in a subdirectory fails the receipt", {
  skip_if_not_installed("callr")
  repo <- known_answer_dir('test_that("adds", expect_equal(1 + 1, 2))')
  dir.create(file.path(repo, "tests", "approved", "survival"))
  writeLines(
    'test_that("survival known answer", expect_equal(1 + 1, 3))',
    file.path(repo, "tests", "approved", "survival", "test-km.R")
  )
  r <- .known_answer_receipt("tests/approved", repo)
  expect_identical(r$outcome, "fail")
  expect_identical(
    r$reason,
    "test files in subdirectories of tests/approved are not run by test_dir(); move them to the top level"
  )
  # A subdirectory holding no test file (fixtures, helpers) is not one.
  repo2 <- known_answer_dir('test_that("adds", expect_equal(1 + 1, 2))')
  dir.create(file.path(repo2, "tests", "approved", "fixtures"))
  writeLines("x", file.path(repo2, "tests", "approved", "fixtures", "data.csv"))
  expect_identical(
    .known_answer_receipt("tests/approved", repo2)$outcome,
    "pass"
  )
})
