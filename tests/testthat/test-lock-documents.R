# Lock schema 2 on a synthetic project with decision documents: planted
# defects with known answers (decided-settings design, section 5).

skip_doc_lock <- function() {
  skip_on_cran()
  for (p in c("targets", "callr", "jsonlite", "yaml")) {
    skip_if_not_installed(p)
  }
}

doc_lock_rules <- function(creatinine_units = "function(d, divisor) {") {
  c(
    paste("creatinine_units <-", creatinine_units),
    "  d$creat <- d$creat / divisor",
    "  d",
    "}",
    "",
    "flag_ckd <- function(d, cutoff, digits = 1) {",
    "  d$ckd <- d$egfr < cutoff",
    "  d",
    "}",
    "",
    "fit_primary <- function(d, settings) nrow(d)",
    "",
    "fit_grid_cell <- function(d, settings, cell) {",
    "  s <- settings$grid[[cell]]",
    "  s$alpha * 100 + s$trim",
    "}"
  )
}

doc_lock_script <- function(
  egfr_cutoff = 60,
  ckd_description = "Flag CKD. decision: secondary_model",
  load = FALSE
) {
  c(
    "library(targets)",
    if (load) load_dctools_line,
    "tar_source(\"code/functions\")",
    "tar_option_set(packages = character())",
    sprintf("egfr_cutoff <- %s", egfr_cutoff),
    "list(",
    "  tar_target(clinical_workbook, \"workbooks/clinical.qmd\", format = \"file\"),",
    "  tar_target(sap, \"docs/sap/sap.qmd\", format = \"file\"),",
    "  tar_target(raw_clinical, data.frame(creat = c(88.4, 176.8), egfr = c(50, 70))),",
    "  tar_target(creatinine_units_args, dctools::read_decision_args(clinical_workbook, \"creatinine_units\")),",
    "  tar_target(one_row_per_patient_args, dctools::read_decision_args(clinical_workbook, \"one_row_per_patient\")),",
    "  tar_target(creat_mgdl, dctools::apply_rule(creatinine_units, raw_clinical, creatinine_units_args),",
    "    description = \"decision: creatinine_units\"),",
    sprintf(
      "  tar_target(ckd, flag_ckd(creat_mgdl, cutoff = egfr_cutoff), description = \"%s\"),",
      ckd_description
    ),
    "  tar_target(primary_model_args, dctools::read_decision_args(sap, \"primary_model\")),",
    "  tar_target(fit, fit_primary(ckd, settings = primary_model_args)),",
    "  tar_target(sensitivity_grid_args, dctools::read_decision_args(sap, \"sensitivity_grid\")),",
    "  tar_target(grid_cell, seq_along(sensitivity_grid_args$grid)),",
    "  tar_target(grid_fits, fit_grid_cell(ckd, settings = sensitivity_grid_args, cell = grid_cell),",
    "    pattern = map(grid_cell))",
    ")"
  )
}

grid_chunk <- function(alpha = 0.05) {
  c(
    "",
    "## Sensitivity grid",
    "",
    "```{r}",
    "#| label: sensitivity_grid",
    "#| status: decided",
    "#| decided-by: B. Owner",
    "#| decided-on: 2026-11-21",
    "#| authority: PI",
    "#| rule: fit_grid_cell",
    "sensitivity_grid_args <- list(grid = list(",
    sprintf("  list(alpha = %s, trim = 0.01),", alpha),
    "  list(alpha = 0.1, trim = 0.05)",
    "))",
    "```"
  )
}

doc_lock_fixture <- function(env = parent.frame(), load = FALSE) {
  proj <- withr::local_tempdir(.local_envir = env)
  for (d in c("workbooks", "docs/sap", "contracts", "code/functions")) {
    dir.create(file.path(proj, d), recursive = TRUE)
  }
  file.copy(
    test_path("fixtures", "documents", "clinical.qmd"),
    file.path(proj, "workbooks", "clinical.qmd")
  )
  writeLines(
    c(readLines(test_path("fixtures", "documents", "sap.qmd")), grid_chunk()),
    file.path(proj, "docs", "sap", "sap.qmd")
  )
  writeLines(
    c(
      "decision_documents:",
      "  - docs/sap/sap.qmd",
      "  - workbooks/clinical.qmd"
    ),
    file.path(proj, "contracts", "requirements.yml")
  )
  writeLines(doc_lock_rules(), file.path(proj, "code", "functions", "rules.R"))
  writeLines(doc_lock_script(load = load), file.path(proj, "_targets.R"))
  writeLines("_targets/", file.path(proj, ".gitignore"))
  doc_lock_git(proj, "init", "-q")
  doc_lock_commit(proj)
  proj
}

doc_lock_git <- function(proj, ...) {
  system2(
    "git",
    c("-C", proj, "-c", "user.name=t", "-c", "user.email=t@t", ...),
    stdout = FALSE,
    stderr = FALSE
  )
}

doc_lock_commit <- function(proj) {
  doc_lock_git(proj, "add", "-A")
  doc_lock_git(proj, "commit", "-q", "-m", "change")
}

edit_file <- function(path, from, to) {
  text <- readLines(path)
  edited <- sub(from, to, text, fixed = TRUE)
  stopifnot(!identical(edited, text))
  writeLines(edited, path)
}

entries_of <- function(lock, id, target = NULL, role = NULL) {
  Filter(
    function(e) {
      identical(e$decision_id, id) &&
        (is.null(target) || identical(e$target, target)) &&
        (is.null(role) || identical(e$role, role))
    },
    lock$entries
  )
}

arg_named <- function(entry, name) {
  Filter(function(a) identical(a$name, name), entry$arguments)[[1]]
}

lock_change <- function(proj, edit, links = NULL) {
  path <- write_computation_lock(links, script = "_targets.R", repo = proj)
  edit()
  err <- tryCatch(
    check_computation_lock(links, script = "_targets.R", repo = proj),
    dctools_lock_mismatch = function(e) e
  )
  if (isTRUE(err)) "" else conditionMessage(err)
}

test_that("schema 2 resolves decision chunks and derives links and coverage", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  expect_identical(lock$lock_schema_version, 2L)
  expect_identical(
    lock$documents,
    I(c("docs/sap/sap.qmd", "workbooks/clinical.qmd"))
  )

  args <- entries_of(lock, "creatinine_units", "creatinine_units_args")[[1]]
  expect_identical(args$role, "args")
  expect_identical(args$call, "dctools::read_decision_args")
  expect_identical(
    args$decision[c(
      "document",
      "label",
      "line",
      "status",
      "decided_by",
      "decided_on",
      "authority",
      "rule"
    )],
    list(
      document = "workbooks/clinical.qmd",
      label = "creatinine_units",
      line = 13L,
      status = "decided",
      decided_by = "A. Analyst",
      decided_on = "2026-11-17",
      authority = "analyst",
      rule = "creatinine_units"
    )
  )
  divisor <- arg_named(args, "divisor")
  expect_identical(
    divisor[c("status", "value", "document", "chunk", "line")],
    list(
      status = "document",
      value = 88.4,
      document = "workbooks/clinical.qmd",
      chunk = "creatinine_units",
      line = 13L
    )
  )

  applies <- entries_of(lock, "creatinine_units", "creat_mgdl")[[1]]
  expect_identical(applies$role, "applies")
  expect_identical(
    vapply(applies$arguments, `[[`, "", "status"),
    c("function", "reference", "reference")
  )
  expect_identical(applies$arguments[[3]]$resolved_by, "creatinine_units")

  # Nested settings.
  grid <- arg_named(
    entries_of(lock, "sensitivity_grid", "sensitivity_grid_args")[[1]],
    "grid"
  )
  expect_identical(
    grid$value,
    list(list(alpha = 0.05, trim = 0.01), list(alpha = 0.1, trim = 0.05))
  )

  # AUD-003: the description cites secondary_model; no link pairs it with ckd.
  unlinked <- entries_of(lock, "secondary_model", "ckd")[[1]]
  expect_identical(
    unlinked[c("role", "call_status")],
    list(role = "description", call_status = "unlinked")
  )

  # Coverage: a decided check with no args target and a rule that is no
  # project function; an args target no target applies.
  egfr <- entries_of(lock, "egfr_plausible")
  expect_identical(
    vapply(
      egfr,
      function(e) {
        paste(e$role, e$call_status, if (is.null(e$reason)) "" else e$reason)
      },
      ""
    ),
    c(
      "args no_target no args target",
      "coverage no_target rule check_egfr is not a project function"
    )
  )
  orpp <- vapply(
    entries_of(lock, "one_row_per_patient", role = "coverage"),
    `[[`,
    "",
    "reason"
  )
  expect_setequal(
    orpp,
    c(
      "rule one_row_per_patient is not a project function",
      "no target applies the args target"
    )
  )
  expect_length(entries_of(lock, "creatinine_units", role = "coverage"), 0L)
  # Not decided: an open item, not a missing target, so not in the lock.
  expect_length(entries_of(lock, "exclude_dialysis"), 0L)
})

test_that("a global passed to a linked target is unresolved with its value (AUD-002)", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  links <- rbind(
    derive_decision_links(script = "_targets.R", repo = proj),
    data.frame(
      decision_id = "secondary_model",
      decision_status = "open",
      target = "ckd",
      role = "args"
    )
  )
  lock <- build_computation_lock(links, script = "_targets.R", repo = proj)
  ckd <- entries_of(lock, "secondary_model", "ckd")
  expect_length(ckd, 1L)
  cutoff <- arg_named(ckd[[1]], "cutoff")
  expect_identical(
    cutoff[c("status", "reason", "assigned", "value")],
    list(status = "unresolved", reason = "global", assigned = "60", value = 60)
  )
  # AUD-001: the default the call leaves to flag_ckd() is listed.
  digits <- arg_named(ckd[[1]], "digits")
  expect_identical(
    digits[c("status", "reason", "value")],
    list(status = "unresolved", reason = "default not supplied", value = 1)
  )

  msg <- lock_change(
    proj,
    function() {
      writeLines(
        doc_lock_script(egfr_cutoff = 15),
        file.path(proj, "_targets.R")
      )
    },
    links = links
  )
  expect_match(
    msg,
    "secondary_model / ckd / cutoff: changed: egfr_cutoff <- 60 (global) -> egfr_cutoff <- 15 (global)",
    fixed = TRUE
  )
})

test_that("planted chunk defects change the lock", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  wb <- file.path(proj, "workbooks", "clinical.qmd")

  # Value 88.4 -> 1.
  msg <- lock_change(proj, function() {
    edit_file(wb, "list(divisor = 88.4)", "list(divisor = 1)")
  })
  expect_match(
    msg,
    "creatinine_units / creatinine_units_args / divisor: changed: 88.4 -> 1",
    fixed = TRUE
  )

  # Decider changed.
  msg <- lock_change(proj, function() {
    edit_file(wb, "decided-by: A. Analyst", "decided-by: Claude")
  })
  expect_match(
    msg,
    "creatinine_units / creatinine_units_args / [decided-by]: changed: A. Analyst -> Claude",
    fixed = TRUE
  )

  # Status decided -> proposed: the settings are no longer accepted.
  edit_file(wb, "decided-by: Claude", "decided-by: A. Analyst")
  wb_text <- readLines(wb)
  wb_text[16] <- "#| status: proposed"
  msg <- lock_change(proj, function() writeLines(wb_text, wb))
  expect_match(
    msg,
    "creatinine_units / creatinine_units_args / [status]: changed: decided -> proposed",
    fixed = TRUE
  )
  expect_match(
    msg,
    "creatinine_units / creatinine_units_args / key: added",
    fixed = TRUE
  )
  expect_match(
    msg,
    "creatinine_units / creatinine_units_args / divisor: removed",
    fixed = TRUE
  )
})

test_that("a chunk body with a call is unresolved in the lock", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  edit_file(
    file.path(proj, "workbooks", "clinical.qmd"),
    "list(divisor = 88.4)",
    "list(divisor = quantile(x, 0.99))"
  )
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  args <- entries_of(lock, "creatinine_units", "creatinine_units_args")[[1]]
  expect_length(args$arguments, 1L)
  expect_identical(args$arguments[[1]]$status, "unresolved")
  expect_match(args$arguments[[1]]$reason, "a call to `quantile`", fixed = TRUE)
  expect_identical(args$decision$status, "decided")
})

test_that("a rule formal missing from the args is unresolved", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  writeLines(
    doc_lock_rules("function(d, divisor, digits = 2) {"),
    file.path(proj, "code", "functions", "rules.R")
  )
  doc_lock_commit(proj)
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  digits <- arg_named(
    entries_of(lock, "creatinine_units", "creat_mgdl")[[1]],
    "digits"
  )
  expect_identical(
    digits[c("status", "reason", "value")],
    list(status = "unresolved", reason = "default not supplied", value = 2)
  )
})

test_that("a rule that does not exist, and a description cite, are coverage items", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  writeLines(
    doc_lock_rules()[-(1:5)],
    file.path(proj, "code", "functions", "rules.R")
  )
  doc_lock_commit(proj)
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  reasons <- vapply(
    entries_of(lock, "creatinine_units", role = "coverage"),
    `[[`,
    "",
    "reason"
  )
  expect_identical(reasons, "rule creatinine_units is not a project function")
  table <- format_lock_review(lock)
  expect_true(any(
    grepl("| secondary_model | ckd | _targets.R:", table, fixed = TRUE) &
      grepl("unlinked", table)
  ))
})

test_that("a decision: citation is parsed to the end of the line or sentence", {
  expect_identical(
    .cited_labels("decision: creatinine_units"),
    "creatinine_units"
  )
  expect_identical(
    .cited_labels(
      "Clean labs. Decision: creatinine_units, one_row_per_patient. More prose"
    ),
    c("creatinine_units", "one_row_per_patient")
  )
  expect_identical(
    .cited_labels("DECISION:a_b,c_d and then words, e_f"),
    c("a_b", "c_d")
  )
  expect_identical(
    .cited_labels("decision: a_b\ndecision: c_d, a_b"),
    c("a_b", "c_d")
  )
  # A malformed label is still read, so it is reported rather than skipped.
  expect_identical(.cited_labels("decision: SAP-012"), "SAP-012")
  # No marker, no citation.
  for (desc in c(
    "creatinine_units",
    "SAP-012",
    "uses creatinine_units",
    "indecision: creatinine_units",
    "decision creatinine_units",
    "",
    NA_character_
  )) {
    expect_identical(.cited_labels(desc), character(0), info = desc)
  }
})

description_lock <- function(
  ckd_description,
  links = NULL,
  env = parent.frame()
) {
  proj <- doc_lock_fixture(env)
  writeLines(
    doc_lock_script(ckd_description = ckd_description),
    file.path(proj, "_targets.R")
  )
  doc_lock_commit(proj)
  if (is.function(links)) {
    links <- links(proj)
  }
  build_computation_lock(links, script = "_targets.R", repo = proj)
}

described <- function(lock, target) {
  Filter(
    function(e) identical(e$role, "description") && identical(e$target, target),
    lock$entries
  )
}

test_that("a cited label that no chunk has is unlinked (AUD-003)", {
  skip_doc_lock()
  lock <- description_lock("decision: no_such_label")
  e <- described(lock, "ckd")
  expect_length(e, 1L)
  expect_identical(
    e[[1]][c("decision_id", "call_status", "reason")],
    list(
      decision_id = "no_such_label",
      call_status = "unlinked",
      reason = "the target's description cites it; the label matches no decision chunk"
    )
  )
  expect_null(e[[1]]$decision_status)
  expect_null(e[[1]]$document)
})

test_that("a cited label with no link to the target is unlinked; with one it is clean", {
  skip_doc_lock()
  lock <- description_lock("decision: creatinine_units")
  e <- described(lock, "ckd")
  expect_length(e, 1L)
  expect_identical(
    e[[1]][c("decision_id", "decision_status", "call_status", "reason")],
    list(
      decision_id = "creatinine_units",
      decision_status = "decided",
      call_status = "unlinked",
      reason = "the target's description cites it; no link pairs them"
    )
  )
  # creat_mgdl cites creatinine_units too, and the derived link pairs them.
  expect_length(described(lock, "creat_mgdl"), 0L)

  linked <- description_lock(
    "decision: creatinine_units",
    links = function(proj) {
      rbind(
        derive_decision_links(script = "_targets.R", repo = proj),
        data.frame(
          decision_id = "creatinine_units",
          decision_status = "decided",
          target = "ckd",
          role = "applies"
        )
      )
    }
  )
  expect_length(described(linked, "ckd"), 0L)
  expect_length(
    Filter(function(e) identical(e$call_status, "unlinked"), linked$entries),
    0L
  )
})

test_that("a description naming a label without the marker cites nothing", {
  skip_doc_lock()
  lock <- description_lock(
    "Flags CKD after creatinine_units; see secondary_model and SAP-012"
  )
  expect_length(described(lock, "ckd"), 0L)
  expect_length(
    Filter(function(e) identical(e$call_status, "unlinked"), lock$entries),
    0L
  )
})

test_that("schema 2 regenerates to identical bytes", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  path <- write_computation_lock(script = "_targets.R", repo = proj)
  first <- readBin(path, "raw", file.size(path))
  write_computation_lock(script = "_targets.R", repo = proj)
  expect_identical(readBin(path, "raw", file.size(path)), first)
  expect_true(check_computation_lock(script = "_targets.R", repo = proj))
})

test_that("a schema 1 lock is read and compared against schema 2", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  v1 <- list(
    lock_schema_version = 1L,
    config = NULL,
    entries = list(list(
      decision_id = "creatinine_units",
      decision_status = "approved",
      target = "creatinine_units_args",
      role = "args",
      location = list(file = "_targets.R", line = 10L),
      call = "dctools::read_decision_args",
      call_status = "supported",
      expression = NULL,
      arguments = list(
        list(
          position = 1L,
          name = NULL,
          expression = "clinical_workbook",
          status = "reference"
        ),
        list(
          position = 2L,
          name = NULL,
          expression = "\"creatinine_units\"",
          status = "literal",
          value = "creatinine_units"
        )
      )
    ))
  )
  dir.create(file.path(proj, "contracts"), showWarnings = FALSE)
  writeChar(
    .lock_json(v1),
    file.path(proj, "contracts", "computation.lock"),
    eos = NULL
  )
  old <- read_computation_lock(repo = proj)
  expect_identical(old$lock_schema_version, 1L)
  table <- format_lock_review(
    build_computation_lock(script = "_targets.R", repo = proj),
    baseline = old
  )
  expect_true(any(grepl(
    "| creatinine_units | creatinine_units_args | .* | divisor | 88.4 | document | added |",
    table
  )))
  expect_true(any(grepl(
    "| creatinine_units | creatinine_units_args | .* | #1 | .* | removed |",
    table
  )))
})

# Probe 0(d): dynamic branching over a nested settings grid held in one args
# target runs, and the lock sees every value in the grid.
test_that("dynamic branching over a nested settings grid stays visible to the lock", {
  skip_doc_lock()
  skip_subprocess(c("processx", "targets"))
  proj <- doc_lock_fixture(load = TRUE)
  local_dctools_children()
  writeLines("targets::tar_make(reporter = 'silent')", file.path(proj, "run.R"))
  res <- run_rscript(proj, "run.R")
  expect_identical(res$status, 0L, info = res$stderr)
  fits <- targets::tar_read(grid_fits, store = file.path(proj, "_targets"))
  expect_equal(unname(fits), c(5.01, 10.05))
  meta <- targets::tar_meta(
    names = "grid_fits",
    fields = "children",
    store = file.path(proj, "_targets")
  )
  expect_length(meta$children[[1]], 2L)

  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  applies <- entries_of(lock, "sensitivity_grid", "grid_fits")[[1]]
  expect_identical(applies$role, "applies")
  expect_identical(
    arg_named(applies, "settings")$resolved_by,
    "sensitivity_grid"
  )
  expect_length(entries_of(lock, "sensitivity_grid", role = "coverage"), 0L)

  sap <- file.path(proj, "docs", "sap", "sap.qmd")
  msg <- lock_change(proj, function() {
    edit_file(
      sap,
      "list(alpha = 0.05, trim = 0.01)",
      "list(alpha = 0.06, trim = 0.01)"
    )
  })
  expect_match(
    msg,
    "sensitivity_grid / sensitivity_grid_args / grid: changed:",
    fixed = TRUE
  )
  expect_match(msg, "\"alpha\":0.05", fixed = TRUE)
  expect_match(msg, "\"alpha\":0.06", fixed = TRUE)
})
# Function hashes and namespacing (design 3.5 item 5, 3.6) ---------------------------

test_that("a function hash ignores formatting and tells parses apart", {
  h <- function(text) {
    .function_sha256(parse(text = text, keep.source = FALSE)[[1]])
  }
  base <- h("function(d, divisor) {\n  d$creat <- d$creat / divisor\n  d\n}")
  expect_identical(
    h("function(d,divisor){ # convert\n\n  d$creat<-d$creat/divisor;   d }"),
    base
  )
  expect_false(identical(
    h("function(d, divisor) {\n  d$creat <- d$creat * divisor\n  d\n}"),
    base
  ))
  # Probe 0(c): a token stream without `;` would make these alike.
  expect_false(identical(
    h("function(x, y) { x <- 1; -y }"),
    h("function(x, y) { x <- 1 -y }")
  ))
})

hash_rules <- function(
  body = "d$creat <- to_mgdl(d$creat, divisor)",
  helper = "x / divisor",
  default = NULL
) {
  c(
    sprintf(
      "creatinine_units <- function(d, divisor%s) {",
      if (is.null(default)) "" else paste0(" = ", default)
    ),
    paste0("  ", body),
    "  d",
    "}",
    "",
    sprintf("to_mgdl <- function(x, divisor) %s", helper),
    "",
    "flag_ckd <- function(d, cutoff, digits = 1) {",
    "  d$ckd <- d$egfr < cutoff",
    "  d",
    "}",
    "",
    "fit_primary <- function(d, settings) nrow(d)",
    "",
    "fit_grid_cell <- function(d, settings, cell) {",
    "  s <- settings$grid[[cell]]",
    "  s$alpha * 100 + s$trim",
    "}"
  )
}

hash_fixture <- function(env = parent.frame(), ...) {
  proj <- doc_lock_fixture(env)
  writeLines(hash_rules(...), file.path(proj, "code", "functions", "rules.R"))
  doc_lock_commit(proj)
  proj
}

rules_path <- function(proj) file.path(proj, "code", "functions", "rules.R")

test_that("a linked target's functions are hashed transitively", {
  skip_doc_lock()
  proj <- hash_fixture()
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  applies <- entries_of(lock, "creatinine_units", "creat_mgdl")[[1]]
  fns <- applies$functions
  expect_identical(
    vapply(fns, `[[`, "", "name"),
    c("creatinine_units", "to_mgdl")
  )
  expect_identical(
    fns[[1]][c("file", "line")],
    list(file = "code/functions/rules.R", line = 1L)
  )
  expect_identical(fns[[2]]$line, 6L)
  # The args target depends on no project function.
  expect_length(
    entries_of(lock, "creatinine_units", "creatinine_units_args")[[
      1
    ]]$functions,
    0L
  )
})

test_that("planted function changes show in the lock, formatting does not", {
  skip_doc_lock()
  proj <- hash_fixture()
  # Logic edited.
  msg <- lock_change(proj, function() {
    writeLines(
      hash_rules(body = "d$creat <- to_mgdl(d$creat, divisor) + 1"),
      rules_path(proj)
    )
  })
  expect_match(
    msg,
    "creatinine_units / creat_mgdl / function creatinine_units: changed",
    fixed = TRUE
  )
  expect_false(grepl("function to_mgdl", msg, fixed = TRUE))

  # A helper the rule calls, edited: the rule's target changes through it.
  proj <- hash_fixture()
  msg <- lock_change(proj, function() {
    writeLines(hash_rules(helper = "x * divisor"), rules_path(proj))
  })
  expect_match(
    msg,
    "creatinine_units / creat_mgdl / function to_mgdl: changed",
    fixed = TRUE
  )

  # A default added to the rule: inert under apply_rule(), but the hash changes.
  proj <- hash_fixture()
  msg <- lock_change(proj, function() {
    writeLines(hash_rules(default = "1"), rules_path(proj))
  })
  expect_match(
    msg,
    "creatinine_units / creat_mgdl / function creatinine_units: changed",
    fixed = TRUE
  )

  # A comment and whitespace: the lock is unchanged.
  proj <- hash_fixture()
  path <- write_computation_lock(script = "_targets.R", repo = proj)
  before <- readBin(path, "raw", file.size(path))
  text <- hash_rules()
  text[2] <- "  d$creat   <-   to_mgdl( d$creat,divisor )   # umol/L to mg/dL"
  writeLines(text, rules_path(proj))
  write_computation_lock(script = "_targets.R", repo = proj)
  expect_identical(readBin(path, "raw", file.size(path)), before)
})

test_that("a function the lock relies on, defined twice, is an error", {
  skip_doc_lock()
  proj <- hash_fixture()
  writeLines(
    "to_mgdl <- function(x, divisor) x",
    file.path(proj, "code", "functions", "again.R")
  )
  doc_lock_commit(proj)
  err <- expect_error(
    build_computation_lock(script = "_targets.R", repo = proj),
    class = "dctools_lock_ambiguous_function"
  )
  expect_match(
    conditionMessage(err),
    "to_mgdl (code/functions/again.R:1, code/functions/rules.R:6)",
    fixed = TRUE
  )
  # A duplicate the lock does not rely on is an error too.
  writeLines(
    "unused_helper <- function() 1",
    file.path(proj, "code", "functions", "again.R")
  )
  writeLines(
    "unused_helper <- function() 2",
    file.path(proj, "code", "functions", "again2.R")
  )
  doc_lock_commit(proj)
  err <- expect_error(
    build_computation_lock(script = "_targets.R", repo = proj),
    class = "dctools_lock_ambiguous_function"
  )
  expect_match(
    conditionMessage(err),
    "unused_helper (code/functions/again.R:1, code/functions/again2.R:1)",
    fixed = TRUE
  )
  # Vendored code is not project code.
  file.remove(file.path(proj, "code", "functions", "again2.R"))
  dir.create(file.path(proj, "renv"))
  writeLines(
    "unused_helper <- function() 3",
    file.path(proj, "renv", "activate.R")
  )
  doc_lock_commit(proj)
  expect_type(
    build_computation_lock(script = "_targets.R", repo = proj),
    "list"
  )
})

test_that("unprefixed calls are listed: per function, and unresolved in a command", {
  skip_doc_lock()
  proj <- hash_fixture(
    body = "d <- filter(d, creat > 0); d$creat <- stats::median(to_mgdl(d$creat, divisor))"
  )
  edit_file(
    file.path(proj, "_targets.R"),
    "tar_target(fit, fit_primary(ckd, settings = primary_model_args))",
    "tar_target(fit, fit_primary(head(ckd), settings = primary_model_args))"
  )
  edit_file(
    file.path(proj, "_targets.R"),
    "tar_target(primary_model_args, dctools::read_decision_args(sap, \"primary_model\"))",
    "tar_target(primary_model_args, read_decision_args(sap, \"primary_model\"))"
  )
  doc_lock_commit(proj)
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  rule <- entries_of(lock, "creatinine_units", "creat_mgdl")[[1]]$functions[[1]]
  expect_identical(unclass(rule$unnamespaced), "filter")
  fit <- entries_of(lock, "primary_model", "fit")[[1]]
  bad <- Filter(function(a) identical(a$reason, "unnamespaced"), fit$arguments)
  expect_identical(vapply(bad, `[[`, "", "name"), "head()")
  args <- entries_of(lock, "primary_model", "primary_model_args")[[1]]
  expect_identical(
    vapply(
      Filter(function(a) identical(a$reason, "unnamespaced"), args$arguments),
      `[[`,
      "",
      "name"
    ),
    "read_decision_args()"
  )
  table <- format_lock_review(lock, repo = proj)
  expect_true(any(grepl(
    "| function creatinine_units | sha256 [0-9a-f]{12}; unnamespaced: filter | function |",
    table
  )))
})

test_that("a rule that no applying target depends on is a coverage item", {
  skip_doc_lock()
  proj <- hash_fixture()
  edit_file(
    file.path(proj, "_targets.R"),
    "dctools::apply_rule(creatinine_units, raw_clinical, creatinine_units_args)",
    "dctools::apply_rule(to_mgdl, raw_clinical, creatinine_units_args)"
  )
  doc_lock_commit(proj)
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  reasons <- vapply(
    entries_of(lock, "creatinine_units", role = "coverage"),
    `[[`,
    "",
    "reason"
  )
  expect_identical(
    reasons,
    "no target applying the args target depends on rule creatinine_units"
  )
})

test_that("the review table groups by document and shows hashes, coverage and requirements", {
  skip_doc_lock()
  proj <- hash_fixture()
  write_computation_lock(script = "_targets.R", repo = proj)
  doc_lock_commit(proj)
  doc_lock_git(proj, "tag", "plan-v1")
  baseline <- read_computation_lock(ref = "plan-v1", repo = proj)
  writeLines(hash_rules(helper = "x * divisor"), rules_path(proj))
  edit_file(
    file.path(proj, "workbooks", "clinical.qmd"),
    "list(divisor = 88.4)",
    "list(divisor = 1)"
  )
  table <- format_lock_review(
    build_computation_lock(script = "_targets.R", repo = proj),
    baseline = baseline,
    repo = proj
  )
  headings <- grep("^## ", table, value = TRUE)
  expect_identical(
    headings,
    c(
      "## docs/sap/sap.qmd",
      "## workbooks/clinical.qmd",
      "## Requirements (contracts/requirements.yml)"
    )
  )
  wb <- seq(
    which(table == "## workbooks/clinical.qmd"),
    which(table == "## Requirements (contracts/requirements.yml)")
  )
  in_wb <- function(line) line %in% table[wb]
  expect_true(in_wb(
    "| creatinine_units | creatinine_units_args | workbooks/clinical.qmd:13 | divisor | 1 | document | changed: 88.4 -> 1 |"
  ))
  expect_true(in_wb(
    "| creatinine_units | creatinine_units_args | workbooks/clinical.qmd:13 | [decided-by] | A. Analyst | chunk |  |"
  ))
  expect_true(any(grepl(
    "^\\| creatinine_units \\| creat_mgdl \\| code/functions/rules.R:6 \\| function to_mgdl \\| sha256 [0-9a-f]{12} \\| function \\| changed \\|$",
    table[wb]
  )))
  expect_true(in_wb(
    "| egfr_plausible | - | unknown | rule check_egfr is not a project function |  | no_target |  |"
  ))
  expect_true(any(grepl(
    "^\\| secondary_model \\| ckd \\| _targets.R:[0-9]+ \\| the target's description cites it; no link pairs them \\|  \\| unlinked \\|  \\|$",
    table
  )))
  req <- which(table == "## Requirements (contracts/requirements.yml)")
  expect_identical(
    table[req + 2:4],
    c("```yaml", "decision_documents:", "  - docs/sap/sap.qmd")
  )
})
# Review follow-ups (2026-12-01) ------------------------------------------------------

test_that("a function hash does not depend on the R version that serialized it", {
  # Computed under R 4.5.3 and R 4.6.1, which write different serialization
  # headers; the hash drops the header, so both give this value.
  expr <- parse(
    text = "function(x, y = 2) { z <- stats::median(x); z + y }",
    keep.source = FALSE
  )[[1]]
  expect_identical(
    .function_sha256(expr),
    "d82e52f6b3ddbee1410efe4810f818afcc459df91cb9535c706e283699057628"
  )
})

test_that("the S3 methods a generic dispatches to are hashed with it", {
  skip_doc_lock()
  proj <- hash_fixture(
    body = "d$creat <- to_mgdl(d$creat, divisor); attr(d, 'shown') <- format(d)"
  )
  methods_r <- file.path(proj, "code", "functions", "methods.R")
  writeLines("format.creat_frame <- function(x, ...) 'creat'", methods_r)
  doc_lock_commit(proj)
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  fns <- entries_of(lock, "creatinine_units", "creat_mgdl")[[1]]$functions
  expect_identical(
    vapply(fns, `[[`, "", "name"),
    c("creatinine_units", "format.creat_frame", "to_mgdl")
  )
  # Editing the method changes the lock.
  write_computation_lock(script = "_targets.R", repo = proj)
  writeLines("format.creat_frame <- function(x, ...) 'mg/dL'", methods_r)
  expect_error(
    check_computation_lock(script = "_targets.R", repo = proj),
    "function format.creat_frame: changed",
    fixed = TRUE
  )
})

test_that("default-package functions passed by value and project globals are listed", {
  skip_doc_lock()
  proj <- hash_fixture(
    body = "d$creat <- to_mgdl(d$creat, divisor) * vapply(list(1), median, 1) * scale_factor"
  )
  writeLines(
    "scale_factor <- 2",
    file.path(proj, "code", "functions", "constants.R")
  )
  doc_lock_commit(proj)
  lock <- build_computation_lock(script = "_targets.R", repo = proj)
  fns <- entries_of(lock, "creatinine_units", "creat_mgdl")[[1]]$functions
  rule <- Filter(function(f) identical(f$name, "creatinine_units"), fns)[[1]]
  expect_identical(as.character(rule$unnamespaced), "median")
  expect_identical(as.character(rule$globals), "scale_factor")
  table <- format_lock_review(lock, repo = proj)
  expect_true(any(grepl(
    "unnamespaced: median; reads globals: scale_factor",
    table,
    fixed = TRUE
  )))
})

test_that("a kind: counts chunk stops the lock, naming its document and line", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  cat(
    "",
    "```{r}",
    "#| label: cohort_counts",
    "#| kind: counts",
    "#| status: decided",
    "#| decided-by: B. Owner",
    "#| decided-on: 2026-11-21",
    "#| authority: PI",
    "#| as-of: 2026-11-01",
    "cohort_counts <- list(n = 120)",
    "```",
    file = file.path(proj, "docs", "sap", "sap.qmd"),
    sep = "\n",
    append = TRUE
  )
  doc_lock_commit(proj)
  err <- expect_error(
    build_computation_lock(script = "_targets.R", repo = proj),
    class = "dctools_decision_options_error"
  )
  expect_match(
    conditionMessage(err),
    "docs/sap/sap.qmd:[0-9]+: decision cohort_counts: kind: counts is retired"
  )
})

test_that("given links add to the derived ones in the lock", {
  skip_doc_lock()
  proj <- doc_lock_fixture()
  lock <- build_computation_lock(
    links = data.frame(
      decision_id = c("creatinine_units", "creatinine_units"),
      decision_status = "decided",
      target = c("creat_mgdl", "ckd"),
      role = c("other", "args"),
      stringsAsFactors = FALSE
    ),
    script = "_targets.R",
    repo = proj
  )
  # The derived pair keeps its role; the new pair is added; the derived
  # links of other decisions stay.
  expect_identical(
    vapply(
      entries_of(lock, "creatinine_units", "creat_mgdl"),
      `[[`,
      "",
      "role"
    ),
    "applies"
  )
  expect_length(entries_of(lock, "creatinine_units", "ckd"), 1L)
  expect_length(entries_of(lock, "primary_model", "fit"), 1L)
})
