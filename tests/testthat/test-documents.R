fixture_doc <- function(name) test_path("fixtures", "documents", name)

# A one-chunk document in a temporary file.
chunk_doc <- function(options, body, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".qmd", .local_envir = env)
  writeLines(
    c("Prose.", "", "```{r}", paste0("#| ", options), body, "```"),
    path
  )
  path
}

decided <- c(
  "label: k",
  "status: decided",
  "decided-by: A. Analyst",
  "decided-on: 2026-11-17",
  "authority: analyst",
  "rule: k_rule"
)

# Parser ------------------------------------------------------------------------------

test_that("the parser reads R chunks, their options, labels and lines", {
  skip_if_not_installed("yaml")
  chunks <- .parse_chunks(fixture_doc("clinical.qmd"))
  labels <- vapply(chunks, `[[`, "", "label")
  expect_identical(
    labels,
    c(
      "setup",
      "creatinine_units",
      "one_row_per_patient",
      "egfr_plausible",
      "clinical_expected_counts",
      "exclude_dialysis",
      "clinical_questions"
    )
  )
  # The verbatim ```` block is not a chunk.
  expect_false("verbatim_example" %in% labels)
  cu <- chunks[[2]]
  expect_identical(cu$line, 13L)
  expect_identical(cu$body_line, 21L)
  expect_identical(cu$options$`decided-by`, "A. Analyst")
  expect_identical(cu$options$`decided-on`, "2026-11-17")
  expect_identical(cu$body, "creatinine_units_args <- list(divisor = 88.4)")
  expect_false(.is_decision_chunk(chunks[[1]]))
  expect_true(.is_decision_chunk(cu))
})

test_that("literal lists accept nested literals and name what is not literal", {
  lit <- function(text) .literal_list(str2lang(text))
  expect_identical(lit("list()"), list())
  expect_identical(
    lit("list(a = 1, b = list(c = 'x', d = c(TRUE, NA)), e = NULL, f = -2)"),
    list(a = 1, b = list(c = "x", d = c(TRUE, NA)), e = NULL, f = -2)
  )
  expect_identical(
    lit("list(list(q = 'x'), list(q = 'y'))"),
    list(list(q = "x"), list(q = "y"))
  )
  reason <- function(text) attr(lit(text), "reason")
  expect_identical(
    reason("list(cut = quantile(x, 0.99))"),
    "a call to `quantile`"
  )
  expect_identical(
    reason("list(cut = egfr_cutoff)"),
    "the symbol `egfr_cutoff`"
  )
  expect_identical(reason("list(cut = 60 + 1)"), "a call to `+`")
  expect_identical(
    reason("list(a = 1, 2)"),
    "a list with some elements unnamed"
  )
  expect_identical(
    reason("list(a = 1, a = 2)"),
    "a list with the name `a` twice"
  )
  expect_identical(reason("list(f = y ~ x)"), "a call to `~`")
  expect_identical(reason("base::list(a = 1)"), "a call to `base::list`")
  expect_identical(reason("c(a = 1)"), "a call to `c`")
})

# decision_args() ---------------------------------------------------------------------

test_that("decision_args() returns a decided chunk's settings", {
  skip_if_not_installed("yaml")
  expect_identical(
    decision_args(fixture_doc("clinical.qmd"), "creatinine_units"),
    list(divisor = 88.4)
  )
  expect_identical(
    decision_args(fixture_doc("clinical.qmd"), "one_row_per_patient"),
    list()
  )
  expect_identical(
    decision_args(fixture_doc("clinical.qmd"), "clinical_expected_counts"),
    list(n_patients = 1200L, n_rows = 4512L)
  )
  expect_identical(
    decision_args(fixture_doc("sap.qmd"), "SAP-007"),
    list(
      model = list(formula = "y ~ a + x1", family = "binomial"),
      learners = c("SL.glm", "SL.mean"),
      trim = NULL,
      bound = NA
    )
  )
})

test_that("the static read equals the value the rendered chunk assigns", {
  skip_if_not_installed("yaml")
  for (key in c(
    "creatinine_units",
    "egfr_plausible",
    "clinical_expected_counts"
  )) {
    chunk <- Filter(
      function(ch) identical(ch$label, key),
      .parse_chunks(fixture_doc("clinical.qmd"))
    )[[1]]
    env <- new.env()
    eval(parse(text = chunk$body), env)
    expect_identical(
      decision_args(fixture_doc("clinical.qmd"), key),
      get(ls(env), env),
      info = key
    )
  }
})

test_that("decision_args() refuses a chunk that is not decided", {
  skip_if_not_installed("yaml")
  err <- expect_error(
    decision_args(fixture_doc("clinical.qmd"), "exclude_dialysis"),
    class = "dctools_decision_not_decided_error"
  )
  expect_s3_class(err, "dctools_decision_error")
  expect_match(
    conditionMessage(err),
    "clinical.qmd, decision exclude_dialysis (line 64): status is proposed",
    fixed = TRUE
  )
  expect_false(grepl("-30", conditionMessage(err), fixed = TRUE))
  expect_error(
    decision_args(fixture_doc("sap.qmd"), "SAP-012"),
    "status is open",
    class = "dctools_decision_not_decided_error"
  )
  expect_error(
    decision_args(fixture_doc("sap.qmd"), "open-items"),
    "open items, not settings",
    class = "dctools_decision_options_error"
  )
})

test_that("each broken rule is its own classed error that names no value", {
  skip_if_not_installed("yaml")
  bad <- list(
    list(
      decided,
      "k_args <- list(cut = quantile(x, 0.99))",
      "dctools_decision_body_error",
      "a call to `quantile`"
    ),
    list(
      decided,
      "k_args <- list(cut = egfr_cutoff)",
      "dctools_decision_body_error",
      "the symbol `egfr_cutoff`"
    ),
    list(
      decided,
      c("k_args <- list(cut = 60)", "k_args$cut <- 61"),
      "dctools_decision_body_error",
      "2 expressions"
    ),
    list(
      decided,
      "list(cut = 60)",
      "dctools_decision_body_error",
      "not an assignment"
    ),
    list(
      decided,
      "k_args <- c(cut = 60)",
      "dctools_decision_body_error",
      "a call to `c`"
    ),
    list(
      decided,
      "k_args <- list(60)",
      "dctools_decision_body_error",
      "not named"
    ),
    list(
      decided,
      "k_args <- list(cut = 60",
      "dctools_decision_body_error",
      "does not parse"
    ),
    list(
      decided[-3],
      "k_args <- list(cut = 60)",
      "dctools_decision_options_error",
      "needs decided-by"
    ),
    list(
      decided[-c(3, 5)],
      "k_args <- list(cut = 60)",
      "dctools_decision_options_error",
      "needs decided-by, authority"
    ),
    list(
      sub("2026-11-17", "last week", decided),
      "k_args <- list(cut = 60)",
      "dctools_decision_options_error",
      "YYYY-MM-DD"
    ),
    list(
      c(decided, "kind: rule"),
      "k_args <- list(cut = 60)",
      "dctools_decision_options_error",
      "kind must be"
    ),
    list(
      c(decided, "kind: counts"),
      "k_args <- list(cut = 60)",
      "dctools_decision_options_error",
      "needs as-of"
    ),
    list(
      sub("decided$", "maybe", decided),
      "k_args <- list(cut = 60)",
      "dctools_decision_options_error",
      "status must be"
    ),
    list(
      c(decided, "authority: [a"),
      "k_args <- list(cut = 60)",
      "dctools_decision_options_error",
      "not valid YAML"
    )
  )
  for (case in bad) {
    doc <- chunk_doc(case[[1]], case[[2]])
    err <- expect_error(decision_args(doc, "k"), class = case[[3]])
    msg <- conditionMessage(err)
    expect_match(msg, case[[4]], fixed = TRUE, info = case[[2]])
    expect_match(msg, "decision k (line 3)", fixed = TRUE, info = case[[2]])
    expect_false(grepl("60|0.99", sub(doc, "", msg, fixed = TRUE)), info = msg)
  }
})

test_that("decision_args() needs exactly one decision chunk with the key", {
  skip_if_not_installed("yaml")
  expect_error(
    decision_args(fixture_doc("clinical.qmd"), "nope"),
    "no chunk has this label",
    class = "dctools_decision_not_found_error"
  )
  expect_error(
    decision_args(fixture_doc("clinical.qmd"), "verbatim_example"),
    class = "dctools_decision_not_found_error"
  )
  expect_error(
    decision_args(fixture_doc("clinical.qmd"), "setup"),
    "not a decision chunk",
    class = "dctools_decision_options_error"
  )
  expect_error(
    decision_args("no/such.qmd", "k"),
    "no/such.qmd: decision document does not exist",
    class = "dctools_decision_document_error"
  )
  doc <- withr::local_tempfile(fileext = ".qmd")
  one <- c("```{r}", paste0("#| ", decided), "k_args <- list(a = 1)", "```")
  writeLines(c(one, "", one), doc)
  expect_error(
    decision_args(doc, "k"),
    "2 chunks have this label (lines 1, 11)",
    fixed = TRUE,
    class = "dctools_decision_duplicate_error"
  )
})

test_that("a chunk labelled in its header is found", {
  skip_if_not_installed("yaml")
  doc <- withr::local_tempfile(fileext = ".qmd")
  writeLines(
    c(
      "```{r k, echo = TRUE}",
      paste0("#| ", decided[-1]),
      "k_args <- list(a = 1)",
      "```"
    ),
    doc
  )
  expect_identical(decision_args(doc, "k"), list(a = 1))
})

# Document sets -----------------------------------------------------------------------

test_that("a label used twice across documents is an error", {
  skip_if_not_installed("yaml")
  dir <- withr::local_tempdir()
  file.copy(fixture_doc("clinical.qmd"), file.path(dir, "a.qmd"))
  file.copy(fixture_doc("clinical.qmd"), file.path(dir, "b.qmd"))
  expect_error(
    .decision_chunk_index(c("a.qmd", "b.qmd"), dir),
    "decision creatinine_units is labelled twice: a.qmd:13 and b.qmd:13",
    fixed = TRUE,
    class = "dctools_decision_duplicate_error"
  )
  expect_error(
    decision_summary(c("a.qmd", "b.qmd"), repo = dir),
    class = "dctools_decision_duplicate_error"
  )
})

test_that("declared documents come from contracts/requirements.yml", {
  skip_if_not_installed("yaml")
  dir <- withr::local_tempdir()
  expect_error(
    .declared_documents(dir),
    "declares no decision_documents",
    class = "dctools_decision_documents_error"
  )
  dir.create(file.path(dir, "contracts"))
  writeLines(
    c(
      "decision_documents:",
      "  - docs/sap/sap.qmd",
      "  - workbooks/clinical.qmd"
    ),
    file.path(dir, "contracts", "requirements.yml")
  )
  expect_identical(
    .declared_documents(dir),
    c("docs/sap/sap.qmd", "workbooks/clinical.qmd")
  )
})

# decision_summary() ------------------------------------------------------------------

test_that("decision_summary() lists every decision, check and counts chunk", {
  skip_if_not_installed("yaml")
  s <- decision_summary(c(fixture_doc("clinical.qmd"), fixture_doc("sap.qmd")))
  expect_identical(
    s$key,
    c(
      "creatinine_units",
      "one_row_per_patient",
      "egfr_plausible",
      "clinical_expected_counts",
      "exclude_dialysis",
      "SAP-007",
      "SAP-012"
    )
  )
  expect_identical(
    s$kind[1:5],
    c("decision", "decision", "check", "counts", "decision")
  )
  expect_identical(s$settings[1], "list(divisor = 88.4)")
  expect_identical(s$settings[2], "(none)")
  expect_identical(
    s$settings[6],
    "list(model = list(formula = \"y ~ a + x1\", family = \"binomial\"), learners = c(\"SL.glm\", \"SL.mean\"), trim = NULL, bound = NA)"
  )
  expect_identical(s$problem[c(1:4, 6)], rep(NA_character_, 5))
  expect_identical(s$problem[5], "status is proposed, not decided")
  expect_identical(s$decided_by[1], "A. Analyst")
  expect_identical(s$rule[3], "check_egfr")
  expect_identical(s$line[1], 13L)
})

# read_open_items() -------------------------------------------------------------------

test_that("open items come from non-decided chunks and kind: open chunks", {
  skip_if_not_installed("yaml")
  items <- read_open_items(c(
    fixture_doc("clinical.qmd"),
    fixture_doc("sap.qmd")
  ))
  expect_identical(
    items$id,
    c(
      "exclude_dialysis",
      "clinical_questions-1",
      "clinical_questions-2",
      "SAP-012",
      "open-items-1"
    )
  )
  expect_identical(
    items$source,
    c("decision", "open", "open", "decision", "open")
  )
  expect_identical(items$owner, c("PI", "data manager", "PI", NA, "PI"))
  expect_identical(
    items$disposition,
    c(
      "unresolved",
      "unresolved",
      "resolved",
      "unresolved",
      "accepted_limitation"
    )
  )
  expect_identical(items$relevant_to_release, c(TRUE, TRUE, FALSE, TRUE, TRUE))
  expect_identical(items$title[1], "decision exclude_dialysis is proposed")
  expect_identical(items$title[4], "decision SAP-012 is open")
})

test_that("an unreadable open item is reported, not dropped", {
  skip_if_not_installed("yaml")
  doc <- chunk_doc(
    c("label: q", "kind: open"),
    "q <- list(list(question = 'x', disposition = 'pending'), list(question = 'y', owner = 'PI', disposition = 'resolved', due = 'soon'))"
  )
  res <- .open_items(doc, repo = ".")
  expect_identical(nrow(res$items), 0L)
  expect_length(res$problems, 2L)
  expect_match(
    res$problems[1],
    "item 1: owner is required; disposition must be",
    fixed = TRUE
  )
  expect_match(res$problems[2], "item 2: unknown fields: due", fixed = TRUE)
  expect_error(read_open_items(doc), class = "dctools_decision_body_error")
  named <- chunk_doc(c("label: q", "kind: open"), "q <- list(question = 'x')")
  expect_match(.open_items(named, ".")$problems, "unnamed list", fixed = TRUE)
})

# decision_links() ---------------------------------------------------------------------

links_fixture <- function(env = parent.frame()) {
  proj <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(proj, "workbooks"))
  dir.create(file.path(proj, "docs", "sap"), recursive = TRUE)
  dir.create(file.path(proj, "contracts"))
  file.copy(
    fixture_doc("clinical.qmd"),
    file.path(proj, "workbooks", "clinical.qmd")
  )
  file.copy(fixture_doc("sap.qmd"), file.path(proj, "docs", "sap", "sap.qmd"))
  writeLines(
    c(
      "decision_documents:",
      "  - docs/sap/sap.qmd",
      "  - workbooks/clinical.qmd"
    ),
    file.path(proj, "contracts", "requirements.yml")
  )
  writeLines(
    c(
      "library(targets)",
      "list(",
      "  tar_target(clinical_workbook, \"workbooks/clinical.qmd\", format = \"file\"),",
      "  tar_target(sap, \"docs/sap/sap.qmd\", format = \"file\"),",
      "  tar_target(creatinine_units_args, dctools::decision_args(clinical_workbook, \"creatinine_units\")),",
      "  tar_target(one_row_per_patient_args, decision_args(document = clinical_workbook, key = \"one_row_per_patient\")),",
      "  tar_target(clinical_expected_counts, dctools::decision_args(clinical_workbook, \"clinical_expected_counts\")),",
      "  tar_target(sap_007_args, dctools::decision_args(\"docs/sap/sap.qmd\", \"SAP-007\")),",
      "  tar_target(wrong_doc_args, dctools::decision_args(sap, \"creatinine_units\")),",
      "  tar_target(raw_clinical, 1),",
      "  tar_target(clinical_clean, prep_clinical(raw_clinical, creatinine_units = creatinine_units_args,",
      "    one_row_per_patient = one_row_per_patient_args, expected_counts = clinical_expected_counts)),",
      "  tar_target(creat_only, dctools::apply_rule(creatinine_units, raw_clinical, creatinine_units_args)),",
      "  tar_target(fit, fit_primary(clinical_clean, sap_007_args)),",
      "  tar_target(nested, f(list(a = sap_007_args)))",
      ")"
    ),
    file.path(proj, "_targets.R")
  )
  proj
}

test_that("decision_links() derives args and applies links from the commands", {
  skip_on_cran()
  skip_if_not_installed("targets")
  skip_if_not_installed("callr")
  skip_if_not_installed("yaml")
  proj <- links_fixture()
  links <- decision_links(script = "_targets.R", repo = proj)
  got <- paste(
    links$decision_id,
    links$decision_status,
    links$target,
    links$role
  )
  expect_identical(
    got,
    c(
      "SAP-007 decided fit applies",
      "SAP-007 decided sap_007_args args",
      "SAP-012 open NA args",
      "clinical_expected_counts decided clinical_clean applies",
      "clinical_expected_counts decided clinical_expected_counts args",
      "creatinine_units decided clinical_clean applies",
      "creatinine_units decided creat_only applies",
      "creatinine_units decided creatinine_units_args args",
      "egfr_plausible decided NA args",
      "exclude_dialysis proposed NA args",
      "one_row_per_patient decided clinical_clean applies",
      "one_row_per_patient decided one_row_per_patient_args args"
    )
  )
  # A link has the columns the ledger and the lock take.
  expect_identical(
    names(links),
    c("decision_id", "decision_status", "target", "role")
  )
  expect_length(.links_block(links), nrow(links))
})
