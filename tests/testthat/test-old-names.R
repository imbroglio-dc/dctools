test_that("each old name is the renamed function itself", {
  expect_identical(decision_args, read_decision_args)
  expect_identical(decision_links, derive_decision_links)
  expect_identical(decision_summary, summarize_decisions)
  expect_identical(ckd_epi_2021, compute_egfr_ckd_epi_2021)
  expect_identical(tbl1, create_table1)
  expect_identical(join_audit, audit_join)
  expect_identical(computation_lock, build_computation_lock)
  expect_identical(lock_review_table, format_lock_review)
  expect_identical(release_approval_template, draft_release_approval)
})

test_that("a target calling decision_args() by either name is an args target", {
  for (fn in c(
    "read_decision_args",
    "dctools::read_decision_args",
    "decision_args",
    "dctools::decision_args"
  )) {
    call <- str2lang(paste0(fn, "(clinical_workbook, \"creatinine_units\")"))
    expect_identical(.decision_args_call(call)$key, "creatinine_units")
  }
  other <- quote(read_open_items(clinical_workbook, "creatinine_units"))
  expect_null(.decision_args_call(other))
})
