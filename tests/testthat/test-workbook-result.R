skip_if_not_installed("digest")

snapshot_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  wb <- file.path(root, "adrenoss.qmd")
  writeLines(c("# workbook", "```{r}", "1", "```"), wb)
  list(root = root, wb = wb, dir = file.path(root, "data", "processed", "wb"))
}

test_that("a saved snapshot reads back with its input and result", {
  f <- snapshot_fixture()
  raw <- data.frame(patient_id = 1:3, creat = c(88.4, 176.8, 265.2))
  res <- transform(raw, creat = creat / 88.4)
  path <- save_workbook_result(
    res,
    "creatinine_units",
    f$wb,
    f$dir,
    input = raw
  )
  expect_identical(path, file.path(f$dir, "creatinine_units.rds"))
  snap <- read_workbook_result(path, f$wb)
  expect_identical(snap$key, "creatinine_units")
  expect_identical(snap$input, raw)
  expect_identical(snap$result, res)
  expect_null(
    read_workbook_result(
      save_workbook_result(res, "adrenoss", f$wb, f$dir),
      f$wb
    )$input
  )
})

test_that("a snapshot older than the workbook is refused", {
  f <- snapshot_fixture()
  path <- save_workbook_result(data.frame(x = 1), "k", f$wb, f$dir)
  cat("edited\n", file = f$wb, append = TRUE)
  err <- expect_error(
    read_workbook_result(path, f$wb),
    "render the workbook again",
    class = "dctools_snapshot_stale_error"
  )
  expect_s3_class(err, "dctools_snapshot_error")
})

test_that("snapshots are written only under the private root", {
  f <- snapshot_fixture()
  expect_error(
    save_workbook_result(
      data.frame(x = 1),
      "k",
      f$wb,
      file.path(f$root, "out")
    ),
    class = "dctools_unsafe_path_error"
  )
  expect_false(dir.exists(file.path(f$root, "out")))
})

test_that("bad arguments and non-snapshots are input errors", {
  f <- snapshot_fixture()
  expect_error(
    save_workbook_result(data.frame(x = 1), "not a key", f$wb, f$dir),
    class = "dctools_snapshot_input_error"
  )
  expect_error(
    save_workbook_result(list(x = 1), "k", f$wb, f$dir),
    class = "dctools_snapshot_input_error"
  )
  expect_error(
    save_workbook_result(
      data.frame(x = 1),
      "k",
      file.path(f$root, "no.qmd"),
      f$dir
    ),
    class = "dctools_snapshot_input_error"
  )
  expect_error(
    read_workbook_result(file.path(f$dir, "absent.rds"), f$wb),
    class = "dctools_snapshot_input_error"
  )
  dir.create(f$dir, recursive = TRUE)
  other <- file.path(f$dir, "other.rds")
  saveRDS(list(a = 1), other)
  expect_error(
    read_workbook_result(other, f$wb),
    "not a workbook result snapshot",
    class = "dctools_snapshot_input_error"
  )
})

test_that("a parity target composes the snapshot, the rule and check_parity()", {
  f <- snapshot_fixture()
  creatinine_units <- function(d, divisor) {
    d$creat <- d$creat / divisor
    d
  }
  raw <- data.frame(
    patient_id = 1:12,
    creat = seq(88.4, by = 8.84, length.out = 12)
  )
  wb_result <- raw
  wb_result$creat <- raw$creat / 88.4
  path <- save_workbook_result(
    wb_result,
    "creatinine_units",
    f$wb,
    f$dir,
    input = raw
  )
  snap <- read_workbook_result(path, f$wb)
  args <- list(divisor = 88.4)
  expect_s3_class(
    check_parity(
      snap$result,
      apply_rule(creatinine_units, snap$input, args),
      by = "patient_id"
    ),
    "dctools_parity"
  )
  err <- expect_error(
    check_parity(
      snap$result,
      apply_rule(creatinine_units, snap$input, list(divisor = 1)),
      by = "patient_id"
    ),
    class = "dctools_parity_mismatch"
  )
  expect_identical(err$counts$rows_with_differing_values, 12L)
})
