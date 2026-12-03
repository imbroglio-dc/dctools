parity_fixture <- function(n = 20) {
  data.frame(
    patient_id = sprintf("P%03d", seq_len(n)),
    creat = seq(0.5, by = 0.1, length.out = n),
    aki = rep(c(0L, 1L), length.out = n),
    sex = factor(rep(c("F", "M"), length.out = n)),
    stringsAsFactors = FALSE
  )
}

test_that("identical results agree and print a masked row count", {
  d <- parity_fixture()
  res <- check_parity(d, d, by = "patient_id")
  expect_s3_class(res, "dctools_parity")
  expect_identical(res$n_rows, 20L)
  expect_setequal(res$cols, c("creat", "aki", "sex"))
  expect_output(print(res), "agree on 20 rows and 3 compared columns")
  small <- check_parity(d[1:3, ], d[1:3, ], by = "patient_id")
  expect_output(print(small), "agree on <11 rows", fixed = TRUE)
  expect_output(
    print(check_parity(d[1:3, ], d[1:3, ], by = "patient_id", threshold = 3)),
    "agree on 3 rows"
  )
})

test_that("row and column order do not matter", {
  d <- parity_fixture()
  shuffled <- d[rev(seq_len(nrow(d))), rev(names(d))]
  expect_s3_class(
    check_parity(d, shuffled, by = "patient_id"),
    "dctools_parity"
  )
})

test_that("integer and double compare as numbers; doubles within tolerance", {
  d <- parity_fixture()
  r <- d
  r$aki <- as.double(r$aki)
  r$creat <- r$creat + 1e-12
  expect_s3_class(check_parity(d, r, by = "patient_id"), "dctools_parity")
  r$creat[1] <- r$creat[1] + 1e-3
  expect_error(
    check_parity(d, r, by = "patient_id"),
    class = "dctools_parity_mismatch"
  )
  expect_s3_class(
    check_parity(d, r, by = "patient_id", tolerance = 1e-2),
    "dctools_parity"
  )
})

test_that("NA equals NA, but NA against a value differs", {
  d <- parity_fixture()
  d$creat[2] <- NA
  expect_s3_class(check_parity(d, d, by = "patient_id"), "dctools_parity")
  r <- d
  r$creat[2] <- 1
  err <- expect_error(
    check_parity(d, r, by = "patient_id"),
    class = "dctools_parity_mismatch"
  )
  expect_identical(err$counts$rows_with_differing_values, 1L)
  expect_identical(err$code, "parity_mismatch")
  expect_s3_class(err, "dctools_safe_error")
})

test_that("a mismatch reports masked counts per column, never values or keys", {
  d <- parity_fixture(30)
  r <- d
  r$creat[1:12] <- r$creat[1:12] * 2 # 12 rows: shown
  r$aki[3] <- 1L - r$aki[3] # 1 row: masked
  err <- expect_error(
    check_parity(d, r, by = "patient_id"),
    class = "dctools_parity_mismatch"
  )
  expect_s3_class(err, "dctools_parity_error")
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "rows with a differing value: 12 (creat 12, aki <11)",
    fixed = TRUE
  )
  expect_identical(err$counts, list(rows_with_differing_values = 12L))
  expect_false(grepl("P0", msg))
  expect_false(grepl(format(d$creat[1]), msg, fixed = TRUE))
  expect_null(conditionCall(err))
})

test_that("rows in one result only are counted, masked", {
  d <- parity_fixture(30)
  err <- expect_error(
    check_parity(d, d[-(1:2), ], by = "patient_id"),
    class = "dctools_parity_mismatch"
  )
  expect_match(
    conditionMessage(err),
    "rows only in the workbook: <11",
    fixed = TRUE
  )
  expect_false(grepl("rows only in the rule", conditionMessage(err)))
  err <- expect_error(
    check_parity(d[-(1:15), ], d, by = "patient_id"),
    class = "dctools_parity_mismatch"
  )
  expect_match(conditionMessage(err), "rows only in the rule: 15", fixed = TRUE)
})

test_that("columns in one result only, and type differences, are named", {
  d <- parity_fixture()
  r <- d
  r$extra <- 1
  r$sex <- as.character(r$sex)
  err <- expect_error(
    check_parity(d, r, by = "patient_id"),
    class = "dctools_parity_mismatch"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "columns only in the rule: extra", fixed = TRUE)
  expect_match(msg, "column types differ: sex", fixed = TRUE)
  # cols restricts the comparison and ignores extra columns
  expect_s3_class(
    check_parity(d, r, by = "patient_id", cols = c("creat", "aki")),
    "dctools_parity"
  )
  err <- expect_error(
    check_parity(d, r, by = "patient_id", cols = c("creat", "missing_col")),
    class = "dctools_parity_mismatch"
  )
  expect_match(
    conditionMessage(err),
    "columns missing from the workbook: missing_col",
    fixed = TRUE
  )
})

test_that("factors compare by label, list columns by identical()", {
  d <- parity_fixture()
  r <- d
  r$sex <- factor(as.character(d$sex), levels = c("M", "F"))
  expect_s3_class(check_parity(d, r, by = "patient_id"), "dctools_parity")
  d$codes <- I(lapply(seq_len(nrow(d)), function(i) c(i, i)))
  r <- d
  expect_s3_class(check_parity(d, r, by = "patient_id"), "dctools_parity")
  r$codes[[4]] <- c(4, 5)
  expect_error(
    check_parity(d, r, by = "patient_id"),
    "codes <11",
    class = "dctools_parity_mismatch"
  )
})

test_that("compound keys work; missing or repeated keys stop", {
  d <- expand.grid(
    patient_id = sprintf("P%02d", 1:5),
    assay = c("IL6", "IL8"),
    stringsAsFactors = FALSE
  )
  d$npx <- seq_len(nrow(d)) / 3
  expect_s3_class(
    check_parity(d, d[nrow(d):1, ], by = c("patient_id", "assay")),
    "dctools_parity"
  )
  err <- expect_error(
    check_parity(d, d, by = "patient_id"),
    class = "dctools_parity_input_error"
  )
  expect_match(
    conditionMessage(err),
    "rows with a repeated key <11",
    fixed = TRUE
  )
  d$patient_id[1] <- NA
  err <- expect_error(
    check_parity(d, d, by = c("patient_id", "assay")),
    class = "dctools_parity_input_error"
  )
  expect_match(
    conditionMessage(err),
    "rows with a missing key <11",
    fixed = TRUE
  )
})

test_that("bad arguments are input errors", {
  d <- parity_fixture()
  expect_error(
    check_parity(d, as.list(d), by = "patient_id"),
    class = "dctools_parity_input_error"
  )
  expect_error(
    check_parity(d, d, by = character()),
    class = "dctools_parity_input_error"
  )
  expect_error(
    check_parity(d, d, by = "nope"),
    "lacks the key column",
    class = "dctools_parity_input_error"
  )
  expect_error(
    check_parity(d, d, by = "patient_id", threshold = NA),
    class = "dctools_parity_input_error"
  )
  expect_error(
    check_parity(d, d, by = "patient_id", tolerance = -1),
    class = "dctools_parity_input_error"
  )
})

test_that("works with apply_rule() as the skill's parity line uses it", {
  raw <- parity_fixture()
  creatinine_units <- function(d, divisor) {
    d$creat <- d$creat / divisor
    d
  }
  args <- list(divisor = 88.4)
  workbook_result <- raw
  workbook_result$creat <- raw$creat / args$divisor
  expect_s3_class(
    check_parity(
      workbook_result,
      apply_rule(creatinine_units, raw, args),
      by = "patient_id"
    ),
    "dctools_parity"
  )
})
