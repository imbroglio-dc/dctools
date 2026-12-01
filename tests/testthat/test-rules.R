creatinine_units <- function(d, divisor) {
  d$creat <- d$creat / divisor
  d
}

test_that("apply_rule() calls the rule with every setting supplied", {
  d <- data.frame(creat = c(88.4, 176.8))
  expect_identical(
    apply_rule(creatinine_units, d, list(divisor = 88.4))$creat,
    c(1, 2)
  )
  no_settings <- function(d) nrow(d)
  expect_identical(apply_rule(no_settings, d, list()), 2L)
  dots <- function(d, k, ...) k
  expect_identical(apply_rule(dots, d, list(k = 3)), 3)
})

test_that("a default never governs: changing it leaves the result unchanged", {
  d <- data.frame(creat = 88.4)
  with_default <- function(d, divisor = 88.4) creatinine_units(d, divisor)
  edited_default <- function(d, divisor = 1) creatinine_units(d, divisor)
  args <- list(divisor = 88.4)
  expect_identical(
    apply_rule(with_default, d, args),
    apply_rule(edited_default, d, args)
  )
})

test_that("a setting missing from args is an error, default or not", {
  d <- data.frame(creat = 88.4)
  with_default <- function(d, divisor = 88.4, digits = 2) d
  err <- expect_error(
    apply_rule(with_default, d, list(divisor = 88.4)),
    class = "dctools_rule_args_error"
  )
  expect_s3_class(err, "dctools_rule_error")
  expect_match(
    conditionMessage(err),
    "args does not supply digits",
    fixed = TRUE
  )
  expect_error(
    apply_rule(creatinine_units, d, list()),
    "does not supply divisor",
    class = "dctools_rule_args_error"
  )
})

test_that("args must name formals of the rule, once each", {
  d <- data.frame(creat = 88.4)
  expect_error(
    apply_rule(creatinine_units, d, list(divisor = 1, digits = 2)),
    "not formals of the rule: digits",
    class = "dctools_rule_args_error"
  )
  expect_error(
    apply_rule(creatinine_units, d, list(88.4)),
    "must be named",
    class = "dctools_rule_args_error"
  )
  expect_error(
    apply_rule(creatinine_units, d, list(divisor = 1, divisor = 2)),
    "twice: divisor",
    class = "dctools_rule_args_error"
  )
  expect_error(
    apply_rule(creatinine_units, d, c(divisor = 88.4)),
    "must be a list",
    class = "dctools_rule_args_error"
  )
  expect_error(
    apply_rule(creatinine_units, d, list(d = 1, divisor = 1)),
    "not formals of the rule: d",
    class = "dctools_rule_args_error"
  )
  # A value never appears in an args error.
  err <- expect_error(apply_rule(
    creatinine_units,
    d,
    list(divisor = 1234.5, extra = 9876.5)
  ))
  expect_false(grepl("1234|9876", conditionMessage(err)))
})

test_that("fn must be a function object", {
  d <- data.frame(creat = 88.4)
  expect_error(
    apply_rule("creatinine_units", d, list(divisor = 1)),
    "not a name or string",
    class = "dctools_rule_fn_error"
  )
  expect_error(
    apply_rule(function(...) 1, d, list()),
    "first, named formal",
    class = "dctools_rule_fn_error"
  )
  expect_error(
    apply_rule(function() 1, d, list()),
    "first, named formal",
    class = "dctools_rule_fn_error"
  )
})

test_that("an error inside a rule carries no data value", {
  d <- data.frame(patient_id = c(9001.25, 9002.75), creat = c(4711.5, 4712.5))
  broken <- function(d, divisor) {
    d$creat + "a"
  }
  failing <- function(d, divisor) {
    stop(structure(
      class = c("rule_failed", "error", "condition"),
      list(message = "rule failed", call = sys.call())
    ))
  }
  stopping <- function(d, divisor) stop("rule failed")
  # The problem apply_rule() solves: do.call() inlines the data into the call.
  plain <- tryCatch(do.call(stopping, list(d, 1)), error = function(e) e)
  expect_true(grepl(
    "4711.5",
    paste(format(conditionCall(plain)), collapse = " "),
    fixed = TRUE
  ))

  for (rule in list(broken, stopping, failing)) {
    err <- tryCatch(
      apply_rule(rule, d, list(divisor = 1)),
      error = function(e) e
    )
    expect_null(conditionCall(err))
    printed <- paste(
      c(conditionMessage(err), utils::capture.output(print(err))),
      collapse = "\n"
    )
    expect_false(grepl("4711|4712|9001|9002", printed), info = printed)
  }
  err <- expect_error(
    apply_rule(failing, d, list(divisor = 1)),
    class = "rule_failed"
  )
  expect_identical(conditionMessage(err), "rule failed")
})
