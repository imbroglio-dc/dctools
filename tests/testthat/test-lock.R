# Pure helpers ---------------------------------------------------------------------

lock_arg <- function(
  text,
  config = list(window = list(days = 28L)),
  declared = TRUE,
  ctx = NULL
) {
  if (is.null(ctx)) {
    ctx <- .lock_context(
      config_data = config,
      config_declared = declared,
      commands = c(raw_admissions = "1", creatinine_units_args = "1"),
      functions = list(creatinine_units = list(name = "creatinine_units")),
      globals = list(egfr_cutoff = 60, cutoffs = quote(seq(1, 3))),
      args_targets = list(creatinine_units_args = "creatinine_units")
    )
  }
  .lock_argument(str2lang(text), "x", 1L, ctx)
}

test_that("arguments are classified as literal, reference or unresolved", {
  expect_identical(lock_arg("18")$value, 18)
  expect_identical(lock_arg("-0.5")$value, -0.5)
  expect_identical(lock_arg("'adults'")$value, "adults")
  expect_identical(lock_arg("c(TRUE, FALSE)")$value, c(TRUE, FALSE))
  expect_identical(lock_arg("NULL")$status, "literal")
  expect_identical(lock_arg("NA")$status, "literal")
  # The config is retired as a settings channel: a value read from it is
  # unresolved, with its key and value.
  cfg <- lock_arg("config$window$days")
  expect_identical(
    cfg[c("status", "reason", "config_key", "value")],
    list(
      status = "unresolved",
      reason = "config",
      config_key = "window.days",
      value = 28L
    )
  )
  cfg2 <- lock_arg("config[['window']][['days']]")
  expect_identical(
    cfg2[c("status", "reason")],
    list(status = "unresolved", reason = "config")
  )
  expect_identical(cfg2$value, 28L)
  expect_identical(lock_arg("raw_admissions")$status, "reference")
  expect_null(lock_arg("raw_admissions")$resolved_by)
  expect_identical(lock_arg("list()")$value, list())
  expect_identical(
    lock_arg("list(a = 1, b = list(c = 'x', d = c(TRUE, NA)))")$value,
    list(a = 1, b = list(c = "x", d = c(TRUE, NA)))
  )
  expect_identical(lock_arg("list(a = f(1))")$reason, "expression")
  for (text in c(
    "setdiff(a, b)",
    "18 + 1",
    "y ~ x",
    "function(x) x",
    "c(1, a)",
    "-Inf",
    "Inf"
  )) {
    arg <- lock_arg(text)
    expect_identical(
      arg[c("status", "reason")],
      list(status = "unresolved", reason = "expression"),
      info = text
    )
    expect_identical(arg$expression, .deparse1(str2lang(text)), info = text)
  }
})

test_that("a bare symbol is a target, a project function, a global or unknown", {
  expect_identical(
    lock_arg("creatinine_units_args")[c("status", "resolved_by")],
    list(status = "reference", resolved_by = "creatinine_units")
  )
  expect_identical(lock_arg("creatinine_units")$status, "function")
  global <- lock_arg("egfr_cutoff")
  expect_identical(
    global[c("status", "reason", "assigned", "value")],
    list(status = "unresolved", reason = "global", assigned = "60", value = 60)
  )
  computed <- lock_arg("cutoffs")
  expect_identical(
    computed[c("reason", "assigned")],
    list(reason = "global", assigned = "seq(1, 3)")
  )
  expect_null(computed$value)
  expect_identical(
    lock_arg("pi")[c("status", "reason")],
    list(status = "unresolved", reason = "unknown symbol")
  )
})

test_that("defaults a call leaves to a project function are unresolved", {
  fun <- str2lang(
    "function(d, cutoff = 60, digits = 1L, method = c('a', 'b'), ...) d"
  )
  ctx <- .lock_context(
    functions = list(flag_ckd = list(name = "flag_ckd", expr = fun))
  )
  call <- .lock_call("flag_ckd(raw, 45, method = 'a', extra = 1)", ctx)
  added <- Filter(function(a) is.null(a$position), call$arguments)
  expect_identical(vapply(added, `[[`, "", "name"), "digits")
  expect_identical(
    added[[1]][c("expression", "status", "reason", "value")],
    list(
      expression = "1L",
      status = "unresolved",
      reason = "default not supplied",
      value = 1L
    )
  )
  # A call the formals cannot match is left as written.
  expect_length(
    Filter(
      function(a) is.null(a$position),
      .lock_call(
        "flag_ckd(a, b, c, d, e)",
        .lock_context(
          functions = list(
            flag_ckd = list(expr = str2lang("function(d, cutoff = 1) d"))
          )
        )
      )$arguments
    ),
    0L
  )
})

test_that("apply_rule() is read through to the rule's formals", {
  rule <- str2lang("function(d, divisor, digits = 2, unit) d")
  ctx <- .lock_context(
    commands = c(raw = "1", cu_args = "1"),
    functions = list(
      creatinine_units = list(name = "creatinine_units", expr = rule)
    ),
    args_targets = list(cu_args = "creatinine_units"),
    index = list(
      creatinine_units = list(
        label = "creatinine_units",
        options = list(
          status = "decided",
          `decided-by` = "A",
          `decided-on` = "2026-11-17",
          authority = "analyst"
        ),
        body = "cu_args <- list(divisor = 88.4)"
      )
    )
  )
  call <- .lock_call("dctools::apply_rule(creatinine_units, raw, cu_args)", ctx)
  expect_identical(
    vapply(call$arguments, `[[`, "", "status")[1:3],
    c("function", "reference", "reference")
  )
  added <- Filter(function(a) is.null(a$position), call$arguments)
  expect_identical(vapply(added, `[[`, "", "name"), c("digits", "unit"))
  expect_identical(
    vapply(added, `[[`, "", "reason"),
    c("default not supplied", "setting not supplied")
  )
  literal <- .lock_call(
    "apply_rule(creatinine_units, raw, list(divisor = 1, digits = 2, unit = 'mg'))",
    ctx
  )
  expect_length(Filter(function(a) is.null(a$position), literal$arguments), 0L)
})

test_that("a config key is never guessed", {
  missing <- lock_arg("config$window$hours")
  expect_identical(
    missing[c("status", "reason", "config_key")],
    list(
      status = "unresolved",
      reason = "config",
      config_key = "window.hours"
    )
  )
  expect_false("value" %in% names(missing))
  undeclared <- lock_arg("config$window$days", config = NULL, declared = FALSE)
  expect_identical(undeclared$reason, "config")
  expect_false("value" %in% names(undeclared))
  # A key present with a null value keeps the null.
  null_value <- lock_arg(
    "config$window$days",
    config = list(window = list(days = NULL))
  )
  expect_true("value" %in% names(null_value))
  expect_null(null_value$value)
  expect_identical(lock_arg("settings$window$days")$reason, "expression")
})

test_that("only a call to a function by name is read", {
  expect_identical(.lock_call("build(a, k = 2)")$call, "build")
  expect_identical(.lock_call("stats::glm(y ~ x, data = d)")$call, "stats::glm")
  for (cmd in c(
    "{\n  a + 1\n}",
    "a %>% f()",
    "a + b",
    "if (x) a else b",
    "\"data/raw/x.csv\"",
    "(function(x) x)(a)"
  )) {
    expect_identical(.lock_call(cmd)$call_status, "unsupported", info = cmd)
  }
  empty <- .lock_call("f(a, )")$arguments[[2]]
  expect_identical(
    empty[c("status", "reason")],
    list(status = "unresolved", reason = "empty argument")
  )
})

# End to end on a synthetic targets project ------------------------------------------

skip_lock_fixture <- function() {
  skip_on_cran()
  skip_if_not_installed("targets")
  skip_if_not_installed("callr")
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("yaml")
}

lock_targets_script <- function(min_age = 18) {
  c(
    "library(targets)",
    "build_cohort <- function(...) 1",
    "list(",
    "  tar_target(raw_admissions, 1),",
    "  tar_target(",
    "    cohort,",
    sprintf(
      "    build_cohort(raw_admissions, min_age = %s, window_days = config$window$days,",
      min_age
    ),
    "      exclude = setdiff(1:3, 2), label = 'adults', flags = c(TRUE, FALSE), cut = -0.5)",
    "  ),",
    "  tar_target(model, {",
    "    cohort + 1",
    "  }),",
    "  targets::tar_target(fit, stats::glm(y ~ x, family = binomial(), data = cohort))",
    ")"
  )
}

lock_fixture <- function(env = parent.frame()) {
  proj <- withr::local_tempdir(.local_envir = env)
  writeLines(lock_targets_script(), file.path(proj, "_targets.R"))
  dir.create(file.path(proj, "config"))
  writeLines(
    c("window:", "  days: 28"),
    file.path(proj, "config", "analysis.yml")
  )
  git <- function(...) {
    system2("git", c("-C", proj, ...), stdout = FALSE, stderr = FALSE)
  }
  git("init", "-q")
  git("-c", "user.name=t", "-c", "user.email=t@t", "add", "-A")
  git("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "-m", "init")
  proj
}

lock_links <- function() {
  data.frame(
    decision_id = c(
      "cohort_inclusion",
      "model_form",
      "outcome_model",
      "stale_link",
      "unwired_decision"
    ),
    decision_status = "approved",
    target = c("cohort", "model", "fit", "gone", NA),
    role = "args",
    stringsAsFactors = FALSE
  )
}

entry_of <- function(lock, id) {
  Filter(function(e) identical(e$decision_id, id), lock$entries)[[1]]
}

test_that("the lock records each linked target's call, arguments and location", {
  skip_lock_fixture()
  proj <- lock_fixture()
  lock <- build_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  expect_identical(lock$lock_schema_version, 2L)
  expect_identical(lock$documents, I(character(0)))
  expect_identical(
    vapply(lock$entries, `[[`, "", "decision_id"),
    c(
      "cohort_inclusion",
      "model_form",
      "outcome_model",
      "stale_link",
      "unwired_decision"
    )
  )

  cohort <- entry_of(lock, "cohort_inclusion")
  expect_identical(cohort$location, list(file = "_targets.R", line = 5L))
  expect_identical(cohort$call, "build_cohort")
  args <- cohort$arguments
  expect_identical(
    vapply(args, `[[`, "", "status"),
    c(
      "reference",
      "literal",
      "unresolved",
      "unresolved",
      "literal",
      "literal",
      "literal"
    )
  )
  expect_null(args[[1]]$name)
  expect_identical(
    args[[2]][c("name", "value")],
    list(name = "min_age", value = 18)
  )
  expect_identical(
    args[[3]][c("name", "reason", "config_key", "value")],
    list(
      name = "window_days",
      reason = "config",
      config_key = "window.days",
      value = 28L
    )
  )
  expect_identical(args[[4]]$expression, "setdiff(1:3, 2)")

  expect_identical(entry_of(lock, "model_form")$call_status, "unsupported")
  fit <- entry_of(lock, "outcome_model")
  expect_identical(fit$call, "stats::glm")
  expect_identical(fit$location$line, 13L)
  expect_identical(
    vapply(fit$arguments, `[[`, "", "status"),
    c("unresolved", "unresolved", "reference", "unresolved")
  )
  # binomial() is called without stats::.
  expect_identical(
    fit$arguments[[4]][c("name", "reason")],
    list(name = "binomial()", reason = "unnamespaced")
  )
  expect_identical(
    vapply(cohort$functions, `[[`, "", "name"),
    "build_cohort"
  )
  expect_identical(
    cohort$functions[[1]][c("file", "line")],
    list(file = "_targets.R", line = 2L)
  )
  expect_match(cohort$functions[[1]]$sha256, "^[0-9a-f]{64}$")
  expect_identical(entry_of(lock, "stale_link")$call_status, "missing_target")
  expect_null(entry_of(lock, "unwired_decision")$target)
  expect_identical(entry_of(lock, "unwired_decision")$call_status, "no_target")
})

test_that("regenerating gives identical bytes, and the check passes", {
  skip_lock_fixture()
  proj <- lock_fixture()
  path <- write_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  first <- readBin(path, "raw", file.size(path))
  write_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  expect_identical(readBin(path, "raw", file.size(path)), first)
  expect_true(check_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  ))
  text <- rawToChar(first)
  for (absent in c("dctools_version", "timestamp", "run_id", "\"sha\"")) {
    expect_false(grepl(absent, text, fixed = TRUE), info = absent)
  }
})

test_that("a hand-edited lock fails the regeneration check", {
  skip_lock_fixture()
  proj <- lock_fixture()
  path <- write_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  text <- readLines(path)
  edited <- sub('"value": 18$', '"value": 21', text)
  expect_false(identical(edited, text))
  writeLines(edited, path)
  err <- expect_error(
    check_computation_lock(
      lock_links(),
      config = "config/analysis.yml",
      script = "_targets.R",
      repo = proj
    ),
    class = "dctools_lock_mismatch"
  )
  expect_match(
    conditionMessage(err),
    "cohort_inclusion / cohort / min_age: changed: 21 -> 18",
    fixed = TRUE
  )

  # Same content, different bytes: still a failure.
  write_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  writeLines(c(readLines(path), ""), path)
  expect_error(
    check_computation_lock(
      lock_links(),
      config = "config/analysis.yml",
      script = "_targets.R",
      repo = proj
    ),
    "different bytes",
    class = "dctools_lock_mismatch"
  )
  unlink(path)
  expect_error(
    check_computation_lock(
      lock_links(),
      config = "config/analysis.yml",
      script = "_targets.R",
      repo = proj
    ),
    "no committed lock",
    class = "dctools_lock_mismatch"
  )
})

test_that("a stale lock fails the check after the code changes", {
  skip_lock_fixture()
  proj <- lock_fixture()
  write_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  writeLines(lock_targets_script(min_age = 21), file.path(proj, "_targets.R"))
  expect_error(
    check_computation_lock(
      lock_links(),
      config = "config/analysis.yml",
      script = "_targets.R",
      repo = proj
    ),
    "min_age: changed: 18 -> 21",
    class = "dctools_lock_mismatch"
  )
})

test_that("a changed config value is unresolved: config and changes the lock", {
  skip_lock_fixture()
  proj <- lock_fixture()
  write_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  writeLines(
    c("window:", "  days: 30"),
    file.path(proj, "config", "analysis.yml")
  )
  err <- expect_error(
    check_computation_lock(
      lock_links(),
      config = "config/analysis.yml",
      script = "_targets.R",
      repo = proj
    ),
    class = "dctools_lock_mismatch"
  )
  expect_match(
    conditionMessage(err),
    "cohort_inclusion / cohort / window_days: changed: config$window$days = 28 (config) -> config$window$days = 30 (config)",
    fixed = TRUE
  )
})

test_that("the review table shows a changed argument against the approved baseline", {
  skip_lock_fixture()
  proj <- lock_fixture()
  write_computation_lock(
    lock_links(),
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  system2(
    "git",
    c("-C", proj, "-c", "user.name=t", "-c", "user.email=t@t", "add", "-A"),
    stdout = FALSE
  )
  system2(
    "git",
    c(
      "-C",
      proj,
      "-c",
      "user.name=t",
      "-c",
      "user.email=t@t",
      "commit",
      "-q",
      "-m",
      "lock"
    ),
    stdout = FALSE
  )
  system2("git", c("-C", proj, "tag", "plan-v1"), stdout = FALSE)
  baseline <- read_computation_lock(ref = "plan-v1", repo = proj)

  writeLines(lock_targets_script(min_age = 21), file.path(proj, "_targets.R"))
  links <- lock_links()[lock_links()$decision_id != "model_form", ]
  now <- build_computation_lock(
    links,
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  table <- format_lock_review(now, baseline = baseline)
  expect_identical(table[1], "# Computation lock review")
  expect_identical(
    table[3:5],
    c(
      "## Not in a decision document",
      "",
      "| Decision | Target | Location | Setting | Value or expression | Status | Change |"
    )
  )
  expect_true(
    "| cohort_inclusion | cohort | _targets.R:5 | min_age | 21 | literal | changed: 18 -> 21 |" %in%
      table
  )
  expect_true(
    "| cohort_inclusion | cohort | _targets.R:5 | window_days | config$window$days = 28 (config) | unresolved |  |" %in%
      table
  )
  expect_true(
    "| cohort_inclusion | cohort | _targets.R:5 | exclude | setdiff(1:3, 2) (expression) | unresolved |  |" %in%
      table
  )
  expect_true(
    "| cohort_inclusion | cohort | _targets.R:5 | #1 | raw_admissions | reference |  |" %in%
      table
  )
  expect_true(any(grepl(
    "^\\| model_form \\| model \\| .* \\| removed \\|$",
    table
  )))
  expect_true(
    "| unwired_decision | - | unknown | - |  | no_target |  |" %in% table
  )

  # Without a baseline the change column is empty.
  expect_false(any(grepl("changed|added|removed", format_lock_review(now))))
})

test_that("the review table lists a no-target decision whose role is NA", {
  skip_lock_fixture()
  proj <- lock_fixture()
  links <- lock_links()
  links$role[links$decision_id == "unwired_decision"] <- NA_character_
  lock <- build_computation_lock(
    links,
    config = "config/analysis.yml",
    script = "_targets.R",
    repo = proj
  )
  # The NA role becomes a JSON null; the review table reads the lock through JSON.
  expect_true(
    "| unwired_decision | - | unknown | - |  | no_target |  |" %in%
      format_lock_review(lock)
  )
})
