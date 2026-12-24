# Parity between a workbook result and a rule function's result -------------------
#
# check_parity() is the last line of each decided decision-workbook section: it
# compares the workbook's inline result with the rule function's output on the
# same data. Its output (printed or raised) carries only column names and
# counts masked below `threshold`, never values or keys.

# Also a dctools_safe_error, so that under capture_target_debug() the runner
# prints its code and its counts (masked there by mask_below).
.parity_error <- function(message, class, counts = list()) {
  code <- if (identical(class, "dctools_parity_mismatch")) {
    "parity_mismatch"
  } else {
    "parity_input"
  }
  stop(structure(
    class = c(
      class,
      "dctools_parity_error",
      "dctools_safe_error",
      "error",
      "condition"
    ),
    list(
      message = message,
      call = NULL,
      code = code,
      counts = lapply(counts, as.integer),
      context = NULL,
      debug = NULL
    )
  ))
}

# A count as shown: 1 to threshold - 1 masked as "<threshold".
.parity_mask <- function(n, threshold) {
  n <- as.integer(n)
  if (n > 0L && n < threshold) paste0("<", threshold) else as.character(n)
}

# One string per row identifying its key; a separator no ordinary value holds.
.parity_keys <- function(d, by) {
  do.call(
    paste,
    c(lapply(d[by], function(x) as.character(x)), sep = "\u001f")
  )
}

# The comparable kind of a column: numbers compare as numbers whether integer or
# double; any other class must match exactly.
.parity_kind <- function(x) {
  if (is.numeric(x) && !is.object(x)) {
    "numeric"
  } else {
    paste(class(x), collapse = "/")
  }
}

# TRUE where x[i] and y[i] differ. NA equals NA; doubles compare with a
# relative tolerance.
.parity_differs <- function(x, y, tolerance) {
  if (is.factor(x)) {
    x <- as.character(x)
    y <- as.character(y)
  }
  if (is.list(x)) {
    return(
      !vapply(
        seq_along(x),
        function(i) identical(x[[i]], y[[i]]),
        logical(1)
      )
    )
  }
  na_x <- is.na(x)
  na_y <- is.na(y)
  out <- na_x != na_y
  both <- !na_x & !na_y
  if (is.double(x) || is.double(y)) {
    a <- as.double(unclass(x))[both]
    b <- as.double(unclass(y))[both]
    out[both] <- abs(a - b) > tolerance * pmax(abs(a), abs(b), 1)
  } else {
    out[both] <- x[both] != y[both]
  }
  out
}

#' Check that a workbook result and a rule function's result agree
#'
#' Compares two data frames, the decision workbook's inline result and the
#' rule function's output on the same data, row by row on the key columns
#' `by` and column by column. Rows are matched by key, so row order does not
#' matter; column order does not matter either.
#'
#' Two results agree when:
#' * both have the same columns (or both have every column in `cols`);
#' * each compared column has the same kind in both: numbers (integer or
#'   double) are one kind, and any other class must be the same;
#' * both have the same set of keys, each key once and none missing;
#' * every compared value agrees: `NA` equals `NA`, factors compare by label,
#'   doubles agree within a relative `tolerance`, list columns must be
#'   [identical()].
#'
#' Nothing printed or raised holds a value or a key: only column names and
#' counts, with counts from 1 to `threshold - 1` shown as `"<threshold"`.
#' On a failure no total row count is shown, so a masked count cannot be
#' recovered by subtraction.
#'
#' @param workbook The workbook's result, a data frame.
#' @param rule The rule function's result, a data frame (typically from
#'   [apply_rule()]).
#' @param by Character vector of key columns, present in both.
#' @param cols Columns to compare besides `by`. `NULL` (the default) compares
#'   every column and requires both to have the same columns.
#' @param tolerance Relative tolerance for doubles (default
#'   `sqrt(.Machine$double.eps)`).
#' @param threshold Counts from 1 to `threshold - 1` are masked (default 11).
#' @return An object of class `dctools_parity`, a list with `by`, `cols`,
#'   `n_rows` and `threshold`, returned visibly so that a parity line at the
#'   end of a chunk prints one line saying the two agree, with the row count
#'   masked.
#' @section Errors: a disagreement is an error of class
#'   `dctools_parity_mismatch` whose message lists each kind of difference
#'   with its masked count. Bad arguments, and keys that are missing or
#'   repeated, are errors of class `dctools_parity_input_error`. Both are also
#'   `dctools_parity_error` and `dctools_safe_error` (see [abort_safe()]):
#'   `code` is `"parity_mismatch"` or `"parity_input"` and `counts` holds the
#'   unmasked integer counts, which [run_targets_safe()] prints masked by its
#'   `mask_below`, so a parity target fails with a readable, safe status.
#' @seealso [apply_rule()], [read_decision_args()], [read_workbook_result()].
#' @examples
#' creatinine_units <- function(d, divisor) {
#'   d$creat <- d$creat / divisor
#'   d
#' }
#' raw <- data.frame(patient_id = 1:12, creat = seq(88.4, by = 8.84, length.out = 12))
#' workbook_result <- raw
#' workbook_result$creat <- raw$creat / 88.4
#' check_parity(
#'   workbook_result,
#'   apply_rule(creatinine_units, raw, list(divisor = 88.4)),
#'   by = "patient_id"
#' )
#' @export
check_parity <- function(
  workbook,
  rule,
  by,
  cols = NULL,
  tolerance = sqrt(.Machine$double.eps),
  threshold = 11
) {
  if (!is.data.frame(workbook) || !is.data.frame(rule)) {
    .parity_error(
      "workbook and rule must both be data frames",
      "dctools_parity_input_error"
    )
  }
  if (!is.character(by) || !length(by) || anyNA(by) || anyDuplicated(by)) {
    .parity_error(
      "by must name one or more key columns, once each",
      "dctools_parity_input_error"
    )
  }
  if (
    !is.numeric(threshold) ||
      length(threshold) != 1L ||
      is.na(threshold) ||
      threshold < 1
  ) {
    .parity_error(
      "threshold must be one number of at least 1",
      "dctools_parity_input_error"
    )
  }
  if (
    !is.numeric(tolerance) ||
      length(tolerance) != 1L ||
      is.na(tolerance) ||
      tolerance < 0
  ) {
    .parity_error(
      "tolerance must be one non-negative number",
      "dctools_parity_input_error"
    )
  }
  for (side in c("workbook", "rule")) {
    d <- if (side == "workbook") workbook else rule
    absent <- setdiff(by, names(d))
    if (length(absent)) {
      .parity_error(
        paste0(
          "the ",
          side,
          " result lacks the key column(s): ",
          paste(absent, collapse = ", ")
        ),
        "dctools_parity_input_error"
      )
    }
    if (anyDuplicated(names(d))) {
      .parity_error(
        paste0("the ", side, " result has repeated column names"),
        "dctools_parity_input_error"
      )
    }
  }
  mask <- function(n) .parity_mask(n, threshold)

  problems <- character(0)
  counts <- list()

  # Columns.
  if (is.null(cols)) {
    only_wb <- setdiff(names(workbook), names(rule))
    only_rule <- setdiff(names(rule), names(workbook))
    if (length(only_wb)) {
      problems <- c(
        problems,
        paste0(
          "columns only in the workbook: ",
          paste(only_wb, collapse = ", ")
        )
      )
    }
    if (length(only_rule)) {
      problems <- c(
        problems,
        paste0("columns only in the rule: ", paste(only_rule, collapse = ", "))
      )
    }
    cols <- setdiff(intersect(names(workbook), names(rule)), by)
  } else {
    if (!is.character(cols) || anyNA(cols) || anyDuplicated(cols)) {
      .parity_error(
        "cols must name columns, once each",
        "dctools_parity_input_error"
      )
    }
    cols <- setdiff(cols, by)
    for (side in c("workbook", "rule")) {
      absent <- setdiff(cols, names(if (side == "workbook") workbook else rule))
      if (length(absent)) {
        problems <- c(
          problems,
          paste0(
            "columns missing from the ",
            side,
            ": ",
            paste(absent, collapse = ", ")
          )
        )
      }
    }
    cols <- intersect(cols, intersect(names(workbook), names(rule)))
  }
  kind_differs <- cols[
    vapply(workbook[cols], .parity_kind, character(1)) !=
      vapply(rule[cols], .parity_kind, character(1))
  ]
  if (length(kind_differs)) {
    problems <- c(
      problems,
      paste0("column types differ: ", paste(kind_differs, collapse = ", "))
    )
  }
  cols <- setdiff(cols, kind_differs)

  # Keys: never missing, never repeated. These stop at once.
  key_wb <- .parity_keys(workbook, by)
  key_rule <- .parity_keys(rule, by)
  for (side in c("workbook", "rule")) {
    d <- if (side == "workbook") workbook else rule
    k <- if (side == "workbook") key_wb else key_rule
    n_na <- sum(!stats::complete.cases(d[by]))
    n_dup <- sum(duplicated(k) | duplicated(k, fromLast = TRUE))
    if (n_na || n_dup) {
      .parity_error(
        paste0(
          "the ",
          side,
          " result's keys (",
          paste(by, collapse = ", "),
          ") must be present and unique: rows with a missing key ",
          mask(n_na),
          ", rows with a repeated key ",
          mask(n_dup)
        ),
        "dctools_parity_input_error",
        counts = list(missing_key = n_na, repeated_key = n_dup)
      )
    }
  }

  # Rows.
  n_only_wb <- sum(!key_wb %in% key_rule)
  n_only_rule <- sum(!key_rule %in% key_wb)
  if (n_only_wb) {
    counts$rows_only_in_workbook <- n_only_wb
    problems <- c(
      problems,
      paste0("rows only in the workbook: ", mask(n_only_wb))
    )
  }
  if (n_only_rule) {
    counts$rows_only_in_rule <- n_only_rule
    problems <- c(
      problems,
      paste0("rows only in the rule: ", mask(n_only_rule))
    )
  }

  # Values, on the keys both have.
  common <- intersect(key_wb, key_rule)
  i_wb <- match(common, key_wb)
  i_rule <- match(common, key_rule)
  any_diff <- logical(length(common))
  per_col <- character(0)
  for (col in cols) {
    differs <- .parity_differs(
      workbook[[col]][i_wb],
      rule[[col]][i_rule],
      tolerance
    )
    if (any(differs)) {
      per_col[col] <- mask(sum(differs))
      any_diff <- any_diff | differs
    }
  }
  if (any(any_diff)) {
    counts$rows_with_differing_values <- sum(any_diff)
    problems <- c(
      problems,
      paste0(
        "rows with a differing value: ",
        mask(sum(any_diff)),
        " (",
        paste0(names(per_col), " ", per_col, collapse = ", "),
        ")"
      )
    )
  }

  if (length(problems)) {
    .parity_error(
      paste0(
        "parity fails: the workbook and the rule differ (by ",
        paste(by, collapse = ", "),
        ")\n",
        paste0("* ", problems, collapse = "\n")
      ),
      "dctools_parity_mismatch",
      counts = counts
    )
  }

  structure(
    list(
      by = by,
      cols = cols,
      n_rows = length(common),
      threshold = threshold
    ),
    class = "dctools_parity"
  )
}

#' @export
print.dctools_parity <- function(x, ...) {
  cat(
    "Parity: the workbook and the rule agree on ",
    .parity_mask(x$n_rows, x$threshold),
    " rows and ",
    length(x$cols),
    " compared columns (by ",
    paste(x$by, collapse = ", "),
    ").\n",
    sep = ""
  )
  invisible(x)
}
