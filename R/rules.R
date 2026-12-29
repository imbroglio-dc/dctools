# Applying a decided rule -----------------------------------------------------------
#
# apply_rule() calls a rule function with every setting supplied, so no default
# decides anything, and without the data in the call. Spec: biostat-support
# docs/superpowers/specs/2026-11-24-decided-settings-design.md, section 3.4.

.rule_error <- function(message, class) {
  stop(structure(
    class = c(class, "dctools_rule_error", "error", "condition"),
    list(message = message, call = NULL)
  ))
}

#' Apply a decided rule to data
#'
#' Calls `fn(data, <each setting in args>)` with every setting supplied, so
#' that no default in `fn` governs a decided rule.
#'
#' * `fn` must be a function object, not a name.
#' * `args` must be a list whose names are unique and each name a formal of
#'   `fn` other than the first.
#' * Every formal of `fn` other than the first (the data) and `...` must be
#'   supplied by `args`, whether or not it has a default.
#'
#' The call is built from symbols (`fn(data, divisor = args$divisor)`), not
#' from inlined values, so an error's call never carries the data. An error
#' raised inside `fn` is re-raised with its class and message and with its
#' call dropped.
#'
#' @param fn The rule function.
#' @param data The data, passed as `fn`'s first argument.
#' @param args The settings, typically from [read_decision_args()].
#' @return The value of `fn`.
#' @section Errors: a bad `fn` or `args` is an error of class
#'   `dctools_rule_error` and `dctools_rule_fn_error` or
#'   `dctools_rule_args_error`; the message names formals, never values.
#' @seealso [read_decision_args()].
#' @examples
#' creatinine_units <- function(d, divisor) {
#'   d$creat <- d$creat / divisor
#'   d
#' }
#' apply_rule(creatinine_units, data.frame(creat = 88.4), list(divisor = 88.4))
#' @export
apply_rule <- function(fn, data, args) {
  if (!is.function(fn)) {
    .rule_error(
      "fn must be a function object, not a name or string",
      "dctools_rule_fn_error"
    )
  }
  formals_fn <- names(formals(base::args(fn)))
  if (!length(formals_fn) || identical(formals_fn[1], "...")) {
    .rule_error(
      "fn must take the data as its first, named formal",
      "dctools_rule_fn_error"
    )
  }
  if (!is.list(args) || is.data.frame(args)) {
    .rule_error("args must be a list of settings", "dctools_rule_args_error")
  }
  settings <- setdiff(formals_fn[-1], "...")
  nms <- names(args)
  if (length(args) && (is.null(nms) || any(!nzchar(nms)))) {
    .rule_error(
      "every setting in args must be named",
      "dctools_rule_args_error"
    )
  }
  if (anyDuplicated(nms)) {
    .rule_error(
      paste0(
        "args names a setting twice: ",
        paste(unique(nms[duplicated(nms)]), collapse = ", ")
      ),
      "dctools_rule_args_error"
    )
  }
  unknown <- setdiff(nms, settings)
  if (length(unknown)) {
    .rule_error(
      paste0(
        "args names settings that are not formals of the rule: ",
        paste(unknown, collapse = ", ")
      ),
      "dctools_rule_args_error"
    )
  }
  missing <- setdiff(settings, nms)
  if (length(missing)) {
    .rule_error(
      paste0(
        "args does not supply ",
        paste(missing, collapse = ", "),
        "; every setting of a decided rule is supplied, defaults included"
      ),
      "dctools_rule_args_error"
    )
  }
  call <- as.call(c(
    list(as.name("fn"), as.name("data")),
    stats::setNames(
      lapply(nms, function(nm) call("[[", as.name("args"), nm)),
      nms
    )
  ))
  env <- new.env(parent = baseenv())
  env$fn <- fn
  env$data <- data
  env$args <- args
  tryCatch(
    eval(call, env),
    error = function(e) {
      e$call <- NULL
      stop(e)
    }
  )
}
