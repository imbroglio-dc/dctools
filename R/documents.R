# Decision documents --------------------------------------------------------------
#
# Decision chunks are read from the source of the decision documents (a
# workbook, docs/sap/sap.qmd), never from a render: the chunk options carry
# the decision's status and who decided, and the body is one assignment of a
# literal list of settings. Nothing in a document is run. Spec: biostat-support
# docs/superpowers/specs/2026-11-24-decided-settings-design.md, sections 3.1-3.4
# and 3.7.

.decision_kinds <- c("decision", "check", "open")
# Retired in 0.3.0: pinned counts are outputs, not decisions (spec section 9).
.retired_counts_problem <- paste0(
  "kind: counts is retired (dctools 0.3.0): pinned counts are outputs; ",
  "use count targets and parity targets, or a kind: check chunk for a count ",
  "that comes from outside the data"
)
.decision_statuses <- c("open", "proposed", "decided")
# Options that make a chunk a decision chunk (a chunk with none of them is
# ordinary code and is ignored).
.decision_options <- c(
  "kind",
  "status",
  "rule",
  "decided-by",
  "decided-on",
  "authority"
)

.decision_error <- function(message, class) {
  stop(structure(
    class = c(class, "dctools_decision_error", "error", "condition"),
    list(message = message, call = NULL)
  ))
}

# Chunk parser ----------------------------------------------------------------------

# Every R code chunk in a .qmd/.Rmd source, in order: its label (the `#| label:`
# option, else the first bare word of the `{r ...}` header), its options
# (YAML from the leading `#|` lines, or NULL with `option_error` when they do
# not parse), its body text and line numbers. Fenced blocks that are not R
# chunks (including a verbatim ```` block that shows a chunk) are skipped.
.parse_chunks <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  chunks <- list()
  section <- NA_character_
  anchor <- NA_character_
  i <- 1L
  n <- length(lines)
  while (i <= n) {
    m <- regmatches(lines[i], regexec("^\\s*(`{3,})\\s*(.*)$", lines[i]))[[1]]
    if (!length(m)) {
      h <- .parse_heading(lines[i])
      if (!is.null(h)) {
        section <- h$section
        anchor <- h$anchor
      }
      i <- i + 1L
      next
    }
    fence <- m[2]
    info <- trimws(m[3])
    close_pattern <- paste0("^\\s*`{", nchar(fence), ",}\\s*$")
    j <- i + 1L
    while (j <= n && !grepl(close_pattern, lines[j])) {
      j <- j + 1L
    }
    if (grepl("^\\{r[ ,}]", info)) {
      chunk <- .chunk_record(info, lines, i, j, n)
      chunk$section <- section
      chunk$anchor <- anchor
      chunks <- c(chunks, list(chunk))
    }
    i <- j + 1L
  }
  chunks
}

# An ATX heading's text and anchor: the explicit `{#id}` if it has one,
# otherwise the identifier Pandoc derives (lowercase; characters other than
# letters, digits, `_`, `-` and `.` dropped; spaces to hyphens; everything
# before the first letter dropped; "section" if nothing is left).
.parse_heading <- function(line) {
  m <- regmatches(
    line,
    regexec("^#{1,6}\\s+(.*?)\\s*#*\\s*$", line, perl = TRUE)
  )[[1]]
  if (!length(m)) {
    return(NULL)
  }
  text <- m[2]
  attrs <- regmatches(text, regexec("\\s*\\{([^}]*)\\}\\s*$", text))[[1]]
  id <- NA_character_
  if (length(attrs)) {
    text <- sub("\\s*\\{[^}]*\\}\\s*$", "", text)
    explicit <- regmatches(attrs[2], regexec("#([A-Za-z0-9_:.-]+)", attrs[2]))[[
      1
    ]]
    if (length(explicit)) id <- explicit[2]
  }
  if (is.na(id)) {
    id <- gsub("[^a-z0-9_. -]", "", tolower(text))
    id <- gsub("\\s+", "-", trimws(id))
    id <- sub("^[^a-z]+", "", id)
    if (!nzchar(id)) id <- "section"
  }
  list(section = text, anchor = id)
}

.chunk_record <- function(info, lines, start, end, n) {
  inner <- if (end - start > 1L) {
    seq.int(start + 1L, min(end, n + 1L) - 1L)
  } else {
    integer(0)
  }
  is_opt <- grepl("^\\s*#\\|", lines[inner])
  n_opt <- if (length(is_opt) && is_opt[1]) {
    if (all(is_opt)) length(is_opt) else which(!is_opt)[1] - 1L
  } else {
    0L
  }
  opt_lines <- inner[seq_len(n_opt)]
  body_lines <- inner[setdiff(seq_along(inner), seq_len(n_opt))]
  opt_text <- sub("^\\s*#\\|\\s?", "", lines[opt_lines])
  options <- list()
  option_error <- NULL
  if (length(opt_text)) {
    parsed <- tryCatch(
      yaml::yaml.load(paste(opt_text, collapse = "\n")),
      error = function(e) structure(list(), class = "dctools_yaml_error")
    )
    if (
      inherits(parsed, "dctools_yaml_error") ||
        (!is.null(parsed) && !is.list(parsed))
    ) {
      option_error <- "the #| options are not valid YAML"
    } else if (!is.null(parsed)) {
      options <- parsed
    }
  }
  header <- sub("^\\{r[ ,]*", "", sub("\\}\\s*$", "", info))
  header_label <- regmatches(header, regexpr("^[A-Za-z0-9_.-]+", header))
  # When the options are not valid YAML, the label line is still read, so
  # the chunk can be named in the error.
  label_line <- regmatches(
    opt_text,
    regexpr("^label:\\s*[\"']?[A-Za-z0-9_.-]+", opt_text)
  )
  label <- if (is.character(options$label) && length(options$label) == 1L) {
    options$label
  } else if (!is.null(option_error) && length(label_line)) {
    gsub("^label:\\s*[\"']?", "", label_line[1])
  } else if (
    length(header_label) &&
      !grepl("=", strsplit(header, ",")[[1]][1], fixed = TRUE)
  ) {
    header_label
  } else {
    NA_character_
  }
  list(
    label = label,
    options = options,
    option_error = option_error,
    line = start,
    body = lines[body_lines],
    body_line = if (length(body_lines)) body_lines[1] else end
  )
}

.is_decision_chunk <- function(chunk) {
  !is.null(chunk$option_error) ||
    any(.decision_options %in% names(chunk$options))
}

# Literal lists ---------------------------------------------------------------------

.not_literal <- function(reason) {
  structure(list(), class = "dctools_not_literal", reason = reason)
}

# Why an expression is not literal, naming what it is but never a value.
.not_literal_reason <- function(expr) {
  if (is.name(expr)) {
    return(paste0("the symbol `", as.character(expr), "`"))
  }
  if (is.call(expr)) {
    head <- expr[[1]]
    fn <- if (is.name(head)) as.character(head) else .deparse1(head)
    return(paste0("a call to `", fn, "`"))
  }
  "a non-literal constant"
}

# The value of a literal list expression: `list()` of literals (as the lock
# defines them) or of literal lists, nested, either all named or all unnamed,
# with no repeated name. Anything else gives a "not literal" sentinel whose
# `reason` attribute says what was found.
.literal_list <- function(expr) {
  if (!is.call(expr) || !identical(expr[[1]], as.name("list"))) {
    return(.not_literal(.not_literal_reason(expr)))
  }
  parts <- as.list(expr)[-1]
  nms <- names(parts)
  if (!is.null(nms) && !all(nzchar(nms))) {
    return(.not_literal("a list with some elements unnamed"))
  }
  if (!is.null(nms) && anyDuplicated(nms)) {
    return(.not_literal(paste0(
      "a list with the name `",
      nms[anyDuplicated(nms)],
      "` twice"
    )))
  }
  out <- vector("list", length(parts))
  for (k in seq_along(parts)) {
    part <- parts[[k]]
    value <- if (is.call(part) && identical(part[[1]], as.name("list"))) {
      .literal_list(part)
    } else {
      .literal_value(part)
    }
    if (inherits(value, "dctools_not_literal")) {
      reason <- attr(value, "reason")
      return(.not_literal(
        if (is.null(reason)) .not_literal_reason(part) else reason
      ))
    }
    out[k] <- list(value)
  }
  names(out) <- nms
  out
}

# The chunk body as one assignment of a literal list: list(value =, symbol =)
# or list(error = <reason>).
.chunk_body_value <- function(chunk) {
  exprs <- tryCatch(
    parse(text = chunk$body, keep.source = FALSE),
    error = function(e) NULL
  )
  if (is.null(exprs)) {
    return(list(error = "the body does not parse"))
  }
  if (length(exprs) != 1L) {
    return(list(
      error = sprintf(
        "the body has %d expressions, not one assignment",
        length(exprs)
      )
    ))
  }
  expr <- exprs[[1]]
  if (
    !is.call(expr) ||
      !(identical(expr[[1]], as.name("<-")) ||
        identical(expr[[1]], as.name("="))) ||
      !is.name(expr[[2]])
  ) {
    return(list(error = "the body is not an assignment to a name"))
  }
  value <- .literal_list(expr[[3]])
  if (inherits(value, "dctools_not_literal")) {
    return(list(
      error = paste0(
        "the assigned value is not a literal list: it contains ",
        attr(value, "reason")
      )
    ))
  }
  list(value = value, symbol = as.character(expr[[2]]))
}

# Validation ------------------------------------------------------------------------

.opt_string <- function(options, name) {
  v <- options[[name]]
  if (is.character(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(v))) {
    v
  } else {
    NULL
  }
}

.chunk_kind <- function(chunk) {
  kind <- chunk$options$kind
  if (is.null(kind)) "decision" else kind
}

# The rules a decision chunk breaks for `read_decision_args()` (empty when it can be
# read): options, then status, then body. Returns list(class =, problem =).
.decision_problems <- function(chunk) {
  if (!is.null(chunk$option_error)) {
    return(list(
      class = "dctools_decision_options_error",
      problem = chunk$option_error
    ))
  }
  kind <- chunk$options$kind
  if (identical(kind, "counts")) {
    return(list(
      class = "dctools_decision_options_error",
      problem = .retired_counts_problem
    ))
  }
  if (
    !is.null(kind) &&
      !(is.character(kind) && length(kind) == 1L && kind %in% .decision_kinds)
  ) {
    return(list(
      class = "dctools_decision_options_error",
      problem = paste0(
        "kind must be one of ",
        paste(.decision_kinds, collapse = ", ")
      )
    ))
  }
  kind <- .chunk_kind(chunk)
  if (identical(kind, "open")) {
    return(list(
      class = "dctools_decision_options_error",
      problem = "a kind: open chunk holds an open item, not settings"
    ))
  }
  status <- chunk$options$status
  if (
    !(is.character(status) &&
      length(status) == 1L &&
      status %in% .decision_statuses)
  ) {
    return(list(
      class = "dctools_decision_options_error",
      problem = paste0(
        "status must be one of ",
        paste(.decision_statuses, collapse = ", ")
      )
    ))
  }
  if (!identical(status, "decided")) {
    return(list(
      class = "dctools_decision_not_decided_error",
      problem = paste0("status is ", status, ", not decided")
    ))
  }
  missing <- c("decided-by", "decided-on", "authority")
  missing <- missing[vapply(
    missing,
    function(o) is.null(.opt_string(chunk$options, o)),
    logical(1)
  )]
  if (length(missing)) {
    return(list(
      class = "dctools_decision_options_error",
      problem = paste0(
        "a decided chunk needs ",
        paste(missing, collapse = ", ")
      )
    ))
  }
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", chunk$options[["decided-on"]])) {
    return(list(
      class = "dctools_decision_options_error",
      problem = "decided-on must be a date, YYYY-MM-DD"
    ))
  }
  rule <- chunk$options$rule
  if (
    !is.null(rule) &&
      !(is.character(rule) && length(rule) == 1L && make.names(rule) == rule)
  ) {
    return(list(
      class = "dctools_decision_options_error",
      problem = "rule must name one function"
    ))
  }
  body <- .chunk_body_value(chunk)
  if (!is.null(body$error)) {
    return(list(class = "dctools_decision_body_error", problem = body$error))
  }
  nms <- names(body$value)
  if (length(body$value) && is.null(nms)) {
    return(list(
      class = "dctools_decision_body_error",
      problem = "the settings list is not named"
    ))
  }
  list()
}

# Document sets ---------------------------------------------------------------------

# A document path relative to `repo`; an absolute path is used as given.
.doc_file <- function(repo, doc) {
  if (grepl("^(/|~|[A-Za-z]:)", doc)) doc else file.path(repo, doc)
}

.normalize_doc_path <- function(path) {
  sub("^(\\./)+", "", gsub("/+", "/", path))
}

# The decision chunks of each document, keyed by label, with the document
# path and kind added. Two chunks with one label, within or across
# documents, is an error.
.decision_chunk_index <- function(documents, repo = ".") {
  .require_pkgs("yaml", "decision documents")
  index <- list()
  for (doc in documents) {
    file <- .doc_file(repo, doc)
    if (!file.exists(file)) {
      .decision_error(
        paste0(doc, ": decision document does not exist"),
        "dctools_decision_document_error"
      )
    }
    for (chunk in .parse_chunks(file)) {
      if (!.is_decision_chunk(chunk)) {
        next
      }
      if (is.na(chunk$label)) {
        .decision_error(
          sprintf("%s:%d: a decision chunk has no label", doc, chunk$line),
          "dctools_decision_options_error"
        )
      }
      if (!is.null(chunk$option_error)) {
        .decision_error(
          sprintf(
            "%s:%d: decision %s: %s",
            doc,
            chunk$line,
            chunk$label,
            chunk$option_error
          ),
          "dctools_decision_options_error"
        )
      }
      if (identical(chunk$options$kind, "counts")) {
        .decision_error(
          sprintf(
            "%s:%d: decision %s: %s",
            doc,
            chunk$line,
            chunk$label,
            .retired_counts_problem
          ),
          "dctools_decision_options_error"
        )
      }
      if (!is.null(index[[chunk$label]])) {
        prior <- index[[chunk$label]]
        .decision_error(
          sprintf(
            "decision %s is labelled twice: %s:%d and %s:%d",
            chunk$label,
            prior$document,
            prior$line,
            doc,
            chunk$line
          ),
          "dctools_decision_duplicate_error"
        )
      }
      chunk$document <- .normalize_doc_path(doc)
      chunk$kind <- if (is.null(chunk$option_error)) {
        .chunk_kind(chunk)
      } else {
        NA_character_
      }
      index[[chunk$label]] <- chunk
    }
  }
  index
}

# The `decision_documents` declared in the project's requirements.
.declared_documents <- function(
  repo = ".",
  requirements = "contracts/requirements.yml"
) {
  .require_pkgs("yaml", "decision documents")
  file <- file.path(repo, requirements)
  data <- if (file.exists(file)) {
    tryCatch(yaml::read_yaml(file), error = function(e) NULL)
  }
  docs <- if (is.list(data)) data$decision_documents else NULL
  if (!is.character(unlist(docs)) || !length(unlist(docs))) {
    .decision_error(
      paste0(requirements, " declares no decision_documents"),
      "dctools_decision_documents_error"
    )
  }
  as.character(unlist(docs))
}

#' Read a decision's settings from its decision chunk
#'
#' Reads the decision chunk labelled `key` from the source of a decision
#' document (a `.qmd` workbook or `docs/sap/sap.qmd`) and returns its
#' settings. The document is parsed as text; nothing in it is run, and its
#' render is never read.
#'
#' A decision chunk is an R chunk whose `#|` options include any of `kind`,
#' `status`, `rule`, `decided-by`, `decided-on` or `authority`:
#'
#' ````
#' ```{r}
#' #| label: creatinine_units
#' #| kind: decision
#' #| status: decided
#' #| decided-by: A. Analyst
#' #| decided-on: 2026-11-17
#' #| authority: analyst
#' #| rule: creatinine_units
#' creatinine_units_args <- list(divisor = 88.4)
#' ```
#' ````
#'
#' `read_decision_args()` requires exactly one chunk labelled `key` in the
#' document, of `kind` `decision` (the default) or `check`; `status: decided` with `decided-by`, `decided-on`
#' (`YYYY-MM-DD`) and `authority`; and a body that is exactly one assignment
#' of a literal list. Literal means a number, string, logical, `NULL`, `NA`,
#' a negative number, `c()` of these, or a `list()` of literals, nested; the
#' top-level list is named (or empty). No calls, symbols or arithmetic.
#'
#' @param document Path of the decision document (a `format = "file"`
#'   target's value).
#' @param key The chunk label.
#' @return The settings, a named list (`list()` for a decision with no
#'   settings).
#' @section Errors: Each failure is an error of class `dctools_decision_error`
#'   and one of `dctools_decision_document_error` (no such file),
#'   `dctools_decision_not_found_error`, `dctools_decision_duplicate_error`,
#'   `dctools_decision_options_error`, `dctools_decision_not_decided_error`
#'   or `dctools_decision_body_error`. The message names the document, the
#'   key and the rule broken, never a setting's value.
#' @seealso [derive_decision_links()], [summarize_decisions()], [read_open_items()],
#'   [apply_rule()].
#' @examples
#' doc <- tempfile(fileext = ".qmd")
#' writeLines(c(
#'   "```{r}",
#'   "#| label: creatinine_units",
#'   "#| status: decided",
#'   "#| decided-by: A. Analyst",
#'   "#| decided-on: 2026-11-17",
#'   "#| authority: analyst",
#'   "#| rule: creatinine_units",
#'   "creatinine_units_args <- list(divisor = 88.4)",
#'   "```"
#' ), doc)
#' read_decision_args(doc, "creatinine_units")
#' @section Old name:
#' `decision_args()` is the old name. It still works.
#' @export
read_decision_args <- function(document, key) {
  .require_pkgs("yaml", "read_decision_args")
  if (
    !is.character(document) || length(document) != 1L || !file.exists(document)
  ) {
    .decision_error(
      paste0(
        if (is.character(document) && length(document) == 1L) {
          document
        } else {
          "document"
        },
        ": decision document does not exist"
      ),
      "dctools_decision_document_error"
    )
  }
  if (!is.character(key) || length(key) != 1L || !nzchar(key)) {
    .decision_error(
      "key must be one chunk label",
      "dctools_decision_not_found_error"
    )
  }
  chunks <- Filter(
    function(ch) identical(ch$label, key),
    .parse_chunks(document)
  )
  where <- paste0(document, ", decision ", key)
  if (!length(chunks)) {
    .decision_error(
      paste0(where, ": no chunk has this label"),
      "dctools_decision_not_found_error"
    )
  }
  if (length(chunks) > 1L) {
    .decision_error(
      paste0(
        where,
        ": ",
        length(chunks),
        " chunks have this label (lines ",
        paste(vapply(chunks, `[[`, 1L, "line"), collapse = ", "),
        ")"
      ),
      "dctools_decision_duplicate_error"
    )
  }
  chunk <- chunks[[1]]
  if (!.is_decision_chunk(chunk)) {
    .decision_error(
      sprintf(
        "%s (line %d): not a decision chunk (no kind or status option)",
        where,
        chunk$line
      ),
      "dctools_decision_options_error"
    )
  }
  problem <- .decision_problems(chunk)
  if (length(problem)) {
    .decision_error(
      sprintf("%s (line %d): %s", where, chunk$line, problem$problem),
      problem$class
    )
  }
  .chunk_body_value(chunk)$value
}

#' @rdname read_decision_args
#' @export
decision_args <- read_decision_args

# Derived links ---------------------------------------------------------------------

# list(document = <expr>, key = <expr>) when `expr` is a call to
# read_decision_args(), with or without dctools::, or its old name
# decision_args(), else NULL.
.decision_args_names <- c("read_decision_args", "decision_args")
.decision_args_call <- function(expr) {
  if (!is.call(expr)) {
    return(NULL)
  }
  fn <- .lock_call_name(expr)
  if (!isTRUE(sub("^dctools::", "", fn) %in% .decision_args_names)) {
    return(NULL)
  }
  call <- tryCatch(
    match.call(function(document, key) NULL, expr),
    error = function(e) NULL
  )
  if (is.null(call) || is.null(call$document) || is.null(call$key)) {
    return(NULL)
  }
  list(document = call$document, key = call$key)
}

# The path a read_decision_args() document argument names: a string, or a target
# whose command is a single string (a file target).
.resolve_document_arg <- function(expr, commands) {
  if (is.character(expr) && length(expr) == 1L) {
    return(.normalize_doc_path(expr))
  }
  if (is.name(expr) && as.character(expr) %in% names(commands)) {
    value <- tryCatch(
      parse(text = commands[[as.character(expr)]], keep.source = FALSE),
      error = function(e) NULL
    )
    if (
      length(value) == 1L &&
        is.character(value[[1]]) &&
        length(value[[1]]) == 1L
    ) {
      return(.normalize_doc_path(value[[1]]))
    }
  }
  NULL
}

.parse_command <- function(command) {
  expr <- tryCatch(
    parse(text = command, keep.source = FALSE),
    error = function(e) NULL
  )
  if (length(expr) == 1L) expr[[1]] else NULL
}

# The derived links from chunks and manifest commands: a target whose command
# is read_decision_args(<document>, "<key>") is the args target of that key (role
# "args"); a target whose top-level call passes an args target as an
# argument applies it (role "applies"). A decided decision or check
# chunk with no args target has a row with target NA (a chunk not yet decided
# is an open item, not a missing target).
.derive_links <- function(index, commands) {
  args_of <- list()
  for (target in names(commands)) {
    call <- .decision_args_call(.parse_command(commands[[target]]))
    if (is.null(call) || !is.character(call$key) || length(call$key) != 1L) {
      next
    }
    chunk <- index[[call$key]]
    doc <- .resolve_document_arg(call$document, commands)
    if (is.null(chunk) || is.null(doc) || !identical(doc, chunk$document)) {
      next
    }
    args_of[[target]] <- call$key
  }
  rows <- list()
  add <- function(key, target, role) {
    status <- index[[key]]$options$status
    rows[[length(rows) + 1L]] <<- data.frame(
      decision_id = key,
      decision_status = if (is.character(status) && length(status) == 1L) {
        status
      } else {
        NA_character_
      },
      target = target,
      role = role,
      stringsAsFactors = FALSE
    )
  }
  for (target in names(args_of)) {
    add(args_of[[target]], target, "args")
  }
  for (target in names(commands)) {
    expr <- .parse_command(commands[[target]])
    if (is.null(.lock_call_name(expr))) {
      next
    }
    passed <- Filter(is.name, as.list(expr)[-1])
    used <- intersect(unique(vapply(passed, as.character, "")), names(args_of))
    for (a in used) {
      add(args_of[[a]], target, "applies")
    }
  }
  for (key in names(index)) {
    if (
      isTRUE(index[[key]]$kind %in% c("decision", "check")) &&
        identical(index[[key]]$options$status, "decided") &&
        !key %in% unlist(args_of)
    ) {
      add(key, NA_character_, "args")
    }
  }
  out <- if (length(rows)) {
    do.call(rbind, rows)
  } else {
    data.frame(
      decision_id = character(0),
      decision_status = character(0),
      target = character(0),
      role = character(0),
      stringsAsFactors = FALSE
    )
  }
  out <- unique(out)
  key <- paste(
    out$decision_id,
    ifelse(is.na(out$target), "", out$target),
    out$role,
    sep = "\r"
  )
  out <- out[order(key, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Given links add to the derived ones and never remove or override one: a
# derived row is kept, a given row for a (decision, target) pair the
# derivation already has is dropped, and a derived no-target row stays until
# the code reads the decision.
.merge_links <- function(derived, given) {
  if (is.null(given) || !nrow(given)) {
    return(derived)
  }
  if (!"decision_status" %in% names(given)) {
    given$decision_status <- rep(NA_character_, nrow(given))
  }
  cols <- c("decision_id", "decision_status", "target", "role")
  if (!all(cols %in% names(given))) {
    cli::cli_abort("{.arg links} needs columns {.val {cols}}.")
  }
  given <- given[, cols, drop = FALSE]
  if (is.null(derived) || !nrow(derived)) {
    return(given)
  }
  pair <- function(d) {
    paste(d$decision_id, ifelse(is.na(d$target), "", d$target), sep = "\r")
  }
  extra <- given[!pair(given) %in% pair(derived), , drop = FALSE]
  out <- unique(rbind(derived[, cols, drop = FALSE], extra))
  rownames(out) <- NULL
  out
}

# The decision and check chunks not yet decided, for the run ledger
# and the runner's summary: list(decision_id, document, line, status).
.undecided_chunks <- function(index) {
  out <- list()
  for (chunk in index) {
    status <- .option_or_na(chunk$options, "status")
    if (
      isTRUE(chunk$kind %in% c("decision", "check")) &&
        !identical(status, "decided")
    ) {
      out[[length(out) + 1L]] <- list(
        decision_id = chunk$label,
        document = chunk$document,
        line = as.integer(chunk$line),
        status = status
      )
    }
  }
  out
}

#' Derive the decision-to-target links from the decision documents
#'
#' The links the computation lock and the run ledger record, derived instead
#' of hand-written. A target whose command is `read_decision_args(<document>,
#' "<key>")` (or `dctools::read_decision_args(...)`), where `<document>` is a path
#' or a file target holding one, is that decision's args target (role
#' `"args"`). A target whose top-level call passes an args target as an
#' argument, by position or by name, applies it (role `"applies"`). A
#' decided decision or check chunk with no args target has one row with
#' `target = NA`, so the run audit's decision check fails until it is wired;
#' a chunk not yet decided is an open item ([read_open_items()]), not a
#' missing target. Commands come from `targets::tar_manifest()`; the documents
#' are parsed, never run.
#'
#' @param documents Decision documents, relative to `repo`; by default the
#'   `decision_documents` declared in `contracts/requirements.yml`.
#' @param script The targets script, relative to `repo`.
#' @param repo The project root.
#' @return A data frame with character columns `decision_id`,
#'   `decision_status` (the chunk's `status`), `target` and `role`, sorted
#'   by decision, target and role, as [write_run_ledger()] and
#'   [build_computation_lock()] take. A label used by two decision chunks, within
#'   or across documents, is an error of class
#'   `dctools_decision_duplicate_error`; a decision chunk whose `#|` options
#'   are not valid YAML is an error of class `dctools_decision_options_error`
#'   naming its document and line.
#' @examples
#' \dontrun{
#' derive_decision_links()
#' }
#' @section Old name:
#' `decision_links()` is the old name. It still works.
#' @export
derive_decision_links <- function(
  documents = NULL,
  script = targets::tar_config_get("script"),
  repo = "."
) {
  .require_pkgs(c("targets", "yaml"), "derive_decision_links")
  if (is.null(documents)) {
    documents <- .declared_documents(repo)
  }
  index <- .decision_chunk_index(documents, repo)
  old_wd <- setwd(repo)
  manifest <- tryCatch(.read_manifest(script), finally = setwd(old_wd))
  .derive_links(index, stats::setNames(manifest$command, manifest$name))
}

#' @rdname derive_decision_links
#' @export
decision_links <- derive_decision_links

# Summary and open items ------------------------------------------------------------

.format_setting <- function(value) {
  if (is.list(value)) {
    inner <- vapply(
      seq_along(value),
      function(i) {
        nm <- names(value)[i]
        paste0(
          if (!is.null(nm) && nzchar(nm)) paste0(nm, " = ") else "",
          .format_setting(value[[i]])
        )
      },
      ""
    )
    return(paste0("list(", paste(inner, collapse = ", "), ")"))
  }
  .deparse1(value)
}

.option_or_na <- function(options, name) {
  v <- .opt_string(options, name)
  if (is.null(v)) NA_character_ else v
}

#' Summarise the decision chunks of decision documents
#'
#' One row per decision or check chunk, in document order: the
#' generated replacement for a hand-written decision summary table.
#'
#' @param documents Paths of decision documents, relative to `repo` (an
#'   absolute path is used as given).
#' @param repo The project root.
#' @return A data frame with character columns `document`, `key`, `kind`,
#'   `status`, `decided_by`, `decided_on`, `authority`, `rule`, `settings`
#'   (the settings as written, or the reason the chunk cannot be read) and
#'   `problem` (`NA` when `read_decision_args()` would accept the chunk), and
#'   integer `line`, plus `section` (the text of the nearest heading above the
#'   chunk) and `anchor` (that heading's `{#id}`, or else the identifier
#'   Pandoc derives from its text; `NA` with no heading above), so a summary
#'   table can link each row to its section as `[section](#anchor)`. A
#'   derived identifier does not know Pandoc's `-1`, `-2` suffixes for
#'   repeated headings; give such a heading an explicit `{#id}`.
#' @examples
#' doc <- tempfile(fileext = ".qmd")
#' writeLines(c(
#'   "```{r}",
#'   "#| label: creatinine_units",
#'   "#| status: proposed",
#'   "#| rule: creatinine_units",
#'   "creatinine_units_args <- list(divisor = 88.4)",
#'   "```"
#' ), doc)
#' summarize_decisions(doc)
#' @section Old name:
#' `decision_summary()` is the old name. It still works.
#' @export
summarize_decisions <- function(documents, repo = ".") {
  index <- .decision_chunk_index(documents, repo)
  rows <- lapply(index, function(chunk) {
    if (
      !isTRUE(chunk$kind %in% c("decision", "check")) &&
        !is.na(chunk$kind)
    ) {
      return(NULL)
    }
    problem <- .decision_problems(chunk)
    body <- .chunk_body_value(chunk)
    data.frame(
      document = chunk$document,
      line = as.integer(chunk$line),
      key = chunk$label,
      kind = chunk$kind,
      section = chunk$section,
      anchor = chunk$anchor,
      status = .option_or_na(chunk$options, "status"),
      decided_by = .option_or_na(chunk$options, "decided-by"),
      decided_on = .option_or_na(chunk$options, "decided-on"),
      authority = .option_or_na(chunk$options, "authority"),
      rule = .option_or_na(chunk$options, "rule"),
      settings = if (is.null(body$error)) {
        if (length(body$value)) .format_setting(body$value) else "(none)"
      } else {
        paste0("(", body$error, ")")
      },
      problem = if (length(problem)) problem$problem else NA_character_,
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(data.frame(
      document = character(0),
      line = integer(0),
      key = character(0),
      kind = character(0),
      section = character(0),
      anchor = character(0),
      status = character(0),
      decided_by = character(0),
      decided_on = character(0),
      authority = character(0),
      rule = character(0),
      settings = character(0),
      problem = character(0),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' @rdname summarize_decisions
#' @export
decision_summary <- summarize_decisions

.open_item_fields <- c("question", "owner", "disposition")

# The open items of the documents and the problems that make some unreadable:
# list(items = <data frame>, problems = <character>).
.open_items <- function(documents, repo = ".") {
  index <- .decision_chunk_index(documents, repo)
  items <- list()
  problems <- character(0)
  item <- function(id, chunk, source, title, owner, disposition) {
    data.frame(
      id = id,
      document = chunk$document,
      line = as.integer(chunk$line),
      source = source,
      title = title,
      owner = owner,
      disposition = disposition,
      stringsAsFactors = FALSE
    )
  }
  for (chunk in index) {
    where <- sprintf("%s:%d (%s)", chunk$document, chunk$line, chunk$label)
    if (chunk$kind %in% c("decision", "check")) {
      status <- .option_or_na(chunk$options, "status")
      if (!identical(status, "decided")) {
        # Every open question has an owner: who decides it.
        if (is.na(.option_or_na(chunk$options, "authority"))) {
          problems <- c(
            problems,
            paste0(
              where,
              ": a ",
              chunk$kind,
              " chunk not yet decided needs authority"
            )
          )
          next
        }
        items[[length(items) + 1L]] <- item(
          chunk$label,
          chunk,
          chunk$kind,
          sprintf(
            "%s %s is %s",
            chunk$kind,
            chunk$label,
            if (is.na(status)) "without a status" else status
          ),
          .option_or_na(chunk$options, "authority"),
          "unresolved"
        )
      }
      next
    }
    if (!identical(chunk$kind, "open")) {
      next
    }
    body <- .chunk_body_value(chunk)
    if (!is.null(body$error)) {
      problems <- c(problems, paste0(where, ": ", body$error))
      next
    }
    # One open item per chunk (decided 2026-12-01): the body is one named
    # list(question =, owner =, disposition =) and the item's ID is the
    # chunk label.
    e <- body$value
    if (length(e) && is.null(names(e))) {
      problems <- c(
        problems,
        paste0(
          where,
          ": one open item per chunk; split it into chunks with their own labels"
        )
      )
      next
    }
    bad <- character(0)
    for (f in c("question", "owner")) {
      if (
        !(is.character(e[[f]]) &&
          length(e[[f]]) == 1L &&
          !is.na(e[[f]]) &&
          nzchar(e[[f]]))
      ) {
        bad <- c(bad, paste0(f, " is required"))
      }
    }
    if (
      !isTRUE(e$disposition %in% .dispositions) || length(e$disposition) != 1L
    ) {
      bad <- c(
        bad,
        "disposition must be unresolved, resolved or accepted_limitation"
      )
    }
    unknown <- setdiff(names(e), .open_item_fields)
    if (length(unknown)) {
      bad <- c(
        bad,
        paste0("unknown fields: ", paste(unknown, collapse = ", "))
      )
    }
    if (length(bad)) {
      problems <- c(problems, paste0(where, ": ", paste(bad, collapse = "; ")))
      next
    }
    items[[length(items) + 1L]] <- item(
      chunk$label,
      chunk,
      "open",
      e$question,
      e$owner,
      e$disposition
    )
  }
  out <- if (length(items)) {
    do.call(rbind, items)
  } else {
    data.frame(
      id = character(0),
      document = character(0),
      line = integer(0),
      source = character(0),
      title = character(0),
      owner = character(0),
      disposition = character(0),
      stringsAsFactors = FALSE
    )
  }
  rownames(out) <- NULL
  list(items = out, problems = problems)
}

#' Read the open items of the decision documents
#'
#' The unresolved-item inventory, read from the decision documents (it
#' replaces `records/unresolved.yml`):
#'
#' * every decision or check chunk whose `status` is not `decided` is one
#'   item, with id the chunk label, owner its `authority` and disposition
#'   `unresolved`; such a chunk without `authority` is a problem;
#' * every `kind: open` chunk is one item, with id the chunk label: its body
#'   is one assignment of a named literal list
#'   `list(question =, owner =, disposition =)`, with disposition
#'   `"unresolved"`, `"resolved"` or `"accepted_limitation"`, and no other
#'   fields. A body that is an unnamed list of several items is a problem:
#'   one open item per chunk, so split it into chunks with their own labels.
#'
#' It cannot discover an item nobody wrote down.
#'
#' @param documents Decision documents, relative to `repo`; by default the
#'   `decision_documents` declared in `contracts/requirements.yml`.
#' @param repo The project root.
#' @return A data frame with columns `id` (the chunk label), `document`,
#'   `line`, `source` (`"decision"`, `"check"` or `"open"`), `title`,
#'   `owner` and `disposition`. An unreadable open chunk, or a decision or
#'   check chunk not yet decided that has no `authority`, is an error of class
#'   `dctools_decision_body_error` listing each problem.
#' @examples
#' doc <- tempfile(fileext = ".qmd")
#' writeLines(c(
#'   "```{r}",
#'   "#| label: data_agreement_amendment",
#'   "#| kind: open",
#'   "data_agreement_amendment <- list(",
#'   "  question = 'Amend the data agreement?', owner = 'PI',",
#'   "  disposition = 'unresolved'",
#'   ")",
#'   "```"
#' ), doc)
#' read_open_items(doc)
#' @export
read_open_items <- function(documents = NULL, repo = ".") {
  if (is.null(documents)) {
    documents <- .declared_documents(repo)
  }
  res <- .open_items(documents, repo)
  if (length(res$problems)) {
    .decision_error(
      paste(res$problems, collapse = "\n"),
      "dctools_decision_body_error"
    )
  }
  res$items
}
