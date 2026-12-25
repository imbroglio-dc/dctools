# Computation lock --------------------------------------------------------------
#
# A bounded, deterministic record of the settings each decision-linked target
# passes: the top-level call of its command and each argument, classified as a
# literal, a decision-chunk setting, a reference or unresolved. Project code is parsed,
# never run. Spec: biostat-support
# docs/superpowers/specs/2026-11-05-computation-lock-design.md.

.lock_schema_version <- 2L

.deparse1 <- function(expr) {
  paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")
}

.is_scalar_constant <- function(expr) {
  is.null(expr) ||
    (is.atomic(expr) &&
      length(expr) == 1L &&
      ((is.numeric(expr) && (is.na(expr) || is.finite(expr))) ||
        is.character(expr) ||
        is.logical(expr)))
}

# The value of a literal expression, or a "not literal" sentinel.
.literal_value <- function(expr) {
  not_literal <- structure(list(), class = "dctools_not_literal")
  if (.is_scalar_constant(expr)) {
    return(expr)
  }
  if (is.call(expr) && identical(expr[[1]], as.name("list"))) {
    value <- .literal_list(expr)
    return(if (inherits(value, "dctools_not_literal")) not_literal else value)
  }
  if (
    is.call(expr) &&
      identical(expr[[1]], as.name("-")) &&
      length(expr) == 2L &&
      is.numeric(expr[[2]]) &&
      length(expr[[2]]) == 1L &&
      is.finite(expr[[2]])
  ) {
    return(-expr[[2]])
  }
  if (is.call(expr) && identical(expr[[1]], as.name("c"))) {
    parts <- as.list(expr)[-1]
    if (
      !all(vapply(parts, .is_scalar_constant, logical(1))) ||
        any(vapply(parts, is.null, logical(1)))
    ) {
      return(not_literal)
    }
    value <- unlist(parts)
    if (!is.null(names(parts)) && any(nzchar(names(parts)))) {
      return(as.list(stats::setNames(value, names(parts))))
    }
    return(value)
  }
  not_literal
}

# Keys of `config$a$b` / `config[["a"]][["b"]]`, or NULL for anything else.
.config_keys <- function(expr, symbol = "config") {
  keys <- character(0)
  while (is.call(expr)) {
    head <- expr[[1]]
    if (
      identical(head, as.name("$")) &&
        length(expr) == 3L &&
        (is.name(expr[[3]]) || is.character(expr[[3]]))
    ) {
      keys <- c(as.character(expr[[3]]), keys)
    } else if (
      identical(head, as.name("[[")) &&
        length(expr) == 3L &&
        is.character(expr[[3]]) &&
        length(expr[[3]]) == 1L
    ) {
      keys <- c(expr[[3]], keys)
    } else {
      return(NULL)
    }
    expr <- expr[[2]]
  }
  if (identical(expr, as.name(symbol)) && length(keys)) keys else NULL
}

.config_lookup <- function(config_data, keys) {
  node <- config_data
  for (k in keys) {
    if (!is.list(node) || is.null(names(node)) || !k %in% names(node)) {
      return(structure(list(), class = "dctools_not_found"))
    }
    node <- node[[k]]
  }
  node
}

# What the lock knows about the project when it classifies an argument.
.lock_context <- function(
  config_data = NULL,
  config_declared = FALSE,
  commands = character(0),
  functions = list(),
  globals = list(),
  args_targets = list(),
  index = list(),
  documents = character(0)
) {
  list(
    config_data = config_data,
    config_declared = config_declared,
    commands = commands,
    functions = functions,
    globals = globals,
    args_targets = args_targets,
    index = index,
    documents = documents
  )
}

.lock_argument <- function(expr, name, position, ctx) {
  arg <- list(
    position = position,
    name = if (is.null(name) || !nzchar(name)) NULL else name,
    expression = .deparse1(expr)
  )
  value <- .literal_value(expr)
  if (!inherits(value, "dctools_not_literal")) {
    return(c(arg, list(status = "literal", value = value)))
  }
  keys <- .config_keys(expr)
  if (!is.null(keys)) {
    # The config is retired as a settings channel (decided-settings design
    # 3.2): a value read from it is visible but unresolved, with its value
    # when the key is present in the declared config file.
    out <- list(
      status = "unresolved",
      reason = "config",
      config_key = paste(keys, collapse = ".")
    )
    if (ctx$config_declared) {
      found <- .config_lookup(ctx$config_data, keys)
      if (!inherits(found, "dctools_not_found")) {
        out["value"] <- list(found)
      }
    }
    return(c(arg, out))
  }
  if (is.name(expr)) {
    return(c(arg, .lock_symbol(as.character(expr), ctx)))
  }
  c(arg, list(status = "unresolved", reason = "expression"))
}

# A bare symbol: a target (`reference`, with `resolved_by` naming the
# decision when it is an args target), a project function (`function`), a
# top-level assignment in the targets script (`unresolved: global`, with
# what is assigned and its value when literal), or anything else
# (`unresolved: unknown symbol`).
.lock_symbol <- function(nm, ctx) {
  if (nm %in% names(ctx$commands)) {
    key <- ctx$args_targets[[nm]]
    if (is.null(key)) {
      return(list(status = "reference"))
    }
    return(list(status = "reference", resolved_by = key))
  }
  if (!is.null(ctx$functions[[nm]])) {
    return(list(status = "function"))
  }
  if (nm %in% names(ctx$globals)) {
    global <- ctx$globals[[nm]]
    out <- list(
      status = "unresolved",
      reason = "global",
      assigned = .deparse1(global)
    )
    value <- .literal_value(global)
    if (!inherits(value, "dctools_not_literal")) {
      out$value <- value
    }
    return(out)
  }
  list(status = "unresolved", reason = "unknown symbol")
}
# The function a top-level call names (`fn` or `pkg::fn`), or NULL when the
# command is not a call to a function by name (an operator, `{`, `if`, a lambda).
.lock_call_name <- function(expr) {
  if (!is.call(expr)) {
    return(NULL)
  }
  head <- expr[[1]]
  if (is.name(head)) {
    nm <- as.character(head)
    return(if (identical(make.names(nm), nm)) nm else NULL)
  }
  if (
    is.call(head) &&
      length(head) == 3L &&
      (identical(head[[1]], as.name("::")) ||
        identical(head[[1]], as.name(":::")))
  ) {
    return(paste0(
      as.character(head[[2]]),
      as.character(head[[1]]),
      as.character(head[[3]])
    ))
  }
  NULL
}

.lock_call <- function(command, ctx = .lock_context()) {
  expr <- tryCatch(
    parse(text = command, keep.source = FALSE),
    error = function(e) NULL
  )
  if (length(expr) != 1L) {
    return(list(
      call = NULL,
      call_status = "unsupported",
      expression = command,
      arguments = list()
    ))
  }
  expr <- expr[[1]]
  fn <- .lock_call_name(expr)
  if (is.null(fn)) {
    return(list(
      call = NULL,
      call_status = "unsupported",
      expression = .deparse1(expr),
      arguments = list()
    ))
  }
  da <- .decision_args_call(expr)
  if (!is.null(da)) {
    return(c(
      list(call = fn, call_status = "supported", expression = NULL),
      .lock_document(da, ctx)
    ))
  }
  args <- as.list(expr)[-1]
  nms <- names(args)
  if (is.null(nms)) {
    nms <- rep("", length(args))
  }
  arguments <- lapply(seq_along(args), function(i) {
    if (identical(args[[i]], quote(expr = ))) {
      name <- if (nzchar(nms[[i]])) nms[[i]] else NULL
      return(list(
        position = i,
        name = name,
        expression = "",
        status = "unresolved",
        reason = "empty argument"
      ))
    }
    .lock_argument(args[[i]], nms[[i]], i, ctx)
  })
  arguments <- c(arguments, .lock_unsupplied(expr, fn, ctx))
  list(
    call = fn,
    call_status = "supported",
    expression = NULL,
    arguments = arguments
  )
}

# A read_decision_args() call, resolved with the documents' own parser: each
# setting as `document`, with the chunk's metadata in `decision`; or one
# `unresolved` argument with the reason the chunk cannot be read.
.lock_document <- function(da, ctx) {
  unresolved <- function(reason, decision = NULL) {
    list(
      decision = decision,
      arguments = list(list(
        position = 2L,
        name = "key",
        expression = .deparse1(da$key),
        status = "unresolved",
        reason = reason
      ))
    )
  }
  if (!is.character(da$key) || length(da$key) != 1L) {
    return(unresolved("key is not a string"))
  }
  doc <- .resolve_document_arg(da$document, ctx$commands)
  if (is.null(doc)) {
    return(unresolved("document is not a path or a file target"))
  }
  if (!doc %in% .normalize_doc_path(ctx$documents)) {
    return(unresolved(paste0(doc, " is not a declared decision document")))
  }
  chunk <- ctx$index[[da$key]]
  if (is.null(chunk) || !identical(chunk$document, doc)) {
    return(unresolved(paste0("no decision chunk ", da$key, " in ", doc)))
  }
  decision <- .lock_decision_block(chunk)
  problem <- .decision_problems(chunk)
  if (length(problem)) {
    return(unresolved(problem$problem, decision))
  }
  settings <- .chunk_body_value(chunk)$value
  arguments <- lapply(seq_along(settings), function(i) {
    list(
      position = i,
      name = names(settings)[i],
      expression = .format_setting(settings[[i]]),
      status = "document",
      value = settings[[i]],
      document = doc,
      chunk = chunk$label,
      line = as.integer(chunk$line)
    )
  })
  list(decision = decision, arguments = arguments)
}

.lock_decision_block <- function(chunk) {
  list(
    document = chunk$document,
    label = chunk$label,
    line = as.integer(chunk$line),
    kind = chunk$kind,
    status = .lock_opt(chunk$options, "status"),
    decided_by = .lock_opt(chunk$options, "decided-by"),
    decided_on = .lock_opt(chunk$options, "decided-on"),
    authority = .lock_opt(chunk$options, "authority"),
    rule = .lock_opt(chunk$options, "rule")
  )
}

.lock_opt <- function(options, name) {
  v <- options[[name]]
  if (is.null(v)) NULL else paste(as.character(unlist(v)), collapse = ", ")
}

# A function stub with the formals of a parsed `function` expression, for
# argument matching. The defaults are never evaluated.
.formals_stub <- function(fun_expr) {
  stub <- function() NULL
  if (!is.null(fun_expr[[2]])) {
    formals(stub) <- fun_expr[[2]]
  }
  stub
}

# Formals of a project function that the call leaves to their defaults
# (`unresolved: default not supplied`). A call to apply_rule() is read
# through: the rule's formals are checked against the settings its args
# target (or literal list) supplies.
.lock_unsupplied <- function(expr, fn, ctx) {
  if (fn %in% c("apply_rule", "dctools::apply_rule")) {
    return(.lock_rule_unsupplied(expr, ctx))
  }
  def <- ctx$functions[[fn]]
  if (is.null(def)) {
    return(list())
  }
  matched <- tryCatch(
    match.call(.formals_stub(def$expr), expr),
    error = function(e) NULL
  )
  if (is.null(matched)) {
    return(list())
  }
  .lock_defaults(
    as.list(def$expr[[2]]),
    names(as.list(matched)[-1]),
    require_all = FALSE
  )
}

.lock_rule_unsupplied <- function(expr, ctx) {
  call <- tryCatch(
    match.call(function(fn, data, args) NULL, expr),
    error = function(e) NULL
  )
  if (is.null(call) || !is.name(call$fn)) {
    return(list())
  }
  def <- ctx$functions[[as.character(call$fn)]]
  if (is.null(def)) {
    return(list())
  }
  supplied <- NULL
  if (is.name(call$args)) {
    key <- ctx$args_targets[[as.character(call$args)]]
    chunk <- if (is.null(key)) NULL else ctx$index[[key]]
    if (!is.null(chunk) && !length(.decision_problems(chunk))) {
      supplied <- names(.chunk_body_value(chunk)$value)
      if (is.null(supplied)) {
        supplied <- character(0)
      }
    }
  } else if (!is.null(call$args)) {
    value <- .literal_value(call$args)
    if (!inherits(value, "dctools_not_literal") && is.list(value)) {
      supplied <- if (is.null(names(value))) character(0) else names(value)
    }
  }
  if (is.null(supplied)) {
    return(list())
  }
  .lock_defaults(as.list(def$expr[[2]])[-1], supplied, require_all = TRUE)
}

# One `unresolved` argument per formal not in `supplied`: those with a
# default (`default not supplied`), and with `require_all` those without one
# too (`setting not supplied`).
.lock_defaults <- function(formals_list, supplied, require_all) {
  out <- list()
  for (nm in setdiff(names(formals_list), c("...", supplied))) {
    # The empty symbol (no default) cannot be bound to a variable and read.
    has_default <- !identical(formals_list[[nm]], quote(expr = ))
    default <- if (has_default) formals_list[[nm]]
    if (!has_default && !require_all) {
      next
    }
    arg <- list(
      position = NULL,
      name = nm,
      expression = if (has_default) .deparse1(default) else "",
      status = "unresolved",
      reason = if (has_default) {
        "default not supplied"
      } else {
        "setting not supplied"
      }
    )
    if (has_default) {
      value <- .literal_value(default)
      if (!inherits(value, "dctools_not_literal")) {
        arg$value <- value
      }
    }
    out[[length(out) + 1L]] <- arg
  }
  out
}

# Project functions: top-level `name <- function(...)` definitions in the
# committed R files, each with its name, file, line and expression parsed
# without source references. Every definition is kept, in file order.
.project_function_defs <- function(repo = ".") {
  defs <- list()
  files <- .project_r_files(repo)
  # Vendored code (renv, packrat) is not project code.
  rel <- vapply(files, .repo_relative, "", root = repo, USE.NAMES = FALSE)
  files <- files[!grepl("^(\\./)?(renv|packrat)/", rel)]
  globals <- character(0)
  for (path in sort(files)) {
    with_src <- tryCatch(parse(path, keep.source = TRUE), error = function(e) {
      NULL
    })
    bare <- tryCatch(parse(path, keep.source = FALSE), error = function(e) NULL)
    if (
      is.null(with_src) || is.null(bare) || length(with_src) != length(bare)
    ) {
      next
    }
    refs <- attr(with_src, "srcref")
    for (i in seq_along(bare)) {
      e <- bare[[i]]
      if (
        .is_assignment(e) &&
          is.call(e[[3]]) &&
          identical(e[[3]][[1]], as.name("function"))
      ) {
        defs[[length(defs) + 1L]] <- list(
          name = as.character(e[[2]]),
          file = .repo_relative(path, repo),
          line = as.integer(refs[[i]][1]),
          expr = e[[3]]
        )
      } else if (.is_assignment(e)) {
        globals <- c(globals, as.character(e[[2]]))
      }
    }
  }
  attr(defs, "globals") <- unique(globals)
  defs
}

.is_assignment <- function(e) {
  is.call(e) &&
    length(e) == 3L &&
    (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
    is.name(e[[2]])
}

# The first definition of each project function, by name, with its SHA-256;
# the project functions it refers to (called or passed as a value, plus the
# project S3 methods `<name>.<class>` of each name it refers to); the
# functions outside the project and outside base R it uses without `pkg::`
# (called, or a default-package function passed as a value); and the project
# globals it reads (top-level non-function assignments in project code). A
# closure is made from each parsed `function` literal for codetools; making
# it runs none of the body.
.project_functions <- function(defs) {
  out <- list()
  for (d in defs) {
    if (is.null(out[[d$name]])) {
      out[[d$name]] <- d
    }
  }
  project <- names(out)
  project_globals <- setdiff(attr(defs, "globals"), project)
  base_names <- ls(baseenv(), all.names = TRUE)
  default_fns <- .default_package_functions()
  for (nm in project) {
    g <- .code_globals(eval(out[[nm]]$expr, baseenv()))
    refs <- c(g$functions, g$variables)
    out[[nm]]$deps <- sort(
      setdiff(
        union(intersect(refs, project), .s3_methods(refs, project)),
        nm
      ),
      method = "radix"
    )
    out[[nm]]$unnamespaced <- sort(
      union(
        setdiff(g$functions, c(project, base_names)),
        setdiff(intersect(g$variables, default_fns), c(project, base_names))
      ),
      method = "radix"
    )
    out[[nm]]$globals <- sort(
      intersect(g$variables, project_globals),
      method = "radix"
    )
    out[[nm]]$sha256 <- .function_sha256(out[[nm]]$expr)
  }
  out
}

# Project functions that are S3 methods of any of `names`: `<name>.<class>`.
# A generic dispatches to them without naming them, so whatever reaches the
# generic depends on them. Over-inclusive by design (a dotted name that is not
# a method is included too), which only adds hashes.
.s3_methods <- function(names, project) {
  names <- unique(names)
  if (!length(names) || !length(project)) {
    return(character(0))
  }
  hit <- vapply(
    project,
    function(p) any(startsWith(p, paste0(names, "."))),
    logical(1)
  )
  project[hit]
}

# The exported functions of R's default packages, which a function can pass
# by value (lapply(x, median)) without `pkg::`. A fixed set rather than the
# session's search path, so the lock does not depend on the session.
.default_package_functions <- function() {
  pkgs <- c("stats", "utils", "methods", "graphics", "grDevices")
  unique(unlist(lapply(pkgs, function(p) {
    ns <- asNamespace(p)
    ex <- getNamespaceExports(ns)
    ex[vapply(ex, function(x) is.function(get(x, envir = ns)), logical(1))]
  })))
}

.code_globals <- function(f) {
  g <- codetools::findGlobals(f, merge = FALSE)
  list(functions = unique(g$functions), variables = unique(g$variables))
}

# The hash of a parsed function: the expression as parsed without source
# references, serialized (version 3) with the header dropped, so comments,
# spacing and line breaks do not change it, deparse() plays no part, and
# neither does the R version that wrote the header. The version 3 header is
# "X\n", three 4-byte integers (format, writer and reader R versions), the
# native encoding's length and the encoding.
.function_sha256 <- function(expr) {
  bytes <- serialize(expr, NULL, version = 3L)
  enc_len <- readBin(bytes[15:18], "integer", size = 4L, endian = "big")
  digest::digest(
    bytes[-seq_len(18L + enc_len)],
    algo = "sha256",
    serialize = FALSE
  )
}

# The globals of a target command, as for a function whose body it is.
.command_globals <- function(expr) {
  if (is.null(expr)) {
    return(list(functions = character(0), variables = character(0)))
  }
  f <- function() NULL
  body(f) <- expr
  environment(f) <- baseenv()
  .code_globals(f)
}

# The project functions a command depends on, transitively within project
# code: those it calls or names, then theirs.
.command_dependencies <- function(expr, ctx) {
  g <- .command_globals(expr)
  refs <- c(g$functions, g$variables)
  todo <- union(
    intersect(refs, names(ctx$functions)),
    .s3_methods(refs, names(ctx$functions))
  )
  seen <- character(0)
  while (length(todo)) {
    nm <- todo[1]
    todo <- todo[-1]
    if (nm %in% seen) {
      next
    }
    seen <- c(seen, nm)
    todo <- c(todo, setdiff(ctx$functions[[nm]]$deps, seen))
  }
  sort(seen, method = "radix")
}

.lock_function_hashes <- function(names, ctx) {
  lapply(names, function(nm) {
    f <- ctx$functions[[nm]]
    list(
      name = nm,
      file = f$file,
      line = f$line,
      sha256 = f$sha256,
      unnamespaced = I(f$unnamespaced),
      globals = I(f$globals)
    )
  })
}

# Calls in a target's own command to functions outside the project and base
# R, written without `pkg::`: each an `unresolved: unnamespaced` argument.
.lock_unnamespaced_command <- function(expr, ctx) {
  calls <- .command_globals(expr)$functions
  bad <- sort(
    setdiff(calls, c(names(ctx$functions), ls(baseenv(), all.names = TRUE))),
    method = "radix"
  )
  lapply(bad, function(fn) {
    list(
      position = NULL,
      name = paste0(fn, "()"),
      expression = fn,
      status = "unresolved",
      reason = "unnamespaced"
    )
  })
}

.lock_error <- function(message, class) {
  stop(structure(
    class = c(class, "dctools_lock_error", "error", "condition"),
    list(message = message, call = NULL)
  ))
}

# A function name defined more than once anywhere in project code is an
# error, whether or not the lock uses it: the lock cannot tell which
# definition runs, and neither can a reader.
.check_ambiguous_functions <- function(defs) {
  names_all <- vapply(defs, `[[`, "", "name")
  twice <- unique(names_all[duplicated(names_all)])
  if (!length(twice)) {
    return(invisible(TRUE))
  }
  where <- vapply(
    sort(twice, method = "radix"),
    function(nm) {
      hits <- Filter(function(d) identical(d$name, nm), defs)
      paste0(
        nm,
        " (",
        paste(
          vapply(hits, function(d) paste0(d$file, ":", d$line), ""),
          collapse = ", "
        ),
        ")"
      )
    },
    ""
  )
  .lock_error(
    paste0(
      "project functions defined more than once: ",
      paste(where, collapse = "; ")
    ),
    "dctools_lock_ambiguous_function"
  )
}

# Top-level non-function assignments in the targets script, by name (the
# assigned expression; the last assignment wins, as when the script runs).
.script_globals <- function(script, repo = ".") {
  exprs <- tryCatch(
    parse(.doc_file(repo, script), keep.source = FALSE),
    error = function(e) NULL
  )
  out <- list()
  for (e in exprs) {
    if (
      .is_assignment(e) &&
        !(is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function")))
    ) {
      out[as.character(e[[2]])] <- list(e[[3]])
    }
  }
  out
}

# Args targets: target name -> decision key, for targets whose command is
# read_decision_args() on a chunk of the document it names.
.args_targets <- function(index, commands) {
  out <- list()
  for (target in names(commands)) {
    call <- .decision_args_call(.parse_command(commands[[target]]))
    if (is.null(call) || !is.character(call$key) || length(call$key) != 1L) {
      next
    }
    chunk <- index[[call$key]]
    doc <- .resolve_document_arg(call$document, commands)
    if (!is.null(chunk) && !is.null(doc) && identical(doc, chunk$document)) {
      out[[target]] <- call$key
    }
  }
  out
}

# file:line of each `tar_target(<name>, ...)` in the committed R files, from
# parse data (the files are parsed, never run). The first definition wins.
.target_locations <- function(repo = ".") {
  files <- sort(.project_r_files(repo))
  out <- list()
  for (path in files) {
    exprs <- tryCatch(
      parse(path, keep.source = TRUE),
      error = function(e) NULL,
      warning = function(w) NULL
    )
    pd <- if (is.null(exprs)) NULL else utils::getParseData(exprs)
    if (is.null(pd) || !nrow(pd)) {
      next
    }
    pd <- pd[pd$terminal, , drop = FALSE]
    pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
    calls <- which(pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "tar_target")
    for (i in calls) {
      j <- i + 1L
      if (j > nrow(pd) || pd$token[j] != "'('") {
        next
      }
      j <- j + 1L
      if (
        j + 1L <= nrow(pd) &&
          pd$token[j] == "SYMBOL_SUB" &&
          pd$text[j] == "name" &&
          pd$token[j + 1L] == "EQ_SUB"
      ) {
        j <- j + 2L
      }
      if (j > nrow(pd) || !pd$token[j] %in% c("SYMBOL", "STR_CONST")) {
        next
      }
      nm <- gsub("^[\"'`]|[\"'`]$", "", pd$text[j])
      if (is.null(out[[nm]])) {
        out[[nm]] <- list(file = .repo_relative(path, repo), line = pd$line1[i])
      }
    }
  }
  out
}

.read_lock_config <- function(config, repo) {
  if (is.null(config)) {
    return(NULL)
  }
  .require_pkgs("yaml", "build_computation_lock")
  yaml::read_yaml(file.path(repo, config))
}

#' Build, write, check and review a computation lock
#'
#' The computation lock (architecture section 7.2) records, for each
#' decision-linked target, the settings its command actually passes: the
#' top-level call and each argument, classified by what can be resolved
#' without running project code.
#'
#' * `literal`: a number, string, `TRUE`/`FALSE`, `NULL`, `NA`, a negative
#'   number, `c()` of these, or `list()` of literals, nested; the value is
#'   recorded.
#' * `document`: a setting of a decision chunk, read by the lock itself from
#'   a target whose command is `read_decision_args(<document>, "<key>")`, with
#'   the same parser as [read_decision_args()]. Each setting's value, document,
#'   chunk and line are recorded, and the chunk's `status`, `decided-by`,
#'   `decided-on`, `authority` and `rule` go in the entry's `decision`. A
#'   chunk that `read_decision_args()` would refuse, or one in an undeclared
#'   document, is `unresolved` with the reason.
#' * `reference`: a bare symbol naming a target, with `resolved_by` (the
#'   decision) when the target is an args target.
#' * `function`: a bare symbol naming a project function (a top-level
#'   `name <- function(...)` in the committed R files).
#' * `unresolved`: anything else, with a `reason`: `"global"` for a symbol
#'   assigned at the top level of the targets script (with the assigned
#'   expression, and its `value` when literal), `"unknown symbol"` for any
#'   other symbol, `"default not supplied"` for a formal of a project
#'   function that the call leaves to its default (with the default, and its
#'   `value` when literal; for `apply_rule()`, the rule's formals are
#'   checked against the settings its args target supplies, and one with no
#'   default is `"setting not supplied"`), `"config"` for `config$a$b` or
#'   `config[["a"]][["b"]]` (with `config_key`, and the `value` when the key
#'   is present in the declared YAML `config` file: the config is no longer
#'   a settings channel, so its values are listed, not accepted, and each is
#'   a waivable blocker at release), and `"expression"` for any other call.
#'   Unresolved items stay visible until a human reviews them; nothing is
#'   guessed. (Schema 1 locks recorded a config value found in the file as
#'   status `config`; [read_computation_lock()] still reads them.)
#'
#' A command that is not a call to a function by name (an operator, a `{`
#' block, `if`, a lambda) is `call_status: unsupported`, a target missing
#' from the manifest is `missing_target`, and a decision with no target is
#' listed with `target: null`. Commands and descriptions come from
#' `tar_manifest()`; locations come from parsing the committed R files for
#' `tar_target(<name>, ...)` (`location: null` for targets defined another
#' way).
#'
#' Coverage is recorded as entries too. A decided decision or check
#' chunk gets a `no_target` entry (role `"coverage"`, with a `reason`) when
#' it has no args target, when its `rule` names no project function (a
#' decision or check chunk that names no rule gets one too), or when no
#' target passes its args target on. A decided chunk whose args target is
#' applied, but by no target that depends on its `rule`, gets a `no_target`
#' entry too.
#'
#' **Decision citations.** A target description cites decisions with the
#' marker `decision:` followed by chunk labels separated by commas, as in
#' `description = "Clean creatinine. decision: creatinine_units,
#' one_row_per_patient"`. The marker is matched in any case; labels are
#' snake_case. The list runs to the end of the line or sentence: it ends at
#' the first character that is not a letter, digit, `_`, `-`, a comma or a
#' space or tab beside a comma. The pattern (PCRE) is
#' `(?i)\bdecision:[ \t]*([a-z0-9_-]+(?:[ \t]*,[ \t]*[a-z0-9_-]+)*)`;
#' capitals, digits and hyphens are matched so that a malformed label is
#' reported, not skipped. The marker is the only citation form: a label or
#' ID written in a description without it is not a citation. A cited label
#' that no link pairs with the target gets an `unlinked` entry (role
#' `"description"`), and so does a cited label that no decision chunk has,
#' with a reason saying so.
#'
#' **Function hashes.** Each linked target's entry lists, in `functions`, the
#' project functions its command depends on, transitively within project
#' code, each as `name`, `file`, `line`, `sha256`, `unnamespaced` and
#' `globals`. Dependencies come from `codetools::findGlobals()` on each
#' definition, counting the functions it calls and the variables that name
#' project functions (a rule passed as a value, as in
#' `apply_rule(rule, ...)`). A name reached this way also brings in every
#' project function named `<name>.<class>`, the S3 methods a generic
#' dispatches to without naming them. The hash is taken over the definition
#' parsed without source references and serialized (version 3) with the
#' serialization header dropped, so comments, spacing, line breaks and the R
#' version that wrote the header do not change it. Project code is every
#' committed R file except those under `renv/` or `packrat/`; a function
#' name defined more than once in it is an error of class
#' `dctools_lock_ambiguous_function`, whether or not the lock uses the name.
#'
#' **Namespacing and globals.** Functions outside the project and outside
#' base R that a hashed function calls without `pkg::`, or passes as a value
#' when they belong to a default package (`stats`, `utils`, `methods`,
#' `graphics`, `grDevices`; as in `lapply(x, median)`), are listed as its
#' `unnamespaced`; an unnamespaced call in a linked target's own command is
#' an argument `unresolved` with reason `"unnamespaced"`. Project globals a
#' hashed function reads (names assigned at the top level of project code
#' other than functions) are listed as its `globals`; their values are not
#' recorded. Packages are not hashed.
#'
#' The lock (schema version 2; [read_computation_lock()] reads 1 and 2) is
#' JSON with the declared `documents` and entries sorted by decision, target
#' and role, and no timestamp, commit or generator version, so the same
#' source always gives the same bytes.
#'
#' `check_computation_lock()` rebuilds the lock and compares it byte for byte
#' with the committed file; CI runs it so a hand-edited or stale lock fails.
#' `format_lock_review()` renders the review table that the owner reads at
#' `plan-v*`: one Markdown table per decision document (and one for entries
#' from no document), rows ordered by decision, with each setting's value and
#' location (the chunk's line for a document setting), the chunk's status,
#' decider, date, authority and rule, each function's hash (a changed one is
#' `changed`), and every `unresolved`, `unlinked` and `no_target` item; the
#' change column compares with a `baseline` lock (the last approved one,
#' e.g. `read_computation_lock(ref = "plan-v1")`). The project's
#' requirements file follows, verbatim. The lock acknowledges stated
#' coverage; static extraction is not proof of runtime behavior.
#'
#' @param links Links to add to those derived from the decision documents
#'   and the targets' commands (as [derive_decision_links()] gives them): `NULL`, or
#'   a data frame with character columns `decision_id`, `decision_status`,
#'   `target` and `role`, as for [write_run_ledger()]. Given links never
#'   remove or override a derived one: a given row for a pair the derivation
#'   has is dropped, and a derived no-target row stays.
#' @param documents The decision documents, relative to `repo`; `NULL` for
#'   the `decision_documents` declared in `contracts/requirements.yml`, or
#'   none when it declares none.
#' @param config `NULL`, or the path (relative to `repo`) of the YAML file
#'   whose values `config$...` arguments read, at its top level. The values
#'   are recorded so the review shows them; they stay `unresolved`.
#' @param script The targets script.
#' @param repo The project root (a git repository).
#' @param path Where the lock lives, relative to `repo`.
#' @param ref For `read_computation_lock()`, a git ref to read the lock at,
#'   or `NULL` for the working tree.
#' @param lock,baseline Locks as returned by `build_computation_lock()` or
#'   `read_computation_lock()`.
#' @param requirements For `format_lock_review()`, the requirements file
#'   (relative to `repo`) shown after the tables, or `NULL` for none.
#' @return `build_computation_lock()` and `read_computation_lock()` return the lock
#'   as a list; `write_computation_lock()` returns the path invisibly;
#'   `check_computation_lock()` returns `TRUE` invisibly or fails with class
#'   `dctools_lock_mismatch`; `format_lock_review()` returns Markdown lines.
#' @examples
#' \dontrun{
#' # Links derived from the decision documents declared in
#' # contracts/requirements.yml:
#' write_computation_lock()
#' check_computation_lock()
#' # Adding a link the derivation cannot see:
#' links <- rbind(
#'   derive_decision_links(),
#'   data.frame(
#'     decision_id = "cohort_inclusion", decision_status = "decided",
#'     target = "cohort", role = "args"
#'   )
#' )
#' write_computation_lock(links)
#' writeLines(format_lock_review(
#'   read_computation_lock(),
#'   baseline = read_computation_lock(ref = "plan-v1")
#' ))
#' }
#' @section Old names:
#' `computation_lock()` and `lock_review_table()` are the old names of
#' `build_computation_lock()` and `format_lock_review()`. They still work.
#' @name build_computation_lock
NULL

#' @rdname build_computation_lock
#' @export
build_computation_lock <- function(
  links = NULL,
  config = NULL,
  documents = NULL,
  script = targets::tar_config_get("script"),
  repo = "."
) {
  .require_pkgs(c("targets", "jsonlite", "digest"), "build_computation_lock")
  config_data <- .read_lock_config(config, repo)
  if (is.null(documents)) {
    documents <- .lock_documents(repo)
  }
  documents <- as.character(documents)
  index <- if (length(documents)) {
    .decision_chunk_index(documents, repo)
  } else {
    list()
  }
  manifest <- .lock_manifest(script, repo)
  commands <- stats::setNames(manifest$command, manifest$name)
  links <- .merge_links(.derive_links(index, commands), links)
  rows <- .links_block(links)
  defs <- .project_function_defs(repo)
  .check_ambiguous_functions(defs)
  ctx <- .lock_context(
    config_data = config_data,
    config_declared = !is.null(config),
    commands = commands,
    functions = .project_functions(defs),
    globals = .script_globals(script, repo),
    args_targets = .args_targets(index, commands),
    index = index,
    documents = documents
  )
  locations <- .target_locations(repo)
  entries <- lapply(rows, function(row) {
    target <- if (is.na(row$target)) NULL else row$target
    entry <- list(
      decision_id = row$decision_id,
      decision_status = row$decision_status,
      target = target,
      role = row$role,
      location = if (is.null(target)) NULL else locations[[target]]
    )
    if (is.null(target)) {
      out <- c(
        entry,
        list(
          call = NULL,
          call_status = "no_target",
          expression = NULL,
          arguments = list()
        )
      )
      # A no-target row for a chunk of the documents is the derivation's:
      # the chunk has no args target.
      if (!is.null(index[[row$decision_id]])) {
        out$reason <- "no args target"
      }
      return(out)
    }
    if (!target %in% names(commands)) {
      return(c(
        entry,
        list(
          call = NULL,
          call_status = "missing_target",
          expression = NULL,
          arguments = list()
        )
      ))
    }
    out <- c(entry, .lock_call(commands[[target]], ctx))
    expr <- .parse_command(commands[[target]])
    out$arguments <- c(out$arguments, .lock_unnamespaced_command(expr, ctx))
    out$functions <- .lock_function_hashes(
      .command_dependencies(expr, ctx),
      ctx
    )
    out
  })
  entries <- c(
    entries,
    .coverage_entries(index, rows, ctx),
    .unlinked_entries(manifest, index, rows, locations)
  )
  entries <- lapply(entries, function(e) {
    chunk <- index[[e$decision_id]]
    e$document <- if (is.null(chunk)) NULL else chunk$document
    e
  })
  key <- vapply(
    entries,
    function(e) {
      paste(
        e$decision_id,
        if (is.null(e$target)) "" else e$target,
        e$role,
        if (is.null(e$reason)) "" else e$reason,
        sep = "\r"
      )
    },
    ""
  )
  list(
    lock_schema_version = .lock_schema_version,
    config = config,
    documents = I(documents),
    entries = entries[order(key, method = "radix")]
  )
}

#' @rdname build_computation_lock
#' @export
computation_lock <- build_computation_lock

# The declared decision documents, or none when the project declares none.
.lock_documents <- function(repo) {
  if (!file.exists(file.path(repo, "contracts", "requirements.yml"))) {
    return(character(0))
  }
  tryCatch(
    .declared_documents(repo),
    dctools_decision_documents_error = function(e) character(0)
  )
}

.lock_manifest <- function(script, repo) {
  old_wd <- setwd(repo)
  on.exit(setwd(old_wd), add = TRUE)
  manifest <- as.data.frame(targets::tar_manifest(
    fields = c("name", "command", "description"),
    script = script,
    callr_arguments = list(show = FALSE)
  ))
  if (!"description" %in% names(manifest)) {
    manifest$description <- rep(NA_character_, nrow(manifest))
  }
  manifest
}

.coverage_entry <- function(key, chunk, reason) {
  list(
    decision_id = key,
    decision_status = .lock_opt(chunk$options, "status"),
    target = NULL,
    role = "coverage",
    location = NULL,
    call = NULL,
    call_status = "no_target",
    expression = NULL,
    reason = reason,
    arguments = list()
  )
}

# `no_target` coverage entries for decided decision and check chunks: no args
# target (unless a link row already lists the decision with no target), a
# `rule` that names no project function, or an args target that no target
# passes on.
.coverage_entries <- function(index, rows, ctx) {
  no_target_rows <- vapply(
    Filter(function(r) is.na(r$target), rows),
    `[[`,
    "",
    "decision_id"
  )
  # For each target, the bare symbols its top-level call passes.
  passes <- lapply(ctx$commands, function(cmd) {
    expr <- .parse_command(cmd)
    if (is.null(.lock_call_name(expr)) || !is.null(.decision_args_call(expr))) {
      return(character(0))
    }
    vapply(Filter(is.name, as.list(expr)[-1]), as.character, "")
  })
  out <- list()
  for (key in names(index)) {
    chunk <- index[[key]]
    if (
      !isTRUE(chunk$kind %in% c("decision", "check")) ||
        !identical(chunk$options$status, "decided")
    ) {
      next
    }
    args_targets <- names(ctx$args_targets)[unlist(ctx$args_targets) == key]
    if (!length(args_targets) && !key %in% no_target_rows) {
      out <- c(out, list(.coverage_entry(key, chunk, "no args target")))
    }
    rule <- .opt_string(chunk$options, "rule")
    if (is.null(rule)) {
      out <- c(out, list(.coverage_entry(key, chunk, "no rule named")))
    } else if (is.null(ctx$functions[[rule]])) {
      out <- c(
        out,
        list(.coverage_entry(
          key,
          chunk,
          paste0("rule ", rule, " is not a project function")
        ))
      )
    }
    appliers <- names(passes)[vapply(
      passes,
      function(p) any(args_targets %in% p),
      logical(1)
    )]
    if (length(args_targets) && !length(appliers)) {
      out <- c(
        out,
        list(.coverage_entry(key, chunk, "no target applies the args target"))
      )
    } else if (
      length(appliers) && !is.null(rule) && !is.null(ctx$functions[[rule]])
    ) {
      reaches <- vapply(
        appliers,
        function(t) {
          rule %in%
            .command_dependencies(.parse_command(ctx$commands[[t]]), ctx)
        },
        logical(1)
      )
      if (!any(reaches)) {
        out <- c(
          out,
          list(.coverage_entry(
            key,
            chunk,
            paste0("no target applying the args target depends on rule ", rule)
          ))
        )
      }
    }
  }
  out
}

# A decision citation in a target description: the marker `decision:` (any
# case), then one label or several separated by commas. The list ends at the
# first character that is not part of a label, a comma or the spaces around
# one (the end of the line or sentence). Labels are snake_case; the label
# class also takes capitals, digits and hyphens so that a malformed citation
# (`decision: SAP-012`) is reported as citing a label no chunk has, rather
# than skipped.
.citation_pattern <- "(?i)\\bdecision:[ \\t]*([a-z0-9_-]+(?:[ \\t]*,[ \\t]*[a-z0-9_-]+)*)"

# The decision labels a description cites, in order, each once.
.cited_labels <- function(desc) {
  if (is.na(desc) || !nzchar(desc)) {
    return(character(0))
  }
  m <- regmatches(desc, gregexpr(.citation_pattern, desc, perl = TRUE))[[1]]
  lists <- sub("(?i)^decision:[ \\t]*", "", m, perl = TRUE)
  labels <- trimws(unlist(strsplit(lists, ",", fixed = TRUE)))
  unique(labels[nzchar(labels)])
}

# `unlinked` entries: a target description that cites a decision label (with
# the `decision:` marker) that no link (derived or given) pairs with it,
# including a label that no decision chunk has.
.unlinked_entries <- function(manifest, index, rows, locations) {
  linked <- vapply(
    rows,
    function(r) paste(r$decision_id, r$target, sep = "\r"),
    ""
  )
  out <- list()
  for (i in seq_len(nrow(manifest))) {
    target <- manifest$name[i]
    for (key in .cited_labels(manifest$description[i])) {
      if (paste(key, target, sep = "\r") %in% linked) {
        next
      }
      chunk <- index[[key]]
      out <- c(
        out,
        list(list(
          decision_id = key,
          decision_status = if (is.null(chunk)) {
            NULL
          } else {
            .lock_opt(chunk$options, "status")
          },
          target = target,
          role = "description",
          location = locations[[target]],
          call = NULL,
          call_status = "unlinked",
          expression = NULL,
          reason = if (is.null(chunk)) {
            "the target's description cites it; the label matches no decision chunk"
          } else {
            "the target's description cites it; no link pairs them"
          },
          arguments = list()
        ))
      )
    }
  }
  out
}

.lock_json <- function(lock) {
  paste0(
    jsonlite::toJSON(
      lock,
      auto_unbox = TRUE,
      pretty = TRUE,
      null = "null",
      na = "null",
      digits = NA
    ),
    "\n"
  )
}

#' @rdname build_computation_lock
#' @export
write_computation_lock <- function(
  links = NULL,
  config = NULL,
  documents = NULL,
  path = "contracts/computation.lock",
  script = targets::tar_config_get("script"),
  repo = "."
) {
  lock <- build_computation_lock(
    links,
    config = config,
    documents = documents,
    script = script,
    repo = repo
  )
  out <- file.path(repo, path)
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  writeChar(.lock_json(lock), out, eos = NULL, useBytes = TRUE)
  invisible(out)
}

#' @rdname build_computation_lock
#' @export
read_computation_lock <- function(
  path = "contracts/computation.lock",
  ref = NULL,
  repo = "."
) {
  .require_pkgs("jsonlite", "read_computation_lock")
  text <- if (is.null(ref)) {
    paste(readLines(file.path(repo, path), warn = FALSE), collapse = "\n")
  } else {
    paste(.git(repo, c("show", paste0(ref, ":", path))), collapse = "\n")
  }
  jsonlite::fromJSON(text, simplifyVector = FALSE)
}

#' @rdname build_computation_lock
#' @export
check_computation_lock <- function(
  links = NULL,
  config = NULL,
  documents = NULL,
  path = "contracts/computation.lock",
  script = targets::tar_config_get("script"),
  repo = "."
) {
  lock <- build_computation_lock(
    links,
    config = config,
    documents = documents,
    script = script,
    repo = repo
  )
  expected <- .lock_json(lock)
  file <- file.path(repo, path)
  if (!file.exists(file)) {
    .lock_mismatch(paste0("no committed lock at ", path))
  }
  actual <- readChar(file, file.size(file), useBytes = TRUE)
  if (identical(actual, expected)) {
    return(invisible(TRUE))
  }
  committed <- tryCatch(
    jsonlite::fromJSON(actual, simplifyVector = FALSE),
    error = function(e) NULL
  )
  regenerated <- jsonlite::fromJSON(expected, simplifyVector = FALSE)
  changes <- if (is.null(committed)) {
    "the committed lock is not valid JSON"
  } else {
    rows <- .lock_rows(regenerated, committed)
    rows <- rows[nzchar(rows$change), , drop = FALSE]
    if (nrow(rows)) {
      sprintf(
        "%s / %s / %s: %s",
        rows$decision,
        rows$target,
        rows$setting,
        rows$change
      )
    } else {
      "same content, different bytes (the file was not written by write_computation_lock())"
    }
  }
  .lock_mismatch(c(
    paste0(path, " differs from the lock regenerated from source:"),
    utils::head(changes, 20L),
    if (length(changes) > 20L) sprintf("... and %d more", length(changes) - 20L)
  ))
}

.lock_mismatch <- function(lines) {
  stop(structure(
    class = c("dctools_lock_mismatch", "error", "condition"),
    list(message = paste(lines, collapse = "\n"), call = NULL)
  ))
}

.lock_cell_value <- function(arg) {
  status <- arg$status
  if (status %in% c("literal", "config", "document")) {
    v <- jsonlite::toJSON(
      arg$value,
      auto_unbox = TRUE,
      null = "null",
      na = "null",
      digits = NA
    )
    return(as.character(v))
  }
  if (identical(status, "unresolved")) {
    what <- arg$expression
    if (!is.null(arg$assigned)) {
      what <- paste0(what, " <- ", arg$assigned)
    }
    if (identical(arg$reason, "config") && "value" %in% names(arg)) {
      what <- paste0(
        what,
        " = ",
        jsonlite::toJSON(
          arg$value,
          auto_unbox = TRUE,
          null = "null",
          na = "null",
          digits = NA
        )
      )
    }
    return(sprintf("%s (%s)", what, arg$reason))
  }
  if (!is.null(arg$resolved_by)) {
    return(sprintf("%s (decision %s)", arg$expression, arg$resolved_by))
  }
  arg$expression
}

# The decision chunk's metadata as rows, so a changed status or decider shows
# as a change.
.lock_decision_rows <- function(base, decision) {
  if (is.null(decision)) {
    return(NULL)
  }
  fields <- c(
    status = "status",
    `decided-by` = "decided_by",
    `decided-on` = "decided_on",
    authority = "authority",
    rule = "rule"
  )
  do.call(
    rbind,
    lapply(names(fields), function(f) {
      v <- decision[[fields[[f]]]]
      cbind(
        base,
        setting = paste0("[", f, "]"),
        value = if (is.null(v)) "" else as.character(v),
        status = "chunk"
      )
    })
  )
}

# One row per argument (or per entry with no arguments), with the change
# against `baseline` keyed by decision, target, role and setting.
.lock_rows <- function(lock, baseline = NULL) {
  rows_of <- function(l) {
    if (is.null(l)) {
      return(NULL)
    }
    # Through JSON, so a lock just built and one read from a file compare alike.
    l <- jsonlite::fromJSON(.lock_json(l), simplifyVector = FALSE)
    do.call(rbind, lapply(l$entries, .lock_entry_rows))
  }
  now <- rows_of(lock)
  if (is.null(now)) {
    now <- .lock_rows_empty()
  }
  now$change <- rep("", nrow(now))
  if (is.null(baseline)) {
    return(now)
  }
  old <- rows_of(baseline)
  key <- function(d) paste(d$decision, d$target, d$role, d$setting, sep = "\r")
  now_key <- key(now)
  old_key <- if (is.null(old)) character(0) else key(old)
  for (i in seq_len(nrow(now))) {
    j <- match(now_key[i], old_key)
    if (is.na(j)) {
      now$change[i] <- "added"
    } else if (
      !identical(old$value[j], now$value[i]) ||
        !identical(old$status[j], now$status[i])
    ) {
      # A function's hash says that it changed, not how.
      now$change[i] <- if (identical(now$status[i], "function")) {
        "changed"
      } else {
        sprintf("changed: %s -> %s", old$value[j], now$value[i])
      }
    }
  }
  gone <- if (is.null(old)) integer(0) else which(!old_key %in% now_key)
  if (length(gone)) {
    removed <- old[gone, , drop = FALSE]
    removed$change <- "removed"
    now <- rbind(now, removed)
  }
  now
}

.lock_rows_empty <- function() {
  data.frame(
    document = character(0),
    decision = character(0),
    target = character(0),
    role = character(0),
    location = character(0),
    setting = character(0),
    value = character(0),
    status = character(0),
    stringsAsFactors = FALSE
  )
}

.lock_loc <- function(file, line) {
  if (is.null(file)) "unknown" else paste0(file, ":", line)
}

# One row per chunk field, argument and function of an entry (or one row for
# an entry with none of these).
.lock_entry_rows <- function(e) {
  target <- if (is.null(e$target)) "-" else e$target
  # A link row with no target can have an NA role, which the JSON round trip
  # turns into NULL; a NULL column would make this a zero-row data frame.
  role <- if (is.null(e$role)) "-" else e$role
  loc <- .lock_loc(e$location$file, e$location$line)
  base <- data.frame(
    document = if (is.null(e$document)) "" else e$document,
    decision = e$decision_id,
    target = target,
    role = role,
    location = loc,
    stringsAsFactors = FALSE
  )
  if (!is.null(e$decision)) {
    base_doc <- base
    base_doc$location <- .lock_loc(e$decision$document, e$decision$line)
    meta <- .lock_decision_rows(base_doc, e$decision)
  } else {
    meta <- NULL
  }
  args <- lapply(e$arguments, function(a) {
    row <- base
    if (!is.null(a$document)) {
      row$location <- .lock_loc(a$document, a$line)
    }
    setting <- if (is.null(a$name)) paste0("#", a$position) else a$name
    cbind(
      row,
      setting = setting,
      value = .lock_cell_value(a),
      status = a$status
    )
  })
  funs <- lapply(e$functions, function(f) {
    row <- base
    row$location <- .lock_loc(f$file, f$line)
    unns <- unlist(f$unnamespaced)
    glob <- unlist(f$globals)
    value <- paste0(
      "sha256 ",
      substr(f$sha256, 1L, 12L),
      if (length(unns)) {
        paste0("; unnamespaced: ", paste(unns, collapse = ", "))
      } else {
        ""
      },
      if (length(glob)) {
        paste0("; reads globals: ", paste(glob, collapse = ", "))
      } else {
        ""
      }
    )
    cbind(
      row,
      setting = paste("function", f$name),
      value = value,
      status = "function"
    )
  })
  rows <- c(list(meta), args, funs)
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows)) {
    return(do.call(rbind, rows))
  }
  # A coverage item is keyed by its reason, so two for one decision stay
  # apart.
  what <- if (is.null(e$expression)) "" else e$expression
  cbind(
    base,
    setting = if (is.null(e$reason)) "-" else e$reason,
    value = if (is.null(e$reason)) what else "",
    status = e$call_status
  )
}

.md_cell <- function(x) gsub("|", "\\|", x, fixed = TRUE)

.lock_table_md <- function(rows) {
  c(
    "| Decision | Target | Location | Setting | Value or expression | Status | Change |",
    "| --- | --- | --- | --- | --- | --- | --- |",
    if (nrow(rows)) {
      sprintf(
        "| %s | %s | %s | %s | %s | %s | %s |",
        .md_cell(rows$decision),
        .md_cell(rows$target),
        .md_cell(rows$location),
        .md_cell(rows$setting),
        .md_cell(rows$value),
        .md_cell(rows$status),
        .md_cell(rows$change)
      )
    }
  )
}

#' @rdname build_computation_lock
#' @export
format_lock_review <- function(
  lock,
  baseline = NULL,
  requirements = "contracts/requirements.yml",
  repo = "."
) {
  rows <- .lock_rows(lock, baseline)
  docs <- unique(c(as.character(unlist(lock$documents)), rows$document))
  docs <- c(docs[nzchar(docs)], "")
  out <- c("# Computation lock review", "")
  for (doc in docs) {
    group <- rows[rows$document == doc, , drop = FALSE]
    if (!nrow(group)) {
      next
    }
    group <- group[order(group$decision, method = "radix"), , drop = FALSE]
    out <- c(
      out,
      paste0("## ", if (nzchar(doc)) doc else "Not in a decision document"),
      "",
      .lock_table_md(group),
      ""
    )
  }
  if (!is.null(requirements)) {
    file <- file.path(repo, requirements)
    out <- c(out, paste0("## Requirements (", requirements, ")"), "")
    out <- if (file.exists(file)) {
      c(out, "```yaml", readLines(file, warn = FALSE), "```", "")
    } else {
      c(out, "Not found.", "")
    }
  }
  out
}

#' @rdname build_computation_lock
#' @export
lock_review_table <- format_lock_review
