# Run audit ---------------------------------------------------------------------
#
# A fixed catalogue of checks (C1-C11) of a run ledger against git, the
# targets store and the files on disk. A check with nothing to evaluate is NOT
# EVALUATED, never PASS.

.check_names <- c(
  C1 = "Code",
  C2 = "Ledger matches store",
  C3 = "Fresh",
  C4 = "Complete",
  C5 = "Inputs",
  C6 = "Decisions",
  C7 = "Records",
  C8 = "Provenance",
  C9 = "Engine",
  C10 = "Input stability",
  C11 = "Environment"
)

.items <- function(
  item = character(0),
  ok = logical(0),
  detail = character(0)
) {
  data.frame(item = item, ok = ok, detail = detail, stringsAsFactors = FALSE)
}

.item <- function(item, ok, detail = "") {
  ok <- isTRUE(ok)
  .items(item, ok, if (ok) "" else detail)
}

.bind_items <- function(x) {
  x <- Filter(Negate(is.null), x)
  if (!length(x)) .items() else do.call(rbind, x)
}

.check_result <- function(check, items, empty_reason) {
  n <- nrow(items)
  failed <- items[!items$ok, , drop = FALSE]
  status <- if (n == 0L) {
    "NOT EVALUATED"
  } else if (nrow(failed)) {
    "FAIL"
  } else {
    "PASS"
  }
  detail <- if (n == 0L) {
    empty_reason
  } else {
    if (nrow(failed)) paste0(failed$item, ": ", failed$detail) else character(0)
  }
  out <- data.frame(
    check = check,
    name = .check_names[[check]],
    status = status,
    n_evaluated = n,
    n_failed = nrow(failed),
    stringsAsFactors = FALSE
  )
  out$detail <- list(detail)
  out
}

# Stack one-row check results; built column by column so the `detail` list
# column survives.
.bind_results <- function(results) {
  out <- data.frame(
    check = vapply(results, function(r) r$check, ""),
    name = vapply(results, function(r) r$name, ""),
    status = vapply(results, function(r) r$status, ""),
    n_evaluated = vapply(results, function(r) r$n_evaluated, 1L),
    n_failed = vapply(results, function(r) r$n_failed, 1L),
    stringsAsFactors = FALSE
  )
  out$detail <- lapply(results, function(r) r$detail[[1]])
  out
}

.int_or_na <- function(x) if (.is_missing(x)) NA_integer_ else as.integer(x)

# C1 Code -----------------------------------------------------------------------

.check_snippet <- function(p, show) {
  label <- paste0(p$report, ":", p$id)
  file <- .as_chr(p$file)
  if (is.na(file) || .is_absolute(file)) {
    return(.item(label, FALSE, "the source file is not in the repository"))
  }
  lines <- show(file)
  if (is.null(lines)) {
    return(.item(
      label,
      FALSE,
      sprintf("%s is not tracked at the run's commit", file)
    ))
  }
  from <- .int_or_na(p$line_start)
  to <- .int_or_na(p$line_end)
  if (
    is.na(from) || is.na(to) || from < 1L || to > length(lines) || from > to
  ) {
    return(.item(label, FALSE, "the line range is missing or outside the file"))
  }
  if (!identical(paste(lines[from:to], collapse = "\n"), .as_chr(p$code))) {
    return(.item(
      label,
      FALSE,
      sprintf("%s:%d-%d differs from the recorded code", file, from, to)
    ))
  }
  fn_file <- .as_chr(p$function_file)
  fn_lines <- if (is.na(fn_file)) NULL else show(fn_file)
  if (is.null(fn_lines)) {
    return(.item(label, FALSE, "the enclosing function has no tracked source"))
  }
  fn_start <- .int_or_na(p$function_line_start)
  fn_end <- .int_or_na(p$function_line_end)
  # A named top-level definition, or a function expression (anonymous or
  # nested) spanning exactly the recorded lines under the recorded name.
  fn_name <- .as_chr(p$function_name)
  spans <- .spans_in_lines(fn_lines, fn_file)
  named <- spans$name == fn_name &
    spans$line_start == fn_start &
    spans$line_end == fn_end
  defs <- .function_defs(fn_lines)
  def_name <- ifelse(is.na(defs$name), "(anonymous function)", defs$name)
  any_fn <- def_name == fn_name &
    defs$line_start == fn_start &
    defs$line_end == fn_end
  .item(
    label,
    any(named %in% TRUE) || any(any_fn %in% TRUE),
    sprintf(
      "%s() is not defined at %s:%s-%s at the run's commit",
      .as_chr(p$function_name),
      fn_file,
      .as_chr(p$function_line_start),
      .as_chr(p$function_line_end)
    )
  )
}

.check_code <- function(ledger, repo) {
  sha <- .as_chr(ledger$code$sha)
  full_sha <- !is.na(sha) && grepl("^[0-9a-f]{40}$", sha)
  has_commit <- full_sha &&
    .git_ok(repo, c("cat-file", "-e", paste0(sha, "^{commit}")))
  items <- list(
    .item(
      "commit",
      has_commit,
      if (full_sha) {
        "the run's commit is not in this repository"
      } else {
        "the ledger's sha is not a full commit SHA"
      }
    ),
    .item(
      "clean tree",
      isTRUE(ledger$code$clean),
      "the run was made with uncommitted changes"
    )
  )
  if (has_commit) {
    cache <- new.env()
    show <- function(file) {
      if (!exists(file, envir = cache, inherits = FALSE)) {
        assign(
          file,
          tryCatch(
            .git(repo, c("show", paste0(sha, ":", file))),
            dctools_git_error = function(e) NULL
          ),
          envir = cache
        )
      }
      get(file, envir = cache, inherits = FALSE)
    }
    items <- c(items, lapply(ledger$provenance, .check_snippet, show = show))
  }
  .check_result("C1", .bind_items(items), "no commit recorded")
}

# C2 Ledger matches store -------------------------------------------------------

.check_store <- function(ledger, store) {
  meta <- .read_meta(store)
  progress <- .read_progress(store)
  in_ledger <- vapply(ledger$targets, function(t) .as_chr(t$name), "")
  items <- lapply(ledger$targets, function(t) {
    nm <- .as_chr(t$name)
    if (is.na(nm)) {
      return(.item("target", FALSE, "a ledger target has no name"))
    }
    row <- meta[meta$name == nm, , drop = FALSE]
    if (!nrow(row)) {
      return(.item(nm, FALSE, "not in the store"))
    }
    same <- c(
      command = identical(.as_chr(t$command), .as_chr(row$command[[1]])),
      depend = identical(.as_chr(t$depend), .as_chr(row$depend[[1]])),
      data = identical(.as_chr(t$data), .as_chr(row$data[[1]])),
      status = identical(.as_chr(t$status), .progress_of(progress, nm)),
      object_sha256 = identical(
        .as_chr(t$object_sha256),
        .sha256_file(.object_path(store, nm))
      )
    )
    # Schema 2: built only if the store shows it completed this run, and the
    # built run is its own origin; a reused target cannot claim this run.
    if ("built" %in% names(t)) {
      completed <- identical(.progress_of(progress, nm), "completed")
      origin <- .as_chr(t$origin_run_id)
      this_run <- identical(origin, .as_chr(ledger$run$run_id))
      same <- c(
        same,
        built = identical(isTRUE(t$built), completed) &&
          identical(this_run, completed)
      )
    }
    .item(
      nm,
      all(same),
      paste("differs:", paste(names(same)[!same], collapse = ", "))
    )
  })
  extra <- setdiff(meta$name, in_ledger)
  items <- c(
    items,
    lapply(extra, function(nm) {
      .item(nm, FALSE, "in the store but not in the ledger")
    })
  )
  .check_result("C2", .bind_items(items), "no targets in the ledger")
}

# C3 Fresh ----------------------------------------------------------------------

.check_fresh <- function(ledger, script, store) {
  has_recorded <- is.list(ledger$outdated)
  recorded <- unlist(ledger$outdated)
  now <- targets::tar_outdated(
    script = script,
    store = store,
    reporter = "silent"
  )
  .check_result(
    "C3",
    .bind_items(list(
      .item(
        "at run time",
        has_recorded && !length(recorded),
        if (has_recorded) {
          paste("outdated:", paste(recorded, collapse = ", "))
        } else {
          "the ledger does not record outdated targets"
        }
      ),
      .item(
        "now",
        !length(now),
        paste("outdated:", paste(now, collapse = ", "))
      )
    )),
    ""
  )
}

# C4 Complete -------------------------------------------------------------------

.check_complete <- function(store) {
  progress <- .read_progress(store)
  items <- lapply(seq_len(nrow(progress)), function(i) {
    .item(
      progress$name[[i]],
      !progress$progress[[i]] %in% c("errored", "canceled"),
      progress$progress[[i]]
    )
  })
  .check_result("C4", .bind_items(items), "no target progress recorded")
}

# C5 Inputs ---------------------------------------------------------------------

.check_inputs <- function(ledger) {
  files <- c(ledger$inputs, ledger$documents)
  items <- lapply(files, function(f) {
    path <- .as_chr(f$path)
    now <- .sha256_file(path)
    if (is.na(now)) {
      return(.item(path, FALSE, "missing"))
    }
    .item(
      path,
      identical(now, .as_chr(f$sha256)),
      "SHA-256 differs from the ledger"
    )
  })
  .check_result(
    "C5",
    .bind_items(items),
    "no inputs or documents in the ledger"
  )
}

# C6 Decisions ------------------------------------------------------------------

.check_decisions <- function(ledger) {
  links <- ledger$links
  if (!length(links)) {
    return(.check_result("C6", .items(), "no decision links in the ledger"))
  }
  status <- stats::setNames(
    vapply(ledger$targets, function(t) .as_chr(t$status), ""),
    vapply(ledger$targets, function(t) .as_chr(t$name), "")
  )
  ids <- unique(vapply(links, function(l) .as_chr(l$decision_id), ""))
  items <- lapply(ids, function(id) {
    rows <- Filter(function(l) identical(.as_chr(l$decision_id), id), links)
    targets <- vapply(rows, function(l) .as_chr(l$target), "")
    bad <- vapply(
      targets,
      function(t) {
        if (is.na(t)) {
          return("no target")
        }
        if (!t %in% names(status)) {
          return(paste(t, "is not in the run"))
        }
        if (!status[[t]] %in% c("completed", "skipped", "built")) {
          return(paste0(
            t,
            " was not built in this run (status ",
            if (is.na(status[[t]])) "none" else status[[t]],
            ")"
          ))
        }
        ""
      },
      ""
    )
    .item(id, all(bad == ""), paste(bad[bad != ""], collapse = "; "))
  })
  .check_result("C6", .bind_items(items), "no decision links in the ledger")
}

# C7 Records --------------------------------------------------------------------

# Every object a record's stamp names must be a reportable report that the
# audit loaded, at the hash the ledger records for it. What a record reads
# without stamping it is not covered.
.check_records <- function(ledger, store, reports) {
  if (!length(ledger$records)) {
    return(.check_result("C7", .items(), "no records in the ledger"))
  }
  objects <- stats::setNames(
    vapply(ledger$reportable, function(r) .as_chr(r$object_sha256), ""),
    vapply(ledger$reportable, function(r) .as_chr(r$name), "")
  )
  objects <- objects[names(objects) %in% names(reports)]
  items <- lapply(ledger$records, function(r) {
    path <- .as_chr(r$path)
    if (!identical(.sha256_file(path), .as_chr(r$sha256))) {
      return(.item(path, FALSE, "missing or changed since the run"))
    }
    stamps <- .parse_stamps(path)
    if (length(stamps) != 1L) {
      return(.item(
        path,
        FALSE,
        sprintf("%d stamps (expected 1)", length(stamps))
      ))
    }
    s <- stamps[[1]]
    run_id <- .as_chr(s$run_id)
    sha <- .as_chr(s$sha)
    problems <- c(
      if (is.na(run_id)) {
        "the stamp has no run id"
      } else if (!identical(run_id, .as_chr(ledger$run$run_id))) {
        "stamped with another run"
      },
      if (is.na(sha)) {
        "the stamp has no commit"
      } else if (!identical(sha, .as_chr(ledger$code$sha))) {
        "stamped with another commit"
      },
      if (
        !length(s$objects) || !is.list(s$objects) || is.null(names(s$objects))
      ) {
        "the stamp names no objects"
      },
      unlist(lapply(names(s$objects), function(nm) {
        recorded <- .as_chr(s$objects[[nm]])
        if (!nm %in% names(objects)) {
          paste(nm, "is not a reportable report")
        } else {
          in_store <- .sha256_file(.object_path(store, nm))
          if (is.na(recorded) || is.na(objects[[nm]]) || is.na(in_store)) {
            paste(nm, "has no hash")
          } else if (
            !identical(recorded, objects[[nm]]) ||
              !identical(recorded, in_store)
          ) {
            paste(nm, "differs from what the record read")
          }
        }
      }))
    )
    .item(path, !length(problems), paste(problems, collapse = "; "))
  })
  .check_result("C7", .bind_items(items), "no records in the ledger")
}

# C8 Provenance -----------------------------------------------------------------

.provenance_required <- c(
  "file",
  "line_start",
  "line_end",
  "code",
  "function_name",
  "function_file",
  "function_line_start",
  "function_line_end",
  "target"
)

# The ledger's paths are repo-relative, the report's absolute.
.same_path <- function(absolute, relative) {
  (is.na(absolute) && is.na(relative)) ||
    (!is.na(absolute) &&
      !is.na(relative) &&
      (identical(absolute, relative) ||
        endsWith(absolute, paste0("/", relative))))
}

.same_provenance <- function(report_p, ledger_p) {
  if (is.null(ledger_p)) {
    return(FALSE)
  }
  fields <- c(
    "line_start",
    "line_end",
    "code",
    "function_name",
    "function_line_start",
    "function_line_end",
    "target"
  )
  all(vapply(
    fields,
    function(f) {
      identical(.as_chr(report_p[[f]]), .as_chr(ledger_p[[f]]))
    },
    logical(1)
  )) &&
    .same_path(.as_chr(report_p$file), .as_chr(ledger_p$file)) &&
    .same_path(.as_chr(report_p$function_file), .as_chr(ledger_p$function_file))
}

.check_provenance <- function(ledger, reports) {
  # A reportable target with no loaded report (mistyped, never built, or
  # errored) would otherwise pass silently: it is a failure, not a skip.
  listed <- vapply(ledger$reportable, function(r) .as_chr(r$name), "")
  items <- lapply(setdiff(listed, names(reports)), function(nm) {
    .item(nm, FALSE, "reportable target not available")
  })
  if (!length(reports) && !length(items)) {
    return(.check_result("C8", .items(), "no reportable report was available"))
  }
  in_ledger <- list()
  for (p in ledger$provenance) {
    in_ledger[[paste0(.as_chr(p$report), ":", .as_chr(p$id))]] <- p
  }
  for (nm in names(reports)) {
    r <- reports[[nm]]
    for (id in c(names(r$counts), names(r$unprinted_counts))) {
      label <- paste0(nm, ":", id)
      p <- r$provenance[[id]]
      if (is.null(p)) {
        items[[length(items) + 1L]] <- .item(label, FALSE, "no provenance")
        next
      }
      missing <- .provenance_required[vapply(
        .provenance_required,
        function(f) .is_missing(p[[f]]),
        logical(1)
      )]
      if (length(missing)) {
        items[[length(items) + 1L]] <- .item(
          label,
          FALSE,
          paste("missing:", paste(missing, collapse = ", "))
        )
        next
      }
      items[[length(items) + 1L]] <- .item(
        label,
        .same_provenance(p, in_ledger[[label]]),
        "the ledger's provenance differs from the report's"
      )
    }
    for (u in r$unprovenanced) {
      items[[length(items) + 1L]] <- .item(
        paste0(nm, ":", basename(.as_chr(u$file)), ":", .as_chr(u$line_start)),
        FALSE,
        "a number was printed with no provenance"
      )
    }
  }
  .check_result("C8", .bind_items(items), "the reports hold no values")
}

# C9 Engine ---------------------------------------------------------------------

.check_engine <- function(ledger) {
  engine <- .dctools_engine()
  recorded_sha <- .as_chr(ledger$code$dctools_remote_sha)
  .check_result(
    "C9",
    .bind_items(list(
      .item(
        "installed from a pushed commit",
        !is.na(recorded_sha),
        "dctools has no RemoteSha: it was not installed from a pushed commit"
      ),
      .item(
        "same engine",
        !is.na(recorded_sha) &&
          identical(recorded_sha, .as_chr(engine$remote_sha)) &&
          identical(
            .as_chr(ledger$code$dctools_version),
            .as_chr(engine$version)
          ),
        "the audit did not run under the same dctools as the run"
      )
    )),
    ""
  )
}

# C10 Input stability ---------------------------------------------------------

.input_label <- function(entry) {
  if (isTRUE(entry$declared)) {
    .as_chr(entry$path)
  } else {
    sprintf("undeclared input file #%s", .as_chr(entry$undeclared_index))
  }
}

.check_input_stability <- function(ledger) {
  entries <- ledger$input_stability
  items <- if (is.list(entries)) {
    lapply(entries, function(e) {
      before <- .as_chr(e$sha256_before)
      after <- .as_chr(e$sha256_after)
      label <- .input_label(e)
      if (is.na(before)) {
        .item(
          label,
          FALSE,
          "not hashed before the run (list it in extra_inputs or put it under input_dirs)"
        )
      } else if (is.na(after)) {
        .item(label, FALSE, "missing when the ledger was written")
      } else if (!isTRUE(e$declared)) {
        .item(label, FALSE, "undeclared: not a file target or a declared input")
      } else {
        .item(label, identical(before, after), "changed during the run")
      }
    })
  }
  .check_result(
    "C10",
    .bind_items(items),
    "the ledger records no pre-run input digests (write it through run_targets_safe())"
  )
}

# C11 Environment -------------------------------------------------------------

# What library() would load: the first installed copy along the library path.
.installed_entry <- function(installed, package) {
  for (entry in installed) {
    if (identical(.as_chr(entry$package), package)) {
      return(entry)
    }
  }
  NULL
}

.check_environment <- function(ledger, repo) {
  env <- ledger$environment
  # The lock the run recorded (repo-relative); ledgers that predate the field
  # get the same search the ledger uses. `[[` and not `$`: `$` matches partially,
  # so in an older ledger `$renv_lock` would return `renv_lock_sha256`.
  recorded <- .as_chr(ledger$code[["renv_lock"]])
  lock_path <- if (.is_missing(recorded)) {
    .renv_lock_path(repo)
  } else {
    file.path(.git_root(repo), recorded)
  }
  reason <- if (!is.list(env)) {
    "the ledger records no environment"
  } else if (!file.exists(lock_path)) {
    "no renv.lock to compare the environment with"
  }
  if (!is.null(reason)) {
    return(.check_result("C11", .items(), reason))
  }
  lock <- jsonlite::read_json(lock_path)
  installed <- env$full$installed
  package_items <- lapply(names(lock$Packages), function(package) {
    want <- lock$Packages[[package]]
    have <- .installed_entry(installed, package)
    if (is.null(have)) {
      return(.item(package, FALSE, "in renv.lock but not installed"))
    }
    want_sha <- .as_chr(want$RemoteSha)
    have_sha <- .as_chr(have$remote_sha)
    if (!identical(.as_chr(want$Version), .as_chr(have$version))) {
      .item(
        package,
        FALSE,
        sprintf(
          "installed %s, renv.lock has %s",
          .as_chr(have$version),
          .as_chr(want$Version)
        )
      )
    } else if (!is.na(want_sha) && !identical(want_sha, have_sha)) {
      .item(package, FALSE, "installed from a different commit than renv.lock")
    } else {
      .item(package, TRUE)
    }
  })
  .check_result(
    "C11",
    .bind_items(c(
      list(
        .item(
          "renv.lock unchanged since the run",
          identical(
            .sha256_file(lock_path),
            .as_chr(ledger$code$renv_lock_sha256)
          ),
          "renv.lock differs from the one the run recorded"
        ),
        .item(
          "full environment recorded",
          is.list(installed),
          "the ledger records no installed packages"
        ),
        .item(
          "R version",
          identical(
            .as_chr(lock$R$Version),
            .as_chr(env$computational$r_version)
          ),
          sprintf(
            "ran under R %s, renv.lock has %s",
            .as_chr(env$computational$r_version),
            .as_chr(lock$R$Version)
          )
        )
      ),
      if (is.list(installed)) package_items
    )),
    ""
  )
}

.verdict <- function(status) {
  if (all(status == "PASS")) {
    "PASS"
  } else if (any(status == "FAIL")) {
    "FAIL"
  } else {
    "INCOMPLETE"
  }
}

#' Audit a pipeline run against its ledger
#'
#' Checks a ledger written by [write_run_ledger()] against git, the targets
#' store and the files on disk, with a fixed catalogue of checks:
#'
#' * **C1 Code**: the commit exists, the run was made from a clean tree, and
#'   every recorded code snippet and function span equals the code at that
#'   commit.
#' * **C2 Ledger matches store**: every target's hashes, status and stored
#'   object match the store.
#' * **C3 Fresh**: nothing was outdated at run time or is now.
#' * **C4 Complete**: no target errored or was canceled.
#' * **C5 Inputs**: every input and document still has its recorded SHA-256.
#' * **C6 Decisions**: every decision links to a target that was built.
#' * **C7 Records**: every rendered record is unchanged and stamped with this
#'   run and its commit, and every object its stamp names is an available
#'   reportable report at the ledger's hash.
#' * **C8 Provenance**: every reportable target is available, every reported
#'   value has complete provenance, and no number was printed without it.
#' * **C9 Engine**: dctools was installed from a pushed commit, and the
#'   audit ran under the same dctools as the run.
#' * **C10 Input stability**: every input hashed before the run has the same
#'   SHA-256 when the ledger was written, every input file target was hashed
#'   before the run, and no file under the input directories is undeclared.
#'   Endpoint hashing does not detect a file changed and restored during the
#'   run.
#' * **C11 Environment**: the run's R version and installed packages (the
#'   first copy on the library path) match `renv.lock`, including
#'   `RemoteSha` where the lockfile records one, and `renv.lock` is the one
#'   the run recorded. BLAS, LAPACK, locale and threads are recorded, not
#'   compared.
#'
#' **Built or reused.** Each target in the ledger records whether this run
#' built it and, for a reused target, the run that built it when an earlier
#' ledger shows it (`origin_run_id`). An unknown origin is recorded, not
#' failed: reuse with a known origin is a release requirement, not one for
#' every run.
#'
#' **Not covered.** Record content that does not come from a dctools report
#' (anything a record reads or computes without stamping it) is not checked.
#' Numbers enter a report through [record_count()] and its siblings; project
#' code that edits a report's internal fields directly is not detected, which
#' is a matter for code review (the provenance page points reviewers at the
#' code). C9 is computed by the installed dctools it vouches for; the
#' `RemoteSha` command in the verify-by-hand block is the independent check.
#'
#' A check with nothing to evaluate is `"NOT EVALUATED"`, never `"PASS"`.
#' Before any check, a reportable target that is not a masked dctools report
#' stops the audit (class `dctools_audit_unsafe_error`) and nothing is
#' written; so does a ledger whose run id is not `YYYYMMDD-HHMMSS` (class
#' `dctools_audit_run_id_error`). The audit is meant to run immediately
#' after the run, against the store that run produced. Writes `<run_id>.md`
#' (the verdict page) and
#' `<run_id>.provenance.md` (each reported value with the code that computed
#' it) next to the ledger.
#'
#' @param ledger_path Path to `<run_id>.json`.
#' @param store,script The targets store and script; default to the
#'   project's configuration.
#' @param repo The git repository.
#' @return A data frame, one row per check: `check`, `name`, `status`,
#'   `n_evaluated`, `n_failed`, `detail` (a list column of character
#'   vectors: the failed items, or why nothing was evaluated), with the
#'   overall verdict in `attr(, "verdict")`.
#' @seealso [write_run_ledger()], [run_targets_safe()].
#' @examples
#' \dontrun{
#' audit_run("output/runs/20261020-093000.json")
#' }
#' @export
audit_run <- function(ledger_path, store = NULL, script = NULL, repo = ".") {
  .require_pkgs(c("targets", "jsonlite", "digest"), "audit_run")
  if (is.null(store)) {
    store <- targets::tar_config_get("store")
  }
  if (is.null(script)) {
    script <- targets::tar_config_get("script")
  }
  ledger <- jsonlite::read_json(ledger_path, simplifyVector = FALSE)
  # The run id names the files written next to the ledger.
  run_id <- .as_chr(ledger$run$run_id)
  if (is.na(run_id) || !grepl(.run_id_pattern, run_id)) {
    stop(structure(
      class = c("dctools_audit_run_id_error", "error", "condition"),
      list(
        message = "the ledger's run id is not of the form YYYYMMDD-HHMMSS",
        call = NULL
      )
    ))
  }
  reportable <- vapply(ledger$reportable, function(r) .as_chr(r$name), "")
  reports <- .load_reportable(store, reportable)
  result <- .bind_results(list(
    .check_code(ledger, repo),
    .check_store(ledger, store),
    .check_fresh(ledger, script, store),
    .check_complete(store),
    .check_inputs(ledger),
    .check_decisions(ledger),
    .check_records(ledger, store, reports),
    .check_provenance(ledger, reports),
    .check_engine(ledger),
    .check_input_stability(ledger),
    .check_environment(ledger, repo)
  ))
  attr(result, "verdict") <- .verdict(result$status)
  .write_audit_files(ledger, result, reports, dirname(ledger_path))
  result
}
