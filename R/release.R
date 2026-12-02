# Release bundle -----------------------------------------------------------------
#
# Receipts, the candidate checklist and the manifest for one release candidate
# (architecture sections 4.3, 6.3, 12.3). Spec: biostat-support
# docs/superpowers/specs/2026-11-05-release-kit-design.md.

.requirements_schema_version <- 1L
.receipts_schema_version <- 1L
.checklist_schema_version <- 2L
.manifest_schema_version <- 2L

.receipt_checks <- c(
  "contract_checked",
  "execution_recorded",
  "extraction_rechecked",
  "reproduced",
  "disclosure_approved",
  "known_answer_checked",
  "diagnostics_checked",
  "document_linked"
)
# Checks added after requirements schema 1 shipped: an undeclared one is
# optional rather than a `requirements:missing` problem.
.receipt_check_defaults <- c(document_linked = "optional")
.requirement_levels <- c("required", "optional", "not_applicable")
.dispositions <- c("unresolved", "resolved", "accepted_limitation")
.audit_plans <- c("sap_and_results", "sap_only", "none")

.release_error <- function(message, class) {
  stop(structure(
    class = c(class, "dctools_release_error", "error", "condition"),
    list(message = message, call = NULL)
  ))
}

#' Allocate a release ID
#'
#' An opaque release ID, `rel-YYYYMMDD-xxxxxx` with six random lowercase
#' base-32 characters. It is allocated before the release run (so documents
#' can show it) and is never a commit hash or tag.
#'
#' @param date The date part.
#' @return A string.
#' @examples
#' allocate_release_id()
#' @export
allocate_release_id <- function(date = Sys.Date()) {
  alphabet <- c(letters, as.character(2:7))
  paste0(
    "rel-",
    format(as.Date(date), "%Y%m%d"),
    "-",
    paste(sample(alphabet, 6L, replace = TRUE), collapse = "")
  )
}

.release_id_pattern <- "^rel-[0-9]{8}-[a-z2-7]{6}$"

# The requirements and the problems that make them unusable for a release
# (each a nonwaivable `requirements:missing` blocker).
.read_requirements <- function(path, repo) {
  file <- file.path(repo, path)
  if (!file.exists(file)) {
    return(list(data = NULL, problems = paste0(path, " does not exist")))
  }
  data <- tryCatch(yaml::read_yaml(file), error = function(e) NULL)
  if (!is.list(data)) {
    return(list(data = NULL, problems = paste0(path, " is not a YAML mapping")))
  }
  problems <- character(0)
  if (
    !identical(
      as.integer(data$requirements_schema_version),
      .requirements_schema_version
    )
  ) {
    problems <- c(problems, "requirements_schema_version must be 1")
  }
  if (
    !is.character(data$release_approver) ||
      length(data$release_approver) != 1L ||
      !nzchar(data$release_approver)
  ) {
    problems <- c(problems, "release_approver must name one GitHub login")
  }
  if (!isTRUE(data$audit_plan %in% .audit_plans)) {
    problems <- c(
      problems,
      paste0("audit_plan must be one of ", paste(.audit_plans, collapse = ", "))
    )
  }
  checks <- data$checks
  for (check in names(.receipt_check_defaults)) {
    if (is.list(checks) || is.null(checks)) {
      if (is.null(checks[[check]])) {
        checks[[check]] <- .receipt_check_defaults[[check]]
      }
    }
  }
  data$checks <- checks
  for (check in .receipt_checks) {
    level <- checks[[check]]
    if (is.null(level)) {
      problems <- c(problems, paste0("check ", check, " is not declared"))
    } else if (!isTRUE(level %in% .requirement_levels)) {
      problems <- c(
        problems,
        paste0("check ", check, " must be required, optional or not_applicable")
      )
    } else if (identical(level, "not_applicable")) {
      reason <- data$not_applicable_reasons[[check]]
      if (!is.character(reason) || !nzchar(reason)) {
        problems <- c(
          problems,
          paste0("check ", check, " is not_applicable without a reason")
        )
      }
    }
  }
  unknown <- setdiff(names(checks), .receipt_checks)
  if (length(unknown)) {
    problems <- c(
      problems,
      paste0("unknown checks: ", paste(sort(unknown), collapse = ", "))
    )
  }
  list(data = data, problems = problems)
}

# The unresolved-item inventory, read from the decision documents (design
# 3.7), and the problems that make it unusable (each a nonwaivable
# `inventory:invalid` blocker).
.read_inventory <- function(documents, requirements, repo) {
  if (is.null(documents)) {
    documents <- tryCatch(
      .declared_documents(repo, requirements),
      dctools_decision_error = function(e) e
    )
    if (inherits(documents, "condition")) {
      return(list(
        items = list(),
        documents = character(0),
        problems = conditionMessage(documents)
      ))
    }
  }
  res <- tryCatch(
    .open_items(documents, repo),
    dctools_decision_error = function(e) e
  )
  if (inherits(res, "condition")) {
    return(list(
      items = list(),
      documents = documents,
      problems = conditionMessage(res)
    ))
  }
  items <- lapply(seq_len(nrow(res$items)), function(i) {
    it <- res$items[i, , drop = FALSE]
    list(
      id = it$id,
      title = it$title,
      owner = if (is.na(it$owner)) "" else it$owner,
      disposition = it$disposition,
      source = it$source,
      location = paste0(it$document, ":", it$line)
    )
  })
  list(items = items, documents = documents, problems = res$problems)
}

# The lock's coverage items and its values read from the config: a waivable
# blocker each (design 3.2 and 3.8).
# A reason as an ID part: lower case, runs of anything but letters and
# digits as one hyphen.
.reason_slug <- function(reason) {
  gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", tolower(reason)))
}

.lock_coverage_blockers <- function(lock) {
  if (is.null(lock)) {
    return(list())
  }
  out <- list()
  ids <- character(0)
  add <- function(id, reason) {
    n <- sum(ids == id)
    ids <<- c(ids, id)
    if (n) {
      id <- paste0(id, "#", n + 1L)
    }
    out <<- c(out, list(.blocker(id, reason, FALSE)))
  }
  for (e in lock$entries) {
    where <- paste0(
      e$decision_id,
      if (!is.null(e$target)) paste0("/", e$target)
    )
    if (isTRUE(e$call_status %in% c("no_target", "unlinked"))) {
      reason <- if (!is.null(e$reason)) {
        e$reason
      } else if (identical(e$call_status, "no_target")) {
        "no target is linked to this decision"
      } else {
        "unlinked"
      }
      # Keyed by the reason, not by order, so an acceptance stays on the
      # item it was written for when other items come or go.
      add(
        paste0(
          "lock:",
          e$call_status,
          ":",
          where,
          if (!is.null(e$reason)) paste0(":", .reason_slug(e$reason))
        ),
        paste0("lock coverage: ", reason)
      )
    }
    for (a in e$arguments) {
      if (identical(a$status, "unresolved") && identical(a$reason, "config")) {
        add(
          paste0("lock:config:", where, "/", a$config_key),
          paste0(
            "lock: ",
            a$expression,
            " reads the config, which is not a settings channel"
          )
        )
      }
    }
  }
  out
}

# The latest plan-v* tag that is an ancestor of HEAD, or NULL.
.plan_tag <- function(repo) {
  tags <- tryCatch(
    .git(
      repo,
      c("tag", "--merged", "HEAD", "--list", "plan-v*", "--sort=-v:refname")
    ),
    error = function(e) character(0)
  )
  tags <- tags[nzchar(tags)]
  if (length(tags)) tags[[1]] else NULL
}

# Files changed between the plan tag and HEAD: path, area (top-level
# directory) and line counts. Names and counts only, never content.
.changed_files <- function(tag, repo) {
  lines <- .git(repo, c("diff", "--numstat", "--no-renames", tag, "HEAD"))
  lines <- lines[nzchar(lines)]
  lapply(strsplit(lines, "\t", fixed = TRUE), function(p) {
    path <- p[3]
    list(
      path = path,
      area = if (grepl("/", path, fixed = TRUE)) {
        sub("/.*$", "", path)
      } else {
        "(root)"
      },
      added = if (p[1] == "-") NULL else as.integer(p[1]),
      deleted = if (p[2] == "-") NULL else as.integer(p[2])
    )
  })
}

# The test_that() blocks of a test file's text, by description: the code
# parsed without source references (for comparison), and its counts of
# expectations and skips. `top_skips` counts skip calls outside any block.
.test_blocks <- function(text) {
  exprs <- tryCatch(
    parse(text = text, keep.source = FALSE),
    error = function(e) NULL
  )
  if (is.null(exprs)) {
    return(NULL)
  }
  blocks <- list()
  top_skips <- 0L
  for (e in exprs) {
    fn <- if (is.call(e)) .lock_call_name(e) else NULL
    if (
      isTRUE(fn %in% c("test_that", "testthat::test_that")) &&
        length(e) >= 3L &&
        is.character(e[[2]])
    ) {
      blocks[[e[[2]]]] <- list(
        code = paste(deparse(e[[3]], width.cutoff = 500L), collapse = "\n"),
        expectations = .count_calls(e[[3]], "^expect_"),
        skips = .count_calls(e[[3]], "^skip")
      )
    } else {
      top_skips <- top_skips + .count_calls(e, "^skip")
    }
  }
  list(blocks = blocks, top_skips = top_skips)
}

.count_calls <- function(expr, pattern) {
  if (!is.call(expr)) {
    return(0L)
  }
  head <- expr[[1]]
  name <- if (is.name(head)) {
    as.character(head)
  } else if (
    is.call(head) && length(head) == 3L && identical(head[[1]], as.name("::"))
  ) {
    as.character(head[[3]])
  } else {
    ""
  }
  n <- as.integer(grepl(pattern, name))
  for (k in seq_along(expr)) {
    # An empty argument (as in `x[, 1]`) cannot be passed on.
    if (identical(expr[[k]], quote(expr = ))) {
      next
    }
    n <- n + .count_calls(expr[[k]], pattern)
  }
  n
}

.test_id <- function(path, desc = NULL) {
  if (is.null(desc)) {
    return(paste0("test:", path))
  }
  slug <- gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", tolower(desc)))
  paste0("test:", path, ":", substr(slug, 1L, 60L))
}

# Changes to the builder's tests (tests/testthat/) since the plan tag: each
# removed or modified test_that() block, and each file-level skip added, is a
# waivable blocker (design 4.1, audit AUD-010).
.test_changes <- function(tag, files, repo) {
  changes <- list()
  add <- function(id, path, block, what) {
    changes[[length(changes) + 1L]] <<- list(
      id = id,
      path = path,
      block = block,
      change = what
    )
  }
  for (f in files) {
    path <- f$path
    if (!startsWith(path, "tests/testthat/") || !grepl("\\.[Rr]$", path)) {
      next
    }
    old_text <- .git_text(repo, tag, path)
    new_text <- .git_text(repo, "HEAD", path)
    old <- if (is.null(old_text)) {
      list(blocks = list(), top_skips = 0L)
    } else {
      .test_blocks(old_text)
    }
    new <- if (is.null(new_text)) {
      list(blocks = list(), top_skips = 0L)
    } else {
      .test_blocks(new_text)
    }
    if (is.null(new)) {
      add(.test_id(path), path, NULL, "does not parse")
      next
    }
    if (is.null(old)) {
      next
    }
    if (new$top_skips > old$top_skips) {
      add(
        .test_id(path),
        path,
        NULL,
        sprintf(
          "file-level skip added (%d -> %d)",
          old$top_skips,
          new$top_skips
        )
      )
    }
    for (desc in names(old$blocks)) {
      o <- old$blocks[[desc]]
      n <- new$blocks[[desc]]
      if (is.null(n)) {
        add(.test_id(path, desc), path, desc, "removed")
        next
      }
      if (identical(o$code, n$code)) {
        next
      }
      what <- "modified"
      if (n$expectations < o$expectations) {
        what <- c(
          what,
          sprintf(
            "fewer expectations (%d -> %d)",
            o$expectations,
            n$expectations
          )
        )
      }
      if (n$skips > o$skips) {
        what <- c(what, sprintf("skip added (%d -> %d)", o$skips, n$skips))
      }
      add(.test_id(path, desc), path, desc, paste(what, collapse = "; "))
    }
  }
  changes
}

# The changes since the latest plan-v* tag (design 4.1, AUD-010): changed
# files by area, the lock diff against the plan's lock, and test changes.
.changes_since_plan <- function(tag, lock_now, lock_path, repo) {
  if (is.null(tag)) {
    return(NULL)
  }
  files <- .changed_files(tag, repo)
  lock_changes <- NULL
  lock_note <- NULL
  if (!is.null(lock_now)) {
    baseline <- tryCatch(
      read_computation_lock(lock_path, ref = tag, repo = repo),
      error = function(e) NULL
    )
    if (is.null(baseline)) {
      lock_note <- paste0("no lock at ", tag)
    } else {
      rows <- .lock_rows(lock_now, baseline)
      rows <- rows[nzchar(rows$change), , drop = FALSE]
      lock_changes <- lapply(seq_len(nrow(rows)), function(i) {
        list(
          decision = rows$decision[i],
          target = rows$target[i],
          setting = rows$setting[i],
          change = rows$change[i]
        )
      })
    }
  }
  list(
    tag = tag,
    files = files,
    lock_changes = if (is.null(lock_changes)) list() else lock_changes,
    lock_note = lock_note,
    test_changes = .test_changes(tag, files, repo)
  )
}

.changes_md <- function(changes, cell) {
  lines <- c("## Changes since the plan", "")
  if (is.null(changes)) {
    return(c(
      lines,
      "No plan-v* baseline: no plan-v* tag is an ancestor of A, so there is nothing to compare.",
      ""
    ))
  }
  lines <- c(
    lines,
    paste0("Compared with `", changes$tag, "`."),
    "",
    "### Files changed, by area",
    ""
  )
  if (length(changes$files)) {
    areas <- vapply(changes$files, `[[`, "", "area")
    for (area in sort(unique(areas), method = "radix")) {
      lines <- c(
        lines,
        paste0("**", area, "**"),
        "",
        "| File | Added | Deleted |",
        "| --- | --- | --- |"
      )
      for (f in changes$files[areas == area]) {
        lines <- c(
          lines,
          sprintf(
            "| %s | %s | %s |",
            cell(f$path),
            if (is.null(f$added)) "binary" else f$added,
            if (is.null(f$deleted)) "binary" else f$deleted
          )
        )
      }
      lines <- c(lines, "")
    }
  } else {
    lines <- c(lines, "None.", "")
  }
  lines <- c(lines, "### Lock changes", "")
  if (!is.null(changes$lock_note)) {
    lines <- c(lines, paste0(changes$lock_note, "."), "")
  } else if (length(changes$lock_changes)) {
    lines <- c(
      lines,
      "| Decision | Target | Setting | Change |",
      "| --- | --- | --- | --- |",
      vapply(
        changes$lock_changes,
        function(r) {
          sprintf(
            "| %s | %s | %s | %s |",
            cell(r$decision),
            cell(r$target),
            cell(r$setting),
            cell(r$change)
          )
        },
        ""
      ),
      ""
    )
  } else {
    lines <- c(lines, "None.", "")
  }
  lines <- c(lines, "### Test changes (tests/testthat/)", "")
  if (length(changes$test_changes)) {
    lines <- c(
      lines,
      "| ID | Change |",
      "| --- | --- |",
      vapply(
        changes$test_changes,
        function(t) sprintf("| %s | %s |", cell(t$id), cell(t$change)),
        ""
      ),
      ""
    )
  } else {
    lines <- c(lines, "None.", "")
  }
  lines
}

.receipt <- function(check, outcome, reason = NULL, evidence = character(0)) {
  list(
    check = check,
    outcome = outcome,
    reason = reason,
    evidence = I(evidence)
  )
}

.known_answer_receipt <- function(dirs, repo) {
  if (!length(dirs)) {
    return(.receipt(
      "known_answer_checked",
      "not_run",
      "no known_answer_tests declared"
    ))
  }
  .require_pkgs(c("callr", "testthat"), "build_release_bundle")
  per_dir <- lapply(dirs, function(d) {
    path <- file.path(repo, d)
    if (!dir.exists(path)) {
      return(list(status = "missing", reason = paste0(d, ": missing")))
    }
    # test_dir() reads only the top level of a directory (audit AUD-032).
    tests <- list.files(path, pattern = "^test.*\\.[rR]$", recursive = TRUE)
    if (any(dirname(tests) != ".")) {
      return(list(
        status = "fail",
        reason = paste0(
          "test files in subdirectories of ",
          d,
          " are not run by test_dir(); move them to the top level"
        )
      ))
    }
    res <- tryCatch(
      callr::r(
        function(dir) {
          r <- as.data.frame(testthat::test_dir(
            dir,
            reporter = "silent",
            stop_on_failure = FALSE,
            load_package = "none"
          ))
          # testthat's `nb` counts a skip as an expectation, and an empty
          # test is reported as a skip, so the expectations made are the
          # passed and failed ones.
          made <- r$passed + r$failed
          c(
            n = nrow(r),
            expectations = sum(made),
            skipped = sum(r$skipped),
            no_expectation = sum(made == 0),
            failed = sum(r$failed),
            error = sum(r$error)
          )
        },
        args = list(dir = normalizePath(path)),
        wd = normalizePath(repo),
        show = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(res)) {
      return(list(status = "error", reason = paste0(d, ": error")))
    }
    if (res[["n"]] == 0) {
      return(list(status = "empty", reason = paste0(d, ": empty")))
    }
    counts <- sprintf(
      "%d tests, %d expectations, %d skipped, %d without an expectation",
      as.integer(res[["n"]]),
      as.integer(res[["expectations"]]),
      as.integer(res[["skipped"]]),
      as.integer(res[["no_expectation"]])
    )
    if (res[["failed"]] > 0 || res[["error"]] > 0) {
      list(
        status = "fail",
        reason = sprintf(
          "%s: fail, %d failed and %d errored (%s)",
          d,
          as.integer(res[["failed"]]),
          as.integer(res[["error"]]),
          counts
        )
      )
    } else if (res[["skipped"]] > 0 || res[["no_expectation"]] > 0) {
      list(
        status = "not_established",
        reason = sprintf(
          "%s: %d of %d tests skipped, %d of %d tests without an expectation (%s)",
          d,
          as.integer(res[["skipped"]]),
          as.integer(res[["n"]]),
          as.integer(res[["no_expectation"]]),
          as.integer(res[["n"]]),
          counts
        )
      )
    } else {
      list(status = "pass", reason = paste0(d, ": ", counts))
    }
  })
  status <- vapply(per_dir, `[[`, "", "status")
  reason <- paste(vapply(per_dir, `[[`, "", "reason"), collapse = "; ")
  outcome <- if (all(status == "pass")) {
    "pass"
  } else if (any(status == "fail")) {
    "fail"
  } else {
    "not_established"
  }
  .receipt("known_answer_checked", outcome, reason)
}

.release_receipts <- function(audit, lock, requirements, repo, script) {
  verdict <- attr(audit, "verdict")
  execution <- switch(
    verdict,
    PASS = .receipt(
      "execution_recorded",
      "pass",
      NULL,
      c("run/audit.md", "run/ledger.json")
    ),
    FAIL = .receipt(
      "execution_recorded",
      "fail",
      "the run audit's verdict is FAIL",
      c("run/audit.md")
    ),
    .receipt(
      "execution_recorded",
      "not_established",
      paste0("the run audit's verdict is ", verdict),
      c("run/audit.md")
    )
  )
  contract <- if (is.null(lock)) {
    .receipt(
      "contract_checked",
      "not_run",
      "the project has no computation lock"
    )
  } else {
    ok <- tryCatch(
      check_computation_lock(
        lock$links,
        config = lock$config,
        documents = lock$documents,
        path = if (is.null(lock$path)) {
          "contracts/computation.lock"
        } else {
          lock$path
        },
        script = script,
        repo = repo
      ),
      dctools_lock_mismatch = function(e) FALSE
    )
    if (isTRUE(ok)) {
      .receipt(
        "contract_checked",
        "pass",
        "the committed lock matches the source"
      )
    } else {
      .receipt(
        "contract_checked",
        "fail",
        "the committed lock differs from the lock regenerated from source"
      )
    }
  }
  known <- .known_answer_receipt(
    as.character(unlist(requirements$known_answer_tests)),
    repo
  )
  receipts <- list(
    contract,
    execution,
    .receipt(
      "extraction_rechecked",
      "not_established",
      "no supported extraction check in this dctools version"
    ),
    .receipt("reproduced", "not_run", "no identified prior run"),
    .receipt(
      "disclosure_approved",
      "not_run",
      "decided in the release approval"
    ),
    known,
    .receipt(
      "diagnostics_checked",
      "not_established",
      "no supported diagnostics check in this dctools version"
    ),
    .receipt(
      "document_linked",
      "not_established",
      "no report target check in this dctools version: read each deliverable"
    )
  )
  # A check the requirements declare not applicable is not run, for their reason.
  lapply(receipts, function(r) {
    if (
      identical(requirements$checks[[r$check]], "not_applicable") &&
        is.character(requirements$not_applicable_reasons[[r$check]])
    ) {
      return(.receipt(
        r$check,
        "not_run",
        paste0(
          "not applicable: ",
          requirements$not_applicable_reasons[[r$check]]
        )
      ))
    }
    r
  })
}

.blocker <- function(id, reason, nonwaivable) {
  list(id = id, reason = reason, nonwaivable = nonwaivable)
}

.release_checklist <- function(
  receipts,
  requirements,
  unresolved,
  audit,
  deliverables_missing,
  repo,
  coverage = list(),
  plan_tag = NULL,
  changes = NULL,
  deliverables_unrecorded = character(0)
) {
  blockers <- list()
  req <- requirements$data
  for (p in requirements$problems) {
    blockers <- c(blockers, list(.blocker("requirements:missing", p, TRUE)))
  }
  for (p in unresolved$problems) {
    blockers <- c(blockers, list(.blocker("inventory:invalid", p, TRUE)))
  }
  checks <- lapply(receipts, function(r) {
    level <- if (is.null(req$checks[[r$check]])) {
      "undeclared"
    } else {
      req$checks[[r$check]]
    }
    list(
      check = r$check,
      requirement = level,
      outcome = r$outcome,
      reason = r$reason
    )
  })
  for (ck in checks) {
    if (
      identical(ck$requirement, "required") &&
        ck$outcome != "pass" &&
        ck$check != "disclosure_approved"
    ) {
      blockers <- c(
        blockers,
        list(.blocker(
          paste0("check:", ck$check),
          paste0(
            "required check is ",
            ck$outcome,
            if (!is.null(ck$reason)) paste0(": ", ck$reason) else ""
          ),
          FALSE
        ))
      )
    }
  }
  status <- stats::setNames(audit$status, audit$check)
  for (chk in c("C5", "C10")) {
    if (identical(unname(status[chk]), "FAIL")) {
      blockers <- c(
        blockers,
        list(.blocker(
          "inputs:unidentified",
          paste0(
            "audit check ",
            chk,
            " failed: the release inputs are not identified"
          ),
          TRUE
        ))
      )
    }
  }
  for (d in deliverables_missing) {
    blockers <- c(
      blockers,
      list(.blocker("deliverable:missing", paste0(d, " does not exist"), TRUE))
    )
  }
  for (d in deliverables_unrecorded) {
    blockers <- c(
      blockers,
      list(.blocker(
        paste0("deliverable:unrecorded:", d),
        paste0(
          d,
          " is not among the run ledger's records: nothing ties it to the run"
        ),
        FALSE
      ))
    )
  }
  # Every item not resolved blocks, waivably: an open chunk still unresolved
  # or an accepted limitation (cleared only by an accept: entry in the
  # approval), and every decision, check or counts chunk not decided.
  items <- unresolved$items
  for (it in items) {
    if (!identical(it$disposition, "resolved")) {
      blockers <- c(
        blockers,
        list(.blocker(
          paste0("item:", it$id),
          if (identical(it$disposition, "accepted_limitation")) {
            "accepted_limitation: cleared only by an accept: entry in the release approval"
          } else {
            it$disposition
          },
          FALSE
        ))
      )
    }
  }
  blockers <- c(blockers, coverage)
  if (is.null(plan_tag)) {
    blockers <- c(
      blockers,
      list(.blocker(
        "plan:missing",
        "no plan-v* tag is an ancestor of A: the decided settings were never ratified",
        FALSE
      ))
    )
  }
  for (t in changes$test_changes) {
    blockers <- c(
      blockers,
      list(.blocker(
        t$id,
        paste0("test changed since ", plan_tag, ": ", t$change),
        FALSE
      ))
    )
  }
  list(
    checklist_schema_version = .checklist_schema_version,
    release_scope = if (is.null(req$release_scope)) NULL else req$release_scope,
    checks = checks,
    unresolved_items = items,
    blockers = blockers,
    changes_since_plan = changes,
    information = list(
      plan_tag = plan_tag,
      decision_documents = I(unresolved$documents),
      audit_plan = if (is.null(req$audit_plan)) NULL else req$audit_plan,
      audit_rationale = if (is.null(req$audit_rationale)) {
        NULL
      } else {
        req$audit_rationale
      },
      audit_tests_present = dir.exists(file.path(repo, "tests", "audit")),
      deliverables = I(as.character(unlist(req$deliverables)))
    )
  )
}

.checklist_md <- function(checklist, release_id) {
  cell <- function(x) gsub("|", "\\|", if (is.null(x)) "" else x, fixed = TRUE)
  lines <- c(
    paste0("# Candidate checklist: ", release_id),
    "",
    paste0("Scope: ", cell(checklist$release_scope)),
    "",
    "This checklist proposes no acceptances. The release approver decides each blocker in the approval.",
    "",
    "## Checks",
    "",
    "| Check | Requirement | Outcome | Reason |",
    "| --- | --- | --- | --- |",
    vapply(
      checklist$checks,
      function(c) {
        sprintf(
          "| %s | %s | %s | %s |",
          c$check,
          c$requirement,
          c$outcome,
          cell(c$reason)
        )
      },
      ""
    ),
    "",
    "## Unresolved items",
    ""
  )
  if (length(checklist$unresolved_items)) {
    lines <- c(
      lines,
      "| ID | Where | Title | Owner | Disposition |",
      "| --- | --- | --- | --- | --- |",
      vapply(
        checklist$unresolved_items,
        function(it) {
          sprintf(
            "| %s | %s | %s | %s | %s |",
            it$id,
            cell(it$location),
            cell(it$title),
            cell(it$owner),
            it$disposition
          )
        },
        ""
      )
    )
  } else {
    lines <- c(lines, "None recorded in the decision documents.")
  }
  lines <- c(lines, "", "The inventory cannot list an item nobody wrote down.")
  lines <- c(lines, "", "## Blockers", "")
  if (length(checklist$blockers)) {
    lines <- c(
      lines,
      "| ID | Reason | Nonwaivable |",
      "| --- | --- | --- |",
      vapply(
        checklist$blockers,
        function(b) {
          sprintf(
            "| %s | %s | %s |",
            b$id,
            cell(b$reason),
            if (b$nonwaivable) "yes" else "no"
          )
        },
        ""
      )
    )
  } else {
    lines <- c(lines, "None.")
  }
  info <- checklist$information
  c(
    lines,
    "",
    .changes_md(checklist$changes_since_plan, cell),
    "## Information (not a gate)",
    "",
    paste0(
      "- Plan tag: ",
      if (is.null(info$plan_tag)) "none" else info$plan_tag
    ),
    paste0(
      "- Decision documents: ",
      if (length(info$decision_documents)) {
        paste(unlist(info$decision_documents), collapse = ", ")
      } else {
        "none"
      }
    ),
    paste0(
      "- Audit plan: ",
      cell(info$audit_plan),
      if (!is.null(info$audit_rationale)) {
        paste0(" (", cell(info$audit_rationale), ")")
      } else {
        ""
      }
    ),
    paste0(
      "- tests/audit/ present: ",
      if (isTRUE(info$audit_tests_present)) "yes" else "no"
    ),
    vapply(
      as.character(unlist(info$deliverables)),
      function(d) {
        paste0("- ", cell(d), ": numbers not checked by tooling; read it.")
      },
      "",
      USE.NAMES = FALSE
    ),
    ""
  )
}

.write_json_file <- function(x, path) {
  writeChar(
    paste0(
      jsonlite::toJSON(
        x,
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null",
        na = "null",
        digits = NA
      ),
      "\n"
    ),
    path,
    eos = NULL,
    useBytes = TRUE
  )
}

.bundle_files <- function(dir) {
  files <- sort(
    list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE),
    method = "radix"
  )
  files[files != "manifest.json"]
}

# The manifest, written last: every bundle file but itself, with its SHA-256.
.write_manifest <- function(
  bundle_rel,
  release_id,
  run_id,
  analysis_commit,
  requirements,
  documents
) {
  files <- .bundle_files(bundle_rel)
  manifest <- list(
    manifest_schema_version = .manifest_schema_version,
    release_id = release_id,
    run_id = run_id,
    analysis_commit = analysis_commit,
    # As git stores them at A (byte for byte on every platform).
    requirements_sha256 = .git_blob_sha256(".", analysis_commit, requirements),
    documents = lapply(documents, function(p) {
      list(path = p, sha256 = .git_blob_sha256(".", analysis_commit, p))
    }),
    artifacts = lapply(files, function(f) {
      list(path = f, sha256 = .sha256_file(file.path(bundle_rel, f)))
    })
  )
  path <- file.path(bundle_rel, "manifest.json")
  .write_json_file(manifest, path)
  path
}

#' Build a release candidate bundle
#'
#' Writes `evidence/releases/<release_id>/` for the release candidate run
#' (architecture section 12.3, steps 1 and 2): the run's exported evidence,
#' receipts, the candidate checklist, byte copies of the declared
#' deliverables, and the manifest, written last.
#'
#' **Receipts** are computed here, never supplied: `execution_recorded` from
#' [audit_run()] on the run's ledger, `contract_checked` from
#' [check_computation_lock()], `known_answer_checked` from
#' `testthat::test_dir()` on each `known_answer_tests` directory (in a
#' separate R process; a directory where any test skipped or made no
#' expectation is `not_established`, a directory with a `test*.R` file in a
#' subdirectory (which `test_dir()` does not run) is `fail`, and the reason
#' gives the counts of tests, expectations and skips). Deliverables are copied byte for byte and
#' not inspected. `extraction_rechecked`, `diagnostics_checked` and
#' `document_linked` are `not_established` in this version,
#' `reproduced` is `not_run` (no identified prior run), and
#' `disclosure_approved` is `not_run` because the release approval decides it.
#'
#' **The unresolved items** are read from the decision documents (see
#' [read_open_items()]): every decision, check or counts chunk that is not
#' `decided`, and every `kind: open` chunk, each keyed by its chunk label.
#'
#' **The checklist** lists each check with its requirement and outcome, the
#' unresolved items, the blockers and the changes since the plan, and
#' proposes no acceptances. Waivable blockers: a required check that did not
#' pass; each item that is not resolved (`item:<label>`: a `kind: open`
#' chunk still `unresolved` or an `accepted_limitation`, which only an
#' `accept:` entry in the release approval clears, and every decision or
#' check chunk that is not `decided`); each of the lock's coverage items
#' (`no_target` and `unlinked` entries, including a description citing a
#' label no chunk has; the ID is `lock:<status>:<decision>[/<target>]`, then
#' `:<reason>` as a slug when the entry has a reason, so an acceptance stays
#' with its item) and each value it lists as read from the config
#' (`lock:config:...`); no `plan-v*` tag that is an ancestor of A; and each
#' change to the builder's tests
#' since the latest `plan-v*` tag (a `test_that()` block removed or
#' modified, with fewer expectations or an added skip noted, or a
#' file-level skip added); and each declared deliverable that is not among
#' the run ledger's records (`deliverable:unrecorded:<path>`). Nonwaivable: missing or invalid requirements, an
#' inventory that cannot be read (no declared decision documents, a missing
#' document, a label used twice, an unreadable open item), failed input
#' checks (audit C5 or C10) and a missing deliverable. Its information
#' section has one line per declared deliverable saying its numbers were not
#' checked by tooling.
#'
#' **The changes since the plan** compare A with the latest `plan-v*` tag:
#' the files changed, grouped by top-level directory, with line counts only;
#' the lock's changes against the lock at the tag; and the test changes
#' above. With no `plan-v*` tag the section says there is no `plan-v*`
#' baseline.
#'
#' **The manifest** lists the release and run IDs, the analysis commit A,
#' the digests of the requirements and of each decision document (as git
#' stores them at A), and every bundle file with its SHA-256. It does not hash itself and names no evidence commit,
#' approval or tag. Its own SHA-256 is the digest the approval and tag repeat.
#'
#' The build stops (class `dctools_release_error`) unless HEAD is A, the
#' working tree is clean apart from the ledger directory and the bundle, the
#' run was ledgered from a clean tree at A, and the bundle directory does not
#' exist yet.
#'
#' @param release_id From [allocate_release_id()].
#' @param ledger_path The release run's ledger (`<run_id>.json`).
#' @param lock `NULL` when the project has no computation lock, or a list
#'   with the arguments the project passes to [check_computation_lock()]
#'   (`links`, `config`, `documents` and `path`, each optional: `list()`
#'   takes the defaults).
#' @param requirements Path, relative to `repo`, of the requirements
#'   (`contracts/requirements.yml`).
#' @param documents The decision documents the inventory is read from and
#'   the manifest hashes; `NULL` for the `decision_documents` the
#'   requirements declare.
#' @param store,script The targets store and script; default to the
#'   project's configuration.
#' @param repo The project root (a git repository).
#' @return Invisibly, a list with the bundle directory, the manifest path and
#'   the manifest's SHA-256.
#' @seealso [allocate_release_id()], [export_run_evidence()].
#' @export
build_release_bundle <- function(
  release_id,
  ledger_path,
  lock = NULL,
  requirements = "contracts/requirements.yml",
  documents = NULL,
  store = NULL,
  script = NULL,
  repo = "."
) {
  .require_pkgs(
    c("targets", "jsonlite", "digest", "yaml"),
    "build_release_bundle"
  )
  if (
    !is.character(release_id) ||
      length(release_id) != 1L ||
      !grepl(.release_id_pattern, release_id)
  ) {
    .release_error(
      "release_id must come from allocate_release_id()",
      "dctools_release_id_error"
    )
  }
  ledger_path <- normalizePath(ledger_path, mustWork = TRUE)
  old_wd <- setwd(repo)
  on.exit(setwd(old_wd), add = TRUE)
  repo <- "."
  if (is.null(store)) {
    store <- targets::tar_config_get("store")
  }
  if (is.null(script)) {
    script <- targets::tar_config_get("script")
  }
  bundle_rel <- file.path("evidence", "releases", release_id)
  if (dir.exists(bundle_rel)) {
    .release_error(
      paste0(bundle_rel, " already exists; release evidence is append-only"),
      "dctools_release_exists_error"
    )
  }
  ledger <- jsonlite::read_json(ledger_path, simplifyVector = FALSE)
  head <- .git_head(repo)
  ledger_dir <- .ledger_dir_in_repo(dirname(ledger_path), repo)
  dirty <- .git_dirty_files(repo, ledger_dir)
  if (length(dirty)) {
    .release_error(
      "the working tree has uncommitted changes; a release is built from a committed A",
      "dctools_release_dirty_error"
    )
  }
  if (
    !identical(.as_chr(ledger$code$sha), head) || !isTRUE(ledger$code$clean)
  ) {
    .release_error(
      "the run was not ledgered from a clean tree at HEAD; rerun the release candidate from A",
      "dctools_release_origin_error"
    )
  }
  reqs <- .read_requirements(requirements, repo)
  inventory <- .read_inventory(documents, requirements, repo)
  audit <- audit_run(ledger_path, store = store, script = script, repo = repo)
  lock_path <- if (is.null(lock$path)) {
    "contracts/computation.lock"
  } else {
    lock$path
  }
  lock_now <- if (is.null(lock)) {
    NULL
  } else {
    tryCatch(
      computation_lock(
        lock$links,
        config = lock$config,
        documents = lock$documents,
        script = script,
        repo = repo
      ),
      error = function(e) NULL
    )
  }
  plan_tag <- .plan_tag(repo)
  changes <- .changes_since_plan(plan_tag, lock_now, lock_path, repo)

  dir.create(bundle_rel, recursive = TRUE)
  # git keeps the bundle's bytes as written (no line-ending conversion), so
  # the manifest's digests hold for the committed blobs on every platform.
  writeChar(
    "* -text\n",
    file.path(bundle_rel, ".gitattributes"),
    eos = NULL,
    useBytes = TRUE
  )
  export_run_evidence(
    ledger_path,
    file.path(bundle_rel, "run"),
    result = audit,
    store = store,
    script = script,
    repo = repo
  )
  deliverables <- as.character(unlist(reqs$data$deliverables))
  missing <- deliverables[!file.exists(deliverables)]
  for (d in setdiff(deliverables, missing)) {
    to <- file.path(bundle_rel, "deliverables", d)
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    file.copy(d, to, copy.date = FALSE)
  }
  record_paths <- vapply(ledger$records, function(r) .as_chr(r$path), "")
  recorded <- .records_in_repo(record_paths[!is.na(record_paths)], repo)
  unrecorded <- deliverables[
    !.records_in_repo(deliverables, repo) %in% recorded
  ]
  receipts <- .release_receipts(audit, lock, reqs$data, repo, script)
  .write_json_file(
    list(
      receipts_schema_version = .receipts_schema_version,
      release_id = release_id,
      receipts = receipts
    ),
    file.path(bundle_rel, "receipts.json")
  )
  checklist <- .release_checklist(
    receipts,
    reqs,
    inventory,
    audit,
    missing,
    repo,
    coverage = .lock_coverage_blockers(lock_now),
    plan_tag = plan_tag,
    changes = changes,
    deliverables_unrecorded = unrecorded
  )
  .write_json_file(
    c(list(release_id = release_id), checklist),
    file.path(bundle_rel, "checklist.json")
  )
  writeLines(
    .checklist_md(checklist, release_id),
    file.path(bundle_rel, "checklist.md"),
    useBytes = TRUE
  )

  manifest_path <- .write_manifest(
    bundle_rel,
    release_id,
    .as_chr(ledger$run$run_id),
    head,
    requirements,
    inventory$documents
  )
  digest <- .sha256_file(manifest_path)
  invisible(list(
    dir = bundle_rel,
    manifest = manifest_path,
    manifest_sha256 = digest,
    n_blockers = length(checklist$blockers),
    n_nonwaivable = sum(vapply(
      checklist$blockers,
      function(b) isTRUE(b$nonwaivable),
      logical(1)
    ))
  ))
}
