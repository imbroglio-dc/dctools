# Workbook result snapshots for parity targets ------------------------------------
#
# A decision workbook saves each decided section's input and result (and its
# final dataset) with save_workbook_result(); the pipeline's parity targets read
# them back with read_workbook_result() and compare them with the rule
# functions' output via check_parity(). Each snapshot carries the SHA-256 of
# the workbook source it was rendered from, so a snapshot older than the
# workbook is refused rather than compared.

.snapshot_error <- function(message, class) {
  stop(structure(
    class = c(class, "dctools_snapshot_error", "error", "condition"),
    list(message = message, call = NULL)
  ))
}

.require_digest <- function() {
  if (!requireNamespace("digest", quietly = TRUE)) {
    .snapshot_error(
      "the digest package is needed to hash the workbook source",
      "dctools_snapshot_dependency_error"
    )
  }
}

#' Save a decision workbook section's result for the pipeline's parity check
#'
#' Writes `<dir>/<key>.rds`: the section's `result`, its `input` (the data
#' the section's rule starts from, if given), the `key`, and the SHA-256 of
#' the workbook source file. `dir` must lie under `private_root`, the
#' git-ignored home of row-level data. Nothing is printed.
#'
#' @param result The section's result, a data frame.
#' @param key The section's decision key (an identifier), which names the
#'   file. Use the dataset name for the workbook's final dataset.
#' @param workbook Path of the workbook source (`.qmd`) being rendered.
#' @param dir Directory for the snapshots.
#' @param input Optional: the data the section's rule is applied to.
#' @param private_root A path segment `dir` must lie under (default
#'   `"data/processed"`).
#' @return The path written, invisibly.
#' @seealso [read_workbook_result()], [check_parity()].
#' @examples
#' root <- file.path(tempdir(), "data", "processed")
#' wb <- tempfile(fileext = ".qmd")
#' writeLines("# workbook", wb)
#' if (requireNamespace("digest", quietly = TRUE)) {
#'   p <- save_workbook_result(
#'     data.frame(patient_id = 1:3, creat = c(1, 2, 3)),
#'     key = "creatinine_units",
#'     workbook = wb,
#'     dir = file.path(root, "demo")
#'   )
#'   read_workbook_result(p, wb)$key
#' }
#' @export
save_workbook_result <- function(
  result,
  key,
  workbook,
  dir,
  input = NULL,
  private_root = "data/processed"
) {
  if (!.is_safe_name(key)) {
    .snapshot_error(
      "key must be one identifier-shaped string",
      "dctools_snapshot_input_error"
    )
  }
  if (!is.data.frame(result) || (!is.null(input) && !is.data.frame(input))) {
    .snapshot_error(
      "result (and input, if given) must be data frames",
      "dctools_snapshot_input_error"
    )
  }
  if (
    !is.character(workbook) || length(workbook) != 1L || !file.exists(workbook)
  ) {
    .snapshot_error(
      "workbook must be the path of an existing workbook source",
      "dctools_snapshot_input_error"
    )
  }
  .require_private_path(dir, private_root)
  .require_digest()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, paste0(key, ".rds"))
  saveRDS(
    list(
      schema = 1L,
      key = key,
      workbook_sha256 = .sha256_file(workbook),
      saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      input = input,
      result = result
    ),
    path
  )
  invisible(path)
}

#' Read a workbook result snapshot, refusing a stale one
#'
#' Reads a snapshot written by [save_workbook_result()] and checks that the
#' workbook source has not changed since: its SHA-256 must equal the one
#' recorded. A stale snapshot means the workbook was edited after its last
#' render; render it again before comparing.
#'
#' @param path The snapshot file (a `format = "file"` target's value).
#' @param workbook Path of the workbook source (a `format = "file"` target's
#'   value).
#' @return A list with `key`, `saved_at`, `input` (or `NULL`) and `result`.
#' @section Errors: a missing or malformed snapshot is an error of class
#'   `dctools_snapshot_input_error`; a stale one, `dctools_snapshot_stale_error`
#'   (both also `dctools_snapshot_error`). Messages name the files and key,
#'   never data.
#' @seealso [save_workbook_result()], [check_parity()].
#' @inherit save_workbook_result examples
#' @export
read_workbook_result <- function(path, workbook) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    .snapshot_error(
      "no workbook result snapshot at the given path",
      "dctools_snapshot_input_error"
    )
  }
  if (
    !is.character(workbook) || length(workbook) != 1L || !file.exists(workbook)
  ) {
    .snapshot_error(
      "workbook must be the path of an existing workbook source",
      "dctools_snapshot_input_error"
    )
  }
  .require_digest()
  snap <- tryCatch(readRDS(path), error = function(e) NULL)
  if (
    !is.list(snap) ||
      !identical(snap$schema, 1L) ||
      !is.data.frame(snap$result) ||
      !is.character(snap$workbook_sha256)
  ) {
    .snapshot_error(
      paste0("not a workbook result snapshot: ", basename(path)),
      "dctools_snapshot_input_error"
    )
  }
  if (!identical(snap$workbook_sha256, .sha256_file(workbook))) {
    .snapshot_error(
      paste0(
        "the snapshot for ",
        snap$key,
        " predates the current ",
        basename(workbook),
        "; render the workbook again"
      ),
      "dctools_snapshot_stale_error"
    )
  }
  snap[c("key", "saved_at", "input", "result")]
}
