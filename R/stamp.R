#' Stamp a rendered record with the run that produced it
#'
#' Called in a Quarto (or R Markdown) record built by a targets pipeline,
#' in a chunk with `results = "asis"`. Prints a banner paragraph saying
#' whether the record can be a released result, one human-readable line (run
#' id, git commit, dctools version) and an HTML comment holding the same
#' data plus the run kind and the SHA-256 of each stored object the record
#' read. [write_run_ledger()] reads the comment back and the audit (check C7)
#' compares it with the ledger.
#'
#' The banner is plain markdown, chosen by the run kind (a render cannot know
#' the release id, which is allocated after the release candidate run):
#' * `"development"`: `**Provisional: not a released result.** Development
#'   run <run_id>.`
#' * `"release_candidate"`: `**Release candidate.** A released result only if
#'   a results-v* release lists run <run_id>.`
#' * anything else, including `""` (rendered outside [run_targets_safe()]):
#'   `**Provisional: not a released result.** Rendered outside the pipeline
#'   runner.`
#'
#' @param targets_read Names of the targets the record reads.
#' @param store The targets store. Pass it explicitly from a Quarto
#'   document, which renders in its own directory (e.g.
#'   `here::here("_targets")`); defaults to the store of the current
#'   project.
#' @param run_id The run id; defaults to the `DCTOOLS_RUN_ID` environment
#'   variable that [run_targets_safe()] sets.
#' @param run_kind The run kind; defaults to the `DCTOOLS_RUN_KIND`
#'   environment variable that [run_targets_safe()] sets (`"development"`,
#'   or `"release_candidate"` for a ledgered run).
#' @param repo The git repository.
#' @return The stamp (a list with `run_id`, `run_kind`, `sha`,
#'   `dctools_version`, `objects`), invisibly. `run_kind` is
#'   `"development"`, `"release_candidate"` or `""` (any other value).
#' @seealso [write_run_ledger()], [audit_run()].
#' @examples
#' \dontrun{
#' stamp_record(c("eb_run_status", "eb_evidence_prep"),
#'              store = here::here("data", "processed", "_targets"))
#' }
#' @export
stamp_record <- function(
  targets_read,
  store = NULL,
  run_id = Sys.getenv("DCTOOLS_RUN_ID"),
  run_kind = Sys.getenv("DCTOOLS_RUN_KIND"),
  repo = "."
) {
  .require_pkgs(c("jsonlite", "digest"), "stamp_record")
  if (is.null(store)) {
    .require_pkgs("targets", "stamp_record")
    store <- targets::tar_config_get("store")
  }
  objects <- stats::setNames(
    lapply(targets_read, function(nm) .sha256_file(.object_path(store, nm))),
    targets_read
  )
  kinds <- c("development", "release_candidate")
  if (
    !is.character(run_kind) || length(run_kind) != 1L || !run_kind %in% kinds
  ) {
    run_kind <- ""
  }
  # objects stays last, so the JSON still ends with the objects map.
  stamp <- list(
    run_id = run_id,
    run_kind = run_kind,
    sha = .git_head(repo),
    dctools_version = as.character(utils::packageVersion("dctools")),
    objects = objects
  )
  cat(.stamp_banner(run_kind, run_id), "\n\n", sep = "")
  cat(
    "Run ",
    run_id,
    " | commit ",
    stamp$sha,
    " | dctools ",
    stamp$dctools_version,
    "\n\n",
    sep = ""
  )
  cat(
    "<!-- dctools-stamp ",
    as.character(jsonlite::toJSON(stamp, auto_unbox = TRUE, null = "null")),
    " -->\n",
    sep = ""
  )
  invisible(stamp)
}

# Plain markdown, so it renders the same in Quarto and R Markdown.
.stamp_banner <- function(run_kind, run_id) {
  switch(
    run_kind,
    development = paste0(
      "**Provisional: not a released result.** Development run ",
      run_id,
      "."
    ),
    release_candidate = paste0(
      "**Release candidate.** A released result only if a results-v* ",
      "release lists run ",
      run_id,
      "."
    ),
    "**Provisional: not a released result.** Rendered outside the pipeline runner."
  )
}

.parse_stamps <- function(path) {
  if (!file.exists(path)) {
    return(list())
  }
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  found <- regmatches(
    text,
    gregexpr("<!-- dctools-stamp \\{.*?\\} -->", text, perl = TRUE)
  )[[1]]
  # A stamp that is not valid JSON becomes an empty stamp, so it still counts
  # and fails C7 (no run id, commit or objects) instead of crashing.
  lapply(sub("^<!-- dctools-stamp (\\{.*\\}) -->$", "\\1", found), function(x) {
    parsed <- tryCatch(
      jsonlite::fromJSON(x, simplifyVector = FALSE),
      error = function(e) list()
    )
    if (is.list(parsed)) parsed else list()
  })
}
