# Shared by tests that run R in a subprocess (Rscript shims, targets runs).

# The package source when testing from a checkout (load_all); "" when the
# tests run against an installed dctools (R CMD check, covr). An installed
# package also has a DESCRIPTION, so look for the R sources themselves.
dctools_src <- function() {
  src <- getNamespaceInfo(asNamespace("dctools"), "path")
  if (file.exists(file.path(src, "R", "pipeline.R"))) src else ""
}

# When testing from a checkout, the source installed once per test session
# into a temporary library, so that each R child process (an Rscript shim, a
# targets run, every targets call that sources _targets.R in a callr child)
# attaches it in a fraction of a second rather than running
# pkgload::load_all() (about a second, many times per fixture). "" when
# testing an installed dctools, or if the install fails (children then fall
# back to load_all()).
.dctools_child_cache <- new.env(parent = emptyenv())
dctools_test_lib <- function() {
  if (is.null(.dctools_child_cache$lib)) {
    src <- dctools_src()
    lib <- ""
    if (nzchar(src)) {
      dir <- tempfile("dctools-test-lib-")
      dir.create(dir)
      status <- system2(
        file.path(R.home("bin"), "R"),
        c(
          "CMD",
          "INSTALL",
          "--no-docs",
          "--no-multiarch",
          "--no-test-load",
          "--no-staged-install",
          paste0("--library=", shQuote(dir)),
          shQuote(src)
        ),
        stdout = FALSE,
        stderr = FALSE
      )
      if (identical(status, 0L) && dir.exists(file.path(dir, "dctools"))) {
        lib <- dir
      }
    }
    .dctools_child_cache$lib <- lib
  }
  .dctools_child_cache$lib
}

# Sets, for the calling frame, the variables through which R child processes
# load this dctools: DCTOOLS_TEST_LIB (the installed copy) and
# DCTOOLS_TEST_SRC (the source, the fallback).
local_dctools_children <- function(env = parent.frame()) {
  withr::local_envvar(
    DCTOOLS_TEST_SRC = dctools_src(),
    DCTOOLS_TEST_LIB = dctools_test_lib(),
    .local_envir = env
  )
}

load_dctools_line <- paste0(
  "if (nzchar(Sys.getenv('DCTOOLS_TEST_LIB'))) ",
  "library(dctools, lib.loc = Sys.getenv('DCTOOLS_TEST_LIB')) ",
  "else if (nzchar(Sys.getenv('DCTOOLS_TEST_SRC'))) ",
  "pkgload::load_all(Sys.getenv('DCTOOLS_TEST_SRC'), quiet = TRUE) ",
  "else library(dctools)"
)

skip_subprocess <- function(pkgs = "processx") {
  skip_on_cran()
  for (p in pkgs) {
    skip_if_not_installed(p)
  }
  if (nzchar(dctools_src())) skip_if_not_installed("pkgload")
}

# Rscript `script` (relative to `wd`) with dctools loadable in the child.
run_rscript <- function(wd, script, args = character(0), env = character(0)) {
  res <- processx::run(
    file.path(R.home("bin"), "Rscript"),
    c(script, args),
    wd = wd,
    error_on_status = FALSE,
    env = c(
      "current",
      DCTOOLS_TEST_SRC = dctools_src(),
      DCTOOLS_TEST_LIB = dctools_test_lib(),
      R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
      env
    )
  )
  res$stdout <- gsub("\r\n", "\n", res$stdout, fixed = TRUE)
  res$stderr <- gsub("\r\n", "\n", res$stderr, fixed = TRUE)
  res
}
