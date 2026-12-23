test_that("make_file_dirs builds the skeleton with markers", {
  root <- withr::local_tempdir()
  make_file_dirs(root)
  expect_true(dir.exists(file.path(root, "code", "functions")))
  expect_true(dir.exists(file.path(root, "data", "raw")))
  expect_true(dir.exists(file.path(root, "output", "figures")))
  expect_true(file.exists(file.path(root, "code", "functions", ".gitkeep")))
  gi <- readLines(file.path(root, ".gitignore"))
  expect_true(any(grepl("scratch/", gi, fixed = TRUE)))
})

test_that("make_file_dirs honours the extra argument and is idempotent", {
  root <- withr::local_tempdir()
  make_file_dirs(root, extra = "reports")
  expect_true(dir.exists(file.path(root, "reports")))
  expect_no_error(make_file_dirs(root)) # second run must not fail
})

test_that("Quarto folders render into the git-ignored output/", {
  skip_if_not_installed("yaml")
  parent <- withr::local_tempdir()
  dest <- create_project("qproj", path = parent, type = "analysis", git = FALSE)
  folders <- c("docs/reports" = "reports", "code/workbooks" = "workbooks")
  for (folder in names(folders)) {
    cfg <- yaml::read_yaml(file.path(dest, folder, "_quarto.yml"))
    out <- file.path(dest, folder, cfg$project$`output-dir`)
    expect_identical(
      normalizePath(out),
      normalizePath(file.path(dest, "output", folders[[folder]]))
    )
  }

  skip_if(Sys.which("git") == "", "git not available")
  system2("git", c("-C", dest, "init", "-q"))
  ignored <- function(p) {
    system2("git", c("-C", dest, "check-ignore", "-q", p)) == 0
  }
  # Run records are private: their digests can give away small counts.
  expect_true(ignored("output/runs/20260101-000000.json"))
  expect_true(ignored("output/reports/main.html"))
  # A render's cache must not dirty the tree a release run needs clean.
  expect_true(ignored("docs/reports/.quarto/index"))
  expect_false(ignored("docs/reports/main.qmd"))
})

test_that("analysis .gitignore keeps a README in each private data zone", {
  parent <- withr::local_tempdir()
  dest <- create_project(
    "zoneproj",
    path = parent,
    type = "analysis",
    git = FALSE
  )
  gi <- readLines(file.path(dest, ".gitignore"))
  expect_true("!data/raw/README.md" %in% gi)
  expect_true("!data/processed/README.md" %in% gi)

  skip_if(Sys.which("git") == "", "git not available")
  system2("git", c("-C", dest, "init", "-q"))
  writeLines("x", file.path(dest, "data", "raw", "README.md"))
  writeLines("x", file.path(dest, "data", "raw", "secret.csv"))
  ignored <- function(p) {
    system2("git", c("-C", dest, "check-ignore", "-q", p)) == 0
  }
  expect_false(ignored("data/raw/README.md"))
  expect_true(ignored("data/raw/secret.csv"))
})

test_that("create_project(type = 'analysis') scaffolds offline, no network clone", {
  parent <- withr::local_tempdir()
  # No network: a green run here proves the clone dependency is gone.
  dest <- create_project(
    "demoproj",
    path = parent,
    type = "analysis",
    git = FALSE
  )

  # Directory skeleton (delegated to make_file_dirs)
  expect_true(dir.exists(file.path(dest, "code", "functions")))
  expect_true(dir.exists(file.path(dest, "data", "raw")))
  expect_true(dir.exists(file.path(dest, "output", "tables")))
  expect_true(dir.exists(file.path(dest, "tests", "testthat")))

  # Mechanics reproduced directly (not cloned)
  expect_true(file.exists(file.path(dest, ".Rprofile")))
  expect_true(file.exists(file.path(dest, "demoproj.Rproj")))
  gi <- paste(readLines(file.path(dest, ".gitignore")), collapse = "\n")
  expect_match(gi, "data/raw/", fixed = TRUE) # PHI defense travels with the repo
  expect_match(gi, "scratch/", fixed = TRUE)

  # README stamped, no leftover placeholder
  readme <- paste(readLines(file.path(dest, "README.md")), collapse = "\n")
  expect_match(readme, "demoproj", fixed = TRUE)
  expect_false(grepl("{{PROJECT_NAME}}", readme, fixed = TRUE))

  # R version pinned in Reproducibility, independent of whether renv::init()
  # or an LLM session was ever involved
  expect_match(readme, paste0("R version: `", getRversion(), "`"), fixed = TRUE)

  for (dir in c(
    "code/workbooks",
    "docs/references",
    "docs/reports",
    "output/runs",
    "tests/testthat/fixtures"
  )) {
    expect_true(dir.exists(file.path(dest, dir)), info = dir)
  }
  # Retired folders nothing used, and feedback logs live with the capability
  for (gone in c("code/analysis", "memos", "output/models")) {
    expect_false(dir.exists(file.path(dest, gone)), info = gone)
  }
  expect_false(file.exists(file.path(dest, "workflow-feedback.md")))

  # Old-world content is gone (Gap 2): the router + kernel own these now
  expect_false(dir.exists(file.path(dest, ".claude")))
  expect_false(file.exists(file.path(dest, "CLAUDE.md")))
  expect_false(file.exists(file.path(dest, "_setup.R")))
})

test_that("create_project(type = 'analysis') initialises renv, whose lockfile pins R", {
  parent <- withr::local_tempdir()
  dest <- create_project(
    "renvproj",
    path = parent,
    type = "analysis",
    git = FALSE
  )

  # The R version pin is renv.lock (checked by renv) + the README line; no
  # .Rversion, which no tool reads.
  expect_false(file.exists(file.path(dest, ".Rversion")))

  # .Rprofile stays our guarded activation line, not renv::init()'s bare one
  rprofile <- paste(readLines(file.path(dest, ".Rprofile")), collapse = "\n")
  expect_match(rprofile, "if (file.exists", fixed = TRUE)

  skip_if_not_installed("renv")
  expect_true(file.exists(file.path(dest, "renv", "activate.R")))
  expect_true(file.exists(file.path(dest, "renv.lock")))
  lock <- renv::lockfile_read(file.path(dest, "renv.lock"))
  expect_identical(lock$R$Version, as.character(getRversion()))
})

test_that("the scaffold carries what the trust tests check needs", {
  parent <- withr::local_tempdir()
  dest <- create_project(
    "ciproj",
    path = parent,
    type = "analysis",
    targets = TRUE,
    git = FALSE
  )
  deps <- readLines(file.path(dest, "_dependencies.R"))
  for (pkg in c("testthat", "dctools", "targets")) {
    expect_true(paste0("library(", pkg, ")") %in% deps)
  }
  expect_true(file.exists(file.path(dest, "data", "raw", "README.md")))
  expect_true(file.exists(file.path(dest, "data", "processed", "README.md")))
  first_test <- file.path(dest, "tests", "testthat", "test-data-zones.R")
  expect_true(is.expression(parse(first_test)))

  # The lockfile is what CI restores: sepsis_burn and ANGLT1 both deadlocked
  # their first PRs on a lock without testthat, and ANGLT1's without targets.
  skip_if_not_installed("renv")
  for (pkg in c("testthat", "dctools", "targets")) {
    skip_if_not_installed(pkg)
  }
  locked <- names(renv::lockfile_read(file.path(dest, "renv.lock"))$Packages)
  expect_true(all(c("testthat", "dctools", "targets") %in% locked))
})

test_that("without targets, _dependencies.R declares only testthat and dctools", {
  parent <- withr::local_tempdir()
  dest <- create_project(
    "notproj",
    path = parent,
    type = "analysis",
    git = FALSE
  )
  deps <- readLines(file.path(dest, "_dependencies.R"))
  expect_false("library(targets)" %in% deps)
  expect_true("library(testthat)" %in% deps)
})

test_that("the first test passes in a git-initialised scaffold", {
  skip_if(Sys.which("git") == "", "git not available")
  parent <- withr::local_tempdir()
  dest <- create_project(
    "ztproj",
    path = parent,
    type = "analysis",
    git = FALSE
  )
  system2("git", c("-C", dest, "init", "-q"))
  res <- as.data.frame(testthat::test_dir(
    file.path(dest, "tests", "testthat"),
    reporter = "silent",
    stop_on_failure = FALSE
  ))
  expect_identical(sum(res$failed), 0L)
  expect_false(any(res$error))
  expect_gt(sum(res$nb), 0L)
})

test_that("create_project(type = 'analysis', targets = TRUE) writes a pipeline stub", {
  parent <- withr::local_tempdir()
  dest <- create_project(
    "tproj",
    path = parent,
    type = "analysis",
    targets = TRUE,
    git = FALSE
  )
  tf <- file.path(dest, "_targets.R")
  expect_true(file.exists(tf))
  stub <- paste(readLines(tf), collapse = "\n")
  # AUD-019: the stub names the runner, not a bare tar_make().
  expect_match(stub, "Rscript code/pipeline/run_pipeline_safe.R", fixed = TRUE)
  expect_false(grepl("Run with targets::tar_make()", stub, fixed = TRUE))
  expect_match(stub, "tar_option_set(packages = character()", fixed = TRUE)
  expect_true(is.expression(parse(tf)))
})

test_that("create_project(type = 'analysis') declares the decision documents", {
  skip_if_not_installed("yaml")
  parent <- withr::local_tempdir()
  dest <- create_project("rproj", path = parent, type = "analysis", git = FALSE)
  req <- yaml::read_yaml(file.path(dest, "contracts", "requirements.yml"))
  expect_identical(req$requirements_schema_version, 1L)
  expect_identical(req$decision_documents, "docs/sap/sap.qmd")
  expect_identical(.declared_documents(dest), "docs/sap/sap.qmd")
  expect_true(dir.exists(file.path(dest, "docs", "sap")))
  # A content-free placeholder, so the declaration does not dangle: no
  # headings (the plan's structure is the project-setup template), one open
  # item that blocks a release, and the marker project-setup replaces it by.
  sap <- file.path(dest, "docs", "sap", "sap.qmd")
  expect_true(file.exists(sap))
  text <- readLines(sap)
  expect_false(any(grepl("^#+ ", text)))
  expect_true(any(grepl("dctools-sap-placeholder", text, fixed = TRUE)))
  items <- read_open_items(repo = dest)
  expect_identical(items$id, "sap_not_written")
  expect_identical(items$disposition, "unresolved")
  # An existing SAP is never overwritten.
  writeLines("kept", sap)
  .write_requirements_stub(dest)
  expect_identical(readLines(sap), "kept")
})

test_that("create_project(git = TRUE) commits the scaffold on main", {
  skip_if_not_installed("gert")
  skip_if(
    inherits(try(gert::git_signature_default(), silent = TRUE), "try-error"),
    "no git identity configured"
  )
  parent <- withr::local_tempdir()
  dest <- create_project(
    "gitproj",
    path = parent,
    type = "analysis",
    git = TRUE
  )
  expect_identical(gert::git_branch(repo = dest), "main")
  expect_identical(nrow(gert::git_log(repo = dest)), 1L)
})

test_that("create_project aborts on a non-empty destination", {
  parent <- withr::local_tempdir()
  create_project("dup", path = parent, type = "analysis", git = FALSE)
  expect_error(
    create_project("dup", path = parent, type = "analysis", git = FALSE),
    "already exists"
  )
})
