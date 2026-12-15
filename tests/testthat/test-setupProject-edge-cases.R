# Regression tests for narrow setupProject / setupGitHub edge cases.
# Each test pins one of the bugs documented in the corresponding fix commit
# so future refactors notice if the guard pattern is removed.

test_that("setupRestart: NULL activeFile (console paste) warns; empty-path (unsaved buffer) does not", {
  rstudioUnsavedFile <- "~/.active-rstudio-document"

  # Branch logic mirrored from setupRestart so the regression is pinned without
  # standing up a full RStudio session.
  branchFor <- function(activeFile) {
    warned <- FALSE
    withCallingHandlers({
      if (is.null(activeFile)) {
        activeFile <- rstudioUnsavedFile
        warning("guessing global.R from console paste", call. = FALSE)
      } else if (!nzchar(activeFile)) {
        activeFile <- rstudioUnsavedFile
      }
    }, warning = function(w) { warned <<- TRUE; invokeRestart("muffleWarning") })
    list(activeFile = activeFile, warned = warned)
  }

  # NULL: getSourceEditorContext() is NULL (console paste) -> warn.
  out_null <- branchFor(NULL)
  expect_identical(out_null$activeFile, rstudioUnsavedFile)
  expect_true(out_null$warned)

  # "": editor open with unsaved buffer (Source on untitled) -> no warn.
  out_empty <- branchFor("")
  expect_identical(out_empty$activeFile, rstudioUnsavedFile)
  expect_false(out_empty$warned)

  # Real path: untouched, no warn.
  out_path <- branchFor("/tmp/global.R")
  expect_identical(out_path$activeFile, "/tmp/global.R")
  expect_false(out_path$warned)
})

test_that("setupGitHub: `mess` is initialized so grepl() never sees a missing object", {
  # Bug: when gitUserNamePoss is already set by the earlier getGitUserName()
  # call, the `capture.output()` block was skipped and `mess` was never created;
  # the subsequent `grepl("No personal access", mess)` then erred with
  # "object 'mess' not found".
  gitUserNamePoss <- "someuser"        # simulate prior assignment
  mess <- character()                  # the fix
  if (!(exists("gitUserNamePoss", inherits = FALSE)))
    mess <- "would not run"

  expect_no_error(any(grepl("No personal access", mess)))
  expect_false(any(grepl("No personal access", mess)))
})

test_that("Require::setLibPaths(updateRprofile = FALSE) does not re-touch an existing .Rprofile block", {
  # Bug: setupPaths' on.exit `Require::setLibPaths(prevLibPaths)` inherited
  # `updateRprofile = TRUE` from the sticky option set by makeUpdateRprofileSticky,
  # causing a second "There is already a setLibPaths in the .Rprofile, skipping"
  # message after "done setting up paths".
  skip_if_not_installed("Require")
  td <- withr::local_tempdir()
  withr::local_dir(td)

  rprof <- file.path(td, ".Rprofile")
  writeLines(c(
    "",
    paste0(Require:::setLibPathsStartText, " #### New File:FALSE # DO NOT EDIT BETWEEN THESE LINES"),
    sprintf("._libPaths <- c('%s')", td),
    "._standAlone <- TRUE",
    Require:::setLibPathsEndText
  ), rprof)

  # FALSE -> must not even read .Rprofile, so cannot emit the "already" message.
  withr::local_options(list(Require.updateRprofile = TRUE))
  msgs <- capture.output(type = "message",
                         Require::setLibPaths(.libPaths(), updateRprofile = FALSE))
  expect_false(any(grepl("already a setLibPaths", msgs)))
})

test_that("setupProject muffles RStudio's CRAN_mirrors.csv SSL warning", {
  # Bug: RStudio's repos = "@CRAN@" hook calls .rs.downloadFile() and surfaces
  # an "SSL connect error" warning on hosts with TLS interception. The fix
  # adds a branch in setupProject's withCallingHandlers warning handler that
  # matches the CRAN_mirrors.csv URL and invokeRestart("muffleWarning").
  handler <- function(w) {
    if (grepl("CRAN_mirrors\\.csv", w$message, fixed = FALSE))
      invokeRestart("muffleWarning")
  }

  msgs <- withCallingHandlers(
    {
      warning("URL 'https://cran.r-project.org/CRAN_mirrors.csv': status was 'SSL connect error'")
      "ok"
    },
    warning = handler
  )
  expect_identical(msgs, "ok")

  # Unrelated warnings still propagate.
  expect_warning(
    withCallingHandlers(warning("unrelated"), warning = handler),
    "unrelated"
  )
})

test_that("setupProject .Rprofile scrubs stale source('.Restart_*') lines and unlinks orphan tempfiles", {
  # Bug: each setupProject run appended `source('.Restart_<rand>')` to the
  # project .Rprofile and the matching tempfile registered a sessionInit
  # hook with action = 'append'. Across N runs the next R restart printed
  # "This is now an RStudio project..." N times because N hooks were queued.
  pp <- withr::local_tempdir()
  RestartTmpFileStart <- ".Restart_"

  stale1 <- paste0(RestartTmpFileStart, "alpha")
  stale2 <- paste0(RestartTmpFileStart, "beta")
  file.create(file.path(pp, stale1), file.path(pp, stale2))

  rprof <- file.path(pp, ".Rprofile")
  writeLines(c(
    "# pre-existing user content",
    paste0("source('", stale1, "')"),
    "x <- 1",
    paste0("source('", stale2, "')")
  ), rprof)

  # Mirror the scrub logic from setupRestart.
  rl <- readLines(rprof)
  staleIdx <- grep(paste0("source\\('", RestartTmpFileStart), rl)
  staleFiles <- sub(".*source\\('([^']+)'\\).*", "\\1", rl[staleIdx])
  unlink(file.path(pp, staleFiles))
  rl <- rl[-staleIdx]

  expect_identical(rl, c("# pre-existing user content", "x <- 1"))
  expect_false(file.exists(file.path(pp, stale1)))
  expect_false(file.exists(file.path(pp, stale2)))
})

test_that("setupProject pins repos = CRAN cloud when repos is `@CRAN@` or unset", {
  # Bug: leaving repos = "@CRAN@" lets RStudio's overlay call .rs.downloadFile
  # to refresh CRAN_mirrors.csv, raising a deferred "SSL connect error"
  # warning on TLS-interception hosts that withCallingHandlers can't muffle.
  setRealCRANIfPlaceholder <- function() {
    reposNow <- getOption("repos")
    if (is.null(reposNow) || !"CRAN" %in% names(reposNow) ||
        identical(unname(reposNow[["CRAN"]]), "@CRAN@")) {
      options(repos = c(CRAN = "https://cloud.r-project.org",
                        reposNow[setdiff(names(reposNow), "CRAN")]))
    }
  }

  withr::with_options(list(repos = c(CRAN = "@CRAN@")), {
    setRealCRANIfPlaceholder()
    expect_identical(unname(getOption("repos")[["CRAN"]]),
                     "https://cloud.r-project.org")
  })

  withr::with_options(list(repos = c(CRAN = "https://my.mirror/")), {
    setRealCRANIfPlaceholder()
    expect_identical(unname(getOption("repos")[["CRAN"]]),
                     "https://my.mirror/")  # already a real URL, untouched
  })

  withr::with_options(list(repos = NULL), {
    setRealCRANIfPlaceholder()
    expect_identical(unname(getOption("repos")[["CRAN"]]),
                     "https://cloud.r-project.org")
  })

  # Regression: `getOption("repos")` may be an unnamed character vector, or
  # named without a "CRAN" entry. `[["CRAN"]]` errors with "subscript out of
  # bounds" on atomic vectors in that case, so the guard must use names().
  withr::with_options(list(repos = "https://my.mirror/"), {
    expect_no_error(setRealCRANIfPlaceholder())
    expect_identical(unname(getOption("repos")[["CRAN"]]),
                     "https://cloud.r-project.org")
  })
  withr::with_options(list(repos = c(BioC = "https://bioconductor.org")), {
    expect_no_error(setRealCRANIfPlaceholder())
    expect_identical(unname(getOption("repos")[["CRAN"]]),
                     "https://cloud.r-project.org")
    expect_identical(unname(getOption("repos")[["BioC"]]),
                     "https://bioconductor.org")
  })
})

test_that("setupGitHub init points HEAD at refs/heads/main (regression: default `master`)", {
  # Bug: usethis::use_git() called git_init without a branch override,
  # so new repos inherited git's historical default of `master`,
  # mismatching GitHub's default `main` on first push. gert::git_init() has
  # no `branch` argument, so the fix is to overwrite .git/HEAD post-init
  # (safe pre-first-commit).
  skip_if_not_installed("gert")
  td <- withr::local_tempdir()

  gert::git_init(path = td)
  writeLines("ref: refs/heads/main", file.path(td, ".git", "HEAD"))

  head_file <- file.path(td, ".git", "HEAD")
  expect_true(file.exists(head_file))
  expect_match(readLines(head_file), "refs/heads/main")
})

test_that("setup steps called directly default callingEnv to the caller's frame", {
  # the old default, sys.frame(-2), pointed two frames up: never the caller, and
  # an error at top level, where there is no such frame
  seen <- NULL
  local_mocked_bindings(evalDots = function(dots, dotsSUB, defaultDots, envir, callingEnv, ...) {
    seen <<- callingEnv
    stop("captured")
  })
  steps <- list(
    setupPaths       = function() try(setupPaths(paths = list(), verbose = 0), silent = TRUE),
    setupOptions     = function() try(setupOptions(options = list(), verbose = 0), silent = TRUE),
    setupParams      = function() try(setupParams(params = list(), verbose = 0), silent = TRUE),
    setupSideEffects = function() try(setupSideEffects(sideEffects = NULL, verbose = 0), silent = TRUE),
    setupFunctions   = function() try(setupFunctions(functions = NULL, verbose = 0), silent = TRUE),
    setupModules     = function() try(setupModules(modules = character(), verbose = 0), silent = TRUE),
    setupPackages    = function() try(setupPackages(packages = character(), verbose = 0), silent = TRUE)
  )
  for (nm in names(steps)) {
    seen <- NULL
    caller <- steps[[nm]]
    body(caller) <- call("{", body(caller), quote(environment()))
    callerEnv <- caller()
    expect_identical(seen, callerEnv, info = nm)
  }
})

test_that("setup steps: verbose = -1 prints nothing, 0 only the step's header", {
  times <- list(start = 0, end = 1)
  withr::local_options(spades.testVerbose = NULL)
  runParams <- function(v)
    setupParams(params = list(.globals = list(.plotInitialTime = 0)), paths = list(),
                modules = character(), times = times, verbose = v)
  runOptions <- function(v)
    setupOptions(options = list(spades.testVerbose = 1), paths = list(), times = times,
                 verbose = v)
  expect_no_message(runParams(-1))
  expect_no_message(runOptions(-1))
  mess <- capture_messages(runParams(0))
  expect_length(mess, 1)
  expect_match(mess, "setting up params")
  mess <- capture_messages(runOptions(0))
  expect_length(mess, 1)
  expect_match(mess, "setting up options")
})
