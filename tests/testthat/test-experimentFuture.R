# Basic smoke tests for experimentFuture in local-callr mode with a
# file-backed queue.  These avoid Google Sheets, tmux, and remote SSH.

testthat::test_that("experimentFuture (local, file queue) runs all jobs to DONE", {
  testthat::skip_on_cran() # starts callr workers and waits up to 180 s for them
  testthat::skip_if_not_installed("callr")
  # callr::r_bg workers spawn on Windows but never reach DONE inside the
  # R-CMD-check session — they cannot resolve SpaDES.project's Suggests
  # (reproducible, etc.) from the inherited libPaths under that environment.
  # Local Windows users with the package installed can run these tests.
  testthat::skip_on_os("windows")

  td <- tempfile("eft"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  global <- file.path(td, "global.R")
  outdir <- file.path(td, "out"); dir.create(outdir)
  queue_path <- file.path(td, "future_queue.rds")
  log_dir    <- file.path(td, "logs"); dir.create(log_dir)

  # Trivial job: write a marker file for this run.
  writeLines(sprintf(
    'saveRDS(list(.ELFind=get(".ELFind"), .rep=get(".rep")),
             file.path("%s", paste0("res_", get(".ELFind"), "_", get(".rep"), ".rds")))',
    outdir
  ), global)

  df <- data.frame(.ELFind = c("A", "B", "C"), .rep = c(1, 1, 1),
                   check.names = FALSE)

  ef <- experimentFuture(
    df          = df,
    global_path = global,
    queue_path  = queue_path,
    cores       = NULL,          # local callr, no SSH
    n_workers   = 2L,
    log_dir     = log_dir
  )
  on.exit(try(killExperimentFuture(ef, force = TRUE), silent = TRUE), add = TRUE)

  # Wait up to 3 minutes for all rows to flip to DONE.
  ok <- wait_for(function() {
    q <- tryCatch(readRDS(queue_path), error = function(e) NULL)
    !is.null(q) && all(q$status == "DONE")
  }, timeout_s = 180)

  testthat::expect_true(ok)
  testthat::expect_setequal(
    list.files(outdir, "^res_.*\\.rds$"),
    c("res_A_1.rds", "res_B_1.rds", "res_C_1.rds")
  )
})

testthat::test_that("experimentFuture returns an experimentFuture handle with expected fields", {
  testthat::skip_if_not_installed("callr")

  td <- tempfile("eft"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  global <- file.path(td, "global.R"); writeLines("Sys.sleep(0.1)", global)
  queue_path <- file.path(td, "future_queue.rds")
  log_dir    <- file.path(td, "logs"); dir.create(log_dir)

  df <- data.frame(.ELFind = "Z", .rep = 1, check.names = FALSE)

  ef <- experimentFuture(
    df          = df,
    global_path = global,
    queue_path  = queue_path,
    cores       = NULL,
    n_workers   = 1L,
    log_dir     = log_dir
  )
  on.exit(try(killExperimentFuture(ef, force = TRUE), silent = TRUE), add = TRUE)

  testthat::expect_s3_class(ef, "experimentFuture")
  testthat::expect_true(all(c("procs", "queue_path", "log_dir") %in% names(ef)))
  # experimentFuture() runs normalizePath() on queue_path. The result is not
  # textually equal to the test's input across platforms (Windows flips slashes
  # and may resolve 8.3 short names; macOS resolves /var -> /private/var). Just
  # check the resolved file is the queue file we asked for.
  testthat::expect_true(file.exists(ef$queue_path))
  testthat::expect_equal(basename(ef$queue_path), basename(queue_path))
  testthat::expect_equal(length(ef$procs), 1L)
})

testthat::test_that("awaitExperimentFuture blocks until workers finish", {
  testthat::skip_on_cran() # starts callr workers and waits up to 180 s for them
  testthat::skip_if_not_installed("callr")
  # See note on the first test in this file — callr workers don't complete
  # under R CMD check on Windows.
  testthat::skip_on_os("windows")

  td <- tempfile("eft"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  global <- file.path(td, "global.R")
  outdir <- file.path(td, "out"); dir.create(outdir)
  writeLines(sprintf(
    'saveRDS(1, file.path("%s", paste0("done_", get(".rep"), ".rds")))',
    outdir
  ), global)
  queue_path <- file.path(td, "future_queue.rds")
  log_dir    <- file.path(td, "logs"); dir.create(log_dir)

  df <- data.frame(.ELFind = c("X", "Y"), .rep = c(1, 2), check.names = FALSE)

  ef <- experimentFuture(
    df          = df,
    global_path = global,
    queue_path  = queue_path,
    cores       = NULL,
    n_workers   = 2L,
    log_dir     = log_dir
  )
  on.exit(try(killExperimentFuture(ef, force = TRUE), silent = TRUE), add = TRUE)

  # Should return when workers are done; cap test time with a timeout watcher.
  t0 <- Sys.time()
  awaitExperimentFuture(ef, verbose = FALSE)
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  testthat::expect_lt(elapsed, 180)

  q <- readRDS(queue_path)
  testthat::expect_true(all(q$status == "DONE"))
})

testthat::test_that("experimentFuture(sequential = TRUE) runs every job in this session, each in its own environment, and leaves the session as it was", {
  td <- withr::local_tempdir("efseq")
  outdir <- file.path(td, "out"); dir.create(outdir)
  global <- file.path(td, "global.R")
  # each job records its process, whether an object made by an earlier job is visible, and a
  # random number; it also sets an option
  writeLines(
    'saveRDS(list(pid = Sys.getpid(), sawOther = exists("madeByJob", inherits = TRUE), r = runif(1)),
             file.path(outDir, paste0(.place, ".rds")))
     madeByJob <- .place
     options(efseqTest = TRUE)', global)
  df <- data.frame(.place = c("A", "B"), .rep = 1, check.names = FALSE)

  assign("outDir", "theirs", envir = globalenv())             # a session object a `...` arg shadows
  withr::defer(rm("outDir", envir = globalenv()))
  set.seed(1)
  ef <- experimentFuture(df = df, global_path = global, sequential = TRUE, outDir = outdir,
                         queue_path = file.path(td, "q.rds"), log_dir = file.path(td, "logs"))

  q <- readRDS(file.path(td, "q.rds"))
  testthat::expect_true(all(q$status == "DONE"))
  res <- lapply(c(A = "A", B = "B"), function(p) readRDS(file.path(outdir, paste0(p, ".rds"))))
  testthat::expect_identical(unname(vapply(res, `[[`, 1L, "pid")), rep(Sys.getpid(), 2L))
  testthat::expect_false(any(vapply(res, `[[`, TRUE, "sawOther")))
  set.seed(1)
  testthat::expect_identical(res$A$r, runif(1))                # the session's own generator
  testthat::expect_false(exists("madeByJob", envir = globalenv()))
  testthat::expect_identical(get("outDir", envir = globalenv()), "theirs")
  testthat::expect_null(getOption("efseqTest"))
  testthat::expect_s3_class(ef, "experimentFuture")
  testthat::expect_length(ef$procs, 0L)
  testthat::expect_no_error(awaitExperimentFuture(ef, verbose = FALSE) |> suppressMessages())
})

testthat::test_that("experimentFuture(sequential = TRUE) refuses cores and devPackages", {
  testthat::expect_error(experimentFuture(df = data.frame(a = 1, b = 1), sequential = TRUE,
                                          cores = "node01"), "cannot be used with `cores`")
  testthat::expect_error(experimentFuture(df = data.frame(a = 1, b = 1), sequential = TRUE,
                                          devPackages = "x"), "cannot be used with `devPackages`")
})

testthat::test_that("experimentFuture passes `...` to every job (the worker loop's reuse mode loads them)", {
  testthat::skip_on_cran() # starts a callr worker
  testthat::skip_if_not_installed("callr")
  testthat::skip_on_os("windows")
  td <- tempfile("efdots"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  out <- file.path(td, "out"); dir.create(out)
  global <- file.path(td, "global.R")
  writeLines('saveRDS(outDir, file.path(outDir, paste0(.place, ".rds")))', global)
  ef <- experimentFuture(df = data.frame(.place = c("A", "B"), .rep = 1, check.names = FALSE),
                         global_path = global, n_workers = 1L, queue_path = file.path(td, "q.rds"),
                         log_dir = file.path(td, "logs"), outDir = out) |> suppressMessages()
  awaitExperimentFuture(ef, verbose = FALSE) |> suppressMessages()
  testthat::expect_true(all(readRDS(file.path(td, "q.rds"))$status == "DONE"))
  testthat::expect_setequal(list.files(out), c("A.rds", "B.rds"))
})

testthat::test_that("tmuxRunWorkerLoop(pane_mode = 'reuse'), as Slurm workers run it, loads dots_path", {
  testthat::skip_on_cran() # sources a global.R per job
  td <- withr::local_tempdir()
  withr::defer(if (exists("outDir", envir = globalenv())) rm("outDir", envir = globalenv()))
  out <- file.path(td, "out"); dir.create(out)
  global <- file.path(td, "global.R")
  writeLines('saveRDS(outDir, file.path(outDir, paste0(.place, ".rds")))', global)
  qp <- file.path(td, "q.rds")
  tmuxPrepareQueueFromDF(data.frame(.place = c("A", "B"), .rep = 1, check.names = FALSE), qp)
  dp <- file.path(td, "dots.rds"); saveRDS(list(outDir = out), dp)
  withr::with_envvar(c(TMUX = ""), suppressMessages(
    tmuxRunWorkerLoop(qp, global, dots_path = dp, pane_mode = "reuse",
                      activeRunningPath = file.path(td, "active"), snapshot_library = FALSE)))
  testthat::expect_setequal(list.files(out), c("A.rds", "B.rds"))
})
