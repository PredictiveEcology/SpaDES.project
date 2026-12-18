## experiment(): three ways to say what to run, five backends for where (issue #272).

test_that("a design data.frame and a run block run in this session, and return each row's value", {
  td <- withr::local_tempdir()
  withr::local_dir(td)
  outDir <- "theirs"
  places <- data.frame(.place = c("north", "south"))

  res <- suppressMessages(experiment(places, run = {
    # a comment, kept in the file
    paste(.place, outDir)
  }, outDir = "mine"))

  expect_identical(res, list(north = "north mine", south = "south mine"))
  expect_identical(outDir, "theirs")              # the session's own object is untouched
  run <- readLines(file.path(td, "experiment_queue_run.R"))
  expect_true(any(grepl("paste(.place, outDir)", run, fixed = TRUE)))

  ## a second call resumes the queue: nothing left to run, same results
  res2 <- suppressMessages(experiment(places, run = { stop("not run again") }))
  expect_identical(res2, res)
})

test_that("a run block's file keeps its comments when R kept the source", {
  f <- function(run) substitute(run)   # as experiment() receives it
  ex <- eval(parse(text = "f({\n  # why\n  x + 1\n})", keep.source = TRUE))
  expect_identical(.runText(ex), c("  # why", "  x + 1"))
})

test_that("run can be a file path", {
  td <- withr::local_tempdir()
  f <- file.path(td, "job.R")
  writeLines("nchar(.place)", f)
  res <- suppressMessages(experiment(data.frame(.place = c("ab", "abcd")), run = f,
                                     queue_path = file.path(td, "q.rds")))
  expect_identical(res, list(ab = 2L, abcd = 4L))
})

test_that("experiment() says what it needs", {
  expect_error(experiment(data.frame(a = 1)), "needs `run`")
  expect_error(experiment("not a simList"), "must be a `simList`")
  expect_error(experiment(data.frame(a = 1), run = {1}, backend = "nope"), "should be one of")
})

test_that("a launcher called directly saves no results", {
  td <- withr::local_tempdir()
  env <- new.env()
  ran <- FALSE
  expect_null(.saveJobResult({ ran <- TRUE; 1 }, env, 1L))
  expect_true(ran)   # the job runs even when nothing is saved
  assign(".experimentResultsDir", td, envir = env)
  .saveJobResult(list(a = 1), env, 3L)
  expect_identical(readRDS(file.path(td, "row00003.rds")), list(a = 1))
})

test_that("experimentSlurm() is experimentSBATCH()", {
  expect_identical(experimentSlurm, experimentSBATCH)
})

test_that("backend = 'parallel' returns a handle, and experimentResults() collects the runs", {
  skip_on_cran()
  skip_on_os("windows")   # callr workers, as in test-experimentParallel.R
  td <- withr::local_tempdir()
  ef <- suppressMessages(experiment(data.frame(.place = c("a", "b", "c")), run = { toupper(.place) },
                                    backend = "parallel", n_workers = 2L,
                                    queue_path = file.path(td, "q.rds"), log_dir = file.path(td, "logs")))
  withr::defer(try(killExperimentFuture(ef, force = TRUE), silent = TRUE))
  expect_s3_class(ef, "experimentParallel")
  suppressMessages(awaitExperimentFuture(ef, verbose = FALSE))
  expect_identical(experimentResults(ef), list(a = "A", b = "B", c = "C"))
})

test_that("backend = 'future' runs on the user's plan, never sets one, and jobs see the cores", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if_not_installed("future")
  td <- withr::local_tempdir()
  oplan <- future::plan(future::multisession, workers = 2)
  withr::defer(future::plan(oplan))
  planBefore <- future::plan()

  ef <- suppressMessages(experiment(data.frame(.place = c("a", "b")),
                                    run = { c(.place, parallelly::availableCores()) },
                                    backend = "future", queue_path = file.path(td, "q.rds"),
                                    log_dir = file.path(td, "logs")))
  expect_s3_class(ef, "experimentFuture")
  suppressMessages(awaitExperimentFuture(ef, verbose = FALSE))
  expect_identical(future::plan(), planBefore)
  res <- experimentResults(ef)
  expect_named(res, c("a", "b"))
  ## a multisession worker itself reports 1 core; the job, in its own R, sees the machine's
  expect_equal(as.integer(res$a[[2]]), unname(as.integer(parallelly::availableCores())))
})

test_that("an in-session run does not retitle the user's terminal", {
  td <- withr::local_tempdir()
  withr::local_dir(td)
  withr::local_envvar(TMUX_PANE = "%999999")
  titled <- FALSE
  local_mocked_bindings(.tmux_run = function(...) {
    if (identical(c(...)[1L], "select-pane")) titled <<- TRUE
    invisible(NULL)
  })
  suppressMessages(experiment(data.frame(.a = 1), run = { .a }))
  expect_false(titled)
})

test_that("an in-session run leaves the session's terra settings alone", {
  skip_if_not_installed("terra")
  td <- withr::local_tempdir()
  todisk <- terra::terraOptions(print = FALSE)$todisk
  suppressMessages(experiment(data.frame(a = 1), run = { 1 }, queue_path = file.path(td, "q.rds")))
  expect_identical(terra::terraOptions(print = FALSE)$todisk, todisk)
})

test_that("several simLists run with replicates, and come back as simLists; clearSimEnv empties them", {
  skip_if_not_installed("SpaDES.core")
  skip_if_not_installed("reproducible")
  withr::local_options(spades.moduleCodeChecks = FALSE)
  td <- withr::local_tempdir()
  mk <- function(name) {
    s <- suppressMessages(SpaDES.core::simInit(times = list(start = 0, end = 1),
                                               paths = list(outputPath = file.path(td, name))))
    s$x <- name
    s
  }
  out <- suppressMessages(experiment(list(base = mk("base"), alt = mk("alt")), replicates = 2))
  expect_s4_class(out, "simLists")
  expect_setequal(ls(out), c("base_rep1", "alt_rep1", "base_rep2", "alt_rep2"))
  expect_identical(out$alt_rep2$x, "alt")
  op <- SpaDES.core::outputPath(out$base_rep2)   # Windows writes td two ways (RUNNER~1, runneradmin)
  expect_identical(c(basename(dirname(op)), basename(op)), c("base", "base_rep2"))

  out2 <- suppressMessages(experiment(list(base = mk("base")), clearSimEnv = TRUE))
  expect_length(ls(SpaDES.core::envir(out2$base_rep1)), 0L)
})

test_that("experiment() passes quoted calls on to the launcher unevaluated", {
  got <- NULL
  local_mocked_bindings(experimentTmux = function(...) { got <<- list(...); invisible(NULL) })
  td <- withr::local_tempdir()
  experiment(data.frame(a = 1:2), run = { NULL }, backend = "tmux",
             queue_path = file.path(td, "q.rds"),
             statusCalculate = quote(file.path(runName, "x")),
             runNameLabel = quote(colnames(q)[1]))
  expect_identical(got$statusCalculate, quote(file.path(runName, "x")))
  expect_identical(got$runNameLabel, quote(colnames(q)[1]))
})

test_that("a design data.frame whose run returns a simList gives the simLists back", {
  skip_if_not_installed("SpaDES.core")
  withr::local_options(spades.moduleCodeChecks = FALSE)
  td <- withr::local_tempdir()
  withr::local_dir(td)
  res <- suppressMessages(experiment(data.frame(.elf = c("a", "b")), clearSimEnv = TRUE, run = {
    s <- SpaDES.core::simInit(times = list(start = 0, end = 1))
    s$elf <- .elf
    s
  }))
  expect_named(res, c("a", "b"))
  expect_s4_class(res$b, "simList")
  expect_length(ls(SpaDES.core::envir(res$b)), 0L)   # clearSimEnv, for this form too
})

test_that("experimentResults() says which rows have no result yet", {
  td <- withr::local_tempdir()
  withr::local_dir(td)
  places <- data.frame(.place = c("north", "south", "east"))
  suppressMessages(experiment(places, on_error = "continue",
                              run = { if (.place == "south") stop("no") else .place }))
  q <- readRDS("experiment_queue.rds")
  q$status[3] <- "PENDING"   # as if a worker had not reached it yet
  saveRDS(q, "experiment_queue.rds")
  unlink(file.path("experiment_queue_results", "row00003.rds"))
  expect_message(res <- experimentResults("experiment_queue.rds"),
                 "1 of 3 rows have results; 1 ERROR, 1 PENDING", fixed = TRUE)
  expect_named(res, "north")
})
