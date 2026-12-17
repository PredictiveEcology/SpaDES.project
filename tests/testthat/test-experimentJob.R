## `job = { ... }`: the per-job code written inline instead of in a global.R. It is
## written to job.R beside the queue, which every launcher then runs as global_path.

test_that(".jobText keeps the block's comments when R kept the source, else writes the parsed code", {
  withSrc <- parse(text = "f({\n  # a comment\n  x <- 1   # trailing\n  y <- x + 1\n})", keep.source = TRUE)
  job <- withSrc[[1]][[2]]
  expect_identical(.jobText(job), c("x <- 1   # trailing", "  y <- x + 1"))

  noSrc <- parse(text = "f({ x <- 1; y <- x + 1 })", keep.source = FALSE)[[1]][[2]]
  expect_identical(.jobText(noSrc), c("x <- 1", "y <- x + 1"))
})

test_that("job and a non-default global_path cannot both be given", {
  skip_if_not_installed("future")   # sequential = TRUE needs it
  td <- withr::local_tempdir()
  expect_error(experimentFuture(data.frame(a = 1, b = 1), global_path = file.path(td, "g.R"),
                                job = { 1 }, sequential = TRUE, queue_path = file.path(td, "q.rds")),
               "not both")
})

test_that("experimentFuture(job = ) runs the block for every row, from job.R beside the queue", {
  skip_if_not_installed("future")
  td <- withr::local_tempdir()
  out <- file.path(td, "out"); dir.create(out)
  df <- data.frame(.place = c("A", "B"), .rep = 1, check.names = FALSE)
  suppressMessages(
    experimentFuture(df, sequential = TRUE, queue_path = file.path(td, "q.rds"), outDir = out,
                     job = {
                       saveRDS(.place, file.path(outDir, paste0(.place, ".rds")))
                     }))
  expect_setequal(list.files(out), c("A.rds", "B.rds"))
  expect_true(file.exists(file.path(td, "job.R")))
  expect_true(all(queueRead(file.path(td, "q.rds"))$status == "DONE"))
})

test_that("experimentTmux(job = ) outside tmux runs the block for every row", {
  skip_on_cran()   # sources the job per row
  withr::local_envvar(TMUX = "")
  td <- withr::local_tempdir()
  ran <- file.path(td, "ran.txt")
  df <- data.frame(.ELFind = c("job1", "job2"), .rep = 1:2, check.names = FALSE)
  suppressMessages(
    experimentTmux(df, n_workers = 1L, pane_mode = "killAndNewPane",
                   queue_path = file.path(td, "q.rds"), delay_before_source = 0,
                   activeRunningPath = file.path(td, "active"), set_mouse = FALSE,
                   ranFile = ran, job = { cat(.ELFind, "\n", file = ranFile, append = TRUE) }))
  expect_identical(trimws(readLines(ran)), c("job1", "job2"))
})

test_that("experimentSBATCH(job = ) points the Slurm job scripts at job.R beside the queue", {
  td <- withr::local_tempdir()
  es <- suppressMessages(experimentSBATCH(
    data.frame(.ELFind = "a", .rep = 1, check.names = FALSE), n_workers = 1L,
    queue_path = file.path(td, "q.rds"), log_dir = file.path(td, "logs"), dry_run = TRUE,
    job = { message("hello") }))
  jobFile <- normalizePath(file.path(td, "job.R"))
  expect_true(file.exists(jobFile))
  expect_true(any(grepl("message(\"hello\")", readLines(jobFile), fixed = TRUE)))
  # the script escapes the path for R and again for the shell; compare without separators
  noSep <- function(x) gsub("[\\\\/]", "", x)
  expect_true(any(grepl(noSep(jobFile), noSep(readLines(unlist(es$job_scripts)[[1]])), fixed = TRUE)))
})
