## `script =`: a path to the R script each job runs, or the code itself as a `{ ... }`
## block, which is written beside the queue and run from there by every launcher.

test_that(".scriptText keeps the block's comments and tabs when R kept the source, else writes the parsed code", {
  withSrc <- parse(text = "f({\n  # a comment\n  x <- 1   # trailing\n  y <- x + 1\n})", keep.source = TRUE)
  expect_identical(.scriptText(withSrc[[1]][[2]]), c("x <- 1   # trailing", "  y <- x + 1"))

  tabs <- parse(text = "f({\n\tx <- 1\n\ty <- 2\n})", keep.source = TRUE)
  expect_identical(.scriptText(tabs[[1]][[2]]), c("x <- 1", "\ty <- 2"))

  noSrc <- parse(text = "f({ x <- 1; y <- x + 1 })", keep.source = FALSE)[[1]][[2]]
  expect_identical(.scriptText(noSrc), c("x <- 1", "y <- x + 1"))
})

test_that("script must be a path or a literal block; global_path is the old name", {
  td <- withr::local_tempdir()
  q <- file.path(td, "q.rds")
  df <- data.frame(a = 1, b = 1)
  blk <- quote({ 1 })
  expect_error(experimentFuture(df, script = blk, sequential = TRUE, queue_path = q),
               "file path, or a `\\{ ... \\}` block")
  expect_error(experimentFuture(df, script = "s.R", global_path = "g.R", sequential = TRUE,
                                queue_path = q), "not both")
  expect_warning(sc <- .scriptToPath(quote("global.R"), function() "global.R", TRUE,
                                     list(global_path = "g.R", outDir = "o"), q, "x.rds"),
                 "now called `script`")
  expect_identical(sc, list(path = "g.R", dots = list(outDir = "o")))
})

test_that("experimentFuture(script = { }) runs the block for every row, from <queue>_script.R beside the queue", {
  td <- withr::local_tempdir()
  out <- file.path(td, "out"); dir.create(out)
  df <- data.frame(.place = c("A", "B"), .rep = 1, check.names = FALSE)
  suppressMessages(
    experimentFuture(df, sequential = TRUE, queue_path = file.path(td, "q.rds"), outDir = out,
                     script = {
                       saveRDS(.place, file.path(outDir, paste0(.place, ".rds")))
                     }))
  expect_setequal(list.files(out), c("A.rds", "B.rds"))
  expect_true(file.exists(file.path(td, "q_script.R")))
  expect_true(all(queueRead(file.path(td, "q.rds"))$status == "DONE"))
})

test_that("experimentTmux(script = { }) outside tmux runs the block for every row", {
  skip_on_cran()   # sources the script per row
  withr::local_envvar(TMUX = "")
  td <- withr::local_tempdir()
  ran <- file.path(td, "ran.txt")
  df <- data.frame(.ELFind = c("job1", "job2"), .rep = 1:2, check.names = FALSE)
  suppressMessages(
    experimentTmux(df, n_workers = 1L, pane_mode = "killAndNewPane",
                   queue_path = file.path(td, "q.rds"), delay_before_source = 0,
                   activeRunningPath = file.path(td, "active"), set_mouse = FALSE,
                   ranFile = ran, script = { cat(.ELFind, "\n", file = ranFile, append = TRUE) }))
  expect_identical(trimws(readLines(ran)), c("job1", "job2"))
})

test_that("experimentSBATCH(script = { }) points the Slurm job scripts at <queue>_script.R", {
  td <- withr::local_tempdir()
  es <- suppressMessages(experimentSBATCH(
    data.frame(.ELFind = "a", .rep = 1, check.names = FALSE), n_workers = 1L,
    queue_path = file.path(td, "q.rds"), log_dir = file.path(td, "logs"), dry_run = TRUE,
    script = { message("hello") }))
  scriptFile <- normalizePath(file.path(td, "q_script.R"))
  expect_true(file.exists(scriptFile))
  expect_true(any(grepl("message(\"hello\")", readLines(scriptFile), fixed = TRUE)))
  # the job script escapes the path for R and again for the shell; compare without separators
  noSep <- function(x) gsub("[\\\\/]", "", x)
  expect_true(any(grepl(noSep(scriptFile), noSep(readLines(unlist(es$job_scripts)[[1]])), fixed = TRUE)))
})
