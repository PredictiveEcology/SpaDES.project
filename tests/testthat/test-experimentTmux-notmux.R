## experimentTmux() outside tmux runs the queue in the calling R session. It used to run the
## worker script there, which quit() the session after the first job (killAndNewPane) and
## changed its working directory and .libPaths().

test_that("experimentTmux() outside tmux runs every job here, returns, and leaves the session as it was", {
  skip_on_cran()   # sources a global.R per job
  withr::local_envvar(TMUX = "")
  td <- withr::local_tempdir()
  ran <- file.path(td, "ran.txt")
  gp <- file.path(td, "global.R")
  writeLines(sprintf("cat(.ELFind, '\\n', file = %s, append = TRUE)", deparse(ran)), gp)
  df <- data.frame(.ELFind = c("job1", "job2"), .rep = 1:2, check.names = FALSE)
  wd0 <- getwd()
  lp0 <- .libPaths()

  suppressMessages(
    experimentTmux(df, global_path = gp, n_workers = 1L, pane_mode = "killAndNewPane",
                   queue_path = file.path(td, "q.rds"), delay_before_source = 0,
                   activeRunningPath = file.path(td, "active"), set_mouse = FALSE))

  expect_identical(trimws(readLines(ran)), c("job1", "job2"))
  q <- queueRead(file.path(td, "q.rds"))
  expect_true(all(q$status == "DONE"))
  expect_identical(getwd(), wd0)
  expect_identical(.libPaths(), lp0)
})
