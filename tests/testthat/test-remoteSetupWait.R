## A remote host's other panes wait for its first pane's setup (.setup_bash()). They used to wait for
## a flag in the launching session's tempdir(), for 10 minutes, and never heard about a failed setup.
skip_on_os("windows")

runBash <- function(cmd) {
  out <- suppressWarnings(system2("bash", c("-c", shQuote(cmd)), stdout = TRUE, stderr = TRUE))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = out)
}

test_that("the first pane leaves a ready flag, or a failed flag when setup fails", {
  d <- withr::local_tempdir()
  expect_equal(runBash(.setup_bash("hostA", d, Sys.getpid(), setup_cmd = "true"))$status, 0L)
  expect_true(file.exists(.setup_flag_path("hostA", d, "ready")))

  expect_false(runBash(.setup_bash("hostB", d, Sys.getpid(), setup_cmd = "false"))$status == 0L)
  expect_true(file.exists(.setup_flag_path("hostB", d, "failed")))
  expect_false(file.exists(.setup_flag_path("hostB", d, "ready")))
})

test_that("a waiting pane starts on ready, and stops on a failed setup or a closed launcher", {
  d <- withr::local_tempdir()
  file.create(.setup_flag_path("hostA", d, "ready"))
  expect_equal(runBash(.setup_bash("hostA", d, Sys.getpid()))$status, 0L)

  file.create(.setup_flag_path("hostB", d, "failed"))
  r <- runBash(.setup_bash("hostB", d, Sys.getpid()))
  expect_false(r$status == 0L)
  expect_match(paste(r$out, collapse = "\n"), "Setup of hostB failed")

  ## a pid that has ended: no flag yet, and the pane stops at once instead of waiting
  p <- processx::process$new("true"); p$wait(); deadPid <- p$get_pid()
  t0 <- Sys.time()
  r <- runBash(.setup_bash("hostC", d, deadPid))
  expect_false(r$status == 0L)
  expect_match(paste(r$out, collapse = "\n"), "has ended")
  expect_lt(as.numeric(Sys.time() - t0, units = "secs"), 5)

  r <- runBash(.setup_bash("hostD", d, Sys.getpid(), wait_secs = 2))
  expect_false(r$status == 0L)
  expect_match(paste(r$out, collapse = "\n"), "took over")
})

test_that("the ready flag is in the folder given, not tempdir()", {
  d <- withr::local_tempdir()
  expect_equal(dirname(.setup_flag_path("birds", d)), d)
})
