## At a job end the worker's pane title gets the run's status ("<title>: DONE"), so a finished or
## failed run shows in tmux without reading the queue (2026-12-04, MPB).
test_that(".setPaneTitle() sets the pane's title", {
  skip_on_cran()
  skip_on_os("windows")
  sock <- local_private_tmux()
  pane <- Sys.getenv("TMUX_PANE")
  capture.output(SpaDES.project:::.setPaneTitle(pane, "A159568-1-ecoregions_250: ERROR"))
  expect_equal(trimws(processx::run("tmux", c("-L", sock, "display", "-p", "-t", pane, "#{pane_title}"))$stdout),
               "A159568-1-ecoregions_250: ERROR")
})
