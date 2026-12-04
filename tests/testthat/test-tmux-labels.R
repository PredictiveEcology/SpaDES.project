## experimentTmux() labels its panes with @label (launcher, monitor, each worker's run and its status).
## A pane's title is overwritten by R's title escapes and other programs; @label is not (2026-12-04, MPB).

test_that(".tmuxSetLabel() sets a pane's @label, and does nothing outside tmux", {
  skip_on_cran()
  skip_on_os("windows")
  sock <- local_private_tmux()
  pane <- Sys.getenv("TMUX_PANE")
  label <- function() trimws(processx::run("tmux", c("-L", sock, "display", "-p", "-t", pane, "#{@label}"))$stdout)

  SpaDES.project:::.tmuxSetLabel(pane, "ecoregions_250: RUNNING")
  expect_equal(label(), "ecoregions_250: RUNNING")

  withr::with_envvar(c(TMUX = ""), SpaDES.project:::.tmuxSetLabel(pane, "ignored"))
  expect_equal(label(), "ecoregions_250: RUNNING")
  expect_silent(SpaDES.project:::.tmuxSetLabel("", "ignored"))
})
