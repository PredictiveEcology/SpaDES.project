## .remoteHomeWritesOK(): remote setup writes to the remote's ~/.Rprofile, ~/.Renviron and git
## credential store only with consent (CRAN policy on the user's home filespace).

test_that("the option answers without asking", {
  testthat::local_mocked_bindings(isInteractive = function() stop("must not ask"))
  withr::local_options(SpaDES.project.remoteHomeWrites = TRUE)
  expect_true(.remoteHomeWritesOK("hostA"))
  withr::local_options(SpaDES.project.remoteHomeWrites = FALSE)
  expect_false(.remoteHomeWritesOK("hostA"))
})

test_that("unset and not interactive: no writes, and a message naming the option", {
  testthat::local_mocked_bindings(isInteractive = function() FALSE)
  withr::local_options(SpaDES.project.remoteHomeWrites = NULL)
  expect_message(ok <- .remoteHomeWritesOK("hostA"), "SpaDES.project.remoteHomeWrites = TRUE")
  expect_false(ok)
})
