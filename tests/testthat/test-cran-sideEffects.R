## Side effects that CRAN policy limits: options left changed, files written by default.

test_that("setupPackages() puts options(repos) back after using the Linux binary repository", {
  testthat::local_mocked_bindings(
    setLinuxBinaryRepo = function(...) options(repos = c(CRAN = "https://binary.example/cran")),
    .package = "Require")
  withr::local_options(repos = c(CRAN = "https://cloud.r-project.org"),
                       spades.useRequire = FALSE)
  lib <- withr::local_tempdir()
  suppressMessages(
    setupPackages("fakeA", modulePackages = list(), require = list(), paths = list(),
                  libPaths = lib, standAlone = FALSE, setLinuxBinaryRepo = TRUE,
                  envir = new.env(), callingEnv = new.env(), verbose = 0))
  expect_identical(getOption("repos"), c(CRAN = "https://cloud.r-project.org"))
})

test_that("updateRprofile defaults to interactive(): no .Rprofile is written under Rscript", {
  withr::local_options(SpaDES.project.updateRprofile = NULL, spades.projectPath = NULL)
  expect_identical(eval(formals(setupProject)$updateRprofile), interactive())
  expect_identical(spadesProjectOptions()$SpaDES.project.updateRprofile, interactive())
  withr::local_options(SpaDES.project.updateRprofile = TRUE)
  expect_true(eval(formals(setupProject)$updateRprofile))
})
