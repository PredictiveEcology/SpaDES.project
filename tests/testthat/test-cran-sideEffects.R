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

test_that("setupStudyArea() without paths downloads into spades.inputPath or the user cache, not the working directory", {
  seen <- NULL
  local_mocked_bindings(getStudyArea = function(studyArea, paths, verbose) {
    seen <<- paths
    NULL
  })
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  withr::local_options(reproducible.useCache = FALSE, spades.inputPath = NULL)
  setupStudyArea(list(country = "LIE"), verbose = 0)
  expect_identical(seen$inputPath, tools::R_user_dir("SpaDES.project", "cache"))
  expect_true(dir.exists(seen$inputPath))
  ip <- file.path(tempdir(), "saInputs")
  withr::local_options(spades.inputPath = ip)
  setupStudyArea(list(country = "LIE"), verbose = 0)
  expect_identical(seen$inputPath, ip)
})

test_that("a project in tempdir() gets its package library there, not in the user's R_user_dir()", {
  setupTest()
  nm <- "spadesProjectTempLibTest"
  userLib <- tools::R_user_dir(nm, "data")
  if (!dir.exists(userLib)) withr::defer(unlink(userLib, recursive = TRUE))
  prj <- file.path(withr::local_tempdir(), nm)
  withr::local_dir(tempdir())
  withr::local_libpaths(.libPaths())
  withr::local_options(spades.packagePath = NULL, spades.useRequire = FALSE)
  local_mocked_bindings(setupSpaDES.ProjectDeps = function(...) invisible(NULL))
  paths <- suppressWarnings(setupPaths(paths = list(projectPath = prj), Restart = FALSE,
                                       updateRprofile = FALSE, verbose = -2))
  expect_true(fs::path_has_parent(normPath(paths$packagePath), normPath(prj)))
  expect_false(dir.exists(userLib))
})
