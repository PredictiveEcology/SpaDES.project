test_that("findProjectPath searches upward to the git root, not just the start folder", {
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  dir.create(file.path(root, ".git"))
  sub <- file.path(root, "R", "deeper")
  dir.create(sub, recursive = TRUE)

  expect_identical(normalizePath(findProjectPath(sub), winslash = "/"), root)
  withr::with_dir(sub, {
    expect_identical(normalizePath(findProjectPath(), winslash = "/"), root)
    expect_identical(findProjectName(), basename(root))
  })
})

test_that("findProjectPath falls back on path when no project is above it", {
  # Only meaningful if nothing above tempdir() is a git repo or Rstudio project
  td <- withr::local_tempdir()
  skip_if(file.exists(file.path(dirname(td), ".git")))
  expect_identical(findProjectPath(td), td)
})
