## A respawned tmux worker (killAndNewPane) used to build the next job's library path from its own
## .libPaths(), where this job's snapshot had replaced the project library. The next job then ran from,
## and snapshotted, the snapshot or (once it was released) the next library on the path, nesting
## <lib>_snapshots/lib_x_snapshots/... folders, e.g. in the user's home library.
test_that("the next job starts from the libraries the worker was given, not this job's snapshot", {
  withr::local_libpaths(.libPaths())
  withr::local_envvar(SPADES_PROJECT_WORKER_LIBS = NA, SPADES_PROJECT_LIB_SNAPSHOT = NA)
  base <- withr::local_tempdir()
  base <- normalizePath(base)
  dir.create(file.path(base, "fakePkg"))
  writeLines("Package: fakePkg", file.path(base, "fakePkg", "DESCRIPTION"))
  given <- c(base, .libPaths())

  eval(parse(text = paste0(.workerLibCode(given), .librarySnapshotCode(base))))
  withr::defer(unlink(dirname(Sys.getenv("SPADES_PROJECT_LIB_SNAPSHOT")), recursive = TRUE))
  snap <- Sys.getenv("SPADES_PROJECT_LIB_SNAPSHOT")
  expect_true(nzchar(snap))
  expect_identical(.libPaths()[1L], snap)     # this job runs on its snapshot
  expect_false(base %in% .libPaths())

  expect_identical(.workerLibPaths(), given)  # the next job starts as this one did
  code <- .build_worker_r_expr("q.rds", "global.R", "requeue", quote(x), withr::local_tempdir(),
                               NULL, "killAndNewPane", NULL, NULL, NULL, lib_path = .workerLibPaths())
  expect_match(code, deparse1(base), fixed = TRUE)
  expect_no_match(code, basename(snap), fixed = TRUE)
})

test_that("outside a worker, .workerLibPaths() is .libPaths()", {
  withr::local_envvar(SPADES_PROJECT_WORKER_LIBS = NA)
  expect_identical(.workerLibPaths(), .libPaths())
})
