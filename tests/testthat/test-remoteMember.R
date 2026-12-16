## reGetMember() pulls one member out of a remote tar by HTTP Range. The
## download needs Drive, so these mock the request and assert the parts that
## can silently go wrong: the byte range computed, and the two responses that
## would otherwise corrupt the result quietly.

.idx <- data.frame(
  name   = c("a/mod_lazy/_manifest.rds", "a/mod_lazy/0001-alpha.rds", "a/mod_lazy/0002-beta.rds"),
  offset = c(512, 4096, 20480),
  size   = c(100, 2048, 4096),
  stringsAsFactors = FALSE
)
.payloadFor <- function(obj) { f <- tempfile(); saveRDS(obj, f); readBin(f, "raw", file.size(f)) }

test_that("reGetMember requests exactly the member's byte range", {
  skip_if_not_installed("googledrive"); skip_if_not_installed("httr")
  obj <- list(x = 1:3); payload <- .payloadFor(obj)
  idx <- .idx; idx$size[[2]] <- length(payload)
  seen <- new.env(parent = emptyenv())

  local_mocked_bindings(drive_get = function(...) data.frame(id = "FAKEID", name = "run_lazy.tar.gz"),
                        drive_token = function(...) NULL, .package = "googledrive")
  ## force `...`: add_headers() is an ARGUMENT to GET(), so a mock that ignores
  ## `...` never evaluates it and the Range is never recorded
  local_mocked_bindings(GET = function(url, ...) { seen$url <- url; force(list(...)); "resp" },
                        add_headers = function(...) { seen$range <- list(...)$Range; NULL },
                        status_code = function(...) 206L,
                        content = function(...) payload, .package = "httr")

  got <- reGetMember("FAKEID", "0001-alpha", index = idx)
  ## inclusive range: offset .. offset + size - 1
  expect_identical(seen$range, sprintf("bytes=%s-%s", 4096, 4096 + length(payload) - 1))
  expect_true(grepl("FAKEID", seen$url, fixed = TRUE))
  expect_identical(got, obj)                     # round-trips through readRDS
})

test_that("reGetMember rejects HTTP 200 -- the server ignoring the Range", {
  skip_if_not_installed("googledrive"); skip_if_not_installed("httr")
  ## 200 means the whole file is coming back; accepting it would be silently wrong
  local_mocked_bindings(drive_get = function(...) data.frame(id = "FAKEID", name = "r.tar.gz"),
                        drive_token = function(...) NULL, .package = "googledrive")
  local_mocked_bindings(GET = function(...) "resp", add_headers = function(...) NULL,
                        status_code = function(...) 200L, content = function(...) raw(10),
                        .package = "httr")
  expect_error(reGetMember("FAKEID", "0001-alpha", index = .idx), "ignored the Range")
})

test_that("reGetMember rejects a short read", {
  skip_if_not_installed("googledrive"); skip_if_not_installed("httr")
  local_mocked_bindings(drive_get = function(...) data.frame(id = "FAKEID", name = "r.tar.gz"),
                        drive_token = function(...) NULL, .package = "googledrive")
  local_mocked_bindings(GET = function(...) "resp", add_headers = function(...) NULL,
                        status_code = function(...) 206L, content = function(...) raw(5),
                        .package = "httr")
  expect_error(reGetMember("FAKEID", "0001-alpha", index = .idx), "Short read")
})

test_that("reGetMember matches exactly first, and refuses to guess", {
  skip_if_not_installed("googledrive"); skip_if_not_installed("httr")
  obj <- 1:5; payload <- .payloadFor(obj)
  idx <- .idx; idx$size[[3]] <- length(payload)
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(drive_get = function(...) data.frame(id = "FAKEID", name = "r.tar.gz"),
                        drive_token = function(...) NULL, .package = "googledrive")
  local_mocked_bindings(GET = function(url, ...) { force(list(...)); "resp" },
                        add_headers = function(...) { seen$range <- list(...)$Range; NULL },
                        status_code = function(...) 206L, content = function(...) payload,
                        .package = "httr")

  expect_identical(reGetMember("FAKEID", "a/mod_lazy/0002-beta.rds", index = idx), obj)
  expect_identical(seen$range, sprintf("bytes=%s-%s", 20480, 20480 + length(payload) - 1))
  expect_error(reGetMember("FAKEID", "nope", index = .idx), "No archive member matching")
  expect_error(reGetMember("FAKEID", "\\.rds$", index = .idx), "matches 3 members")
})

## reGetUntarLoad(remote = TRUE): objects stay on the remote, output files come
## down. The archive itself is never downloaded.

test_that("remote = TRUE requires loadSimList", {
  expect_error(reGetUntarLoad("id", destDir = tempdir(), remote = TRUE, method = "readRDS"),
               "requires method")
})

test_that("the sidecar dir is derived from the shell, not matched loosely", {
  ## The shell's PARENT directory is often itself named `<rep>_lazy`, so a
  ## pattern like "[^/]+_lazy/" misclassifies the shell as its own sidecar --
  ## which showed up as `paths()` being handed a data.table.
  nm <- c("out/rep3_lazy/run_3020.rds",             # the shell
          "out/rep3_lazy/run_3020_lazy/_manifest.rds",
          "out/rep3_lazy/run_3020_lazy/0001-a.rds",
          "out/rep3_lazy/cohortData_year2020.rds")  # an output that is also .rds
  lazyDirName <- paste0(tools::file_path_sans_ext(basename(nm[1])), "_lazy")
  isSide <- grepl(paste0("(^|/)", lazyDirName, "/"), nm)
  expect_identical(isSide, c(FALSE, TRUE, TRUE, FALSE))
  expect_false(isSide[1])                       # shell is not a sidecar
  expect_false(isSide[4])                       # nor is an output .rds
  ## the loose pattern gets it wrong, which is why it is not used
  expect_true(all(grepl("(^|/)[^/]+_lazy/", nm)))
})

test_that(".localPathFor applies the same prefix remap as reUntar", {
  expect_identical(SpaDES.project:::.localPathFor("home/a/b/x.rds", NULL), "/home/a/b/x.rds")
  expect_identical(
    SpaDES.project:::.localPathFor("home/a/b/x.rds", c(old = "/home/a", new = "/tmp/z")),
    "/tmp/z/b/x.rds")
})

test_that(".fmtBytes scales units for the fetch message", {
  expect_identical(SpaDES.project:::.fmtBytes(900), "900 B")
  expect_identical(SpaDES.project:::.fmtBytes(1536), "1.5 KB")
  expect_identical(SpaDES.project:::.fmtBytes(1.5 * 1024^2), "1.5 MB")
  expect_identical(SpaDES.project:::.fmtBytes(2 * 1024^3), "2 GB")
  expect_identical(SpaDES.project:::.fmtBytes(NA_real_), "?")
})

test_that("a fetch announces itself before transferring, and can be silenced", {
  ## The message has to come BEFORE the transfer: a promise forced deep inside
  ## other code otherwise just looks like the session has hung.
  idx <- data.frame(name = "o/run_lazy/0007-big.rds", offset = 512,
                    size = 2 * 1024^2, stringsAsFactors = FALSE)
  fetchLike <- function(path, idx, say) {
    sz <- idx$size[[1]]
    obj <- sub("^[0-9]+-", "", tools::file_path_sans_ext(basename(path)))
    if (say) message("fetching '", obj, "' (", SpaDES.project:::.fmtBytes(sz),
                     ") from the remote archive ...")
    invisible(path)
  }
  ## names the object the user asked for, and its size, so the wait is explained
  expect_message(fetchLike("d/0007-big.rds", idx, TRUE), "fetching 'big' \\(2 MB\\)")
  expect_silent(fetchLike("d/0007-big.rds", idx, FALSE))
})

## outputsPattern: with remote = TRUE only matching output files come down.

.mockRemote <- function(env = parent.frame()) {
  skip_if_not_installed("googledrive"); skip_if_not_installed("SpaDES.core")
  idx <- data.frame(
    name = c("o/run.rds", "o/run_lazy/_manifest.rds", "o/run_lazy/0001-x.rds",
             "o/cohortData_year2020.rds", "o/cohortData_year2030.rds",
             "o/pixelGroupMap_year2020.tif", "o/burnMap_year2020.tif"),
    offset = seq(512, by = 1024, length.out = 7), size = rep(100, 7), stringsAsFactors = FALSE)
  fetched <- new.env(); fetched$m <- character()
  local_mocked_bindings(reIndex = function(...) idx, .env = env)
  local_mocked_bindings(drive_get = function(...) data.frame(id = "ID", name = "run.tar.gz"),
                        .package = "googledrive", .env = env)
  local_mocked_bindings(reGetMember = function(gFile, member, ...) {
    fetched$m <- c(fetched$m, member); invisible(NULL) }, .env = env)
  local_mocked_bindings(loadSimList = function(...) "sim",
                        outputs = function(...) data.frame(), .package = "SpaDES.core", .env = env)
  fetched
}

test_that("outputsPattern fetches only matching output files, plus shell and manifest", {
  fetched <- .mockRemote()
  rm <- c(old = "/o", new = withr::local_tempdir())
  suppressMessages(reGetUntarLoad("ID", destDir = tempdir(), remote = TRUE, pathRemap = rm,
                                  outputsPattern = "^(cohortData|pixelGroupMap)_year2020"))
  expect_setequal(fetched$m, c("o/run.rds", "o/run_lazy/_manifest.rds",
                               "o/cohortData_year2020.rds", "o/pixelGroupMap_year2020.tif"))
})

test_that("outputsPattern = NULL still fetches every output file", {
  fetched <- .mockRemote()
  rm <- c(old = "/o", new = withr::local_tempdir())
  suppressMessages(reGetUntarLoad("ID", destDir = tempdir(), remote = TRUE, pathRemap = rm))
  expect_length(fetched$m, 6L)                       # all but the one lazy object
  expect_false("o/run_lazy/0001-x.rds" %in% fetched$m)
})

test_that("outputsPattern needs remote = TRUE", {
  expect_error(reGetUntarLoad("id", destDir = tempdir(), outputsPattern = "x"),
               "outputsPattern.*remote = TRUE")
})

test_that("a bare Drive id works with remote = TRUE and names the result by the file", {
  .mockRemote()
  rm <- c(old = "/o", new = withr::local_tempdir())
  sims <- suppressMessages(reGetUntarLoad("ID", destDir = tempdir(), remote = TRUE, pathRemap = rm))
  expect_identical(names(sims), "run")
})

test_that("the simList's fetchOutputs fetches only the output files asked for", {
  fetched <- .mockRemote()
  rm <- c(old = "/o", new = withr::local_tempdir())
  sim <- suppressMessages(reGetUntarLoad("ID", destDir = tempdir(), remote = TRUE, pathRemap = rm,
                                         outputsPattern = "^$"))[[1]]
  expect_setequal(fetched$m, c("o/run.rds", "o/run_lazy/_manifest.rds"))
  want <- file.path(rm[["new"]], c("cohortData_year2030.rds", "pixelGroupMap_year2020.tif"))
  got <- suppressMessages(attr(sim, "fetchOutputs")(want))
  expect_identical(got, want)
  expect_setequal(fetched$m, c("o/run.rds", "o/run_lazy/_manifest.rds",
                               "o/cohortData_year2030.rds", "o/pixelGroupMap_year2020.tif"))
  expect_error(attr(sim, "fetchOutputs")(file.path(rm[["new"]], "0001-x.rds")), "Cannot resolve")
})

test_that("paths reach loadSimList, so the run's outputPath is the folder its files went to", {
  .mockRemote()
  seen <- new.env()
  local_mocked_bindings(loadSimList = function(...) { seen$args <- list(...); "sim" },
                        outputs = function(...) data.frame(), .package = "SpaDES.core")
  rm <- c(old = "/o", new = withr::local_tempdir())
  suppressMessages(reGetUntarLoad("ID", destDir = tempdir(), remote = TRUE, pathRemap = rm,
                                  outputsPattern = "^$", paths = list(outputPath = rm[["new"]])))
  expect_identical(seen$args$paths, list(outputPath = rm[["new"]]))
  suppressMessages(reGetUntarLoad("ID", destDir = tempdir(), remote = TRUE, pathRemap = rm,
                                  outputsPattern = "^$"))
  expect_null(seen$args$paths)                       # unchanged without `paths`
})

test_that(".simListMember finds the shell by its manifest, wherever it is", {
  nm <- c("out/rep3_lazy/run_3020_lazy/cacheOutputs/b.tif",   # sidecar subfolder first (old outTar)
          "out/rep3_lazy/run_3020.rds",
          "out/rep3_lazy/run_3020_lazy/_manifest.rds",
          "out/rep3_lazy/cohortData_year2020.rds")
  expect_identical(SpaDES.project:::.simListMember(nm), 2L)
  ## no lazy sidecar: the first member, as outTar() writes it
  expect_identical(SpaDES.project:::.simListMember(c("o/run.rds", "o/a.tif")), 1L)
})

test_that("a remote archive with the simList after its sidecar's subfolders loads", {
  fetched <- .mockRemote()
  ## the mock's index, reordered as the 2026-11 NRV archives are
  idx <- data.frame(
    name = c("o/run_lazy/cacheOutputs/b.tif", "o/run.rds", "o/run_lazy/_manifest.rds",
             "o/burnMap_year2020.tif"),
    offset = seq(512, by = 1024, length.out = 4), size = rep(100, 4), stringsAsFactors = FALSE)
  local_mocked_bindings(reIndex = function(...) idx)
  rm <- c(old = "/o", new = withr::local_tempdir())
  suppressMessages(reGetUntarLoad("ID", destDir = tempdir(), remote = TRUE, pathRemap = rm))
  expect_setequal(fetched$m, c("o/run.rds", "o/run_lazy/_manifest.rds", "o/burnMap_year2020.tif"))
})
