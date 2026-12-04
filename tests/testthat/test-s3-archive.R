## Public S3 (Arbutus) archives: a run archive at an https URL is read by plain HTTP Range requests and
## written with the rclone CLI. A local webfakes server that honours Range stands in for the bucket, and a
## fake `rclone` script on the PATH stands in for the upload. Nothing here touches the real network
## except the last test, which reads the public test object.

.s3Dir <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  simFile <- file.path(d, "runS3.rds"); saveRDS(list(a = 1:3), simFile)
  out1 <- file.path(d, "out1.txt"); writeLines("hello", out1)
  tarball <- suppressMessages(outTar(simFile, outputFiles = out1, runName = "runS3", verbose = FALSE))
  srv <- file.path(d, "served"); dir.create(srv)
  file.copy(c(tarball, file.path(d, "runS3_index.rds")), srv)
  list(srv = srv, tarball = tarball, d = d)
}

## serves <dir>/<name>; HEAD gives content-length, GET honours "Range: bytes=a-b" with a 206
.rangeApp <- function(dir) {
  app <- webfakes::new_app()
  app$use(function(req, res) {            # one handler: the path has a "<project>:<bucket>" part
    f <- file.path(dir, basename(req$path))
    if (!file.exists(f)) return(res$send_status(404L))
    bytes <- readBin(f, "raw", file.size(f))
    rg <- req$get_header("Range")
    if (is.null(rg)) return(res$send(bytes))
    ab <- as.numeric(strsplit(sub("bytes=", "", rg), "-")[[1]])
    res$set_status(206L)$send(bytes[(ab[1] + 1):(ab[2] + 1)])
  })
  app
}

test_that("reIndex and reGetMember read a public URL by Range, with no Google Drive", {
  skip_if_not_installed("webfakes"); skip_if_not_installed("httr")
  x <- .s3Dir()
  srv <- webfakes::local_app_process(.rangeApp(x$srv), start = TRUE)
  url <- paste0(srv$url(), "key:b/p/runS3.tar.gz")

  idx <- reIndex(url)
  expect_identical(idx, readRDS(file.path(x$srv, "runS3_index.rds")))
  expect_identical(reGetMember(url, "runS3.rds", index = idx), list(a = 1:3))
  expect_identical(readLines(reGetMember(url, "out1.txt", file = tempfile())), "hello")
  expect_identical(reGetMember(url, "runS3.rds"), list(a = 1:3))     # fetches the index itself
  expect_error(reIndex(paste0(srv$url(), "key:b/p/none.tar.gz")), "No index found")
})

test_that("reGetUntarLoad(remote = TRUE) names a URL archive by its file name", {
  skip_if_not_installed("webfakes"); skip_if_not_installed("httr")
  x <- .s3Dir()
  srv <- webfakes::local_app_process(.rangeApp(x$srv), start = TRUE)
  url <- paste0(srv$url(), "key:b/p/runS3.tar.gz")
  seen <- NULL
  local_mocked_bindings(.reLoadRemoteOne = function(gFile, ...) { seen <<- gFile; "sim" },
                        .package = "SpaDES.project")
  out <- reGetUntarLoad(url, destDir = tempdir(), remote = TRUE, verbose = FALSE)
  expect_identical(seen, url)
  expect_named(out, "runS3")
})

test_that("archiveLocation takes the url when there is one, else the driveId", {
  expect_identical(archiveLocation(data.frame(driveId = "ID1")), "ID1")           # an old ledger
  expect_identical(archiveLocation(data.frame(driveId = "ID1", url = NA_character_)), "ID1")
  expect_identical(archiveLocation(data.frame(driveId = NA_character_, url = "https://x/y.tar.gz")),
                   "https://x/y.tar.gz")
  expect_identical(archiveLocation(data.frame(driveId = "ID1", url = "https://x/y.tar.gz")),
                   "https://x/y.tar.gz")
})

test_that("outLedgerRow writes a url column right after driveId, NA by default", {
  skip_if_not_installed("sf")
  area <- sf::st_sfc(sf::st_point(c(1, 2)), crs = 4326)
  r <- outLedgerRow("a", NA_character_, saveTimes = 1, area = area, outputPath = "/p",
                    url = "https://x/a.tar.gz")
  expect_identical(names(r)[1:3], c("runName", "driveId", "url"))
  expect_identical(r$url, "https://x/a.tar.gz"); expect_true(is.na(r$driveId))
  r0 <- outLedgerRow("a", "ID", saveTimes = 1, area = area, outputPath = "/p")
  expect_identical(r0$url, NA_character_)
})

## ---- outUpload to a public S3 folder ------------------------------------------------------------

.fakeRclone <- function(body, env = parent.frame()) {
  bin <- withr::local_tempdir(.local_envir = env)
  f <- file.path(bin, "rclone")
  writeLines(c("#!/bin/sh", body), f); Sys.chmod(f, "755")
  withr::local_path(bin, .local_envir = env)
  withr::local_options(SpaDES.project.rcloneRemote = "newArbutus", .local_envir = env)
  bin
}

test_that("outUpload to a public S3 folder names the missing option or rclone", {
  tb <- withr::local_tempfile(fileext = ".tar.gz"); writeLines("x", tb)
  f <- "https://object-arbutus.alliancecan.ca/abc123:predictiveecology/runs"
  withr::local_options(SpaDES.project.rcloneRemote = NULL)
  expect_error(outUpload(tb, f), "SpaDES.project.rcloneRemote")
  withr::local_options(SpaDES.project.rcloneRemote = "newArbutus")
  withr::local_path(withr::local_tempdir(), action = "replace")
  expect_error(outUpload(tb, f), "rclone")
})

test_that("an rclone failure is an error, never a warning", {
  skip_on_os("windows"); skip_if_not_installed("reproducible")
  tb <- withr::local_tempfile(fileext = ".tar.gz"); writeLines("x", tb)
  .fakeRclone("exit 1")
  expect_error(suppressWarnings(
    outUpload(tb, "https://object-arbutus.alliancecan.ca/abc123:predictiveecology/runs")),
    "rclone")
})

## The public side is mocked: webfakes cannot answer a HEAD with a content-length. `bucket` is a folder
## the fake rclone copies into; the mocked HEAD reports the size of the file found there under the URL's name.
.mockBucket <- function(bucket, env = parent.frame()) {
  local_mocked_bindings(
    HEAD = function(url, ...) url,
    headers = function(x) {
      f <- file.path(bucket, basename(x))
      if (file.exists(f)) list(`content-length` = as.character(file.size(f))) else list()
    },
    .package = "httr", .env = env)
}

test_that("outUpload copies the tar and index with rclone, public-read, and checks the size", {
  skip_on_os("windows"); skip_if_not_installed("httr")
  x <- .s3Dir()
  bucket <- file.path(x$d, "bucket"); dir.create(bucket)
  log <- file.path(x$d, "rclone.log")
  ## `rclone copyto <file> <remote>:<bucket/prefix>/<name> --s3-acl public-read`
  .fakeRclone(c(sprintf("echo \"$@\" >> %s", log),
                sprintf("cp \"$2\" %s/$(basename \"$2\")", bucket)))
  .mockBucket(bucket)
  gf <- "https://object-arbutus.alliancecan.ca/key:bkt/pre/"
  res <- suppressMessages(outUpload(x$tarball, gf))
  expect_identical(res$url, "https://object-arbutus.alliancecan.ca/key:bkt/pre/runS3.tar.gz")
  expect_true(is.na(res$id))
  calls <- readLines(log)
  expect_length(calls, 2L)
  expect_true(all(grepl("--s3-acl public-read", calls, fixed = TRUE)))
  expect_true(any(grepl("copyto .*runS3.tar.gz newArbutus:bkt/pre/runS3.tar.gz", calls)))
  expect_true(any(grepl("runS3_index.rds newArbutus:bkt/pre/runS3_index.rds", calls)))
})

test_that("outUpload errors when the public copy differs in size from the local tarball", {
  skip_on_os("windows"); skip_if_not_installed("httr")
  x <- .s3Dir()
  bucket <- file.path(x$d, "bucket"); dir.create(bucket)
  .fakeRclone(sprintf("head -c 100 \"$2\" > %s/$(basename \"$2\")", bucket))
  .mockBucket(bucket)
  expect_error(suppressMessages(outUpload(x$tarball, "https://h/key:bkt/pre")), "content-length")
})

test_that("the public test archive can be read by URL", {
  skip_on_cran(); skip_if_offline("object-arbutus.alliancecan.ca"); skip_if_not_installed("httr")
  url <- "https://object-arbutus.alliancecan.ca/529feda02d404836b0e91b1d360b4df0:predictiveecology/nrvRuns_2026-11-18/4.1_NRV_370_1.tar.gz"
  idx <- reIndex(url)
  expect_s3_class(idx, "data.frame")
  expect_true(all(c("name", "offset", "size") %in% names(idx)))
  man <- grep("_manifest\\.rds$", idx$name, value = TRUE)[[1]]
  expect_type(reGetMember(url, man, index = idx), "list")     # one small member, by Range
})
