utils::globalVariables(c(
  "..apCachedCols", ".N", "N", "Package", "VersionOK", "filenameFromFunction",
  "i.VersionOnRepos", "VersionOnRepos", "inequality", "keepBasedOnRedundantInequalities"
))


#' non-exported objects and functions from other packages
#'
#' Require's internals that SpaDES.project still needs. Both packages have the same
#' maintainer; Require will export these in a later release.
#'
#' @importFrom utils getFromNamespace
#' @importFrom Require tempfile2 .downloadFileMasterMainAuth
#' @importFrom Require trimRedundancies messageVerbose messageDF compareVersion2 setdiffNamed
#' @keywords internal
#' @rdname imports
whereInStack <- utils::getFromNamespace("whereInStack", "Require")

#' @rdname imports
downloadRepo <- utils::getFromNamespace("downloadRepo", "Require")

#' @rdname imports
splitGitRepo <- utils::getFromNamespace("splitGitRepo", "Require")

#' @rdname imports
isGitHub <- utils::getFromNamespace("isGitHub", "Require")

#' @rdname imports
linkOrCopy <- getFromNamespace("linkOrCopy", ns = "Require")

#' @rdname imports
copyPackageFilesInner <- getFromNamespace("copyPackageFilesInner", ns = "Require")

#' @rdname imports
substitutePackages <- getFromNamespace("substitutePackages", ns = "Require")

#' @rdname imports
DESCRIPTIONFileVersionV <- getFromNamespace("DESCRIPTIONFileVersionV", ns = "Require")

#' @rdname imports
getInStack <- utils::getFromNamespace("getInStack", "Require")

## Small helpers, the same as Require's own
colr <- function(..., digit = 32) paste0("\033[", digit, "m", paste0(...), "\033[39m")
yellow <- function(...) colr(..., digit = 33)
red <- function(...) colr(..., digit = 31)
blue <- function(...) colr(..., digit = 34)
green <- function(...) colr(..., digit = 32)

singularPlural <- function(singPlur, l, v) {
  singPlur[(if (!missing(v)) v > 1 else length(l) > 1) + 1]
}

.rndstr <- function(n = 1, len = 8) {
  unlist(lapply(character(n), function(x) {
    a <- c(0:9, letters, LETTERS)
    paste0(sample(a, size = len, replace = TRUE), collapse = "")
  }))
}

.basePkgs <- c("base", "boot", "class", "cluster", "codetools", "compiler",
               "datasets", "foreign", "graphics", "grDevices", "grid", "KernSmooth",
               "lattice", "MASS", "Matrix", "methods", "mgcv", "nlme", "nnet",
               "parallel", "rpart", "spatial", "splines", "stats", "stats4",
               "survival", "tcltk", "tools", "translations", "utils")

## reproducible's googledriveIDtoHumanURL() and isGoogleDriveDirectory()
googledriveIDtoHumanURL <- function(id) paste0("https://drive.google.com/file/d/", id)
isGoogleDriveDirectory <- function(url) {
  isFold <- grepl("folders", url)
  # a bare googledrive::as_id() has no "folders" in it: ask Drive
  if (isFold %in% FALSE && is(url, "drive_id"))
    isFold <- googledrive::is_folder(googledrive::drive_get(url))
  isFold
}

## Spatial packages (Require's .spatialPkgs, which Require 2.2.0 does not have)
.spatialPkgs <- c("lwgeom", "raster", "rgdal", "rgeos", "s2", "sf", "sp", "terra", "units")
.spatialPkgs[-which(.spatialPkgs %in% c("units"))]
