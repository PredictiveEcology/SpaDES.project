#' Partially or Fully Run `setupProject`
#'
#' \code{preRunSetupProject} parses an R script (default: \code{"global.R"}) and
#' evaluates its contents up to the \code{setupProject()} call, either fully or
#' partially based on the \code{upTo} argument. This is useful for initializing
#' only certain parts of a project without executing the entire setup.
#'
#' @param file Character string. Path to the R script containing the setup code.
#'   Defaults to \code{"global.R"}.
#' @param upTo Character or logical. If \code{TRUE}, evaluates all code up to and
#'   including the first \code{setupProject()} call within `file`.
#'   If a character string, only evaluates the code up to the `setupProject` plus
#'   the arguments up to the `upTo` named argument. Defaults to \code{"paths"} so
#'   that `paths` will be evaluated and availble to use.
#' @param envir The environment where the function should be finding objects. Defaults
#'   to `parent.frame()` so it can find them in the calling frame.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Parses the specified file using \code{parse()}.
#'   \item Identifies the line where \code{setupProject()} is called.
#'   \item Evaluates all code before the \code{setupProject()} call.
#'   \item Depending on \code{upTo}, evaluates either the full call or a subset
#'         of its arguments.
#' }
#'
#' This allows selective initialization of project components for debugging or
#' partial setup in large projects.
#'
#' @return The evaluated result of the executed portion of \code{setupProject()}.
#'   i.e., a `list` returned by \code{setupProject()}.
#'
#' @examples
#' \donttest{
#' \dontshow{origDir <- getwd()
#'           origLibPaths <- .libPaths()
#'           origRepos <- getOption("repos")
#'           origOpts <- options()}
#' # a global.R in a temporary project folder
#' prj <- file.path(tempdir(), "preRunSetupProjectExample")
#' dir.create(prj)
#' globalR <- file.path(prj, "global.R")
#' writeLines(c(paste0("projectPath <- ", deparse(prj)),
#'              "out <- SpaDES.project::setupProject(",
#'              "  paths = list(projectPath = projectPath,",
#'              "               packagePath = file.path(projectPath, 'packages')),",
#'              "  times = list(start = 0, end = 10)",
#'              ")"), globalR)
#' # Run the file up to setupProject(), and setupProject() only up to its 'paths' argument
#' result <- preRunSetupProject(file = globalR, upTo = "paths")
#' result$paths$modulePath
#' # upTo = TRUE runs the whole setupProject() call
#'
#' # undo setupProject(): restore .libPaths() and remove the project folders
#' teardownProject(result, origLibPaths)
#' \dontshow{setwd(origDir)
#'           newOpts <- setdiff(names(options()), names(origOpts))
#'           options(origOpts)
#'           options(setNames(vector("list", length(newOpts)), newOpts))
#'           options(repos = origRepos)}
#' }
#'
#' @seealso \code{\link{setupProject}}
#'
#' @export
preRunSetupProject <- function(file = "global.R", upTo = TRUE, envir = parent.frame()) {
  pp <- parse(file)
  whSetupProject <- grep("setupProject", pp)

  eval(pp[1:c(whSetupProject - 1)], envir = envir)
  if (isTRUE(upTo) || is.null(upTo) || identical(upTo, "")) {
    outs <-   eval(pp[whSetupProject], envir = envir)
  } else {
    upToNum <- grep(upTo, names(pp[[whSetupProject]][[3]]))
    outs <- eval(pp[[whSetupProject]][[3]][1:upToNum], envir = envir)
  }
  outs
}
