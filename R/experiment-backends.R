## experiment(): one entry point for the three ways to describe a set of runs (one simList with
## alternatives, several simLists, or a design data.frame plus the code each row runs), and five
## backends for where the runs go. Each backend is also a function of its own name:
## experimentSequential(), experimentParallel(), experimentTmux(), experimentSlurm(), experimentFuture().
## See https://github.com/PredictiveEcology/SpaDES.project/issues/272.

.experimentBackends <- c("sequential", "parallel", "tmux", "slurm", "future")

#' Run an experiment: many simulations, in this session, in parallel, in tmux, on Slurm, or on a `future` plan
#'
#' `experiment()` runs a set of simulations, described in one of three ways, on one of five
#' backends. Every run goes through a job queue on disk, so a crashed or stopped experiment
#' resumes where it left off, and the same call moves from this session to a cluster by
#' changing `backend`.
#'
#' **What to run** (the first argument):
#'
#' 1. **One `simList` and alternatives to try.** `experiment(sim, params = ..., modules = ...,
#'    replicates = 3)` runs every combination (see [factorialDesign()]), as the original
#'    `experiment()` did.
#' 2. **Several `simList`s.** `experiment(list(base = sim1, noFire = sim2), replicates = 2)`
#'    runs each one `replicates` times, as [experiment2()] did.
#' 3. **A design `data.frame` and the code each row runs.**
#'    `experiment(places, run = { ... })` or `experiment(places, run = "global.R")`. Each row's
#'    columns are objects the code can use (a column `.place` becomes an object `.place`).
#'
#' **Where it runs** (`backend`):
#'
#' \describe{
#'   \item{`"sequential"` (default)}{One run after another in this R session. `experiment()`
#'     returns the results.}
#'   \item{`"parallel"`}{`n_workers` background R sessions on this machine, or on other
#'     machines with `cores = c("birds", "fire")`. Same as [experimentParallel()].}
#'   \item{`"tmux"`}{One tmux pane per worker, to watch or debug the runs. Same as [experimentTmux()].}
#'   \item{`"slurm"`}{Slurm jobs on an HPC cluster. Same as [experimentSlurm()].}
#'   \item{`"future"`}{Workers on the plan you set with `future::plan()`; `experiment()` never
#'     sets one. Same as [experimentFuture()].}
#' }
#'
#' With a backend other than `"sequential"`, `experiment()` returns at once and the runs
#' continue in the background. Collect their results with `experimentResults()` once they are
#' done (e.g., after [awaitExperimentFuture()]).
#'
#' **Results.** Each run's result is saved in a folder beside the queue (`<queue>_results`): the
#' `simList` that [SpaDES.core::spades()] returns (forms 1 and 2), or the value of the last line of
#' `run` (form 3). `experimentResults()` reads them back: a [simLists][simLists-class] for forms 1
#' and 2, as the original `experiment()` returned, and a named list for form 3. With
#' `clearSimEnv = TRUE`, each `simList` is saved without the objects in `envir(sim)`, which keeps the
#' files small. For Slurm, or workers on other machines, the queue must be on storage they share.
#'
#' @param x What to run: a `simList`, a list of `simList`s, or a design `data.frame` (see above).
#' @param run Form 3 only: the code each row runs, as a file path (`run = "global.R"`) or as a
#'   `{ ... }` block written in the call. A block is written to a file beside the queue, so it
#'   cannot see objects of this session; give them in `...`.
#' @param backend Where the runs go: `"sequential"` (default), `"parallel"`, `"tmux"`, `"slurm"`
#'   or `"future"`.
#' @param queue_path The job queue file. Form 3: default `"experiment_queue.rds"` in the working
#'   directory, and calling `experiment()` again with the same queue resumes it. Forms 1 and 2:
#'   default a new queue in `tempdir()` for each call.
#' @param clearSimEnv Logical. Save each run's `simList` without the objects in its `envir(sim)`.
#'   Default `FALSE`.
#' @param sim Deprecated name of `x`, kept for old calls.
#' @param ... Form 3: passed to the backend's function, e.g. `n_workers`, `cores`, `log_dir`;
#'   other named arguments are objects every run can use. Forms 1 and 2: backend arguments the
#'   same way, and any other named argument is passed to [SpaDES.core::spades()] (e.g. `debug`,
#'   `events`).
#' @param replicates Forms 1 and 2: the number of times to run each `simList`.
#' @param params Form 1: like for [SpaDES.core::simInit()], but for each parameter, a list of
#'   alternative values.
#' @param modules Form 1: like for [SpaDES.core::simInit()], but a list of `module` names (as strings).
#' @param objects Form 1: like for [SpaDES.core::simInit()], but a list of named lists of named objects.
#' @param inputs Form 1: like for [SpaDES.core::simInit()], but a list of `inputs` data.frames.
#' @param substrLength Form 1: while making `outputPath` for each run, the number of characters
#'   kept from each factor level.
#' @param dirPrefix Form 1: a prefix for the run folder names.
#' @param saveExperiment Form 1: save the experimental design to `experimentFile`. Default `TRUE`.
#' @param experimentFile Form 1: file name for the design, saved in `outputPath(sim)` in
#'   `.RData` format.
#' @param notOlderThan Unused; kept for old calls.
#' @param cl Deprecated and ignored; use `backend`.
#'
#' @return `"sequential"`: the results (see above), invisibly for forms 1 and 2. Other backends:
#'   the backend function's handle; give it to `experimentResults()` later.
#'
#' @examples
#' \dontrun{
#' ## 3. a design and the code each row runs, here in this session
#' places <- data.frame(.place = c("north", "south"))
#' res <- experiment(places, run = {
#'   paste("ran", .place)
#' })
#' res   # list(north = "ran north", south = "ran south")
#'
#' ## the same experiment on 2 background R sessions; collect the results when done
#' ef <- experiment(places, run = { paste("ran", .place) }, backend = "parallel", n_workers = 2,
#'                  queue_path = "places_queue.rds")
#' awaitExperimentFuture(ef)
#' experimentResults(ef)
#'
#' ## on your own future plan
#' future::plan(future::multisession, workers = 2)
#' ef <- experiment(places, run = "global.R", backend = "future", queue_path = "places2.rds")
#'
#' ## 1. one simList, two values of a parameter, two replicates each
#' sims <- experiment(sim, params = list(caribouMovement = list(N = c(10, 20))), replicates = 2)
#' ## 2. several simLists
#' sims <- experiment(list(base = sim1, noFire = sim2), replicates = 2, clearSimEnv = TRUE)
#' }
#'
#' @export
#' @rdname experiment
#' @seealso [experimentResults()], [factorialDesign()], [experiment_family]
experiment <- function(x, run, replicates = 1, params, modules, objects = list(), inputs,
                       backend = .experimentBackends, queue_path = NULL, clearSimEnv = FALSE,
                       dirPrefix = "simNum", substrLength = 3, saveExperiment = TRUE,
                       experimentFile = "experiment.RData", notOlderThan, cl, sim, ...) {
  if (missing(x) && !missing(sim)) x <- sim
  backend <- match.arg(backend)
  launcher <- switch(backend, sequential = experimentSequential, parallel = experimentParallel,
                     tmux = experimentTmux, slurm = experimentSlurm, future = experimentFuture)
  dots <- list(...)

  isSim <- function(s) methods::is(s, "simList")
  if (is.data.frame(x)) {
    if (missing(run))
      stop("experiment(<data.frame>) needs `run`: a file path or a `{ ... }` block", call. = FALSE)
    if (is.null(queue_path)) queue_path <- file.path(getwd(), "experiment_queue.rds")
    global_path <- .runToPath(substitute(run), function() run, queue_path)
    df <- x
    jobObjects <- list()
    runNameLabel <- NULL
  } else {
    if (!missing(run))
      stop("`run` is for a design data.frame; a simList's runs call spades()", call. = FALSE)
    isSimList <- is.list(x) && length(x) && all(vapply(x, isSim, logical(1)))
    if (!isSim(x) && !isSimList)   # before the Suggests check, so a wrong `x` says so
      stop("`x` must be a `simList`, a list of `simList`s, or a design data.frame", call. = FALSE)
    .experiment2RequireDeps()
    if (isSim(x)) {
      if (!missing(cl) && !is.null(cl))
        message("`cl` is deprecated in experiment(); choose where runs go with `backend`. Ignoring `cl`.")
      if (missing(params)) params <- list()
      if (missing(modules)) modules <- list(unlist(SpaDES.core::modules(x)))
      if (missing(inputs)) inputs <- list()
      if (length(objects) == 1) objects <- unlist(objects, recursive = FALSE)
      built <- .experimentFactorialSims(x, replicates, params, modules, objects, inputs,
                                        dirPrefix, substrLength)
      if (saveExperiment) {
        experiment <- built$experiment
        save(experiment, file = file.path(SpaDES.core::outputPath(x), experimentFile))
      }
      sims <- built$sims
      design <- built$experiment
    } else {
      sims <- .experimentListSims(x, replicates)
    }
    ## its own folder: the launchers keep the jobs' objects in a file beside the queue
    if (is.null(queue_path)) queue_path <- file.path(tempfile("experiment"), "experiment_queue.rds")
    dir.create(dirname(queue_path), recursive = TRUE, showWarnings = FALSE)
    ## backend arguments go to the backend; the rest, as in the old experiment(), to spades()
    isBackendArg <- names(dots) %in% names(formals(launcher))
    ## each job copies its simList, so replicates of one simList do not share its envir
    jobObjects <- list(.experimentSims = sims, .experimentSpadesArgs = dots[!isBackendArg])
    dots <- dots[isBackendArg]
    global_path <- .runToPath(quote({
      sim <- reproducible::Copy(.experimentSims[[simName]])
      do.call(SpaDES.core::spades, c(list(sim), .experimentSpadesArgs))
    }), NULL, queue_path)
    df <- data.frame(simName = names(sims))
    runNameLabel <- "simName"
  }

  resultsDir <- .resultsDir(queue_path)
  if (!is.data.frame(x) && isSim(x)) {   # form 1's design, attached to the results as before
    dir.create(resultsDir, recursive = TRUE, showWarnings = FALSE)
    saveRDS(design, file.path(resultsDir, "experiment.rds"))
  }
  args <- c(list(df = df, global_path = global_path, queue_path = queue_path), dots,
            if (!is.null(runNameLabel)) list(runNameLabel = runNameLabel),
            jobObjects,
            list(.experimentResultsDir = resultsDir, .experimentClearSimEnv = isTRUE(clearSimEnv)))
  ## quote = TRUE: a call given as a value (statusCalculate = quote({...})) reaches the launcher as a call,
  ## not evaluated here
  handle <- do.call(launcher, args, quote = TRUE)
  if (backend != "sequential") return(handle)
  res <- experimentResults(queue_path)
  if (is.data.frame(x)) res else invisible(res)
}

## Form 1: the factorial set of simLists, each with its own outputPath (see .buildExperimentSim()).
.experimentFactorialSims <- function(sim, replicates, params, modules, objects, inputs,
                                     dirPrefix, substrLength) {
  factorialExp <- factorialDesign(sim = sim, params = params, modules = modules,
                                  objects = objects, inputs = inputs, replicates = replicates)
  replicatesSeq <- if (length(replicates) == 1 && replicates > 1) seq_len(replicates) else replicates
  built <- lapply(seq_len(NROW(factorialExp)), .buildExperimentSim, sim = sim,
                  factorialExp = factorialExp, modules = modules, paramsAlt = params,
                  dirPrefix = dirPrefix, numExpLevels = max(factorialExp$expLevel),
                  substrLength = substrLength, replicates = replicatesSeq, inputs = inputs,
                  objects = objects)
  experimentDF <- data.frame(data.table::rbindlist(lapply(built, `[[`, 2), fill = TRUE,
                                                   use.names = TRUE), stringsAsFactors = FALSE)
  keepCols <- names(experimentDF) %in% c(names(factorialExp),
                                         "param"[length(params) > 1], "module"[length(params) > 1],
                                         "modules"[length(modules) > 1], "val"[length(params) > 1])
  sims <- lapply(built, `[[`, 1)
  names(sims) <- paste0("sim", seq_along(sims))
  list(sims = sims, experiment = list(expDesign = factorialExp, expVals = experimentDF[, keepCols]))
}

## Form 2: each simList `replicates` times, named <name>_rep<n>, each in its own outputPath
## subfolder (as experiment2() did).
.experimentListSims <- function(ll, replicates) {
  if (length(replicates) != 1) stop("replicates argument must be length 1", call. = FALSE)
  ll <- updateNames(ll, as.character(seq_along(ll)))
  simNames <- rep(names(ll), times = replicates)
  repNums <- rep(seq_len(replicates), each = length(ll))
  nams <- paste(simNames, SpaDES.core::paddedFloatToChar(repNums, padL = max(nchar(repNums))),
                sep = "_rep")
  sims <- Map(function(s, nam) {
    SpaDES.core::outputPath(s) <- file.path(SpaDES.core::outputPath(s), nam)
    s
  }, ll[simNames], nams)
  stats::setNames(sims, nams)
}

## `run` as a file: a path is used as is; a `{ ... }` block is written to <queue>_run.R beside the
## queue, so every backend runs it the same way (as global_path) and the file records what ran.
.runToPath <- function(expr, value, queue_path) {
  if (is.call(expr) && identical(expr[[1L]], as.name("{"))) {
    path <- file.path(dirname(normalizePath(queue_path, mustWork = FALSE)),
                      paste0(tools::file_path_sans_ext(basename(queue_path)), "_run.R"))
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(c("# Written from the `run = { ... }` argument of experiment(); edit that, not this file.",
                 .runText(expr)), path)
    return(path)
  }
  path <- value()
  if (!is.character(path) || length(path) != 1L || is.na(path))
    stop("`run` must be a file path, or a `{ ... }` block written in the call itself", call. = FALSE)
  path
}

## The block's own text, the lines between its braces with their comments, when R kept the source;
## otherwise the code as parsed.
.runText <- function(expr) {
  sr <- attr(expr, "srcref")
  whole <- attr(expr, "wholeSrcref")
  if (is.list(sr) && length(sr) > 1L && !is.null(whole)) {
    open <- sr[[1L]][1L]     # the line of `{`
    close <- whole[3L]       # the line of `}`
    if (close - open >= 2L)
      return(getSrcLines(attr(sr[[1L]], "srcfile"), open + 1L, close - 1L))
  }
  unlist(lapply(as.list(expr)[-1L], deparse))
}

.resultsDir <- function(queue_path)
  file.path(dirname(normalizePath(queue_path, mustWork = FALSE)),
            paste0(tools::file_path_sans_ext(basename(queue_path)), "_results"))

## Called by the worker after each job (tmuxRunNextWorker()). Saves the job's value only when
## experiment() gave the jobs .experimentResultsDir; a launcher called directly saves nothing.
.saveJobResult <- function(value, env, row) {
  force(value)   # the job itself: it runs whether or not its value is saved
  dir <- get0(".experimentResultsDir", envir = env, inherits = TRUE)
  if (is.null(dir)) return(invisible(NULL))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (methods::is(value, "simList")) {
    if (isTRUE(get0(".experimentClearSimEnv", envir = env, inherits = TRUE))) {
      e <- SpaDES.core::envir(value)
      rm(list = ls(e, all.names = TRUE), envir = e)
    }
    ## .wrap() the objects, as Cache() does, so terra objects in envir(sim) survive the file. Not the
    ## hidden ones (module functions), and an object .wrap() cannot handle is saved as it is.
    ## Workers set terra's todisk = TRUE; under it, terra 1.9.60's wrap() of an in-memory raster
    ## takes its write-to-file branch, which uses an undefined `path`. Off while saving.
    if (isNamespaceLoaded("terra")) {
      todisk <- terra::terraOptions(print = FALSE)$todisk
      terra::terraOptions(todisk = FALSE)
      on.exit(terra::terraOptions(todisk = todisk), add = TRUE)
    }
    ## Wrapped in place only while saving: SpaDES.core keeps the last simList (savedSimEnv()) and
    ## the next spades() call uses it.
    e <- SpaDES.core::envir(value)
    orig <- mget(ls(e), envir = e)
    on.exit(list2env(orig, envir = e), add = TRUE)
    for (nm in names(orig))
      assign(nm, tryCatch(reproducible::.wrap(orig[[nm]], cachePath = dir),
                          error = function(err) orig[[nm]]), envir = e)
    saveRDS(value, file.path(dir, sprintf("row%05d_simList.rds", row)))
  } else {
    saveRDS(value, file.path(dir, sprintf("row%05d.rds", row)))
  }
  invisible(NULL)
}

## the reverse of .saveJobResult() for a simList
.readSimResult <- function(file, dir) {
  s <- readRDS(file)
  e <- SpaDES.core::envir(s)
  for (nm in ls(e))
    assign(nm, reproducible::.unwrap(get(nm, envir = e), cachePath = dir), envir = e)
  s
}

#' Collect the results of an `experiment()`
#'
#' Reads back each finished run's result, saved by [experiment()].
#'
#' @param x The queue file of the experiment, or the handle `experiment()` returned.
#'
#' @return For an experiment of `simList`s, a [simLists][simLists-class] object (see
#'   [as.data.table.simLists()]). For a design `data.frame`, a list with each finished row's
#'   result, named by its first column(s). Rows with no result (not finished, or failed) are
#'   left out, with a message giving how many and their statuses.
#'
#' @export
#' @seealso [experiment()]
experimentResults <- function(x) {
  queue_path <- if (is.list(x) && !is.null(x$queue_path)) x$queue_path else x
  q <- .queue_read(queue_path)
  dir <- .resultsDir(queue_path)
  rows <- seq_len(NROW(q))
  simFiles <- file.path(dir, sprintf("row%05d_simList.rds", rows))
  rdsFiles <- file.path(dir, sprintf("row%05d.rds", rows))
  if ("simName" %in% names(q) && any(file.exists(simFiles))) {
    done <- which(file.exists(simFiles))
    .missingResultsMessage(q, done)
    out <- new("simLists")
    for (i in done)
      assign(q$simName[[i]], .readSimResult(simFiles[[i]], dir), envir = out@.xData)
    designFile <- file.path(dir, "experiment.rds")
    if (file.exists(designFile)) attr(out@.xData, "experiment") <- readRDS(designFile)
    return(out)
  }
  ## A design data.frame: a row's job may return a simList (row*_simList.rds) or any other value (row*.rds)
  isSimFile <- file.exists(simFiles)
  done <- which(isSimFile | file.exists(rdsFiles))
  .missingResultsMessage(q, done)
  dataCols <- setdiff(names(q), meta_cols)
  nams <- vapply(done, function(i)
    paste(vapply(dataCols[seq_len(min(2L, length(dataCols)))],
                 function(cn) paste(format(q[[cn]][[i]]), collapse = ","), ""), collapse = "_"), "")
  stats::setNames(lapply(done, function(i)
    if (isSimFile[[i]]) .readSimResult(simFiles[[i]], dir) else readRDS(rdsFiles[[i]])), nams)
}

## Says which rows have no result yet, and why: "120 of 195 rows have results; 72 RUNNING, 3 ERROR".
.missingResultsMessage <- function(q, done) {
  missing <- setdiff(seq_len(NROW(q)), done)
  if (!length(missing)) return(invisible())
  st <- table(factor(q$status[missing], levels = unique(q$status[missing])))
  message(length(done), " of ", NROW(q), " rows have results; ",
          paste(st, names(st), collapse = ", "), " (see ?experimentStatus)")
}

#' The backends of `experiment()`, as functions
#'
#' @description
#' Each backend of [experiment()] is also a function of its own, which takes the design `df`
#' and the code each row runs, `global_path`, directly:
#' `experimentSequential()`, [experimentParallel()], [experimentTmux()], [experimentSlurm()] and
#' `experimentFuture()`.
#'
#' `experimentSequential()` runs the jobs one after another in this R session and returns when
#' the queue is done. Messages and printed output appear as each job runs; no log files are
#' written. Each job still runs `global_path` in its own new environment, so jobs do not see
#' each other's objects. Afterwards the session's options, and any objects of the same names as
#' the `...` arguments, are as they were before.
#'
#' `experimentFuture()` runs `n_workers` workers (default: `future::nbrOfWorkers()`) on the plan
#' set with `future::plan()`, e.g. `future::multisession`, `future.callr::callr` or
#' `future.mirai::mirai_multisession`. It never sets a plan. Each worker runs its jobs in a fresh
#' R process with its own log file in `log_dir`, so jobs can use the machine's cores (in a
#' `multisession` worker itself, `parallelly::availableCores()` is 1).
#'
#' Both return a handle like [experimentParallel()]'s: see [awaitExperimentFuture()] and
#' [killExperimentFuture()].
#'
#' @inheritParams experimentParallel
#' @param ... Named objects every job can use, as for [experimentParallel()].
#' @export
#' @rdname experimentBackends
#' @name experimentBackends
#' @aliases experimentSequential
#' @return An `experimentFuture` handle (a list; see [experimentParallel()]), invisibly for
#'   `experimentSequential()`.
experimentSequential <- function(df, global_path = "global.R", queue_path = NULL,
                                 on_interrupt = c("requeue", "fail"), on_error = c("stop", "continue"),
                                 runNameLabel = quote(colnames(q)[1:2]), ...) {
  mc <- match.call()
  mc[[1L]] <- .experimentCallr
  mc$mode <- "sequential"
  invisible(eval(mc, parent.frame()))
}

#' @export
#' @rdname experimentBackends
#' @param n_workers Number of workers. `experimentFuture()`: default `future::nbrOfWorkers()`.
#' @param log_dir Folder for the workers' log files, default `"logs"`.
experimentFuture <- function(df, global_path = "global.R", n_workers = future::nbrOfWorkers(),
                             queue_path = NULL, log_dir = "logs",
                             on_interrupt = c("requeue", "fail"), on_error = c("stop", "continue"),
                             runNameLabel = quote(colnames(q)[1:2]), ...) {
  mc <- match.call()
  mc[[1L]] <- .experimentCallr
  mc$mode <- "future"
  mc$n_workers <- n_workers
  eval(mc, parent.frame())
}

#' @export
#' @rdname experimentSBATCH
#' @include sbatch.R
experimentSlurm <- experimentSBATCH
