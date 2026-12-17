# `job =` for the experiment launchers: the code each worker runs, written inline
# rather than in a separate global.R. It is written to a file, which becomes
# `global_path`, so tmux, Slurm, callr, remote and sequential workers all run it the
# same way, and the file records what ran.

# The file goes beside the queue (or in the working directory when there is no
# queue_path yet, where the queue then defaults): Slurm and remote workers need it on
# the storage they already read the queue from, and remote setup copies the `R/`
# folder beside `global_path`.
.jobToGlobal <- function(job, global_path, queue_path, globalMissing) {
  if (is.null(job)) return(global_path)
  if (!globalMissing)
    stop("Give `job` or `global_path`, not both", call. = FALSE)
  dir <- if (is.null(queue_path)) getwd() else dirname(normalizePath(queue_path, mustWork = FALSE))
  f <- file.path(dir, "job.R")
  writeLines(c("# Written from the `job =` argument of an experiment launcher; edit that, not this file.",
               .jobText(job)), f)
  f
}

# The block's own text, with its comments, when R kept the source; otherwise the
# code as parsed.
.jobText <- function(job) {
  braced <- is.call(job) && identical(job[[1L]], as.name("{"))
  if (!braced) return(deparse(job))
  sr <- attr(job, "srcref")
  if (is.list(sr) && length(sr) > 1L) {
    first <- sr[[2L]]
    last  <- sr[[length(sr)]]
    lines <- getSrcLines(attr(first, "srcfile"), first[1L], last[3L])
    n <- length(lines)
    lines[n] <- substr(lines[n], 1L, last[6L])      # end of the last statement
    lines[1L] <- substring(lines[1L], first[5L])    # start of the first
    return(lines)
  }
  unlist(lapply(as.list(job)[-1L], deparse))
}
