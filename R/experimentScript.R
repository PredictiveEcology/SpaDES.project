# `script =` for the experiment launchers: the code each job runs, as a file path or
# written inline as a braced block. A block is written to a file beside the queue, so
# tmux, Slurm, callr, remote and sequential workers all run it the same way (as
# `global_path`), and the file records what ran. Slurm and remote workers need it on the
# storage they already read the queue from, and remote setup copies the `R/` folder
# beside it.
#
# `expr` is substitute(script) and `value` forces `script`, both from the launcher. The
# old name `global_path` arrives in `dots`; it is taken out so it is not passed to jobs.
# `defaultQueue` is the launcher's queue file name when `queue_path` is NULL (then
# beside the script, i.e. in the working directory).
.scriptToPath <- function(expr, value, scriptMissing, dots, queue_path, defaultQueue) {
  if ("global_path" %in% names(dots)) {
    if (!scriptMissing)
      stop("Give `script` or `global_path`, not both", call. = FALSE)
    warning("`global_path` is now called `script`", call. = FALSE)
    path <- dots[["global_path"]]
    dots[["global_path"]] <- NULL
  } else if (is.call(expr) && identical(expr[[1L]], as.name("{"))) {
    q <- if (is.null(queue_path)) file.path(getwd(), defaultQueue) else queue_path
    path <- file.path(dirname(normalizePath(q, mustWork = FALSE)),
                      paste0(tools::file_path_sans_ext(basename(q)), "_script.R"))
    writeLines(c("# Written from the `script = { ... }` argument of an experiment launcher; edit that, not this file.",
                 .scriptText(expr)), path)
  } else {
    path <- value()
  }
  if (!is.character(path) || length(path) != 1L || is.na(path))
    stop("`script` must be a file path, or a `{ ... }` block written in the call itself",
         call. = FALSE)
  list(path = path, dots = dots)
}

# The block's own text, with its comments, when R kept the source; otherwise the
# code as parsed.
.scriptText <- function(expr) {
  sr <- attr(expr, "srcref")
  if (is.list(sr) && length(sr) > 1L) {
    first <- sr[[2L]]
    last  <- sr[[length(sr)]]
    return(as.character(srcref(attr(first, "srcfile"),
                               c(first[1L], first[2L], last[3L], last[4L]))))
  }
  unlist(lapply(as.list(expr)[-1L], deparse))
}
