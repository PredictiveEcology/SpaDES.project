## Shared help pages. Each block below gives the title and overview of a page
## that several functions document themselves onto with `@rdname`.

#' Wait for, watch and stop experiment workers
#'
#' Companions to [experimentFuture()], [experimentSBATCH()] and
#' [experimentTmux()]. Once workers are running, [experimentMonitor()] shows
#' what each is doing, the `await*` functions block until they finish, and the
#' `kill*` functions stop them. [experimentFutureList()] finds
#' `experimentFuture()` workers from any R session, including ones started by
#' an earlier session.
#'
#' @examples
#' \dontrun{
#' # These need running workers; see ?experimentFuture and ?experimentSBATCH
#' # for how to start them. `ef` and `es` are what those return.
#' experimentMonitor(ef)               # what each worker is running
#' experimentMonitor(ef, stats = TRUE) # with CPU and memory use
#' awaitExperimentFuture(ef)           # wait until all workers finish
#' killExperimentFuture(ef)            # stop after the current job
#' killExperimentFuture(ef, force = TRUE)  # stop now
#'
#' # From a new R session, when `ef` is gone: find the workers by their queue
#' experimentFutureList(queue_paths = "path/to/future_queue.rds")
#' experimentFutureList(queue_paths = "path/to/future_queue.rds", kill = TRUE)
#'
#' # Slurm
#' awaitExperimentSBATCH(es)
#' killExperimentSBATCH(es)
#' }
#' @name experimentHelpers
#' @seealso [experiment_family], [experimentGroups]
NULL

#' Save, bundle and upload the outputs of a run
#'
#' After a simulation ends, these functions save its `simList`, bundle it with
#' its output files into one `.tar.gz` archive, and upload that archive to Google
#' Drive or a public S3 folder. [outSaveTarUpload()] does all three in one call.
#' [outList()], [outScenarios()] and [outLedgerRow()] report what has been
#' uploaded. The functions documented in [readOutputs] read the archives back.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("SpaDES.core", quietly = TRUE)) {
#'   \dontshow{origOpts <- options()}
#'   outDir <- file.path(tempdir(), "outputsExample")
#'   sim <- SpaDES.core::simInit(times = list(start = 0, end = 1),
#'                               paths = list(outputPath = outDir))
#'
#'   # save the simList, then bundle it with its output files into one archive
#'   simFile <- outSave(sim, runName = "run1")
#'   tarball <- outTar(simFile, runName = "run1", verbose = FALSE)
#'   basename(tarball)
#'
#'   # outUpload() would send it to a Google Drive or S3 folder;
#'   # outSaveTarUpload() does all three steps, and outList() lists the uploads:
#'   # outSaveTarUpload("run1", sim, gFolder = "https://drive.google.com/drive/folders/<id>")
#'   # outList("https://drive.google.com/drive/folders/<id>")
#'
#'   # ?readOutputs reads the archive back
#'   unlink(outDir, recursive = TRUE)
#'   \dontshow{newOpts <- setdiff(names(options()), names(origOpts))
#'             options(origOpts)
#'             options(setNames(vector("list", length(newOpts)), newOpts))}
#' }
#' }
#' @name outputs
NULL

#' Read archived runs back
#'
#' The inverse of [outputs]: [reGetUntarLoad()] downloads archives made by
#' [outSaveTarUpload()], extracts them and loads their `simList`s.
#' [reUntar()] and [reLoad()] do the last two steps on archives already on
#' disk. [reIndex()] and [reGetMember()] read single files out of a remote
#' archive without downloading all of it.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("SpaDES.core", quietly = TRUE)) {
#'   \dontshow{origOpts <- options()}
#'   outDir <- file.path(tempdir(), "readOutputsExample")
#'   sim <- SpaDES.core::simInit(times = list(start = 0, end = 1),
#'                               paths = list(outputPath = outDir))
#'   simFile <- outSave(sim, runName = "run1")             # see ?outputs
#'   tarball <- outTar(simFile, runName = "run1", verbose = FALSE)
#'
#'   reUntar(tarball)                                # extract (skipped if already there)
#'   sims <- reLoad(simFile, projectPath = outDir)   # a list of simLists
#'   class(sims[[1]])
#'
#'   # from Google Drive, all in one call:
#'   # sims <- reGetUntarLoad(outList("https://drive.google.com/drive/folders/<id>"),
#'   #                        destDir = outDir)
#'   unlink(outDir, recursive = TRUE)
#'   \dontshow{newOpts <- setdiff(names(options()), names(origOpts))
#'             options(origOpts)
#'             options(setNames(vector("list", length(newOpts)), newOpts))}
#' }
#' }
#' @name readOutputs
NULL

#' Plot study areas and raster time series
#'
#' [plotSAs()] and [plotSAsLeaflet()] draw the study area polygons and the
#' template raster (`rasterToMatch`) that [setupProject()] returns, with
#' `ggplot2` or as an interactive `leaflet` map. [plotTimeSeriesLeaflet()]
#' shows the layers of a raster time series on one `leaflet` map, and
#' [plotChangeOverTime()] shows the change between two of its layers.
#'
#' @examples
#' \donttest{
#' # in \donttest because loading terra, leaflet and raster takes over 5 s
#' if (requireNamespace("terra", quietly = TRUE) &&
#'     requireNamespace("leaflet", quietly = TRUE)) {
#'   # a small raster time series: three years of a 10 x 10 landscape
#'   r <- terra::rast(nrows = 10, ncols = 10, xmin = -120, xmax = -119,
#'                    ymin = 55, ymax = 56, crs = "EPSG:4326")
#'   ts <- c(terra::init(r, 1), terra::init(r, 2), terra::init(r, 3))
#'   ts[] <- ts[] * runif(terra::ncell(ts))
#'   names(ts) <- paste0("biomass_year", 2021:2023)
#'
#'   m2 <- plotChangeOverTime(ts)     # last year minus first year
#'   m1 <- plotTimeSeriesLeaflet(ts)  # one map, a slider over the years
#'   # print m1 or m2 to see the map
#'
#'   # a study area and template raster, as setupProject() returns them
#'   sa <- terra::as.polygons(terra::ext(r), crs = "EPSG:4326")
#'   m3 <- plotSAsLeaflet(list(studyArea = sa, rasterToMatch = ts[[1]]))
#' }
#' # plotSAs() draws them with ggplot2, over a country's boundaries, which it
#' # downloads from GADM (here the small Liechtenstein)
#' if (requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("geodata", quietly = TRUE)) {
#'   sa <- setupStudyArea(list(country = "LIE", level = 1),
#'                        paths = list(inputPath = tempdir()))
#'   r <- terra::rast(sa, nrows = 20, ncols = 20)
#'   r[] <- runif(terra::ncell(r))
#'   # plotSAs() downloads the country's boundaries into spades.inputPath
#'   old <- options(spades.inputPath = tempdir())
#'   g <- plotSAs(list(studyArea = sa, rasterToMatch = r), country = "LIE")
#'   options(old)
#' }
#' }
#' @name plotting
NULL

#' Run experiment workers in tmux
#'
#' The building blocks of [experimentTmux()]. A job queue is a file with one
#' row per job; [tmuxPrepareQueueFromDF()] creates it from a `data.frame`,
#' [tmuxReconcileQueueWithDF()] updates it when the jobs change, and
#' [tmuxRefreshQueueStatus()] gives the rows of dead workers back.
#' [tmuxRunWorkerLoop()] and [tmuxRunNextWorker()] take jobs from the queue and
#' run them; `experimentTmux()` starts one such loop in each `tmux` pane. The
#' other functions list, label and stop panes.
#'
#' @examples
#' # The queue functions work on a plain file; no tmux is needed
#' qf <- file.path(tempdir(), "tmux_queue.rds")
#' jobs <- data.frame(.scenario = c("A", "B", "C"), .rep = 1L)
#' tmuxPrepareQueueFromDF(jobs, qf)
#' queueRead(qf)[, c(".scenario", "status")]
#'
#' # add a job to a queue that workers may already be using
#' jobs2 <- rbind(jobs, data.frame(.scenario = "D", .rep = 1L))
#' tmuxReconcileQueueWithDF(jobs2, qf, onExistingQueue = "append")
#' tmuxRefreshQueueStatus(qf)        # give the rows of dead workers back
#' tmuxActiveRunningPath(queue_path = qf)
#' unlink(qf)
#'
#' \dontrun{
#' # These need tmux, and workers started by experimentTmux()
#' tmuxListPanes()
#' tmuxFindDuplicates()
#' tmuxKillPanes(c("\%2", "\%3"))
#' tmuxSetMouse(TRUE)
#' tmuxSetPaneTitle("old title", "new title")
#' # what experimentTmux() runs in each pane:
#' tmuxRunWorkerLoop(queue_path = qf, global_path = "global.R")
#' }
#' @name tmux
#' @seealso [experimentTmux()], [experimentHelpers], [queueRead()]
#' @inheritParams experimentTmux
NULL
