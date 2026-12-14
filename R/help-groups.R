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
#' @name tmux
#' @seealso [experimentTmux()], [experimentHelpers], [queueRead()]
#' @inheritParams experimentTmux
NULL
