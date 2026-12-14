#' Categorized overview of the `SpaDES.project` package
#'
#' \if{html}{\figure{SpaDES.png}{options: width=100 alt="SpaDES logo" style="float: right;"}}
#' \if{latex}{\figure{SpaDES.png}{options: width=0.5in}}
#'
#' @description
#' `SpaDES.project` sets up and runs 'SpaDES' projects. One call to
#' [setupProject()] creates the project folders, downloads the modules,
#' installs the packages they need, and returns the arguments that
#' [SpaDES.core::simInit()] takes. Further functions run many simulations
#' (an "experiment") locally, in `tmux` panes, in background processes or on a
#' Slurm cluster, and save, upload and reload their outputs.
#'
#' Below is a categorized list of the functions you will use most often.
#' Each entry is a short, plain-language description; click through for full
#' details.
#'
#' Bug reports: <https://github.com/PredictiveEcology/SpaDES.project/issues>
#'
#' Website: <https://spades-project.predictiveecology.org/>
#'
#' @section 1 Set up a project:
#'
#' \tabular{ll}{
#'   [setupProject()] \tab Set up a new or existing project in one call; returns the arguments for `simInit()`.\cr
#'   [preRunSetupProject()] \tab Run part of `setupProject()`, for example only the paths and packages.\cr
#'   [checkProject()] \tab Check a project set up by `setupProject()` before running it.\cr
#'   [teardownProject()] \tab Remove a project created by `setupProject()`.\cr
#'   [findProjectPath()], [findProjectName()] \tab Find the project's root folder and its name.\cr
#' }
#'
#' @section 2 The steps of `setupProject()`:
#'
#' Each step can also be called on its own.
#'
#' \tabular{ll}{
#'   [setupPaths()] \tab Set the project, module, package and scratch folders.\cr
#'   [setupFunctions()] \tab Source user-supplied helper functions.\cr
#'   [setupSideEffects()] \tab Run side-effect scripts, such as authentication.\cr
#'   [setupOptions()] \tab Set R options for the project.\cr
#'   [setupModules()] \tab Download or clone modules into the module folder.\cr
#'   [setupPackages()] \tab Install the packages the modules need.\cr
#'   [setupParams()] \tab Prepare module parameters for `simInit()`.\cr
#'   [setupStudyArea()] \tab Build a study area from a short specification.\cr
#'   [setupGitIgnore()] \tab Add the package and module folders to `.gitignore`.\cr
#' }
#'
#' @section 3 Modules:
#'
#' \tabular{ll}{
#'   [getModule()] \tab Download a module from GitHub.\cr
#'   [listModules()] \tab List modules in known repositories.\cr
#'   [moduleDependencies()], [moduleDependenciesToGraph()], [PlotModuleGraph()] \tab Which modules depend on which, as a table or graph.\cr
#'   [metadataInModules()], [packagesInModules()] \tab Read an element of the modules' metadata, such as their packages.\cr
#'   [dataInventory()] \tab List the external data a set of modules reads.\cr
#'   [getGithubFile()] \tab Download one file from GitHub, with authentication.\cr
#' }
#'
#' @section 4 Package libraries:
#'
#' \tabular{ll}{
#'   [.libPathDefault()] \tab The default project library folder.\cr
#'   [snapshotLibrary()], [releaseLibrarySnapshot()], [sweepLibrarySnapshots()], [syncProjectLibrary()], [libraryInUse()] \tab Keep a shared project library safe while workers use it.\cr
#'   [newDevLibrary()], [currentDevLibrary()], [sweepDevLibraries()] \tab Per-job package libraries that installs never touch.\cr
#'   [makeDESCRIPTION()], [makeDESCRIPTIONproject()] \tab Write a DESCRIPTION file from module metadata.\cr
#' }
#'
#' @section 5 Experiments on a `simList`:
#'
#' Run many simulations in the current R session, from a `simList`.
#'
#' \tabular{ll}{
#'   [experiment()], [experiment2()] \tab Run replicates or combinations of parameters, modules and inputs.\cr
#'   [simInitAndExperiment()] \tab `simInit()` then `experiment()` in one call.\cr
#'   [factorialDesign()] \tab Build a factorial design of parameter values.\cr
#' }
#'
#' @section 6 Experiments from a project:
#'
#' Run many `setupProject()`-based jobs from a queue, in parallel.
#'
#' \tabular{ll}{
#'   [experimentTmux()] \tab Run jobs in `tmux` panes, on this machine or remote ones.\cr
#'   [experimentFuture()] \tab Run jobs in background R processes.\cr
#'   [experimentSBATCH()] \tab Run jobs on a Slurm cluster.\cr
#'   [experimentMonitor()] \tab Watch the workers of any of these.\cr
#'   [awaitExperimentFuture()], [awaitExperimentSBATCH()] \tab Wait for the workers to finish.\cr
#'   [killExperimentFuture()], [killExperimentSBATCH()], [experimentFutureList()] \tab Find and stop workers.\cr
#'   [lastTraceback()] \tab The call stack of the most recent worker error.\cr
#'   \link{experimentGroups} \tab Run a whole campaign of grouped jobs in one call.\cr
#'   [statusCalculate_LandR()], [statusCalculate_FireSenseFit()] \tab Ready-made progress expressions for the queue's status column.\cr
#' }
#'
#' @section 7 `tmux` workers and queues:
#'
#' \tabular{ll}{
#'   [tmuxPrepareQueueFromDF()], [tmuxReconcileQueueWithDF()], [tmuxRefreshQueueStatus()] \tab Create, update and refresh a file-backed job queue.\cr
#'   [tmuxRunWorkerLoop()], [tmuxRunNextWorker()] \tab Run queued jobs in the current R session.\cr
#'   [tmuxListPanes()], [tmuxKillPanes()], [tmuxFindDuplicates()] \tab List, stop and de-duplicate worker panes.\cr
#'   [tmuxSetMouse()], [tmuxSetPaneTitle()], [tmuxActiveRunningPath()] \tab Pane settings and the worker status log.\cr
#'   [queueRead()], [queueRows()], [queueStatus()], [queueWaitWhile()], [queueSkipForFits()] \tab Read a running queue without claiming jobs.\cr
#'   [queueUploadMissing()] \tab Queue rows whose archive is not uploaded yet.\cr
#' }
#'
#' @section 8 Scenarios:
#'
#' A scenario names one run, and its output folder and archive name.
#'
#' \tabular{ll}{
#'   [scenario()], [as_scenario()] \tab Make a scenario record.\cr
#'   [as_path()], [as_tarname()], [pathBuild()], [pathParse()] \tab Turn a scenario into an output path or archive name, and back.\cr
#'   [scenarioFields()], [scenarioFieldsSet()], [register_scenario_format()] \tab Set the fields and format a project uses.\cr
#' }
#'
#' @section 9 Saving and uploading outputs:
#'
#' \tabular{ll}{
#'   [outSave()], [outTar()], [outUpload()] \tab Save a `simList`, bundle it with its output files, and upload it.\cr
#'   [outSaveTarUpload()] \tab All three in one call.\cr
#'   [outList()], [outScenarios()], [outLedgerRow()], [archiveLocation()] \tab What has been uploaded, and where.\cr
#'   [stageFilesForHPC()] \tab Copy the files a run used to an HPC system.\cr
#' }
#'
#' @section 10 Reading outputs back:
#'
#' \tabular{ll}{
#'   [reGetUntarLoad()] \tab Download, extract and load archived simulations in one call.\cr
#'   [reGet()], [reUntar()], [reLoad()] \tab The three steps separately.\cr
#'   [reIndex()], [reGetMember()], [tarIndex()] \tab Read one file from an archive without downloading all of it.\cr
#' }
#'
#' @section 11 Plotting:
#'
#' \tabular{ll}{
#'   [plotSAs()], [plotSAsLeaflet()] \tab Plot study areas and the template raster.\cr
#'   [plotTimeSeriesLeaflet()], [plotChangeOverTime()] \tab Interactive maps of raster time series and their change.\cr
#' }
#'
#' @section 12 Other helpers:
#'
#' \tabular{ll}{
#'   [user()], [machine()], [node()] \tab Test which user or machine the code runs on.\cr
#'   [localHostLabel()] \tab A short name for this machine.\cr
#'   [get_sim_year_heartbeat()] \tab Progress of a running simulation, from its checkpoints.\cr
#'   [openFds()], [openFdsReport()], [fdSelectLimit()] \tab Inspect open file connections.\cr
#'   [pkgload2()] \tab `pkgload::load_all()`, with caching.\cr
#' }
#'
#' @section 13 Package options:
#'
#' \tabular{ll}{
#'   [spadesProjectOptions()] \tab The options that change how this package behaves.\cr
#'   [optionsFast()], [optionsCache()], [optionsBatch()] \tab Ready-made sets of options for `setupProject()`.\cr
#' }
#'
#' @seealso [spadesProjectOptions()]
#'
#' @import methods
#' @rdname SpaDES.project-package
"_PACKAGE"
