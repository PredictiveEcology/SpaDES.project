# SpaDES.project (development version)

- **Changed:** workers of the `experiment*()` functions start with one OpenBLAS and one OpenMP (`data.table`) thread, so parallel jobs no longer compete for the same cores. Set `options(SpaDES.project.workerThreads = )` before launching for more, or `NA` for no limit. Workers of a cluster that a job makes with `clusters` have the same limit (clusters >= 0.0.104). `test-workerEnv.R`.
- `setupProject()` returns `projectPath` and `packagePath` (and any other path given in `paths`) in `paths`, so they reach `simInit()` and `paths(sim)`, with SpaDES.core >= 3.3.0.9009. With older SpaDES.core, which stops on a path name it doesn't know, they are only in `attr(paths, "extraPaths")`, as before.
- `experiment()` is the one entry point for running many simulations (#272). Its first argument says what to run: a `simList` with alternatives (as before), a list of `simList`s (as `experiment2()`), or a design `data.frame` with `run =`, a file path or a `{ ... }` block, for the code each row runs. `backend =` says where: `"sequential"` (default: this session), `"parallel"`, `"tmux"`, `"slurm"` or `"future"`. Every run goes through the job queue, so an experiment resumes after a crash or a stop. Each run's result is saved beside the queue and `experimentResults()` collects them: a `simLists` for `simList`s (with `clearSimEnv`), a named list otherwise.
- **Changed:** `experimentFuture()` now runs the workers on the user's `future::plan()` (one future per worker; it never sets a plan). The launcher that used `callr` and SSH is now `experimentParallel()`, with the same arguments. New `experimentSequential()` runs the jobs in this session, and `experimentSlurm()` is another name for `experimentSBATCH()`.
- **Changed:** `experiment(sim, ...)` runs in this session by default; it used to follow `future::plan()`. For that, use `backend = "future"`.
- `setupProject()` copies a needed package into a new project library even when it is loaded from a library deleted since (e.g. a removed temporary project library); it skipped it without a message, so the copied `Require` lacked `pak`. `test-setupSpaDES.ProjectDeps.R`.
- `experimentTmux()` with remote hosts in `cores`: setting up a remote machine now uses this session's library and its answer to `SpaDES.project.remoteHomeWrites`; it ran in a separate R that found whatever `SpaDES.project` was in the default library (possibly one without the consent check) and never saw the option. The project library is created on the remote before anything is installed into it (installs went to the remote's home-folder library). Installed packages, `Require` included, are copied from here when both machines have the same platform, R and OS, instead of installed there (`Require` came from CRAN); the copy of `Require`'s whole download cache is gone (7.5 GB in one case, copied after the installs). A host's other panes wait up to 60 minutes for its setup (was 10), stop at once if it failed, and remote panes stop once the R session that started them has ended: while waiting, or after their current job. The ready flag is in the queue's log folder, not that session's `tempdir()`. `test-remoteSetupWait.R`.
- `setupProject(useGit = )` stops when `gert` can't read the project's `.git` folder, e.g. because `gert` doesn't load. It took the error to mean "not a git repository yet", then committed the folder's changes, renamed the current branch to `main` and pushed it. `test-setupGitHub.R`.
- `experimentFuture()` and `experimentSBATCH()` pass their `...` to the jobs again, as documented. The worker loop's `reuse` mode, which both use, never loaded them, so a `global.R` that used one stopped with "object not found". `experimentTmux()` was not affected.
- `experimentFuture()`, `experimentSBATCH()` and tmux workers no longer error with terra older than 1.8-91 ("'projNetwork' is not an exported object"); the PROJ network setting is skipped there and the message says so. `test-workerResources.R`.
- `?SpaDES.project` is now a categorized overview of the exported functions, like `?SpaDES.core`.
- `setupStudyArea()` without `paths` (so `plotSAs()`) downloads into `getOption("spades.inputPath")` or `tools::R_user_dir("SpaDES.project", "cache")`, not a `gadm` folder in the working directory (its default had a typo, `inputPaths`).
- `setupPaths()`, `setupOptions()` and the other setup steps no longer error when called at top level; their `callingEnv` defaults to `parent.frame()` (was `sys.frame(-2)`).
- The setup steps follow `verbose`: `-1` prints nothing, `0` only each step's "setting up ..." line, `1` also the "done" lines and the options changed.
- `experimentTmux()` outside tmux runs all the queue's jobs one after another in the calling R session and returns; it used to quit that session after the first job (`pane_mode = "killAndNewPane"`), and changed its working directory and `.libPaths()`.
- `setupProject()` and `setupPaths()` with a `projectPath` inside `tempdir()` and no `packagePath` put the package library under `projectPath`, not in `tools::R_user_dir(<name>, "data")`, so a throwaway project leaves no library behind.
- `moduleDependencies()` defaults `modulePath` to `getOption("spades.modulePath")`, like the other module tools (was `reproducible.modulePath`).
- `pkgload2()`, `setProjPkgDir()` and 10 other internal helpers are no longer exported. `queueUploadMissing()` stays exported and now has a help page.
- Setting up a remote worker machine (`experimentTmux(cores = )`, `experimentFuture()`) writes to `~/.Rprofile`, `~/.Renviron` and git's credential store there only with consent: `options(SpaDES.project.remoteHomeWrites = TRUE)`, or "y" when an interactive session asks.
- `getGithubFile(destDir = )`, `makeDESCRIPTION(projectPath = )` and `makeDESCRIPTIONproject(projectPath = )` default to `getOption("spades.projectPath")`, or `tempdir()` if that is not set, instead of the working directory.
- `findProjectPath()` (and `findProjectName()`) finds the project root again: it searched with `rprojroot::from_wd` as one criterion, which matches the starting folder, so it always returned the working directory. It also takes a `path` argument, like `SpaDES.core::findProjectPath()`, which it masks when both are attached (e.g. by `library(SpaDES)`). `test-findProjectPath.R`.
- `setupPaths()` (so `setupProject()`) no longer errors with "invalid regular expression ... Invalid back reference" on Windows when a folder in the project path starts with a digit (`D:\temp\2026_...`). `outTar()` uses R's own tar on every platform, as it already did on Linux; on Windows, Rtools' tar could not open Windows paths, so the archive was empty.
- At a job end, an `experimentTmux()` worker's pane title gets the run's new status (`A159568-510699-ecoregions_250: DONE`, or `ERROR`), so a finished or failed run shows in tmux without reading the queue. Remote workers too (the title escape passes through ssh). `test-tmux-pane-title-status.R`.
- A `status` column in the `df` given to `experimentTmux()` (and `tmuxPrepareQueueFromDF()`) sets rows' status, so a row can stay in `df` but not run: give it a status the package leaves alone, e.g. `SKIP`. A new queue takes the column (empty: `PENDING`); it used to get a second `status` column and every row `PENDING`. On an existing queue, `tmuxReconcileQueueWithDF()` applies it to the matching rows, except `RUNNING` and `DONE` ones; an empty value sets a status of yours back to `PENDING` and leaves the package's own alone. `test-queue-reconcile.R`.
- `setupPackages()` no longer skips `Require()` when an installed package fails a version spec in the request. The "package requirements are identical to a previous successful call" record was written whenever `Require()` returned without an error, even if it had not installed a required version (e.g., the package was loaded in the session, so it could not be replaced). Every later identical call then skipped `Require()` and kept the old version. `.requireKey()` now gives no key when a spec is unmet, so such a state is neither recorded nor matched. `test-requireKey.R`.
- `setupProject(alreadyRun = list(..., studyArea = ))` joins the runs of several ledger polygons (e.g. ELFs) that a study area spans: each pixel of an overlap takes a whole stand from one run, along a seam drawn each saved year where the runs' stands are alike (`alreadyRun$seam`). `test-setupAlreadyRunStitch.R`.
- SpaDES.project now needs Require >= 2.2.0, and SpaDES.core >= 3.3.0 and reproducible >= 3.3.0 (Suggests), all on CRAN.
- `setupProject(updateRprofile = )` now defaults to `interactive()`: under `Rscript` or a batch job no `.Rprofile` is written unless asked for (`options(SpaDES.project.updateRprofile = TRUE)`).
- `setupProject()` and `setupPackages()` restore `options("repos")` after installing from the Linux binary repository (`setLinuxBinaryRepo`).
- `spadesProjectOptions()` no longer sets `options(spades.projectPath = ".")` when that option is unset.
- `?setupProject` lists the function's side effects (working directory, `.libPaths()`, options, files written) and how to undo them.
- Remote host setup (`experimentTmux()`, `experimentFuture()` with remote `cores`) no longer runs `sudo apt-get`; it prints the command for any missing system libraries.
- `setProjPkgDir()` is deprecated; use `setupProject()`. `pkgload2()` has no default `depsPaths`.
- `installed.packages()` is no longer used to report missing packages or list a library.
- Tests run R child processes with one BLAS/OpenMP thread.
- `setupProject()` no longer reads the whole reproducible cache at the start of every job. `setupPackages()` looked up its "package requirements unchanged" record with `showCache(userTags = )`, which reads every cache entry's metadata: on a 520,000-entry cache (fireSense, 17 TB) that took 55 minutes from a cold disk before a job began. The record is still a cache entry, but its cacheId is now the key's hash, so it is found with `showCache(cacheId = )`, which reads only that entry, instead of `showCache(userTags = )`, and `clearCache()` still removes it. qs2 is no longer needed for the shortcut. Records written by earlier versions have a different cacheId and are not found, so the first call after this change runs `Require` once. `setupPaths()` no longer starts reproducible's background `showCache` pre-warm (a forked scan of the whole cache that only sped up a later interactive `showCache()`, and was started even when `options(reproducible.showCachePreWarm = FALSE)`); call `reproducible::prepopulateCacheAsync(cachePath)` for it.
- `setupProject(alreadyRun = )` loads the run with the folder its files are put in as its `outputPath`, so a file-backed object the run kept in its `outputPath` is restored there. It became `<destDir>/<the run's relative outputPath>`, where nothing is. `reGetUntarLoad()` gains `paths`, given to `SpaDES.core::loadSimList()`.
- SpaDES.project needs R >= 4.3, the oldest R version its checks run on (CI tests R 4.3 on Ubuntu and Windows).
- `setupProject(alreadyRun = )`, `reGetUntarLoad()` and `reUntar()` find the simList in a run archive by its `_lazy/_manifest.rds`, not by taking the first member. The NRV archives of November 2026 have the simList after the files in its `_lazy` subfolders ("First archive member is not the simList"), because `outTar()` passed those subfolders to `utils::tar()`, which writes a folder's contents before the plain files. `outTar()` now passes the files in them, so new archives have the simList first again. `test-download.R`, `test-remoteMember.R`.
- Run archives can live in a public S3 folder (Arbutus object storage), not only in Google Drive. `outUpload()` (so `outSaveTarUpload()`) treats a `gFolder` that is an https URL that is not a Google URL, `https://<host>/<project>:<bucket>/<prefix>`, as such a folder: it copies the tarball and its index with the `rclone` command line tool (`rclone copyto <file> <remote>:<bucket>/<prefix>/<name> --s3-acl public-read`; the remote is `getOption("SpaDES.project.rcloneRemote")`, no default), stops with an error if `rclone` fails, and checks the public copy's `content-length` against the local file. `reIndex()`, `reGetMember()` and `reGetUntarLoad(remote = TRUE)` take such a URL for `gFile` and read it with plain `Range` requests, no Google sign-in. `outLedgerRow()` has a new `url` column (right after `driveId`; `NA` for a Drive archive, `driveId` is `NA` for an S3 one), and the new `archiveLocation(run)` returns a ledger row's `url`, else its `driveId`; `setupProject(alreadyRun = )` uses it. A ledger with no `url` column works as before. `test-s3-archive.R` (uses `webfakes`, now in Suggests).
- `setupProject()` now copies, not hard-links, the packages it puts in a new project library to start (SpaDES.project, data.table, Require, rprojroot, rstudioapi, fs and their dependencies). A hard link shared one file with the library it came from (often the user's own), so a file damaged in place in one library was damaged in the other (2026-11-25, ~60 project libraries). `copyPackages()` now uses Require's `copyPackageFilesInner()` (copy into a temporary folder, then rename, so a failed copy leaves no partial package). The cost is a few MB, once per new project library. Module-file links are unchanged. `test-setupSpaDES.ProjectDeps.R`.
- `newDevLibrary()` and the per-job library snapshot (`snapshotLibrary()`, taken by `experimentTmux()`, `experimentSBATCH()` and `experimentFuture()` workers) now copy package files instead of hard-linking them. A hard link shares one file between libraries, so a file damaged in place in one library (2026-11-25: 26,525 files emptied) was damaged in every library and running job that shared it. `newDevLibrary()` copies with Require's `copyPackageFilesInner()` (copy into a temporary folder, then rename). The snapshot, made by base R code that runs before any package loads, uses `file.copy()`. A dev library is a few to some tens of MB, so the copy costs little. The unused `linkOrCopyFiles()` is removed. `sweepLibrarySnapshots()` also removes a `lib_*` folder with no `.snapshot_of` marker (an interrupted copy) once it is over an hour old; a fresher one is kept. `setupProject()`'s own package and module-file links are unchanged. `test-devLibrary.R`, `test-librarySnapshot.R`.
- `setupPaths()` no longer detects an R version change and calls `Require::setupOff()`: `Require::setLibPaths(updateRprofile = TRUE)` now rewrites the project's `.Rprofile` block whenever the library (including its R-version folder) differs, so the workaround is redundant. Needs the Require version that has this change.
- A queue row claimed by a Slurm worker whose job died (node failure, out of memory, `scancel`) no longer stays `RUNNING` forever. A Slurm worker's `claimed_by` now ends in `/slurm:<cluster>:<job id>.<restart count>`, and such a row is judged by its job (`squeue`), not by its PID, which means nothing outside the job's own PID namespace. A requeued job puts back the row its earlier attempt claimed, and runs it. Before, its requeued attempt found the row `RUNNING` and ended at once. `squeue` is asked with a time limit and never while the queue's lock is held; a reply that might be incomplete is not taken as proof that a job ended (`sacct` is asked instead). `awaitExperimentSBATCH()` and `print()` of an `experimentSBATCH` handle use the same `squeue` call (`squeue -j <ids>` instead of listing every job on the cluster). `test-queue-status.R`.
- `metadataInModules()` and `packagesInModules()` skip a module whose `.R` file does not parse, with a message naming it, instead of stopping; one broken module no longer breaks a call over many modules (it broke the `v-finding-other-modules` vignette).
- `setupProject(useGit = ...)` recovers from an interrupted or failed module clone in one run, with no prompt; a failed clone now stops naming the module instead of checking out the branch in the project's own repository, and the cleanup no longer commits.
- `plotSAs()` crops each raster to the map's window, as it does the basemap: a raster larger than the study areas (e.g. a map of all ecozones) set the map's extent, and the study areas were specks.
- `getModule()` reports a module in a repository subfolder that does not exist (`"bcgov/castor@main/R/SpaDES-modules/dataCastor"`) as "not in repository", with a warning, instead of "downloaded"; `setupProject()` puts the modules it found in place, then stops naming the missing ones (#182).
- A parent module asked for at `(HEAD)` (e.g. `"PredictiveEcology/fireSense@development (HEAD)"`) now passes `(HEAD)` to its children and theirs, unless a child has its own version spec. Before, only the parent was pulled, and every child's existing clone was left as it was ("Existing module clone(s) not pulled"). `test-setupModules-useGit-children.R`.
- `setupProject(alreadyRun = )`: later arguments can use the run as `alreadyRun`, e.g. `studyArea = alreadyRun$sim$studyArea, rasterToMatch = alreadyRun$sim$rasterToMatch`.
- A module spec's `(HEAD)` and `(>= x.y.z)` now work in both ways of fetching modules, as they do for packages in Require (`Acct/repo@main (HEAD)`, `Acct/repo@main (>= 1.9.0)`, `Acct/repo (HEAD)`). Without git (`getModule()`): `@main (HEAD)` no longer stops with "missing value where TRUE/FALSE needed", and `(HEAD)` with no branch now downloads. **Change:** a module already in the module folder is replaced only with `overwrite = TRUE`, when its `(HEAD)` asks for the latest or its version is below `(>= x)`; before, a copy below `(>= x)` was downloaded again without `overwrite`, losing any local edits. Without `overwrite` it is kept, with a message (a failing `(>= x)` is returned in `failed`). With `useGit`, an existing clone is no longer pulled on every run, with failures hidden: a module with no version spec on the requested branch is left alone; `(HEAD)` pulls and stops with git's message if it cannot (local edits it would overwrite); `(>= x)` pulls only if the local version is too low, and stops if the version is still too low; a request for another branch checks it out and pulls, and a failed pull is a message. Commit pins are unchanged. A clone left without a pull is named in a message that says to add `(HEAD)` to the module to get the previous behaviour (a pull on every run). `test-getModule-headVersion.R`.
- `plotSAs()` skips objects whose name contains "studyArea" but that are not spatial (e.g. a `bbox` named `studyAreaCrop` passed through `setupProject()`); before, it stopped with "'list' object cannot be coerced to type 'double'".
- Module and file specs with a "/" after "@" find their branch without going online when they can: from the text when the subfolder comes before "@" (`Acct/repo/sub@fix/x`), from an existing `useGit` clone, or from a branch list kept on disk from an earlier session. The remote is listed only when none of these has the branch.
- `options`, `sideEffects` and `packages` file specs (and `getGithubFile()`) on a branch with a "/" (`Acct/repo@feature/x/inst/options.R`) are saved at the file's path in the repository, not under an extra folder named after the end of the branch. A remote's branches are listed once per R session.
- `setupProject()` module specs can name a branch with a "/" (`Acct/repo@feature/x`), with or without a subfolder after it, and a commit (`Acct/repo@<sha>`) with `useGit`; the branch is found among the repository's branches.
- Test fix: `test-setupProject-book-shapes.R` ("`packages = c(...)` and `require = c(...)` as vectors") no longer installs terra's and SpaDES.core's 43-package tree into the test library: it gives `setupProject()` the session's libraries after the test library (`standAlone = FALSE`). Under `R CMD check` that install could not run (pak's pkgcache refuses its user cache during a check: "R_USER_CACHE_DIR env var not set"), so the test failed there while passing under `devtools::test()`.
- `setupProject(alreadyRun = )` takes several runs, for modules that summarise replicates (NRV_summary, burnSummaries with `mode = "multi"`): a list (or a character vector) whose elements are each a ledger run `list(ledger, remote, scenario)`, the path of a saved `simList`, or `list(file, pathRemap)` for a run moved since it ran. Each run's `simList` is read (objects stay on disk until used); no module is skipped; `out$alreadyRun` is the list of runs, which `SpaDES.core::simInit(alreadyRun = )` turns into `outputsDF` plus the objects equal in all runs. It needs a SpaDES.core whose `simInit()` takes several runs (checked when used). One run works as before. `test-setupProject-alreadyRun.R`.
- `setupProject(alreadyRun = list(..., rerun = ))` names modules the run already ran that this project runs again, e.g. `canClimateData` with other climate variables: they are fetched and run, and what they create replaces the replayed object. A parent module some of whose children ran (or are rerun) is now replaced by the children still needed; before, it was kept whole and its children that had run ran again. Inputs of a rerun module still come from the run unless the user supplies them (see `?setupProject`).
- `setupProject(useGit = ...)` now finds an existing GitHub repository when the project folder has an `.Rproj` but no `.git`, and connects the folder to it in place instead of deleting the folder and cloning. A local file that the repository also has stops setup, naming the file.
- `setupProject(useGit = ...)` now fetches a parent module's children (`childModules`), and theirs, as git submodules, as `getModule()` does without git. Before, only the parent arrived and `simInit()` stopped on the missing children.
- `setupProject(useGit = ...)` with a new `packagePath` no longer stops with "Please install pak": usethis's dependencies are looked up, and later copied, from the user's library before `.libPaths()` changes.

- A queue worker's identity is now machine + PID namespace + PID, not machine + PID. On the GPSC every Slurm job has its own PID namespace, so several jobs of one queue on one node recorded the same `machine_name` and small PIDs that mean nothing in another job; a worker holding the queue lock looked them up in its own `/proc`, found them absent and reclaimed live rows as `INTERRUPTED`, so two jobs wrote the same output files. A claim now also writes `pid_ns` (`/proc/self/ns/pid`; `NA` on macOS and Windows), and a `RUNNING` row is judged dead only by a check in that namespace, locally or over `ssh` (which prints its own namespace and judges nothing recorded in another). A row from another namespace, or from a queue written before `pid_ns` existed (on Linux), is unknown and is not reclaimed. The same rule applies to the Google Sheet backend, to `.gs_demote_after_kill()` (it matched rows by PID alone, across machines; it now takes the killed workers' `machine`, `pid` and `pid_ns`), and to `experimentFutureList()` / `experimentMonitor()` (they checked `/proc/<pid>` directly, so a zombie or a pid of another namespace counted as a live worker; `experimentFutureList()` now has a `pid_ns` column, and never lists or kills a pid it cannot see).

- One state model for the experiment queue, in `?experimentStatus`, used by both the local `.rds` and the Google Sheet backend (new `R/queue-status.R`: the statuses, what a claim, a job end and a reclaim write, which `RUNNING` rows are dead). What changes: a launch (`experimentTmux()`, `experimentSBATCH()`, `experimentFuture()`) on an existing queue sets its `HOLD` and `ERROR` rows back to `PENDING` and puts `RUNNING` rows whose process is dead back in the queue as `INTERRUPTED`, so a relaunch under the same queue name runs what is left (it used to find nothing and idle; a new queue name was the workaround). A `RUNNING` row with a live process is never touched by a launch (a resumed launch used to rewrite them to `PENDING` from marker files and run them twice). Every path that finds a dead worker now writes the same `INTERRUPTED` row with the reason in `last_error` (the sheet reclaim, `tmuxRefreshQueueStatus()`, `experimentFutureList(kill = TRUE)` and `.gs_demote_after_kill()` wrote three different things); a file-queue worker reclaims dead rows of its own machine before each claim, under the queue lock, as the sheet worker already did for all machines. `tmuxRefreshQueueStatus()` no longer infers `RUNNING`, `PENDING` or `DONE` from marker files and heartbeat iterations (a heartbeat at a multiple of 25 meant `DONE`): it reclaims dead rows and fills the display columns (`heartbeat_*`, `DEoptimElapsedTime`, `iterationsTotal`). With `ss_id`, the sheet is the record and the local file its mirror: the sync pane copies the sheet's status and claim columns down and writes only display columns up, per changed row, instead of pushing the whole local file over the sheet from A1 every cycle (which overwrote claims written in between). A status set in the local file of a sheet queue was never a `HOLD`; set it on the sheet. Any status the package does not know (`QUARANTINED`, say) is left alone everywhere.
- `experimentSBATCH()` now defaults to `on_error = "continue"`: a batch job has no prompt to continue from, so with `"stop"` one error left the job's other rows `PENDING` with no worker; the job still exits 1 when a row errored. Its workers start with the new `tmuxRunWorkerLoop(afterGroupsEnded = TRUE)` (also on `tmuxRunNextWorker()`): their `.after` groups' jobs have ended (`--dependency`), so a row of those groups still `PENDING` or `INTERRUPTED` has no worker and does not count as active. A score job set to run `afterany` its hindcasts no longer polls for its whole walltime when a hindcast job was killed with rows left; an `afterok` row of such a group never runs and its worker ends.

- A queue row with `.afterType = "afterany"` no longer waits forever on a group whose rows can never run (their own `.after` group failed under `afterok`): those rows are not counted as active, so the `afterany` row is claimed. `newDevLibrary()` and `sweepDevLibraries()` now remove dated folders of the dev library root that have no marker: a build that installed nothing could leave empty directories (on NFS a file still open is renamed instead of deleted, so its parent directories stay). A failed removal is a warning.

- `experimentSBATCH()`, `experimentTmux()` and `experimentFuture()` run a whole campaign in one call: optional queue columns `.group`, `.after` and `.afterType` (see `?experimentGroups`) split the rows into groups that run one after another. Each group can have its own workers (`n_workers = c(fit = 1, 4)`) and, on Slurm, its own `#SBATCH` options (`sbatch_opts = list(list(<every group>), fit = list(mem = "300G"))`); its Slurm jobs get `--dependency=afterok:` (or `afterany:`) the job ids of its `.after` groups, and no worker claims a row before those groups have finished. The dev library (`devPackages`) is built once per call, not once per queue: a campaign of 40 fit, hindcast and score chains took 120 calls, each building one. There is still one queue file. Without `.group` nothing changes. New `tmuxRunWorkerLoop(group = )` and `tmuxRunNextWorker(group = )`, which returns `"wait"` while the rows left wait for their `.after` groups.
- `setupProject()` keeps every library of `paths$packagePath`, in order, and returns them all in `paths$packagePath`. It kept only the first, so its later `setupPaths()` calls (from `setupSideEffects()` and `setupOptions()`) dropped the rest of `.libPaths()`: a worker started on a dev library and the stable one (`experiment*(devPackages = )`) lost every package of the stable one.
- New `newDevLibrary()`, `currentDevLibrary()` and `sweepDevLibraries()`: an install builds a new dev library in `<stable>_dev/<id>` (the current one hardlinked, then the packages installed there), so no install writes to a library a running job uses. `experimentTmux()`, `experimentSBATCH()` and `experimentFuture()` take `devPackages` (and `devInstallFun`): the launcher builds the dev library before any worker starts and starts every worker with `options(spades.packagePath = c(<dev>, <stable>), SpaDES.project.updateRprofile = FALSE)` and `.libPaths(c(<dev>, <stable>))`, so the job script knows nothing of it and no library snapshot is taken.
- `setupProject()` with `SPADES_USE_REQUIRE=false` (a worker) no longer copies SpaDES.project and Require into `paths$packagePath`, and uses the libraries as given, without appending the R version. A `packagePath` of two paths again means what it did before 1.2.0.9030: it goes whole to `Require::setLibPaths()`, is written to the `.Rprofile`, and `paths$packagePath` is the first path. A dev library's id no longer repeats within a second (its random part was the process id).
- New `setupProject(alreadyRun = list(ledger, remote, scenario))`: the same `modules` as a run already done (archived with `outSaveTarUpload()`) can be given, and the modules that run already ran (matched by name, or a parent whose descendants all ran) are neither fetched nor have their packages installed; only the others are. The run is the one ledger row `scenario` matches, and its modules come from its saved `simList` shell (about 0.5 MB; no objects or outputs are fetched). The result gains an `alreadyRun` element (the run, its modules, the matched modules, the `simList` shell and a function that fetches the run's output files), which `SpaDES.core::simInit(alreadyRun = )` uses to replay the run, so `simInitAndSpades2(out)` gives the new modules the archived outputs they expect. A `simList` from `reGetUntarLoad(remote = TRUE)` has that function as its `"fetchOutputs"` attribute; it range-fetches only the files asked for. The default `alreadyRun = NULL` changes nothing. A parent module that is not held locally is judged from the run's own record of its children (`sim$._modulesGiven$parents`, kept by SpaDES.core's `simInit()` since the version that stores module source in saved simLists) and is then not fetched at all; for a run saved without that record its .R file is fetched, as before.

Known issues: <https://github.com/PredictiveEcology/SpaDES.project/issues>

- New `tarIndex()` writes `<runName>_index.rds` (member `name`, `offset`, `size`) beside an uncompressed tar by seeking from header to header, and `outTar()` calls it. Nothing wrote this file before, although `reIndex()` and `reGetUntarLoad(remote = TRUE)` need it. `outUpload()` now uploads it beside the tarball.
- `reGetUntarLoad(remote = TRUE, outputsPattern = )` fetches only the output files whose name matches the regex, instead of all of them (about 2.4 GB of a 4.5 GB archive). The default `NULL` is unchanged.
- `outSaveTarUpload(ledger = , area = , scenario = )` writes one row per uploaded archive to a `reproducible::CacheGeoLedger()` (key `runName`) after the upload succeeds, so archives can be found by study area. `outLedgerRow()` builds the same row for a backfill. The default `ledger = NULL` changes nothing.
- New `queueRows()`, `queueStatus()`, `queueWaitWhile()` and `queueSkipForFits()` read a queue without claiming from it: the queue's Google Sheet first, the local `.rds` only when the sheet cannot be read, for any key column (default `.ELFind`). `queueWaitWhile()` waits while a row has a given status; `queueSkipForFits()` is the rule for skipping a row that a companion fit queue has claimed or whose idle workers will claim next. They replace the copies in a project's `global.R`.
- New `optionsBatch()` (unattended-run options; `list()` for a person debugging, decided by `interactive()` and `TMUX`) and `optionsCache()` (the cache settings PredictiveEcology batch projects share), for `setupProject(options = c(optionsCache(), optionsBatch(), list(...)))`. `fastOptions()` is now the exported `optionsFast()`, documented with them; `fastOptions()` still works.
- `setupProject(options = )` given the same option twice (e.g. `c(optionsBatch(), list(spades.recoveryMode = 1))`) now sets the later value; it set the first.
- A list column of a queue (e.g. `.params = list(list(fireSense_spreadFit = list(spreadLink = "ceiling")))`) reaches `global.R` as the list, as it already did from the Google Sheet; a tmux worker reading the local `.rds` queue gave it as a list of that list.
- Library snapshots are now made beside the library, in `<library>_snapshots/` (e.g. `.../4.6_snapshots/`), not in the experiment's `activeRunningPath`, so they sit on the library's filesystem and the hardlinks work. On the GPSC the library is on NFS and the run directory on GPFS, so every link failed and each job copied about 2 GB. `snapshotLibrary(where = )` still overrides; if the directory beside the library is not writable, the old location is used with a message; `sweepLibrarySnapshots()` looks in both, so snapshots left in the old place are still cleaned up.

- The tests that start `experimentTmux()` for real (`test-queue-mode.R`, `test-single-shot.R`, `test-tmux-kill-helper.R`) now run on a private tmux server (`local_private_tmux()`) instead of the caller's, which they split panes into when run from inside tmux. The helper fails the test if the default server gains a pane started in the test's temp dir.

- Two Slurm jobs on one node no longer share a library snapshot where each job has its own PID namespace (the GPSC): every job saw the same `<nodename>_<pid>`, so the second `snapshotLibrary()` deleted the first job's library (the first then failed with "DESCRIPTION file of package ... is missing or broken", "cannot open file .../sysdata.rdb" or "there is no package called ..."), and `sweepLibrarySnapshots()` and `releaseLibrarySnapshot()` could remove a live twin's copy. The snapshot id is now `<nodename>_<pid>-j<SLURM_JOB_ID>[s<SLURM_PROCID>]` (or `-r<random>` outside Slurm), a snapshot directory that already exists is never removed (a random suffix is added), and the `.snapshot_of` marker gains a `pidns=` line so `sweepLibrarySnapshots()` only judges a snapshot by its pid when it was made in the sweeper's own PID namespace. Old names and markers are swept as before.

- `experimentSBATCH()` job scripts now raise the open-file limit to the hard limit (`ulimit -n "$(ulimit -Hn)"`). Slurm gives a job the submitting shell's soft limit (1024 on the GPSC), and long `terra` runs stopped with "cannot open 6 files. The number of files already open is 1019 and the OS limit is 1024".
- A Slurm worker started by `experimentSBATCH()` now exits with status 1 when a row it ran ended in `ERROR` (new `tmuxRunWorkerLoop(exitOnError = )`, off by default, so tmux workers are unchanged). The loop returned normally after marking the row `ERROR`, so Slurm recorded the job COMPLETED (0:0) and a job submitted with `--dependency=afterok` started anyway.
- On multi-cluster Slurm sites `awaitExperimentSBATCH()`, `print()` of an `experimentSBATCH` handle and `killExperimentSBATCH(force = TRUE)` now pass `-M <cluster>` (from `sbatch_opts$clusters`, kept in the handle as `$clusters`) to `squeue` and `scancel`; jobs on another cluster were invisible to a plain `squeue -j`, so `awaitExperimentSBATCH()` returned at once.

- `experimentSBATCH()` read the wrong job ID on multi-cluster Slurm sites, where sbatch prints "Submitted batch job 1953798 on cluster gpsc8" (it took `8`). `.sbatch_parse_jobid()` now takes the number after "Submitted batch job", and the printed `squeue` hint adds `-M <cluster>` when `sbatch_opts` has `clusters`.

- `setupProject()` now copies the whole hard-dependency tree (Depends, Imports, LinkingTo, recursively) of SpaDES.project and Require into a new project library, from the packages already installed, so it works offline. Only their direct dependencies were copied, so on a fresh library the next step failed with ".onLoad failed in loadNamespace() for 'processx' ... there is no package called 'ps'".
- Queue files are now written atomically (`.queue_write()`: temp file, then rename) and read under the queue's `.lock` with retries (`.queue_read()`). With many workers, a worker could read the queue while another was rewriting it, lose the column types, and run a job with `.hindcastYear = "2016"` (text). `.gs_restore_types()` now errors on a `NULL` template instead of returning text.
- New `stageFilesForHPC(files, dest, dryRun = TRUE)` copies just the files a run used (a data.frame with `path` and `folder`, e.g. from `reproducible::filesUsedTrace()`) to an HPC system with one `rsync -aH --files-from` command per folder, adding each file's sidecars (`CHECKSUMS.txt`, `<file>.aux.xml`, `.<basename>_*.hash`), so a Slurm job can run with no internet.
- A claim or job end that cannot take the local queue's lock within 10 s is retried (3 tries) and, if it still fails, reported with a message; it used to be dropped silently by `.mirror_local_queue()`.
- `experimentTmux()` no longer types long commands into its panes (under load the keystrokes were garbled or lost, leaving idle or broken workers). Each worker pane is typed one short command, `bash <logs>/worker_launch_NN.sh`, which starts the same worker (same environment, same interactive R, same worker-loop call in its R profile) and can be re-run with up-arrow, Enter. The cluster-monitor and Google-sheet-sync panes likewise run an `Rscript <file>` instead of `Rscript -e '<code>'`.
- A queue job that dies with a C stack overflow ("C stack usage ... is too close to the limit"), "evaluation nested too deeply", or an error message with invalid UTF-8 now leaves its message in `last_error`; the row was `ERROR` with an empty `last_error` because the error handler ran at the failing depth and failed itself. `.errText()` also copes with invalid UTF-8. In `killAndNewPane` mode the pane's last screen (the `Error ...` and `Job finished ...` lines) is now scrolled into the pane history before `respawn-pane -k`, which otherwise discards it.
- `params` (and `options`) now merge unnamed list elements in order, later wins, recursively, as `Require::modifyList2()` does; a `NULL` element (e.g. `if (hindcast) list(...)`) is skipped. Before, with no named element the lists were returned unmerged: `params = list(list(<base>), if (hindcast) list(<overrides>))` now works.
- A `.rep` defined in the caller's environment now sets `params$.globals$.rep`, as an explicit `.rep` or one from `defaultDots` already did; a `.globals$.rep` set by the user still wins.
- Workers started by `experimentTmux()`, `experimentFuture()` and `experimentSBATCH()` now cap GDAL's block cache at 5% of the host's RAM divided by the workers on that host (never above GDAL's current value), write terra results to disk, and keep PROJ offline, each unless the user set it (`GDAL_CACHEMAX`, `getOption("terra_default")$todisk`, `PROJ_NETWORK`). One line per worker says what was set. `tmuxRunWorkerLoop()` and `runWorkerLoopFuture()` gain `n_workers_on_host`. `experiment2()` and `experiment()` run on `future::plan()` workers rather than queue workers and are unchanged.
- New `dataInventory()` lists every external dataset (URL) a set of modules reads, one row per URL and module, from three layers: `expectsInput(sourceURL = )` in the module metadata (with `role = "fallback"` where another module creates the object), a parser-based scan of the module code for `prepInputs()`, `preProcess()`, `download.file()` and similar calls (with `file:line`; package helpers are listed with `url = NA`), and, given a `simList`, `reproducible::urlLog()` of the run (`observed`, `cacheId`, and rows for downloads the static layers missed).
- New `checkProject()` is a preflight check of what `setupProject()` returns: times that are not calendar years for modules reading year-indexed data, a module's `.inputObjects` using an object another module only creates in `init` (`spades.allowInitDuringSimInit`), Google Drive datasets without credentials, low free disk space, parameters that modules read from each other with `paramCheckOtherMods()` whose effective values differ (own defaults are never compared), and default `studyArea`/`rasterToMatch` inputs that will be used. It returns a `data.table` (`check`, `severity`, `module`, `message`, `fix`) and `setupProject()` calls it at its end, with messages only, when `options(SpaDES.project.checkProject = TRUE)` (default `FALSE`). Each finding is shown once per session unless `forceShow = TRUE`; `SpaDES.project.checkProject.minFreeGB` (default 50) sets the disk threshold. Both functions read module metadata statically from the parsed `defineModule()` call (no `simInit()` per module) and keep it per module-file digest for the session.
- New argument `on_error = c("stop", "continue")` for `experimentTmux()`, `experimentFuture()`, `experimentSBATCH()` and `tmuxRunWorkerLoop()`, passed to local, remote (ssh) and callr/SBATCH workers like `on_interrupt`. `"stop"` (default, as before) leaves a worker stopped at the error, with the call stack available; `"continue"` prints the error and goes on to the next claimable job (the row is `ERROR` with `last_error`), and the worker ends when no `PENDING` or `INTERRUPTED` row is left.
- `moduleDependencies()` works for a parent module (e.g. `fireSense`) with current SpaDES.core, which returns one table per child module; they are stacked. It failed with "object 'objectName' not found", which also broke the `v-finding-other-modules` vignette and so `R CMD check`.
- A queue worker no longer overwrites a status the user set while its job ran: a row set to `HOLD` stays `HOLD` when the job errors or finishes (only `last_error` and timestamps are recorded). A job that errors is now marked `ERROR`, which no worker claims, instead of `INTERRUPTED`/`PENDING`; a job that always fails used to be re-claimed by each worker in turn until all of them were idle. Set the row back to `PENDING` to rerun it. Ctrl-C keeps `on_interrupt` semantics. The shared logic is `.jobEndUpdates()`, used by the file and Google Sheets backends and the `quit()` guard.
- Regression tests for `...` arguments that reference other `...` arguments (`.studyAreaName = .ELFind`, `if (exists(".studyAreaName")) .studyAreaName else .ELFind`, `.x = .x`), run through `setupProject()` the way a queue worker sources `global.R`.
- A parent module can keep its children in its own repository, in a `modules/` folder, with the parent at the repository root (as `PredictiveEcology/scfm` does from 2.1.0). `getModule("PredictiveEcology/scfm@v2.1.0")` downloads the repository once, and each plain-named child found in its `modules/` folder is placed beside the parent, at the same ref, instead of being looked for in a repository of its own name. One tag then pins the whole family. A module listed in `modules` still wins over the parent's copy, and `overwrite = TRUE` refreshes the children from the parent's download.
- A module nested in a repository and fetched at a tag with dots (`"PredictiveEcology/scfm@v2.1.0/modules/scfmRegime"`) is now found and moved up into `modulePath`. Its folder was read as `scfm@v2.1.0/modules`, because only a ref without "." was stripped. Moving nested modules up also no longer deletes the downloaded repository folder when that folder is itself a module listed in `modules` (a parent at the repository root, e.g. both `scfm` and `scfm@v2.1.0/modules/scfmRegime`). When only nested children are listed, the folder is still removed.
- A parent module fetched at a version tag (`"PredictiveEcology/fireSense@v1.1.0"`) now fetches each plain-named child at `v<version>`, the version the parent's own `version` list gives it at that tag (`version = list(fireSense = "1.1.0", fireSense_burn = "2.2.0", ...)` gives `fireSense_burn@v2.2.0`). Before, every child was asked for the parent's tag, `fireSense_burn@v1.1.0`, which a child either lacks or uses for an unrelated release of its own. A parent with no ref (`"PredictiveEcology/fireSense"`) comes from its default branch, normally its latest release, and its children likewise at the releases its list names. A parent at a branch still passes the branch, a child written with its own ref keeps it, and a child missing from the list, or listed at a development version (`2.2.0.9000`, which has no tag), falls back to the parent's ref.
- `experimentTmux()` now opens the `Cluster_Monitor` pane (`clusters::monitorCluster()`) whenever it runs a queue. It was only opened when `ss_id` (a Google Sheet) was given, so local runs without a sheet had no monitor.
- Workers started by `experimentTmux()`, `experimentFuture()` and `experimentSBATCH()` now skip the package step of `setupProject()` without any setting in the user's script. `setupPackages()` read `getOption("spades.useRequire", TRUE)`, but a worker reaches it before SpaDES.core is loaded, so the option derived from `SPADES_USE_REQUIRE=false` was still unset and every worker ran Require (or at best the identical-requirements cache lookup, minutes on a large cache). An internal `.useRequire()` now falls back to that variable; `experimentFuture()` and `experimentSBATCH()` set it for their workers, as `experimentTmux()` already did.
- `setupProject()` sets `params$.globals$.rep` from a `.rep` dot (supplied, or resolved from `defaultDots`), as integer, so modules with the SpaDES-aware `.rep` parameter (e.g. `fireSense_spreadFit`, `fireSense_spreadPredict`) get the replicate without `params = list(<module> = list(.rep = .rep))`. A `.rep` set in `.globals` is kept, a module's own `.rep` still wins over `.globals`, and no other dot is passed on.
- `setupPackages()` skips `Require::Require` again when the package requirements are identical to an earlier successful call (restores a block commented out in 33a12c1). The key is the requested specs plus name, version and GitHub `RemoteSha` of those packages and their recursive Depends/Imports/LinkingTo dependencies in `libPaths`, with `libPaths`, `standAlone` and the R version; other packages in the library, including ones installed since, no longer matter. A missing package always runs `Require`, and `(HEAD)` packages are always passed to it. Disable with `options(SpaDES.project.skipIdenticalRequire = FALSE)`.
- DESCRIPTION has `Remotes` for Require, reproducible, SpaDES.core and SpaDES.tools at `@development`, so installs and CI take a new version floor from GitHub instead of waiting for r-universe to rebuild.
- `setupProject()` / `getModule()` fetch a parent module's children. After a module is fetched (or found locally), each entry in its `childModules` is fetched too, recursively: `"owner/repo@branch"` as written, a plain name from the parent's account and branch. A module also listed in `modules` is fetched only as written there. The parent's `reqdPkgs` entry includes its children's packages, `params` for its children are kept, and the modules passed on to `simInit()` hold the parent but not a child listed beside it (SpaDES.core expands the parent; `SpaDES.core (>= 3.2.1.9026)` reads child specs). Not yet for `useGit = TRUE`.
- `setupProject()` now stops, naming the file, when an unnamed element of `options`, `params`, `sideEffects` or `functions` is a file that is not R code (.R, .r or .txt). Such a file, local or downloaded, used to be dropped silently. A `.r` file is now read as R code, like `.R`.
- Queue workers no longer segfault when R exits. pak's private processx installs a SIGCHLD handler, and `parallel` (the worker heartbeat's `mcparallel()`) saves it at its first fork. At exit pak unloads processx, then `parallel` reinstalls the saved handler, and R crashes when it deletes its temporary directory. The worker profile's `.Last` now restores `parallel`'s handler before either runs. The test suite does the same at teardown.
- Queue workers now run with the default packages (`datasets`, `utils`, `grDevices`, `graphics`, `stats`, `methods`) attached. The worker's `R_PROFILE_USER` profile runs the whole worker loop, and R reads the user profile before it attaches the default packages, so jobs ran with only `methods` and `base` and failed at their first base-graphics plot with "object 'png' not found". The profile now attaches them itself.

version 1.2.0.9000
==================

## Bug fixes
* `pathBuild()` positional calls take their field names from the bare symbols passed (e.g. `pathBuild(.ELFind, .samplingRange, .GCM, .SSP, .rep)`) when those name the same fields as the cached `scenarioFields()` in another order. A matching field *count* used to be enough for the cache to win, so a session that had read a queue whose columns were ordered differently built paths with the values named wrongly: with `withFieldLabel = c(.SSP = "ssp", .rep = "rep")` registered, `.rep`'s label landed on the sampling range and runs wrote to `outputs/<ELF>/rep1990-2020/<GCM>/ssp370/1`. Symbols that do *not* name cached fields are still treated as local variables, so the cache continues to name the fields.

* Worker pane titles read `<machine>-<pid>-<run name>` again. A job claimed from a Google Sheet queue had an empty run name when `runNameLabel` referred to the queue, as the usual `quote(colnames(q)[1])` does. It was evaluated where `q` is `base::q`, so the "Claimed job:" message and the pane title lost the job's name. Local workers also showed their machine twice, because the short hostname used as a host label was put in front of the node name.
* A headless `experimentTmux()` session no longer locks its window size. Growing the window so the worker panes fit left it at `window-size manual`, so a user who attached later could not resize it and the panes stayed small. The room is now kept as the session's `default-size` and the `manual` setting is removed, so the window stays large while detached and follows the terminal of a client that attaches.
* `setupProject()` / `getModule()` accept several `paths$modulePath` entries, finding each local module where it is; nested GitHub modules are flattened into the `modulePath` they are downloaded to (was "the condition has length > 1").
* `setupProject(useGit = )` works with several `paths$modulePath` entries (clones into the one holding the repo, else the first); a clone into a project repo with no commits no longer lands in `modulePath/<modulePath>/`.
* `getModule()` checks version specs on modules already on disk (e.g. `"Acct/modA@main (>= 0.5)"`); they were always reported "failed".
* `tmuxActiveRunningPath()` anchors the run directory to the queue file's own directory instead of building a path relative to the caller's working directory, so `Running_*.rds` sentinels and worker library snapshots no longer land wherever R was started.

version 1.2.0
=============

This release rolls up the 1.1.0.9001-1.1.0.9015 development series, listed below.

## Bug fixes

* `makeDESCRIPTION()` resolves `SpaDES.core::DESCRIPTIONfromModule()` at call time, so the package no longer declares a dependency on an object no released SpaDES.core exports.
* `tmuxRefreshQueueStatus()` declares `last_error` as a global variable, silencing an R CMD check note.

version 1.1.0.9015
==================

## Bug fixes

* `tmuxRunWorkerLoop()` turns off reproducible's showCache pre-warm
  (`options(reproducible.showCachePreWarm = FALSE)`). `setupProject()` starts it so a
  later interactive `showCache()` is fast; a queue worker never makes that call, so each
  job carried an idle forked process (~400 MB on the fireSense fits) for its whole run.

version 1.1.0.9014
==================

## Bug fixes

* Queue values read back from the Google Sheet keep the types they have in the queue.
  A worker used to evaluate each cell as R code, so an experiment value such as
  `.ELFind = "14.3"` reached `global.R` as the number `14.3`, and `"4.10"` would have
  become `4.1` -- a different study area -- while `"5.3.1"`, which does not parse,
  stayed a string. Character columns now stay text, numeric and logical columns are
  coerced to their class, and list columns are rebuilt from their `c(...)`/`list(...)`
  text. `experimentTmux()` resuming from an existing sheet also saved the sheet's
  all-text copy as the local queue, which is how a numeric `.rep` became `"1"`; it now
  restores the types from `df`.

version 1.1.0.9013
==================

## Bug fixes

* Two workers could run the same job. The Google Sheets queue marks a `RUNNING` row
  `INTERRUPTED` when its process is dead, but decided that from a read taken before its
  liveness checks. When a whole fleet starts at once, one worker reclaims a dead row,
  another claims it and starts the job, and a third -- still acting on its earlier read --
  marks it `INTERRUPTED` again, so the next worker claims it too. The queue is now read
  again immediately before each reclaim, and the row is left alone unless it is still
  `RUNNING` under the same machine and process that were found dead. (#169)

version 1.1.0.9012
==================

## New features

* Shared project library safety for experiment workers (#163). `syncProjectLibrary()`
  installs or updates packages once per launch, in a fresh process, and refuses while any
  worker is alive; `snapshotLibrary()` gives each worker session a hardlinked copy of the
  library (falling back to a copy across filesystems), so an install into the shared
  library can no longer corrupt a running job's lazy-load databases. `experimentTmux()`,
  `experimentFuture()` and `experimentSBATCH()` gain `sync_library` (package specs to sync
  at launch; default `NULL`) and `snapshot_library` (default `TRUE`); the worker startup
  scripts take the snapshot before any package is loaded, `tmuxRunWorkerLoop()` sweeps
  snapshots left by dead workers and releases its own at exit. `libraryInUse()`,
  `releaseLibrarySnapshot()` and `sweepLibrarySnapshots()` are exported too.

version 1.1.0.9011
==================

## Bug fixes

* `experimentTmux()`: a detached tmux session (never attached) keeps the default 80x24
  window, and creating worker panes failed with "no space for new pane" after three or
  four. Before splitting, when no client is attached, the window is now set to
  `window-size manual` and resized to hold every pane (tmux >= 2.9). (#161)

version 1.1.0.9010
==================

## Bug fixes

* `experimentTmux()` / `tmuxRunWorkerLoop()`: the respawn script used by
  `pane_mode = "killAndNewPane"` is sourced through `R_PROFILE_USER` but, unlike
  the first-generation startup script, did not unset it. Every child R process of
  a respawned worker -- each `makeClusterPSOCK()` worker started by a job -- inherited
  the variable, sourced the profile at startup, and became a queue worker: it
  claimed a row and ran a whole simulation, whose own PSOCK workers did the same,
  while the parent's cluster setup hung waiting for workers that never connected.
  The respawn script now unsets `R_PROFILE_USER` first, and `tmuxRunWorkerLoop()`
  refuses to start in a process whose command line marks it as a parallel worker.

version 1.1.0.9009
==================

## Rewrite of `...` / `defaultDots` resolution in `setupProject()`

The machinery that resolved `...` ("dot") arguments -- a proxy environment of
active bindings, `evalDots()`, `evalDotsOuter()` and a four-stage retry ladder
that walked every frame on the call stack -- is replaced by one small resolver
(`R/resolveDots.R`) built on a single scope environment whose parent is the
calling environment. The rules it implements are the documented ones, now
literally:

* every argument is evaluated once, in the order it is written, and sees the
  resolved value of every argument written above it -- dots and formals alike --
  as in a script;
* every `defaultDots` entry the caller did not supply is bound as a value before
  anything is evaluated, so it is available to any argument that names it (a
  dot, a dot under another name such as `cores = .cores`, or a formal such as
  `times = as.list(unlist(.times))`); a caller-supplied value always wins, and a
  name that only resolves to a package function does not count as supplied;
* only values are ever bound in that scope, never unevaluated expressions, so a
  dot's own name is not visible to its own expression and
  `.x = if (exists(".x")) .x else <fallback>` behaves as written.

Fixed as a consequence (all reproduced in `tests/testthat/test-dots-resolution.R`):

* with no `defaultDots` at all, a self-defaulting dot came back as its own
  unevaluated `if` call, because the scoped evaluation was skipped entirely and
  the expression was published under the dot's name;
* `defaultDots` given as a variable rather than a literal `list()` silently
  supplied no defaults to dots written before the first formal;
* a `defaultDots` entry could not reference one written above it;
* a dot that evaluated to `NULL` was treated as a failure, retried across the
  call stack, and could vanish from the result. `NULL` is now a value, kept
  under its name;
* the `envir` argument was documented but ignored; it is now the parent of the
  resolution scope.

* formals are resolved from the call site outward (#158): a formal given as a
  bare symbol resolves to the caller's variable before any package object of
  the same name (`params = pf` no longer becomes `stats::pf`), and the
  `setup*` helpers evaluate against the same scope the `...` arguments use, so
  an `options` list can combine a caller-local variable with `paths$...`.
  `evalSUB()` also stops when an iteration makes no progress instead of looping.

Behaviour change to be aware of: a `...` expression sees exactly what a script
at the call site would see -- the calling environment and the attached packages
-- and no longer the packages `SpaDES.project` itself imports. Code such as
`scenario = { data.table(...) }` with nothing attaching data.table used to work
only because the expression was evaluated inside `setupProject()`'s own frame;
it now comes back as a tolerated error naming the function. Attach the package
(`require = "data.table"`) or qualify the call (`data.table::data.table()`).
A dot that references a formal written *below* it (e.g. `outputs` using
`times$end` with `times` declared afterwards) likewise used to work by forcing
the formal's promise early, and is now a tolerated error: write it above.

Behaviour that is deliberately unchanged: a dot that cannot be evaluated even
with the defaults is returned as its unevaluated expression, recorded as a
tolerated error in the end-of-call diagnostics, and escalated only under
`options(SpaDES.project.strict = TRUE)`; dots written before the first formal
run before it, the rest run in written order after the packages are set up.

version 1.1.0.9008
==================

## Bug fixes

* `setupProject()`: a `...` argument declared after `defaultDots` is now resolved
  before `paths` (and the other formals) are evaluated, so it can be used inside
  them. Dots are evaluated in two batches -- those before the first formal
  argument run before the formals, the rest after -- and `defaultDots` counted as
  a formal for that split. A dot written after it, which is the natural place
  since that is where its fallback lives, was therefore not resolved until after
  `paths` had already been built. `pathBuild()` received the dot's unevaluated
  expression and deparsed it into a directory name:

      outputs/.ELFind/370                                     (for `.foo = .ELFind`)
      outputs/if_exists(".studyAreaName")_.studyAreaName_.ELFind/...

  while `out$.foo` was, by the end of the call, correctly `"4.3"`. This broke the
  documented headline contract -- "any argument written above another is
  available to it" -- for exactly the layout `global.R` files use, and the only
  signal was `is.na() applied to non-(list or vector) of type 'symbol'`, a
  warning.

  `defaultDots` is a fallback table, not a configuration block, and now joins
  `params`, `studyArea` and `times` in not splitting the dot sequence. The
  evaluation-order documentation is corrected to say so. Dots declared after a
  real formal such as `paths` keep their documented late evaluation.

version 1.1.0.9007
==================

## Bug fixes

* `experimentTmux()` no longer discards `df` silently when `queue_path` already
  exists. An existing queue stays authoritative -- that is what lets a resumed run
  keep its `DONE`/`RUNNING` rows rather than repeating finished work -- but the
  rule was applied without a word, so a caller who had rebuilt `df` (new scenarios
  added, completed ones dropped) would watch the previous queue run instead, with
  nothing to distinguish that from success. The only remedy was to notice, and
  delete or rename the file.

## Enhancements

* `experimentTmux()` gains `onExistingQueue`, and the reconciliation is exposed as
  `tmuxReconcileQueueWithDF()`:
  `"resume"` (default, the previous behaviour) keeps the existing queue and now
  *warns* when `df` holds rows it does not, naming them and the two ways to act on
  them; `"append"` adds just those rows as `PENDING`, leaving existing rows and
  their status untouched; `"rebuild"` starts again from `df`.
  Rows are compared on the scenario columns -- non-meta, non-list -- so list
  payload such as `.modules`/`.times` does not make an existing scenario look new.

version 1.1.0.9006
==================

## Bug fixes

* `test-makeDESCRIPTION.R` skips when `SpaDES.core` is unavailable. Those tests
  predate the delegation and had no guard, so the no-suggests leg of
  `R CMD check` -- where Suggests are deliberately absent -- failed with 11
  errors instead of skipping. This is what turned `development` red after the
  delegation landed.
* `VersionOnRepos` is declared in `R/imports.R`'s `globalVariables()`. It had been
  declared in `R/makeDESCRIPTION.R`, which no longer needs it; removing that block
  left `getVersionOnRepos` with a "no visible binding" NOTE.
* `makeDESCRIPTION()` checked only that `SpaDES.core` was installed before
  delegating to `SpaDES.core::DESCRIPTIONfromModule()`. `SpaDES.core` is in
  Suggests, so its version floor cannot be enforced at install time and an older
  copy is both installed and importable -- which surfaced as
  `'DESCRIPTIONfromModule' is not an exported object from 'namespace:SpaDES.core'`
  rather than something the reader can act on. It now checks for the function.

version 1.1.0.9004
==================

## Internal

* `makeDESCRIPTION()` delegates to `SpaDES.core::DESCRIPTIONfromModule()` instead
  of carrying its own copy of the metadata -> `DESCRIPTION` translation.
  `SpaDES.core` had an independent implementation inside `convertToPackage()`, and
  the two had drifted -- each had fixes and features the other lacked, and this
  package even inlined its own `.moduleNameNoUnderscore()` to avoid reaching into
  `SpaDES.core`. `SpaDES.core` owns module metadata (`defineModule()`,
  `packages()`, `moduleMetadata()`), so the translation lives there; the
  project-level entry points `makeDESCRIPTION()`/`makeDESCRIPTIONproject()` stay
  here. `SpaDES.core` is in Suggests, so the delegation is guarded by
  `requireNamespace()` and errors clearly if it is absent.
  Requires `SpaDES.core (>= 3.2.1.9002)`.

  Two bugs fixed on the `SpaDES.core` side come along with this: a module
  `description` written as a `paste()` call was deparsed into the field
  (`Description: paste ...`), and the version was read positionally rather than
  by module name.

version 1.1.0.9002
==================

## Bug fixes

* `setupProject()`: a `...` argument whose value comes from `defaultDots` reached
  later arguments as its *unevaluated expression* rather than its value, so any
  consumer that pastes it into a string -- most visibly `pathBuild()` in a `paths`
  argument -- deparsed it into the value's place, producing directories such as
  `outputs/.ELFind/.GCM` or
  `outputs/if_exists(".studyAreaName")_.studyAreaName_.ELFind/unlist_.samplingRange`.
  `build_proxy()` installs one active binding per dot that closed over the
  capture-time value/expression and never consulted `cur` again; `capture_dots()`
  leaves that value `NULL` for every dot that `defaultDots` supplies, so the
  binding returned the expression. Meanwhile `evalDots()` *did* resolve the dot,
  writing it into `cur`, but `expose_new_bindings()` only forwards names that are
  not already bound, so the stale binding was never upgraded to the live
  `bind_forward()` behaviour every other name gets. Dot bindings now forward to
  `cur` whenever it holds the name, matching `bind_forward()`.
  This only bit callers that let `defaultDots` supply a dot -- i.e. batch/spawn
  workflows that deliberately do not define it in the calling environment.

version 1.1.0.9001
==================

## Enhancements

* `plotSAsLeaflet()` gains `labelCols` (default `c("ID", "Name", "Names")`): each
  `studyArea**` polygon is now labelled on hover with its own value from the first
  of those columns the layer carries, rather than every polygon sharing the layer
  name. A layer with none of those columns, or with no attribute table at all,
  falls back to the layer name as before.

* `reGetUntarLoad()` gains `pattern`: supply it and `gFiles` is taken as the Drive
  *folder*, listed with `outList()`. `reIndex()`'s `_index.rds` sidecars are
  always excluded.

## Enhancements

* `reUntar()` gains `skipExisting` (default `TRUE`): skips archives whose members
  are already on disk at the size the archive records.
* `reGetUntarLoad()` gains `skipExisting`, and `useCache` to `Cache()` the
  `reGet()` metadata step.

## New features

* `reIndex()` and `reGetMember()` read a single object out of a tarball on Google
  Drive using an HTTP range request, without downloading the archive: on a 4.63 GB
  archive one 6.2 MB object takes ~1 s versus ~5 min for the whole file.
* `reGetUntarLoad()` gains `remote`. With `remote = TRUE` the archive is never
  downloaded: the `simList` shell, its manifest and the output files are fetched
  from inside it by HTTP range request, and each object arrives only when
  something touches it. `$`, `[[` and `get()` are unchanged. Default `FALSE`.
  Each fetch announces itself before transferring, naming the object and its size,
  so a pause is visibly a download; silence with
  `options(SpaDES.project.remoteVerbose = FALSE)`.

## New features

* `reLoad()` and `reGetUntarLoad()` gain `parse`; `parse = FALSE` skips re-parsing
  module source code, which dominates the load time of a lazily saved `simList`.
  The result is inspect-only and cannot be passed to `spades()`.

## Bug fixes

* `getModule()` no longer assumes `Require::splitGitRepo()` returns exactly four
  elements. It now selects `acct`/`repo`/`br` by name, fixing "Supplied 3 columns
  to be assigned 4 items" after Require gained a `subFolder` element.
* `reUntar()` no longer emits GNU tar's `Removing leading '/' from member names`
  for every archive.
* `outTar()` now bundles the `<simFilename sans ext>_lazy/` directory written by
  `SpaDES.core::saveSimList(lazy = TRUE)`. It previously looked for the older
  `<simFilename>_xData.rdx`/`.rdb` pair, which SpaDES.core no longer writes;
  finding neither, it produced a tarball holding only the shell `.rds`. Because a
  lazily saved shell is a few hundred KB of metadata, that silently shipped an
  archive with nothing behind its promises.

version 1.1.0
=============

## New features

* `outSave()` gains `verbose`, defaulting to `getOption("reproducible.verbose", 1)`; it previously failed when that option was unset.
* `makeDESCRIPTION()` and `makeDESCRIPTIONproject()` are now exported, and work: build a DESCRIPTION from module metadata, or one project-level DESCRIPTION merging every module's `reqdPkgs`.

* `plotChangeOverTime()` now iterates **all** time-series objects discovered under `simList`/directory inputs (no more `name` argument) and presents them as radio-selectable base layers — same UX as `SpaDES.shiny::shine()`'s "Change from start to end" tab. A per-object legend renders in `legendPosition` (max value at top, blue = positive; uses shine's `rev(pal) + labFormat transform` idiom), and a small `htmlwidgets::onRender()` shim listens for leaflet's `baselayerchange` event to show only the active layer's legend.
* `plotChangeOverTime()` defaults to `terra::map.pal("differences")` (blue→white→red, purpose-built for difference maps) instead of `hcl.colors("RdBu", rev = TRUE)`. Falls back to `hcl.colors()` for any palette name `terra::map.pal()` doesn't recognise. Default `rev = TRUE` puts red = negative, blue = positive (override with `rev = FALSE`).
* `.scanOutputDirForTimeSeries()` now inspects the first raster in each time-series group and, for multi-band SpatRasters (e.g. `speciesLayers_xxx`), expands into one object per band — the shine pattern (`.shineScan` L148-162). Each band becomes its own slider/legend in `plotTimeSeriesLeaflet()`. Internally, each scanned object now carries `band` + `times` (previously just a flat times data.frame), and the loaders pass `lyrs = band` to `terra::rast()` so the right band is read.
* `plotTimeSeriesLeaflet()` rewritten as a multi-object viewer to mirror `SpaDES.shiny::shine()`'s "Maps" tab. The `name` and `years` arguments are dropped; the function discovers all time-series objects in the input (`simList` or directory path), adds every `(object, year)` raster as a leaflet base layer, and injects an object radio + year slider into a custom leaflet control (default `bottomleft`). Switching objects re-ranges the slider and shows the matching layer; per-object continuous legends (shine's `rev(pal) + reversed labFormat` idiom, max-at-top) toggle with the active object via `htmlwidgets::onRender()` className-index lookup. `fitBounds()` with padding scaled for both the slider and legend keeps the raster from being obscured on initial render.
* `plotTimeSeriesLeaflet()` and `plotChangeOverTime()` now also accept a `simList` or a directory path. When given one of those, they scan `outputPath()` for `<name>*.tif` files (with the new `name` argument naming the time-series, e.g. `"simPred"`), parse the embedded year/timestamp from each filename, and load the GeoTIFFs from disk. The discovery + parsing logic is ported from `SpaDES.shiny:::.shineScan()` so both packages group time-series the same way (last regex match in the stem = time, remainder = key, trailing "year" stripped).
* New `plotTimeSeriesLeaflet(x, years, ...)`: takes a multi-layer `SpatRaster` (or list of single-layer `SpatRaster`s) and produces a single self-contained leaflet htmlwidget with a draggable time-step slider. The slider drives the leaflet layer-control radios, so dragging it steps through years. Pure-JS injection via `htmlwidgets::onRender()` — no Shiny server, no new R deps; ships as static HTML on GitHub Pages. Designed to replicate the "step through time" part of `SpaDES.shiny::shine()` without server-side state.
* New `plotChangeOverTime(x, from, to, ...)`: the "change from start to finish" companion. Subtracts the `from` layer from the `to` layer and plots the difference on a leaflet map with a diverging palette (default `RdBu`, reversed) and a symmetric (zero-centred) colour scale. Defaults `from`/`to` to the first and last named layers.
* `plotSAsLeaflet()` is now usable inside a Quarto/knitr render that ships to a static site (e.g., GitHub Pages). When `knitr.in.progress` is `TRUE`, the GeoTIFFs written for `leafem::addGeotiff()` go under `knitr::fig_path()` (the chapter's `_files/figure-html/` folder Quarto copies alongside the rendered HTML) instead of `tempfile()`. Previously the widget embedded an absolute `/tmp/RtmpXX/...` path that (a) was wiped when the render's R session exited and (b) was not browser-fetchable from the deployed HTML, leaving raster panels broken on the live site. Interactive use (RStudio viewer, plain R) still uses `tempfile()`. Internal helper `.leafletGeoTiffPath()` added with tests.
* `setupProject()` now honours `getOption("spades.packagePath")` as a default override for `paths$packagePath` when the user does not supply it. This option was previously listed in `spadesProjectOptions()` but never read. Lets callers (e.g., a Quarto render agent that already has its libraries loaded) pin the project library to a specific path without modifying the visible `setupProject()` call.
* `setupProject()` now honours `getOption("spades.projectPath")` as a default override for `paths$projectPath`. Previously, when the user supplied `name` but not `paths$projectPath`, `checkProjectPath()` derived projectPath from `name` and silently ignored the option (the user-set value was masked because `spadesProjectOptions()` sets `options(spades.projectPath = ".")` as a side effect). The user-set value is now captured before that side effect and given highest priority after an explicit `paths$projectPath`.
* `setupProject()` honours `options = list(Require.noRemotes = TRUE)`: GitHub-style package specs (`account/repo@branch`), including those declared in module `reqdPkgs` metadata, are resolved from `repos` (e.g., binaries on `predictiveecology.r-universe.dev`) instead of being built from GitHub source. This avoids git authentication and a source-build toolchain (e.g., Rtools) for end users such as workshop participants. The option is applied (first options pass) before any package install. Implemented in `Require` (see `Require::RequireOptions`); no SpaDES.project-specific configuration is needed beyond passing the option.
* `setupProject()` no longer munges `options(repos)` itself; resolving the `@CRAN@` placeholder and de-duplicating repos is deferred to `Require::getCRANrepos()`, which preserves all existing repos (named or unnamed). This fixes `setupProject()` previously dropping unnamed repositories (e.g. an `r-universe` added via `unique(c(extraRepo, getOption("repos")))`, which strips names), which had broken `Require.noRemotes` installs.
* `experiment()`, `experiment2()`, `factorialDesign()`, `simInitAndExperiment()` and the `simLists` class (with `as.data.table.simLists()`) moved here from the now-unmaintained `SpaDES.experiment`; `experiment()` is now a light wrapper that builds the factorial set of `simList`s and runs them via `experiment2()`.
* `experiment2()` (and `experiment()`) forward named `...` such as `events` to `SpaDES.core::spades()`; the file-queue `experiment**` family supports per-scenario events via an `events` column in `df` (#20).
* New `teardownProject(out)`: reverses a `setupProject()` call. Removes the project library, unlinks the project paths, and restores the prior `.libPaths()` that `setupProject()` now stores on its output as `out$paths$.previousLibPaths` (#31). The previous (dot-prefixed) `.teardownProject()` is kept as an alias.
* New `re**` family — inverse of `out**` — for retrieving uploaded sims: `reGet()` (download from Google Drive), `reUntar()` (extract; optional `pathRemap` rewrites a path prefix via GNU `tar --transform`), `reLoad()` (`loadSimList()` / `readRDS()`), and the wrapper `reGetUntarLoad()` (also applies `pathRemap` to each sim's `outputs()$file` column). Vectorised over a batch (e.g. a `dribble` from `outList()`). See `?reGetUntarLoad`.
* New `experimentMonitor()` unifies tmux + experimentFuture worker discovery; `stats = TRUE` adds CPU / RAM / state. `tmuxListPanes()` is now a thin alias.
* `experimentFutureList(ef)` works cluster-wide: probes hostname → SSH-alias and does batched SSH liveness / kill / `readlink` per machine; `kill = TRUE` also pushes the demotion to the Google Sheet via the `<queue_path>.ss_id` sidecar.
* `experimentFuture(ss_id = ...)` drops a `<queue_path>.ss_id` sidecar for cross-session GS reconciliation.
* Cluster `runWorkerLoopFuture()` now uses `callr::r_bg(stdout = log_file)` instead of `sink()` — log files flush in real time and remote workers show up under `/proc/<pid>/fd/1`.

## Enhancements

* `setupProject()` / `setupPackages()` print the `dput()` of the exact package vector passed to `Require::Require` at `verbose >= 3`.
* When a worker claims a job, any leftover status from a previous attempt (finish time, elapsed time, heartbeat, iteration count, interruption time) is cleared first. This applies to both the Google Sheet and the file-based job queues.
* When a job is marked finished, its "claimed by" marker is cleared, while the process ID and machine name are kept as a record of what ran it.
* After a running job is killed, its row in the job-tracking sheet is fully reset so it can be picked up and run again.
* When two workers try to claim the same job at the same moment, the one that loses now retries with the next job instead of quitting.
* Running jobs on another machine no longer corrupts file paths that live on shared/network storage outside the home directory (e.g. `/mnt/shared_cache/...`).
* `setupGitHub()` skips the clone prompt when `projectPath` is already a git working copy.
* `setUpstreamWithTry()` walks every configured remote on lost-branch error, then auto-adds the github fork (`<acct>/<repo>` from the modules spec) as a new remote when the branch lives there; emits actionable message instead of aborting if the branch is missing everywhere.

* `queueRead()` now accepts a local `.rds` queue path as its sole
  argument: `queueRead("path/to/queue.rds")`. Useful for reading the
  file-backed queues written by `experimentTmux()` /
  `experimentFuture()` / `experimentSBATCH()` without Google Sheets
  involvement. The two-argument Google-Sheet shape
  (`queueRead(folder, name)`) is unchanged.
* New `experimentFutureList()` finds (and optionally kills) live
  `experimentFuture()` workers across R sessions. Scans `/proc` for R
  processes whose redirected stdout points to a `worker_<NN>.log`,
  joins each PID against the queue's `RUNNING` entries to report which
  row is currently being run. `kill = TRUE` sends SIGTERM (or SIGINT /
  SIGKILL via `signal`); follow with `tmuxRefreshQueueStatus()` on
  each `queue_path` to reset stale RUNNING rows. Linux-only (uses
  `/proc/<pid>/fd/1`).
* New `experiment_family` documentation index (run `?experiment_family`)
  giving a high-level overview of the three runners (`experimentTmux()`,
  `experimentFuture()`, `experimentSBATCH()`), their shared
  queue / `runNameLabel` / `statusCalculate` contract, and links to all
  the companion helpers (`awaitExperiment*`, `killExperiment*`,
  `tmuxListPanes`, `tmuxRefreshQueueStatus`, etc.).
* New `experimentSBATCH()` runner: Slurm-native sibling of
  `experimentTmux()` and `experimentFuture()`. Submits `n_workers`
  long-lived SBATCH jobs that each call `tmuxRunWorkerLoop()` against
  the shared queue (RDS or Google Sheets). Same `df` / `global_path` /
  `runNameLabel` / `statusCalculate` / queue semantics as the other
  two runners; `cores` is replaced by `sbatch_opts = list(partition,
  time, mem, cpus_per_task, ...)`. Companion helpers
  `awaitExperimentSBATCH()` (polls `squeue`) and
  `killExperimentSBATCH()` (graceful via stop files; `force = TRUE`
  uses `scancel`). `dry_run = TRUE` generates the job scripts without
  submitting.
* New `scenario` S3 class for representing a single simulation run as a
  canonical record. The same run is identifiable in three ways and all
  three coerce to one another: the five field values (`.ELFind`,
  `.samplingRange`, `.GCM`, `.SSP`, `.rep`), an output directory path
  (e.g. `outputs/6.3.1/2071-2100/CNRM-ESM2-1_ssp370/rep5`), and an
  upload-tarball filename (e.g.
  `6.3.1_2071-2100_CNRM-ESM2-1_ssp370_rep5.tar.gz`). New API:
  `scenario()`, `as_scenario()` (with methods for character paths,
  lists, data.frames, and re-coercion), `as_path()`, `as_tarname()`,
  `format.scenario`, `print.scenario`, and
  `register_scenario_format()` for project-specific column-name
  mappings. Companion helpers `queueRead()`, `queueUploadMissing()`,
  `outList()`, `outScenarios()` work with the project queue
  (Google Sheet) and output directory.
* `outSaveTarUpload()` now accepts a pre-built `tarball` argument and
  skips the tar-build step when one is supplied. Useful when an
  earlier stage already produced the tarball and only the upload
  remains.

## Removed

* `experiment3()` (and its `tmux_tail_command` helper) have been
  removed. Use `experimentFuture()` for non-tmux parallel runs, or the
  10-line `furrr::future_pmap()` kernel inline if you want a
  queue-less micro-runner. The conceptual differences are documented
  in the "Experiments" chapter of the SpaDES4Modellers book.
* `SpaDES.config` is no longer a dependency. The `config` argument of `setupProject()` is still reserved but currently does nothing except give a clearer error (#78).

## Documentation

* `setupPaths()`, `setupModules()`, `setupPackages()`, and the other inner `setup*` helpers each have their own help page now; `?setup_family` is a new one-page overview showing how they fit together (#44).
* `setupProject()`: each argument's `@param` now states its default explicitly; the `getOption("SpaDES.project.*")` signature defaults also carry their fallback inline (e.g. `, TRUE`) so the source is self-documenting (behaviour is unchanged — these were already backfilled from `spadesProjectOptions()` at runtime via `assignDefaults()`).
* `spadesProjectOptions()`: help page now documents the default and meaning of every option it returns.

## Bug fixes

* `experimentTmux()` workers now receive the full library search path; they previously got only `.libPaths()[1]`, so under `R CMD check` / `covr` they could not load `SpaDES.project` itself and exited with "there is no package called".

* `setupProject(Restart = TRUE)` re-opens the global script after restarting Positron, via the `positron.session_init` hook (Positron >= 2026.04); on older Positron it prints the path to open instead of writing a hook that would never fire.
* `setupProject(Restart = TRUE)`: the generated `.Rprofile` cleanup no longer truncates the project `.Rprofile` (its `grep()` pattern never matched, and `readLns[-integer(0)]` returns nothing).
* `setupProject(Restart = TRUE)` no longer restarts endlessly in Positron: the "already in this project" test now compares the open workspace folder, instead of looking for an `.Rproj` file Positron never creates.
* `plotSAsLeaflet()` no longer fails on a study area with no attribute table; the polygon label was a formula, which made leaflet resolve it against the geometry's attributes.

* `plotSAs()` now uses each `rasterToMatch`'s own entry from `rasterToMatchPalette`; it previously used the first entry for every panel.
* `plotSAsLeaflet()` now resolves RColorBrewer palette names to colours; `leafem::colorOptions()` silently stored the name itself, so Brewer palettes did not render.

* `experimentMonitor()` no longer errors when no panes are running: `.tmux_attach_ps_stats()` checked for an empty table only after initialising its columns.
* `plotSAs()` and `plotSAsLeaflet()` no longer lose their layer list when reprojecting to lat/long: `toLatLong()` now returns the full list rather than `NULL` or a subset.
* `rasterToMatchPaletteNamed()` returns an empty palette, rather than the function itself, when no palette entry is named.
* `setupGitIgnore()` now writes the default ignore entries (they were computed and discarded), resolves `.gitignore` against `projectPath` rather than the working directory, and matches paths literally instead of as regular expressions.
* `linkOrCopyFiles()` no longer hangs when two source directories share their last two path segments; destinations now keep the fewest path segments needed to stay distinct.
* `setupProject()` recovers from an interrupted repo creation: a `.git` with no commits yet (unborn branch) is no longer mistaken for a finished repo, so a re-run completes the first commit and push (previously `isProjectGitRepo()` skipped creation and `setUpstreamWithTry()` errored with `argument is of length zero`).
* `setupProject()` only prompts to edit the global git config when `user.name`/`user.email` are unset, instead of on every new-repo setup; avoids hanging in no-terminal front-ends (e.g. RStudio Server) where the editor can't be answered.
* `experimentTmux()` no longer errors with "invalid 'path' argument" when `gargle_oauth_cache` is unset or `NA` (its default).
* `plotSAs()`/`plotSAsLeaflet()` no longer pick up dot-prefixed study-area objects (e.g. `sim.studyArea`) as layers to plot.

* `setupProject()`: a `studyArea` that can't be evaluated (e.g. a not-yet-installed package or an unreachable file) is now a tolerated error returned unevaluated, like the `...` arguments, instead of hard-stopping the whole call. It is reported in the end-of-call diagnostics summary; set `options(SpaDES.project.strict = TRUE)` to stop on it.
* `setupProject()` no longer prints a misleading "Module 'x' is specified N times" message when several SpaDES child modules live in subfolders of one git repo (e.g. `PredictiveEcology/scfm@development/modules/scfmIgnition`); the repo is simply cloned once and the message is now only shown for genuine repo overrides.
* `setupProject()` now evaluates each `...` argument exactly once, sequentially in declaration order. Previously a `{ }` block or self-referential dot (e.g. `.studyAreaName = { ... }`, `.samplingRange = unlist(.samplingRange)`) could be evaluated 2-3 times, and complex `...` expressions were force-evaluated prematurely in the caller scope (running side effects such as downloads early). Caller-supplied values still take precedence over `defaultDots`. See the "Argument order (evaluation sequence)" section of `?setupProject`.
* `setupProject()` no longer errors with `object '.<name>' not found` when a formal argument is itself an unevaluated expression referencing a `defaultDots`-supplied dot (e.g. `modules = unlist(.modules)`, `times = as.list(unlist(.times))`). The single-pass `...` evaluation now excludes those unevaluated formal-argument promises when building a dot's evaluation scope, so they are not forced prematurely (regression from the single-pass change above).
* `plotSAs()` (which plots study areas) no longer fails when the raster used for matching has categorical (factor) layers: those layers are now drawn with a discrete colour scale instead of erroring with "Discrete value supplied to a continuous scale". It also now handles plotting a study area on its own (with no matching raster), which previously failed.
* `setupProject()`: CRAN placeholder guard no longer errors with `subscript out of bounds` when `getOption("repos")` is an unnamed character vector or lacks a `CRAN` entry.
* `tmuxRunNextWorker()`: workers no longer need the `reproducible` package to start.
* `setupPaths()` detects an R version change since the previous run (e.g. 4.3 -> 4.5) by comparing the running R `major.minor` to the trailing version segment of `.libPaths()[1]`. On mismatch it calls `Require::setupOff()` to clear the stale `.Rprofile` block before the regular `Require::setLibPaths(updateRprofile = TRUE)` rewrites both `.libPaths()` and `.Rprofile` for the current R.
* `reUntar()` tests now skip on systems without GNU tar (BSD tar on macOS rejects `--absolute-names` / `--transform`); regenerate `outSave()` / `outSaveTarUpload()` Rd to include `lazy`; trim stray `@param`s on the `as_scenario()` generic so they no longer trip the `Rd \usage` check. Together these unstick GHA R-CMD-check on macOS.
* `reUntar()` / `reGetUntarLoad()` now `path.expand()` the `pathRemap` `old` / `new` so a leading `~` works (tar's `--transform` does not expand `~`).
* Positional `pathBuild()` now infers field names from bare-symbol
  arguments (e.g. `pathBuild(.ELFind, .samplingRange, .GCM, .SSP, .rep)`
  caches `c(".ELFind", ..., ".rep")` as `scenarioFields()` automatically).
  This restores the canonical call style used in `global.R` /
  `setupProject(paths = ...)` without requiring an upfront
  `queueRead()` or `scenarioFieldsSet()`. Positional calls with
  literals (`pathBuild("foo", 1L)`) continue to require a primed
  `scenarioFields()`.
* `experimentTmux()`, `tmuxRefreshQueueStatus()`, and the worker
  loops (`runWorkerLoopFuture()`, `.sync_loop_internal()`) now call
  `scenarioFieldsSet()` on the queue's data columns before evaluating
  `runNameLabel` / `statusCalculate`. This restores positional
  `pathBuild(.ELFind, .samplingRange, .GCM, .SSP, .rep)` calls (used
  by `statusCalculate_LandR`, `statusCalculate_FireSenseFit`, and
  many user `runNameLabel` quotes) when the queue comes from a
  programmatic `df` rather than from `queueRead()` (which sets the
  field cache on its own).
* `outUpload()` now calls `tempdir(check = TRUE)` before invoking
  `googledrive::drive_upload()` so the session tempdir is recreated if
  it has been deleted out from under R (intermittent NFS/cleanup
  issue).
* `setupProject()` now copies all required dependency packages (e.g., `pak`,
  `withr`) to the isolated project library, not just those whose namespaces
  happen to be loaded at call time. Previously, `setupSpaDES.ProjectDeps()`
  used `getNamespaceInfo(pkg, "path")` to locate packages, which returned `""`
  for unloaded namespaces; the subsequent `file.exists(.../INDEX)` check failed
  silently and the "Copying X packages" message was misleading. Now falls back
  to `find.package()` with `lib.loc` pointing to the caller's pre-switch
  `.libPaths()` (plumbed in via a new `prevLibPaths` arg).
* `setupProject()` with `useGit = TRUE` now initializes the project git repository on branch `main` instead of `master`.
* Removed `mockery` dependency from tests.
* Fixed test warnings about non-portable paths (> 100 bytes) on macOS/Windows by suppressing in `pkgload2` test.
* Skipped `setupProject` package-installation test on Windows/macOS due to upstream `Require@development`/`data.table` incompatibility.

version 1.0.1
=============

## Bug fixes

* Fixed code coverage reporting: `NOT_CRAN=true` is now set in the test-coverage workflow so that `skip_on_cran()` tests run under `covr`.
* Fixed Windows path comparison in `scratchPath` test.
* Expanded test suite with utility-function tests (`spadesProjectOptions`, `setProjPkgDir`, `pkgload2`, `getModule`, `listModules`, etc.) and added `packagePath = .libPaths()[1L]` to `setupProject` test calls to prevent lib-path clobbering during testing.

version 1.0.0
=============

## New functions

* `experimentTmux()` — orchestrate multi-run parallel experiments using tmux, with queue management, heartbeat monitoring, Google Sheets mirroring, and Rstudio-compatible fallback mode.
* `tmuxRunWorkerLoop()` / `tmuxRunNextWorker()` — lower-level tmux worker helpers for stepping through a queue of simulation runs.
* `tmuxPrepareQueueFromDF()` — build a tmux run-queue from a data frame of parameter combinations.
* `tmuxRefreshQueueStatus()` — refresh and report the status of a tmux queue (done / running / waiting).
* `tmuxMirrorQueueToSheets()` — mirror a tmux queue status to a Google Sheet for remote monitoring.
* `tmuxKillPanes()` / `tmuxSetMouse()` — tmux session utilities.
* `assessDoneInFigure()` — visually assess simulation completion status from output figures.
* `preRunSetupProject()` — source and partially evaluate a `global.R` script (up to a chosen call) before running experiments, so shared setup code runs once.
* `plotSAs()` / `plotSAsLeaflet()` — plot `studyArea*` and `rasterToMatch*` objects from a list, using ggplot2 or leaflet respectively.
* `spadesProjectOptions()` — document and set `SpaDES.project`-specific R options.

## Enhancements

* `setupProject()`: the `Require` install/load call is now optionally cached via `reproducible::Cache`, controlled by the new `cacheRequire` argument, reducing repeated package-resolution overhead across runs.
* `setupProject()`: `...` arguments must now be named; an informative error is raised otherwise.
* `setupProject()` / `pathsOverrideIfInTemp()`: cross-platform fix for detecting when the entire project lives inside a temp directory — now uses `fs::path_has_parent()` instead of a root-path string comparison that failed on Windows.
* `setupProject()`: `studyAreaName2()` no longer requires `reproducible` to be installed when `studyArea = NULL`.
* `setupProject()`: `setupStudyArea()` `Cache` call now passes `useCloud = FALSE` and a safe `cacheSaveFormat` fallback, preventing failures when `reproducible.useCloud` is set globally or when using `reproducible` >= 3.0.0.
* `setupProject()`: `evalDots()` now uses `inherits = FALSE` when checking for default-dot values, preventing base R functions (e.g. `mode()`) from masking user-intended defaults.
* `experiment3()`: new `logFiles` and `delay` arguments; improved parallel execution via `furrr`.
* `setupPackages()`: improved messaging when some packages are at `HEAD` versions.
* Local files containing vectors of package names are now supported in package-list arguments.
* `collect_showCache_async()`: no longer stops on error.

## Bug fixes

* Fixed `isRstudio()` returning the wrong answer when called from an RStudio terminal (vs. console).
* Fixed `sideEffects` missing `parseFileLists` call.
* Fixed `build_proxy` error when `setupProject()` is called with no `...` arguments.
* Fixed `dim` issue in spatial helpers.
* Fixed `parallel::pskill` (does not exist) → `tools::pskill` in tmux worker heartbeat code.
* Removed use of `:::` for `reproducible::paddedFloatToChar` and `SpaDES.core::savedSimEnv`.
* Replaced `ggpubr` with `patchwork` for study-area plots, removing the transitive `ggrepel` dependency that required R >= 4.5.

version 0.1.3
=============
* `experiment3` new function to be used with `setupProject`

version 0.1.2
=============
* Allow modules to be specified using 1 of 2 full urls e.g., "https://github.com/..." see `?setup`, `modules` argument.
* drop support for R <= 4.2 as several dependencies don't work rstatix, car, quantreg, MatrixModels, Matrix
* `Restart` had infinite restarting; fixed; was related to new elements address unrelated Git issues

version 0.0.9
=============
* `Restart` argument of `setupProject` now uses better `rstudioapi` calls to open new project with active file.


version 0.0.8
=============

## Enhancements
* overhaul of all internals
* `setupProject` is a new omnibus function to address a number of needs for a SpaDES project, 
including `paths`, `modules`, `options`, and others. See `?setupProject`

## deprecations
* `newProject` has been replaced by `setupProject`

version 0.0.4
=============

## Enhancements
* `newProject` can now take a vector of module names; if provided, these will be downloaded to the `modulePath` directory.

version 0.0.2
=============

* move `SpaDES.core` from `Imports` to `Suggests`.

version 0.0.1
=============

* initial version
- Respawned queue workers (every pane's second and later job) now get the same profile head as the first job. Their `worker_respawn.R` profile lacked it, so those jobs still ran without the default packages (failing at the first base-graphics plot with "object 'png' not found") and without `GITHUB_PAT`.
