utils::globalVariables(c(
  ".", "i.module", "i.objectClass", "objectClass", "objectName", "shas",
  "i.newValue", "i.oldValue", "newValue", "oldValue", "modulesNoVersion",
  "rasterToMatch"
))

#' Overview: the `setup*` family
#'
#' [setupProject()] is the high-level entry point that calls each of the
#' inner `setup*` helpers in order. The helpers are normally invoked
#' indirectly via `setupProject()`, but each is exported so users can call
#' it on its own (for diagnosis, partial setup, or post-hoc tweaks).
#'
#' Order in which `setupProject()` calls the helpers:
#' \enumerate{
#'   \item [setupOptions()] (first pass -- before paths)
#'   \item [setupPaths()]
#'   \item `setupRestart` (internal)
#'   \item [setupFunctions()]
#'   \item [setupModules()]
#'   \item [setupPackages()]
#'   \item [setupSideEffects()]
#'   \item [setupOptions()] (second pass -- after packages)
#'   \item [setupParams()]
#'   \item [setupGitIgnore()]
#' }
#'
#' Other companions used directly by user code or by `setupProject()`:
#' [setupStudyArea()] (resolves a study-area polygon via `geodata::gadm()`)
#' and [setupFiles()] (parses local / remote files into named lists).
#'
#' @seealso [setupProject()], [setupPaths()], [setupFunctions()],
#'   [setupSideEffects()], [setupOptions()], [setupModules()],
#'   [setupPackages()], [setupParams()], [setupGitIgnore()],
#'   [setupStudyArea()], [setupFiles()].
#' @name setup_family
#' @aliases setup
#' @keywords internal
NULL

#' Sets up a new or existing SpaDES project
#'
#' @description `setupProject` calls a sequence of functions in this order:
#' `setupOptions` (first time), `setupPaths`, `setupRestart`,
#' `setupFunctions`, `setupModules`, `setupPackages`, `setupSideEffects`,
#' `setupOptions` (second time), `setupParams`, and `setupGitIgnore`.
#'
#' This sequence will create folder structures, install missing packages from those
#' listed in either the `packages`, `require` arguments or in the modules `reqdPkgs` fields,
#' load packages (only those in the `require` argument), set options, download or
#' confirm the existence of modules. It will also return elements that can be passed
#' directly to `simInit`  or `simInitAndSpades`, specifically, `modules`, `params`,
#' `paths`, `times`, and any named elements passed to `...`. This function will also
#' , if desired, change the .Rprofile file for this project so that every time
#' the project is opened, it has a specific `.libPaths()`.
#'
#' There are a number of convenience elements described in the section below. See Details.
#' Because of this sequence, users can take advantage of settings (i.e., objects)
#' that happen (are created) before others. For example, users can set `paths`
#' then use the `paths` list to set `options` that will can update/change `paths`,
#' or set `times` and use the `times` list for certain entries in `params`.
#'
#'
#' @param name Optional. If supplied, the name of the project. If not supplied, an
#' attempt will be made to extract the name from the `paths[["projectPath"]]`.
#' If this is a GitHub project, then it should indicate the full Github
#' repository and branch name, e.g., `"PredictiveEcology/WBI_forecasts@ChubatyPubNum12"`
#' @param paths a list with named elements, specifically, `modulePath`, `projectPath`,
#'   `packagePath` and all others that are in `SpaDES.core::setPaths()`
#'   (i.e., `inputPath`, `outputPath`, `scratchPath`, `cachePath`, `rasterTmpDir`).
#'   Each of these has a sensible default, which will be overridden but any user
#'   supplied values.
#'   See [setup].
#' @param modules a character vector of modules to pass to `getModule`. These
#'   should be one of: simple name (e.g., `fireSense`) which will be searched for locally
#'   in the `paths[["modulePath"]]`; or a GitHub repo with branch (`GitHubAccount/Repo@branch` e.g.,
#'   `"PredictiveEcology/Biomass_core@development"`); or a character vector that identifies
#'   one or more module folders (local or GitHub) (not the module .R script).
#'   If the entire project is a git repository,
#'   then it will not try to re-get these modules; instead it will rely on the user
#'   managing their git status outside of this function.
#'   For convenience, these can also be 2 other url formats:
#'
#'   1. the raw.githubusercontent.com url that points to the main module file or the folder e.g.,
#'   `"https://raw.githubusercontent.com/PredictiveEcology/Biomass_core/refs/heads/main/Biomass_core.R"`
#'
#'   2. The github.com url used for cloning a git repository, with optional "@branch" specified:
#'   `"https://github.com/PredictiveEcology/Biomass_speciesParameters.git@development"`
#'   See [setup].
#' @param times Optional. This will be returned if supplied; if supplied, the values
#'   can be used in e.g., `params`, e.g., `params = list(mod = list(startTime = times$start))`.
#'   Default (when not supplied) is `list(start = 0, end = 1)`.
#'   See help for `SpaDES.core::simInit`.
#' @param config Reserved for future use. Currently unimplemented; supplying
#'   a value triggers an error.
#' @param packages Optional. A vector of packages that must exist in the `libPaths`.
#'   This will be passed to `Require::Install`, i.e., these will be installed, but
#'   not attached to the search path. See also the `require` argument. To force skip
#'   of package installation (without assessing modules), set `packages = NULL`.
#'
#'   To install everything from `repos` (e.g., prebuilt binaries on
#'   `predictiveecology.r-universe.dev`) rather than from GitHub source -- thereby
#'   avoiding git authentication and a source-build toolchain such as Rtools --
#'   set `options = list(Require.noRemotes = TRUE)`. Any GitHub-style specs
#'   (`account/repo@branch`), including those declared in module metadata
#'   (`reqdPkgs`), are then rewritten to their bare package name (version
#'   constraints preserved) and resolved from `repos`. Ensure the relevant
#'   repository is in `getOption("repos")` and carries a version satisfying any
#'   constraint. See `Require::RequireOptions`.
#' @param require Optional. A character vector of packages to install *and* attach
#'   (with `Require::Require`). These will be installed and attached at the start
#'   of `setupProject` so that a user can use these during `setupProject`.
#'   Default is `NULL`, i.e., nothing additional installed/attached.
#'   See [setup]
#' @param options Optional. Either a named list to be passed to `options`
#'   or a character vector indicating one or more file(s) to source,
#'   in the order provided. These will be parsed locally (not
#'   the `.GlobalEnv`), so they will not create globally accessible objects. NOTE:
#'   `options` is run 2x within `setupProject`, once before `setupPaths` and once
#'   after `setupPackages`. This occurs because many packages use options for their
#'   behaviour (need them set before e.g., `Require::require` is run; but many packages
#'   also change `options` at startup. See details.
#'   See [setup].
#' @param params Optional. Similar to `options`, however, this named list will be
#'   returned, i.e., there are no side effects.
#'   If the project declares a `.rep` dot (the replicate column of an experiment
#'   table), as an argument or in `defaultDots`, `params$.globals$.rep` is set to its
#'   value (as integer), so modules with a `.rep` parameter receive it. The value is the
#'   one a dot resolves to: an object `.rep` the caller can see (e.g. the queue's
#'   column in a worker) wins over the `defaultDots` entry. A `.rep` the project does
#'   not declare, e.g. one left over in an interactive session, is ignored. A `.rep` set in `params$.globals`
#'   is kept, and a module's own `params$<module>$.rep` overrides `.globals`, as for
#'   any global parameter. No other dot is passed on in this way.
#'   See [setup].
#' @param sideEffects Optional. This can be an expression or one or more file names or
#'   a code chunk surrounded by `{...}`.
#'   If a non-text file name is specified (e.g., *not .txt or .R* currently),
#'   these files will simply be downloaded, using their relative path as specified
#'   in the github notation. They will be downloaded or accessed locally at that
#'   relative path.
#'   If these file names represent scripts (*.txt or .R), this/these will be parsed and evaluated,
#'   but nothing is returned (i.e., any assigned objects are not returned). This is intended
#'   to be used for operations like cloud authentication or configuration functions
#'   that are run for their side effects only.
#' @param functions A set of function definitions to be used within `setupProject`.
#'   These will be returned as a list element. If function definitions require non-base
#'   packages, prefix the function call with the package e.g., `terra::rast`. When
#'   using `setupProject`, the `functions` argument is evaluated after `paths`, so
#'   it cannot be used to define functions that help specify `paths`.
#' @param useGit (if not FALSE, then experimental still). There are two levels at which a project
#'   can use GitHub, either the `projectPath` and/or the `modules`. Any given
#'   project can have one or the other, or both of these under git control. If "both",
#'   then this function will assume that git submodules will be used for the `modules`.
#'   A logical or `"sub"` for *submodule*. If `"sub"`, then this function
#'   will attempt to clone the identified `modules` *as git submodules*. This will only
#'   work if the `projectPath` is a git repository. If the project is already a git
#'   repository because the user has set that up externally to this function call, then
#'   this function will add the `modules` as git submodules. If it is not already,
#'   it will use `git clone` for each module. After git clone or submodule add are run,
#'   it will run `git checkout` for the named branch and then `git pull`
#'   to get and change branch for each module, according to its specification in
#'   `modules`. If `FALSE`, this function  will download modules with `getModules`.
#'   NOTE: *CREATING* A
#'   GIT REPOSITORY AT THE PROJECT LEVEL AND SETTING MODULES AS GIT SUBMODULES IS
#'   EXPERIMENTAL. IT IS FINE IF THE PROJECT HAS BEEN MANUALLY SET UP TO BE
#'   A GIT REPOSITORY WITH SUBMODULES: THIS FUNCTION WILL ONLY EVALUTE PATHS. This can
#'   be set with the `option(SpaDES.project.useGit = xxx)`. Default is
#'   `getOption("SpaDES.project.useGit", FALSE)`, i.e., `FALSE` unless that option is set.
#' @param standAlone A logical. Passed to `Require::standAlone`. This keeps all
#'   packages installed in a project-level library, if `TRUE`. Default is
#'   `getOption("SpaDES.project.standAlone", TRUE)`, i.e., `TRUE` unless that
#'   option is set.
#' @param libPaths Deprecated. Use `paths = list(packagePath = ...)`.
#' @param Restart Logical or character. If either `TRUE` or a character,
#'   and if the `projectPath` is not the current path, and the session is
#'   interactive and in RStudio or Positron, it will try to restart the IDE in
#'   the projectPath. If character, it should represent the filename
#'   of the script that contains the `setupProject` call that should be copied to
#'   the new folder and opened. If `TRUE`, it will use the active file as the one
#'   that should be copied to the new projectPath and opened there.
#'   Default is `FALSE`, and no restart is attempted.
#'
#'   The two IDEs differ in what "the project" means, and `setupProject` follows
#'   each one's own convention:
#'
#'   \describe{
#'     \item{RStudio}{a project is a folder containing an `.Rproj` file. On a
#'       successful restart this creates that file (and an `.Rproj.user` folder)
#'       and opens a new RStudio session rooted at `projectPath`.}
#'     \item{Positron}{a project is simply an open workspace folder --- Positron
#'       neither creates nor reads `.Rproj` files, so none is written. A new
#'       Positron window is opened on `projectPath`, which becomes the working
#'       directory, and the project `.Rprofile` is read as usual.}
#'   }
#'
#'   Two limitations apply to Positron only. Re-opening the script after the
#'   restart uses the `positron.session_init` hook, which requires
#'   **Positron 2026.04 or newer**; on older versions everything else works and
#'   `setupProject` prints the path of the file to open by hand. And because
#'   Positron has no equivalent of RStudio's `~/.active-rstudio-document`, an
#'   *unsaved* editor buffer cannot be recovered --- save the script first, or
#'   pass its path as `Restart = "myScript.R"`.
#' @param updateRprofile Logical. Should the `paths$packagePath` be set in the `.Rprofile`
#'   file for this project. Note: if `paths$packagePath` is within the `tempdir()`,
#'   then there will be a warning, indicating this won't persist. If the user is
#'   using `Rstudio` and the `paths$projectPath` is not the root of the current
#'   Rstudio project, then a warning will be given, indicating the .Rprofile may not
#'   be read upon restart. Default is `getOption("SpaDES.project.updateRprofile", interactive())`,
#'   i.e., `TRUE` in an interactive session and `FALSE` under `Rscript` or a batch job,
#'   unless that option is set.
#' @param setLinuxBinaryRepo Logical. Should the binary RStudio Package Manager be used
#'   on Linux (ignored if Windows). Default is
#'   `getOption("SpaDES.project.setLinuxBinaryRepo", TRUE)`, i.e., `TRUE` unless that
#'   option is set. The binary repository is used only for the packages that
#'   `setupProject()` installs; `options("repos")` is restored afterwards.
#' @param studyArea Optional. If a list, it will be passed to
#'        `geodata::gadm`. To specify a country other than the default `"CAN"`,
#'        the list must have a named element, `"country"`. All other named elements
#'        will be passed to `gadm`. 2 additional named elements can be passed for
#'        convenience, `subregion = "..."`, which will be grepped with the column
#'        `NAME_1`, and `epsg = "..."`, so a user can pass an `epsg.io` code to
#'        reproject the `studyArea`. Default is `NULL`, i.e., no study area is built.
#'        See examples. A `studyArea` is used as given, so it must already include the
#'        buffer the modules need; if any module declares one (`.studyAreaExpectsBuffer`),
#'        `simInit()` gives a message saying how big. To have the buffer added,
#'        use `studyAreaReporting` instead.
#' @param studyAreaReporting Optional. The area results are wanted for, given as for
#'        `studyArea` (a polygon, or a list passed to `geodata::gadm`). Unless `studyArea`
#'        is also supplied, `studyArea` is made from it with
#'        `SpaDES.core::studyAreaFromReporting()`: buffered by the largest
#'        `.studyAreaExpectsBuffer` of the modules (a value in `params` replaces a module's
#'        default, as in `simInit()`; `params` are set up first), and clipped to their
#'        `spatialExtent`. Both are returned, and arguments after it can use them, e.g.
#'        `rasterToMatch = { ... studyArea ... }`. `options(spades.studyAreaFromReporting = FALSE)`
#'        turns this off: only `studyAreaReporting` is returned.
#' @param overwrite Logical vector or character vector, however, only `getModule` will respond
#'   to a vector of values. If length-one `TRUE`, then all files that were previously downloaded
#'   will be overwritten throughout the sequence of `setupProject` -- including those downloaded via `sideEffects`.
#'   If a length > 1 logical or character vector, these will be passed to `getModule`: only the named
#'   modules will be overwritten or the logical vector of the modules.
#'   NOTE: if length > 1, no other file specified anywhere in `setupProject` will be
#'   overwritten except a module matching the vector `names()` (because
#'   only `setupModules` is currently responsive to a vector). To have fine grained control,
#'   a user can just manually delete a file, then rerun. Default is
#'   `getOption("SpaDES.project.overwrite", FALSE)`, i.e., `FALSE` unless that option is set.
#' @param alreadyRun Optional. A run already done, archived with [outSaveTarUpload()], whose
#'   modules this project does not need to fetch: `list(ledger = <ledger file name>, remote =
#'   <its Google Drive or shared-disk folder>, scenario = list(<column> = <value>, ...))`. The
#'   `scenario` must match exactly one row of the `reproducible::CacheGeoLedger()`. The run's
#'   saved `simList` shell is read (not its objects or outputs) for the modules it ran. Each of
#'   `modules` that ran there, matched by name, or that is a parent all of whose descendants
#'   ran there, is not fetched, its packages are not installed, and it is not in the returned
#'   `modules`. A parent some of whose descendants ran there is replaced by the others.
#'   `alreadyRun$rerun` (optional) names modules that ran there but run again here (e.g.
#'   with other parameters): they are fetched and run as usual, and an object they create
#'   replaces the one replayed from the run. Their inputs are still replayed from the run,
#'   including one that a module of the run made for them: a rerun `canClimateData` gets the
#'   run's `studyArea` and `rasterToMatch` (good: the same grid) but also its
#'   `climateVariables`, and then ignores its own parameters for them. Supply such an object
#'   yourself (e.g. `climateVariables = list(...)` in `setupProject()`) to change it; what the
#'   user supplies is never replayed. The result gains an `alreadyRun` element: `run` (the ledger row), `modules`
#'   (the run's modules and versions), `parents` (each parent module's children, as the run
#'   recorded them; `NULL` for a run saved before SpaDES.core recorded them), `matched`
#'   (those of `modules` taken from the run), `sim` (the run's saved `simList` shell) and
#'   `fetch` (fetches output files of the run from the remote archive).
#'   [SpaDES.core::simInit()] takes it as its `alreadyRun` argument and loads the saved
#'   outputs the new modules expect, so `simInitAndSpades2(out)` replays the run.
#'   Arguments written after `paths` can use the run by the name `alreadyRun`, e.g.
#'   `studyArea = alreadyRun$sim$studyArea` (only the objects used are fetched).
#'   A study area that spans the runs of several ledger polygons (e.g. several ELFs):
#'   `alreadyRun$studyArea` (an `sf` or `SpatVector`) chooses the runs whose polygon reaches it,
#'   and `scenario` must then leave one run per polygon. The ledger's polygons should be each
#'   run's footprint (the area it simulated, buffer included), so neighbouring runs overlap; a
#'   run reaching less than 5 km into the study area (less for a small one) is not used. Their
#'   saved outputs are joined on the study area, one saved year at a time, when
#'   [SpaDES.core::simInit()] asks for them. In an overlap each pixel takes a whole stand from one
#'   run (its `pixelGroup` and cohorts), never an average: `alreadyRun$seam = "graphcut"` (the
#'   default) puts the seam where the runs' stands are most alike (biomass by species and age
#'   class in `cohortData`), near the middle of the overlap, with a new seam each saved year;
#'   `"hard"` cuts where the runs' footprints are equally far away. A list sets its `cost`
#'   (default 50: higher, a shorter seam; lower, a patchier one), `smooth` (0.02), `seed` and
#'   `ageBreaks` (`c(40, 100)`). Rasters follow the same seam; `pixelGroup`s are renumbered so
#'   they are unique across runs. Another saved output, or object of the runs' `simList`s, is
#'   taken only if it is the same in every run, else using it is an error that names it (supply
#'   it yourself). Needs terra, sf and igraph.
#'   Several runs, for modules that summarise replicates (e.g. `mode = "multi"`): a list, named
#'   by run (unnamed: `"1"`, `"2"`, ...), whose elements are each a ledger run as above, the
#'   path of a saved `simList` (e.g. `"<run>_3020.rds"`, its objects left on disk until used), or
#'   `list(file = <that path>, pathRemap = c(old = <the run's folder when it ran>, new = <where it
#'   is now>))` for a run moved since; a character vector of paths is the same. Each run's
#'   `simList` is read; no module is skipped (the summary modules often ran inside each run
#'   too), and `alreadyRun` in the result is the list of runs, each as above.
#'   [SpaDES.core::simInit()] then gives the modules every run's saved outputs as `outputsDF`
#'   and the objects that are the same in all runs. Default `NULL`.
#' @param dots Any other named objects passed as a list a user might want for other elements.
#' @param defaultDots A named list of any arbitrary R objects, written as a
#'   literal `list(...)` or as a variable holding one.
#'   These can be supplied to give default values to objects that
#'   are otherwise passed in with the `...`, i.e., not specifically named for these
#'   `setup*` functions. If named objects are supplied as top-level arguments, then
#'   the `defaultDots` will be overridden. This can be particularly useful if the
#'   arguments passed to `...` do not always exist, but rely on external e.g., batch
#'   processing to optionally fill them. In a literal `list(...)` an entry may
#'   reference an entry written above it. See examples.
#' @param envir The environment where `setupProject` is called from. Defaults to
#'   `parent.frame()` which should be fine in most cases and user shouldn't need
#'   to set this
#' @param ... further named arguments that acts like `objects`, but a different
#'   way to specify them. These can be anything. The general use case
#'   is to create the `objects` that are would be passed to
#'   `SpaDES.core::simInit`, or `SpaDES.core::simInitAndSpades`,
#'   (e.g. `studyAreaName` or `objects`) or additional objects to be passed to the simulation
#'   (in older versions of `SpaDES.core`, these were passed as a named list
#'   to the `objects` argument). **Order matters**. These are sequentially evaluated,
#'   and also any arguments that are specified before the named arguments
#'   e.g., `name`, `paths`, will be evaluated prior to any of the named arguments,
#'   i.e., "at the start" of the `setupProject`.
#'   If placed after the first named argument, then they will be evaluated at the
#'   end of the `setupProject`, so can access all the packages, objects, etc.
#'
#' @include imports.R
#' @export
#'
#' @section Faster runtime after project is set up:
#'
#' There are a number of checks that occur during `setupProject`. These take time, particularly
#' after an R restart (there is some caching in RAM that occurs, but this will only speed
#' things up if there is no restart of R). To get the "fastest", these options or settings
#' will speed things up, at the expense of not being completely re-runnable.
#' You can add one or more of these to the arguments. These will only be useful after a project
#' is set up, i.e., `setupProject` and `SpaDES.core::simInit` has/have been run at least once
#' to completion (so packages are installed).
#'
#' ```
#' options = c(
#'   reproducible.useMemoise = TRUE,               # For caching, use memory objects
#'   Require.cloneFrom = Sys.getenv("R_LIBS_USER"),# Use personal library as possible source of packages
#'   spades.useRequire = FALSE,                    # Won't install packages/update versions
#'   spades.moduleCodeChecks = FALSE,              # moduleCodeChecks checks for metadata mismatches
#'   reproducible.inputPaths = "~/allData"),       # For sharing data files across projects
#' packages = NULL,                                # Prevents any packages installs with setupProject
#' useGit = FALSE                                  # Prevents checks using git
#' ```
#' These will be set early in `setupProject`, so will affect the running of `setupProject`.
#' If the user manually sets one of these in addition to setting these, the user options will
#' override these.
#' The remining causes of `setupProject` being "slow" will be loading the required packages.
#'
#' These options/arguments can now be set all at once
#' (with caution as these changes will affect how your
#' script will be run) with `options(SpaDES.project.fast = TRUE)` or in the `options` argument.
#'
#'
#' @section Objective:
#'
#' The overarching objectives for these functions are:
#'
#'   \enumerate{
#'     \item To prepare what is needed for `simInit`.
#'     \item To help a user eliminate virtually all assignments to the `.GlobalEnv`,
#'           as these create and encourage spaghetti code that becomes unreproducible
#'           as the project increases in complexity.
#'     \item Be very simple for beginners, but powerful enough to expand to almost
#'           any needs of arbitrarily complex projects, using the same structure
#'     \item Deal with the complexities of R package installation and loading when
#'           working with modules that may have been created by many users
#'     \item Create a common SpaDES project structure, allowing
#'           easy transition from one project to another, regardless of complexity.
#'   }
#'
#'
#' @section Convenience elements:
#'
#' \subsection{Sequential evaluation}{
#' Throughout these functions, efforts have been made to implement sequential evaluation,
#' within files and within lists. This means that a user can *use* the values from an
#' upstream element in the list. For example, the following where `projectPath` is
#' part of the list that will be assigned to the `paths` argument and it is then
#' used in the subsequent list element is valid:
#'
#' ```
#' setupPaths(paths = list(projectPath = "here",
#'                         modulePath = file.path(paths[["projectPath"]], "modules")))
#' ```
#' Because of such sequential evaluation, `paths`, `options`, and `params` files
#' can be sequential lists that have impose a hierarchy specified
#' by the order. For example, a user can first create a list of *default* options,
#' then several lists of user-desired options behind an `if (user("emcintir"))`
#' block that add new or override existing elements, followed by `machine` specific
#' values, such as paths.
#' }
#'
#' ```
#' setupOptions(
#'   maxMemory <- 5e+9 # if (grepl("LandWeb", runName)) 5e+12 else 5e+9
#'
#'   # Example -- Use any arbitrary object that can be passed in the `...` of `setupOptions`
#'   #  or `setupProject`
#'   if (.mode == "development") {
#'      list(test = 2)
#'   }
#'   if (machine("A127")) {
#'     list(test = 3)
#'   }
#' )
#' ````
#'
#' \subsection{Argument order (evaluation sequence)}{
#' The evaluation rules are:
#'
#' * **Each `...` argument is evaluated once, in the order it is written.** The
#'   formal/named arguments (`paths`, `modules`, `options`, `params`, `times`, ...)
#'   are each evaluated *in their entirety as a block*. So if a user needs an object
#'   to exist before, e.g., `paths` is evaluated, they should declare that argument
#'   *before* `paths`.
#' * **Because of this sequential evaluation, any argument written *above* another
#'   is available to it**, exactly like a normal series of statements. A later
#'   argument can refer to the resolved value of an earlier one by name.
#' * **Every `defaultDots` entry the caller did not supply is bound, as a value,
#'   before any argument is evaluated.** A value the caller *does* supply always
#'   takes precedence over the `defaultDots` fallback; a name that only resolves to
#'   a function in a package namespace does not count as caller-supplied. This is
#'   what makes a pattern such as
#'   `.samplingRange = unlist(.samplingRange)` (with `defaultDots = list(.samplingRange = 1990:2020)`)
#'   resolve to the caller's value when one is supplied (e.g. a batch run that sets
#'   `.samplingRange` before calling), and to the default otherwise. Because the
#'   defaults are bound up front, any argument can reference them -- a `...`
#'   argument under a different name (`cores = .cores`) or a formal
#'   (`times = as.list(unlist(.times))`).
#' * **A dot's own name is not visible to its own expression** unless the caller
#'   defined it or `defaultDots` supplies it, so
#'   `.x = if (exists(".x")) .x else <fallback>` behaves as written. All of this
#'   happens in one scope environment whose parent is the calling environment
#'   (`envir`); only values are ever bound there, never unevaluated expressions.
#'
#' If "dot" arguments are declared before the first formal argument, they are
#' evaluated before the formals; otherwise they are evaluated after the formals.
#' For this purpose `params`, `studyArea`, `studyAreaReporting`, `times` and `defaultDots` do not count
#' as formals: `params` is evaluated in order like a `...` argument, and
#' `defaultDots` is the fallback table the dots are resolved against, not a
#' configuration block -- so a dot written after `defaultDots` (the natural place,
#' since that is where its fallback lives) is still resolved before `paths`,
#' `modules` and the other formals, and can be used inside them.
#'
#' }
#'
#' \subsection{Values and/or files}{
#' The arguments, `paths`, `options`, and `params`, can all
#' understand lists of named values, character vectors, or a mixture by using a list where
#' named elements are values and unnamed elements are character strings/vectors. Any unnamed
#' character string/vector will be treated as a file path. If that file path has an `@` symbol,
#' it will be assumed to be a file that exists on a GitHub repository in `https://github.com`.
#' So a user can pass values, or pointers to remote and/or local paths that themselves have values.
#'
#' The following will set an option as declared, plus read the local file (with relative
#' path), plus download and read the cloud-hosted file.
#'
#' ```
#' setupProject(
#'    options = list(reproducible.useTerra = TRUE,
#'                   "inst/options.R",
#'                   "PredictiveEcology/SpaDES.project@development/inst/options.R")
#'                  )
#'    )
#' ```
#' This approach allows for an organic growth of complexity, e.g., a user begins with
#' only named lists of values, but then as the number of values increases, it may be
#' helpful to put some in an external file.
#'
#' NOTE: if the GitHub repository is *private* the user *must* configure their GitHub
#' token by setting the GITHUB_PAT environment variable -- unfortunately, the `usethis`
#' approach to setting the token will not work at this moment.
#' }
#'
#' \subsection{Specifying `paths`, `options`, `params`}{
#' If `paths`, `options`, and/or `params` are a character string
#' or character vector (or part of an unnamed list element) the string(s)
#' will be interpreted as files to parse. These files should contain R code that
#' specifies *named lists*, where the names are one or more `paths`, `options`,
#' or are module names, each with a named list of parameters for that named module.
#' This last named list for `params` follows the convention used for the `params` argument in
#' `simInit(..., params = )`.
#'
#' These files can use `paths`, `times`, plus any previous list in the sequence of
#' `params` or `options` specified. Any functions that are used must be available,
#'  e.g., prefixed `Require::normPath` if the package has not been loaded (as recommended).
#'
#' If passing a file to `options`, it should **not set** `options()` explicitly;
#' only create named lists. This enables options checking/validating
#' to occur within `setupOptions` and `setupParams`. A simplest case would be a file with this:
#' `opts <- list(reproducible.destinationPath = "~/destPath")`.
#'
#' All named lists will be parsed into their own environment, and then will be
#' sequentially evaluated (i.e., subsequent lists will have access to previous lists),
#' with each named elements setting or replacing the previously named element of the same name,
#' creating a single list. This final list will be assigned to, e.g., `options()` inside `setupOptions`.
#'
#' Because each list is parsed separately, they to not need to be assigned objects;
#' if they are, the object name can be any name, even if similar to another object's name
#' used to built the same argument's (i.e. `paths`, `params`, `options`) final list.
#' Hence, in an file to passed to `options`, instead of incrementing the list as:
#'
#' ```
#' a <- list(optA = 1)
#' b <- append(a, list(optB = 2))
#' c <- append(b, list(optC = 2.5))
#' d <- append(c, list(optD = 3))
#' ```
#'
#' one can do:
#' ```
#' a <- list(optA = 1)
#' a <- list(optB = 2)
#' c <- list(optC = 2.5)
#' list(optD = 3)
#' ```
#'
#' NOTE: only atomics (i.e., character, numeric, etc.), named lists, or either of these
#'   that are protected by 1 level of "if" are parsed. This will not work, therefore,
#'   for other side-effect elements, like authenticating with a cloud service.
#'
#' Several helper functions exist within `SpaDES.project` that may be useful, such
#' as `user(...)`, `machine(...)`
#' }
#'
#' \subsection{Can hard code arguments that may be missing}{
#' To allow for batch submission, a user can specify code `argument = value` even if `value`
#' is missing. This type of specification will not work in normal parsing of arguments,
#' but it is designed to work here. In the next example, `.mode = .mode` can be specified,
#' but if R cannot find `.mode` for the right hand side, it will just skip with no error.
#' Thus a user can source a script with the following line from batch script where `.mode`
#' is specified. When running this line without that batch script specification, then this
#' will assign no value to `.mode`. We include `.nodes` which shows an example of
#' passing a value that does exist. The non-existent `.mode` will be returned in the `out`,
#' but as an unevaluated, captured list element.
#'
#' ```
#' .nodes <- 2
#' out <- setupProject(.mode = .mode,
#'                     .nodes = .nodes,
#'                     options = "inst/options.R"
#'                     )
#' ```
#' }
#'
#' @section Side effects:
#' Setting up a project is the purpose of this function, so it changes the
#' session and writes files, and it does not undo these on exit:
#' \itemize{
#'   \item the working directory is set to `paths$projectPath` (default: the current one);
#'   \item `.libPaths()` is set to `paths$packagePath`, by default a folder under
#'     `tools::R_user_dir(<project name>, "data")`, and the packages the project and its
#'     modules need are installed there;
#'   \item the options given in `options`, and the `spades.*Path` options, are set;
#'   \item the project folders (`modules`, `inputs`, `outputs`, `cache`, ...) are created
#'     under `projectPath` and the modules are downloaded into `modulePath`;
#'   \item if `updateRprofile` is `TRUE` (by default only in an interactive session), a
#'     `.Rprofile` in `projectPath` gets a line that sets `.libPaths()` when R starts there;
#'   \item if `projectPath` is a git repository, its `.gitignore` gets entries for the
#'     modules folder, a project library inside `projectPath`, and R session files.
#' }
#' `options("repos")` is changed only while packages are installed (see `setLinuxBinaryRepo`).
#' [teardownProject()] restores `.libPaths()` and removes the project's folders and library.
#'
#' @return
#' `setupProject` will return a named list with elements `modules`, `paths`, `params`, and `times`.
#' The goal of this list is to contain list elements that can be passed directly
#' to `simInit`.
#'
#' It will also append all elements passed by the user in the `...`.
#' This list  can be passed directly to `SpaDES.core::simInit()` or
#' `SpaDES.core::simInitAndSpades()` using a `do.call()`. See example.
#'
#' NOTE: both `projectPath` and `packagePath` will be omitted in the `paths` list
#' as they are used to set current directory (found with `getwd()`) and `.libPaths()[1]`,
#' but are not accepted by `simInit`. `setupPaths` will still return these two paths as its
#' outputs are not expected to be passed directly to `simInit` (unlike `setupProject` outputs).
#'
#' @importFrom Require extractPkgName
#' @importFrom stats na.omit setNames
#' @inheritParams Require::Require
#' @inheritParams Require::setLibPaths
#' @section Verbosity:
#' `verbose` is passed through to the inner `setup*` helpers. Notably, `verbose >= 2`
#' prints the modules' `reqdPkgs` grouped by module, and `verbose >= 3` additionally
#' prints the `dput()` of the exact package vector passed to `Require::Require` (see
#' [setupPackages()]).
#' @seealso
#' Inner `setup*` helpers (each has its own help page; see [setup_family]
#' for a one-page overview):
#' [setupPaths()], [setupFunctions()], [setupSideEffects()],
#' [setupOptions()], [setupModules()], [setupPackages()],
#' [setupParams()], [setupGitIgnore()], [setupStudyArea()], [setupFiles()].
#' [teardownProject()] reverses `setupProject()` and restores the prior
#' `.libPaths()` (kept on the output as `out$paths$.previousLibPaths`).
#' Also, helpful functions such as [user()], [machine()], [node()].
#' @seealso `vignette("i-getting-started", package = "SpaDES.project")`
#'
#' @examples
#' ## For more examples:
#' vignette("i-getting-started", package = "SpaDES.project")
#'
#' library(SpaDES.project)
#'
#' \dontshow{origDir <- getwd()
#'           origLibPaths <- .libPaths()
#'           origRepos <- getOption("repos")
#'           origOpts <- options()
#'           tmpdir <- Require::tempdir2() # for testing tempdir2 is better}
#' \dontshow{
#' if (is.null(getOption("repos"))) {
#'   options(repos = c(CRAN = "https://cloud.r-project.org"))
#'   }
#'   setwd(tmpdir)
#' }
#'  ## simplest case; just creates folders
#' out <- setupProject(
#'   paths = list(projectPath = ".", packagePath = file.path(tmpdir, "packages"))
#' )
#' ## undo setupProject(): restore .libPaths() and remove the project folders
#' teardownProject(out, origLibPaths)
#' \dontshow{setwd(origDir)
#'           newOpts <- setdiff(names(options()), names(origOpts))
#'           options(setNames(vector("list", length(newOpts)), newOpts))
#'           options(origOpts)}
setupProject <- function(name, paths, modules, packages,
                         times, options, params, sideEffects, functions, config,
                         require = NULL, studyArea = NULL, alreadyRun = NULL,
                         Restart = getOption("SpaDES.project.Restart", FALSE),
                         useGit = getOption("SpaDES.project.useGit", FALSE),
                         setLinuxBinaryRepo = getOption("SpaDES.project.setLinuxBinaryRepo", TRUE),
                         standAlone = getOption("SpaDES.project.standAlone", TRUE),
                         libPaths = NULL,
                         updateRprofile = getOption("SpaDES.project.updateRprofile", interactive()),
                         overwrite = getOption("SpaDES.project.overwrite", FALSE), # envir = environment(),
                         verbose = getOption("Require.verbose", 1L),
                         defaultDots, envir = parent.frame(),
                         dots, ..., studyAreaReporting = NULL) {
  ## studyAreaReporting is after `...` so it can only be given by name: before it, it would take a
  ## positional argument meant for a later formal

  # defaultDotsSUB <- substitute(defaultDots)
  failedBCMissingPackage <- FALSE

  ## open a diagnostic scope for this setupProject invocation; the
  ## evalSUB / evalListElems instrumentation will push records into it, and
  ## `setupDiagReport()` (registered on.exit just below) renders a summary at
  ## the end. See R/diagnostics.R. Strict mode escalates to a final stop().
  .spadesProjectDiagScope <- setupDiagOpen()
  on.exit({
    tryCatch(setupDiagReport(.spadesProjectDiagScope,
                             strict = getOption("SpaDES.project.strict", FALSE),
                             verbose = verbose),
             error = function(e) { setupDiagClose(); stop(e) })
    setupDiagClose()
  }, add = TRUE)

  withCallingHandlers({
    makeUpdateRprofileSticky(updateRprofile)

    assignDefaults(env = environment())

    origGetWd <- getwd()
    if (isTRUE(Restart))
      on.exit(setwd(origGetWd), add = TRUE)

    # envirCur = environment()
    envirCur    <- environment()      # current execution frame of fn
    # caller <- envir     # caller (priority over .GlobalEnv in lookup)

    # cur    <- environment()      # execution frame (contains arguments + locals)
    # caller <- parent.frame()     # calling env (preferred over .GlobalEnv in lookup)

    dotsSUB <- dotsSUBOrig <- as.list(substitute(list(...)))[-1]

    # One resolution scope for the whole call. Its parent is the genuine caller
    # (`envir`, default parent.frame()), so anything the caller defined -- incl.
    # the per-run values a batch worker assigns before source()ing global.R --
    # is visible by name. Everything resolved here (dots, defaultDots the caller
    # did not supply, each formal once evaluated) is published into it as a
    # VALUE, in order, so later arguments see earlier ones exactly as in a
    # script. See R/resolveDots.R.
    callerEnv <- envir
    envir <- new.env(parent = callerEnv)
    publishToScope(envir, envirCur, c("verbose", "useGit", "Restart", "standAlone",
                                      "overwrite", "updateRprofile", "setLinuxBinaryRepo"))

    origArgOrder <- names(tail(sys.calls(), 1)[[1]])
    argsAreInFormals <- logical()
    if (is.null(origArgOrder)) {
      firstNamedArg <- 0
    } else {
      argsAreInFormals <- origArgOrder %in% setdiff(formalArgs(setupProject), argsCanGoAnywhere)
      firstNamedArg <- if (isTRUE(any(argsAreInFormals))) min(which(argsAreInFormals)) else Inf
    }
    # dotsSUB <- dotsSUBOrig <- as.list(substitute(list(...)))[-1]
    if (any(nzchar(names(dotsSUB)) %in% FALSE)) {
      stop("Any non-formal arguments must be named, i.e., the ... must be named")
    }
    dotsLater <- dotsSUB
    defaultDotsSUB <- defaultDotsSUBOrig <- substitute(defaultDots)
    functionsSUB <- functionsSUBOrig <- substitute(functions)
    modulesSUB <- modulesSUBOrig <- substitute(modules) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    paramsSUB <- paramsSUBOrig <- substitute(params) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    optionsSUB <- optionsSUBOrig <- substitute(options) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    pathsSUB <- pathsSUBOrig <- substitute(paths) # must do this in case the user passes e.g., `list(modulePath = paths$projectpath)`
    sideEffectsSUB <- sideEffectsSUBOrig <- substitute(sideEffects)
    libPaths <- libPathsOrig <- substitute(libPaths)

    # defaultDots: bind every entry the caller did not supply, up front, as a
    # value in the scope. Any argument -- a dot, or a formal such as
    # `times = as.list(unlist(.times))` -- then finds it by name.
    if (!missing(defaultDots))
      bindDefaultDots(defaultDotExprs(defaultDotsSUB, function() defaultDots),
                      scope = envir, callerEnv = callerEnv, envirCur = envirCur)
    ## `.rep` reaches params$.globals only when the project declares it (explicit dot or defaultDots)
    repDeclared <- ".rep" %in% c(names(dotsSUB), if (!missing(dots)) names(dots),
                                 if (!missing(defaultDots)) names(defaultDotExprs(defaultDotsSUB, function() defaultDots)))
    if (!missing(dots) && length(dots)) {
      # both, so the restore at the top of a second fullAttempt keeps them
      dotsSUB <- dotsSUBOrig <- append(dots, dotsSUB)
      list2env(dots, envir = envir)
      list2env(dots, envir = envirCur)
    }

    alreadyRunInfo <- NULL
    for (fullAttempt in 1:2) {
      if (fullAttempt == 2) {
        messageVerbose("Starting setupProject again with new packages installed", verbose = verbose)
        Origs <- grep("Orig$", ls(), value = TRUE)
        OrigsSansOrig <- gsub("Orig", "", Origs)
        OrigsSansSUBOrig <- gsub("SUBOrig", "", Origs)
        passed <- c("dots", names(as.list(match.call())[-1]))
        keepers <- OrigsSansSUBOrig %in% passed
        Origs <- Origs[keepers]
        OrigsSansOrig <- OrigsSansOrig[keepers]
        Map(objName = Origs, objNameSUB = OrigsSansOrig, function(objName, objNameSUB) {
          if (!missing(objName))
            assign(objNameSUB,
                   get(objName, envir = envirCur),
                   envir = envirCur)
        })
      }
      # The early batch is every dot written before the first counted formal.
      # Select it by NAME: `origArgOrder` names every argument of the call, while
      # `dotsSUB` holds only the dots, so a positional slice (`1:(firstNamedArg - 2)`)
      # overshot whenever an argsCanGoAnywhere formal -- defaultDots, times, params,
      # studyArea -- sat before the first counted one, and pulled dots written AFTER
      # `paths` into the early batch, ahead of the arguments they reference.
      earlyArgs <- if (is.null(origArgOrder)) character() else
        if (is.infinite(firstNamedArg)) origArgOrder else origArgOrder[seq_len(firstNamedArg - 1)]
      firstSet <- which(names(dotsSUB) %in% earlyArgs)
      if (length(firstSet)) {
        dotsLater <- dotsSUB[-firstSet]
        dotsSUB <- dotsSUB[firstSet]
        dotsSUB <- resolveDots(dotsSUB, scope = envir, envirCur = envirCur)
      }

      if (missing(times)) {
        times <- list(start = 0, end = 1)
        assign("times", times, envir = envir)
      }

      pathsSUB <- checkProjectPath(pathsSUB, name, envir = envirCur, envir2 = envir)
      # publish what is known of `paths` now (projectPath, packagePath), so a formal
      # evaluated before setupPaths() -- the first setupOptions() run -- can reference
      # it in the same environment that sees the caller's variables (#158)
      assign("paths", pathsSUB, envir = envir)
      if (missing(name)) {
        name <- basename(normPath(pathsSUB[["projectPath"]]))
      } else {
        name <- checkNameProjectPathConflict(name, pathsSUB)
      }
      assign("name", name, envir = envir)

      # inProject <- isInProject(name)

      # setupOptions is run twice -- because package startup often changes options

      # This needs to be set to default before running setupOptions as it will unset it there if needed
      base::options("spades.useRequireOverride" = FALSE)
      optsFirst <- setupOptions(name, optionsSUB, pathsSUB, times, overwrite = isTRUE(overwrite),
                                envir = envir, useGit = useGit,
                                updateRprofile = updateRprofile,
                                verbose = verbose - 1)

      if (isTRUE(getOption("SpaDES.project.fast"))) {
        base::options(optionsFast())
        packages <- NULL
        useGit <- FALSE
      }

      paths <- setupPaths(name, pathsSUB, # inProject,
                          standAlone = standAlone, libPaths = libPaths,
                          Restart = Restart,
                          useGit = useGit,
                          updateRprofile = updateRprofile, verbose = verbose) # don't pass envir because paths aren't evaluated yet
      inProject <- isInProject(name, paths[["projectPath"]])
      assign("paths", paths, envir = envir)

      setupRestart(updateRprofile = updateRprofile, paths, name, inProject, useGit = useGit,
                   Restart = Restart, origGetWd, verbose) # This may restart

      # Need to assess if this is a new project locally, but the remote exists
      usingGit <- checkUseGit(useGit)
      gitUserName <- NULL
      if (isTRUE(usingGit)) {
        isLocalGitRepoAlready <- isProjectGitRepo(pathsSUB$projectPath, inProject)
        if (isFALSE(isLocalGitRepoAlready)) {
          gitUserName <- checkGitRemote(useGit = useGit, name = name, paths = pathsSUB, verbose = verbose)
        }
      }

      # this next puts them in this environment, returns NULL
      localsBefore <- ls(envirCur, all.names = TRUE)
      functions <- setupFunctions(functionsSUB, paths = paths, envir = envirCur)
      # ... and into the scope, so dots written after `functions` can call them
      publishToScope(envir, envirCur, setdiff(ls(envirCur, all.names = TRUE), localsBefore))

      alreadyRunSUB <- substitute(alreadyRun)
      if (!is.null(alreadyRunSUB) && is.null(alreadyRunInfo)) {
        alreadyRunVal <- evalSUB(val = alreadyRunSUB, valObjName = "alreadyRun", envir = envirCur, envir2 = envir)
        if (!is.null(alreadyRunVal)) # e.g. `alreadyRun = if (report) <runs>`: NULL is none
          alreadyRunInfo <- .alreadyRunRead(alreadyRunVal, destDir = file.path(paths[["inputPath"]], "alreadyRun"),
                                            verbose = verbose)
        # so later arguments can use the run, e.g. `studyArea = alreadyRun$sim$studyArea`
        assign("alreadyRun", alreadyRunInfo, envir = envir)
      }
      modulePackages <- setupModules(name, paths, modulesSUB, inProject = inProject, useGit = useGit,
                                     gitUserName = gitUserName, updateRprofile = updateRprofile,
                                     overwrite = overwrite, envir = envir, verbose = verbose,
                                     alreadyRun = if (!isTRUE(attr(alreadyRunInfo, "multi"))) alreadyRunInfo)
      modules <- extractModName(names(modulePackages))
      names(modules) <- names(modulePackages)
      ## a module also listed as a child of another in `modules` reaches simInit() via its parent
      desc <- unlist(lapply(modules, .descendantModules, modulePath = paths[["modulePath"]]))
      modules <- modules[!modules %in% desc]

      m <- fileRelPathFromFullGHpath(names(modules))
      if (any(nzchar(m))) {
        nested <- nzchar(m)
        nestedDirs <- file.path(whichModulePath(modules[nested], paths[["modulePath"]]), m[nested])
        paths[["modulePath"]] <- unique(c(paths[["modulePath"]], nestedDirs))
      }
      assign("modules", modules, envir = envir)
      assign("paths", paths, envir = envir)

      if (missing(packages))
        packages <- character()
      assign("packages", packages, envir = envir)

      # if (getOption("spades.useRequire", TRUE)) {
      setupPackages(packages, modulePackages, require = require, paths = paths,
                    setLinuxBinaryRepo = setLinuxBinaryRepo,
                    standAlone = standAlone,
                    libPaths = paths[["packagePath"]], envir = envir, verbose = verbose)
      # } else {

      # messageVerbose(yellow("skipping setupPackages because `options(spades.useRequire = FALSE)`"),
      #                verbose = verbose)
      # }

      # This next is to set the terra tempdir; don't do it in the cases where terra is not used
      # The longer unique(...) commented next is much slower; they are identical results
      # allPkgs <- unique(Require::extractPkgName(c(packages, unname(unlist(modulePackages)))))
      allPkgs <- c(packages, unname(unlist(modulePackages)))
      if (any(grepl("\\<terra\\>", allPkgs)) && requireNamespace("terra", quietly = TRUE)) {
        terra::terraOptions(tempdir = paths$terraPath)
      }
      sideEffectsSUB <- setupSideEffects(name, sideEffectsSUB, paths, times, overwrite = isTRUE(overwrite),
                                         envir = envir, verbose = verbose)

      # 2nd time
      opts <- setupOptions(name, optionsSUB, paths, times, overwrite = isTRUE(overwrite), envir = envir,
                           useGit = useGit, updateRprofile = updateRprofile, verbose = verbose - 1)
      if (!is.null(opts$newOptions))
        opts <- mergeOpts(opts, optsFirst, verbose)

      if (isTRUE(getOption("SpaDES.project.fast"))) {
        message("Using fast options:")
        df <- optionsFast()[!names(optionsFast()) %in% names(opts[["newOptions"]])]
        df <- df[!sapply(df, is.null)]
        if (requireNamespace("reproducible", quietly = TRUE) &&
            requireNamespace("qs2", quietly = TRUE))
          reproducible::messageDF(data.frame(option = names(df), val = unlist(df)))
        else
          print(data.frame(option = names(df), val = unlist(df)))
      }

      options <- opts[["newOptions"]] # put into this environment so parsing can access
      assign("options", options, envir = envir)

      # Run 2nd time after sideEffects & setupOptions -- may not be necessary
      # setupPackages(packages, modulePackages, require = require,
      #               setLinuxBinaryRepo = setLinuxBinaryRepo,
      #               standAlone = standAlone,
      #               libPaths = paths[["packagePath"]], envir = envirCur, verbose = verbose)

      if (!missing(config)) {
        messageWarnStop("`config` is not yet supported by setupProject().")
      }
      if (failedBCMissingPackage %in% FALSE)
        break
    }
    remainingArgs <- origArgOrder[!argsAreInFormals]
    remainingArgs <- remainingArgs[nzchar(remainingArgs)]
    ## a user's .studyAreaExpectsBuffer in `params` sets the buffer: params before studyAreaReporting
    makesStudyArea <- is.null(substitute(studyArea)) &&
      isTRUE(getOption("spades.studyAreaFromReporting", TRUE))
    remainingArgs <- .studyAreaArgOrder(
      remainingArgs, makesStudyArea,
      exprs = c(list(params = if ("params" %in% remainingArgs) paramsSUB,
                     times = if ("times" %in% remainingArgs) substitute(times)), dotsLater))
    # if (missing(paramsSUB))
    #   params <- list()
    for (ar in remainingArgs) {
      if (identical(ar, "params")) {
        params <- setupParams(name, paramsSUB, paths, modules, times, options = opts[["newOptions"]],
                              overwrite = isTRUE(overwrite), envir = envirCur,
                              callingEnv = envir, verbose = verbose, repDeclared = repDeclared)
        assign("params", params, envir = envir)
      } else if (identical(ar, "studyArea")){
        studyAreaSUB <- substitute(studyArea)
        if (!is.null(studyAreaSUB)) {
          dotsSUB$studyArea <- setupStudyArea(studyAreaSUB, paths, envir = envirCur,
                                              callingEnv = envir, verbose = verbose)
          studyArea <- dotsSUB$studyArea
          assign("studyArea", studyArea, envir = envir)
        }
      } else if (identical(ar, "studyAreaReporting")) {
        sarSUB <- substitute(studyAreaReporting)
        if (!is.null(sarSUB)) {
          sar <- setupStudyArea(sarSUB, paths, envir = envirCur, callingEnv = envir, verbose = verbose)
          dotsSUB$studyAreaReporting <- sar
          assign("studyAreaReporting", sar, envir = envir)
          ## a supplied studyArea wins; simInit() checks that it covers the buffered reporting area
          ## options(spades.studyAreaFromReporting = FALSE) turns automatic creation off
          if (makesStudyArea && is.language(sar))
            messageVerbose("studyAreaReporting could not be evaluated, so studyArea was not made ",
                           "from it; see the setupProject diagnostics summary.", verbose = verbose)
          if (makesStudyArea && !is.language(sar)) {
            studyArea <- .studyAreaFromReporting(sar, modules, paths,
                                                 params = if (!missing(params)) params else list())
            dotsSUB$studyArea <- studyArea
            assign("studyArea", studyArea, envir = envir)
          }
        }
      } else if (identical(ar, "times")) {
        timesSUB <- substitute(times) # must do this in case the user passes e.g., `list(fireStart = times$start)`
        if (!missing(timesSUB)) {
          times <- evalSUB(val = timesSUB, envir = envirCur, valObjName = "times", envir2 = envir)
          assign("times", times, envir = envir)
        }
      } else {
        if (length(dotsLater) && (ar %in% names(dotsLater))) {
          # THIS IS THE MAIN EVALUATION LINE FOR EACH OF THE DOTS
          dotsLater[ar] <- resolveDots(dotsLater[ar], scope = envir, envirCur = envirCur)
        }

      }
    }

    if (!missing(params))
      if (identical(params$.globals$.studyAreaName, DEFAULT)) {
        params <- studyAreaName2(
          projectPath = paths$projectPath, params = params,
          studyArea     = if (exists("studyArea",     inherits = FALSE)) studyArea,
          rasterToMatch = if (exists("rasterToMatch", inherits = FALSE)) rasterToMatch
        )
      }

    # `[<-` rather than modifyList: a dot that resolved to NULL is a value and stays
    dotsSUB[names(dotsLater)] <- dotsLater



    # Now this is done with usethis::use_git and usethis::use_github and one more manual
    # setupGitIgnore(paths, gitignore = getOption("SpaDES.project.gitignore", TRUE), verbose)

    # Put Dots in the order they were written; anything not in the call (e.g. an
    # entry of `dots = list(...)`) keeps its place at the end instead of being dropped
    inCall <- na.omit(match(origArgOrder, names(dotsSUB)))
    dotsSUB <- dotsSUB[c(inCall, setdiff(seq_along(dotsSUB), inCall))]

    ## Ceres:  no longer necessary as setupModules now pulls "inner" modules into modulePath
    # anyInnerModules <- unique(fileRelPathFromFullGHpath(names(modules)))

    # if (any(nzchar(anyInnerModules))) {
    #   paths[["modulePath"]] <- unique(c(paths[["modulePath"]], file.path(paths[["modulePath"]], anyInnerModules)))
    # }

    pathsOrig <- paths
    extras <- setdiff(names(paths), spPaths)
    paths <- paths[spPaths]
    attr(paths, "extraPaths") <- pathsOrig[extras]

    out <- dotsSUB
    toAppend <- rev(list("modules", "paths", "params", "times"))
    for (toA in toAppend) {
      # some may be missing, e.g., params
      arg <- try(eval(parse(text = toA)), silent = TRUE)
      if (!is(arg, "try-error")) {
        argToAppend <- list(arg) |> setNames(toA)
        out <- append(argToAppend, out)
      } else {
        # this most likely for 'parameters' supplied instead of `params`
        similar <- grep(paste0(gsub("s$", "", toA), ".*s"), names(out), value = TRUE)
        if (length(similar)) {
          message("Argument '", toA, "' is missing; but the similar, '", similar, "' is provided; is this intended?")
        }

      }
      # append(list(
      #   modules = modules,
      #   paths = paths, # this means we lose the packagePath --> but it is in .libPaths()[1]
      #   # we also lose projectPath --> but this is getwd()
      #   params = params,
      #   times = times), dotsSUB)
    }
    # out <- append(list(
    #   modules = modules,
    #   paths = paths, # this means we lose the packagePath --> but it is in .libPaths()[1]
    #   # we also lose projectPath --> but this is getwd()
    #   params = params,
    #   times = times), dotsSUB)
    if (isTRUE(attr(alreadyRunInfo, "multi")))
      out$alreadyRun <- structure(alreadyRunInfo, multi = NULL)
    else if (!is.null(alreadyRunInfo))
      out$alreadyRun <- c(alreadyRunInfo, list(matched = attr(modulePackages, "alreadyRun")))
    if (!is.null(options)) {
      attr(out, "projectOptions") <- opts$updates
    }
  }
  , message = function(m) {

    if (isTRUE(grepl(.txtSettingUp, m$message))) {
      if (grepl("done", m$message)) {
        m$message <- gsub("(done setting up)(.+)",
                          paste0("\\1", blue("\\2")), m$message)
      } else {
        m$message <- gsub("(setting up)(.+)(\\.\\.\\.)",
                          paste0("\\1", blue("\\2"), yellow("\\3")), m$message)
      }
    }
    messageVerbose(yellow(m$message), verbose = verbose, appendLF = FALSE)
    invokeRestart("muffleMessage")
  }, warning = function(w) {

    if (grepl(.txtNoPackageCalled, w$message)) {
      pkgNotAvail <- gsub(paste0(".+", .txtNoPackageCalled, ".+\u2018(.+)\u2019.*"), "\\1", w$message)
      failedBCMissingPackage <<- TRUE
      messageVerbose("Missing package(s): ", pkgNotAvail, "; restarting setupProject after installing packages")
      invokeRestart("muffleWarning")
    }
    # RStudio's repos = "@CRAN@" hook calls .rs.downloadFile() to refresh
    # CRAN_mirrors.csv; on machines with TLS interception (corporate firewalls)
    # this surfaces a "SSL connect error" warning that's unactionable for the
    # user and unrelated to setupProject's work. Muffle only this exact URL.
    if (grepl("CRAN_mirrors\\.csv", w$message, fixed = FALSE)) {
      invokeRestart("muffleWarning")
    }
  })

  .checkProjectOnSetup(out, verbose = verbose)
  return(out)
}

#' Set up project, module, and scratch paths
#'
#' Resolve, default-fill, and apply the path list used by [setupProject()].
#'
#' @details
#' `setupPaths` will fill in any paths that are not explicitly supplied by the
#' user as a named list. These paths that can be set are:
#' `projectPath`, `packagePath`, `cachePath`, `inputPath`,
#' `modulePath`, `outputPath`, `rasterPath`, `scratchPath`, `terraPath`.
#' These are grouped thematically into three groups of paths:
#' `projectPath` and `packagePath` affect the project, regardless
#' of whether a user uses SpaDES modules. `cachePath`, `inputPath`, `outputPath` and
#' `modulePath` are all used by SpaDES within module contexts. `scratchPath`,
#' `rasterPath` and `terraPath` are all "temporary" or "scratch" directories.
#'
#' @return
#' `setupPaths` returns a list of paths that are created. `projectPath` will be
#' assumed to be the base of other non-temporary and non-R-library paths. This means
#' that all paths that are directly used by `simInit` are assumed to be relative
#' to the `projectPath`. If a user chooses to specify absolute paths, then they will
#' be returned as is. It is also called for its
#' side effect which is to call `setPaths`, with each of these paths as an argument.
#' See table for details. If a user supplies extra paths not useable by `SpaDES.core::simInit`,
#' these will added as an attribute ("extraPaths") to the `paths` element
#' in the returned object. These will still exist directly in the returned list
#' if a user uses `setupPaths` directly, but these will not be returned with
#' `setupProject` because `setupProject` is intended to be used with `SpaDES.core::simInit`.
#' In addition, three paths will be added to this same attribute automatically:
#' `projectPath`, `packagePath`, and `.prevLibPaths` which is the previous value for
#' `.libPaths()` before changing to `packagePath`.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @section Paths:
#'   \tabular{lll}{
#' **Path**     \tab **Default if not supplied by user** \tab Effects \cr
#'                               \tab *Project Level Paths*   \tab \cr
#' `projectPath`\tab `getOption("spades.projectPath")` if set; otherwise,
#'                            if `getwd()` is `name`, then just `getwd`; if not
#'                            `file.path(getwd(), name)`  \tab If current project is not this project
#'                                                             and using `Rstudio`, then the current
#'                                                             project will close and a new project will
#'                                                             open in the same Rstudio session, unless
#'                                                             `Restart = FALSE`\cr
#' `packagePath`\tab `getOption("spades.packagePath",
#'                                file.path(tools::R_user_dir("data"), name, "packages",
#'                                          version$platform, substr(getRversion(), 1, 3)))`
#'                                                    \tab appends this path to `.libPaths(packagePath)`,
#'                                                         unless `standAlone = TRUE`, in which case,
#'                                                         it will set `.libPaths(packagePath,
#'                                                         include.site = FALSE)` to this path \cr
#' ------       \tab -----------                 \tab  -----         \cr
#'              \tab *Module Level Paths*                 \tab \cr
#' `cachePath`  \tab `file.path(projectPath, "cache")` \tab `options(reproducible.cachePath = cachePath)`\cr
#' `inputPath`  \tab `file.path(projectPath, "inputs")` \tab `options(spades.inputPath = inputPath)`\cr
#' `modulePath` \tab `file.path(projectPath, "modules")` \tab `options(spades.inputPath = outputPath)` \cr
#' `outputPath` \tab `file.path(projectPath, "outputs")` \tab `options(spades.inputPath = modulePath)` \cr
#' ------       \tab -----------                 \tab  -----         \cr
#'              \tab *Temporary Paths*                 \tab  \cr
#' `scratchPath`\tab `file.path(tempdir(), name)` \tab \cr
#' `rasterPath` \tab `file.path(scratchPath, "raster")` \tab sets (`rasterOptions(tmpdir = rasterPath)`) \cr
#' `terraPath`  \tab `file.path(scratchPath, "terra")` \tab   sets (`terraOptions(tempdir = terraPath)`)       \cr
#' ------       \tab -----------                 \tab  -----         \cr
#'              \tab *Other Paths*                 \tab  \cr
#' `logPath`    \tab `file.path(outputPath(sim), "log")` \tab sets `options("spades.logPath")` accessible by `logPath(sim)`\cr
#' `tilePath`   \tab Not implemented yet \tab Not implemented yet \cr
#' }
#'
#' @examples
#' \donttest{
#' \dontshow{origDir <- getwd()
#'           origLibPaths <- .libPaths()
#'           origOpts <- options()}
#' prj <- file.path(tempdir(), "setupPathsExample")
#' # setupPaths() sets the working directory, .libPaths() and the path options
#' paths <- setupPaths(paths = list(projectPath = prj,
#'                                  packagePath = file.path(prj, "packages")),
#'                     callingEnv = environment())
#' paths$modulePath
#' getOption("spades.outputPath")
#' \dontshow{setwd(origDir)
#'           .libPaths(origLibPaths)
#'           newOpts <- setdiff(names(options()), names(origOpts))
#'           options(origOpts)
#'           options(setNames(vector("list", length(newOpts)), newOpts))}
#' unlink(prj, recursive = TRUE)
#' }
#'
#' @export
#' @inheritParams setupProject
#' @param inProject A logical. If `TRUE`, then the current directory is
#'  inside the `paths[["projectPath"]]`.
#' @param callingEnv The environment from which the function was called. Defaults to `sys.frame(-2)`
#'   which represents the case where the inner `setup*` functions are called inside
#'   `setupProject`, which was called by a user.
#' @param envir An environment within which to look for objects. If called alone,
#' the function should use its own internal environment. If called from another
#' function, e.g., `setupProject`, then the `envir` should be the internal
#' transient environment of that function.
#' @importFrom Require normPath checkPath
#' @importFrom utils packageVersion
setupPaths <- function(name, paths, inProject, standAlone = TRUE, libPaths = NULL,
                       updateRprofile = getOption("SpaDES.project.updateRprofile", interactive()),
                       Restart = getOption("SpaDES.project.Restart", FALSE),
                       overwrite = FALSE, envir = parent.frame(), callingEnv = sys.frame(-2),
                       useGit = getOption("SpaDES.project.useGit", FALSE),
                       verbose = getOption("Require.verbose", 1L), dots, defaultDots, ...) {

  envirCur <- environment()
  makeUpdateRprofileSticky(updateRprofile)

  dotsSUB <- as.list(substitute(list(...)))[-1]
  dotsSUB <- evalDots(dots, dotsSUB, defaultDots, envir = envir, callingEnv = callingEnv)

  messageVerbose(yellow(paste0(.txtSettingUp, " paths ...")), verbose = verbose, verboseLevel = 0)

  pathsSUB <- substitute(paths) # must do this in case the user passes e.g., `list(modulePath = file.path(paths[["projectPath"]]))`
  pathsSUB <- checkProjectPath(pathsSUB, name, envir, parent.frame())

  paths <- evalSUB(val = pathsSUB, valObjName = "paths", envir = envirCur, envir2 = envir)
  paths <- parseFileLists(paths, paths, overwrite = isTRUE(overwrite),
                          envir = envir, verbose = verbose)

  if (!missing(name))
    name <- checkNameProjectPathConflict(name, paths)

  if (missing(name)) {
    name <- basename(paths[["projectPath"]])
  }
  if (missing(inProject))
    inProject <- isInProject(name, projectPath = paths[["projectPath"]])
  if (is.null(paths[["projectPath"]]))
    stop("Please specify paths[[\"projectPath\"]] as an absolute path")

  if (!is.null(libPaths)) {
    warning("libPaths argument is deprecated. Pass to `paths = list(packagePath = ...)`",
            "; it is being ignored", verbose = verbose)
    libPaths <- NULL
  }
  #if (is.null(libPaths) || is.call(libPaths)) {
  if (is.null(paths[["packagePath"]])) {
    paths[["packagePath"]] <- getOption("spades.packagePath", .libPathDefault(name))
  }

  defaultsSPO <- spadesProjectOptions() # uses projectPath
  if (is.null(paths[["modulePath"]]))
    paths[["modulePath"]] <- basename(defaultsSPO$spades.modulePath) # "modules"

  # One value per element of `paths`: an element may hold several paths (packagePath, modulePath).
  # Flattened, the logical index no longer lined up with the list once any element had two.
  toMakeAbsolute <- vapply(paths, function(p) !any(isAbsolutePath(p)), logical(1)) &
    names(paths) != "projectPath"
  if (isTRUE(any(toMakeAbsolute))) {
    ## Strip a leading "<projectPath>/" as plain text: as a regex, a Windows path
    ## such as D:\temp\2026_... has "\2", a back reference, and errors.
    pp <- paths[["projectPath"]]
    paths[toMakeAbsolute] <- lapply(paths[toMakeAbsolute], function(x) {
      hit <- startsWith(x, paste0(pp, "/")) | startsWith(x, paste0(pp, "\\"))
      x[hit] <- substring(x[hit], nchar(pp) + 2L)
      x
    })
  }
  if (inProject) {
    paths[["projectPath"]] <- normPath(".") # checkPaths will make an absolute
  }
  # on linux, `normPath` doesn't expand if path doesn't exist -- so create first
  paths[["projectPath"]] <- checkPath(paths[["projectPath"]], create = TRUE)
  paths[["projectPath"]] <- normPath(paths[["projectPath"]]) # expands

  if (isTRUE(any(toMakeAbsolute))) {
    paths[toMakeAbsolute] <- lapply(paths[toMakeAbsolute], function(x) file.path(paths[["projectPath"]], x))
  }
  paths <- lapply(paths, checkPath, create = TRUE)

  if (!inProject) {
    setwd(checkPath(paths[["projectPath"]], create = TRUE))
  }

  defaultsSPO <- spadesProjectOptions() # uses projectPath, so need updated
  if (is.null(paths$scratchPath)) {
    paths$scratchPath <- getOption("spades.scratchPath",
                                   defaultsSPO$spades.scratchPath) # file.path(tempdir(), name)
  }
  if (!is.null(paths$scratchPath)) {
    paths <- Require::modifyList2(
      list(scratchPath = file.path(paths$scratchPath),
           rasterPath = file.path(paths$scratchPath, "raster"),
           terraPath = file.path(paths$scratchPath, "terra")
      ),
      paths)

  }

  # Check whether it is in tmpdir --> override if it is
  pathsOverrideIfInTemp(paths, defaultsSPO, override = c("inputPath", "cachePath"))
  # if (!is.null(getOption("reproducible.cachePath"))) {
  #   commonWithTmpdir <- fs::path_common(c(getOption("reproducible.cachePath"), tempdir()))
  #   if (!identical(dirname(commonWithTmpdir), "/") && is.null(paths[["cachePath"]])) {
  #     message("getOption(reproducible.cachePath) was already set to a folder in the tempdir();\n",
  #             "--> Changing this to SpaDES.project default: ", defaultsSPO$reproducible.cachePath)
  #     options("reproducible.cachePath" = defaultsSPO$reproducible.cachePath)
  #   }
  #
  # }

  paths <- Require::modifyList2(
    list(cachePath = getOption("reproducible.cachePath",
                               defaultsSPO$reproducible.cachePath),
         inputPath = getOption("spades.inputPath",
                               defaultsSPO$spades.inputPath),
         outputPath = getOption("spades.outputPath",
                                defaultsSPO$spades.outputPath)
         # list(cachePath = file.path(paths[["projectPath"]], "cache"),
         #      inputPath = file.path(paths[["projectPath"]], "inputs"),
         #      outputPath = file.path(paths[["projectPath"]], "outputs")
    ),
    paths)

  paths <- lapply(paths, normPath)

  # every library given stays, in order (a worker's dev library, then the stable one; see ?devLibrary):
  # setupProject() runs setupPaths() again with the paths returned here
  nLib <- length(paths[["packagePath"]])
  changedLibPaths <- (!identical(normPath(.libPaths()[seq_len(nLib)]), paths[["packagePath"]]) &&
                        (!identical(dirname(normPath(.libPaths()[1])), paths[["packagePath"]])))
  needSetLibPathsNow <- !Restart %in% TRUE || inProject %in% TRUE
  deps <- NULL
  if (isTRUE(changedLibPaths)) {
    # setupSpaDES.ProjectDeps() closes this under hard dependencies
    deps <- c("SpaDES.project", "Require")
    # setupSpaDES.ProjectDeps() copies packages into packagePath: not where nothing may be installed
    # (a worker, whose libraries are a dev library and the stable one; see ?devLibrary)
    needTryInstall <- .useRequire()
    # setupSpaDES.ProjectDeps(paths, verbose = verbose, deps = deps)
    needSetLibPaths <- TRUE
  } else {
    needTryInstall <- FALSE
    needSetLibPaths <- needSetLibPathsNow
  }

  prevLibPaths <- .libPaths()
  if (needSetLibPaths) {
    if (!useGit %in% FALSE) {
      # requireNamespace will find usethis in memory when devtools is used, but it fails because other
      #   deps of usethis are not in the deps of devtools --> can't use `require` b/c CRAN rules
      #   so need to load before changing .libPaths: a new library has neither usethis nor pak,
      #   which Require::pkgDep() needs
      depsUseThis <- Require::pkgDep("usethis")
      depsSimple <- c("usethis", Require::extractPkgName(unname(unlist(depsUseThis))))
      loaded <- sapply(depsSimple, function(pkg) {
        requireNamespace(pkg, quietly = TRUE)
      })
      deps <- unique(c(deps, depsSimple))
    }
    setLPCall <- quote(Require::setLibPaths(paths[["packagePath"]], standAlone = standAlone,
                                            updateRprofile = updateRprofile,
                                            exact = !.useRequire(), verbose = verbose))
    prevLibPaths <- if (verbose < 0) {
      out <- capture.output(type = "message", ret <- eval(setLPCall))
      ret
    } else {
      eval(setLPCall)
    }
    # setLibPaths will post-pend the R version number

    if (needSetLibPathsNow %in% FALSE)
      # updateRprofile = FALSE: this is an in-session reset of .libPaths() ahead
      # of the pending R restart; touching .Rprofile here would (a) re-fire the
      # "There is already a setLibPaths..." message and (b) rewrite a block that
      # the just-completed setLibPaths above already wrote correctly.
      on.exit(Require::setLibPaths(prevLibPaths, updateRprofile = FALSE),
              add = TRUE)
    paths[["packagePath"]] <- .libPaths()[seq_len(nLib)]
    if (isTRUE(needTryInstall))
      setupSpaDES.ProjectDeps(paths, verbose = verbose, deps = deps,
                              prevLibPaths = prevLibPaths)

  }
  if (any(lengths(paths) == 0)) {
    paths[lengths(paths) == 0] <- Map(p = names(paths)[lengths(paths) == 0], function(p) {
      spo <- spadesProjectOptions()
      spo[[grep(p, names(spo))]]
    }
    )
  }
  do.call(setPaths, append(paths[spPaths], list(verbose = verbose)))

  messageVerbose(yellow("  done setting up paths"), verbose = verbose, verboseLevel = 0)

  paths <- paths[order(names(paths))]
  paths[[".previousLibPaths"]] <- prevLibPaths

  pathsOrig <- paths
  extras <- setdiff(names(paths), spPaths)
  attr(paths, "extraPaths") <- paths[extras]

  if (needSetLibPaths) {
    if (!useGit %in% FALSE) {
      if (any(!loaded)) {
        rlout <- readline("usethis package must be installed; install now? (y or n)")
        if (!identical(substr(tolower(rlout), start = 1, stop = 1), "n"))
          Require::Install("usethis")
        else
          stop("Setting `useGit = *something*` requires that usethis be installed. Please install it.")
      }
    }}

  paths
}


#' Source user-supplied helper functions into the project environment
#'
#' Source the functions supplied to [setupProject()] so they are available
#' to subsequent `setup*` steps and to the user's session.
#'
#' @details
#' `setupFunctions` will source the functions supplied, with a parent environment being
#' the internal temporary environment of the `setupProject`, i.e., they will have
#' access to all the objects in the call.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @return
#' `setupFunctions` returns NULL. All functions will be placed in `envir`.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
#' @importFrom data.table data.table
#' @examples
#'
#' \dontshow{origDir <- getwd()
#'           origLibPaths <- .libPaths()
#'           origRepos <- getOption("repos")
#'           origOpts <- options()
#'           tmpdir <- Require::tempdir2() # for testing tempdir2 is better}
#' \dontshow{
#' if (is.null(getOption("repos"))) {
#'   options(repos = c(CRAN = "https://cloud.r-project.org"))
#'   }
#'   setwd(tmpdir)
#' }
#'  ## simplest case; just creates folders
#' out <- setupProject(
#'   paths = list(projectPath = ".", packagePath = file.path(tmpdir, "packages"))
#' )
#' # specifying functions argument, with a local file and a definition here
#' tf <- tempfile(fileext = ".R")
#' fnDefs <- c("fn <- function(x) x\n",
#'             "fn2 <- function(x) x\n",
#'             "fn3 <- function(x) seq_len(x)")
#' cat(text = fnDefs, file = tf)
#' funHere <- function(y) y
#' out <- setupProject(paths = list(projectPath = ".",
#'                                  packagePath = file.path(tmpdir, "packages")),
#'                     functions = list(a = function(x) return(x),
#'                                      tf,
#'                                      funHere = funHere), # have to name it
#'                     # now use the functions when creating objects
#'                     drr = 1,
#'                     b = a(drr),
#'                     q = funHere(22),
#'                     ddd = fn3(b))
#' ## undo setupProject(): restore .libPaths() and remove the project folders
#' teardownProject(out, origLibPaths)
#' \dontshow{setwd(origDir)
#'           newOpts <- setdiff(names(options()), names(origOpts))
#'           options(setNames(vector("list", length(newOpts)), newOpts))
#'           options(origOpts)}
setupFunctions <- function(functions, name, sideEffects, paths, overwrite = FALSE,
                           envir = parent.frame(), callingEnv = sys.frame(-2),
                           verbose = getOption("Require.verbose", 1L),
                           dots, defaultDots, ...) {

  envirCur <- environment()
  dotsSUB <- as.list(substitute(list(...)))[-1]
  dotsSUB <- evalDots(dots, dotsSUB, defaultDots, envir = envir, callingEnv = callingEnv)

  if (!missing(functions)) {
    messageVerbose(yellow(paste0(.txtSettingUp, " functions...")), verbose = verbose, verboseLevel = 0)

    functionsSUB <- substitute(functions) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    functions <- evalSUB(functionsSUB, valObjName = "functions", envir = envir, envir2 = envir)

    functions <- parseFileLists(functions, paths = paths, namedList = TRUE,
                                overwrite = isTRUE(overwrite), envir = envir, verbose = verbose,
                                rCodeFor = "functions")
    isFuns <- vapply(functions, is.function, FUN.VALUE = logical(1))
    if (any(isFuns))
      list2env(functions[isFuns], envir = envir)
    messageVerbose(yellow("  done setting up functions"), verbose = verbose, verboseLevel = 0)
  }

}








#' Run side-effect scripts (e.g., authentication, custom package options)
#'
#' Source the side-effect scripts or expressions supplied to [setupProject()];
#' nothing is returned to the user.
#'
#' @details
#' Most arguments in the family of `setup*` functions are run *sequentially*, even within
#' the argument. Since most arguments take lists, the user can set values at a first
#' value of a list, then use it in calculation of the 2nd value and so on. See
#' examples. This "sequential" evaluation occurs in the `...`, `setupSideEffects`, `setupOptions`,
#' `setupParams` (this does not work for `setupPaths`) can handle sequentially
#' specified values, meaning a user can
#' first create a list of default options, then a list of user-desired options that
#' may or may not replace individual values. This can create hierarchies, *based on
#' order*.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @return
#' `setupSideEffects` is run for its side effects (e.g., web authentication, custom package
#' options that cannot use `base::options`), with deliberately nothing returned to user.
#' This, like other parts of this function, attempts to prevent unwanted outcomes
#' that occur when a user uses e.g., `source` without being very careful about
#' what and where the objects are sourced to.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
#' @importFrom data.table data.table
setupSideEffects <- function(name, sideEffects, paths, times, overwrite = FALSE,
                             envir = parent.frame(), callingEnv = sys.frame(-2), verbose = getOption("Require.verbose", 1L),
                             dots, defaultDots, ...) {
  callerFrame <- parent.frame()

  envirCur <- environment()
  dotsSUB <- as.list(substitute(list(...)))[-1]
  dotsSUB <- evalDots(dots, dotsSUB, defaultDots, envir = envir, callingEnv = callingEnv)

  if (!missing(sideEffects)) {
    messageVerbose(yellow(paste0(.txtSettingUp, " sideEffects...")), verbose = verbose, verboseLevel = 0)

    #
    sideEffectsSUB <- substitute(sideEffects) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    sideEffectsSUB <- .derefSymbolInCaller(sideEffectsSUB, callerFrame)
    sideEffects <- evalSUB(sideEffectsSUB, valObjName = "sideEffects", envir = envirCur, envir2 = envir)

    # if (!is.character(sideEffects)) { # this is because I wrote this second;
    #   tf <- tempfile()
    #   writeLines(format(sideEffects[-1]), con = tf)
    #   sideEffects <- tf
    # }

    # parseFileLists needs paths, so must do this
    pathsSUB <- substitute(paths) # must do this in case the user passes e.g., `list(modulePath = paths$projectpath)`
    pathsSUB <- checkProjectPath(pathsSUB, name, envir = envirCur, envir2 = envir)
    paths <- setupPaths(paths = pathsSUB, # defaultDots = defaultDots,
                        verbose = verbose - 2)

    sideEffects <- parseFileLists(sideEffects, paths, namedList = FALSE,
                                  overwrite = isTRUE(overwrite), envir = envir, verbose = verbose - 1,
                                  rCodeFor = "sideEffects")
    messageVerbose(yellow("  done setting up sideEffects"), verbose = verbose, verboseLevel = 0)
  }

}


#' Apply (and stage) project options
#'
#' Set the `options()` supplied to [setupProject()] and record the prior values
#' so they can be restored.
#'
#' @details
#' `setupOptions` can handle sequentially specified values, meaning a user can
#' first create a list of default options, then a list of user-desired options that
#' may or may not replace individual values. Thus final values will be based on the
#' order that they are provided.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @return
#' `setupOptions` is run for its side effects, namely, changes to the `options()`. The
#'   list of modified options will be added as an attribute (`attr(out, "projectOptions")`),
#'   e.g., so they can be "unset" by user later.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
#' @importFrom data.table data.table
setupOptions <- function(name, options, paths, times, overwrite = FALSE,
                         envir = parent.frame(), callingEnv = sys.frame(-2),
                         verbose = getOption("Require.verbose", 1L), dots, defaultDots,
                         useGit = getOption("SpaDES.project.useGit", FALSE),
                         updateRprofile = getOption("SpaDES.project.updateRprofile", interactive()),
                         ...) {
  callerFrame <- parent.frame()

  makeUpdateRprofileSticky(updateRprofile)

  dotsSUB <- as.list(substitute(list(...)))[-1]
  dotsSUB <- evalDots(dots, dotsSUB, defaultDots, envir = envir, callingEnv = callingEnv)

  newValuesComplete <- oldValuesComplete <- NULL
  updates <- NULL
  if (!missing(options)) {

    messageVerbose(yellow(paste0(.txtSettingUp, " options...")), verbose = verbose, verboseLevel = 0)

    preOptions <- base::options() # need prefix or else greedy evaluation occurs on the `options()` as if it is the arg

    optionsSUB <- substitute(options) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    envirCur <- environment()
    optionsSUB <- .derefSymbolInCaller(optionsSUB, callerFrame)
    options <- evalSUB(optionsSUB, valObjName = "options", envir = envirCur, envir2 = envir)
    # post check
    # if (isTRUE(try(any(grepl("^options$", eval(optionsSUB, envir = envir)[[1]])), silent = TRUE))) {
    #   warning("It looks like the options argument is passed options(...); please use list(...)")
    # }

    if (missing(paths)) {
      pathsSUB <- substitute(paths) # must do this in case the user passes e.g., `list(modulePath = paths$projectpath)`
      pathsSUB <- checkProjectPath(pathsSUB, name, envir = envirCur, envir2 = envir)
      paths <- setupPaths(paths = pathsSUB, defaultDots = defaultDots,
                          updateRprofile = updateRprofile,
                          useGit = useGit, verbose = verbose - 2)#, inProject = TRUE, standAlone = TRUE, libPaths,
    }

    options <- parseFileLists(options, paths, overwrite = isTRUE(overwrite),
                              envir = envir, verbose = verbose, rCodeFor = "options")

    postOptions <- base::options()
    newValues <- oldValues <- list()
    if (length(options)) {
      unnamedOptions <- names(options) %in% ""
      if (any(unnamedOptions)) {
        options <- options[!unnamedOptions]
      }
      if (anyDuplicated(names(options)))
        options <- options[!duplicated(names(options), fromLast = TRUE)] # a name given twice: the later one wins
      newValuesComplete <- options
      oldValuesComplete <- Map(nam = names(options), function(nam) NULL)
      oldValuesComplete[names(options)] <- preOptions[names(options)]
      whNULL <- which(lengths(oldValuesComplete) == 0)
      names(oldValuesComplete[unname(whNULL)]) <- names(options)[whNULL]
      newValues <- setdiffNamed(options, preOptions)
      oldValues <- base::options(newValues)
      if (length(newValues)) {
        messageVerbose("The following options have been changed", verbose = verbose)
        updates <- data.table::data.table(optionName = names(newValues), newValue = newValues,
                                          oldValue = oldValues)
        messageDF(updates, verbose = verbose)
      }
    }
    messageVerbose(yellow("  done setting up options"), verbose = verbose, verboseLevel = 0)
  }

  if (isTRUE(getOption("spades.useRequireOverride"))) {
    messageVerbose("Package request is identical to a previous request, setting `options(spades.useRequire = FALSE)`",
                   verbose = verbose)
    base::options(spades.useRequire = FALSE)
  }

  return(invisible(list(newOptions = newValuesComplete, oldOptions = oldValuesComplete, updates = updates)))
}

isUnevaluatedList <- function(p) any( {
  if (!(length(p) == 1 && is.name(p))) { # this is "just" an object name
    if (grepl("^if$|^<-$", p[[1]])[1]) {
      if (grepl("^\\{$", p[[3]][[1]])[1]) {
        grepl("^list$", p[[3]][[2]][[1]])
      } else {
        grepl("^list$", p[[3]][[1]])[1] || is.atomic(p[[3]])[1]
      }
    } else {
      grepl("^list$", p[[1]])[1]
    }
  } else {
    FALSE
  }
}
)

#' @importFrom tools file_ext
#' @importFrom utils modifyList tail
parseListsSequentially <- function(files, parsed, curly, namedList = TRUE, envir = parent.frame(),
                                   verbose = getOption("Require.verbose")) {
  envs <- list(envir) # means

  if (!missing(curly)) {
    obj2 <- deparse(curly)
    obj <- obj2[-c(1, length(obj2))]
    parsed <- parse(text = obj)
  }
  if (!missing(parsed)) {
    envs2 <- parseExpressionSequentially(parsed, envs, namedList, verbose)

    # check for functions -- functions aren't in lists, but they behave a bit like lists internally
    isFuns <- any(vapply(envs2, FUN.VALUE = logical(1), function(env) {
      any(vapply(mget(ls(env), envir = env), is.function, FUN.VALUE = logical(1)))
    }))

    if (isTRUE(namedList) && !isFuns) {
      os <- parseEnvsWithNamedListsSequentially(envs2)
    } else {
      os <- as.list(tail(envs2, 1)[[1]])
    }
  } else {
    llOuter <- lapply(files, function(optFiles) {
      os <- optFiles # default -- in case the file doesn't exist
      if (isTRUE(tolower(tools::file_ext(optFiles)) %in% c("txt", "r")) && file.exists(optFiles)) {
        pp <- parse(optFiles)
        os <- parseListsSequentially(parsed = pp, namedList = namedList, envir = envir,
                                     verbose = verbose)
      }
      os
    })

    # basically, the optFiles may not be a namedList, but the objects in the file may be
    #   need reassess
    hasName <- lapply(llOuter, function(x) !is.null(names(x)))
    if (all(unlist(hasName))) namedList <- TRUE
    if (isTRUE(namedList)) {
      llOuter <- Filter(is.list, llOuter)
      os <- if (length(llOuter) > 1) Reduce(modifyList, llOuter)
            else if (length(llOuter) == 1) llOuter[[1]]
            else list()
    } else
      os <- tail(llOuter, 1)[[1]][[1]]
  }

  os
}

evalListElems <- function(l, envir, verbose = getOption("Require.verbose", 1L)) {

  # need to deal with `if`. If we break it apart, then we fail to evaluate the if part
  # Also, every "normal" object e.g., mode <- "development"
  warns <- list()
  withCallingHandlers(l2 <- try(eval(l, envir), silent = TRUE),
                      warning = function(w) {
                        warns <<- w
                      })
  ## stash the original so we can tell at the end whether the element-wise
  ## fallback below actually recovered (changed `l`) or just gave up
  setupDiagOrigL <- l
  setupDiagInitialError <- NULL
  if (is(l2, "try-error")) {
    setupDiagInitialError <- l2
    mess <- gsub("Error in eval\\(l, envir\\) : ", "", as.character(l2))
    mess <- gsub("\\n", "", as.character(mess))
    messageVerbose(mess, verbose = verbose)
    if (length(warns))
      messageVerbose("  (warning: ", warns$m, ")", verbose = verbose)

    isList <- FALSE
    isAssignedList <- FALSE
    if (length(l) == 3) {# can be list(...) or obj <- list(...)
      if (length(l[[3]]) > 1) {
        if (identical(l[[3]][[1]], quote(list))) {
          isList <- TRUE
          # if (identical(l[[2]][[1]], quote("<-")))
          if (!is(l, "if"))
            isAssignedList <- TRUE
          origL <- l
        }
      }
    } else {
      if (length(l) > 1)
        if (identical(l[[1]], quote(list))) isList <- TRUE
    }
    if (isList) {
      lList <- as.list(l)
      calls <- mapply(m = lList, function(m) inherits(m, "call")) # actual calls `times$start`
      names <- mapply(m = lList, function(m) inherits(m, "name")) # just objects `mode`
      namesNoList <- names[-1]
      if (any(namesNoList) && !isAssignedList) { # the -1 removes "list"
        whNames <- which(names)[-1]
        whNotNames <- which(!names)
        elems <- lList[whNames] # remove "list"
        out <- Map(l3 = elems, function(l3) {
          out <- evalListElems(l3, envir = envir, verbose = verbose)
        })
        lList[whNames] <- out
      }

      if (any(calls)) {
        whCalls <- which(calls)
        whNotCalls <- which(!calls)
        goInList <- length(whCalls) == 1

        if (isTRUE(goInList))
          elems <- lList[[whCalls]]
        else
          elems <- lList[whCalls]
        out <- mapply(l3 = elems, function(l3) {
          out <- evalListElems(l3, envir = envir, verbose = verbose)
        })

        if (isTRUE(goInList)) {
          lList <- out
        } else {
          lList[whCalls] <- out
        }

        l <- lList[-1] # remove "list"

      }
    }
    if (isAssignedList) {
      assign(as.character(parse(text = origL[[2]])), l, envir = envir)
    }

  } else {
    l <- l2
  }
  ## Report the final outcome to the diagnostic scope (if one is open). Only
  ## push when the element-wise retry did NOT change `l` -- if it changed,
  ## recovery resolved the value and there's nothing tolerated to surface.
  ## The case that motivated this (pkgload::load_all() failing on a parse
  ## error) leaves `l` identical to `setupDiagOrigL` and gets recorded.
  if (!is.null(setupDiagInitialError) && identical(l, setupDiagOrigL)) {
    setupDiagRecord(expr = setupDiagOrigL,
                    error = setupDiagInitialError,
                    warnings = warns)
  } else if (length(warns) && is.null(setupDiagInitialError)) {
    setupDiagRecord(expr = setupDiagOrigL, warnings = warns)
  }
  l
}

#' Download (or git clone) SpaDES modules into the project's `modulePath`
#'
#' Materialise the modules requested in [setupProject()] beneath
#' `paths[["modulePath"]]`, optionally as git submodules.
#'
#' @details
#' `setupModules` will download all modules do not yet exist locally. The current
#' test for "exists locally" is simply whether the directory exists. If a user
#' wants to update the module, `overwrite = TRUE` must be set, or else the user can
#' remove the folder manually.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @return
#' `setupModules` is run for its side effects, i.e., downloads modules and puts them
#' into the `paths[["modulePath"]]`. It will return a named list, where the names are the
#' full module names and the list elemen.ts are the R packages that the module
#' depends on (`reqsPkgs`)
#'
#' @param gitUserName The GitHub account name. Used with git clone git@github.com:*gitHuserName*/name
#' @param alreadyRun `NULL` (default), or the run already done that [setupProject()] read for
#'   its own `alreadyRun` argument: `list(run = <ledger row>, modules = data.frame(module,
#'   version), parents = <optional list of each parent module's children>)`. The `modules` it
#'   ran (by name), and parents all of whose descendants it ran, are not fetched and have no
#'   entry in the result, which then has an attribute `"alreadyRun"` naming them. A parent
#'   not held locally is judged from `parents` (the run's record, kept by
#'   `SpaDES.core::simInit()` in `sim$._modulesGiven`) when it names that parent, else from
#'   its .R file fetched from GitHub.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
#' @importFrom tools file_ext
setupModules <- function(name, paths, modules, inProject, useGit = getOption("SpaDES.project.useGit", FALSE),
                         overwrite = FALSE, envir = parent.frame(), callingEnv = sys.frame(-2),
                         gitUserName,
                         verbose = getOption("Require.verbose", 1L), dots, defaultDots,
                         updateRprofile = getOption("SpaDES.project.updateRprofile", interactive()),
                         alreadyRun = NULL, ...) {
  callerFrame <- parent.frame()

  envirCur <- environment()
  makeUpdateRprofileSticky(updateRprofile)

  dotsSUB <- as.list(substitute(list(...)))[-1]
  dotsSUB <- evalDots(dots, dotsSUB, defaultDots, envir = envir, callingEnv = callingEnv)

  alreadyRunMods <- character()
  if (missing(modules)) {
    modulesOrig <- character()
    packages <- list()
  } else {
    if (missing(paths)) {
      pathsSUB <- substitute(paths) # must do this in case the user passes e.g., `list(modulePath = paths$projectpath)`
      pathsSUB <- checkProjectPath(pathsSUB, name, envir = envirCur, envir2 = envir)
      paths <- setupPaths(paths = pathsSUB, updateRprofile = updateRprofile, useGit = useGit,
                          defaultDots = defaultDots)#, inProject = TRUE, standAlone = TRUE, libPaths,
    }
    if (missing(inProject))
      inProject <- isInProject(name, projectPath = paths[["projectPath"]])

    messageVerbose(yellow(paste0(.txtSettingUp, " modules...")), verbose = verbose, verboseLevel = 0)

    modulesSUB <- substitute(modules) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    modulesSUB <- .derefSymbolInCaller(modulesSUB, callerFrame)
    modules <- evalSUB(val = modulesSUB, valObjName = "modules", envir = envirCur, envir2 = envir)
    if(!is(modules, "character")) {
      stop("'modules' must be a character vector.")
    }
    modules <- convertHTTPsToGH(modules)
    exts <- tools::file_ext(modules)
    isRepo <- nzchar(exts) & exts %in% "R"

    if (any(isRepo)) {
      messageVerbose("modules arg supplied as file(s); parsing ... ", verbose = verbose)
      modules <- parseFileLists(modules, paths, namedList = FALSE, overwrite = isTRUE(overwrite),
                                envir = envir, verbose = verbose)
    }
    modules <- .escapeSlashBranches(modules, modulePath = paths[["modulePath"]]) # `@feature/x` -> `@feature%2Fx`

    if (!is.null(alreadyRun)) {
      each <- lapply(unname(modules), .alreadyRunKeep, ran = alreadyRun$modules$module,
                     modulePath = paths[["modulePath"]], parents = alreadyRun$parents,
                     rerun = alreadyRun$rerun, scratch = file.path(tempdir(), "alreadyRunParents"))
      alreadyRunMods <- unlist(lapply(each, `[[`, "skipped"))
      modules <- unique(unlist(lapply(each, `[[`, "keep")))
      messageVerbose("From the run already done, ", alreadyRun$run$runName, " (not fetched, packages not installed): ",
                     paste(extractModName(alreadyRunMods), collapse = ", "), "; fetched: ",
                     if (length(modules)) paste(extractModName(modules), collapse = ", ") else "none",
                     verbose = verbose)
    }

    anyfailed <- character()

    modulesOrig <- modules
    m <- fileRelPathFromFullGHpath(modulesOrig)
    modulesOrigPkgName <- extractPkgName(modulesOrig)
    modulesOrigNestedName <- extractModName(modulesOrig)
    ## check that we keep only the modules needed
    # This also flattens them if they were nested modules
    modPath <- whichModulePath(modulesOrigNestedName, paths$modulePath)
    actualModPaths <- normPath(file.path(modPath, m, modulesOrigNestedName))
    wantedModPath <- normPath(file.path(modPath, modulesOrigNestedName))
    isNested <- which(!actualModPaths %in% wantedModPath)

    if (useGit %in% FALSE) {
      offlineMode <- getOption("Require.offlineMode")
      if (isTRUE(offlineMode)) {
        opt <- base::options(Require.offlineMode = FALSE)
        on.exit(try(base::options(opt), silent = TRUE))
      }
      out <- getModule(modules, paths[["modulePath"]], overwrite = overwrite, verbose = verbose)
      if (isTRUE(offlineMode))
        base::options(opt)
      ## a module missing from a repository that did download: a git clone would not help
      anyfailed <- setdiff(out$failed, out$notInRepository)
      modules <- anyfailed
    }

    isGH <- isGitHub(modules) & grepl("@", modules) # the default isGitHub allows no branch
    anyFailedGH <- intersect(anyfailed, modules[isGH])

    usingGit <- checkUseGit(useGit)

    if (usingGit || ( length(anyFailedGH) ) ) {

      isLocalGitRepoAlready <- isProjectGitRepo(paths[["projectPath"]], inProject)
      origDir <- getwd()
      on.exit({
        setwd(origDir)
      }
      )

      # This will create a new Git Repo at the top level - this may be moot because
      #    usethis::create_project and usethis::useGit are in setupRestart; so already
      #    done
      if (isLocalGitRepoAlready %in% FALSE && is.character(useGit)) {
        dir1 <- dir(".", all.files = TRUE)
        onlyFiles <- dir1[!dir.exists(dir1)]
        if (length(onlyFiles) == 0) {
          file.create("README.md")
          dir1 <- dir(".", all.files = TRUE)
          onlyFiles <- dir1[!dir.exists(dir1)]
        }
        theFiles <- paste(onlyFiles, collapse = " ")
        if (nzchar(Sys.which("git")) && !requireNamespace("gert")) {
          system(paste("git add ", theFiles))
        } else {
          gert::git_add(theFiles)
        }


        ignoreAFolder(gitIgnoreFile = ".gitIgnore", paths$cachePath, paths[["projectPath"]])
        ignoreAFolder(gitIgnoreFile = ".gitIgnore", paths$inputPath, paths[["projectPath"]])

        if (nzchar(Sys.which("git")) && !requireNamespace("gert")) {
          system(paste("git commit -a -m \"first commit\""))
        } else {
          gert::git_commit_all(message = "first commit")
        }
        if (nzchar(Sys.which("git"))) {
          # Only offer to edit the global git identity when it is actually
          # missing. Prompting unconditionally is a footgun: in a no-terminal
          # front-end (RStudio Server, embedded R) answering "Y" launches an
          # editor via `git config --global --edit` that can never be answered
          # and hangs the session, and there is nothing to edit once user.name /
          # user.email are configured.
          gitconf <- try(gert::git_config(), silent = TRUE)
          needsGitIdentity <- is(gitconf, "try-error")
          if (!needsGitIdentity) {
            un <- gitconf$value[gitconf$name %in% "user.name"]
            em <- gitconf$value[gitconf$name %in% "user.email"]
            needsGitIdentity <- !any(nzchar(un)) || !any(nzchar(em))
          }
          if (needsGitIdentity) {
            rl <- readline("Global git user.name/user.email not set. Edit ~/.gitconfig now ? (Y or N): ")
            if (startsWith(tolower(rl), "y") ) {
              system(paste0("git config --global --edit "))

              rl <- readline("Need to amend this commit to use this new user ? (Y or N): ")
              if (startsWith(tolower(rl), "y") ) {
                system(paste0("git commit --amend --reset-author"))
              }
            }
          }
          system("git branch -M main")
          # rl <- readline("Type remote ssh url after git@github.com:")
          addOrigin <- paste0('git remote add origin git@github.com:', gitUserName,'/', name ,'.git')
          system(addOrigin)
          # system(paste0("git remote add origin git@github.com:", rl))
          system("git push -u origin main")
          isLocalGitRepoAlready <- TRUE
        } else {
          stop("Setting up a new repository is unlikely to work; ", .messages$pleaseInstall())
          # need to mirror the code above
          gert::git_config_global_set()
        }

      }

      ## clone, or add as a submodule, each repository in `mods`; returns, as getModule()'s
      ## fetchers do, the specs whose module folder is now there
      gitFetch <- function(mods, ...) {
        gitSplit <- splitGitRepo(mods)
        # `Require::invertList()` is first-wins for duplicate keys: when two
        # `modules` entries share a repo name (e.g. one pulled in via a
        # module's `.depend`, the other an explicit user override), the
        # FIRST entry's `acct` / `br` / etc. silently overwrite both output
        # slots and the override is lost.  Dedup BEFORE invertList, taking
        # the LAST occurrence per repo name -- standard "later writes win"
        # semantics so a user's explicit spec at the end of `modules`
        # overrides an earlier dependency-driven default.
        gitSplit <- .dedupGitSplitLastWins(gitSplit, mods, verbose)
        gitSplit <-try(Require::invertList(gitSplit), silent = TRUE)
        if (is(gitSplit, "try-error"))
          stop("Did you specify the modules correctly? Is this correct:\n",
               paste(mods, collapse = "\n"))

        gitSplit <- unique(gitSplit) # there could be several modules within the same repository; only clone once
        notPulled <- character()
        mapply(split = gitSplit, i = seq_along(gitSplit), function(split, i) {
          modPath <- file.path(split$acct, split$repo)
          # the modulePath already holding this repo, else the first one
          repoModulePath <- whichModulePath(split$repo, paths[["modulePath"]])
          localPath <- file.path(repoModulePath, split$repo)
          localPathRelative <- file.path(basename(repoModulePath), basename(modPath))
          dotGit <- file.path(localPath, ".git")

          reportBranch <- TRUE
          # an existing clone, not one made below; a half-made one (no commit) is not
          wasClone <- .isUsableClone(localPath)

          for(attempt in 1:2) {
            dirExistsButNotGit <- dir.exists(localPath) && !.isUsableClone(localPath)
            if (!dir.exists(localPath) || dirExistsButNotGit) {

              prev <- setwd(repoModulePath)
              # a submodule path is relative to the project's git root; a clone's
              # is relative to the working directory, i.e., `repoModulePath`
              if (isTRUE(isLocalGitRepoAlready)) {
                cloneOrSubmodule <- gert::git_submodule_add
                clonePath <- localPathRelative
              } else {
                cloneOrSubmodule <- gert::git_clone
                clonePath <- split$repo
              }
              if (dirExistsButNotGit &&
                  length(setdiff(dir(localPath, all.files = TRUE, no.. = TRUE), ".git"))) {
                dirExistsButNotAGitFolder(paths[["projectPath"]], modPath, localPath, localPathRelative)
              } else {
                # nothing of the user's here: what an interrupted clone left, if anything
                .removeCloneRemnants(paths[["projectPath"]], localPath, localPathRelative)
              }

              messageVerbose("Cloning ", split$acct, "/", split$repo, "@", split$br,
                             " (", i, " of ", length(gitSplit), ") into ", localPath,
                             verbose = verbose)
              out <- try(cloneOrSubmodule(.gh_url(split$acct, split$repo),
                                      path = clonePath))
              if (is(out, "try-error") || !.isUsableClone(localPath)) {
                # without this, the checkout below ran in an empty folder, i.e., in the project
                .removeCloneRemnants(paths[["projectPath"]], localPath, localPathRelative)
                stop("Could not clone ", split$acct, "/", split$repo, "@", split$br, " into ",
                     localPath, if (is(out, "try-error")) paste0(": ", conditionMessage(attr(out, "condition"))),
                     "\nRun again to retry.", call. = FALSE)
              }
              checkPath(localPath, create = TRUE)
              setwd(localPath)
              .checkoutRef(split$br)
              curBr <- gert::git_branch()
              setUpstreamWithTry(split, curBr)
              break

            } else {

              if (file.exists(dotGit)) {
                messageVerbose("module exists at ", localPath, "; not cloning", verbose = verbose)
              } else {
                setwd(dirname(repoModulePath))
                submod <- localPathRelative
                gsi <- try(gert::git_submodule_init(submod))#)
                if (is(gsi, "try-error")) {
                  if (dirExistsButNotGit) {
                    dirExistsButNotAGitFolder(paths[["projectPath"]], modPath, localPath, localPathRelative)
                  }
                  next
                }

                out <- try(gert::git_submodule_fetch(submodule = submod))
                if (is(out, 'try-error')) {
                  if (nzchar(Sys.which("git"))) {
                    cmd <- paste0("git submodule update --recursive")
                    system(cmd)
                  } else {
                    stop("This setup requires git; ", .messages$pleaseInstall())
                  }
                }

              }
              break
            }
          }

          prev <- setwd(localPath)
          curBr <- gert::git_branch()
          split <- .updateModuleClone(split, curBr, modSpec = .specOfRepo(mods, split$repo),
                                      verbose = verbose)
          if (wasClone && isTRUE(attr(split, "notPulled")))
            notPulled <<- c(notPulled, paste0(split$acct, "/", split$repo, "@", split$br))

          if (reportBranch)
            messageVerbose("\b ... on ", split$br, " branch")
        })
        setwd(origDir)
        if (length(notPulled))
          message(.messages$notPulled(notPulled))
        modName <- extractModName(mods)
        here <- dir.exists(file.path(whichModulePath(modName, paths[["modulePath"]]),
                                     fileRelPathFromFullGHpath(mods), modName))
        list(success = mods[here], failed = mods[!here])
      }
      fetched <- gitFetch(modules)
      ## a parent's children (and theirs), as getModule() finds them, fetched the same way
      .getChildModules(fetched$success, explicit = modules, modulePath = paths[["modulePath"]],
                       overwrite = overwrite, verbose = verbose, fetch = gitFetch)
      setwd(origDir)

      curBr <- gert::git_branch()
      split <- setUpstreamWithTry(list(br = curBr), curBr)

      try(gert::git_pull(), silent = TRUE)
    }
    if (is.character(useGit) && isLocalGitRepoAlready %in% FALSE) {

      if (nzchar(Sys.which("git"))) {
        res1 <- system(paste("git remote add", name, useGit), intern = TRUE)
        res2 <- system(paste("git push", name), intern = TRUE)
      } else {
        stop(.messages$pleaseInstall())
      }
      if (grepl("error|fatal", res1))
        stop("git push failed; perhaps no rights to push; perhaps open a Git GUI to complete this step")

    }

    ## neither getModule() nor the git fallback found these (#182); stop once the others are in place
    notFound <- !dir.exists(Require::trimVersionNumber(actualModPaths)) &
      !dir.exists(Require::trimVersionNumber(wantedModPath))
    isNested <- setdiff(isNested, which(notFound))

    # Need full path
    m <- fileRelPathFromFullGHpath(modulesOrig)
    # m <- gsub("@[[:alnum:]_-]+$", "", modulesOrig)
    # m <- gsub("@[[:alnum:]_]+/", "/", m)
    # m <- lapply(strsplit(m, "/"), function(r) r[-c(1, length(r))])
    # m <- vapply(m, paste, collapse = "/", FUN.VALUE = character(1))

    # Must try both `m` and original `modulePath` if they were flatteend
    modulePackages <- Map(mo = modulesOrigNestedName, di = m,
                          MoreArgs = list(modulePath = paths$modulePath), function(di, mo, modulePath) {
                            modPathLocal <- whichModulePath(mo, c(file.path(modulePath, di), modulePath))

                            modulePackages <-
                              unlist(packagesInModules(modulePath = modPathLocal,
                                                       modules = mo), use.names = FALSE)
                            ## a parent's children are not in `modules`; their packages go with it
                            kids <- .descendantModules(mo, modulePath)
                            kidPackages <- lapply(kids, function(kid)
                              packagesInModules(modulePath = whichModulePath(kid, modulePath),
                                                modules = kid))
                            c(modulePackages, unlist(kidPackages, use.names = FALSE))})
    # modulePackages <- packagesInModules(modulePath = file.path(paths[["modulePath"]], dirname(m)),
    #                                     modules = modulesOrigNestedName)
    packages <- modulePackages[modulesOrigNestedName]

    if (length(isNested) ) {
      notUsingGit <- isTRUE(useGit %in% FALSE)
      if (notUsingGit) {
        copyOrHardLink <- file.copy
        args <- list(recursive = TRUE, overwrite = overwrite)
      }  else {
        messageVerbose("useGit is '", useGit, "'; creating hardlinks of module files; ",
                       "\nso there will appear to be two copies of the modules. They are the same files:",
                       verbose = verbose)
        common <- paste0(fs::path_common(c(actualModPaths, wantedModPath)), "/")
        gsub(common, "", actualModPaths)
        df <- data.frame(repoPath = gsub(common, "", actualModPaths), linked = "<-->", flatPath = gsub(common, "", wantedModPath))
        messageDF(df[isNested, ], verbose = verbose)
        copyOrHardLink <- file.link
        args <- list()
      }

      ## subset to nest modules
      actualModPaths2 <- actualModPaths[isNested]
      wantedModPath2 <- wantedModPath[isNested]
      modulesOrigNestedName2 <- modulesOrigNestedName[isNested]
      modulesOrigPkgName2 <- modulesOrigPkgName[isNested]
      modPath2 <- modPath[isNested]

      moduleSuperFolder <- unique(normPath(file.path(modPath2, modulesOrigPkgName2)))

      ## modules were probably nested in a GH repo
      actualModFiles <- sapply(actualModPaths2, list.files, recursive = TRUE, all.files = TRUE, full.names = TRUE, USE.NAMES = FALSE) |>
        unlist()
      newModFiles <- actualModFiles
      for (i in seq_along(actualModPaths2)) {
        newModFiles <- sub(dirname(actualModPaths2[i]), modPath2[i], newModFiles)
      }

      invisible(sapply(unique(dirname(newModFiles)), dir.create, recursive = TRUE, showWarnings = FALSE))
      out <- suppressWarnings(do.call(copyOrHardLink, append(list(actualModFiles, newModFiles), args)))
      # out <- suppressWarnings(copyOrHardLink(actualModFiles, newModFiles))

      if (notUsingGit) {
        if (all(file.exists(newModFiles)) & all(dir.exists(wantedModPath2))) {
          ## keep a repository folder that is itself a requested module (a parent at its
          ## root, e.g. both scfm and scfm/modules/scfmRegime listed); else remove it
          isRequested <- moduleSuperFolder %in% wantedModPath[-isNested]
          unlink(moduleSuperFolder[!isRequested], recursive = TRUE)
        } else {
          warnings("Could not copy module files to 'modulePath', leaving in original, potentially nested directory")
          unlink(dirname(newModFiles), recursive = TRUE)
        }
      } else {
        gitIgnore <- fs::path_rel(wantedModPath2, start = paths$projectPath)
        gitIgnoreFile <- file.path(paths$projectPath, ".gitignore")
        cat(file = gitIgnoreFile, unique(gitIgnore), append = TRUE, sep = "\n")
        messageVerbose("Adding the hardlinked flat modules to .gitignore")
      }
    }

    if (any(notFound))
      stop("These modules could not be found: ", paste(modulesOrig[notFound], collapse = ", "),
           "\nDoes each one exist at that path on that branch?", call. = FALSE)

    messageVerbose(yellow("  done setting up modules"), verbose = verbose, verboseLevel = 0)
  }
  names(packages) <- modulesOrig
  if (!is.null(alreadyRun))
    attr(packages, "alreadyRun") <- alreadyRunMods
  return(packages)

}


#' Install module + user-supplied R packages into the project library
#'
#' Combine the modules' `reqdPkgs` with the user-supplied `packages` and
#' install all of them into `paths[["packagePath"]]` via `Require::Install()`.
#'
#' @details
#' `setupPackages` will read the modules' metadata `reqdPkgs` element. It will combine
#' these with any packages passed manually by the user to `packages`, and pass all
#' these packages to `Require::Install(...)`.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @param modulePackages A named list, where names are the module names, and the elements
#'   of the list are packages in a form that `Require::Require` accepts.
#' @param verbose Numeric or logical indicating how verbose the function should be.
#'   At `verbose >= 2`, the combined `reqdPkgs` are printed grouped by module. At
#'   `verbose >= 3`, additionally the `dput()` of the exact package vector passed to
#'   `Require::Require` is printed, which can be copy-pasted to reproduce the install
#'   call. If not supplied, defaults to `getOption("Require.verbose")`.
#'
#' @section Skipping `Require`:
#' When a call asks for the same package specs as an earlier successful call, and
#' those packages and all their Depends/Imports/LinkingTo dependencies are installed at
#' the same versions (and, for GitHub packages, the same `RemoteSha`) in the same
#' `libPaths`, `Require::Require` is skipped; `(HEAD)` packages are still passed to it.
#' This needs `reproducible` and `qs2`. Turn it off with
#' `options(SpaDES.project.skipIdenticalRequire = FALSE)`; the default is `TRUE`.
#'
#' @return
#' `setupPackages` is run for its side effects, i.e., installing packages to
#' `paths[["packagePath"]]`.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
setupPackages <- function(packages, modulePackages = list(), require = list(), paths, libPaths,
                          setLinuxBinaryRepo = TRUE,
                          standAlone, envir = parent.frame(), callingEnv = sys.frame(-2),
                          verbose = getOption("Require.verbose"),
                          dots, defaultDots, ...) {

  envirCur <- environment()
  dotsSUB <- as.list(substitute(list(...)))[-1]
  dotsSUB <- evalDots(dots, dotsSUB, defaultDots, envir = envir, callingEnv = callingEnv)

  if (isTRUE(setLinuxBinaryRepo)) {
    # Use the binary repository for these installs only; the user's repos come back on exit.
    origRepos <- getOption("repos")
    on.exit(options(repos = origRepos), add = TRUE)
    tryCatch(Require::setLinuxBinaryRepo(), error = function(e) NULL)
  }

  if (missing(packages))
    packages <- character()

  if (.useRequire()) {
    if (
      (length(packages) || length(unlist(modulePackages)) || length(require)) &&
      !is.null(packages)
    ){

      messageVerbose(yellow(paste0(.txtSettingUp, " packages...")), verbose = verbose, verboseLevel = 0)
      messageVerbose("Installing any missing reqdPkgs", verbose = verbose)
      continue <- 1L
      while (continue) {
        if (verbose > 1) {
          outP <- capture.output(modulePackages)
          messageVerbose("reqdPkgs by module:")
          messageVerbose(paste(outP, collapse = "\n"), verbose = verbose)
        }
        mp <- unlist(unname(modulePackages))
        if (is(mp, "list")) { # means there was a call in modulePackages i.e., an unquoted thing like PredictiveEcology/Require
          mp <- substitutePackages(mp, envir = envirCur)
        }
        if (!any(grepl("SpaDES.core", extractPkgName(mp))))
          mp <- c(mp, "SpaDES.core")
        packagesToTry <- c(packages, mp, require)
        packagesToTry <- packagesToTry[!duplicated(packagesToTry)]
        areFilesWithPackages <- endsWith(tolower(packagesToTry), ".r") # & grepl("@", packagesToTry) # the default isGitHub allows no branch
        if (any(areFilesWithPackages)) {
          isGH <- grepl("@", packagesToTry)
          elementsToRm <- pkgsInFiles <- ptt <- remoteLocalFiles <- list()
          for (ii in c("remote", "local")) {
            remoteLocalFiles[[ii]] <- areFilesWithPackages & isGH %in% (ii %in% "remote")# the default isGitHub allows no branch
            # remoteFiles <- areFilesWithPackages & isGH # the default isGitHub allows no branch
            if (sum(remoteLocalFiles[[ii]])) {
              pkgsInFiles[[ii]] <- parseFileLists(trimVersionNumber(packagesToTry[remoteLocalFiles[[ii]]]),
                                                  paths = paths,
                                                  envir = envir, namedList = FALSE)
              elementsToRm[[ii]] <- which(remoteLocalFiles[[ii]])
              # ptt[[ii]] <- c(packagesToTry[-remoteLocalFiles[[ii]]], unname(unlist(pkgsInFiles[[ii]])))
            }
          }
          packagesToTry <- c(packagesToTry[-unname(unlist(elementsToRm))],
                            unname(unlist(pkgsInFiles)))
        }

        requirePkgNames <- Require::extractPkgName(require)

        warns <- list()

        nonHEADs <- grep("\\(HEAD\\)", packagesToTry, value = TRUE, invert = TRUE)
        needToAssessPoss <- grep("\\(HEAD\\)", packagesToTry, value = TRUE)
        needToAssess <- unique(c(needToAssessPoss, nonHEADs))
        requireKey <- NULL
        if (isTRUE(getOption("SpaDES.project.skipIdenticalRequire", TRUE)) &&
            requireNamespace("reproducible", quietly = TRUE)) {
          requireKey <- tryCatch(
            .requireKey(nonHEADs, requirePkgNames, standAlone, libPaths),
            error = function(e) NULL)
          if (!is.null(requireKey)) {
            identicalReq <- tryCatch(.requireKeyIsKnown(requireKey), error = function(e) FALSE)
            if (isTRUE(identicalReq)) {
              messageVerbose("Package requirements are identical to a previous successful call, and ",
                             "all requested packages and their dependencies are installed at the same versions",
                             verbose = verbose)
              haveHEAD <- length(needToAssessPoss)
              if (haveHEAD) {
                messageVerbose("...however, there are ", haveHEAD, " packages with `HEAD` specification; ",
                               "checking/installing if needed ...", verbose = verbose)
              } else {
                messageVerbose("...skipping Require...", verbose = verbose)
              }
              needToAssess <- needToAssessPoss # revert to using the smaller list
              requireKey <- NULL # nothing to record after this call
            }
          }
        }

        if (verbose >= 3) {
          messageVerbose("Packages passed to Require::Require:", verbose = verbose, verboseLevel = 3)
          messageVerbose(paste(capture.output(dput(needToAssess)), collapse = "\n"),
                         verbose = verbose, verboseLevel = 3)
        }

        if (sum(nzchar(needToAssess))) {
          withCallingHandlers(
            out <-
              Require::Require(needToAssess, require = requirePkgNames, # require = Require::extractPkgName(requireToTry),
                               standAlone = standAlone,
                               libPaths = libPaths,
                               verbose = verbose)
            , warning = function(w) {
              if (any(grepl("cannot open", w$message)) && !any(grepl("404 Not Found", w$message))) {
                sc <- sys.calls()
                pkgDT <- getInStack("pkgDT")
                packageFail <- try(getInStack("packageFullName"), silent = TRUE)
                if (!is(packageFail, "try-error")) { # it may fail on the DESCRIPTION file cache
                  thisSha <- try(getInStack("shas"))
                  pkgDTfail <- pkgDT[shas %in% thisSha]

                  a <- "Package";
                  obj <- get(a, whereInStack(a))
                  # d <- "packageFullName"; obj2 <- get(d, whereInStack(d))
                  b <- pkgDT[Package %in% obj]
                  wh <- which(packagesToTry %in% pkgDTfail$packageFullName)
                  ptt <- packagesToTry[wh]
                  whPackages <- sapply(modulePackages, function(mp) {
                    whp <- mp %in% ptt
                    mp[which(whp)]
                  })
                  whPkg <- unlist(whPackages)
                  warns <<- append(warns, list(warning = w$message, packageFail = packageFail, whPkg = whPkg))
                }
                invokeRestart("muffleWarning")

              }

            })
        } else {
          out <- vapply(requirePkgNames, base::require, character.only = TRUE, FUN.VALUE = logical(1))
          base::options("spades.useRequireOverride" = TRUE)
        }

        if (!is.null(requireKey) && !is(out, "try-error")) {
          # record the library as it is now (Require may have installed things), so the next call can skip
          tryCatch({
            keyAfter <- .requireKey(nonHEADs, requirePkgNames, standAlone, libPaths)
            if (!is.null(keyAfter)) .requireKeyRecord(keyAfter)
          }, error = function(e) NULL)
        }

        if (length(warns)) {
          warns <- warns[!duplicated(warns)]
          Map(fail = warns$packageFail, depOf = warns$whPkg, mod = names(warns$whPkg),
              function(fail, depOf, mod)
                messageVerbose(green("It looks like a package or package branch may no longer exist?\n",
                                     "Package: ", fail, "\nA dependency of: ", depOf,
                                     "\nSpecified in module: ", mod))
          )
        }

        if (is(out, "try-error")) {
          deets <- gsub(".+Can't find ([[:alnum:]]+) on GitHub repo (.+); .+", paste0("\\2@\\1"), as.character(out))
          miss <- unlist(Map(mp = modulePackages, function(mp) grep(value = TRUE, pattern = deets, mp)))
          if (length(miss)) {
            modulePackages[[names(miss)]] <- setdiff(modulePackages[[names(miss)]], miss)
            warning("Module ", names(miss), " has reqdPkgs ", paste0(miss, collapse = ", "),
                    ", but branch don't exist; \nplease update module. ",
                    "Omitting that package from this Require call which may mean ",
                    Require::extractPkgName(unname(miss)), " doesn't get installed")
          }
          continue <- continue - 1L
        } else {
          continue <- 0L
        }
      }
      messageVerbose(yellow("  done setting up packages"), verbose = verbose, verboseLevel = 0)

    } else {
      messageVerbose(yellow("no packages to set up"), verbose = verbose, verboseLevel = 0)
    }
  } else {
    messageVerbose(yellow("skipping setupPackages because `options(spades.useRequire = FALSE)`"),
                   verbose = verbose)
    if (length(require)) {
      requireSimple <- Require::extractPkgName(require)
      req <- quote(lapply(requireSimple, function(p)
        base::require(p, character.only = TRUE)))
      if (verbose > 1) {
        eval(req)
      } else {
        messageVerbose(yellow("Loading ", paste(requireSimple, collapse = ", ")), verbose = verbose)
        messageVerbose(red("To see all package startup messages, set options(Require.verbose = 2)"), verbose = verbose)
        suppressPackageStartupMessages(eval(req))
      }
    }
  }

  if (is.null(packages)) {
    if (!is.null(require))
      lapply(Require::extractPkgName(require), base::require, character.only = TRUE)
  }
  messageVerbose(".libPaths() are: ", paste(.libPaths(), collapse = ", "), verbose = verbose)

  invisible(NULL)
}

#' Prepare module parameter lists for `simInit()`
#'
#' Build the nested `params` list that [SpaDES.core::simInit()] consumes from
#' the user-supplied `params` argument to [setupProject()].
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @param repDeclared Logical. `TRUE` when the project declares a `.rep` dot (an
#'   argument or a `defaultDots` entry of [setupProject()], which sets it); then a
#'   `.rep` the caller can see becomes `params$.globals$.rep` even when the default was
#'   not bound. `FALSE` (default, for direct calls) only uses a `.rep` in `callingEnv`.
#' @return
#' `setupParams` prepares a named list of named lists, suitable to be passed to
#' the `params` argument of `simInit`.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
#' @importFrom data.table data.table
setupParams <- function(name, params, paths, modules, times, options, overwrite = FALSE,
                        envir = parent.frame(), callingEnv = sys.frame(-2),
                        verbose = getOption("Require.verbose", 1L), dots, defaultDots,
                        repDeclared = FALSE, ...) {

  envirCur <- environment()
  dotsSUB <- as.list(substitute(list(...)))[-1]
  dotsSUB <- evalDots(dots, dotsSUB, defaultDots, envir = envir, callingEnv = callingEnv)

  if (missing(params)) {
    params <- list()
  } else {

    messageVerbose(yellow(paste0(.txtSettingUp, " params...")), verbose = verbose, verboseLevel = 0)

    paramsSUB <- substitute(params) # must do this in case the user passes e.g., `list(fireStart = times$start)`
    params <- evalSUB(val = paramsSUB, valObjName = "params", envir = callingEnv, envir2 = envir)
    params <- parseFileLists(params, paths, overwrite = isTRUE(overwrite),
                             envir = envir, verbose = verbose, rCodeFor = "params")

    if (length(params)) {

      # If the path is nested within a repository, the module will already be stripped of the @
      modulesSimple <- simplifyModuleName(modules)
      ## a parent's children take params too
      if (!missing(paths) && length(paths[["modulePath"]]))
        modulesSimple <- unique(c(modulesSimple, unlist(lapply(
          modulesSimple, .descendantModules, modulePath = paths[["modulePath"]]))))
      # modulesSimple1 <- Require::extractPkgName(modules)
      # modulesSimple2 <- Require::extractPkgName(unname(modules))
      # take1st <- grepl("@", modulesSimple2)
      # modulesSimple <- ifelse(take1st, modulesSimple1, modulesSimple2)

      paramsForModules <- intersect(modulesSimple, names(params))
      overSupplied <- setdiff(names(params), c(".globals", paramsForModules))

      # This will shrink down to only the modulesSimple -- all others are gone
      hasDotGlobals <- isTRUE(".globals" %in% names(params))
      globs <- if (hasDotGlobals) params[[".globals"]] else NULL

      if (length(overSupplied)) {
        params <- params[paramsForModules]

        messageVerbose(blue("Only returning params that are relevant for modules supplied.\n",
                            "Omitting parameters supplied for: ",
                            paste(overSupplied, collapse = ", "), "\n --- (set verbose == 2 to see details) --- "),
                       verbose = verbose)
      }


      mods <- setdiff(names(params), ".globals")
      # if (FALSE) {
      #   messageVerbose(blue("Using SpaDES.core to compare metadata with supplied parameters: "),
      #                  verbose = verbose)
      #   params <- Map(mod = mods, function(mod) {
      #     knownPars <- SpaDES.core::moduleMetadata(module = mod, path = paths[["modulePath"]],
      #                                              defineModuleListItems = "parameters")$parameters$paramName
      #     if (!is.null(params[[mod]])) {
      #       supplied <- names(params[[mod]])
      #       anyGlobals <- intersect(supplied, names(params[[".globals"]]))
      #       paramsInclGlobalsSupplied <- unique(c(supplied, anyGlobals))
      #       knownParsInMod <- paramsInclGlobalsSupplied %in% knownPars
      #       overInclusion <- knownParsInMod %in% FALSE
      #       if (any(overInclusion)) {
      #         params[[mod]] <- params[[mod]][paramsInclGlobalsSupplied[!overInclusion]]
      #         messageVerbose(blue("These parameters set (",
      #                             paste(paramsInclGlobalsSupplied[knownParsInMod %in% FALSE], collapse = ", "),
      #                             "), but they are not in ", mod,
      #                             " metadata; this should be either added to the metadata, ",
      #                             "or not set in the params argument"), verbose = verbose)
      #       }
      #
      #     } else {
      #       messageVerbose(blue("No parameters set for ", mod), verbose = verbose, verboseLevel = 2)
      #     }
      #     params[[mod]]
      #   })
      # } else {
      #   messageVerbose("Skipping checking of parameters supplied against module parameters because ",
      #                  "it is a slow step that will be performed during `SpaDES.core::simInit`.",
      #                  verbose = verbose)
      # }
      if (hasDotGlobals)
        params[[".globals"]] <- globs
      messageVerbose(blue("The following params were created: "), verbose = verbose, verboseLevel = 2)
      oo <- capture.output(params)
      messageVerbose(blue(paste(oo, collapse = "\n")), verboseLevel = 2, verbose = verbose)
      messageVerbose(yellow("  done setting up params"), verbose = verbose, verboseLevel = 0)
    }
  }

  ## `.rep` (the replicate column of an experiment table) is the one dot that
  ## becomes a default `.globals` parameter, under the same SpaDES-aware name, as
  ## `.studyAreaName` is; user-set values win
  globalsDefaults <- list(.studyAreaName = DEFAULT)
  ## only a declared `.rep` (an explicit dot, or a defaultDots entry): its value is the
  ## resolution scope's, or, when the caller has its own `.rep` (so the default was not
  ## bound), the caller's. A stray `.rep` the project never declared is ignored.
  .rep <- get0(".rep", envir = callingEnv, inherits = FALSE)
  if (is.null(.rep) && isTRUE(repDeclared)) {
    .repEnv <- .userEnvOf(".rep", callingEnv)
    if (!is.null(.repEnv)) .rep <- get(".rep", envir = .repEnv, inherits = FALSE)
  }
  if (!is.null(.rep))
    globalsDefaults$.rep <- as.integer(.rep)
  params <- Require::modifyList2(list(.globals = globalsDefaults), params)
  return(params)
}


parseFileLists <- function(obj, paths, namedList = TRUE, overwrite = FALSE, envir,
                           verbose = getOption("Require.verbose", 1L), dots, rCodeFor = NULL, ...) {
  if (is(obj, "list")) {
    nams <- names(obj)
    if (is.null(nams)) {
      named <- rep(FALSE, length(obj))
    } else {
      named <- nzchar(nams)
    }
    notNamed <- which(!named)
    if (length(notNamed)) {
      if (any(named))
        namedElements <- obj[which(named)]

      newObjs <- Map(objInner = obj[notNamed],
                     function(objInner)
                       parseFileLists(objInner, paths, namedList, overwrite,
                                      envir, verbose, dots, rCodeFor = rCodeFor, ...))
      # check which ones changed; the ones that don't are files that don't exist.
      # A list (or NULL, e.g. `if (FALSE) list()`) is content to merge, not a file
      isChanged <- mapply(SIMPLIFY = TRUE, oldObj = obj[notNamed], newObj = newObjs,
                          function(newObj, oldObj)
                            is.list(newObj) || is.null(newObj) || !identical(newObj, oldObj))
      obj[notNamed] <- newObjs

      if (any(named))
        obj[named] <- Map(x = obj[named], nam = names(namedElements), function(x, nam) {
          y <- list(x)
          names(y) <- nam
          y})

      if (any(!isChanged)) {
        if (any(named)) {
          # we have a problem... need to splice
          parts <- rle(named)$lengths
          endIndex <- cumsum(parts)
          startIndex <- endIndex - parts + 1
          objNew <- list()
          for (i in seq_along(parts)) {
            if (identical(notNamed[!isChanged], i)) {
              nextBit <- obj[startIndex[i]:endIndex[i]]
            } else {
              nextBit <- Reduce(f = modifyList, obj[startIndex[i]:endIndex[i]])
            }
            objNew <- append(objNew, nextBit)
          }
          obj <- objNew

        }
      } else {
        obj <- Filter(is.list, obj)
        if (length(obj) > 1)
          obj <- do.call(Require::modifyList2, unname(obj))
        else if (length(obj) == 1)
          obj <- obj[[1]]
        else
          obj <- list()
      }
    }
  }

  if (is.character(obj)) {
    unnamed <- if (is.null(names(obj))) rep(TRUE, length(obj)) else !nzchar(names(obj))
    obj <- mapply(opt = obj, function(opt) {
      opt <- .escapeSlashBranches(convertHTTPsToGH(opt), isFile = TRUE)
      isGH <- isGitHub(opt) && grepl("@", opt) # the default isGitHub allows no branch
      if (isGH) {
        rem <- opt
        gitRepo <- splitGitRepo(opt)
        opt <- stripQuestionMark(opt)
        relativeFilePath <- extractGitHubFileRelativePath(opt)
        # if (startsWith(relativeFilePath, basename(paths[["projectPath"]]))) {
        #   # This is a projectPath that is one level into a GitHub repository
        #   opt <- file.path(dirname(paths[["projectPath"]]), relativeFilePath)
        # } else {
        #   opt <- file.path(paths[["projectPath"]], relativeFilePath)
        # }
        opt <- stripDuplicateFolder(relativeFilePath, paths[["projectPath"]])

        fe <- file.exists(opt)
        if (isTRUE(fe && isFALSE(overwrite))) {
          messageVerbose(opt, " already exists; not downloading", verbose = verbose)
        } else {
          if (isTRUE(fe)) {
            messageVerbose(opt, " already exists; overwrite = TRUE; downloading again", verbose = verbose)
            unlink(opt)
          }
          # opt is the correct destination file because it has removed potential duplicated folder names
          #   but getGitHubfile won't know this ... so give it a temporary destdir
          destdir <- Require::tempdir2()
          temp <- getGithubFile(rem, destDir = destdir, overwrite = isTRUE(overwrite))
          checkPath(dirname(opt), create = TRUE)
          same <- temp == opt
          notSame <- same %in% FALSE
          optOrig <- opt
          if (any(same)) {
            temp <- temp[notSame]
            opt <- opt[notSame]
          }

          if (length(temp)) {
            copied <- linkOrCopy(temp, opt)
          }
          opt <- optOrig

        }

      } else {
        isURL <- grepl("^http", opt)
        if (isURL) {
          destfile <- file.path(paths[["inputPath"]], basename(opt))
          if (requireNamespace("reproducible", quietly = TRUE)) {
            ret <- reproducible::preProcess(url = opt, targetFile = destfile, overwrite = isTRUE(overwrite), fun = NA)
          } else {
            dlfileOut <- try(download.file(url = opt, destfile = destfile))
            if (is(dlfileOut, "try-error"))
              stop("File could not be downloaded; perhaps try again after install.packages('reproducible')")
          }
          opt <- destfile
        }
        if (!file.exists(opt))
          messageVerbose(opt, paste(" has no @ specified, so assuming a local file,",
                                    "but local file does not exist"), verbose = verbose)
      }
      opt
    }, SIMPLIFY = TRUE)
    if (verbose > 0) {
      objLocal <- gsub(paths[["projectPath"]], "", obj)
      mess <- unlist(Map(nam = obj, rem = names(obj), function(rem, nam) {
        objRem <- strsplit(rem, split = "/")[[1]]
        len <- length(objRem)
        if (len > 5) {
          paste0(paste(objRem[1:4], collapse = "/"), "/.../", paste(objRem[c(len - 1):len], collapse = "/"))
        } else {
          rem
        }
      }))
      if (!identical(mess, objLocal)) {
        if (any(file.exists(objLocal)))
          messageDF(data.frame(url = mess, "is" = "--->", localFile = objLocal))
      }
    }
    areAbs <- isAbsolutePath(obj)

    if (any(areAbs %in% FALSE)) {
      if (any(!startsWith(fs::path_norm(obj[areAbs %in% FALSE]), fs::path_norm(paths[["projectPath"]])))) {
        obj[areAbs %in% FALSE] <- file.path(paths[["projectPath"]], obj[areAbs %in% FALSE])
      }
    }
    if (!is.null(rCodeFor))
      .stopIfNotRCode(obj[unnamed], rCodeFor)

  }
  if (is.character(obj)) {
    obj <- parseListsSequentially(files = obj, namedList = namedList, envir = envir,
                                  verbose = verbose)
  } else if (is(obj, "{")) {
    obj <- parseListsSequentially(curly = obj, namedList = namedList, envir = envir,
                                  verbose = verbose)
  }

  return(obj)
}

## An unnamed file in `options`, `params`, `sideEffects` or `functions` is read as R code
## (parseListsSequentially); any other file would be silently dropped, so stop instead.
## `files` are the local files, named by what the user supplied (a remote file's source).
.stopIfNotRCode <- function(files, rCodeFor) {
  notR <- file.exists(files) & !dir.exists(files) &
    !tolower(tools::file_ext(files)) %in% c("r", "txt")
  if (any(notR)) {
    src <- names(files)[notR]
    from <- ifelse(is.null(src) | src == files[notR], "", paste0(" (downloaded from ", src, ")"))
    stop("`", rCodeFor, "` reads each unnamed file as R code (.R or .txt), but ",
         paste0(files[notR], from, collapse = ", "), " is not an R file. ",
         "To use a data file, read it inside an R expression or give its path as a named element.",
         call. = FALSE)
  }
  invisible(NULL)
}

checkProjectPath <- function(paths, name, envir, envir2) {

  userProjectPath <- getOption("spades.projectPath", NULL)
  # Earlier versions of spadesProjectOptions() set options(spades.projectPath = ".") when unset. Treat "."
  # as "not user-set" -- a user setting "." literally is behaviorally identical to the default anyway.
  if (identical(userProjectPath, ".")) userProjectPath <- NULL
  defaults <- spadesProjectOptions()
  if (missing(paths)) {
    paths <- list()
  }
  if (is.name(paths) || is.call(paths)) {
    paths <- evalSUB(paths, valObjName = "paths", envir = envir, envir2 = envir2)
  }
  if (is.null(paths[["projectPath"]])) {
    prjPth <- if (!is.null(userProjectPath)) {
      userProjectPath
    } else if (missing(name)) {
      defaults$spades.projectPath
    } else {
      if (isInProject(name)) {
        normPath(".")
      } else {
        checkPath(name, create = TRUE)
      }

    }
    prjPth <- list(projectPath = prjPth)

    paths <- append(prjPth, as.list(paths))
    paths <- paths[nzchar(names(paths))]
  }

  if (!is.null(paths[["projectPath"]])) {
    paths[["projectPath"]] <- evalSUB(paths[["projectPath"]], valObjName = "paths", envir = envir, envir2 = envir2)
    #  name <- basename(normPath(paths[["projectPath"]]))
  } else {
    stop("Must provide either a name or a paths[[\"projectPath\"]]")
  }

  paths
}

isInProject <- function(name, projectPath) {
  if (!missing(name)) {
    gtwd <- getwd()
    gtwdExp <- fs::path_expand_r(gtwd)
    if (!missing(projectPath)) {
      nameExp <- fs::path_expand_r(projectPath)
    } else {
      projectPath <- nameExp <- basename(fs::path_expand_r(extractPkgName(name)))
    }
    out <- identical(gtwdExp, nameExp)
    if (out %in% FALSE && !isAbsolutePath(projectPath)) {
      gtwdExp <- basename(fs::path_expand(gtwd))
      nameExp <- basename(fs::path_expand(extractPkgName(name)))
      out <- identical(gtwdExp, nameExp)
    }
  } else {
    out <- TRUE
  }
  out
}

# Name of the session-init hook the front-end fires once its UI channel is up,
# or NA_character_ when it has none.  That hook is the only safe place for the
# "re-open the global script in the restarted session" code: a project
# .Rprofile is sourced *before* the UI channel exists, so rstudioapi calls made
# directly from it do not reliably reach the front-end.
#
#   * RStudio  -- `rstudio.sessionInit`, called with `newSession`.
#   * Positron -- `positron.session_init`, called with `start_type` ("new",
#                 "restart" or "reconnect").  Shipped in Positron 2026.04;
#                 earlier builds have no equivalent, so NA is returned and the
#                 caller tells the user which file to open instead of writing
#                 machinery that nothing would ever run or clean up.
.sessionInitHook <- function(inPositron = isPositron()) {
  if (!isTRUE(inPositron))
    return("rstudio.sessionInit")
  posVersion <- tryCatch(package_version(Sys.getenv("POSITRON_VERSION")),
                         error = function(e) NULL)
  if (!is.null(posVersion) && posVersion >= package_version("2026.4.0"))
    "positron.session_init"
  else
    NA_character_
}

# TRUE when the front-end's currently-open project/workspace already IS `pp`,
# i.e. no restart is needed.  The two front-ends answer this differently:
#
#   * RStudio  -- a project is a folder with an .Rproj file, and the open one
#                 is reported by getActiveProject().
#   * Positron -- workspace/folder based; it neither creates nor reads .Rproj
#                 files, so `is_rstudio_project` is permanently FALSE there.
#                 Testing it would ask for a restart on every call, including
#                 in the window that was just restarted into projectPath.
#                 getActiveProject() is NULL when no folder is open at all.
#
# `curProj` is the getActiveProject() result; `inPositron` is isPositron().
.isCurrentIdeProject <- function(pp, curProj, inPositron) {
  if (isTRUE(inPositron)) {
    length(curProj) == 1L && !is.na(curProj) && nzchar(curProj) &&
      identical(normPath(curProj), normPath(pp))
  } else {
    rprojroot::is_rstudio_project$testfun[[1]](pp) &&
      isTRUE(basename2(curProj) %in% basename(pp))
  }
}

isInRstudioProj <- function(name) {
  tryCatch(identical(name, basename(findProjectPath())),
           silent = TRUE, error = function(x) FALSE)
}

inTempProject <- function(paths) {
  grepl(normPath(tempdir()), normPath(paths[["projectPath"]]))
}


evalSUB <- function(val, valObjName, envir, envir2) {
  valOrig <- val
  val2 <- val
  valPrev <- NULL

  userQuoted <-
    if (is.call(val)) {
      tryCatch(grepl("quote", val), silent = TRUE, error = function(e) FALSE)
  } else {
    FALSE
  }
  # userQuoted <- FALSE
  warns <- character()

  withCallingHandlers({
    while (inherits(val, "call") || inherits(val, "name") || inherits(val, "{") || inherits(val, "if")) {
      if (identical(valObjName, "options")) {
        optionsGrepStart <- "^options\\>"
        if (any(grepl(optionsGrepStart, val))) {
          val[[1]] <- as.name(gsub(optionsGrepStart, "list", val[[1]]))
        }
      }
      stStart <- Sys.time()
      if (inherits(val, "name")) {
        # A bare symbol names something the user can see from the call site --
        # the helper's own formals, the resolution scope, the caller's chain up
        # to the global env -- before anything a package namespace happens to
        # export under that name (`params = pf` must not become stats::pf). #158
        nm <- as.character(val)
        found <- .userEnvOf(nm, envir)
        if (is.null(found) && !missing(envir2)) found <- .userEnvOf(nm, envir2)
        val2 <- if (!is.null(found)) get(nm, envir = found, inherits = FALSE)
                else get0(val, envir = envir, inherits = FALSE)
      } else {
        val2 <- try(eval(val, envir = envir), silent = TRUE)
      }
      tryAgain <- TRUE
      if (is(val2, "try-error")) {
        errorIfTooLong(stStart, val, tryError = val2)
      }

      if (isTRUE(tryAgain))
        tryAgain <- (identical(val2, val) && !missing(envir2)) || is(val2, "try-error")
      if (!identical(valObjName, "sideEffects"))
        tryAgain <- tryAgain || is.null(val2)
      if (tryAgain) {
        val3 <- try(eval(val, envir = envir2), silent = TRUE)
        if (is(val3, "try-error")) {
          # last ditch effort -- brute force
          sfs <- sys.frames()
          for (frm in rev(sfs)) {
            val3 <- try(eval(val, envir = frm), silent = TRUE)

            if (!is(val3, "try-error") || any(grepl(.txtNoPackageCalled, val3))) {
              break
            }
          }

          if (is(val3, "try-error")) {
            if (is.list(envir2)) {# envir2 could be a list
              envir3 <- new.env(parent = envir)
              list2env(envir2, envir = envir3)
              envir2 <- envir3
            }
            envirOnEnvir2 <- new.env(parent = envir2)
            ll <- ls(envir = envir)
            ll <- setdiff(ll, c("defaultDots", "defaultDotsSUB"))
            llvals <- Map(l = ll, function(l) try(get0(l, envir = envir), silent = TRUE))
            list2env(llvals, envirOnEnvir2)
            # list2env(mget(ll, envir = envir), envirOnEnvir2)
            val3 <- try(eval(val, envir = envirOnEnvir2), silent = TRUE)
            # break
          }
        }
        val <- val3
        val2 <- val3
      } else {
        val <- val2
      }
      if (missing(envir2))
        break
      # No progress -- e.g. a symbol whose value is that same symbol -- would
      # otherwise loop here forever. #158
      if (identical(val, valPrev))
        break
      valPrev <- val
    }
  },
  warning = function(w) {
    warns <<- c(warns, w$message)
    invokeRestart("muffleWarning")
  })

  if (length(warns)) {
    warns <- rev(unique(warns))
    # try to give use more help in debugging
    spaces <- unlist(Map(space = rep("  ", length(warns)), num = seq(length(warns)),
                         function(space, num) paste(collapse = "", rep(space, num))))
    warns <- paste0(spaces, warns)
    warns <- errorMsgCleaning(warns, valOrig)
    if (any(userQuoted))
      message(warns)
    else
      warning(warns, call. = FALSE)
    # val2 <- valOrig
  }
  # if (is(val2, "try-error")) {
  #   if (any(userQuoted))
  #     message(rev(val2))
  #   else
  #     warning(rev(val2))
  # }
  if (is(val2, "list") && !is.null(names(val2))) {
    env <- environment()
    namesToEval <- names(val2)
    if (any(userQuoted[-1])) {
      namesToEval <- namesToEval[userQuoted[-1] %in% FALSE]
    }
    onlyNamedOnes <- nzchar(namesToEval)
    namesToEval <- namesToEval[onlyNamedOnes]
    # Sequential evaluation
    if (length(namesToEval)) {
      Map(nam = namesToEval, function(nam) {
        val2[nam] <<- list(evalSUB(val2[[nam]], valObjName = valObjName,
                                envir = env, envir2 = envir))
        assign(valObjName, val2, envir = env)
      }
      )
      assign("val2", get(valObjName), envir = env)
    }
  }

  if (is(val2, "try-error")) {
    val2 <- errorMsgCleaning(val2, valOrig)
    ## record at the FINAL outcome. If the caller later resolves this via its
    ## own fallback (e.g. evalDots substituting defaultDots), it should delete
    ## this record via setupDiagClearMatching(). See R/diagnostics.R.
    setupDiagRecord(context = valObjName, expr = valOrig, error = val2,
                    warnings = warns)
    warning(val2, call. = FALSE)
    val2 <- valOrig
  } else {
    if (exists("val3", inherits = FALSE))
      if (is(val3, "try-error")) {
        val3 <- errorMsgCleaning(val3, valOrig)
        warning(val3)
      } else if (length(warns)) {
        ## eval succeeded but conditions fired along the way
        setupDiagRecord(context = valObjName, expr = valOrig, warnings = warns)
      }
  }

  val2
}


#' Add `packagePath` and/or `modulePath` to the project's `.gitignore`
#'
#' Helper that keeps the `.gitignore` of a project under git control in sync
#' with the project's resolved paths.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @param gitignore Logical. Only has an effect if the `paths$projectPath`
#'   is a git repositories without submodules. This case is ambiguous what a user
#'   wants. If `TRUE`, the default, then `paths$modulePath` will be added to
#'   the `.gitignore` file. Can be controled with `options(SpadES.project.gitignore = ...)`.
#' @details
#' `setupGitIgnore` will add the relevant paths to `.gitignore`.
#'
#' @return
#' `setupGitIgnore` is run for its side effects, i.e., adding either `paths$packagePath`
#' and/or `paths$modulePath` to the
#' `.gitignore` file. It will check whether `packagePath` is located inside the
#' `paths$projectPath` and will add this folder to the `.gitignore` if `TRUE`.
#' If the project is a git repository with git submodules, then it will add nothing else.
#' If the project is a git repository without git submodules, then the `paths$modulePath`
#' will be added to the `.gitignore` file. It is assumed that these modules are
#' used in a `read only` manner.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @examples
#' prj <- file.path(tempdir(), "setupGitIgnoreExample")
#' dir.create(file.path(prj, ".git"), recursive = TRUE)   # a git repository
#' setupGitIgnore(paths = list(projectPath = prj,
#'                             packagePath = file.path(prj, "packages"),
#'                             modulePath = file.path(prj, "modules")),
#'                verbose = 0)
#' readLines(file.path(prj, ".gitignore"))
#' unlink(prj, recursive = TRUE)
#'
#' @export
setupGitIgnore <- function(paths, gitignore = getOption("SpaDES.project.gitignore", TRUE),
                           verbose) {

  if (isTRUE(gitignore)) {
    # Resolved against projectPath, not the working directory: the .git test on
    # the next line is projectPath-relative, so a bare ".gitignore" only agreed
    # with it when the working directory happened to be projectPath.
    gitIgnoreFile <- file.path(paths[["projectPath"]], ".gitignore")
    gitFile <- file.path(paths[["projectPath"]], ".git")
    if (dir.exists(gitFile)) { # this is a git repository
      if (file.exists(gitIgnoreFile))
        gif <- readLines(gitIgnoreFile, warn = FALSE)
      else
        gif <- character()
      gifOrig <- gif

      prjP <- normPath(paths[["projectPath"]])
      pkgP <- normPath(paths[["packagePath"]])
      updatedPP <- updatedMP <- FALSE

      # if the R package folder is inside
      # fs::path_rel + startsWith("..") rather than grepl()/gsub() on the path:
      # prjP is a filesystem path, and as a regex "." matches any character
      # while + ( ) [ ] are metacharacters, so a sibling directory could match
      # and gsub() could strip the wrong substring. This is the same idiom
      # gitIgnoreInitials() already uses.
      pkgPrel <- as.character(fs::path_rel(pkgP, prjP))
      isPackagePathInside <- !startsWith(pkgPrel, "..")
      # packagePath may be several libraries (?devLibrary)
      for (pkgP in pkgPrel[isPackagePathInside]) {
        updatedPP <- TRUE
        lineWithPkgPath <- which(gif == pkgP)
        insertLine <- if (length(lineWithPkgPath)) lineWithPkgPath[1] else length(gif) + 1
        gif[insertLine] <- file.path(pkgP, "*")
      }

      if (!file.exists(".gitmodules")) { # This is NOT using submodules; so, "it is a git repo, used git
        updatedMP <- TRUE
        lineWithModPath <- which(gif == basename(paths[["modulePath"]]))
        insertLine <- if (length(lineWithModPath)) lineWithModPath[1] else length(gif) + 1
        gif[insertLine] <- file.path(basename(paths[["modulePath"]]), "*")

      }

      # ignore these folders/files. gitIgnoreInitials() re-reads
      # getOption("SpaDES.project.gitignore") itself and returns that option's
      # value -- not a character vector -- when it is not TRUE, which is
      # reachable here because setupGitIgnore() gates on its `gitignore`
      # argument instead. Hence the is.character() guard.
      igs <- gitIgnoreInitials(paths)
      if (is.character(igs))
        gif <- c(gif, setdiff(igs, gif))

      # Write the file
      if (length(setdiff(gif, gifOrig))) {
        writeLines(con = gitIgnoreFile, unique(gif))
        mess <- paste(c("packagePath"[updatedPP], "modulePath"[updatedMP]), collapse = " and ")
        messageVerbose(verboseLevel = 1, verbose = verbose,
                       ".gitignore file updated with ", mess,"; ",
                       "this may need to be confirmed manually")
      }
    }
  }
}

setPaths <- function(cachePath, inputPath, modulePath, outputPath, rasterPath, scratchPath,
                     terraPath, silent = FALSE, verbose = getOption("Require.verbose", 1L)) {
  defaults <- list(
    CP = FALSE,
    IP = FALSE,
    MP = FALSE,
    OP = FALSE,
    RP = FALSE,
    SP = FALSE,
    TP = FALSE
  )
  defaultSPO <- spadesProjectOptions()
  if (missing(cachePath)) {
    cachePath <- .getOption("reproducible.cachePath",
                            defaultSPO$reproducible.cachePath) # nolint
    defaults$CP <- TRUE
  }
  if (missing(inputPath)) {
    inputPath <- .getOption("spades.inputPath",
                            defaultSPO$spades.inputPath) # nolint
    defaults$IP <- TRUE
  }
  if (missing(modulePath)) {
    modulePath <- .getOption("spades.modulePath",
                             defaultSPO$spades.modulePath) # nolint
    defaults$MP <- TRUE
  }
  if (missing(outputPath)) {
    outputPath <- .getOption("spades.outputPath",
                             defaultSPO$spades.outputPath) # nolint
    defaults$OP <- TRUE
  }
  if (missing(scratchPath)) {
    scratchPath <- .getOption("spades.scratchPath", defaultSPO$spades.scratchPath)
    defaults$SP <- TRUE
  }
  if (missing(rasterPath)) { ## TODO: deprecate
    rasterPath <- normPath(file.path(.getOption("spades.scratchPath",
                                                defaultSPO$spades.scratchPath), "raster")) # nolint
    defaults$RP <- TRUE
  }
  if (missing(terraPath)) {
    terraPath <- normPath(file.path(.getOption("spades.scratchPath",
                                               defaultSPO$spades.scratchPath), "terra"))
    # terraPath <- file.path(getOption("spades.scratchPath"), "terra") # nolint
    defaults$TP <- TRUE
  }

  allDefault <- all(unlist(defaults))

  originalPaths <- .paths()
  newPaths <- lapply(list(
    cachePath = cachePath,
    inputPath = inputPath,
    modulePath = modulePath,
    outputPath = outputPath,
    rasterPath = rasterPath,
    scratchPath = scratchPath,
    terraPath = terraPath
  ), checkPath, create = TRUE)

  ## set the new paths via options
  base::options(
    rasterTmpDir = newPaths$rasterPath,
    reproducible.cachePath = cachePath,
    spades.inputPath = inputPath,
    spades.modulePath = unlist(modulePath),
    spades.outputPath = outputPath,
    spades.scratchPath = scratchPath
  )

  # if (requireNamespace("terra", quietly = TRUE)) {
  #   terra::terraOptions(tempdir = terraPath)
  # }

  ## message the user
  modPaths <- if (length(modulePath) > 1) {
    paste0("c('", paste(normPath(modulePath), collapse = "', '"), "')")
  } else {
    normPath(modulePath)
  }

  if (!silent) {
    if (!allDefault) {
      messageVerbose(
        "Setting:\n",
        "  options(\n",
        if (!defaults$CP) paste0("    reproducible.cachePath = '", normPath(cachePath), "'\n"),
        if (!defaults$IP) paste0("    spades.inputPath = '", normPath(inputPath), "'\n"),
        if (!defaults$OP) paste0("    spades.outputPath = '", normPath(outputPath), "'\n"),
        if (!defaults$MP) paste0("    spades.modulePath = '" , modPaths, "'\n"),
        if (!defaults$SP) paste0("    spades.scratchPath = '", normPath(scratchPath), "'\n"),
        "  )",
        verbose = verbose
      )
    }

    if (any(unlist(defaults))) {
      messageVerbose(
        "Paths set to:\n",
        "  options(\n",
        "    rasterTmpDir = '", normPath(rasterPath), "'\n",
        "    reproducible.cachePath = '", normPath(cachePath), "'\n",
        "    spades.inputPath = '", normPath(inputPath), "'\n",
        "    spades.outputPath = '", normPath(outputPath), "'\n",
        "    spades.modulePath = '", modPaths, "'\n", # normPath'ed above
        "    spades.scratchPath = '", normPath(scratchPath), "'\n",
        "  )\n",
        "  terra::terraOptions(tempdir = '", normPath(terraPath), "'",
        verbose = verbose
      )
    }
  }

  return(invisible(originalPaths))
}

.paths <- function(verbose = getOption("Require.verbose", 1L)) {
  if (!is.null(.getOption("spades.cachePath"))) {
    messageVerbose("option('spades.cachePath') is being deprecated. Please use ",
                   "option('reproducible.cachePath').\n",
                   "Setting option('reproducible.cachePath' = getOption('spades.cachePath'))",
                   verbose = verbose)
  }

  list(
    cachePath = .getOption("reproducible.cachePath"), # nolint
    inputPath = .getOption("spades.inputPath"), # nolint
    modulePath = .getOption("spades.modulePath"), # nolint
    outputPath = .getOption("spades.outputPath"), # nolint
    rasterPath = file.path(.getOption("spades.scratchPath"), "raster"), # nolint
    scratchPath = .getOption("spades.scratchPath"), # nolint
    terraPath = file.path(.getOption("spades.scratchPath"), "terra") # nolint
  )
}

.getOption <- function(x, default = NULL) {
  optionDefault <- base::options(x)[[1]]
  if (is.null(optionDefault)) optionDefault <- default
  if (is.function(optionDefault)) {
    optionDefault()
  } else {
    optionDefault
  }
}

# These are the setPaths paths that are available
spPaths <- c("cachePath", "inputPath", "modulePath", "outputPath", "rasterPath",
             "scratchPath", "terraPath")

# options(repos = c(CRAN = "http://cloud.r-project.org"))
# # 3 packages (could be just 2) are needed to manage the setup; these are installed in default .libPaths()
# if (!require("remotes", quietly = TRUE)) {
#   install.packages("remotes");
# }
# remotes::install_github("PredictiveEcology/Require@archivedPkg", upgrade = FALSE)
# Require::Require("PredictiveEcology/SpaDES.project@development", upgrade = FALSE)
#
# # Setup the paths, modules, git links if any
# projPath <- "~/GitHub"
# modulePath <- "m"
# packagePath <- "Rpackages"
# setupProject(name = "PredictiveEcology/WBI_forecasts@ChubatyPubNum12",
#              projectPath = projPath,
#              modulePath = modulePath,
#              packagePath = packagePath,
#              modules = c("CeresBarros/Biomass_speciesData@master",
#                          "CeresBarros/Biomass_borealDataPrep@71-ssl-certificate-of-nfi-ftp-server-use",
#                          "CeresBarros/Biomass_core@master",
#                          "CeresBarros/Biomass_validationKNN@master",
#                          "CeresBarros/Biomass_speciesParameters@temp"),
#              packages = c("PredictiveEcology/SpaDES.experiment@development"))
# )

# PseudoCode for above setupProject
# 1. Check whether project exists locally
#     if FALSE A) then setwd to path, git clone, git submodule init, setwd into project
#     if TRUE A) check that it is an SpaDES project
#             B) setwd into project or do nothing if already there
#             C) confirm Git status
# 2. Check whether the Rstudio project is this project --
#     if FALSE A) open the project programmatically from Rstudio
# 3. setProjPkgDir(packagePath) # not necessary if this in inside `newProject`
# 4. setLinuxBinaryRepo()
# 5. SpaDES.project::packagesInModules
# 6. Require::Require(c(unname(unlist(outs)), packages), require = FALSE, standAlone = TRUE)


messageWarnStop <- function(..., type = getOption("SpaDES.project.messageWarnStop", "message"),
                            verbose = getOption("Require.verbose", 1L)) {
  type %in% c("message", "warning", "stop")
  msg <- paste0(...)

  typeFun <- utils::getFromNamespace(type, "base")
  typeFunArgs <- list(
    msg,
    call. = FALSE
  )
  if (type == "message") {
    typeFun <- messageVerbose
    typeFunArgs[["call."]] <- NULL
    typeFunArgs[["verbose"]] <- verbose

  }
  do.call(typeFun, typeFunArgs)

}


#' Resolve a study area from a `studyArea` spec via `geodata::gadm()`
#'
#' Convenience wrapper that returns an `sf` polygon for the requested
#' country / subregion using `geodata::gadm()`.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#'
#' @details
#' `setupStudyArea` calls `[geodata::gadm()]` to get an `sf` polygon or set of polygons
#' of a country or a subdivision of a country. The user can pass a named `list` of character elements
#' that match entries in the columns "NAME_1" and "NAME_2" of the `sf` object. If passing
#' `NAME_2`, the user must pass `level = 2`. If passing `NAME_1` and `level = 2` all subdivision polygons under
#' `NAME_1` will be returned, which can be useful to explore subdivision names.
#' `setupStudyArea` only uses `inputPath` within its `paths` argument, which will
#' be passed to `path` argument of `gadm`.
#'
#' ```
#' setupStudyArea(list(NAME_1 = "Alberta", "NAME_2" = "Division No. 17", level = 2))
#' ```
#'
#' @return
#' `setupStudyArea` will return an `sf` class object coming from `geodata::gadm`,
#' with subregion specification as described in the `studyArea` argument.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
#' @importFrom rstudioapi getActiveProject getSourceEditorContext
setupStudyArea <- function(studyArea, paths, envir = parent.frame(),
                           callingEnv = sys.frame(-2), verbose = getOption("Require.verbose", 1L)) {

  if (missing(paths))
    paths <- list(inputPaths = ".")
  # evalSUB(val = studyArea, valObjName = "paths", envir = envirCur, envir2 = envir)
  studyArea <- evalSUB(studyArea, valObjName = "studyArea", envir2 = envir, envir = callingEnv)
  if (is.language(studyArea)) {
    # studyArea could not be evaluated (e.g. a not-yet-installed package or an
    # unreachable file). evalSUB has already recorded this as a tolerated error
    # in the diagnostic scope and returned the unevaluated expression. Mirror
    # the `...`-argument behaviour: return that expression rather than aborting
    # the whole setup here. The end-of-call diagnostic summary reports it, and
    # `options(SpaDES.project.strict = TRUE)` escalates it to a stop -- keeping
    # studyArea consistent with every other argument instead of hard-stopping.
    messageVerbose("studyArea was not able to be evaluated; returning it ",
                   "unevaluated -- see the setupProject diagnostics summary ",
                   "(set options(SpaDES.project.strict = TRUE) to stop on it).",
                   verbose = verbose)
    return(studyArea)
  }

  if (is(studyArea, "list")) {
    theCall <- quote(getStudyArea(studyArea, paths, verbose = verbose))
    if (requireNamespace("reproducible", quietly = TRUE))
      # Cache doesn't evaluate the `theCall` inside eval, so need .cacheExtra to identify the actual contents
      studyArea <- tryCatch(
        reproducible::Cache(eval(theCall), .cacheExtra = list(studyArea, getStudyArea),
                            omitArgs = c("enclos", "envir"), verbose = verbose,
                            cachePath = paths$cachePath, .functionName = "getStudyArea",
                            useCloud = FALSE,
                            cacheSaveFormat = getOption("reproducible.cacheSaveFormat", "rds")),
        error = function(e) eval(theCall)
      )
    else
      studyArea <- eval(theCall)
  }
  studyArea
}


setupRestart <- function(updateRprofile, paths, name, inProject,
                         Restart = getOption("SpaDES.project.Restart", FALSE),
                         useGit = getOption("SpaDES.project.useGit", FALSE),
                         origGetWd, verbose = getOption("Require.verbose")) {

  # hasRstudioApi(), not isRstudio(): Positron emulates the rstudioapi shims
  # this function relies on, so the restart path is available there too.  The
  # front-ends differ in what counts as "already in the project" -- see below.
  isRstudioLocal <- hasRstudioApi()
  inPositron <- isPositron()
  ideName <- if (isTRUE(inPositron)) "Positron" else "Rstudio"
  if (isTRUE(updateRprofile)) {

    inTmpProject <- inTempProject(paths)
    if (isTRUE(inTmpProject)) {
      warning(.txtUpdateProfileIsTRUE)
    } else {
      if (isRstudioLocal) {
        inCorrectRstudioProj <- isInRstudioProj(name)
        if (!inProject || !inCorrectRstudioProj) { # either wrong IDE project or not in project
          if (isFALSE(Restart)) {
            warning("updateRprofile is TRUE, but the projectPath is not ",
                    if (isTRUE(inPositron)) "the open Positron workspace" else "an Rstudio project",
                    "; thus the .Rprofile won't be read upon restart; ignoring updateRprofile = TRUE. ",
                    "Set `Restart = TRUE` to updateRprofile *and* restart R in that folder so ",
                    ".Rprofile will be read")
          }
        }
      }
    }
  }

  if (!isRstudioLocal) {
    Restart <- FALSE
  }

  if ( (isInteractive() && (isTRUE(Restart) || is.character(Restart)) ) && isRstudioLocal ||
       !(useGit %in% FALSE)) {# getOption("SpaDES.project.Restart", TRUE))

    # on.exit(setwd(origGetWd), add = TRUE)

    pp <- path.expand(paths[["projectPath"]])

    # could be Rstudio project, but not yet a git project;
    #   this happens when a user starts with useGit = FALSE or NULL, then changes to useGit = something
    isGitProject <- is_git_root$testfun[[1]](pp)
    needsToBeGitProject <- !useGit %in% FALSE

    if (!(useGit %in% FALSE) && isRstudioLocal && !inProject && !isGitProject) {
      messageVerbose("Because useGit is TRUE or a character string, changing Restart to TRUE", verbose = verbose)
      Restart = TRUE
    }

    isRstudioProj <- FALSE
    if (isRstudioLocal) {
      # could be rstudio terminal --> which needs own test
      curRstudioProj <- tryCatch(rstudioapi::getActiveProject(), error = function(e) FALSE)
      if (isFALSE(curRstudioProj)) {
        isRstudioLocal <- FALSE
        isRstudioProj <- FALSE
      } else {
        isRstudioProj <- .isCurrentIdeProject(pp, curRstudioProj, inPositron)
      }
    }
    # inProject <- isInProject(name)

    if ((!inProject || !isRstudioProj) || (!isGitProject && needsToBeGitProject)) {
      if (requireNamespace("rstudioapi", lib.loc = paths[["packagePath"]]) && isRstudioLocal ) {
        wasUnsaved <- FALSE
        wasLastActive <- FALSE
        if (!inProject || !isRstudioProj) {
          messageVerbose("... restarting ", ideName, " inside the project",
                         verbose = verbose)
        } else {
          if ( ((!inProject || !isRstudioProj) || !isGitProject))  {
            messageVerbose("... restarting ", ideName, " with git activated, inside the project",
                           verbose = verbose)
          }
        }
        activeFile <- rstudioapi::getSourceEditorContext()$path
        if (!inProject || !isRstudioProj) { # if already in, don't copy active file
          if (!is.character(Restart)) {
            rstudioUnsavedFile <- "~/.active-rstudio-document"

            # getSourceEditorContext() distinguishes three cases:
            #   * NULL          -- no source editor focused (console paste); we
            #                      have to guess what goes in global.R, so warn.
            #   * "" (length 1) -- editor open with an unsaved buffer (e.g. user
            #                      Sourced an untitled script); the buffer's
            #                      content lives in ~/.active-rstudio-document
            #                      and IS the right thing to copy -- no warning.
            #   * a real path   -- saved file; use it as-is.
            if (is.null(activeFile)) {
              activeFile <- rstudioUnsavedFile
              warning("It looks like the user has pasted this code into the console, ",
                      "without having it in a script file; guessing what should be put ",
                      "in the new global.R. If it is incorrect, it will need to be ",
                      "manually corrected.", call. = FALSE)
            } else if (!nzchar(activeFile)) {
              activeFile <- rstudioUnsavedFile
            }
            fe <- file.exists(activeFile)
            wasUnsaved <- identical(activeFile, rstudioUnsavedFile)
            if (isFALSE(fe) || wasUnsaved) {
              if (isTRUE(fe)) {
                newRestart <- file.path(paths[["projectPath"]], "global.R")
                Restart <- activeFile # is absolute
                basenameRestartFile <- basename(newRestart)

                message("Renaming the active, unsaved file: global.R in the new projectPath root")
                wasLastActive <- TRUE
              } else {
                message("There was no 'active-source' file or named Restart file.")
                message("User has requested to restart in a new Rproject; please ")
                message("specify path to the 'global' script (the one that has this setupProject call).")
                message("Please provide name here of that file (e.g., global.R )")
                message("(If it isn't saved, please save it now):")
                Restart <- readline("")
                if (!file.exists(Restart))
                  stop("That file does not exist. Please rerun, specifying the global file. This",
                       " will be copied to the new project folder.")
                basenameRestartFile <- basename(Restart)
              }
            } else {
              Restart <- activeFile
              basenameRestartFile <- basename(Restart)
              wasLastActive <- TRUE
            }
          } else {
            basenameRestartFile <- basename(Restart)
          }

          if (!isAbsolutePath(Restart))
            Restart <- file.path(origGetWd, Restart)
          newRestart <-  file.path(paths[["projectPath"]], basenameRestartFile)

          # Switch to file to save it.  Positron's shims are stricter than
          # RStudio's: `documentSave(id)` is `stopifnot(is.null(id))` (it saves
          # whatever editor is active, via a command) and its navigateToFile()
          # returns no document id, so the id must not be passed on there.
          id <- rstudioapi::navigateToFile(activeFile)
          if (isTRUE(inPositron))
            rstudioapi::documentSave()
          else
            rstudioapi::documentSave(id)
          copied <- file.copy(Restart, newRestart, overwrite = FALSE)


          RHistBase <- ".Rhistory"
          RHist <- file.path(origGetWd, RHistBase)
          if (isTRUE(file.exists(RHist)))
            file.copy(RHist, file.path(pp, RHistBase))
          if (all(copied))
            message(green("copied ", Restart, " to ", newRestart))
          else
            message(blue("Did not copy ", Restart, " to ", newRestart, "; it already exists."))

          # Copy .Rhistory if it exists
          RprofileInOther <- file.path(paths[["projectPath"]], ".Rprofile")
          RestartTmpFileStart <- ".Restart_"
          tempfileInOther <- file.path(paste0(RestartTmpFileStart, basename(tempfile())))

          reopenHook <- .sessionInitHook(inPositron)
          if (is.na(reopenHook)) {
            # Positron before 2026.04 fires no session-init hook, and a project
            # .Rprofile runs before the front-end's UI channel is up, so there
            # is nowhere to put the re-open code. Writing it anyway would leave
            # a `source('.Restart_*')` line and its tempfile in the project
            # that nothing ever runs or cleans up; say what to open instead.
            message(blue(
              "This front-end provides no session-init hook (Positron >= 2026.04 ",
              "is required), so ", basenameRestartFile, " cannot be re-opened ",
              "automatically.\nOnce the new window is up, open:\n  ", newRestart))
          } else {
            isPositronHook <- identical(reopenHook, "positron.session_init")
            # Positron's hook takes `start_type` ("new" / "restart" /
            # "reconnect"); RStudio's takes a `newSession` flag.
            hookArg <- if (isPositronHook) "start_type" else "newSession"
            hookCond <- if (isPositronHook) "identical(start_type, 'new')" else "newSession"
            ideNoun <- if (isPositronHook) "a Positron workspace" else "an RStudio project"

            addToTempFile <- c(paste0("setHook('", reopenHook, "', function(", hookArg, ") {"),
                               paste0("if (", hookCond, ") {"),
                               "# message('Welcome to ', rstudioapi::getVersion())",
                               "}",
                               "ap <- rstudioapi::getActiveProject()",
                               "if (is.null(ap)) ap <- 'No active project'",
                               paste0("message('This is now ", ideNoun,
                                      " and SpaDES.project projectPath: ', ap)"),
                               paste0("message('attempting to re-open ", "last active"[wasLastActive],
                                      " file " , paste0("(named ", basenameRestartFile, ") ")[!wasUnsaved],
                                      "(and saved it as global.R as it was unsaved) "[wasUnsaved], "')"),
                               paste0("try(file.edit('", newRestart, "'), silent = TRUE)"), # next line doesn't always work
                               paste0("rstudioapi::navigateToFile('", newRestart, "')")

            )

            newRprofile <- paste0("source('", tempfileInOther, "')")
            if (file.exists(RprofileInOther)) {
              rl <- readLines(RprofileInOther)
              # Strip stale `source('.Restart_*')` lines (and unlink the orphaned
              # tempfiles) from prior aborted/repeated setupProject runs in this
              # projectPath. Each leftover entry registers a sessionInit hook
              # with action='append', so without this scrub the "This is now an
              # RStudio project..." banner fires once per accumulated hook on the
              # next R restart.
              staleIdx <- grep(paste0("source\\('", RestartTmpFileStart), rl)
              if (length(staleIdx)) {
                staleFiles <- sub(".*source\\('([^']+)'\\).*", "\\1", rl[staleIdx])
                try(unlink(file.path(paths[["projectPath"]], staleFiles)),
                    silent = TRUE)
                rl <- rl[-staleIdx]
              }
              newRprofile <- c(rl, newRprofile)
              # Drop this run's own `source('.Restart_*')` line from the
              # .Rprofile once the hook has fired. The pattern must match the
              # whole `source('.Restart_...')` line: anchoring on "^.Restart_"
              # never matched, which left lineToDel empty -- and
              # `readLns[-integer(0)]` is character(0), i.e. it truncated the
              # project .Rprofile (including the Require::setLibPaths block)
              # instead of removing one line.
              lineNext <- paste0("readLns <- readLines('", RprofileInOther, "')")
              lineToDel <- paste0("lineToDel <- grep(\"source\\\\('", RestartTmpFileStart, "\", readLns)")
              nextLine <- paste0("if (length(lineToDel)) readLns <- readLns[-lineToDel]") # remove source line
              nextLine2 <- paste0("cat(readLns, file = '", RprofileInOther, "', sep = '\n')")
              addToTempFile <- c(addToTempFile, lineNext, lineToDel, nextLine, nextLine2)

            } else {
              addToTempFile <- c(addToTempFile, paste0("unlink('", RprofileInOther, "') # delete this .Rprofile that was created"))

            }
            addToTempFile <- c(addToTempFile, paste0("unlink('", tempfileInOther, "') # delete this file"))

            addToTempFile <- c(addToTempFile,
                               "}, action = 'append'",
                               ")")
            cat(addToTempFile, file = tempfileInOther, sep = "\n")
            cat(newRprofile, file = RprofileInOther, sep = "\n")
          }
        }

      }


      cloned <- FALSE
      if (((!useGit %in% FALSE) && requireNamespace("usethis") && requireNamespace("gh") &&
           requireNamespace("gitcreds")) && cloned %in% FALSE ) {
        setupGitHub(useGit, name, paths, verbose)
        # needGitUserName <- TRUE
        # if (is.character(useGit)) {
        #   if (useGit != "sub") {
        #     needGitUserName <- FALSE
        #     gitUserName <- useGit
        #   }
        # }
        #
        # if (needGitUserName) {
        #   gitUserName <- getGitUserName()
        #   if (!nzchar(gitUserName)) needGitUserName <- FALSE
        #   # mess <- capture.output(
        #   #   type = "message",
        #   #   gitUserNamePoss <- gh::gh_whoami()$login)
        #   # if (is.null(gitUserNamePoss)) {
        #   #   stop(paste(c(mess, "or try gitcreds::gitcreds_set()", "or see usethis::gh_token_help()"), collapse = "\n"))
        #   # }
        #   # messageVerbose(msgNeedGitUserName(gitUserNamePoss), verbose = interactive() * 10)
        #   # gitUserName <- if (interactive()) readline() else gitUserNamePoss
        #   # if (!nzchar(gitUserName)) {
        #   #   gitUserName <- gitUserNamePoss
        #   #   needGitUserName <- FALSE
        #   # }
        #
        # }
        #
        # if (!rprojroot::is_rstudio_project$testfun[[1]](pp)) {
        #   cloned <- checkGithubComCreateOrClone(gitUserName, name, paths, verbose)
        #   # host <- "https://github.com"
        #   # tf <- tempfile2();
        #   # basenameName <- basename(name)
        #   # out <- .downloadFileMasterMainAuth(file.path("https://api.github.com/repos",gitUserName, basenameName),
        #   #                                    destfile = tf, verbose = verbose - 10)
        #   # # The suppressWarnings is for "incomplete final line"
        #   # checkExists <- if (file.exists(tf)) suppressWarnings(readLines(tf)) else "Not Found"
        #   #
        #   # if (any(grepl("Not Found", checkExists))) {
        #   #   usethis::create_project(pp, open = FALSE, rstudio = isRstudio())
        #   # } else {
        #   #   repo <- file.path(host, gitUserName, basenameName)
        #   #   messageVerbose(.messages$gitRepoExistsCloneNowTxt(repo))
        #   #   # messageVerbose(paste0("The github repository already exists: ", repo),
        #   #   #                "\nWould you like to clone it now to ", getwd(), "\nType (y)es or any other key for no: ")
        #   #   out <- if (interactive() && getOption("SpaDES.project.ask", TRUE)) readline() else "yes"
        #   #   if (grepl("y|yes", tolower(out))) {
        #   #     setwd(dirname(getwd()))
        #   #     unlink(basenameName, recursive = TRUE)
        #   #     gert::git_clone(repo, path = basenameName)
        #   #     cloned <- TRUE
        #   #     setwd(paths[["projectPath"]])
        #   #   } else {
        #   #     stop("Can't proceed: either delete existing github repo, change the ",
        #   #          "project name, or change the Github account and try again")
        #   #   }
        #   # }
        # }
        #
        # if (!isFALSE(getOption("SpaDES.project.gitignore", TRUE))) {
        #   igs <- gitIgnoreInitials(paths)
        #   usethis::use_git_ignore(igs)
        #   # gert::git_add(".gitignore")
        #   # gert::git_commit("add more .gitignores")
        # }
        #
        # if (!rprojroot::is_git_root$testfun[[1]](pp)) {
        #   if (needGitUserName) {
        #     messageVerbose(msgNeedGitUserName(gitUserNamePoss), verbose = interactive() * 10)
        #     gitUserName <- readline()
        #   }
        #   if (!nzchar(gitUserName))
        #     gitUserName <- NULL
        #   for (iii in 1:2) {
        #     bbb <- try(usethis::use_git())
        #     if (is(bbb, "try-error")) {
        #       if (any(grepl("user.name", bbb))) {
        #         message("Your git account is missing information; either quit",
        #                 "and set username and email in the git global config, or specify here:",
        #                 "What is your git username: ")
        #         un <- readline()
        #         em <- readline("What is your git email for github.com: ")
        #         usethis::use_git_config(user.name = un, user.email = em)
        #       }
        #     } else {
        #       break
        #     }
        #   }
        #   if (!(exists("gitUserNamePoss", inherits = FALSE)))
        #     gitUserNamePoss <- gh::gh_whoami()$login
        #
        #   gitconf <- gert::git_config()
        #   un2 <- gitconf$value[gitconf$name %in% "user.name"]
        #
        #   if (identical(gitUserName, gitUserNamePoss) || identical(un2, gitUserName) )
        #     gitUserName <- NULL
        #
        #   githubRepoExists <- usethis::use_github(gitUserName) # This will fail if not an organization
        # }
      }
      if (isRstudioLocal) {
        on.exit(rstudioapi::openProject(path = paths[["projectPath"]], newSession = TRUE))
        message("Starting a new ", ideName, " session with projectPath (", green(paths[["projectPath"]]), ") as its root")
        stop_quietly(mess = "Restarting...")
      }
      #} else {
      #  stop("Please open this in a new Rstudio project at ", paths[["projectPath"]])
      #}
    }
  } else {
    if (!Restart %in% FALSE) {
      if (isRstudioLocal)
        messageVerbose("Restart is not FALSE, but this session is not Rstudio, ignoring...",
                       verbose = verbose)
    }
  }
}

setupSpaDES.ProjectDeps <- function(paths,
                                    deps = c("SpaDES.project", "data.table", "Require", "rprojroot", "rstudioapi", "fs"),
                                    prevLibPaths = NULL,
                                    verbose = getOption("Require.verbose")) {

  libs <- c(.libPaths()[1], paths[["packagePath"]])
  # Use find.package() so we locate installed-but-not-loaded packages too
  # (e.g., pak, withr — deps of Require/SpaDES.project that aren't attached).
  # getNamespaceInfo() only works for loaded namespaces and returns "" otherwise,
  # which caused copyPackages() to silently skip those packages.
  # prevLibPaths is the caller's .libPaths() from before setLibPaths() moved
  # the library to the isolated project lib; we need it to find packages that
  # live in the user's default library.
  searchLibs <- unique(c(.libPaths(), prevLibPaths))
  # Close `deps` under its hard dependencies (recursively), using only what is
  # already installed: nothing can be installed into the new library yet, and
  # this must work offline. Copying e.g. processx without ps left the next
  # step failing with ".onLoad failed in loadNamespace() for 'processx'".
  deps <- unique(c(deps, unlist(tools::package_dependencies(
    deps, db = utils::installed.packages(lib.loc = searchLibs),
    which = c("Depends", "Imports", "LinkingTo"), recursive = TRUE))))
  nsPaths <- vapply(deps, FUN.VALUE = character(1),
                    function(pkg) {
                      path <- tryCatch(
                        getNamespaceInfo(pkg, "path"),
                        error = function(err) "")
                      if (!length(path) || !nzchar(path))
                        path <- tryCatch(find.package(pkg, lib.loc = searchLibs, quiet = TRUE),
                                         error = function(err) "")
                      if (length(path) && nzchar(path)) dirname(path) else ""
                    })
  isLoadedLocally <- !names(nsPaths) %in% libs
  nsPaths <- nsPaths[!names(nsPaths) %in% .basePkgs]

  depsAlreadyInstalled <- Map(lib = nsPaths, pkg = names(nsPaths), function(lib, pkg) {
    pths <- file.path(lib, pkg)
    exist <- file.exists(pths)
    ver <- character(length(pths))
    if (any(exist))
      ver[exist] <- DESCRIPTIONFileVersionV(file.path(pths[exist], "DESCRIPTION"))
    if (any(!exist))
      ver[!exist] <- NA
    names(ver) <- pkg
    ver
  })

  inPkgPath <- dir(paths[["packagePath"]], full.names = TRUE)
  needCopy <- which(!names(depsAlreadyInstalled) %in% basename(inPkgPath))

  if (length(needCopy)) {
    pkgs <- names(depsAlreadyInstalled)[needCopy]
    messageVerbose("Copying ", paste(pkgs, collapse = ", "), " packages to ",
                   paths[["packagePath"]][1], "", verbose = verbose)

    # a packagePath of several paths: the first is the new, writable library
    Map(pkg = pkgs, from = nsPaths[needCopy], function(pkg, from) {
      isInstalled <- file.exists(file.path(from, pkg, "Meta", "package.rds"))
      if (isInstalled)
        copyPackages(pkg, from = from, to = paths[["packagePath"]][1], verbose = 0)
    })
    messageVerbose("If you have difficulties, please restart R", verbose = verbose)
  }

  return(invisible())

  # Need to deal with NA, also version differences
  # diffVersion <- Require::setdiffNamed(depsAlreadyInstalled[[1]], depsAlreadyInstalled[[2]])
  # diffs <- names(diffVersion)
  #
  # theNAs <- is.na(depsAlreadyInstalled[[2]])
  # toInstall <- character()
  # toRevInstall <- character()
  # if (any(theNAs)) {
  #   toInstall <- names(theNAs[theNAs])
  # }
  #
  # notNAs <-
  #   Map(dps = depsAlreadyInstalled, function(dps) {
  #     ret <- as.list(as.numeric_version(dps[!theNAs]))
  #   })
  #
  # notNAs <- Require::invertList(notNAs)
  # needUpdate <- unlist(Map(pkg = notNAs, function(pkg) pkg[[1]] > pkg[[2]]), recursive = FALSE)
  # if (any(needUpdate))
  #   toInstall <- unique(c(toInstall, names(needUpdate[needUpdate])))
  #
  # toInstall <- setdiff(toInstall, .basePkgs)
  #
  # needRevUpdate <- unlist(Map(pkg = notNAs, function(pkg) pkg[[1]] < pkg[[2]]), recursive = FALSE)
  # if (any(needRevUpdate))
  #   toRevInstall <- unique(c(toRevInstall, names(needRevUpdate[needRevUpdate])))
  #
  # toRevInstall <- setdiff(toRevInstall, .basePkgs)
  #
  #
  # if (FALSE) { # This is the older, slower way
  #   depsAlreadyInstalled <- dir(paths[["packagePath"]], pattern = paste0(paste0("^", deps, "$"), collapse = "|"))
  #   diffVersion <- Map(dai = depsAlreadyInstalled, function(dai) {
  #     if (file.exists(file.path(paths[["packagePath"]], dai, "DESCRIPTION"))) {
  #       pvLoaded <- packageVersion(dai)
  #       pvLibLoc <- packageVersion(dai, lib.loc = .libPaths()[1])
  #       pvPathsPackagePath <- packageVersion(dai, lib.loc = paths[["packagePath"]])
  #       loadedFrom <- if (identical(pvPathsPackagePath, pvLoaded)) {
  #         "packagePath"
  #       } else {
  #         "libPaths"
  #       }
  #
  #       if (pvLibLoc < pvPathsPackagePath) {# test whether lib loc is lt; so, need to unload; then move from to packagePath; reload
  #         out <- dai
  #       } else if (pvLibLoc > pvPathsPackagePath) { #test whether lib loc is gt; so, need to move to packagePath
  #         out <- list(Package = dai, pvLibLoc, pvPathsPackagePath)
  #       } else {
  #         out <- NULL
  #       }
  #     } else {
  #       out <- NULL
  #     }
  #     out
  #   })
  #   # First check for loaded old version; needs user intervention
  #   needStop <- vapply(diffVersion, function(x) is.character(x), FUN.VALUE = logical(1))
  #   if (any(needStop)) {
  #     pkgsToUpdate <- names(needStop)[needStop]
  #     pkgs <- paste(pkgsToUpdate, collapse = "', '")
  #
  #     stop("\nThe version of ", pkgs, " need updating in the personal library.\n",
  #          "Please restart R and update ", pkgs, ", e.g., using: ",
  #          "\ninstall.packages(c('", pkgs, "'), lib = '", .libPaths()[1],"')")
  #   }
  #   diffVersionNames <- names(diffVersion[!vapply(diffVersion, is.null, FUN.VALUE = logical(1))])
  #   deps <- setdiff(deps, depsAlreadyInstalled)
  #   if (length(diffVersionNames)) {
  #     messageVerbose("Updating ", paste0(diffVersionNames, collapse = ", "), " in paths$packagePath ",
  #                    "because it has been updated in .libPaths()[1]. To turn this updating off, set\n",
  #                    "options(SpaDES.project.updateSelf = FALSE)")
  #     if (!isFALSE(getOption("SpaDES.project.updateSelf")))
  #       deps <- c(deps, diffVersionNames)
  #   }
  # }
  #
  # if (length(toInstall)) {
  #   copyPackages(toInstall, from = .libPaths()[1], to = paths[["packagePath"]], verbose = verbose)
  # }
  # if (length(toRevInstall)) {
  #   copyPackages(toRevInstall, to = .libPaths()[1], from = paths[["packagePath"]], verbose = verbose)
  #   messageVerbose("If you have difficulties, please restart R")
  # }

}

checkNameProjectPathConflict <- function(name, paths) {
  if (!missing(paths)) {
    if (!is.null(paths[["projectPath"]])) {
      paths[["projectPath"]] <- normPath(paths[["projectPath"]])
      prjNmBase <- basename2(paths[["projectPath"]])
      if (!identical(basename(name), prjNmBase) && !is.null(prjNmBase)) {
        warning("both projectPath and name are supplied, but they are not the same; ",
                "these must be the same basename; using projectPath: ", paths[["projectPath"]])
        name <- prjNmBase
      }
    }
  }
  name
}

basename2 <- function (x) {
  if (is.null(x)) {
    NULL
  }
  else {
    basename(x)
  }
}

stripDuplicateFolder <- function(relativeFilePath, path) {
  relativeFilePath <- fs::path_norm(relativeFilePath) # don't want absolute, just consisten /
  path <- fs::path_norm(path) # don't want absolute, just consisten /
  if (isTRUE(startsWith(relativeFilePath, path) %in% TRUE)) {
    path <- dirname(path)
    #comm <- fs::path_common(c(relativeFilePath, path))
    #relativeFilePath <- fs::path_rel(relativeFilePath, comm)
  }
  fs::path_norm(file.path(path, relativeFilePath))
}


parseExpressionSequentially <- function(pp, envs, namedList, verbose) {
  isFun <- FALSE
  envs2 <- lapply(pp, function(p) {
    env <- new.env(parent = tail(envs, 1)[[1]])
    if (isUnevaluatedList(p) || isFALSE(namedList) || is(p, "<-")) {
      # robust to code failures
      # Try whole list first; if fails, then do individual list elements
      withCallingHandlers(for (i in 1:2) {
        safe <- TRUE
        out <- evalListElems(p, envir = env, verbose = verbose)
        if (safe)
          break
      }, message = function(m) {

        missingPkgs <- grepl("there is no package called", m)
        if (any(missingPkgs)) {
          pkgs <- gsub("^.+called \u2018(.+)\u2019.*$", "\\1", m$message)
          pkgs <- gsub("^.+called '(.+)'.*$", "\\1", pkgs)
          messageVerbose(pkgs, " is missing; attempting to install it. ",
                         "\nIf this fails, please add it manually to the `packages` argument",
                         verbose = verbose)
          Require::getCRANrepos(ind = 1)
          repos <- getOption("repos")
          repos <- repos[!duplicated(repos)]
          Require::Install(pkgs, repos = repos)
          safe <<- FALSE
          invokeRestart("muffleMessage")
        }
      })
      isFun <<- isFun || is.function(out) # in case there are some functions, some not; keep status as isFun = TRUE
      if (length(ls(env)) == 0) # the previous line will evaluated assignments e.g., mode <- "development",
        # putting the object `mode` into the env; but if there is no assignment
        # then we need to put the object into the environment
        env$opt <- out
      envs <<- append(envs, list(env))

    }
    env
  })
  if (isTRUE(isFun)) {
    lapply(envs2[-1], function(env) {
      list2env(mget(ls(envir = env), envir = env), envir = envs2[[1]]
      )})
    envs2 <- list(envs2[[1]])
  }
  envs2
}


parseEnvsWithNamedListsSequentially <- function(envs2) {
  os <- list()

  isNamedList <- mapply(env = envs2, function(env) {
    isNamedList <- FALSE
    if (length(ls(env))) {
      obj <- get(ls(env), env)
      if (is(obj, "list"))
        if (!is.null(names(obj)))
          isNamedList <- TRUE
    }
    isNamedList
  }, SIMPLIFY = TRUE)

  if (isTRUE(any(isNamedList))) {
    ll <- Map(env = envs2[isNamedList], function(env) {
      as.list(env)[[1]]
    })
    os <- Reduce(modifyList, ll)
  }
}

mergeOpts <- function(opts, optsFirst, verbose = getOption("Require.verbose", 1L)) {
  b <- opts$updates
  a <- optsFirst$updates
  if (!is.null(b))
    a <- b[a, on = "optionName"]
  if (!is.null(a)) {
    if (NROW(a)) {
      messageVerbose(yellow("  options changed:"), verbose = verbose, verboseLevel = 0)
      if (!is.null(b)) {
        anyNew <- which(unlist(lapply(a$newValue, is.null)))
        if (length(anyNew)) {
          a[anyNew, newValue := i.newValue]
          a[anyNew, oldValue := i.oldValue]
          a[, `:=`(i.newValue = NULL, i.oldValue = NULL)]
        }
      }
      messageDF(a, verbose = verbose)
    }
  } else {
    messageVerbose(yellow("  no options changed"), verbose = verbose, verboseLevel = 0)
  }

  opts$updates <- a
  opts
}

isProjectGitRepo <- function(projectPath, inProject) {
  if (isTRUE(inProject))
    projectPath <- "."
  hasDotGit <- length(dir(pattern = "^\\.git$", path = projectPath, all.files = TRUE)) == 1L
  if (!hasDotGit)
    return(FALSE)
  # A `.git` left by an interrupted `git init` sits on an unborn branch with no
  # commit, so gert::git_branch() returns NULL (the same behaviour relied on in
  # setUpstreamWithTry). Treat that as "not yet a repo" so the commit + push
  # flow completes the creation instead of skipping it because a bare `.git`
  # happens to exist.
  !is.null(tryCatch(gert::git_branch(repo = projectPath), error = function(e) NULL))
}

ignoreAFolder <- function(gitIgnoreFile = ".gitIgnore", folder, projectPath) {
  if (!file.exists(gitIgnoreFile))
    file.create(gitIgnoreFile)
  gi <- readLines(gitIgnoreFile)
  cp <- a <- fs::path_rel(folder, projectPath)
  cachePathGrep <- paste0("^", cp, "(\\/)*", "$")
  if (!any(grepl(cachePathGrep, gi))) {
    cat(cp, file = ".gitIgnore", sep = "\n", append = TRUE)
  }
}

stop_quietly <- function(mess) {
  opt <- base::options(show.error.messages = FALSE)
  on.exit(base::options(opt))
  stop(mess)
}


# Copies, never hard-links: a hard link shares one file between libraries, so a file damaged in
# place in the user's library was damaged in every project library too (2026-11-25).
# Require copies into a 00CLONE-* folder in `to`, then renames, so a failed copy leaves no
# partial package folder.
copyPackages <- function(pkgs, from = .libPaths()[1], to, verbose) {
  messageVerbose("Copying ", paste(pkgs, collapse = ", "), " packages to ",
                 to, "", verbose = verbose)

  if (!identical(normPath(from), to) &&
      (!identical(dirname(normPath(from)), to))) {
    copied <- copyPackageFilesInner(pkgs, fromLib = from, toLib = to)
    failed <- pkgs[!unlist(copied)]
    if (length(failed))
      warning("Could not copy ", paste(failed, collapse = ", "), " from ", from, " into ", to,
              call. = FALSE)
  }
  invisible()
}



getStudyArea <- function(studyArea, paths, verbose = verbose) {
  needRep <- !requireNamespace("reproducible", quietly = TRUE)
  needGeo <- !requireNamespace("geodata", quietly = TRUE)
  if (needRep || needGeo) {
    needs <- c("reproducible"[needRep], "geodata"[needGeo])
    stop("Please install ", paste0(needs, collapse = " and "))
  }

  studyAreaOrig <- studyArea
  if (is.null(studyArea[["country"]]))
    studyArea[["country"]] <- "CAN"
  unnamed <- !nzchar(names(studyArea))
  if (any(unnamed))
    names(studyArea)[unnamed] <- "subregion"

  subregion <- studyArea[["subregion"]]

  studyArea <- append(studyArea, list(path = paths$inputPath))

  geodatCall <- as.call(append(list(geodata::gadm), studyArea))
  geodatCall <- match.call(geodata::gadm, geodatCall)
  geodatCall <- as.call(append(list(geodata::gadm), as.list(geodatCall)[names(geodatCall) %in% formalArgs(geodata::gadm)]))

  studyAreaNoPath <- studyArea[-which(names(studyArea) %in% "path")]
  epsg <- if (!is.null(studyArea$epsg)) paste0("epsg:", studyArea$epsg) else NULL

  studyArea[["epsg"]] <- NULL

  studyAreaOrig <- studyArea
  studyArea <- withCallingHandlers(
    do.call(geodata::gadm, as.list(geodatCall[-1])),
    message = function(m)
      if (grepl("geodata server seems|The geodata server is down for maintenance", m$message)) {
        message("Trying a Google Drive stashed copy")

      }
  )
  if (is.null(studyArea)) {
    if (isTRUE(studyAreaOrig[["country"]] %in% "CAN")) {
      "https://drive.google.com/file/d/1OhYZymGc9VlLg-X0ZlBalBNjDrzT9XtP/view?usp=sharing"
      message("Because the country is Canada, will try manually hosted file that represents level 2 ")
      if (!requireNamespace("reproducible")) stop("Please install `reproducible` to continue with setupStudyArea")
      studyArea <- reproducible::prepInputs(url = "https://drive.google.com/file/d/1DdtWeFYEhSRxXcAaJ_J6i8hP8YbfoC1q/view?usp=drive_link",
                                            destinationPath = paths$inputPath)

      if (!is(studyArea, "SpatVector")) {
        studyArea <- terra::vect(studyArea)
      }

      # otherURL <- "https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/files-fichiers/lpr_000a21a_e.zip"
      # message(otherURL)
      # a <- reproducible::prepInputs(url = otherURL)
      # colnames(a)[which(colnames(a) == "PRENAME")] <- "NAME_2"
    }
  }

  hasSubregion <- grep("subregion", names(studyAreaOrig))
  names(studyAreaOrig)[hasSubregion] <- "NAME_1"
  poss <- setdiff(names(studyAreaOrig), c("country", "level", "path"))
  tos <- c("projectTo", "maskTo", "cropTo", "to")
  poss <- setdiff(poss, tos)
  for (col in poss) {
    saCol <- as.data.frame(studyArea)[[col]]
    greppedNames <- grep(saCol, pattern = studyAreaOrig[[col]], value = TRUE)
    colInSA <- as.data.frame(studyArea)[[col]]
    if (is.null(colInSA)) {
      warning("There is no column ", col, "; ",
              "\nDid you mean one or more of:\n  ", paste(names(studyArea), collapse = "\n  "),
              "\nSkipping subsetting of studyArea by ", col
      )

    } else {
      keep <- which(tolower(colInSA) %in% tolower(greppedNames))
      if (length(keep) == 0) {
        warning(studyAreaOrig[[col]], " does not match any values in ", col,". ",
                "\nDid you mean one or more of:\n  ", paste(colInSA, collapse = "\n  "),
                "\nReturning empty studyArea")
      }
      studyArea <- studyArea[keep, ]
    }
  }

  if (any(names(studyAreaOrig) %in% tos)) {
    if (requireNamespace("reproducible")) {
      tos <- intersect(tos, names(studyAreaOrig))
      studyArea <- do.call(reproducible::postProcessTo, append(list(studyArea), studyAreaOrig[tos]))
    } else {
      message("Cannot project/mask/crop without `reproducible` package")
    }
  }
  # if (requireNamespace("terra")) {
  # studyArea <- studyArea |> terra::project("epsg:4269") # seemed to fail if not in this longlat
  # }
  if (!is.null(epsg))
    if (requireNamespace("terra")) {
      studyArea <- studyArea |> terra::project(epsg)
    } else {
      warning("Could not reproject; need ")
    }
  studyArea
}

checkUseGit <- function(useGit) {
  isTRUE(!(useGit %in% FALSE))
}


#' @importFrom utils browseURL
checkGitRemote <- function(useGit, name, paths, verbose = getOption("Require.verbose", 1L)) {
  # If this function is run, it means that local is not yet a git repo
  # message("Please provide the github account for the repository (without quotes): ")
  # gitUserName <- readline()
  # if (!nzchar(gitUserName))

  gitUserName <- setupGitHub(useGit, name, paths, verbose)
  #
  #   #   stop("Need to supply the account name for the repository (not the repository name)")
  #   gitUserName <- getGitUserName()
  #   if (!nzchar(gitUserName)) needGitUserName <- FALSE
  #
  #   cloned <- checkGithubComCreateOrClone(gitUserName, name, paths, verbose)
  #
  #   # tf <- tempfile()
  #   # urlCheckGit <- file.path("https://api.github.com/repos", gitUserName, name)#, destfile = tf)
  #   # out <- capture.output(type = "message",
  #   #                       outSkip <- try(.downloadFileMasterMainAuth(urlCheckGit, destfile = tf)))
  #   # checkExists <- if (file.exists(tf)) suppressWarnings(readLines(tf)) else "Not Found"
  #   # od <- getwd()
  #   #
  #   # if (isTRUE(any(grepl("cannot open URL", out)) || identical(out, character(0)))) {
  #   #   message(paste0("It looks like the repository does not exist, please  go to github.com, create a new repository for: ",
  #   #                  gitUserName, " repo name: ", name, "; return here, press enter to continue"))
  #   #   browseURL(file.path("https://github.com", paste0(gitUserName, "?tab=repositories")))
  #   #   readline()
  #   #
  #   #   checkPath(paths[["projectPath"]], create = TRUE)
  #   #   setwd(paths[["projectPath"]])
  #   #   on.exit(setwd(od))
  #   #   pp <- path.expand(paths[["projectPath"]])
  #   #
  #   #   if (!requireNamespace("usethis")) stop("Please install usethis")
  #   #
  #   #   bbb <- usethis::use_git()
  #   #   if (isTRUE(bbb)) {
  #   #     usethis::use_github(gitUserName)
  #   #     stop_quietly()
  #   #   }
  #   # } else {
  #   #   messageVerbose(verbose = verbose,
  #   #     .messages$gitRepoExistsCloneNowTxt(repo = file.path(gitUserName, name),
  #   #                                        to = paths[["projectPath"]]))
  #   #
  #   #   # message("It looks like the remote Git repo exists (",,
  #   #   #         "). Would you like to clone it now to ", paths[["projectPath"]], "?")
  #   #   cloneNow <- if (interactive() && getOption("SpaDES.project.ask", TRUE)) readline() else "yes"
  #   #   # cloneNow <- readline("Y or N (if N, this will stop): ")
  #   #   if (startsWith(tolower(cloneNow), "y")) {
  #   #     if (normalizePath(getwd()) == normalizePath(paths[["projectPath"]], mustWork = FALSE)) {
  #   #       stop("Cannot clone into projectPath because it already exists; please delete it; then rerun this.")
  #   #     }
  #   #     projectBase <- dirname(paths[["projectPath"]])
  #   #     dir.create(projectBase, showWarnings = FALSE, recursive = TRUE)
  #   #     setwd(projectBase)
  #   #     on.exit(setwd(od))
  #   #     out <- gert::git_clone(url = file.path("https://github.com", gitUserName, name))
  #   #     # cmd <- paste0("git clone git@github.com:", gitUserName, "/", name)
  #   #     system(cmd)
  #   #     setwd(name)
  #   #     if (length(dir(pattern = ".gitmodules", all.files = T))) {
  #   #       if (nzchar(Sys.which("git2"))) {
  #   #         cmd <- paste0("git submodule init")
  #   #         a <- system(cmd, intern = TRUE)
  #   #         cmd <- paste0("git submodule update --recursive")
  #   #         b <- system(cmd, intern = TRUE)
  #   #       } else {
  #   #         stop("This is not tested; ", .messages$pleaseInstall())
  #   #         gert::git_submodule_init()
  #   #         gert::git_submodule_fetch()
  #   #       }
  #   #     }
  #   #   } else {
  #   #     stop("Please clone the project manually, or choose another account and repository")
  #   #   }
  #   #
  #   # }
  return(gitUserName)
}


makeUpdateRprofileSticky <- function(updateRprofile) {
  if (isTRUE(updateRprofile) && !getOption("Require.updateRprofile") %in% TRUE)
    base::options(Require.updateRprofile = updateRprofile)
}


errorMsgCleaning <- function(mess, valOrig) {
  # mess <- c(paste0(format(valOrig), "\n"), mess)
  mess <- gsub("Error in h.simpleError.msg, call.. : ", "", mess)
  mess <- gsub("Error in eval.{1,3}FUNcaptured.{1,3}, envir = callingEnv.{1,3} : ", "", mess)
  mess <- gsub(paste0("Error in eval.+envir.+ : "), "", mess)
  mess <- gsub("\n", "", mess)
  mess <- paste0(mess, "\n")
  mess
}


#' @author Ceres Barros
extractModName <- function(modules) {
  modNams <- Vectorize(.extractModName, USE.NAMES = FALSE)(modules)
  return(modNams)
}

#' @author Ceres Barros
.extractModName <- function(modules) {
  if (toupper(tools::file_ext(modules)) == "R") {
    stop("Expecting local or GitHub path to the module *folder* not .R file.")
  }

  modNam <- extractPkgName(modules)
  modNam2 <- sub("@[^/]*/?", "", basename(modules))   ## is there something after @Branch/?
  if (modNam != modNam2) {
    modNam <- modNam2
  }
  return(modNam)
}

#' SpaDES.project default .libPaths() directory
#'
#' For a given `name`, this will return the default library for packages.
#'
#' @param name A text string. When used in `setupProject`, this is the `projectName`
#' @export
#' @return
#' A path where the packages will be installed.
.libPathDefault <- function(name) {
  pkgPth <- tools::R_user_dir(package = basename(name), which = "data")
  normalizePath(
    file.path(pkgPth, "packages", version$platform, substr(getRversion(), 1, 3)),
    mustWork = FALSE, winslash = "/")
}



msgNeedGitUserName <- function(gitUserNamePoss) {
  paste0("Please provide the github account if an organization, or press enter ",
         "to use your personal account (",gitUserNamePoss , ") for the repository (without quotes): ")
}



fileRelPathFromFullGHpath <- function(pathGH) {
  ## a ref is anything up to the next "/": a branch, or a tag such as v2.1.0
  m <- gsub("@[^/]+$", "", pathGH)
  m <- gsub("@[^/]+/", "/", m)
  m <- lapply(strsplit(m, "/"), function(r) r[-c(1, length(r))])
  m <- vapply(m, paste, collapse = "/", FUN.VALUE = character(1))
  m
}


simplifyModuleName <- function(modules) {
  modulesSimple1 <- Require::extractPkgName(modules)
  modulesSimple2 <- Require::extractPkgName(unname(modules))
  take1st <- grepl("@", modulesSimple2)
  modulesSimple <- ifelse(take1st, modulesSimple1, modulesSimple2)
  modulesSimple
}

#' Parse a list of (possibly remote) R / config files
#'
#' Convenience helper, intended primarily for interactive use, that parses
#' each file (local path or `github.com` URL with `@branch` notation) into a
#' named list.
#'
#' @inheritParams setupProject
#' @inheritParams setupPaths
#' @param files A vector or list of files to parse. These can be remote github.com files.
#'
#' @details
#' `setupFiles` is a convenience function intended for interactive use to verify the files being parsed.
#' This is similar to `parse`, but each element must be a named list or a named object, such as a function.
#' It uses the same specification for \url{https://github.com}
#' files as `setupProject`, i.e., using `@` for branch.
#'
#' ```
#' setupFiles("PredictiveEcology/PredictiveEcology.org@main/tutos/castorExample/params.R")
#' ```
#'
#' @return
#' `setupFiles` a named list with each element that was parsed.
#'
#' @seealso [setupProject()] for the high-level wrapper, [setup_family] for an overview.
#'
#' @export
setupFiles <- function(files, paths, envir = parent.frame(), verbose = getOption("Require.verbose", 1L)) {
  messageVerbose(yellow(paste0(.txtSettingUp, " and parsing files ...")), verbose = verbose, verboseLevel = 0)
  envirCur = environment()

  if (missing(paths))
    paths <- list(projectPath = normalizePath(".", mustWork = FALSE, winslash = "/"))

  pathsSUB <- substitute(paths) # must do this in case the user passes e.g., `list(modulePath = file.path(paths[["projectPath"]]))`
  paths <- evalSUB(val = pathsSUB, valObjName = "paths", envir = envirCur, envir2 = envir)
  outs <- parseFileLists(files, paths = paths, envir = envir)
  outs
}

assignDefaults <- function(checkDefaults = c("Restart", "useGit", "setLinuxBinaryRepo", "standAlone", "updateRprofile", "overwrite"),
                           env = parent.frame()) {
  defaults <- spadesProjectOptions()
  lapply(checkDefaults, function(def) {
    if (is.null(get(def, envir = env, inherits = FALSE)))
      assign(def, defaults[[paste0("SpaDES.project.", def)]], envir = env)
  })
}

.messages <- list()
.messages$pleaseInstall <- function() {
  "please install git command line e.g., git for Windows"
}

## setupProject() used to `git pull` every existing module clone on every call; since this
## version it pulls only for `(HEAD)` or a `(>= x)` that the clone fails
.messages$notPulled <- function(specs) {
  paste0("Existing module clone(s) not pulled: ", paste(specs, collapse = ", "), ".\n",
         "setupProject() no longer runs `git pull` on module clones every time. ",
         "Add (HEAD) to a module to get the previous behaviour, e.g., \"", specs[1], " (HEAD)\"")
}
.messages$gitRepoExistsCloneNowTxt <- function(repo, to = getwd()) {
  paste0("The github repository already exists: ", repo,
         "\nWould you like to clone it now to ", to, "\nType (y)es or any other key for no: ")
}



gitIgnoreInitials <- function(paths) {
  if (isTRUE(getOption("SpaDES.project.gitignore", TRUE))) {
    igs1 <- c(".Rproj.user", ".Rhistory",
              ".Rdata", ".RData", ".secret", ".secrets", ".Rprofile", ".Restart*")
    prjP <- paths[["projectPath"]]
    igs <- c("cachePath", "inputPath", "outputPath", "packagePath", "rasterPath", "terraPath", "scratchPath")
    # unlist(lapply()), not vapply(): packagePath may be several libraries (?devLibrary)
    igs <- unlist(lapply(igs, function(ig) {
      igRel <- if (!is.null(paths[[ig]])) {
        rel <- as.character(fs::path_rel(paths[[ig]], prjP))
        rel[startsWith(rel, "..")] <- ""
        rel
      } else {
        ig
      }
      igRel
    }))
    igs <- igs[nzchar(igs)]
    igs <- c(igs, igs1)
  } else {
    igs <- getOption("SpaDES.project.gitignore", TRUE)
  }
}

argsCanGoAnywhere <- c("params", "studyArea", "studyAreaReporting", "times", "defaultDots")

DEFAULT <- "DEFAULT"

studyAreaName2 <- function(projectPath, studyArea = NULL, rasterToMatch = NULL,
                           params = NULL, verbose = getOption("Require.verbose")) {
  if (!is.null(studyArea) && !requireNamespace("reproducible", quietly = TRUE))
    stop("Please install `reproducible` to continue with setupStudyArea")
  sa  <- if (!is.null(studyArea))     reproducible::.robustDigest(studyArea)
  rtm <- if (!is.null(rasterToMatch)) paste0(terra::ncell(rasterToMatch), "pix")

  san <- paste0(basename(projectPath), sa, rtm, collapse = "_")
  messageVerbose("Setting .studyAreaName to be ", san, " because it is not supplied by user in params$.global", verbose = verbose)
  params <- Require::modifyList2(params, list(.globals = list(.studyAreaName = san)))
  params

}


checkGithubComCreateOrClone <- function(gitUserName, name, paths, verbose) {
  cloned <- FALSE
  pp <- path.expand(paths[["projectPath"]])
  basenameName <- basename(name)
  tf <- tempfile2();
  out <- .downloadFileMasterMainAuth(file.path(apiGithubDotCom, "repos", gitUserName, basenameName),
                                     destfile = tf, verbose = verbose - 10)
  # The suppressWarnings is for "incomplete final line"
  checkExists <- if (file.exists(tf)) suppressWarnings(readLines(tf)) else "Not Found"

  if (any(grepl("Not Found", checkExists))) {
    pg <- try(usethis::proj_get(), silent = TRUE)
    if (nchar(pg) > 0) {
      usethis::proj_set(pp, force = TRUE)
      # pg <- usethis::proj_activate(pp) # will restart session
    }
    usethis::create_project(pp, open = FALSE, rstudio = isRstudio())
  } else {
    repo <- .gh_url(gitUserName, basenameName)
    messageVerbose(.messages$gitRepoExistsCloneNowTxt(repo, to = pp))
    out <- if (isInteractive() && getOption("SpaDES.project.ask", TRUE)) readline() else "yes"
    if (grepl("y|yes", tolower(out))) {
      .connectExistingRepo(repo, pp)
      submods <- gert::git_submodule_list(repo = pp)
      Map(nam = submods$name, function(nam) gert::git_submodule_init(nam, repo = pp))
      Map(nam = submods$name, function(nam) gert::git_submodule_fetch(nam, repo = pp))
      cloned <- TRUE
      setwd(paths[["projectPath"]])
    } else {
      stop("Can't proceed: either delete existing github repo, change the ",
           "project name, or change the Github account and try again")
    }
  }
  cloned
}



## Make `pp` a working copy of the existing repository at `url`, on its default branch,
## without removing anything already in `pp` (e.g., the global.R that Restart copied there).
## A local file the repository also has would be overwritten: stop, naming it, and leave
## `pp` as it was. The check uses a bare clone in a temporary folder, so nothing is written
## to `pp` until it passes (deleting a just-made .git fails on Windows while git holds it open).
.connectExistingRepo <- function(url, pp) {
  tmp <- tempfile2()
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  gert::git_clone(url, path = tmp, bare = TRUE, verbose = FALSE)
  br <- gert::git_branch(repo = tmp)
  clash <- gert::git_ls(repo = tmp, ref = br)$path
  clash <- clash[file.exists(file.path(pp, clash))]
  if (length(clash))
    stop("These files in ", pp, " are also in ", url, ": ", paste(clash, collapse = ", "),
         "\nMove them out of ", pp, " and rerun; the repository's copies will be used.",
         call. = FALSE)
  gert::git_init(pp)
  gert::git_remote_add(url, name = "origin", repo = pp)
  gert::git_fetch("origin", repo = pp, verbose = FALSE)
  ref <- paste0("origin/", br)
  gert::git_branch_create(br, ref = ref, checkout = TRUE, repo = pp)
  gert::git_branch_set_upstream(ref, branch = br, repo = pp)
  invisible(br)
}

getGitUserName <- function() {
  # options(usethis.protocol = "ssh")
  mess <- capture.output(
    type = "message",
    gitUserNamePoss <- gh::gh_whoami()$login)
  if (is.null(gitUserNamePoss)) {
    stop(paste(c(mess, "or try gitcreds::gitcreds_set()", "or see usethis::gh_token_help()"), collapse = "\n"))
  }
  messageVerbose(msgNeedGitUserName(gitUserNamePoss), verbose = isInteractive() * 10)
  gitUserName <- if (isInteractive()) readline() else gitUserNamePoss
  if (!nzchar(gitUserName)) {
    gitUserName <- gitUserNamePoss
    # needGitUserName <- FALSE
  }
  list(gitUserName = gitUserName, gitUserNamePoss = gitUserNamePoss)
}


# TRUE iff `pp` is not already a git working copy, so GitHub must be checked
# for an existing repository. An `.Rproj` file does not count: RStudio makes
# one when the folder is opened, and skipping the check then sent the project
# to use_github(), which fails with "Repo ... already exists".
.shouldOfferClone <- function(pp) {
  !rprojroot::is_git_root$testfun[[1]](pp)
}

# Build the canonical github HTTPS URL for an account / repo pair.
# Factored out so tests can mock it with a local file:// path.
.gh_url <- function(acct, repo) {
  paste0("https://github.com/", acct, "/", repo)
}

## A "/" after "@" in a module or file spec can be part of the branch (`@feature/x`) or start a
## subfolder (`@development/modules/scfmRegime`); the text cannot say which. Git does not
## allow a branch `a` beside a branch `a/b`, so at most one leading run of the segments
## after "@" is a branch: find it, and write its "/" as "%2F", which Require's
## splitGitRepo() decodes and the other spec parsers read as one segment.
## Unchanged: specs with no "/" after "@" or already holding "%2F". With a subfolder
## before "@" (`Acct/repo/sub@fix/x`), all of the ref is the branch. With `isFile`, the
## last segment is a file name, never part of the branch, so `@branch/file.R` is left alone.
## The branch lists are tried in order, stopping at the first that matches, so the
## network is used only when nothing local does: a clone of the repo under `modulePath`
## (its local and remote-tracking branches), the list kept for this R session, the list
## kept on disk from an earlier session, then `git ls-remote` (skipped offline or
## without git), whose list is kept for later. Specs are left alone when no list matches
## and the remote can't be listed.
.escapeSlashBranches <- function(modules, isFile = FALSE, modulePath = NULL) {
  hasSlashRef <- grepl("^[^@ ]+@[^ /]+/", modules) & !grepl("%2F", modules, ignore.case = TRUE)
  if (!any(hasSlashRef)) return(modules)
  canList <- !isTRUE(getOption("Require.offlineMode")) && nzchar(Sys.which("git"))
  modules[hasSlashRef] <- vapply(modules[hasSlashRef], function(spec) {
    beforeAt <- sub("@.*$", "", spec)
    afterAt <- sub("^[^@]*@", "", spec)
    ref <- sub(" .*$", "", afterAt) # a version spec follows a space
    versionPart <- substring(afterAt, nchar(ref) + 1L)
    segs <- strsplit(ref, "/", fixed = TRUE)[[1]]
    if (!isFile && length(strsplit(beforeAt, "/", fixed = TRUE)[[1]]) > 2L)
      return(paste0(beforeAt, "@", paste(segs, collapse = "%2F"), versionPart))
    nCand <- length(segs) - isFile # how many leading segments could be the branch
    if (nCand < 2L) return(spec)
    gr <- lapply(splitGitRepo(beforeAt)[c("acct", "repo")], unlist)
    key <- paste0(gr$acct, "/", gr$repo)
    prefixes <- vapply(seq_len(nCand), function(k) paste(segs[seq_len(k)], collapse = "/"), "")
    sources <- list(
      function() .cloneRefs(gr$acct, gr$repo, modulePath),
      function() .keptRefs(key),
      function() if (canList) .keepRefs(key, .remoteRefs(gr$acct, gr$repo)))
    hit <- integer()
    listed <- NULL
    for (src in sources) {
      refs <- src()
      if (is.null(refs)) next
      hit <- c(which(prefixes %in% refs$heads), which(prefixes %in% refs$tags))
      if (length(hit)) break
      listed <- refs
    }
    if (!length(hit)) {
      ## no list could be had, or a commit then a subfolder: leave it to the fetch
      if (is.null(listed) || grepl("^[0-9a-f]{7,40}$", segs[1])) return(spec)
      near <- listed$heads[startsWith(listed$heads, segs[1])]
      stop(call. = FALSE, "No branch or tag of ", key, " matches '", ref, "' in spec '", spec, "'",
           if (length(near)) paste0("; branches starting with '", segs[1], "': ",
                                    paste(near, collapse = ", ")))
    }
    k <- hit[1]
    paste0(beforeAt, "@", paste(segs[seq_len(k)], collapse = "%2F"),
           if (k < length(segs)) paste0("/", paste(segs[-seq_len(k)], collapse = "/")),
           versionPart)
  }, character(1), USE.NAMES = FALSE)
  modules
}

## The branches and tags of an existing clone of `acct/repo` under `modulePath` (where
## setupModules(useGit = TRUE) puts it): its local branches plus those it knows on the
## remote. NULL when there is no such clone, or its remote is another repository.
.cloneRefs <- function(acct, repo, modulePath) {
  if (!length(modulePath) || !requireNamespace("gert", quietly = TRUE)) return(NULL)
  path <- file.path(whichModulePath(repo, modulePath), repo)
  if (!file.exists(file.path(path, ".git"))) return(NULL)
  tryCatch({
    rem <- gert::git_remote_list(repo = path)
    sameRepo <- rem$url == .gh_url(acct, repo) |
      grepl(paste0("[/:]", acct, "/", repo, "(\\.git)?/?$"), rem$url, ignore.case = TRUE)
    if (!any(sameRepo)) return(NULL)
    bl <- gert::git_branch_list(repo = path)
    remPrefix <- paste0("^(", paste(rem$name[sameRepo], collapse = "|"), ")/")
    list(heads = unique(c(bl$name[bl$local], sub(remPrefix, "", grep(remPrefix, bl$name[!bl$local], value = TRUE)))),
         tags = gert::git_tag_list(repo = path)$name)
  }, error = function(e) NULL)
}

## A remote's branch list, kept for the R session (`.pkgEnv$remoteRefs`) and on disk
## (`.refsFile()`) for later sessions. `.keepRefs()` returns `refs`.
.keptRefs <- function(key) {
  refs <- .pkgEnv$remoteRefs[[key]]
  if (is.null(refs)) {
    f <- .refsFile(key)
    refs <- if (length(f) && file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
    if (!is.null(refs)) .pkgEnv$remoteRefs[key] <- list(refs)
  }
  refs
}
.keepRefs <- function(key, refs) {
  if (is.null(refs)) return(NULL)
  .pkgEnv$remoteRefs[key] <- list(refs)
  f <- .refsFile(key)
  if (length(f))
    try(silent = TRUE, {
      dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
      saveRDS(refs, f)
    })
  refs
}
## In Require's GitHub cache folder; NULL if it can't be found.
.refsFile <- function(key) {
  d <- tryCatch(utils::getFromNamespace("RequireGitHubCacheDir", "Require")(),
                error = function(e) NULL)
  if (length(d)) file.path(d, "branchLists", paste0(sub("/", "@", key, fixed = TRUE), ".rds"))
}

## The branch and tag names of a remote repository, or NULL if it can't be listed.
.remoteRefs <- function(acct, repo) {
  ## no credential prompt for a private or missing repo. Not system2(env = ): on
  ## Windows that puts "GIT_TERMINAL_PROMPT=0" on git's command line.
  oldPrompt <- Sys.getenv("GIT_TERMINAL_PROMPT", unset = NA)
  Sys.setenv(GIT_TERMINAL_PROMPT = "0")
  on.exit(if (is.na(oldPrompt)) Sys.unsetenv("GIT_TERMINAL_PROMPT")
          else Sys.setenv(GIT_TERMINAL_PROMPT = oldPrompt))
  out <- suppressWarnings(tryCatch(
    system2("git", c("ls-remote", "--heads", "--tags", shQuote(.gh_url(acct, repo))),
            stdout = TRUE, stderr = FALSE),
    error = function(e) NULL))
  if (!length(out) || !is.null(attr(out, "status"))) return(NULL)
  refs <- sub("\\^\\{\\}$", "", sub("^\\S+\\s+refs/", "", out))
  list(heads = sub("^heads/", "", grep("^heads/", refs, value = TRUE)),
       tags = unique(sub("^tags/", "", grep("^tags/", refs, value = TRUE))))
}

## Is `ref` a commit (a hex SHA, full or abbreviated) of the repository in the working
## directory, rather than a branch name?
.isCommitRef <- function(ref) {
  if (!grepl("^[0-9a-f]{7,40}$", ref)) return(FALSE)
  bl <- gert::git_branch_list()
  !ref %in% ifelse(bl$local, bl$name, sub("^[^/]+/", "", bl$name)) && # "origin/x" is branch x

    !is(try(gert::git_commit_info(ref), silent = TRUE), "try-error")
}

## Check out a branch, or a commit (detached; gert has no detached checkout).
.checkoutRef <- function(ref) {
  if (.isCommitRef(ref)) {
    if (!identical(system2("git", c("checkout", "--quiet", "--detach", ref)), 0L))
      stop("Could not check out commit ", ref)
  } else {
    gert::git_branch_checkout(ref)
  }
}

# Dedup a `splitGitRepo()` output ($acct / $repo / $br / $versionSpec, each a
# list keyed by repo name with possibly-duplicate keys) by taking the LAST
# occurrence per repo name.  This makes a user's explicit module spec
# override an earlier dependency-driven default with the same repo name.
# Emits a single "overriding ..." message per repo when a real override
# happens, so the user knows which acct/branch won.
.dedupGitSplitLastWins <- function(gs, modules,
                                    verbose = getOption("Require.verbose", 1)) {
  if (is.null(gs) || !length(gs$acct)) return(gs)
  keys <- names(gs$acct)
  if (!anyDuplicated(keys)) return(gs)

  keep <- !duplicated(keys, fromLast = TRUE)
  losers <- which(!keep)
  for (k in unique(keys[losers])) {
    idxs <- which(keys == k)
    last <- idxs[length(idxs)]
    others <- setdiff(idxs, last)
    chosen <- paste0(gs$acct[[last]], "/", gs$repo[[last]], "@", gs$br[[last]])
    discarded <- vapply(others,
      function(i) paste0(gs$acct[[i]], "/", gs$repo[[i]], "@", gs$br[[i]]),
      character(1L))
    # `splitGitRepo()` keys by repo name only, so several distinct SpaDES
    # modules living in subfolders of one repo (e.g.
    # `PredictiveEcology/scfm@development/modules/scfmIgnition`) all share
    # the key `scfm` and look like duplicates here, even though they
    # resolve to the identical acct/repo@branch.  That isn't an override --
    # the repo is just cloned once -- so don't warn about it.
    if (all(discarded == chosen)) next
    messageVerbose(
      "Module '", k, "' is specified ", length(unique(c(chosen, discarded))),
      " times in `modules`; using the last one (", chosen,
      ") and dropping: ", paste(unique(discarded[discarded != chosen]), collapse = ", "),
      verbose = verbose
    )
  }

  for (fld in names(gs)) {
    gs[[fld]] <- gs[[fld]][keep]
  }
  gs
}

setupGitHub <- function(useGit, name, paths, verbose) {
  pp <- path.expand(paths[["projectPath"]])

  needGitUserName <- TRUE
  if (is.character(useGit)) {
    if (useGit != "sub") {
      needGitUserName <- FALSE
      gitUserName <- useGit
    }
  }

  if (needGitUserName) {
    gitUserNames <- getGitUserName()
    gitUserName <- gitUserNames$gitUserName
    gitUserNamePoss <- gitUserNames$gitUserNamePoss
    if (!nzchar(gitUserName)) needGitUserName <- FALSE
  }

  if (.shouldOfferClone(pp)) {
    cloned <- checkGithubComCreateOrClone(gitUserName, name, paths, verbose)
  }

  if (!isFALSE(getOption("SpaDES.project.gitignore", TRUE))) {
    igs <- gitIgnoreInitials(paths)
    usethis::use_git_ignore(igs)
    # gert::git_add(".gitignore")
    # gert::git_commit("add more .gitignores")
  }

  if (!rprojroot::is_git_root$testfun[[1]](pp)) {
    # if (needGitUserName) {
    #   messageVerbose(msgNeedGitUserName(gitUserNamePoss), verbose = interactive() * 10)
    #   gitUserName <- readline()
    # }
    if (!nzchar(gitUserName))
      gitUserName <- NULL

    moduleFiles <- dir(paths$modulePath, recursive = TRUE)
    if (length(moduleFiles)) {
      messageVerbose("It seems there are already module files; to clone these from github, ",
                     "these need to be removed first. Would you like to remove these now? Y or N ")
      removeModules <- readline()
      if (startsWith(tolower(removeModules), "y"))
        unlink(paths$modulePath, recursive = TRUE)
      else
        stop("Please either remove modules from ", paths[["modulePath"]], " or set useGit = FALSE")
    }
    # Pre-init the repo and point HEAD at refs/heads/main so the project doesn't
    # inherit git's historical default of "master" (which then mismatches GitHub's
    # default "main"). gert::git_init() doesn't expose a `branch` argument, but a
    # fresh repo has no commits yet, so overwriting .git/HEAD is safe.
    # usethis::use_git() below detects the existing repo and skips its own init.
    try({
      gert::git_init(path = pp)
      writeLines("ref: refs/heads/main", file.path(pp, ".git", "HEAD"))
    }, silent = TRUE)
    gitEvalWithGitConfigOnError(quote(usethis::use_git()))
    # for (iii in 1:2) {
    #   gitEvalWithGitConfigOnError <- function(expr, tryError)
    #   bbb <- try(usethis::use_git())
    #   gitConfigOnError(tryError)
    #   if (is(bbb, "try-error")) {
    #     if (any(grepl("user.name", bbb))) {
    #       message("Your git account is missing information; either quit",
    #               "and set username and email in the git global config, or specify here:",
    #               "What is your git username: ")
    #       un <- readline()
    #       em <- readline("What is your git email for github.com: ")
    #       usethis::use_git_config(user.name = un, user.email = em, scope = "project")
    #     }
    #   } else {
    #     break
    #   }
    # }
    # mess captures messages from gh::gh_whoami(); when gitUserNamePoss is
    # already set by an earlier call (above), the capture is skipped, so the
    # downstream grepl() needs a safe default to avoid "object 'mess' not found".
    mess <- character()
    if (!(exists("gitUserNamePoss", inherits = FALSE)))
      mess <- capture.output(type = "message",
                     gitUserNamePoss <- gh::gh_whoami()$login)

    if (isTRUE(any(grepl("No personal access", mess)))) {
      gert::git_config_global_set("credential.helper", "store")
      message(mess)
      hasCredentials <- try(gitcreds::gitcreds_get(url = "https://github.com", use_cache = TRUE, set_cache = TRUE))
      if (is(hasCredentials, "try-error"))
        usethis::gh_token_help()
    }
    # git config --global credential.helper store

    # These sometimes work; but not if this is just being created now
    gitconf <- try(gert::git_config(), silent = TRUE)
    un2 <- try(gitconf$value[gitconf$name %in% "user.name"], silent = TRUE)

    if (identical(gitUserName, gitUserNamePoss) || identical(un2, gitUserName) )
      gitUserName <- NULL

    # Needs initial commit
    file.create(".ignoreMe")
    gert::git_add(".ignoreMe")
    try(gert::git_commit("Initial Commit"))

    mainMaster <- c("main", "master")
    if (isFALSE(gert::git_branch() %in% mainMaster)) {
      for (mm in mainMaster) {
        gbc <- try(gert::git_branch_checkout(mm))
        if (!is(gbc, "try-error"))
          break
      }
    }
    if (identical(gert::git_branch(), "master")) {
      try(gert::git_branch_move("master", "main"))
    }


    githubRepoExists <- usethis::use_github(gitUserName)
  }
  gitUserName
}



## The last of `mods` that is in repository `repo`: the spec the user wrote for it.
.specOfRepo <- function(mods, repo) {
  mods <- mods[extractPkgName(mods) %in% repo]
  if (length(mods)) mods[length(mods)] else NA_character_
}

## Bring a module's existing clone (the working directory) to what `modSpec` asks, pulling only when
## it asks for it, so that local work is not touched by every run:
##  * no version spec, on the requested branch: nothing (a "(HEAD)" branch, or none, is the current one);
##  * another branch: check it out and pull; a failed pull is a message, with git's words;
##  * "(HEAD)": pull; a failed pull (local edits it would overwrite, ...) stops, with git's words;
##  * "(>= x)": nothing if the local version meets it; else pull, and stop if it still does not;
##  * a commit: as setUpstreamWithTry().
.updateModuleClone <- function(split, curBr, modSpec = NA_character_, verbose = getOption("Require.verbose")) {
  if (length(split$br) && .isCommitRef(split$br))
    return(setUpstreamWithTry(split, curBr, verbose = verbose))
  modName <- split$repo
  isHEAD <- extractVersionNumber(modSpec) %in% "HEAD"
  if (identical(split$br, "HEAD")) split$br <- curBr
  pulled <- FALSE
  pullIt <- function(mustWork) {
    gpull <- try(gert::git_pull(), silent = TRUE)
    if (is(gpull, "try-error")) { # a branch checked out from a remote may have no upstream yet
      try(gert::git_branch_set_upstream(paste0("origin/", split$br), branch = split$br), silent = TRUE)
      gpull <- try(gert::git_pull(), silent = TRUE)
    }
    if (is(gpull, "try-error")) {
      err <- paste0("Module ", modName, ": git pull failed: ", conditionMessage(attr(gpull, "condition")))
      if (mustWork) stop(err, call. = FALSE) else message(err)
    }
    pulled <<- TRUE
  }
  hasVersion <- !is.na(modSpec) && !isHEAD && !is.na(extractVersionNumber(modSpec))
  versionOK <- function() {
    checkModuleVersion(data.table(moduleFullName = modSpec, versionSpec = extractVersionNumber(modSpec),
                                  modPath = dirname(getwd()), sufficient = NA, hasVersionSpec = TRUE),
                       verbose = -1)
  }

  if (!identical(split$br, curBr)) {
    split <- setUpstreamWithTry(split, curBr, verbose = verbose, pull = FALSE)
    if (!identical(split$br, curBr)) # the checkout worked
      pullIt(mustWork = isHEAD || hasVersion)
  } else if (isHEAD) {
    pullIt(mustWork = TRUE)
  } else if (hasVersion && !versionOK()$sufficient) {
    pullIt(mustWork = TRUE)
  } else if (!hasVersion && !isHEAD) {
    attr(split, "notPulled") <- TRUE # gitFetch() says once that these were not pulled
  }
  if (hasVersion && pulled) {
    chk <- versionOK()
    if (!chk$sufficient)
      stop("Module ", modName, " is version ", chk$version, ", after pulling its branch '", split$br,
           "'; ", modSpec, " needs ", chk$inequ, " ", chk$versionSpec, call. = FALSE)
  }
  split
}

## With `pull = FALSE` the branch is checked out (and found, if need be, on other remotes) but not pulled:
## .updateModuleClone() pulls, and reports a failure.
setUpstreamWithTry <- function(split, curBr = NULL, verbose = getOption("Require.verbose"), pull = TRUE) {
  if (is.null(curBr))
    curBr <- gert::git_branch()
  # A freshly initialised repo with no commits yet sits on an "unborn" branch:
  # gert::git_branch() returns NULL, so there is no branch name and nothing to
  # fetch, pull, or set an upstream for. Bail out cleanly rather than letting the
  # length-0 branch name blow up the `split$br %in% masterMain` test below.
  if (length(curBr) == 0L || isTRUE(is.na(curBr)) || !nzchar(curBr))
    return(split)
  # A commit pin: no branch to pull or track. Move to it if not already there.
  if (length(split$br) && .isCommitRef(split$br)) {
    if (!startsWith(gert::git_info()$commit, split$br))
      .checkoutRef(split$br)
    return(split)
  }
  for (trySetUpstream in 1:2) {

    if (!identical(split$br, curBr)) {
      try(gert::git_fetch(), silent = TRUE)
      gbc <- try(gert::git_branch_checkout(split$br), silent = TRUE)
      if (is(gbc, "try-error")) {
        # Default fetch only hits the upstream of the current branch, so a
        # branch that lives on a different remote, or one whose configured
        # refspec is restricted (common for submodule-style clones that
        # only track a single branch), won't be brought into the ref
        # namespace.  For each configured remote, force a full-refspec
        # fetch so every remote branch becomes a remote-tracking ref.
        remotes <- tryCatch(gert::git_remote_list(),
                            error = function(e) NULL)
        if (!is.null(remotes) && nrow(remotes) > 0L) {
          for (rm in remotes$name) {
            full_rs <- paste0("+refs/heads/*:refs/remotes/", rm, "/*")
            ok <- tryCatch({
              gert::git_fetch(remote = rm, refspec = full_rs); TRUE
            }, error = function(e) FALSE)
            if (!ok)
              try(gert::git_fetch(remote = rm), silent = TRUE)
          }
        }
        gbc <- try(gert::git_branch_checkout(split$br), silent = TRUE)
        # Last-resort fallback: if gert still can't find the branch, use
        # the system `git` binary, which is more permissive about ref
        # discovery (handles edge-case submodule configs gert / libgit2
        # sometimes mishandle).
        if (is(gbc, "try-error") && nzchar(Sys.which("git"))) {
          if (!is.null(remotes) && nrow(remotes) > 0L) {
            for (rm in remotes$name) {
              try(system2("git",
                          c("fetch", rm,
                            paste0("+refs/heads/*:refs/remotes/", rm, "/*")),
                          stdout = FALSE, stderr = FALSE),
                  silent = TRUE)
            }
          }
          sys_co <- suppressWarnings(
            system2("git", c("checkout", split$br),
                    stdout = FALSE, stderr = FALSE))
          if (identical(sys_co, 0L)) gbc <- TRUE
        }
      }
      if (is(gbc, "try-error") && !is.null(split$acct) && !is.null(split$repo)) {
        # Still missing -- the branch may live on a github fork the working
        # copy doesn't know about yet.  We have $acct/$repo from the modules
        # spec, so build the canonical https URL, add it as a named remote
        # (skipping if any existing remote already points at the same URL),
        # fetch, and retry.  This is the "switch a submodule's origin to a
        # fork on demand" path.
        fork_url <- .gh_url(split$acct, split$repo)
        existing <- tryCatch(gert::git_remote_list(),
                             error = function(e) NULL)
        already <- !is.null(existing) &&
                   any(existing$url == fork_url |
                       existing$url == paste0(fork_url, ".git"))
        if (!already) {
          # Pick a remote name that doesn't collide with an existing one.
          # `<acct>` is the natural choice (e.g. "eliotmcintire"); fall back
          # to "fork-<acct>" if that's already taken.
          rname <- split$acct
          if (!is.null(existing) && rname %in% existing$name)
            rname <- paste0("fork-", split$acct)
          add_ok <- tryCatch({
            gert::git_remote_add(url = fork_url, name = rname); TRUE
          }, error = function(e) FALSE)
          if (add_ok) {
            messageVerbose("Added remote '", rname, "' -> ", fork_url,
                           " (looking for branch '", split$br, "')",
                           verbose = verbose)
            full_rs <- paste0("+refs/heads/*:refs/remotes/", rname, "/*")
            try(gert::git_fetch(remote = rname, refspec = full_rs),
                silent = TRUE)
            gbc <- try(gert::git_branch_checkout(split$br), silent = TRUE)
          }
        } else {
          # The fork URL was already configured under some name -- the
          # earlier "fetch every remote with full refspec" loop should
          # already have refreshed it; one last checkout attempt.
          gbc <- try(gert::git_branch_checkout(split$br), silent = TRUE)
        }
      }
      if (is(gbc, "try-error")) {
        # Still missing -- emit an actionable message listing what IS
        # available so the user knows whether to push from a fork, fix a
        # typo, or pick an existing branch.  Then fall through with the
        # current branch so the rest of setupProject can continue.
        avail_local <- tryCatch(gert::git_branch_list(local = TRUE)$name,
                                error = function(e) character(0))
        avail_remote <- tryCatch({
          all_br <- gert::git_branch_list()$name
          unique(sub("^[^/]+/", "", grep("/", all_br, value = TRUE)))
        }, error = function(e) character(0))
        repo_loc <- tryCatch(getwd(), error = function(e) "<unknown>")
        messageVerbose(
          "Branch '", split$br, "' not found locally or on any remote of ",
          repo_loc, ".",
          "\n  Local branches : ", paste(avail_local,  collapse = ", "),
          "\n  Remote branches: ", paste(avail_remote, collapse = ", "),
          "\nFix: push the branch from your fork, correct the branch name in ",
          "your `modules` spec, or pick an existing branch.",
          verbose = verbose
        )
        split$br <- curBr   # carry on with whatever's currently checked out
        return(split)
      }
      reportBranch <- FALSE
      # The checkout succeeded -- update curBr so the loop's pull/upstream
      # logic doesn't try to "switch branches" again on iteration 2 (it
      # would hit the same gpull/set_upstream errors a second time).
      curBr <- split$br
    }
    if (!pull) break
    gpull <- try(gert::git_pull(), silent = TRUE)
    if (is(gpull, "try-error")) {
      setUpstreamTry <- try(
        gert::git_branch_set_upstream(paste0("origin/", split$br),
                                       branch = split$br),
        silent = TRUE)
      masterMain <- c("master", "main")
      if (is(setUpstreamTry, "try-error"))
        if (length(split$br) && split$br %in% masterMain) {
          newBr <- setdiff(masterMain, split$br)
          messageVerbose("It looks like the repo: ", split$repo, " does not have a branch: ", split$br,
                         "\ntrying ", newBr, "\nTo remove this message, change the reqested branch.",
                         verbose = verbose)
          split$br <- newBr
        }
      # system(paste0("git branch --set-upstream-to=origin/", split$br, " ", split$br))
    } else {
      break
    }
  }
  split
}


.txtNoPackageCalled <- "there is no package called"



convertHTTPsToGH <- function(url) {
  if (length(url) > 1) {
    return(vapply(url, convertHTTPsToGH, FUN.VALUE = character(1)))
  }
  hasHTTP <- startsWith(url, "http")
  if (any(hasHTTP)) {
    isGHwHTTPS <- startsWith(url, rawGithubDotCom)
    isGHwRepo <- startsWith(url, githubDotCom)
    if (any(isGHwHTTPS)) {
      optSplit <- strsplit(url[isGHwHTTPS], split = "/")
      o <- unlist(lapply(optSplit, function(o)
        file.path(o[4], paste0(o[5], "@", o[8]))))
      url[isGHwHTTPS] <- o

    } else if (any(isGHwRepo)) {
      tmp <- gsub(githubDotCom, "", url[isGHwRepo])
      tmp <- gsub("\\.git", "", tmp)

      optSplit <- strsplit(tmp, split = "/")
      hasBranch <- unlist(lapply(optSplit, function(x) grepl("@", x)))
      o <- unlist(lapply(optSplit, function(o)
        file.path(o[1], paste0(o[2]))))
      if (!any(hasBranch)) o <- paste0(o, "@", "main")
      url[isGHwRepo] <- o
    } else {
      stop("Currently, can only accept GitHub urls")
    }
  }
  url
}



githubDotCom <- "https://github.com"
rawGithubDotCom <- "https://raw.githubusercontent.com"
apiGithubDotCom <- "https://api.github.com"


messageDirExistsButNotAGitFolder <- function(localPath) {
  message(localPath, " exists, but it is not a git repository: cannot clone the submodule\n",
          "Would you like to delete this folder and re-initiate the submodule?")
}

readLineYoNDelFolder <- function() {
  substr(tolower(readline("Y(es) or N(o)? ")), start = 1, stop = 1)
}


cleanUpFailedGitSubrepo <- function(projectPath, modPath, localPath, localPathRelative) {
  .removeCloneRemnants(projectPath, localPath, localPathRelative)
}

## TRUE if `path` is a git repository of its own (not a folder in another one) with a commit.
## An interrupted clone leaves a `.git` with no commit, which is not one.
.isUsableClone <- function(path) {
  info <- try(gert::git_info(repo = path), silent = TRUE)
  !is(info, "try-error") && !is.na(info$commit) &&
    identical(normPath(info$path), normPath(path))
}

## Remove what a failed or interrupted clone of a module left: its folder and, when the module
## is a submodule of the project, its registration (.gitmodules, .git/config, the index) and its
## git directory. Without all of these, the next clone stops ("already exists", "attempt to
## reinitialize"). A git directory that holds commits is renamed, not deleted.
.removeCloneRemnants <- function(projectPath, localPath, localPathRelative) {
  unlink(localPath, recursive = TRUE, force = TRUE)
  if (!dir.exists(file.path(projectPath, ".git")))
    return(invisible())
  gm <- file.path(projectPath, ".gitmodules")
  if (file.exists(gm)) {
    rl <- readLines(gm)
    block <- cumsum(grepl("^\\s*\\[", rl)) # 0: lines before the first section
    mine <- tapply(trimws(rl), block, function(b)
      any(b %in% c(sprintf('[submodule "%s"]', localPathRelative),
                   paste0("path = ", localPathRelative))))
    writeLines(rl[!block %in% as.numeric(names(mine)[mine])], gm)
  }
  for (key in c("url", "active", "branch"))
    try(gert::git_config_set(paste0("submodule.", localPathRelative, ".", key), NULL,
                             repo = projectPath), silent = TRUE)
  try(gert::git_rm(localPathRelative, repo = projectPath), silent = TRUE)
  gitDir <- file.path(projectPath, ".git", "modules", localPathRelative)
  if (dir.exists(gitDir)) {
    head <- try(gert::git_info(repo = gitDir)$commit, silent = TRUE)
    if (!is(head, "try-error") && !is.na(head)) {
      kept <- paste0(gitDir, ".bak-", format(Sys.time(), "%Y%m%d%H%M%S"))
      file.rename(gitDir, kept)
      message("Kept the git directory of ", localPathRelative, ", which holds commits, as ", kept)
    } else {
      unlink(gitDir, recursive = TRUE, force = TRUE)
    }
  }
  invisible()
}


dirExistsButNotAGitFolder <- function(projectPath, modPath, localPath, localPathRelative) {
  messageDirExistsButNotAGitFolder(localPath)
  delFolder <- readLineYoNDelFolder()
  if (identical("y", delFolder)) {
    cleanUpFailedGitSubrepo(projectPath, modPath, localPath, localPathRelative)
  } else {
    stop("Please address the git problem manually, i.e., no .git folder, but it is a git repository")
  }
}

gitEvalWithGitConfigOnError <- function(expr, tryError, envir = parent.frame()) {
  # `expr` is evaluated in the CALLER's frame. Without this it went to
  # try(eval(expr)), whose parent.frame() is this function's own frame, so an
  # expression referring to anything caller-local was invisible to it. Both
  # existing call sites pass fully-qualified calls -- quote(usethis::use_git()),
  # quote(gert::git_commit_all(...)) -- which resolve the same either way, so
  # this changes nothing for them and removes the trap for future ones.
  force(envir)
  for (iii in 1:2) {
    bbb <- try(eval(expr, envir))
    # gitConfigOnError(tryError)
    if (is(bbb, "try-error")) {
      if (any(grepl("user.name", bbb))) {
        message("Your git account is missing information; either quit",
                "and set username and email in the git global config, or specify here:",
                "What is your git username: ")
        un <- readline()
        em <- readline("What is your git email for github.com: ")
        usethis::use_git_config(user.name = un, user.email = em, scope = "project")
      }
    } else {
      break
    }
  }
}


errorIfTooLong <- function(stStart, val, tryError = list("")) {
  stEnd <- Sys.time()
  if (difftime(stEnd, stStart, units = "secs") > 1) {
    errMsg <- paste(paste(c("In:", paste(capture.output(val), sep = "\n"), tryError[[1]]), sep = "\n"), "\n")
    errMsg <- paste(errMsg, collapse = "")
    errMsg <- gsub("\\n[ ]+\\n$", "", errMsg)
    stop(errMsg, call. = FALSE)
    tryAgain <- FALSE # if it takes a long time to fail (>2seconds, then it should be a fail)
  }
}

pathsOverrideIfInTemp <- function(paths, defaultsSPO, override = c("inputPath", "cachePath")) {
  # First check if entire projectPath is also in temp; then skip override if it is:
  # Use fs::path_has_parent for robust cross-platform check (avoids issues with
  # Windows root not being "/" and Require's nested tempdir sessions)
  projInTemp <- tryCatch(
    fs::path_has_parent(paths$projectPath, tempdir()),
    error = function(e) {
      # Fallback: compare basename of common path (original approach)
      ppCommonWithTmpdir <- fs::path_common(c(paths$projectPath, tempdir()))
      identical(basename(ppCommonWithTmpdir), basename(tempdir()))
    }
  )
  if (isTRUE(projInTemp))
    return(invisible())

  for (ovr in override) {
    if (isTRUE(any(grepl("cache", ovr)))) {
      optionPath <- paste0("reproducible.", ovr)
    } else {
      optionPath <- paste0("spades.", ovr)
    }
    if (!is.null(getOption(optionPath))) {
      # Check if the option path is inside tempdir using fs::path_has_parent
      optInTemp <- tryCatch(
        fs::path_has_parent(getOption(optionPath), tempdir()),
        error = function(e) {
          # Fallback: use dirname-of-common approach, but handle Windows root
          commonWithTmpdir <- fs::path_common(c(getOption(optionPath), tempdir()))
          commonParent <- dirname(commonWithTmpdir)
          !identical(commonParent, "/") && !grepl("^[A-Za-z]:/?$", commonParent)
        }
      )
      if (isTRUE(optInTemp) && is.null(paths[[ovr]])) {
        message("getOption(reproducible.cachePath) was already set to a folder in the tempdir();\n",
                "--> Changing this to SpaDES.project default: ", defaultsSPO[[optionPath]])
        list(defaultsSPO[[optionPath]]) |>
          setNames(optionPath) |> base::options()
      }
    }
  }
}


#' Key for the "identical package requirements" shortcut in `setupPackages()`
#'
#' Digest inputs: the requested package specs as given, the name, version and (GitHub)
#' `RemoteSha` of each requested package and its recursive hard dependencies
#' (Depends, Imports, LinkingTo) as installed in `libPaths`, plus `libPaths`,
#' `standAlone` and the R version. Unrelated packages in the library do not matter.
#'
#' @return A list, or `NULL` if any requested package or dependency is not installed
#'   (Require must run).
#' @keywords internal
#' @noRd
.requireKey <- function(specs, requirePkgNames, standAlone, libPaths) {
  specs <- unique(c(as.character(unlist(specs)), as.character(unlist(requirePkgNames))))
  specs <- specs[nzchar(specs)]
  pkgs <- unique(Require::extractPkgName(specs))
  libs <- unique(normalizePath(c(libPaths, .Library.site, .Library), mustWork = FALSE))
  libs <- libs[dir.exists(libs)]
  ip <- utils::installed.packages(lib.loc = libs, fields = "RemoteSha", noCache = TRUE)
  ip <- ip[!duplicated(ip[, "Package"]), , drop = FALSE] # first library on the path wins
  if (!all(pkgs %in% ip[, "Package"])) return(NULL)
  deps <- tools::package_dependencies(pkgs, db = ip, which = c("Depends", "Imports", "LinkingTo"),
                                      recursive = TRUE)
  allPkgs <- sort(unique(c(pkgs, unlist(deps, use.names = FALSE))))
  allPkgs <- setdiff(allPkgs, "R")
  if (!all(allPkgs %in% ip[, "Package"])) return(NULL)
  ## a version spec the library does not meet (e.g., the package was loaded, so Require could not
  ## replace it) must never be recorded as satisfied, nor match a recorded key
  vs <- Require::extractVersionNumber(specs)
  hasVs <- !is.na(vs)
  if (any(hasVs)) {
    inst <- ip[match(Require::extractPkgName(specs[hasVs]), ip[, "Package"]), "Version"]
    met <- Require::compareVersion2(inst, vs[hasVs], Require::extractInequality(specs[hasVs]))
    if (!all(met %in% TRUE)) return(NULL)
  }
  ipSub <- ip[match(allPkgs, ip[, "Package"]), c("Package", "Version", "RemoteSha"), drop = FALSE]
  list(specs = sort(specs), installed = unname(ipSub), libPaths = libPaths, standAlone = standAlone,
       R = R.version.string)
}

.requireKeyHash <- function(key)
  reproducible::CacheDigest(list(key))$outputHash

# The record of `key` is a cache entry whose cacheId is the key's hash, so clearCache() removes it.
# It is looked up by that cacheId, which reads only that entry. A lookup by userTags reads every
# entry's metadata, which took 55 minutes on a 520,000-entry cache from a cold disk, at the start
# of every job.
.requireKeyIsKnown <- function(key, cachePath = getOption("reproducible.cachePath")) {
  sc <- reproducible::showCache(cachePath, cacheId = .requireKeyHash(key), verbose = -1)
  NROW(sc) > 0L
}

# Record `key` in the reproducible cache
.requireKeyRecord <- function(key) {
  reproducible::Cache((function(x) {x})(key), cacheId = .requireKeyHash(key),
                      .functionName = "checkIfNeedRequire", userTags = "requireKey", verbose = -1)
  invisible(NULL)
}

## `studyArea` from `studyAreaReporting` (SpaDES.core::studyAreaFromReporting(), PredictiveEcology/SpaDES.core#551)
.studyAreaFromReporting <- function(studyAreaReporting, modules, paths, params = list()) {
  if (!.hasStudyAreaFns())
    stop("studyAreaReporting needs a SpaDES.core that has studyAreaFromReporting(); please update SpaDES.core",
         call. = FALSE)
  ## Looked up, not `SpaDES.core::`: CRAN's SpaDES.core (3.3.0) lacks it, and R CMD check
  ## warns about a `::` to an object a declared dependency does not export.
  saFromReporting <- getExportedValue("SpaDES.core", "studyAreaFromReporting")
  saFromReporting(studyAreaReporting, unname(modules), path = paths[["modulePath"]],
                  params = .studyAreaParams(params))
}

## `params` as setupProject() holds them (a list); anything else: none
.studyAreaParams <- function(params) if (is.list(params)) params else list()

## setupProject() evaluates params, studyArea, studyAreaReporting, times and the dots in the order
## written, except that params moves to just before studyAreaReporting. Stop, saying what to move,
## when that order breaks an argument: params using one written between the two (or a studyArea
## made later), or anything before studyAreaReporting using the studyArea made from it.
.studyAreaArgOrder <- function(remainingArgs, makesStudyArea, exprs) {
  sarPos <- match("studyAreaReporting", remainingArgs)
  if (is.na(sarPos)) return(remainingArgs)
  parPos <- match("params", remainingArgs)
  if (!is.na(parPos)) {
    after <- c(if (parPos > sarPos) remainingArgs[sarPos:(parPos - 1L)],
               if (makesStudyArea) "studyArea")
    used <- intersect(.varsUsed(exprs[["params"]]), after)
    if (length(used))
      stop("params cannot use ", paste(used, collapse = ", "), ": setupProject() evaluates params ",
           "before studyAreaReporting, so that a .studyAreaExpectsBuffer in params sets the buffer",
           call. = FALSE)
    if (parPos > sarPos) {
      remainingArgs <- append(remainingArgs[-parPos], "params", after = sarPos - 1L)
      sarPos <- sarPos + 1L
    }
  }
  if (makesStudyArea)
    for (a in setdiff(remainingArgs[seq_len(sarPos - 1L)], "params"))
      if ("studyArea" %in% .varsUsed(exprs[[a]]))
        stop(a, " uses studyArea, which setupProject() makes from studyAreaReporting; ",
             "put ", a, " after studyAreaReporting", call. = FALSE)
  remainingArgs
}

## The variable names an expression reads; the `name` in `x$name` or `x@name` is not one
.varsUsed <- function(expr) {
  if (is.name(expr)) return(as.character(expr))
  if (!is.call(expr)) return(character())
  if (identical(expr[[1]], as.name("$")) || identical(expr[[1]], as.name("@")))
    return(.varsUsed(expr[[2]]))
  unique(unlist(lapply(as.list(expr), .varsUsed)))
}

.hasStudyAreaFns <- function()
  requireNamespace("SpaDES.core", quietly = TRUE) &&
    exists("studyAreaFromReporting", envir = asNamespace("SpaDES.core"), inherits = FALSE) &&
    "params" %in% names(formals(getExportedValue("SpaDES.core", "studyAreaFromReporting")))
