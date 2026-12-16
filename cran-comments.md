## Test environments

* local: Ubuntu 24.04.4 LTS, R 4.6.1 -- `R CMD check --as-cran` on the built tarball, with only CRAN packages installed
* win-builder: R-devel (2026-12-14 r91093), R-release (4.6.2), R-oldrelease (4.5.3)
* GitHub Actions: Ubuntu (R devel, release, oldrel-1, oldrel-2), Windows (devel, release, oldrel-1, oldrel-2), macOS (release)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* "McIntire", "et" and "al", flagged as possibly misspelled in DESCRIPTION, are the
  author names in the reference McIntire et al. (2022) <doi:10.1111/ele.13994>.

## Notes for the reviewer

SpaDES.project sets up a 'SpaDES' simulation project. Its main function,
`setupProject()`, does on request what a user would otherwise do by hand at the
top of a project script: create the project folders, fetch modules from GitHub,
install the packages those modules need into a project-specific library, and set
the options the modules need. These changes to the session (`.libPaths()`,
working directory, options) are the purpose of the function, are listed in
`?setupProject` under "Side effects", and `teardownProject()` reverses them.

* `projectPath` defaults to the working directory, because a project script is
  normally run from its project folder; this is the standard use of the package.
  Examples, vignettes and tests pass a folder under `tempdir()`.
* The project library defaults to `tools::R_user_dir(<project>, "data")`, or to a
  folder under `projectPath` when the project is inside `tempdir()`. Two caches
  use `tools::R_user_dir("SpaDES.project", "cache")` so they survive a restart:
  study-area boundaries downloaded by `setupStudyArea()`, and module lists from
  `listModules()`.
* Examples, vignettes and tests write only under `tempdir()` and restore
  `.libPaths()`, options and the working directory.
* Examples that need the internet are in `\donttest{}`; tests that need it use
  `skip_on_cran()`. The plotting example (`?plotting`) is all in `\donttest{}`;
  its time is mostly loading 'terra', 'leaflet' and 'raster'.
* `\dontrun{}` is kept on 10 pages whose code cannot run on a check machine, or
  not in reasonable time: it needs a 'tmux' server (`experimentTmux()`, `?tmux`, `?statusCalculate_family`),
  a 'Slurm' cluster (`experimentSBATCH()`, `experimentGroups`), long-running
  background R workers, optionally on other machines over 'ssh'
  (`experimentFuture()`, `?experimentHelpers`), or a Google sign-in to read a
  job queue or upload to Drive (`scenario_family`, `?queue-peek`), or a
  download from the GADM server, which took up to 10 minutes to send a 241 KB
  file in our checks (`plotSAs()`, on `?plotting`). Every other example runs,
  some in `\donttest{}`.
* 8 exported pages have no example: the package overview, the `simLists` class
  and its methods, two overview pages (`experiment_family`, `experimentStatus`)
  that link to pages with examples, and `tmuxMirrorQueueToSheets()`, which needs
  a Google sign-in.
* `utils::getFromNamespace()` is used for 10 internal functions of 'Require' and
  one of 'SpaDES.core' (`.fillInSimInit`). Both packages have the same
  maintainer as SpaDES.project, and these functions are kept in step with it.
* No code runs `sudo`. For a remote worker host, the package checks which system
  libraries are missing and prints the `apt-get` command for the user to run.
  It writes to `~/.Rprofile`, `~/.Renviron` or git's credential store on that
  host only with consent: `options(SpaDES.project.remoteHomeWrites = TRUE)`, or
  "y" when an interactive session asks.
* `utils::installed.packages()` is used twice, each time restricted to the
  project's own libraries (`lib.loc`), because the full dependency database is
  needed: `tools::package_dependencies(db = )` to close a package set under its
  dependencies, and the `RemoteSha` field to tell whether installed GitHub
  packages are the ones requested.
