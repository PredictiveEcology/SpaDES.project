## Test environments

* local: Ubuntu 24.04.4 LTS, R 4.6.1 -- `R CMD check --as-cran` on the built tarball, with only CRAN packages installed
* win-builder: R-devel, R-release, R-oldrelease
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

* The project library defaults to `tools::R_user_dir(<project>, "data")`.
* Examples, vignettes and tests write only under `tempdir()` and restore
  `.libPaths()`, options and the working directory.
* Examples that need the internet are in `\donttest{}`; tests that need it use
  `skip_on_cran()`.
* `\dontrun{}` is kept on 7 pages whose code cannot run on a check machine:
  `experimentTmux()` (needs a 'tmux' server), `experimentSBATCH()` and
  `experimentGroups` (submit jobs to a 'Slurm' cluster), `experimentFuture()` and
  `experimentFutureList()` (start long-running background R workers, optionally on
  other machines over 'ssh'), `tmuxRefreshQueueStatus()` (inspects live 'tmux'
  panes), and `scenario_family` (reads a job queue from a Google Sheet, which
  needs sign-in). Every other example runs, some in `\donttest{}`.
* About 60 exported pages have no example. They are the parts of the job-queue
  system above (launching, monitoring and killing workers; uploading, indexing
  and downloading run archives on Google Drive) and the inner `setup*()` steps
  that `setupProject()` calls. An example for these would need a cluster, 'tmux'
  or a Google account. `setupProject()`, `setupFunctions()`, `setupPaths()` and
  the path, scenario and metadata helpers have runnable examples.
* No code runs `sudo`. For a remote worker host, the package checks which system
  libraries are missing and prints the `apt-get` command for the user to run.
* `utils::installed.packages()` is used twice, each time restricted to the
  project's own libraries (`lib.loc`), because the full dependency database is
  needed: `tools::package_dependencies(db = )` to close a package set under its
  dependencies, and the `RemoteSha` field to tell whether installed GitHub
  packages are the ones requested.
