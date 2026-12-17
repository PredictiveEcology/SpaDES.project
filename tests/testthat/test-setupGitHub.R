# Tests for the two recent setupGitHub-related fixes:
#
# 1. .shouldOfferClone() should return FALSE when the project path is
#    already a git working copy, even without an .Rproj file -- so
#    setupGitHub() doesn't prompt "would you like to clone it now to
#    <pp>?" and then stop with "Can't proceed:" when the user (correctly)
#    answers "no".
#
# 2. setUpstreamWithTry() should switch to a branch that lives on a
#    non-default remote (e.g. a fork) by walking every configured remote
#    after a default `git_fetch()` doesn't bring it in.

testthat::test_that(".shouldOfferClone is FALSE for an existing git repo (no .Rproj)", {
  testthat::skip_if_not_installed("gert")
  testthat::skip_if_not_installed("rprojroot")

  td <- tempfile("git-only"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  gert::git_init(td)
  testthat::expect_true(file.exists(file.path(td, ".git")))
  testthat::expect_false(file.exists(file.path(td, paste0(basename(td), ".Rproj"))))

  testthat::expect_false(SpaDES.project:::.shouldOfferClone(td))
  testthat::expect_true(rprojroot::is_git_root$testfun[[1]](td))
})

testthat::test_that(".shouldOfferClone is TRUE for an Rproj path with no .git", {
  testthat::skip_if_not_installed("rprojroot")
  # an .Rproj (RStudio makes one when the folder is opened) is not a git
  # repository: GitHub must still be checked, or use_github() later fails
  # with "Repo ... already exists"

  td <- tempfile("rproj-only"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  writeLines("Version: 1.0\n", file.path(td, paste0(basename(td), ".Rproj")))

  testthat::expect_true(SpaDES.project:::.shouldOfferClone(td))
  testthat::expect_true(rprojroot::is_rstudio_project$testfun[[1]](td))
})

testthat::test_that(".shouldOfferClone is TRUE for an empty directory", {
  td <- tempfile("empty"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  testthat::expect_true(SpaDES.project:::.shouldOfferClone(td))
})

testthat::test_that(".dedupGitSplitLastWins lets a later modules entry override an earlier one for the same repo", {
  testthat::skip_if_not_installed("Require")

  mods <- c("FOR-CAST/NRV_summary@main",
            "PredictiveEcology/NRV_summary@modsForFireSense")
  gs <- SpaDES.project:::splitGitRepo(mods)
  # Pre-fix bug: invertList silently first-wins on duplicate keys, so
  # both output slots got `FOR-CAST` and unique() collapsed to one
  # FOR-CAST entry.  After the fix, the LAST occurrence wins.
  out <- Require::invertList(
    SpaDES.project:::.dedupGitSplitLastWins(gs, mods, verbose = -1)
  )

  testthat::expect_length(out, 1L)
  testthat::expect_named(out, "NRV_summary")
  testthat::expect_identical(out[[1L]]$acct, "PredictiveEcology")
  testthat::expect_identical(out[[1L]]$br,   "modsForFireSense")
})

testthat::test_that(".dedupGitSplitLastWins is a no-op when there are no duplicate repo names", {
  testthat::skip_if_not_installed("Require")
  mods <- c("PredictiveEcology/Biomass_core@main",
            "PredictiveEcology/NRV_summary@modsForFireSense")
  gs <- SpaDES.project:::splitGitRepo(mods)
  out <- SpaDES.project:::.dedupGitSplitLastWins(gs, mods, verbose = -1)
  testthat::expect_length(out$acct, 2L)
  testthat::expect_setequal(names(out$acct), c("Biomass_core", "NRV_summary"))
})

testthat::test_that(".dedupGitSplitLastWins is quiet for several child modules in one repo", {
  testthat::skip_if_not_installed("Require")
  # `splitGitRepo()` keys these all by repo name `scfm`, so they look like
  # duplicates -- but they resolve to the identical acct/repo@branch (the
  # repo is just cloned once), so no "is specified N times" message.
  mods <- file.path("PredictiveEcology/scfm@development/modules",
                    c("scfmDataPrep", "scfmIgnition", "scfmEscape",
                      "scfmSpread", "scfmDiagnostics"))
  gs <- SpaDES.project:::splitGitRepo(mods)
  testthat::expect_silent(
    out <- SpaDES.project:::.dedupGitSplitLastWins(gs, mods, verbose = 1)
  )
  testthat::expect_length(out$acct, 1L)
  testthat::expect_identical(out$acct[[1L]], "PredictiveEcology")
  testthat::expect_identical(out$br[[1L]], "development")
})

testthat::test_that(".shouldOfferClone is FALSE when both .git and .Rproj exist", {
  testthat::skip_if_not_installed("gert")
  td <- tempfile("both"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  gert::git_init(td)
  writeLines("Version: 1.0\n", file.path(td, paste0(basename(td), ".Rproj")))
  testthat::expect_false(SpaDES.project:::.shouldOfferClone(td))
})

testthat::test_that("setUpstreamWithTry switches to a branch only available on a non-default remote", {
  testthat::skip_if_not_installed("gert")
  testthat::skip_if(.Platform$OS.type != "unix", "git plumbing test relies on POSIX paths")

  td <- tempfile("forkpath"); dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # 1. Build an "origin" bare repo that only has `main`, and a "fork" bare
  #    repo that has `main` plus a `feature-branch` we want to check out.
  origin_bare <- file.path(td, "origin.git")
  fork_bare   <- file.path(td, "fork.git")
  gert::git_init(origin_bare, bare = TRUE)
  gert::git_init(fork_bare,   bare = TRUE)

  # 2. Seed both bare repos by pushing from a throwaway working copy.
  seed <- file.path(td, "seed"); dir.create(seed)
  gert::git_init(seed)
  gert::git_config_set("user.email", "test@example.com", repo = seed)
  gert::git_config_set("user.name",  "test",             repo = seed)
  writeLines("hi", file.path(seed, "README.md"))
  gert::git_add("README.md", repo = seed)
  gert::git_commit("init", repo = seed)
  default_br <- gert::git_branch(repo = seed)   # whatever gert chose ("main" or "master")
  gert::git_remote_add(url = origin_bare, name = "origin", repo = seed)
  gert::git_remote_add(url = fork_bare,   name = "fork",   repo = seed)
  gert::git_push("origin", refspec = paste0("refs/heads/", default_br), repo = seed)
  gert::git_push("fork",   refspec = paste0("refs/heads/", default_br), repo = seed)

  # Add the fork-only branch and push it ONLY to the fork.
  gert::git_branch_create("feature-branch", repo = seed)
  gert::git_branch_checkout("feature-branch", repo = seed)
  writeLines("feature\n", file.path(seed, "feature.txt"))
  gert::git_add("feature.txt", repo = seed)
  gert::git_commit("feat", repo = seed)
  gert::git_push("fork", refspec = "refs/heads/feature-branch", repo = seed)

  # 3. Clone from origin (the default remote) -- this clone does NOT see
  #    `feature-branch` until we add the fork as a remote.
  work <- file.path(td, "work")
  gert::git_clone(origin_bare, path = work)
  gert::git_remote_add(url = fork_bare, name = "fork", repo = work)

  # 4. Switch into the working copy and call the real setUpstreamWithTry.
  origDir <- getwd(); on.exit(setwd(origDir), add = TRUE)
  setwd(work)
  curBr <- gert::git_branch()                # default branch
  split <- list(br = "feature-branch", repo = "work")
  out <- SpaDES.project:::setUpstreamWithTry(split, curBr = curBr, verbose = -1)

  # The walk-every-remote fallback should have fetched the fork and
  # checked out feature-branch.  HEAD now points at it.
  testthat::expect_identical(gert::git_branch(), "feature-branch")
  testthat::expect_identical(out$br, "feature-branch")
})

testthat::test_that("setUpstreamWithTry adds a fork remote on demand when split has $acct/$repo", {
  testthat::skip_if_not_installed("gert")
  testthat::skip_if(.Platform$OS.type != "unix")

  td <- tempfile("forkadd"); dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # Set up TWO bare repos and seed each: origin has only `main`, fork has
  # `main` + `feature-branch`.  The working copy will be cloned from
  # origin and the fork will NOT yet be a remote -- setUpstreamWithTry
  # has to add it itself using $acct + $repo.
  origin_bare <- file.path(td, "origin.git")
  fork_bare   <- file.path(td, "fork.git")
  gert::git_init(origin_bare, bare = TRUE)
  gert::git_init(fork_bare,   bare = TRUE)

  seed <- file.path(td, "seed"); dir.create(seed)
  gert::git_init(seed)
  gert::git_config_set("user.email", "t@e", repo = seed)
  gert::git_config_set("user.name",  "t",   repo = seed)
  writeLines("hi", file.path(seed, "README.md"))
  gert::git_add("README.md", repo = seed)
  gert::git_commit("init", repo = seed)
  default_br <- gert::git_branch(repo = seed)
  gert::git_remote_add(url = origin_bare, name = "origin", repo = seed)
  gert::git_remote_add(url = fork_bare,   name = "fork",   repo = seed)
  gert::git_push("origin", refspec = paste0("refs/heads/", default_br), repo = seed)
  gert::git_push("fork",   refspec = paste0("refs/heads/", default_br), repo = seed)
  gert::git_branch_create("feature-branch", repo = seed)
  gert::git_branch_checkout("feature-branch", repo = seed)
  writeLines("f\n", file.path(seed, "feature.txt"))
  gert::git_add("feature.txt", repo = seed)
  gert::git_commit("feat", repo = seed)
  gert::git_push("fork", refspec = "refs/heads/feature-branch", repo = seed)

  # Working copy: cloned from origin, fork NOT added.  setUpstreamWithTry
  # only knows the fork's location via split$acct / split$repo (which is
  # what splitGitRepo() puts there).  We point that to the bare path via
  # a stubbed acct -- in real use, paste0("https://github.com/", acct,
  # "/", repo) would be the fork URL.  For the test, we stub the URL
  # construction by mocking acct/repo to point at our local bare repo.
  work <- file.path(td, "work")
  gert::git_clone(origin_bare, path = work)

  # Stub the SpaDES.project::.gh_url helper so the "fork URL" the
  # production code asks gert to add is our local bare-repo path.
  # In real use, .gh_url("STUB_ACCT", "STUB_REPO") would return
  # "https://github.com/STUB_ACCT/STUB_REPO".
  testthat::local_mocked_bindings(
    .gh_url = function(acct, repo) fork_bare,
    .package = "SpaDES.project"
  )

  origDir <- getwd(); on.exit(setwd(origDir), add = TRUE)
  setwd(work)
  curBr <- gert::git_branch()
  split <- list(br = "feature-branch", acct = "STUB_ACCT", repo = "STUB_REPO")
  out <- SpaDES.project:::setUpstreamWithTry(split, curBr = curBr, verbose = -1)

  testthat::expect_identical(gert::git_branch(), "feature-branch")
  # The new remote was added under the acct name.
  remotes <- gert::git_remote_list()
  testthat::expect_true("STUB_ACCT" %in% remotes$name)
})

testthat::test_that("setUpstreamWithTry returns gracefully (no stop) when branch is missing everywhere", {
  testthat::skip_if_not_installed("gert")
  testthat::skip_if(.Platform$OS.type != "unix")

  td <- tempfile("missingbr"); dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  bare <- file.path(td, "origin.git")
  gert::git_init(bare, bare = TRUE)
  seed <- file.path(td, "seed"); dir.create(seed)
  gert::git_init(seed)
  gert::git_config_set("user.email", "t@e", repo = seed)
  gert::git_config_set("user.name",  "t",   repo = seed)
  writeLines("x", file.path(seed, "x.txt"))
  gert::git_add("x.txt", repo = seed)
  gert::git_commit("init", repo = seed)
  default_br <- gert::git_branch(repo = seed)
  gert::git_remote_add(url = bare, name = "origin", repo = seed)
  gert::git_push("origin", refspec = paste0("refs/heads/", default_br), repo = seed)

  work <- file.path(td, "work")
  gert::git_clone(bare, path = work)

  origDir <- getwd(); on.exit(setwd(origDir), add = TRUE)
  setwd(work)
  start_br <- gert::git_branch()
  split <- list(br = "does-not-exist-anywhere", repo = "work")
  # Must not stop().  Should fall through with a message and return the
  # split unchanged (or with the current branch).
  out <- testthat::expect_no_error(
    SpaDES.project:::setUpstreamWithTry(split, curBr = start_br, verbose = -1)
  )
  # No checkout happened, and the function did not abort.
  testthat::expect_identical(gert::git_branch(), start_br)
})

# --------------------------------------------------------------------------
# 3. An interrupted `setupProject(useGit = ...)` can leave a `.git` with no
#    commit at all (an "unborn" branch).  isProjectGitRepo() must not report
#    that as a finished repo, and setUpstreamWithTry() must not choke on the
#    NULL branch name that gert returns for it.
# --------------------------------------------------------------------------

testthat::test_that("isProjectGitRepo is FALSE for an unborn repo, TRUE once committed", {
  testthat::skip_if_not_installed("gert")

  td <- tempfile("unborn"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # No .git at all.
  testthat::expect_false(SpaDES.project:::isProjectGitRepo(td, inProject = FALSE))

  # `git init` ran but nothing was committed: .git exists, branch is unborn.
  gert::git_init(td)
  testthat::expect_true(file.exists(file.path(td, ".git")))
  testthat::expect_null(gert::git_branch(repo = td))
  testthat::expect_false(SpaDES.project:::isProjectGitRepo(td, inProject = FALSE))

  # After the first commit it is a real repo.
  gert::git_config_set("user.email", "t@e", repo = td)
  gert::git_config_set("user.name",  "t",   repo = td)
  writeLines("x", file.path(td, "x.txt"))
  gert::git_add("x.txt", repo = td)
  gert::git_commit("init", repo = td)
  testthat::expect_true(SpaDES.project:::isProjectGitRepo(td, inProject = FALSE))
})

# An error from gert is not "no repository": taken as one, setupModules() commits the
# user's changes, renames the branch to main and pushes it.
testthat::test_that("isProjectGitRepo stops when git can't read an existing .git", {
  testthat::skip_if_not_installed("gert")

  td <- tempfile("unreadable"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # gert::git_branch() errors: a .git that is not a valid repository
  dir.create(file.path(td, ".git"))
  testthat::expect_error(SpaDES.project:::isProjectGitRepo(td, inProject = FALSE),
                         "could not be read")

  # gert itself fails to load, e.g. without its libgit2 system library
  testthat::local_mocked_bindings(
    git_branch = function(...) stop("unable to load shared object 'gert.so'"), .package = "gert")
  testthat::expect_error(SpaDES.project:::isProjectGitRepo(td, inProject = FALSE), "gert.so")
})

testthat::test_that("setUpstreamWithTry returns the split unchanged on an unborn branch", {
  testthat::skip_if_not_installed("gert")

  td <- tempfile("unbornupstream"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  gert::git_init(td)

  origDir <- getwd(); on.exit(setwd(origDir), add = TRUE)
  setwd(td)

  split <- list(br = "main", repo = basename(td))
  # Pre-fix: gert::git_branch() returns NULL here, so `NULL %in% c(...)`
  # gave logical(0) and `if (logical(0))` threw "argument is of length zero".
  out <- testthat::expect_no_error(
    SpaDES.project:::setUpstreamWithTry(split, verbose = -1)
  )
  testthat::expect_identical(out, split)
})

## A bare repository standing in for an existing GitHub repository, with
## `files` committed on its default branch, `main`.
fakeGitHubRepo <- function(td, files) {
  bare <- file.path(td, "remote.git")
  gert::git_init(bare, bare = TRUE)
  writeLines("ref: refs/heads/main", file.path(bare, "HEAD"))
  seed <- file.path(td, "seed"); dir.create(seed)
  gert::git_init(seed)
  writeLines("ref: refs/heads/main", file.path(seed, ".git", "HEAD"))
  gert::git_config_set("user.email", "t@e", repo = seed)
  gert::git_config_set("user.name",  "t",   repo = seed)
  for (f in files) writeLines(paste("remote", f), file.path(seed, f))
  gert::git_add(files, repo = seed)
  gert::git_commit("init", repo = seed)
  gert::git_remote_add(url = bare, name = "origin", repo = seed)
  gert::git_push("origin", refspec = "refs/heads/main", repo = seed)
  bare
}

local_existingGitHubRepo <- function(bare, envir = parent.frame()) {
  testthat::local_mocked_bindings(
    .gh_url = function(acct, repo) bare,
    .downloadFileMasterMainAuth = function(url, destfile, ...) writeLines("{ \"id\": 1 }", destfile),
    isInteractive = function() FALSE,
    .package = "SpaDES.project", .env = envir)
}

testthat::test_that("an existing GitHub repo is connected in place, keeping local files it does not have", {
  testthat::skip_if_not_installed("gert")
  td <- withr::local_tempdir()
  bare <- fakeGitHubRepo(td, c("README.md", "global_other.R"))
  pp <- file.path(td, "proj"); dir.create(pp)
  writeLines("Version: 1.0", file.path(pp, "local.Rproj"))
  writeLines("my global", file.path(pp, "global.R"))
  local_existingGitHubRepo(bare)
  withr::local_dir(pp)

  suppressMessages(SpaDES.project:::checkGithubComCreateOrClone(
    "Acct", "proj", paths = list(projectPath = pp), verbose = -1))

  testthat::expect_true(rprojroot::is_git_root$testfun[[1]](pp))
  testthat::expect_identical(gert::git_branch(repo = pp), "main")
  testthat::expect_identical(gert::git_remote_list(repo = pp)$url, bare)
  testthat::expect_identical(readLines(file.path(pp, "README.md")), "remote README.md")
  testthat::expect_identical(readLines(file.path(pp, "global.R")), "my global")
  testthat::expect_true(file.exists(file.path(pp, "local.Rproj")))
  testthat::expect_identical(normalizePath(getwd()), normalizePath(pp))
})

testthat::test_that("a local file that is also in the GitHub repo stops the connection, naming it", {
  testthat::skip_if_not_installed("gert")
  td <- withr::local_tempdir()
  bare <- fakeGitHubRepo(td, c("README.md", "proj.Rproj"))
  pp <- file.path(td, "proj"); dir.create(pp)
  writeLines("Version: 1.0", file.path(pp, "proj.Rproj"))
  writeLines("my global", file.path(pp, "global.R"))
  local_existingGitHubRepo(bare)
  withr::local_dir(pp)

  testthat::expect_error(suppressMessages(SpaDES.project:::checkGithubComCreateOrClone(
    "Acct", "proj", paths = list(projectPath = pp), verbose = -1)),
    "proj.Rproj")

  testthat::expect_identical(readLines(file.path(pp, "proj.Rproj")), "Version: 1.0")
  testthat::expect_true(file.exists(file.path(pp, "global.R")))
  testthat::expect_false(dir.exists(file.path(pp, ".git")))
})
