utils::globalVariables(c(
  "interrupted_at", "last_error"
))

# ======================================================================
# tmux orchestrator (package-friendly)
# - Starts plain R in N panes
# - Assigns objects from df rows (column names = object names)
# - Sources global_path
# - First pane: no delay. Subsequent panes: pane-internal Sys.sleep(...)
# - Optional mouse support (set-option -g mouse on)
# - Helper to kill spawned panes
# - All requireNamespace() checks live inside functions
# ======================================================================

#' @section `tmuxSetMouse()`:
#' Enable or disable tmux mouse interaction.
#'
#' Sets tmux mouse mode via `set-option -g mouse on/off`, enabling pane
#' selection, resizing, and scrolling with the mouse. See tmux manual for details. [1](https://www.rdocumentation.org/packages/rstudioapi/versions/0.17.0/topics/terminalExecute)
#'
#' @param on Logical; `TRUE` to enable, `FALSE` to disable. Default `TRUE`.
#' @return `tmuxSetMouse()`: Invisibly returns `on`.
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxSetMouse <- function(on = TRUE) {
  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("Package 'processx' is required. Install it with install.packages('processx').", call. = FALSE)
  }
  .tmux_run("set-option", "-g", "mouse", if (on) "on" else "off")
  invisible(on)
}

# ------------------------------------------------------------------
# Internal helper: prepare a remote machine before launching a worker
# ------------------------------------------------------------------
## May remote setup write to the user's home folder on `host` (~/.Rprofile, ~/.Renviron,
## git credential store)? options(SpaDES.project.remoteHomeWrites = TRUE/FALSE) answers it
## (batch); unset, an interactive session asks and a non-interactive one says no.
.remoteHomeWritesOK <- function(host) {
  ok <- getOption("SpaDES.project.remoteHomeWrites", NULL)
  if (!is.null(ok)) return(isTRUE(ok))
  if (isInteractive()) {
    ans <- readline(paste0("Set up '", host, "': write R settings to ~/.Rprofile and your GitHub ",
                           "token to ~/.Renviron and git's credential store there? (y/n): "))
    return(startsWith(tolower(trimws(ans)), "y"))
  }
  message("  Not writing to ~/.Rprofile, ~/.Renviron or git's credential store on '", host,
          "'; workers there may fail to install packages or reach GitHub. ",
          "To allow it, set options(SpaDES.project.remoteHomeWrites = TRUE).")
  FALSE
}

.setup_remote_machine <- function(host, global_path, queue_path, extra_args_path = NULL,
                                   cache_path = NULL, sp_dev_path = NULL,
                                   local_pat_file = NULL, module_path = NULL,
                                   homeOK = .remoteHomeWritesOK(host)) {
  message("Setting up remote machine: ", host)
  force(homeOK)

  # Derive remote working directory: same relative path from ~ as local
  # NOTE: steps below use .ssh_r() which runs Rscript via non-PTY SSH.
  # Non-PTY SSH shells check $BASH_ENV; if BASH_ENV calls 'sleep $UNSET'
  # with set -e, it fails silently (non-PTY shell continues).
  # PTY SSH (ssh -t, used for interactive R) has a controlling terminal so
  # BASH_ENV terminal-checks ([ -t 1 ]) succeed -> sleep fires -> shell exits.
  # Fix: add 'set +e' guard to the BASH_ENV file so failures are non-fatal.
  local_home    <- path.expand("~")
  local_abs_dir <- dirname(normalizePath(global_path))
  # If global_path lives under the master's $HOME, mirror the same relative
  # subpath under the remote's $HOME (different machines have different
  # absolute home paths, but we want the project laid out the same way
  # relative to ~).  If it lives elsewhere (e.g. /mnt/shared_cache or any
  # NFS-mounted path that exists at the same absolute location on both
  # ends), use the absolute path as-is so we don't mangle it with "~/".
  if (startsWith(paste0(local_abs_dir, "/"), paste0(local_home, "/"))) {
    rel_dir    <- sub(paste0("^", local_home, "/?"), "", local_abs_dir)
    remote_dir <- if (nzchar(rel_dir)) paste0("~/", rel_dir) else "~"
  } else {
    remote_dir <- local_abs_dir
  }

  # Repos: local option + r-universe prepended (remote machines won't have this set)
  install_repos <- unique(c("https://predictiveecology.r-universe.dev", getOption("repos")))
  local_lib     <- .libPaths()[1L]

  # Create the library first: every .ssh_r() call puts it first in .libPaths(), and R drops a
  # library folder that does not exist, so installs would go to the remote's default library.
  message("  Ensuring remote lib path exists: ", local_lib)
  system2("ssh", c(host, paste0("mkdir -p ", shQuote(local_lib))))

  # Internal helper: write R code to a local temp file, scp it to remote,
  # run it with Rscript (no shell quoting of R expressions needed), then delete.
  # Every script sets repos and cwd before running expr.
  .ssh_r <- function(expr, intern = FALSE) {
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp))
    writeLines(c(
      paste0(".libPaths(c(", deparse1(local_lib), ", .libPaths()))"),
      paste0("options(repos = ", deparse1(install_repos), ")"),
      paste0("setwd(path.expand('", remote_dir, "'))"),
      expr
    ), tmp)
    remote_tmp <- paste0("/tmp/", basename(tmp))
    system(paste0("scp -q ", shQuote(tmp), " ", host, ":", remote_tmp))
    system2("ssh", c(host, paste0(
      "env R_DEFAULT_PACKAGES=datasets,utils,grDevices,graphics,stats,methods ",
      "Rscript ", remote_tmp, "; rm -f ", remote_tmp)),
            stdout = intern, stderr = "")
  }

  # 0. Guard BASH_ENV file on remote.
  #
  #    Problem: when sshd runs a command it invokes the user's login shell as
  #      /bin/bash -c "OUR_COMMAND"
  #    That outer bash is a non-login, non-interactive shell, so it reads
  #    $BASH_ENV before executing OUR_COMMAND.  If BASH_ENV contains a failing
  #    'sleep $UNSET_VAR' (or an explicit 'exit') the outer bash may exit
  #    *before* OUR_COMMAND runs:
  #      - With set -e (bash default on some systems): exit non-zero -> while
  #        loop stops (ok), but R never started.
  #      - With set +e / explicit 'exit 0': exit zero -> while loop continues
  #        -> infinite "Connection to ... closed." spam.
  #
  #    Fix: wrap the *entire* original BASH_ENV content in a subshell:
  #      set +e
  #      ( <original content> ) 2>/dev/null || true
  #    A subshell's 'exit' cannot kill the parent shell.  '|| true' ensures
  #    even a non-zero subshell exit is absorbed.  After this wrapper runs
  #    (harmlessly), the outer bash proceeds to execute OUR_COMMAND.
  #
  #    Our 'env -u BASH_ENV bash ...' in OUR_COMMAND then strips BASH_ENV so
  #    the inner bash we launch never reads the file at all.
  .ssh_r(paste0(
    "local({",
    "  be <- Sys.getenv('BASH_ENV');",
    "  if (!nzchar(be)) return(invisible(NULL));",
    "  be <- path.expand(be);",
    "  if (!file.exists(be)) return(invisible(NULL));",
    "  lines <- readLines(be, warn = FALSE);",
    # Already has the subshell wrapper  -- nothing to do.
    "  if (any(grepl('spades_guard_v2', lines, fixed = TRUE))) return(invisible(NULL));",
    # Strip the old v1 'set +e' prepend if present (same spades_guard tag,
    # different approach  -- replace it with the subshell wrapper below).
    "  lines <- lines[!grepl('spades_guard', lines, fixed = TRUE)];",
    "  wrapped <- c(",
    "    '# spades_guard_v2: original content wrapped in subshell so exit/failures cannot abort outer bash',",
    "    'set +e',",
    "    '(',",
    "    lines,",
    "    ') 2>/dev/null || true');",
    "  writeLines(wrapped, be);",
    "  message('  Wrapped BASH_ENV in subshell guard (v2): ', be)",
    "})"
  ))

  # 1. Create remote directory, scp global_path into it
  .ssh_r(paste0("dir.create(path.expand('", remote_dir,
                "'), showWarnings = FALSE, recursive = TRUE)"))
  scp_ret <- system(paste0("scp ", shQuote(normalizePath(global_path)),
                            " ", host, ":", remote_dir, "/"))
  if (scp_ret != 0L)
    stop("scp of global_path to '", host, "' failed.", call. = FALSE)
  scp_ret <- system(paste0("scp ", shQuote(normalizePath(queue_path)),
                            " ", host, ":", remote_dir, "/"))
  if (scp_ret != 0L)
    stop("scp of queue_path to '", host, "' failed.", call. = FALSE)

  if (!is.null(extra_args_path) && file.exists(extra_args_path)) {
    scp_ret <- system(paste0("scp ", shQuote(normalizePath(extra_args_path)),
                              " ", host, ":", remote_dir, "/"))
    if (scp_ret != 0L)
      warning("scp of extra_args_path to '", host, "' failed.", call. = FALSE)
  }

  # 1b. Rsync the project R/ folder (user-defined functions sourced by global.R).
  #     Use rsync --delete so removals on localhost propagate to remote.
  local_r_dir <- file.path(dirname(normalizePath(global_path)), "R")
  if (dir.exists(local_r_dir)) {
    message("  rsyncing R/ folder to ", host, ":", remote_dir, "/R/")
    rsync_r_ret <- system(paste0(
      "rsync -a --delete ",
      shQuote(paste0(local_r_dir, "/")),
      " ", host, ":", file.path(remote_dir, "R"), "/"
    ))
    if (rsync_r_ret != 0L)
      warning("rsync of R/ folder to '", host, "' failed.", call. = FALSE)
  }

  # 1c. Rsync SpaDES modules (copyModules = TRUE).
  if (!is.null(module_path)) {
    message("  rsyncing modules to ", host, ":", module_path, "/")
    rsync_mod_ret <- system(paste0(
      "rsync -a --delete ",
      shQuote(paste0(module_path, "/")),
      " ", host, ":", module_path, "/"
    ))
    if (rsync_mod_ret != 0L)
      warning("rsync of modules to '", host, "' failed.", call. = FALSE)
  }

  # 2. Persist repos, .libPaths(), defaultPackages, and SSL env vars in
  #    ~/.Rprofile on remote.  Profile files are sourced by R before
  #    .First.sys() attaches the default packages, so options("defaultPackages")
  #    set here controls exactly which packages get attached.  This overrides
  #    any Rprofile.site on the remote that sets defaultPackages=character(0)
  #    (common on HPC clusters to minimise startup time).
  #    SSL vars (CURL_CA_BUNDLE / SSL_CERT_FILE) are set here so that libcurl
  #    inside R can find CA certificates for HTTPS downloads, even when R is
  #    launched via a non-login SSH session where /etc/profile.d/ is not sourced.
  repos_line    <- paste0("options(repos = ", deparse1(install_repos), ")")
  libpath_line  <- paste0(".libPaths(c(", deparse1(local_lib), ", .libPaths()))")
  defpkgs_line  <- paste0(
    "options(defaultPackages = c(",
    "'datasets','utils','grDevices','graphics','stats','methods'",
    "))"
  )
  ssl_line     <- paste0(
    "local({",
    "  ca <- c('/etc/ssl/certs/ca-certificates.crt',",   # Debian/Ubuntu
    "          '/etc/pki/tls/certs/ca-bundle.crt',",      # CentOS/RHEL
    "          '/etc/ssl/cert.pem');",                     # macOS/Alpine
    "  ca <- ca[file.exists(ca)];",
    "  if (length(ca)) Sys.setenv(CURL_CA_BUNDLE = ca[1L], SSL_CERT_FILE = ca[1L])",
    "})"
  )
  if (homeOK) .ssh_r(paste0(
    "rprof <- path.expand('~/.Rprofile'); ",
    "existing <- if (file.exists(rprof)) readLines(rprof, warn = FALSE) else character(0); ",
    "existing <- existing[!grepl('^options\\\\(repos|^options\\\\(defaultPackages|^\\\\.libPaths\\\\(|^local\\\\(\\\\{.*ca <-', existing)]; ",
    "writeLines(c(existing, ",
    deparse1(defpkgs_line), ", ",
    deparse1(libpath_line), ", ",
    deparse1(repos_line),   ", ",
    deparse1(ssl_line),
    "), rprof)"
  ))

  # 3. Verify Require matches local installation (version + RemoteSha).
  #    RemoteSha is the git commit SHA recorded at install time  -- it changes
  #    on every development push even when version and ref stay the same.
  local_req_ver <- as.character(packageVersion("Require", lib.loc = local_lib))
  local_req_dsc <- utils::packageDescription("Require", lib.loc = local_lib)
  local_req_sha <- local_req_dsc$RemoteSha
  if (is.null(local_req_sha)) local_req_sha <- ""   # "" for CRAN installs
  if (identical(local_req_dsc$RemoteType, "github")) {
    local_req_src <- paste0(local_req_dsc$RemoteUsername, "/", local_req_dsc$RemoteRepo)
    if (!is.null(local_req_dsc$RemoteRef))
      local_req_src <- paste0(local_req_src, "@", local_req_dsc$RemoteRef)
  } else if (!is.null(local_req_dsc$Repository)) {
    local_req_src <- local_req_dsc$Repository
  } else {
    local_req_src <- "CRAN"
  }

  remote_req_info <- trimws(paste(collapse = "",
    .ssh_r(paste0(
      "dsc <- packageDescription('Require');",
      "ver <- as.character(packageVersion('Require'));",
      "sha <- if (!is.null(dsc$RemoteSha)) dsc$RemoteSha else '';",
      "src <- if (identical(dsc$RemoteType, 'github')) {",
      "  ref <- paste0(dsc$RemoteUsername, '/', dsc$RemoteRepo);",
      "  if (!is.null(dsc$RemoteRef)) ref <- paste0(ref, '@', dsc$RemoteRef);",
      "  ref",
      "} else if (!is.null(dsc$Repository)) dsc$Repository else 'CRAN';",
      "cat(ver, sha, src)"
    ), intern = TRUE)))
  remote_req_parts <- strsplit(trimws(remote_req_info), "\\s+")[[1L]]
  remote_req_ver   <- if (length(remote_req_parts) >= 1L) remote_req_parts[1L] else "0"
  remote_req_sha   <- if (length(remote_req_parts) >= 2L) remote_req_parts[2L] else ""
  remote_req_src   <- if (length(remote_req_parts) >= 3L) remote_req_parts[3L] else "CRAN"

  needs_install <- tryCatch(
    numeric_version(remote_req_ver) < numeric_version(local_req_ver),
    error = function(e) TRUE
  ) || !identical(remote_req_src, local_req_src) ||
    (nzchar(local_req_sha) && !identical(remote_req_sha, local_req_sha))

  if (needs_install) {
    message("  Installing Require ", local_req_ver, " (", local_req_src,
            " sha=", substr(local_req_sha, 1L, 7L), ") on ", host,
            "\n  (remote has: ", remote_req_ver,
            " sha=", substr(remote_req_sha, 1L, 7L),
            " / ", remote_req_src, ")")
    # rsync the installed directory, wherever it came from: the remote gets the same Require
    # as here (Require is pure R).
    local_req_path <- find.package("Require", lib.loc = local_lib)
    message("  rsyncing Require (", local_req_ver, ") to ", host, ":", local_lib, "/")
    system(paste0(
      "rsync -a --delete ",
      shQuote(paste0(normalizePath(local_req_path), "/")),
      " ", host, ":", file.path(local_lib, "Require"), "/"
    ))
  }

  # 3b. SpaDES.project's dependencies: copied here when the builds match, installed in step 9.
  # For Imports/Depends/LinkingTo: install all (hard requirements).
  # For Suggests: only those installed on localhost  -- avoids pulling in dev/test
  # packages (testthat, knitr, ...) while still propagating runtime Suggests like
  # googlesheets4/googledrive/cli.
  .parse_desc_pkgs <- function(fields) {
    desc_path <- if (!is.null(sp_dev_path) && file.exists(file.path(sp_dev_path, "DESCRIPTION")))
      file.path(sp_dev_path, "DESCRIPTION")
    else
      system.file("DESCRIPTION", package = "SpaDES.project")
    dsc <- read.dcf(desc_path, fields = fields)
    raw  <- paste(dsc[!is.na(dsc)], collapse = ",")
    pkgs <- trimws(unlist(strsplit(raw, ",")))
    pkgs <- trimws(sub("\\s*\\(.*", "", pkgs))
    pkgs[nzchar(pkgs) & pkgs != "R"]
  }
  hard_pkgs      <- .parse_desc_pkgs(c("Imports", "Depends", "LinkingTo"))
  suggests_all   <- .parse_desc_pkgs("Suggests")
  local_inst     <- basename(dirname(Sys.glob(file.path(local_lib, "*", "DESCRIPTION"))))
  suggests_local <- intersect(suggests_all, local_inst)
  all_pkgs       <- unique(c(hard_pkgs, suggests_local))
  # Packages whose pre-compiled binaries link against specific system library
  # versions (e.g. libgdal.so.37) that may differ on the remote  -- compile from
  # source so they link against whatever version the remote actually has.
  src_pkgs  <- c("terra", "sf", "rgdal", "rgeos", "lwgeom")
  src_pkgs  <- intersect(src_pkgs, all_pkgs)
  bin_pkgs  <- setdiff(all_pkgs, src_pkgs)

  # Copy the packages already installed here, with their dependencies, instead of installing them
  # on the remote: an rsync of a few hundred MB, not a download and install of each. Only when both
  # machines have the same platform, R x.y and OS release; otherwise Require::Install() below does it.
  # src_pkgs are left out: they link to system libraries, so they are built on the remote.
  build_expr   <- "cat(R.version$platform, paste(R.version$major, sub('\\\\..*', '', R.version$minor)), utils::osVersion)"
  local_build  <- utils::capture.output(eval(parse(text = build_expr)))
  remote_build <- trimws(paste(collapse = "", .ssh_r(build_expr, intern = TRUE)))
  if (identical(remote_build, local_build)) {
    ip   <- utils::installed.packages(lib.loc = .libPaths())
    deps <- tools::package_dependencies(c(all_pkgs, "usethis"), db = ip, which = c("Depends", "Imports", "LinkingTo"),
                                        recursive = TRUE)
    copy <- setdiff(unique(c(all_pkgs, "usethis", unlist(deps))), src_pkgs)
    copy <- copy[dir.exists(file.path(local_lib, copy))]
    if (length(copy)) {
      message("  rsyncing ", length(copy), " installed packages to ", host, ":", local_lib, "/")
      ret <- system(paste0("rsync -a --delete ",
                           paste(shQuote(file.path(local_lib, copy)), collapse = " "),
                           " ", host, ":", local_lib, "/"))
      if (ret != 0L) warning("rsync of installed packages to '", host, "' failed; installing them instead.",
                             call. = FALSE)
    }
  } else {
    message("  ", host, " has a different platform, R or OS (", remote_build, "); installing packages there")
  }

  # 4. Install usethis
  .ssh_r("Require::Install('usethis')")

  # 5. Propagate GitHub credentials from localhost to remote.
  # Use gitcreds::gitcreds_set() on the remote  -- it calls gitcreds_approve()
  # internally and therefore uses the exact same credential backend as
  # gitcreds_get(), guaranteeing consistency.
  # gitcreds_set() is interactive but reads from stdin in non-interactive R,
  # so we pipe the responses via system2(input=).  When an existing credential
  # is present it first asks "1: Keep / 2: Replace" before requesting the PAT;
  # we detect this upfront and prepend "2" to the piped input when needed.
  # Read PAT from caller-supplied file (written in the interactive session where
  # the correct credential store is accessible), falling back to gitcreds_get()
  # in this subprocess (which may see a different/stale credential store).
  local_pat <- if (!is.null(local_pat_file) && file.exists(local_pat_file))
    readLines(local_pat_file, warn = FALSE)[1L]
  else
    tryCatch(gitcreds::gitcreds_get()$password, error = function(e) NULL)
  if (!is.null(local_pat) && nzchar(local_pat)) {
    message("  Propagating GitHub credentials to ", host)
    # 5a. Write the correct GITHUB_PAT to ~/.Renviron on the remote.
    #     ~/.Renviron is read by every R subprocess at startup (including pak's
    #     callr subprocess) and overrides anything the parent set via Sys.setenv().
    #     If a stale GITHUB_PAT is already there, this replaces it; if absent, it
    #     adds it.  chmod 0600 keeps it owner-readable only.
    if (homeOK) .ssh_r(paste0(
      "local({",
      "  renv<-path.expand('~/.Renviron');",
      "  lines<-if(file.exists(renv))readLines(renv,warn=FALSE) else character(0);",
      "  lines<-lines[!grepl('^GITHUB_PAT=|^GITHUB_TOKEN=|^GH_TOKEN=',lines)];",
      "  writeLines(c(lines,paste0('GITHUB_PAT=',", deparse1(local_pat), ")),renv);",
      "  Sys.chmod(renv,'0600')",
      "})"
    ))
    # Also write PAT to a file inside local_lib for the worker startup script
    # (which reads it before Sys.unsetenv('R_PROFILE_USER') and before any
    # callr subprocesses are started).
    pat_file     <- file.path(local_lib, ".spades_github_pat")
    pat_tmp_local <- tempfile()
    on.exit(unlink(pat_tmp_local), add = TRUE)
    writeLines(local_pat, pat_tmp_local)
    Sys.chmod(pat_tmp_local, mode = "0600")
    system(paste0("scp -q ", shQuote(pat_tmp_local), " ", host, ":", pat_file))
    system2("ssh", c(host, paste0("chmod 0600 ", shQuote(pat_file))))
    # Add/refresh the reader line in ~/.Rprofile.
    pat_read_line <- paste0(
      "local({f<-", deparse1(pat_file), ";",
      "if(file.exists(f)){p<-readLines(f,warn=FALSE)[1L];",
      "if(nzchar(p))Sys.setenv(GITHUB_PAT=p,GITHUB_TOKEN=p)}})"
    )
    if (homeOK) .ssh_r(paste0(
      "rprof<-path.expand('~/.Rprofile');",
      "lines<-if(file.exists(rprof))readLines(rprof,warn=FALSE) else character(0);",
      "lines<-lines[!grepl('spades_github_pat',lines,fixed=TRUE)];",
      "writeLines(c(lines,", deparse1(pat_read_line), "),rprof)"
    ))
    # 5b. Also propagate via git credential approve for git operations.
    #     gitcreds_set() was used here previously but newer versions refuse to
    #     run in non-interactive sessions.  git credential approve reads the
    #     same credential store and works in any session type.
    if (homeOK) system2("ssh", c(host, "git credential approve"),
            input = c("protocol=https", "host=github.com",
                      "username=x-oauth-basic", paste0("password=", local_pat), ""))
  } else {
    # Fall back to checking whether the remote already has valid credentials.
    creds_out <- trimws(paste(collapse = "",
      .ssh_r("tryCatch({gitcreds::gitcreds_get(); cat('ok')}, error=function(e) cat('none'))",
             intern = TRUE)))
    if (!grepl("ok", creds_out, fixed = TRUE))
      stop(
        "No GitHub credentials found locally or on '", host, "'. ",
        "Run: usethis::create_github_token() then gitcreds::gitcreds_set()",
        call. = FALSE
      )
  }

  # 6. Install system libraries required by R packages that compile from source.
  #    Covers: spatial (terra/sf), HTTP (curl/httr), XML, archive, git, fonts, graphics.
  sys_pkgs <- paste(
    "libgdal-dev libgeos-dev libproj-dev libsqlite3-dev libudunits2-dev",  # spatial
    "libssl-dev libcurl4-openssl-dev libxml2-dev",                          # curl/httr/xml2
    "libarchive-dev",                                                        # archive pkg
    "libgit2-dev",                                                           # gert/git2r
    "libfontconfig1-dev libharfbuzz-dev libfribidi-dev",                    # textshaping/ragg
    "libpng-dev libjpeg-dev libtiff-dev",                                   # graphics devices
    "libfreetype6-dev",                                                      # freetypeharfbuzz
    "libabsl-dev",                                                           # abseil (grpc/protobuf deps)
    "r-base-dev"                                                             # R compilation headers
  )
  # Never run sudo: report which are missing and the command to install them.
  missing <- system2("ssh", c(host, shQuote(paste0(
    "for p in ", sys_pkgs, "; do dpkg-query -W -f='${Status}' $p 2>/dev/null | ",
    "grep -q 'install ok installed' || echo $p; done"))), stdout = TRUE, stderr = FALSE)
  missing <- trimws(missing[nzchar(trimws(missing))])
  if (length(missing))
    message("  System libraries missing on ", host, "; source installs that need them will fail.\n",
            "  To install them, run on ", host, ":\n",
            "    sudo apt-get install -y --no-install-recommends ", paste(missing, collapse = " "))

  # Rsync SpaDES.project to remote.
  # sp_dev_path: set by experimentTmux when SpaDES.project is loaded via
  # devtools::load_all() (dev version newer than installed). In dev mode we
  # rsync the source tree to a temp location on the remote, then run
  # R CMD INSTALL so the remote gets properly compiled lazy-load databases.
  # If sp_dev_path is NULL, fall back to rsyncing the installed binary (fast
  # path when local and remote share the same R version / platform).
  if (!is.null(sp_dev_path) && dir.exists(sp_dev_path)) {
    local_sp_ver <- tryCatch(
      as.character(read.dcf(file.path(sp_dev_path, "DESCRIPTION"), "Version")[[1L]]),
      error = function(e) "unknown"
    )
    message("  rsyncing SpaDES.project (", local_sp_ver,
            " dev source) to ", host, " then running R CMD INSTALL")
    remote_src <- "/tmp/SpaDES.project_src"
    system2("ssh", c(host, paste0("rm -rf ", remote_src)))
    rsync_ret <- system(paste0(
      "rsync -a --exclude '.git' --exclude '.github' --exclude '*.o' --exclude '*.so' ",
      shQuote(paste0(normalizePath(sp_dev_path), "/")),
      " ", host, ":", remote_src, "/"
    ))
    if (rsync_ret != 0L)
      stop("rsync of SpaDES.project source to '", host, "' failed.", call. = FALSE)
    system2("ssh", c(host, paste0(
      "env R_DEFAULT_PACKAGES=datasets,utils,grDevices,graphics,stats,methods ",
      "R CMD INSTALL --library=", shQuote(local_lib), " ", remote_src,
      "; rm -rf ", remote_src
    )))
  } else {
    # Binary fast path: rsync the installed package directory directly.
    # Both machines should share the same platform and R version so the
    # compiled lazy-load databases (.rdb) are compatible.
    local_sp_path <- tryCatch(
      find.package("SpaDES.project", lib.loc = local_lib),
      error = function(e) stop(
        "SpaDES.project not found in local_lib (", local_lib, "). ",
        "Run devtools::install() or pass sp_dev_path explicitly.",
        call. = FALSE
      )
    )
    local_sp_ver  <- as.character(packageVersion("SpaDES.project", lib.loc = local_lib))
    message("  rsyncing SpaDES.project (", local_sp_ver, ") to ", host, ":", local_lib, "/")
    rsync_ret <- system(paste0(
      "rsync -a --delete ",
      shQuote(paste0(normalizePath(local_sp_path), "/")),
      " ", host, ":", file.path(local_lib, "SpaDES.project"), "/"
    ))
    if (rsync_ret != 0L)
      stop("rsync of SpaDES.project to '", host, "' failed.", call. = FALSE)
  }

  # Ensure pak is installed  -- newer versions of Require use it as a backend.
  .ssh_r("if (!requireNamespace('pak', quietly = TRUE)) install.packages('pak')")

  if (length(src_pkgs) > 0L) {
    message("  Compiling from source on ", host, ": ", paste(src_pkgs, collapse = ", "))
    .ssh_r(paste0("Require::Install(", deparse1(src_pkgs),
                  ", libPaths = .libPaths()[1L], type = 'source')"))
  }
  message("  Installing ", length(bin_pkgs), " dependency packages on ", host)
  # Pre-install packages whose system-lib versions are commonly too old to satisfy
  # transitive version requirements during compilation.  Require::Install searches
  # all .libPaths() when deciding what is "already installed", so without explicit
  # version constraints it would see purrr 1.0.4 in the system lib and skip it  --
  # then furrr's R CMD INSTALL subprocess would find the wrong purrr.
  # By stating the minimum required version, Require is forced to install a
  # qualifying version to local_lib before the main batch install runs.
  .ssh_r(paste0(
    "Require::setLinuxBinaryRepo(); ",
    "Require::Install(",
    "c('purrr (>= 1.2.1)', 'rlang (>= 1.1.7)', 'cli (>= 3.6.0)', 'vctrs (>= 0.6.0)'),",
    " libPaths = .libPaths()[1L])"
  ))
  .ssh_r(paste0("Require::setLinuxBinaryRepo(); Require::Install(", deparse1(bin_pkgs),
                ", libPaths = .libPaths()[1L])"))

  # 11. Rsync gargle OAuth cache so the remote can authenticate without a browser prompt.
  # Use the explicitly-passed cache_path first (must match what the worker uses),
  # falling back to getOption("gargle_oauth_cache") if not supplied.
  gargle_cache <- if (!is.null(cache_path)) cache_path else getOption("gargle_oauth_cache")
  if (!is.null(gargle_cache) && !isFALSE(gargle_cache)) {
    gargle_cache <- normalizePath(gargle_cache, mustWork = FALSE)
    if (dir.exists(gargle_cache)) {
      cache_parent <- dirname(gargle_cache)
      message("  Ensuring remote gargle cache parent exists: ", cache_parent)
      system2("ssh", c(host, paste0("mkdir -p ", shQuote(cache_parent))))
      message("  rsyncing gargle OAuth cache to ", host, ":", gargle_cache)
      cache_rsync_ret <- system(paste0(
        "rsync -a --delete ",
        shQuote(paste0(gargle_cache, "/")),
        " ", host, ":", gargle_cache, "/"
      ))
      if (cache_rsync_ret != 0L)
        warning("rsync of gargle OAuth cache to '", host, "' may have failed.")
    } else {
      message("  gargle_oauth_cache path does not exist locally, skipping: ", gargle_cache)
    }
  }

  invisible(TRUE)
}

#' Spawn tmux worker panes and process a job queue
#'
#' @description
#' Creates `n_workers` tmux panes in the current window, tiles them, and starts
#' a worker loop in each one that claims and runs jobs from a file-backed queue
#' (`queue_path`).  Control returns immediately to the **master pane**; all work
#' happens asynchronously inside the worker panes.
#'
#' ## Worker loop modes (`pane_mode`)
#'
#' ### `"killAndNewPane"` (default)
#' Each worker runs **one job per R session**, then exits.  A fresh R session
#' starts automatically for the next job, freeing all memory between runs.
#'
#' - **localhost panes**: After each job, `tmuxRunWorkerLoop()` calls
#'   `tmux respawn-pane -k`, which replaces the current pane's process
#'   in-place with a new `Rscript` invocation.  No retiling needed.
#' - **Remote panes** (`cores = "hostname"`): The local pane runs a bash
#'   while-loop that repeatedly calls
#'   `ssh -t host bash -c 'exec env R_PROFILE_USER=<script> R --interactive'`.
#'   `ssh -t` allocates a PTY so R runs interactively (readline, OSC 2 title
#'   updates, Ctrl+C propagation).  A startup script injected via
#'   `R_PROFILE_USER` runs one job then exits; `q(status = 1L)` (job done or
#'   queue empty) lets the while-loop start a fresh R session, `q()` (status 0)
#'   stops the loop.  `R_PROFILE_USER` is unset inside R immediately
#'   after startup so workers spawned by `makeClusterPSOCK()` do not inherit
#'   it and inadvertently re-run the startup script.
#'
#' ### `"reuse"`
#' Each worker loops inside a single R session (`repeat { tmuxRunNextWorker() }`).
#' Memory accumulates across jobs  -- useful for lightweight simulations.
#'
#' ## Remote machine setup (`cores`)
#' Supplying a hostname in `cores` triggers `.setup_remote_machine()` once per
#' unique host, in that host's first pane; the host's other panes wait for it
#' (up to 60 minutes). It runs with this session's `.libPaths()`, and asks
#' about writes to the remote's home folder (see below) before the panes start.
#' Remote panes stop once the R session that called `experimentTmux()` has
#' ended: a waiting pane stops at once, a working pane after its current job.
#' Keep that session open (e.g., in tmux) while the remote workers run.
#' Setup first creates the project library (`.libPaths()[1]`, the same path as
#' here) on the remote, so nothing is installed elsewhere. Then, in this order:
#'
#' 0. **Guard `BASH_ENV`**  -- wraps the remote `$BASH_ENV` file's existing
#'    content in a subshell (`( ... ) 2>/dev/null || true`) so that any `exit`
#'    or failing command inside it cannot abort the non-interactive SSH shell
#'    that carries setup commands.
#' 1. **Create remote directory; copy files**  -- `mkdir -p` the remote working
#'    directory (same relative path from `~` as on localhost), then `scp`
#'    `global_path`, `queue_path`, and `dots_path` (if supplied) into it.
#' 2. **Rsync project `R/` folder**  -- syncs the `R/` subdirectory next to
#'    `global_path` to the remote with `rsync --delete` so user-defined
#'    helper functions sourced by `global.R` are up to date.
#' 3. **Write `~/.Rprofile` on remote** (only with consent; see below)  -- injects three lines (replacing any
#'    previous versions): `.libPaths(c(local_lib, ...))` so the project library
#'    takes precedence over system libraries; `options(repos = ...)` including
#'    the PredictiveEcology r-universe; and an SSL block that sets
#'    `CURL_CA_BUNDLE`/`SSL_CERT_FILE` so HTTPS downloads work in non-login
#'    SSH sessions where `/etc/profile.d/` is not sourced.
#' 4. **Verify/install `Require`**  -- compares the remote `Require` version and
#'    git commit SHA to the local installation.  If they differ, rsyncs the
#'    installed directory.
#'    Then, if the remote has the same platform, R version (x.y) and OS
#'    release as here, `SpaDES.project`'s dependencies and `usethis` (with
#'    theirs) are rsynced from the project library, so steps 5 and 9 find
#'    them installed.
#' 5. **Install `usethis`** on the remote via `Require::Install()`.
#' 6. **Propagate GitHub credentials**  -- reads the local token via
#'    `gitcreds::gitcreds_get()` and pipes it into `git credential approve` on
#'    the remote so private GitHub packages can be installed without interactive
#'    setup.  Falls back to checking whether the remote already has credentials;
#'    errors if neither is true. The token also goes to the remote's `~/.Renviron`
#'    (only with consent).
#'
#' Steps 3 and 6 write to the user's home folder on the remote machine, so they
#' run only with consent: `options(SpaDES.project.remoteHomeWrites = TRUE)` (e.g.,
#' in a batch script), or a "y" when an interactive session asks. With
#' `FALSE`, or unset in a non-interactive session, they are skipped with a message.
#' 7. **Check system libraries** with `dpkg-query`, and print the
#'    `apt-get install` command for any that are missing. Nothing is installed
#'    with `sudo`; run the printed command on the host. Libraries checked: spatial (`libgdal-dev`, `libgeos-dev`, `libproj-dev`,
#'    `libsqlite3-dev`, `libudunits2-dev`), HTTP/TLS (`libssl-dev`,
#'    `libcurl4-openssl-dev`), XML (`libxml2-dev`), archive (`libarchive-dev`),
#'    git (`libgit2-dev`), fonts/graphics (`libfontconfig1-dev`,
#'    `libharfbuzz-dev`, `libfribidi-dev`, `libpng-dev`, `libjpeg-dev`,
#'    `libtiff-dev`, `libfreetype6-dev`), protobuf (`libabsl-dev`), and R
#'    compilation headers (`r-base-dev`).
#' 8. **Rsync `SpaDES.project`**  -- copies the locally installed `SpaDES.project`
#'    directory to the same path on the remote.  Both machines must share the
#'    same platform and R version so compiled lazy-load databases are compatible.
#' 9. **Install `SpaDES.project` dependencies** that are still missing, via `Require::Install()`.
#'     Spatial packages (`terra`, `sf`, `rgdal`, `rgeos`, `lwgeom`) are compiled
#'     from source so they link against the remote's actual GDAL/GEOS/PROJ
#'     versions.  All other hard dependencies (Imports/Depends/LinkingTo) plus
#'     any Suggests packages installed locally are installed as binaries via
#'     `Require::setLinuxBinaryRepo()`.  Common packages with strict version
#'     requirements (`purrr >= 1.2.1`, `rlang >= 1.1.7`, `cli >= 3.6.0`,
#'     `vctrs >= 0.6.0`) are pre-installed to the project library to avoid
#'     stale system-library versions being picked up during compilation.
#' 10. **Rsync gargle OAuth cache** (`cache_path` or
#'     `getOption("gargle_oauth_cache")`) to the remote so the worker can
#'     authenticate with Google APIs (Sheets, Drive) without a browser prompt.
#'
#' ## Staggered starts
#' Pane 1 starts immediately.  Pane `i > 1` waits
#' `delay_before_source + (i - 2) * stagger_by` seconds inside R before
#' claiming its first job, avoiding simultaneous queue contention at startup.
#' For remote workers in `killAndNewPane` mode the stagger only applies to the
#' first R session; subsequent while-loop iterations start immediately.
#'
#' ## Restarting a broken pane
#' If a worker pane is manually interrupted (e.g. Ctrl+C) and drops to a shell
#' prompt, restart it by pressing `(up-arrow)` (up-arrow) in that pane and hitting Enter.
#' The full command is always in the pane's bash history:
#' - **localhost**: `Rscript -e "..."` (re-enters `tmuxRunWorkerLoop`; in
#'   `killAndNewPane` mode `respawn-pane` takes over from the first job onward).
#' - **remote**: `if setup && scp; then first_run; _st=$?; while [ $_st -ne 0 ]; do sleep 2; loop_run; _st=$?; done; fi`
#'   command (restarts the sh loop from scratch; plain POSIX  -- works in bash, dash, and sh).
#'
#' ## ANSI colour support
#' At startup, `experimentTmux` sets the tmux session option
#' `default-terminal = "tmux-256color"`.  This ensures that all subsequently
#' created panes advertise a full-colour ANSI terminal, which is required for
#' R packages such as `cli` and `crayon` to render coloured/dynamic output
#' correctly.  Without this, connections that arrive via Windows PowerShell
#' -> SSH -> tmux often inherit `TERM=screen` or no `TERM` at all, causing
#' R to fall back to plain-text output.  The setting is applied globally to the
#' session (`-g`) and persists for the session's lifetime; it does not modify
#' `~/.tmux.conf`.
#'
#' @param df data.frame with one row per job. Its column names become objects in
#'   the worker, assigned before `global_path` is sourced. In the launchers
#'   (`experimentTmux()` and the others), needed only when `queue_path` does not exist yet; an existing queue is resumed (in
#'   `experimentTmux()`, see `onExistingQueue`). Optional columns `.group`,
#'   `.after` and `.afterType` split the jobs into groups that run one after
#'   another (see [experimentGroups]); a `status` column sets rows' starting
#'   status (see [experimentStatus]).
#' @param onExistingQueue What to do when `queue_path` already exists and `df`
#'   is given. `"resume"` (default) keeps the existing queue, with its `DONE`
#'   and `RUNNING` rows, and warns about rows of `df` it lacks; `"append"` adds
#'   those rows as `PENDING`; `"rebuild"` starts a new queue from `df`.
#' @param forceLocalQueueToGS Logical. If `TRUE`, overwrite the Google Sheet
#'   queue with the local `df` even if the sheet already has rows. Default
#'   `FALSE`.
#' @param enableGSSync Logical. If `TRUE`, start an additional tmux pane
#'   that periodically syncs the local queue file to a Google Sheet (requires
#'   `ss_id`).  Default `FALSE`.
#' @param global_path Path to the R script each worker sources for each job,
#'   usually a project's `global.R`. An absolute path is safest; for remote or
#'   cluster workers it must be on storage they can read.
#' @param n_workers Number of workers (tmux panes, background R sessions or
#'   Slurm jobs). Default: `length(cores)` if `cores` is given, otherwise 4.
#'   With `.group` in the queue, a named vector gives groups their own workers
#'   (`c(fit = 1, 2)`: one for `fit`, two for any group); see
#'   [experimentGroups].
#' @param delay_after_split Numeric. Seconds to wait after each `split-window`. Default `2`.
#' @param delay_after_layout Numeric. Seconds to wait after `select-layout`. Default `0.2`.
#' @param delay_between_R_start Numeric. Seconds to wait after starting R in each pane.
#'   Default `0.1`.
#' @param delay_before_source Numeric. Seconds panes 2..n wait before claiming their first
#'   job. Default `60`.
#' @param stagger_by Numeric. Additional seconds per pane beyond pane 2:
#'   pane `i > 1` waits `delay_before_source + (i - 2) * stagger_by`. Default `delay_before_source`.
#' @param activeRunningPath Folder for the `Running_*` flag files a worker
#'   writes while a job runs. A job that crashes leaves its flag behind, to be
#'   removed by hand. Default `getOption("spades.activeRunningPath")`; if that
#'   is `NULL`, a `logs` folder beside the queue (see
#'   [tmuxActiveRunningPath()]).
#' @param folderWithIterInFilename A quoted expression (it can use `runName`)
#'   giving a folder whose file names hold a job's iteration number, used to
#'   show progress. Default `getOption("spades.folderWithIterInFilename",
#'   NULL)`.
#' @param statusCalculate A quoted expression, evaluated for each row with the
#'   row's columns in scope, that fills the row's display columns, such as its
#'   progress. Default `getOption("spades.statusCalculate", NULL)`; see
#'   [statusCalculate_LandR()].
#' @param continue Logical. Reserved for future single-shot mode; currently ignored.
#' @param queue_path Path to the queue `.rds` file, which is created if it does
#'   not exist. An absolute path is safest; for remote or cluster workers it
#'   must be on shared storage. In the launchers, the default is a `tmux_queue.rds`,
#'   `future_queue.rds` or `sbatch_queue.rds` beside `global_path`; the `tmux*`
#'   queue functions have no default.
#' @param on_interrupt `"requeue"` (default) or `"fail"`: what happens to a job
#'   that is interrupted (Ctrl-C). `"requeue"` puts it back as `PENDING` for
#'   another worker; `"fail"` marks it `INTERRUPTED` and stops this worker. A
#'   job that errors is marked `ERROR`, which no worker claims until the next
#'   launch on this queue (see [experimentStatus]).
#' @param ss_id Optional Google Sheet (or Drive folder) ID. When given, the
#'   queue is kept in sync with that sheet, so its status can be watched there
#'   and workers on other machines can share it. `NULL` (default): the local
#'   `.rds` file only.
#' @param email Optional e-mail address of the Google account for gargle OAuth,
#'   used with `ss_id`. It is passed on to the workers.
#' @param cache_path Optional path to the gargle OAuth token cache, used for
#'   Google Sheets and Drive. It is passed on to the workers.
#' @param on_error `"stop"` or `"continue"`: what a worker does after a job
#'   errors. `"stop"` ends that worker (in tmux it stays at the prompt with the
#'   error, call stack and [lastTraceback()]); `"continue"` goes on to the next
#'   job it can claim. The row is marked `ERROR` either way. Default `"stop"`,
#'   except `"continue"` in `experimentSBATCH()`, where no one is at a prompt.
#' @param pane_mode `"killAndNewPane"` or `"reuse"`. `"reuse"` runs every job in
#'   the same R session. `"killAndNewPane"` runs one job, opens a fresh pane to
#'   take over, and closes its own, so no memory carries over between jobs.
#'   Default `"killAndNewPane"` in `experimentTmux()` and `"reuse"` in
#'   `tmuxRunWorkerLoop()`. Outside tmux, `experimentTmux()` runs the jobs one
#'   after another in the calling R session, as `"reuse"`, and returns when the
#'   queue is empty.
#' @param cores `NULL` (default) for workers on this machine, or a character
#'   vector of machine names reachable by passwordless SSH (`"localhost"` for
#'   this one), recycled to `n_workers`. Each remote machine is first set up to
#'   match this one (packages, project files; see Details).
#' @param workersToMonitor Character vector of pane titles to monitor (currently unused).
#' @param runNameLabel A quoted expression of `q`, the queue
#'   (`readRDS(queue_path)`), giving each job's label in log files, pane titles
#'   and the Google Sheet. Default `quote(colnames(q)[1:2])`: the first two
#'   columns.
#' @param set_mouse Logical. Enable tmux mouse support (pane selection, scroll). Default `TRUE`.
#' @param copyModules Logical. If `TRUE` and `cores` names remote machines, copy
#'   (rsync) the folder in `getOption("spades.modulePath")` to the same path on
#'   each of them before the workers start. Warns and skips if that option is
#'   not set. Default `FALSE`.
#' @param ... Additional arguments passed to `.setup_remote_machine()`.
#'
#' @section Related tmux helpers:
#' \tabular{ll}{
#'   **Function** \tab **Purpose** \cr
#'   [tmuxPrepareQueueFromDF()] \tab Build a file-backed queue RDS from a data.frame of runs \cr
#'   [tmuxRunNextWorker()] \tab Claim and run one queued job in the current R session \cr
#'   [tmuxRunWorkerLoop()] \tab Loop of `tmuxRunNextWorker()` inside a worker pane \cr
#'   [tmuxRefreshQueueStatus()] \tab Re-evaluate job status from output files and heartbeats \cr
#'   [tmuxMirrorQueueToSheets()] \tab Mirror a local queue RDS to a Google Sheet \cr
#'   [tmuxListPanes()] \tab List every pane across every tmux server on this machine \cr
#'   [tmuxFindDuplicates()] \tab Surface panes running the same job (duplicate claims) \cr
#'   [tmuxSetPaneTitle()] \tab Rewrite a pane's title by matching its current title \cr
#'   [tmuxKillPanes()] \tab Kill a set of panes by ID (tear-down) \cr
#'   [tmuxSetMouse()] \tab Enable or disable tmux mouse mode \cr
#'   [tmuxActiveRunningPath()] \tab Default path for per-run "active" flag files \cr
#'   [localHostLabel()] \tab Short cluster alias for this machine (`/etc/hosts` lookup) \cr
#' }
#'
#' @return Invisibly returns a character vector of tmux pane IDs for the spawned workers.
#'   Pass these to `tmuxKillPanes()` to tear down all workers at once.
#' @export
#'
#' @examples
#' \dontrun{
#' # --- Minimal: build a tiny global.R, then run a 2 x 2 experiment ---
#' tdir <- file.path(tempdir(), "experimentTmux-demo")
#' dir.create(tdir, showWarnings = FALSE, recursive = TRUE)
#' writeLines(
#'   'message("scenario=", .scenario, " rep=", .rep); Sys.sleep(2)',
#'   file.path(tdir, "global.R")
#' )
#' expt <- expand.grid(.scenario = c("A", "B"), .rep = 1:2,
#'                     stringsAsFactors = FALSE)
#'
#' workers <- experimentTmux(
#'   df          = expt,
#'   global_path = file.path(tdir, "global.R"),
#'   cores       = rep("localhost", 2L),
#'   queue_path  = file.path(tdir, "queue.rds")
#' )
#'
#' # --- Live inspection while panes run ---
#' experimentMonitor()                       # tmux pane scan (no args)
#' experimentMonitor(stats = TRUE)           # adds CPU / RAM / state per pane
#' tmuxListPanes()                           # alias of experimentMonitor()
#' queueRead(file.path(tdir, "queue.rds"))   # full queue snapshot
#' tmuxFindDuplicates(workers)               # any double-claimed jobs?
#' tmuxRefreshQueueStatus(file.path(tdir, "queue.rds"))   # reset stuck rows
#'
#' # --- Basic local usage with explicit pane sizing ---
#' workers <- experimentTmux(
#'   global_path         = "/abs/path/to/global.R",
#'   queue_path          = "/abs/path/to/queue.rds",
#'   n_workers           = 4,
#'   pane_mode           = "killAndNewPane",
#'   delay_before_source = 60,
#'   stagger_by          = 60,
#'   set_mouse           = TRUE
#' )
#'
#' # --- Mixed local + remote ---
#' # Runs 2 workers on localhost and 2 on remote host "sbw".
#' # .setup_remote_machine("sbw", ...) is called automatically before workers start.
#' workers <- experimentTmux(
#'   global_path = "/abs/path/to/global.R",
#'   queue_path  = "/abs/path/to/queue.rds",
#'   cores       = c("localhost", "localhost", "sbw", "sbw"),
#'   pane_mode   = "killAndNewPane",
#'   email       = "you@example.com",
#'   cache_path  = "/abs/path/to/.secret",
#'   ss_id       = "your-google-sheet-id"
#' )
#'
#' # --- Tear down all workers ---
#' tmuxKillPanes(workers)
#'
#' # --- Restart a single broken pane ---
#' # In the broken pane, press Up then Enter to re-run the last command.
#' }
#' @param sync_library `NULL` (default) or a character vector of package
#'   specifications for `Require::Install()`. If given, [syncProjectLibrary()] runs
#'   once, now, in a fresh process and only while no worker is alive, before any
#'   worker starts. Never sync per job.
#' @param snapshot_library Logical (default `TRUE`). Each worker session takes a
#'   private copy of the project library before loading anything from it, so an
#'   install into the shared library cannot break a running job. See
#'   [librarySnapshot].
#' @inheritParams .workerDevLibrary
experimentTmux <- function(df,
                           global_path = "global.R",
                           cores = NULL,
                           n_workers = if (is.null(cores)) 4L else length(cores),
                           delay_after_split = 0.4,
                           delay_after_layout = 0.4,
                           delay_between_R_start = 0.0,
                           delay_before_source = 60,
                           stagger_by = delay_before_source,
                           set_mouse = TRUE,
                           statusCalculate = getOption("spades.statusCalculate"),
                           # quote(file.path("outputs", runName, "figures", "fireSense_SpreadFit", "objFun"))
                           folderWithIterInFilename = getOption("spades.folderWithIterInFilename"),
                           # quote(file.path("outputs", runName, "figures", "fireSense_SpreadFit", "hists"))),
                           # --- new arguments ---
                           activeRunningPath = getOption("spades.activeRunningPath"),
                           continue = TRUE,
                           queue_path = NULL,
                           on_interrupt = c("requeue", "fail"),
                           on_error = c("stop", "continue"),
                           pane_mode = c("killAndNewPane", "reuse"),
                           ss_id = NULL,
                           forceLocalQueueToGS = FALSE,
                           onExistingQueue = c("resume", "append", "rebuild"),
                           enableGSSync = FALSE,
                           email = getOption("gargle_oauth_email"),
                           cache_path = getOption("gargle_oauth_cache"),
                           workersToMonitor = unique(if (is.null(cores)) "localhost" else cores),
                           runNameLabel = quote(colnames(q)[1:2]),
                           copyModules = FALSE,
                           sync_library = NULL,
                           snapshot_library = TRUE,
                           devPackages = NULL,
                           devInstallFun = NULL,
                           ...) {
  
  # -- dependency check
  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("Package 'processx' is required. Install it with install.packages('processx').", call. = FALSE)
  }

  # -- shared library: sync once now, with no worker alive, never per job
  if (!is.null(sync_library))
    syncProjectLibrary(sync_library, activeRunningPath = activeRunningPath)

  # -- dev library: built once, now, with no worker alive; it is not written to, so no snapshot
  dev_library <- .workerDevLibrary(devPackages, devInstallFun)
  if (!is.null(dev_library)) snapshot_library <- FALSE

  # -- warn if any cores are remote and local tmux is not in a systemd scope.
  # Without a scope, a local logout / session end can SIGHUP the tmux server and
  # kill the bash while-loops that drive remote workers.
  # Start tmux with:  tmuxs='systemd-run --user --scope tmux'  to avoid this.
  has_remote <- !is.null(cores) && any(!cores %in% .localHostNames())
  if (has_remote && .Platform$OS.type == "unix") {
    tmux_pid <- tryCatch(
      as.integer(trimws(system2("tmux", c("display-message", "-p", "#{pid}"),
                                stdout = TRUE, stderr = FALSE))),
      error = function(e) NA_integer_
    )
    if (!is.na(tmux_pid)) {
      cgroup_lines <- tryCatch(readLines(paste0("/proc/", tmux_pid, "/cgroup"), warn = FALSE),
                               error = function(e) character(0))
      in_scope <- any(grepl("\\.scope", cgroup_lines))
      if (!in_scope)
        message("NOTE: tmux is NOT running under a systemd user scope.\n",
                "  Remote workers may die if your local session is interrupted.\n",
                "  Start tmux with:  systemd-run --user --scope tmux\n",
                "  (alias: tmuxs='systemd-run --user --scope tmux')")
    }
  }

  on_interrupt <- match.arg(on_interrupt)
  on_error     <- match.arg(on_error)
  pane_mode    <- match.arg(pane_mode)
  onExistingQueue <- match.arg(onExistingQueue)
  # on_error     <- match.arg(on_error)

  # Cache scenario fields from df so positional pathBuild() calls in
  # runNameLabel / statusCalculate work without an explicit queueRead().
  if (!missing(df) && !is.null(df))
    scenarioFieldsSet(setdiff(names(df), meta_cols))

  # -- preconditions
  
  # Normalize to absolute paths immediately so worker panes launched via
  # `Rscript -e "..."` (which start in ~) can always locate these files.
  global_path <- normalizePath(global_path, mustWork = FALSE)
  if (is.null(queue_path)) {
    queue_path <- file.path(dirname(global_path), "tmux_queue.rds")
  }
  queue_path <- normalizePath(queue_path, mustWork = FALSE)
  # Materialize the queue from `df` on first run; preserve existing state on resume.
  # Without this, worker panes hit stopifnot(file.exists(queue_path)) in
  # tmuxRunNextWorker() and exit silently before any job runs.
  # An existing queue stays authoritative -- that is what makes a resume keep its
  # DONE/RUNNING rows -- but tmuxReconcileQueueWithDF() says so out loud when `df`
  # holds rows the queue does not, instead of discarding `df` silently, and
  # `onExistingQueue` offers append/rebuild.
  if (!missing(df) && is.data.frame(df))
    tmuxReconcileQueueWithDF(df, queue_path, onExistingQueue = onExistingQueue)

  # Save ... args to RDS so panes can load complex objects (lists, etc.) directly
  dots_path <- file.path(dirname(queue_path), ".tmux_dots.rds")
  if (length(list(...)) > 0L) {
    saveRDS(list(...), dots_path)
  } else if (file.exists(dots_path)) {
    unlink(dots_path)
  }
  # data.table::setDT(q)
  # list2env(as.list(q[, -..meta_cols]), envir = environment())
  # runNameLabel <- eval(runNameLabel)

  if (!is.null(ss_id)) {
    if (!is.null(email))      options(gargle_oauth_email = email)
    if (!is.null(cache_path)) options(gargle_oauth_cache = cache_path)
    options(gargle_oauth_client_type = "web")
  }
  # GS sync: check for existing sheet state before overwriting
  if (!is.null(queue_path)) {
    # tmuxRefreshQueueStatus(queue_path, runNameLabel = runNameLabel)
    
    if (!is.null(ss_id)) {
      isDir <- isGoogleDriveDirectory(ss_id)
      if (isTRUE(isDir)) {
        reproducible::.requireNamespace("googledrive", stopOnFALSE = TRUE)
        # googledrive::drive_auth()
        
        # 1. Derive the name from the local queue file
        sheet_name <- gsub("\\.rds$", "", basename(queue_path))
        
        # 2. Check if it already exists in that folder to avoid duplicates
        existing <- googledrive::drive_ls(googledrive::as_id(ss_id), pattern = sheet_name)
        
        if (nrow(existing) > 0) {
          ss_id <- existing$id[1]
        } else {
          reproducible::.requireNamespace("googlesheets4", stopOnFALSE = TRUE)
          # googlesheets4::gs4_auth()
          # 3. Create the sheet (defaults to root) then move it to the folder
          googlesheets4::gs4_auth()
          googledrive::drive_auth()
          # googledrive::drive_auth(path = "~/genial-cycling-408722-788552a3ecac.json")
          # googlesheets4::gs4_auth(path = "~/genial-cycling-408722-788552a3ecac.json")
          
          new_sheet <- googlesheets4::gs4_create(name = sheet_name, sheets = "Status")
          googledrive::drive_mv(file = googledrive::as_id(new_sheet),
                                path = googledrive::as_id(ss_id))
          ss_id <- as.character(googledrive::as_id(new_sheet))
        }
      }
    }
  }
  
  if (!is.null(ss_id)) {
    # if (!is.null(email))      options(gargle_oauth_email = email)
    # if (!is.null(cache_path)) options(gargle_oauth_cache = cache_path)
    gs_q <- try(.gs_read_queue(ss_id), silent = TRUE) 

    # The queue that will be pushed below. Start from the local file (already
    # reconciled with `df` above); the merge branch replaces it with the merged
    # sheet contents when the sheet already holds rows. Without this a fresh
    # sheet left `q` unassigned and the push serialised base::q instead.
    q <- .queue_read(queue_path)

    if (!inherits(gs_q, "try-error") && nrow(gs_q) > 0L && isFALSE(forceLocalQueueToGS)) {
      # Validate GS column names against df before using GS data.
      # GS strips leading dots, so we write `.col` as `dotcol` and revert on read.
      # If the reversal fails (GS stored `col` instead of `dotcol`), the reverted
      # name will still be `col`  -- mismatching `.col` in df  -- and runNameLabel eval
      # will give "object '.col' not found".  Catch this early with a clear message.
      if (!missing(df) && !is.null(df)) {
        gs_names_reverted <- names(revertDotNames(data.table::copy(data.table::setDT(gs_q))))
        gs_data_cols  <- setdiff(gs_names_reverted, meta_cols)
        df_data_cols  <- setdiff(names(df),         meta_cols)
        extra_in_gs   <- setdiff(gs_data_cols, df_data_cols)
        missing_in_gs <- setdiff(df_data_cols, gs_data_cols)
        if (length(extra_in_gs) > 0L || length(missing_in_gs) > 0L) {
          msg_parts <- character(0)
          if (length(missing_in_gs))
            msg_parts <- c(msg_parts,
              paste0("  In df but missing from GS : ", paste(missing_in_gs, collapse = ", ")))
          if (length(extra_in_gs))
            msg_parts <- c(msg_parts,
              paste0("  In GS but missing from df : ", paste(extra_in_gs, collapse = ", ")))
          stop(
            "Google Sheet column names do not match 'df'.\n",
            "This usually means GS lost the leading dot from a column name\n",
            "(e.g. '.samplingRange' was stored as 'samplingRange' instead of 'dotsamplingRange').\n",
            "Fix the sheet header row so dot-prefixed columns are stored with the 'dot' prefix,\n",
            "or pass forceLocalQueueToGS = TRUE to overwrite the sheet with the local df.\n",
            paste(msg_parts, collapse = "\n"),
            call. = FALSE
          )
        }
      }
      ## The sheet holds every value as text. Restore the types from `df` (or the local
      ## queue) before this becomes the local queue, or a resumed queue loses them for
      ## good: a numeric `.rep` was saved as "1".
      q <- .gs_restore_types(data.table::setDT(gs_q),
                             template = if (!missing(df) && !is.null(df)) df else q)
      # GS has existing state  -- merge rather than overwrite
      # data_cols <- gsub("^.", "", data_cols)
      # data.table::setnames(q, new = gsub("^\\.", "", names(q)), old = names(q))
      # runNameLabel <- gsub("^\\.", "", runNameLabel)
      # for (rn in runNameLabel) {
      #   if (!is.character(q[[rn]])) {
      #     set(q, NULL, rn, as.character(q[[rn]]))
      #   }
      # }
      
      # data_cols  <- setdiff(names(q), meta_cols)
      # gs_dcols   <- intersect(data_cols, names(gs_q))
      # browser()
      # 
      # # any rows not represented
      # newRows <- gs_q[!q, on = runNameLabel]
      # localRowThatisDifftOnGS <- q[!gs_q, on = runNameLabel]
      # if (NROW(newRows)) {
      #   q <- rbindlist(list())
      # }
      # 
      # # Row-matching keys from data columns
      # local_keys <- apply(q[,  ..data_cols, drop = FALSE], 1, paste, collapse = "\t")
      # gs_keys    <- apply(gs_q[, ..gs_dcols, drop = FALSE], 1, paste, collapse = "\t")
      # 
      # # For rows present in local df: use GS metadata where row matches
      # for (j in seq_len(nrow(q))) {
      #   gs_match <- which(gs_keys == local_keys[j])
      #   if (length(gs_match) > 0L) {
      #     gs_row <- gs_q[gs_match[1L], ]
      #     for (mc in intersect(meta_cols, names(gs_q)))
      #       q[[mc]][j] <- gs_row[[mc]]
      #   }
      #   # No match -> row is new in this run, stays PENDING
      # }
      # 
      # # Append GS rows not present in local df (history from prior runs)
      # gs_only <- which(!gs_keys %in% local_keys)
      # if (length(gs_only) > 0L) {
      #   gs_extra <- gs_q[gs_only, , drop = FALSE]
      #   # Align columns to local schema; fill missing with NA
      #   for (col in setdiff(names(q), names(gs_extra)))
      #     gs_extra[[col]] <- NA
      #   q <- rbind(q, gs_extra[, names(q), drop = FALSE])
      # }

      .queue_write(q, queue_path)
    }

  }
  if (!is.data.frame(df)) stop("'df' must be a data.frame.", call. = FALSE)
  # A launch runs what is left: HOLD and ERROR rows back to PENDING, RUNNING rows of dead
  # workers back in the queue (see ?experimentStatus). Then the record gets it: the sheet,
  # when there is one. Not a silent try: a failed push leaves workers reading a sheet that
  # does not match the queue they were given.
  .reclaimDeadSlurmRows(queue_path)   # asks squeue, so before the lock
  q <- .queue_modify(queue_path, .queueAtLaunch)
  if (!is.null(ss_id))
    tryCatch(.gs_push_queue(ss_id, q),
             error = function(e) warning("Could not push the queue to the Google Sheet (",
                                         ss_id, "): ", conditionMessage(e), call. = FALSE))
  tmuxRefreshQueueStatus(queue_path, runNameLabel = runNameLabel, statusCalculate = statusCalculate,
                            activeRunningPath = activeRunningPath, ...)
  if (!file.exists(global_path)) {
    warning("global_path not found from master R working directory: ", global_path)
  }
  
  # the group each worker serves (NA: any); see ?experimentGroups
  worker_groups <- .workerGroups(n_workers, .queueGroups(.queue_read(queue_path)), pool = TRUE)
  n_workers <- length(worker_groups)
  if (n_workers < 1L) stop("'n_workers' must be >= 1.", call. = FALSE)
  
  # if (!is.null(queue_path)) {
  #   # tmuxRefreshQueueStatus(queue_path, runNameLabel = runNameLabel)
  #   
  #   if (!is.null(ss_id)) {
  #     isDir <- isGoogleDriveDirectory(ss_id)
  #     if (isTRUE(isDir)) {
  #       reproducible::.requireNamespace("googledrive", stopOnFALSE = TRUE)
  #       # googledrive::drive_auth()
  #       
  #       # 1. Derive the name from the local queue file
  #       sheet_name <- gsub("\\.rds$", "", basename(queue_path))
  # 
  #       # 2. Check if it already exists in that folder to avoid duplicates
  #       existing <- googledrive::drive_ls(googledrive::as_id(ss_id), pattern = sheet_name)
  #       
  #       if (nrow(existing) > 0) {
  #         ss_id <- existing$id[1]
  #       } else {
  #         reproducible::.requireNamespace("googlesheets4", stopOnFALSE = TRUE)
  #         # googlesheets4::gs4_auth()
  #         # 3. Create the sheet (defaults to root) then move it to the folder
  #         googlesheets4::gs4_auth(email = email, cache = cache_path)
  #         googledrive::drive_auth(email = email, cache = cache_path)
  #         # googledrive::drive_auth(path = "~/genial-cycling-408722-788552a3ecac.json")
  #         # googlesheets4::gs4_auth(path = "~/genial-cycling-408722-788552a3ecac.json")
  #         
  #         new_sheet <- googlesheets4::gs4_create(name = sheet_name, sheets = "Status")
  #         googledrive::drive_mv(file = googledrive::as_id(new_sheet),
  #                               path = googledrive::as_id(ss_id))
  #         ss_id <- as.character(googledrive::as_id(new_sheet))
  #       }
  #     }
  #   }
  # }
  
  activeRunningPath <- tmuxActiveRunningPath(activeRunningPath = activeRunningPath, queue_path)
  
  inTmux <- Sys.getenv("TMUX") != ""

  # Convert a local absolute path to its remote equivalent (same relative to ~).
  # Used in both the tmux pane loop and the non-tmux fallback.
  .to_remote_path <- function(p) {
    if (is.null(p)) return(p)
    sub(paste0("^", path.expand("~")), "~", normalizePath(p, mustWork = FALSE))
  }

  # Resolve cores. Setup runs in parallel inside each pane (see below).
  if (is.null(cores)) cores <- rep("localhost", n_workers)
  workersOnHost <- .workersPerHost(cores, n_workers)

  # Clean up any stale ready-flags from a previous run
  .unique_remote_hosts <- setdiff(unique(cores), .localHostNames())
  for (.host in .unique_remote_hosts) {
    unlink(.setup_flag_path(.host, activeRunningPath, c("ready", "failed")))
  }

  if (inTmux) {
    #stop("Not inside tmux. Start/attach to a tmux session first.", call. = FALSE)
    #}
    
    # -- resolve current tmux window
    target_win <- .tmux_current_window()
    system("tmux set -g pane-border-status top") # sets so titles have names
    .tmux_run("set-option", "-g", "default-terminal", "tmux-256color") # ensures ANSI/colour detection works for R cli/crayon (e.g. Windows SSH -> tmux)
    
    # -- list existing panes
    pre <- .tmux_out("list-panes", "-t", target_win, "-F", "#{pane_id}")
    
    # -- mouse on, if requested
    if (set_mouse) tmuxSetMouse(TRUE)
    
    # 1. Create a new pane for the sync process
    if (!is.null(queue_path)) {
      #   # tmuxRefreshQueueStatus(queue_path, runNameLabel = runNameLabel)
      #   
      # The cluster monitor needs only the queue; the Google Sheet sync pane (below) needs ss_id.
      #     isDir <- isGoogleDriveDirectory(ss_id)
      #     if (isTRUE(isDir)) {
      #       reproducible::.requireNamespace("googledrive", stopOnFALSE = TRUE)
      #       # googledrive::drive_auth()
      #       
      #       # 1. Derive the name from the local queue file
      #       sheet_name <- gsub("\\.rds$", "", basename(queue_path))
      #       
      #       # 2. Check if it already exists in that folder to avoid duplicates
      #       existing <- googledrive::drive_ls(googledrive::as_id(ss_id), pattern = sheet_name)
      #       
      #       if (nrow(existing) > 0) {
      #         ss_id <- existing$id[1]
      #       } else {
      #         reproducible::.requireNamespace("googlesheets4", stopOnFALSE = TRUE)
      #         # googlesheets4::gs4_auth()
      #         # 3. Create the sheet (defaults to root) then move it to the folder
      #         googlesheets4::gs4_auth(email = email, cache = cache_path)
      #         googledrive::drive_auth(email = email, cache = cache_path)
      #         # googledrive::drive_auth(path = "~/genial-cycling-408722-788552a3ecac.json")
      #         # googlesheets4::gs4_auth(path = "~/genial-cycling-408722-788552a3ecac.json")
      #         
      #         new_sheet <- googlesheets4::gs4_create(name = sheet_name, sheets = "Status")
      #         googledrive::drive_mv(file = googledrive::as_id(new_sheet),
      #                               path = googledrive::as_id(ss_id))
      #         ss_id <- as.character(googledrive::as_id(new_sheet))
      #       }
      #     }
      
      # 1. Create the Monitoring Pane (Detached)
      mon_id <- .tmux_out("split-window", "-d", "-v", "-t", target_win, "-P", "-F", "#{pane_id}")
      
      # 2. Label it for 2025 observability
      .tmux_run("select-pane", "-t", mon_id, "-T", "Cluster_Monitor")
      
      # 3. Construct the R command
      # We deparse the vector to ensure it's passed correctly as a character string
      # workersToMonitor
      # workersToMonitor <- c("birds", "biomass", "camas", "carbon", "caribou", "coco",
      #                   "core", "dougfir", "fire", "mpb", "sbw", "mega",
      #                   "acer", "abies", "pinus")
      
      mon_cmd <- sprintf(
        "clusters::monitorCluster(cores = %s)",
        deparse1(workersToMonitor)
      )
      
      # 4. Launch in the new pane
      .tmux_run("select-layout", "-t", target_win, "tiled")
      .tmux_run("select-pane", "-t", mon_id, "-T", "Cluster_Monitor")
      
      .tmux_send_rscript(mon_id, mon_cmd, file.path(activeRunningPath, "cluster_monitor.R"))
      

      if (isTRUE(enableGSSync) && !is.null(ss_id)) {
        # 1. Create the sync pane DETACHED (-d) and capture its unique ID (%)
        # This ensures the focus stays on the Master Pane
        sync_pane_id <- .tmux_out("split-window", "-d", "-v", "-t", target_win, "-P", "-F", "#{pane_id}")
        .tmux_run("select-layout", "-t", target_win, "tiled")

        # 2. Prepare the command as a SINGLE line to prevent shell splitting
        # Load ... args from RDS so complex objects (lists, etc.) reach statusCalculate
        dots_preamble_sync <- if (file.exists(dots_path)) {
          sprintf("if (file.exists(%s)) list2env(readRDS(%s), envir = .GlobalEnv); ",
                  deparse1(dots_path), deparse1(dots_path))
        } else ""

        cache_path_norm <- .normalizeCachePath(cache_path)

        sync_cmd <- sprintf(
          "%soptions(gargle_oauth_email = %s, gargle_oauth_cache = %s); SpaDES.project:::.sync_loop_internal(queue_path=%s, ss_id=%s, email=%s, runNameLabel=quote(%s), statusCalculate=quote(%s), cache_path=%s)",
          dots_preamble_sync,
          deparse1(email),
          deparse1(cache_path_norm),
          deparse1(normalizePath(queue_path)),
          deparse1(as.character(ss_id)),
          deparse1(email),
          deparse1(runNameLabel),
          deparse1(statusCalculate, collapse = "\n"),
          deparse1(cache_path_norm)
        )

        # 3. Send keys to the specific ID
        .tmux_send_rscript(sync_pane_id, sync_cmd, file.path(activeRunningPath, "gsheet_sync.R"))

        # 4. Label the pane for clarity
        .tmux_run("select-pane", "-t", sync_pane_id, "-T", "GSheet_Sync")
      }
    }
    
    # -- Recycle cores; define helpers used per-iteration in the merged loop.
    cores_full <- rep_len(cores, n_workers)

    # For remote panes, the first pane per unique host runs .setup_remote_machine()
    # then starts working; subsequent panes for the same host wait for a local
    # flag file before starting, so all setups happen in parallel across hosts.
    setup_assigned <- character(0)
    # Capture the GitHub PAT from THIS interactive session so that the Rscript
    # subprocess running .setup_remote_machine() gets the correct token.
    # The subprocess may hit a different (stale) git credential store entry.
    # Write to a temp file (not the command line) to keep the token off ps/top.
    .local_pat_file <- NULL
    local({
      .pat <- tryCatch(gitcreds::gitcreds_get()$password, error = function(e) NULL)
      if (!is.null(.pat) && nzchar(.pat)) {
        f <- tempfile()
        writeLines(.pat, f)
        Sys.chmod(f, mode = "0600")
        .local_pat_file <<- f
      }
    })

    # Detect if SpaDES.project is loaded from a dev source in THIS session.
    # pkgload::pkg_path() succeeds only when devtools::load_all() is active.
    # Pass the source path to .setup_remote_machine so the Rscript subprocess
    # (which only sees the installed binary) can still rsync the dev version.
    # suppressWarnings: pkgload's cli error formatter calls normalizePath() on
    # the failing package name, generating a noisy "No such file" warning that
    # leaks past the surrounding tryCatch when load_all is not active.
    .sp_dev_path <- suppressWarnings(tryCatch(
      normalizePath(pkgload::pkg_path("SpaDES.project"), mustWork = TRUE),
      error = function(e) NULL
    ))
    # Also treat as dev if source version > installed version.
    if (is.null(.sp_dev_path)) {
      .sp_src <- tryCatch(find.package("SpaDES.project"), error = function(e) NULL)
      if (!is.null(.sp_src) && file.exists(file.path(.sp_src, "DESCRIPTION"))) {
        .sp_src_ver <- tryCatch(
          as.character(read.dcf(file.path(.sp_src, "DESCRIPTION"), "Version")[[1L]]),
          error = function(e) "0"
        )
        .sp_inst_ver <- tryCatch(
          as.character(packageVersion("SpaDES.project", lib.loc = .libPaths()[1L])),
          error = function(e) "0"
        )
        if (tryCatch(numeric_version(.sp_src_ver) > numeric_version(.sp_inst_ver),
                     error = function(e) FALSE))
          .sp_dev_path <- .sp_src
      }
    }

    .module_path <- if (isTRUE(copyModules)) {
      mp <- getOption("spades.modulePath")
      if (is.null(mp) || !nzchar(mp)) {
        warning("copyModules = TRUE but getOption('spades.modulePath') is not set; skipping module rsync.",
                call. = FALSE)
        NULL
      } else {
        normalizePath(mp, mustWork = FALSE)
      }
    } else {
      NULL
    }

    # Ask about writes to each remote's home folder here, where an interactive session can ask;
    # the setup Rscript below is not interactive, and does not see this session's options.
    .homeOK <- if (pane_mode == "killAndNewPane")
      vapply(setdiff(unique(cores_full), "localhost"), .remoteHomeWritesOK, logical(1))
    setup_expr_for <- function(host) {
      sprintf(
        ## this session's libraries, so setup runs the same SpaDES.project and copies the same packages
        ".libPaths(%s); SpaDES.project:::.setup_remote_machine(%s, %s, %s, extra_args_path=%s, cache_path=%s, sp_dev_path=%s, local_pat_file=%s, module_path=%s, homeOK=%s)",
        deparse1(.libPaths()),
        deparse1(host),
        deparse1(normalizePath(global_path, mustWork = FALSE)),
        deparse1(normalizePath(queue_path,  mustWork = FALSE)),
        deparse1(if (!is.null(dots_path) && file.exists(dots_path))
                   normalizePath(dots_path) else NULL),
        deparse1(.normalizeCachePath(cache_path)),
        deparse1(.sp_dev_path),
        deparse1(.local_pat_file),
        deparse1(.module_path),
        deparse1(.homeOK[[host]])
      )
    }
    # Remote panes stop when this R session has ended: while waiting for setup, and between jobs.
    launcher_alive    <- .launcher_alive_bash(Sys.getpid())
    launcher_gone_msg <- .launcher_gone_bash(Sys.getpid())
    # Probe passwordless SSH; if it fails, copy the local public key to the
    # remote (~/.ssh/authorized_keys) via ssh-copy-id.
    ssh_ready_bash <- function(host)
      sprintf(
        "ssh -o BatchMode=yes -o ConnectTimeout=5 %s true 2>/dev/null || ssh-copy-id %s",
        host, host
      )
    setup_bash_for <- function(host, first)
      paste(ssh_ready_bash(host), "&&",
            .setup_bash(host, activeRunningPath, Sys.getpid(),
                        setup_cmd = if (first) paste(
                          "env R_DEFAULT_PACKAGES=datasets,utils,grDevices,graphics,stats,methods Rscript -e",
                          shQuote(setup_expr_for(host)))))

    # -- Merged loop: create each pane, retile, and immediately send its
    # startup command.  Pane 1's remote setup starts running while pane 2 is
    # still being created  -- no waiting for all N panes before work begins.
    worker_ids <- character()
    # A headless session (nobody attached) stays 80x24 and runs out of room after
    # three or four panes; give it enough rows for every pane before splitting.
    existing <- try(length(.tmux_out("list-panes", "-t", target_win)), silent = TRUE)
    if (inherits(existing, "try-error")) existing <- 1L
    .tmux_ensure_window_capacity(target_win, n_panes = n_workers + existing)
    for (i in seq_len(n_workers)) {
      # 1. Create pane detached so focus stays on Master
      new_id <- .tmux_out("split-window", "-d", "-v", "-t", target_win, "-P", "-F", "#{pane_id}")
      worker_ids <- c(worker_ids, new_id)
      # MANDATORY: reset layout immediately so the next split has room
      .tmux_run("select-layout", "-t", target_win, "tiled")
      Sys.sleep(delay_after_split)

      # 2. Per-worker paths and payload expression
      pre_sleep <- if (i == 1L) 0 else (delay_before_source + max(0, i - 2) * stagger_by)
      is_remote <- cores_full[i] != "localhost"
      qp  <- if (is_remote) .to_remote_path(queue_path)        else queue_path
      gp  <- if (is_remote) .to_remote_path(global_path)       else global_path
      arp <- if (is_remote) .to_remote_path(activeRunningPath) else activeRunningPath
      dp  <- if (is_remote) .to_remote_path(dots_path)         else dots_path
      payload <- .build_worker_r_expr(
        queue_path        = qp,
        global_path       = gp,
        on_interrupt      = on_interrupt,
        on_error          = on_error,
        runNameLabel      = runNameLabel,
        activeRunningPath = arp,
        ss_id             = ss_id,
        pane_mode         = pane_mode,
        email             = email,
        cache_path        = .normalizeCachePath(cache_path),
        dots_path         = if (file.exists(dots_path)) dp else NULL,
        lib_path          = .libPaths(),
        snapshot_library  = snapshot_library,
        dev_library       = dev_library,
        n_workers_on_host = workersOnHost[i],
        group             = worker_groups[i]
      )

      # 3. Send startup command immediately to the freshly created pane.
      # The pane is typed ONE short command, `bash <launcher>`: a long typed line was garbled or
      # dropped under load. The launcher (and the worker's R profile) are files, so up-arrow, Enter
      # in the pane starts the same worker again.
      launcher <- file.path(activeRunningPath, sprintf("worker_launch_%02d.sh", i))
      # Build a multi-line R script sourced via R_PROFILE_USER that:
      #  1. Loads the worker call into readline history (up-arrow to re-run)
      #  2. Echoes it so it is visible in the pane
      #  3. Wraps execution in tryCatch + withCallingHandlers:
      #     - withCallingHandlers captures sys.calls() while stack is intact
      #     - tryCatch error handler shows the error and keeps R at '>'
      #     - On success tmuxRunWorkerLoop() calls quit(0) -> bash while-loop
      #       restarts for the next job
      # R_PROFILE_USER silently swallows errors that reach its startup
      # tryCatch, so we MUST catch and display here.
      # PAT reader injected into every worker script.
      # ~/.Rprofile is bypassed when R_PROFILE_USER is set, so the reader we
      # wrote to ~/.Rprofile during setup never fires.  Embed it here instead.
      # Path mirrors local_lib (same on localhost and remote by design).
      .remote_pat_file <- file.path(.libPaths()[1L], ".spades_github_pat")
      .pat_reader_line  <- .pat_reader_code(.remote_pat_file)

        .make_script <- function(expr, pre_sleep = 0, host_label = NULL) {
          hl <- if (!is.null(host_label) && !host_label %in% .localHostNames())
            host_label
          else
            trimws(system("hostname -s", intern = TRUE, ignore.stderr = TRUE)[1L])
          c(
            .tmux_profile_head(),
            # Load GITHUB_PAT from the file written during setup so pak/gh can
            # authenticate even though ~/.Rprofile is skipped here.
            .pat_reader_line,
            # Stagger delay (pane 2+): only fires on the FIRST R session for this
            # pane.  A flag file (R_PROFILE_USER path + ".started") is created
            # after sleeping so that subsequent while-loop iterations skip it.
            # NOTE: must run BEFORE Sys.unsetenv('R_PROFILE_USER') below because
            # the flag file path is derived from R_PROFILE_USER.
            if (pre_sleep > 0) c(
              "local({",
              "  .flag <- paste0(Sys.getenv('R_PROFILE_USER'), '.started')",
              sprintf("  if (!file.exists(.flag)) { Sys.sleep(%g); writeLines('', .flag) }", pre_sleep),
              "})"
            ) else NULL,
            # Unset R_PROFILE_USER so Rscript workers spawned by makeClusterPSOCK
            # don't inherit it and re-source this startup script.
            "Sys.unsetenv('R_PROFILE_USER')",
            paste0(".wc <- ", deparse1(expr)),
            # Load worker call into readline history so up-arrow re-runs it.
            "local({.h <- tempfile(); writeLines(.wc, .h); try(utils::loadhistory(.h), silent = TRUE); try(file.remove(.h), silent = TRUE); invisible(NULL)})",
            # Session header + OSC 2 pane-title (requires PTY; works via ssh -t).
            # Store the prefix in an option so tmuxRunNextWorker can append runName.
            "local({",
            paste0("  .host  <- ", deparse1(hl)),
            "  .node  <- Sys.info()[[\"nodename\"]]",
            "  .pid   <- Sys.getpid()",
            # <machine>-<pid>: the host label goes in front only when it names a different machine
            # (a remote worker's cores-list name), not the local short hostname again.
            "  .title <- if (nzchar(.host) && !identical(sub(\"\\\\..*$\", \"\", .host), sub(\"\\\\..*$\", \"\", .node))) paste0(.host, \"-\", .node, \"-\", .pid) else paste0(.node, \"-\", .pid)",
            "  options(.spades_pane_prefix = .title)",
            "  cat(sprintf(\"\\033]2;%s\\007\", .title))",
            "  message(\"\\n\", strrep(\"-\", 60))",
            "  message(\"[\", format(Sys.time(), \"%H:%M:%S\"), \"] New worker session\",",
            "          \"  node: \", .node, \"  PID: \", .pid)",
            "})",
            'message("\\nWorker call (up-arrow to re-run):\\n", .wc, "\\n")',
            ".spades_tb <- NULL",
            "tryCatch(",
            "  withCallingHandlers({",
            paste0("    ", expr),
            "  }, error = function(.e) {",
            "    .spades_tb <<- sys.calls()",
            "  }),",
            "  error = function(.e) {",
            "    .cl <- conditionCall(.e)",
            "    if (!is.null(.cl))",
            '      message("Error in ", deparse(.cl, nlines = 1L), " :\\n  ", conditionMessage(.e))',
            "    else",
            '      message("Error: ", conditionMessage(.e))',
            '    message("\\n(call stack in .spades_tb -- type traceback(.spades_tb) to inspect)")',
            '    message("\\nq(status=1L) to restart loop | q() to stop.")',
            "  }",
            ")"
          )
        }
      if (is_remote && pane_mode == "killAndNewPane") {
        # Setup preamble: first pane per unique host runs .setup_remote_machine()
        # and writes a flag; subsequent panes for the same host wait for it.
        first_for_host <- !cores_full[i] %in% setup_assigned
        if (first_for_host) setup_assigned <- c(setup_assigned, cores_full[i])
        setup_pre <- paste0(setup_bash_for(cores_full[i], first_for_host), " && ")

        ## beside the launcher (not in tempdir): up-arrow re-runs the launcher after this R session has ended
        first_script <- tempfile(tmpdir = activeRunningPath, fileext = ".R")
        writeLines(.make_script(payload, pre_sleep = pre_sleep, host_label = cores_full[i]), first_script)
        remote_first <- paste0("/tmp/", basename(first_script))
        remote_loop  <- remote_first
        scp_pre      <- sprintf("scp -q %s %s:%s",
                                shQuote(first_script), cores_full[i], remote_first)

        # ssh -t: PTY for interactive R (readline, OSC 2, Ctrl+C).
        # SIGHUP fix: `trap '' HUP` in bash sets SIGHUP->SIG_IGN; `exec` replaces
        # bash with R and POSIX guarantees SIG_IGN is preserved across exec.
        # makeClusterPSOCK workers that inherit and close the PTY slave fd can no
        # longer kill R via SIGHUP.  stdout stays on the PTY (no nohup.out redirect).
        # R_PROFILE_USER: sources the worker script at startup (no shell quoting needed).
        r_run <- function(rpath) {
          inner <- sprintf(
            paste0("trap '' HUP; exec env ", .workerEnvArg(), " R_PROFILE_USER=%s R_DEFAULT_PACKAGES=datasets,utils,grDevices,graphics,stats,methods R --no-save --no-restore --interactive"),
            rpath)
          sprintf("BASH_ENV= ssh -t -o SendEnv=BASH_ENV -o ServerAliveInterval=60 -o ServerAliveCountMax=120 %s bash -c %s",
                  cores_full[i], shQuote(inner))
        }
        bash_cmd <- sprintf("trap '' INT; if %s%s && { %s || { %s; false; }; }; then %s; _st=$?; while [ $_st -ne 0 ]; do sleep 2; if ! %s; then %s; break; fi; %s; _st=$?; done; fi",
                            setup_pre, scp_pre, launcher_alive, launcher_gone_msg,
                            r_run(remote_first), launcher_alive, launcher_gone_msg, r_run(remote_loop))
        remote_node <- tryCatch(
          trimws(system2("ssh", c(cores_full[i], "hostname -s"), stdout = TRUE,
                         stderr = FALSE)[1L]),
          error = function(e) ""
        )
        pane_title <- if (nzchar(remote_node) && remote_node != cores_full[i])
          paste0(cores_full[i], "-", remote_node)
        else
          cores_full[i]
        .tmux_run("select-pane", "-t", worker_ids[i], "-T", pane_title)
        .tmux_send_launcher(worker_ids[i], bash_cmd, launcher)
      } else if (is_remote) {
        # Remote + reuse mode: single SSH session; R loops internally.
        # Write a minimal R script and run it via R_PROFILE_USER so the session
        # is interactive (OSC 2 title updates work, errors stay at '>').
        remote_script  <- tempfile(tmpdir = activeRunningPath, fileext = ".R")
        remote_path    <- paste0("/tmp/", basename(remote_script))
        writeLines(c(
          if (pre_sleep > 0) sprintf("Sys.sleep(%g)", pre_sleep) else NULL,
          payload
        ), remote_script)
        scp_cmd <- sprintf("scp -q %s %s:%s",
                           shQuote(remote_script), cores_full[i], remote_path)
        ssh_cmd <- sprintf(
          paste0("BASH_ENV= ssh -t -o SendEnv=BASH_ENV %s env ", .workerEnvArg(), " R_PROFILE_USER=%s R_DEFAULT_PACKAGES=datasets,utils,grDevices,graphics,stats,methods R --no-save --no-restore --interactive"),
          cores_full[i], shQuote(remote_path)
        )
        remote_node2 <- tryCatch(
          trimws(system2("ssh", c(cores_full[i], "hostname -s"), stdout = TRUE, stderr = FALSE)[1L]),
          error = function(e) ""
        )
        pane_title2 <- if (nzchar(remote_node2) && remote_node2 != cores_full[i])
          paste0(cores_full[i], "-", remote_node2)
        else
          cores_full[i]
        .tmux_run("select-pane", "-t", worker_ids[i], "-T", pane_title2)
        .tmux_send_launcher(worker_ids[i], paste(scp_cmd, "&&", ssh_cmd), launcher)
      } else {
        # Local worker: use R --interactive with R_PROFILE_USER so that on error
        # tmuxRunWorkerLoop returns to the '>' prompt instead of exiting (Rscript exits
        # unconditionally when the script ends; R --interactive does not).
        # Write to activeRunningPath (not tempfile) so the script survives q() and
        # can be re-run from the pane without stalling on a deleted tempfile.
        local_script <- file.path(activeRunningPath,
                                  sprintf("worker_startup_local_%02d.R", i))
        writeLines(.make_script(payload, pre_sleep = pre_sleep), local_script)
        # Clear test-harness env vars that R inherits from `R CMD check` /
        # `R CMD test`. R_TESTS points at the harness's startup script; if the
        # new pane's R reads it the session never reaches global.R and the
        # tests time out with no output files. R_BROWSER / R_PDFVIEWER are
        # set to "false" by check and cause noise on first plot.
        .tmux_send_launcher(worker_ids[i], paste("exec", .localWorkerRCmd(local_script)), launcher)
      }
    }  # end merged loop

    if (length(worker_ids) < n_workers)
      stop(sprintf("Expected %d new worker panes, found %d.", n_workers, length(worker_ids)))

  } else {
    # Not inside tmux: run the queue's jobs one after another in this R session. Call the
    # loop itself, not the worker script: that script is written for a fresh R, and would
    # quit() this session (killAndNewPane) and change its working directory, .libPaths()
    # and R_PROFILE_USER.
    worker_ids <- NA_character_
    message("Not inside a tmux session; running the queue's jobs one after another ",
            "in this R session.")
    # as the worker script does: the extra objects go where global.R is sourced
    if (file.exists(dots_path)) list2env(readRDS(dots_path), envir = .GlobalEnv)
    owd <- setwd(dirname(normalizePath(queue_path, mustWork = FALSE)))
    on.exit(setwd(owd), add = TRUE)
    tmuxRunWorkerLoop(queue_path = queue_path, global_path = global_path,
                      on_interrupt = on_interrupt, on_error = on_error,
                      runNameLabel = runNameLabel, activeRunningPath = activeRunningPath,
                      ss_id = ss_id, pane_mode = "reuse", email = email,
                      cache_path = .normalizeCachePath(cache_path),
                      snapshot_library = FALSE, n_workers_on_host = workersOnHost[1L])
  }

  invisible(worker_ids)
}


#' @section `tmuxRunNextWorker()`:
#' Run one queued job (claim-next semantics) in the current R session.
#'
#' @param heartbeat_interval_s numeric; seconds between heartbeats while the job runs
#' @param afterGroupsEnded Logical (default `FALSE`). `TRUE` in a worker started after the
#'   groups it waits for have ended (a Slurm job with `--dependency`, as [experimentSBATCH()]
#'   writes it): a row of those groups still `PENDING` or `INTERRUPTED` has no worker left,
#'   so it does not hold up an `afterany` row and makes an `afterok` row never run. See
#'   [experimentGroups].
#' @return `tmuxRunNextWorker()`: "ok" | "interrupt" | "empty" (if no pending work found) | "wait" (none ready yet:
#'   the groups in `.after` of the rows left are still running); used by tmuxRunWorkerLoop()
#' @export
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxRunNextWorker <- function(queue_path, global_path,
                          on_interrupt = c("requeue","fail"),
                          heartbeat_interval_s = 60,
                          runNameLabel = quote(colnames(q)[1:2]),
                          statusCalculate = getOption("spades.statusCalculate"),
                          # quote(file.path("outputs", runName, "figures", "fireSense_SpreadFit", "objFun"))
                          folderWithIterInFilename = getOption("spades.folderWithIterInFilename"),
                          # quote(file.path("outputs", runName, "figures", "fireSense_SpreadFit", "hists"))),
                          activeRunningPath = getOption("spades.activeRunningPath"),
                          ss_id = NULL, group = NULL, afterGroupsEnded = FALSE) {
  if (missing(global_path))
    global_path <- "global.R"
  stopifnot(file.exists(global_path))
  on_interrupt <- match.arg(on_interrupt)

  PANE      <- if (.inSessionWorker()) "" else Sys.getenv("TMUX_PANE")
  use_gs    <- !is.null(ss_id)

  # ---- Google Sheets backend ----
  if (use_gs) {
    .trace <- isTRUE(getOption("spades.mirror.trace", FALSE)) ||
              nzchar(Sys.getenv("SPADES_MIRROR_TRACE"))
    worker_id <- .workerId()
    if (.trace) message(sprintf("[gs-worker] claim attempt by %s queue_path=%s",
                                worker_id, as.character(queue_path)))
    claimed   <- .gs_claim_next_job(ss_id, worker_id, queue_path = queue_path, group = group,
                                    afterGroupsEnded = afterGroupsEnded)
    if (inherits(claimed, "gs_claim_wait")) return("wait")
    if (is.null(claimed)) {
      if (.trace) message("[gs-worker] claim -> NULL (queue empty); exiting loop")
      return("empty")
    }
    if (inherits(claimed, "gs_claim_lost")) {
      if (.trace) message("[gs-worker] claim -> lost (collision); will retry")
      return("lost")
    }

    row_i     <- claimed$row_index
    sheet_row <- claimed$sheet_row
    col_pos   <- claimed$col_positions
    q         <- claimed$data
    data.table::setDT(q)
    q <- revertDotNames(q)
    if (.trace) message(sprintf("[gs-worker] claimed row_i=%s sheet_row=%s",
                                row_i, sheet_row))
    
    data_cols    <- setdiff(names(q), meta_cols)
    scenarioFieldsSet(data_cols)   # for positional pathBuild() in runNameLabel / statusCalculate

    # Per-job scenario environment. data columns + traceback breadcrumb live
    # here, not in .GlobalEnv. global.R is sourced with `local = scn_env`,
    # so unqualified references in the user's script (e.g. `.samplingRange`)
    # still resolve, but no user-visible state is leaked into the REPL's
    # global env. Use SpaDES.project::lastTraceback() for post-mortem
    # inspection — that accessor reads `.pkgEnv$lastScn$.spades_tb`.
    ## The sheet gives every value back as text. Restore the column types from the
    ## local queue rather than evaluating each cell as R code: eval(parse(text = "14.3"))
    ## turned the ELF name "14.3" into the number 14.3 (and would turn "4.10" into 4.1),
    ## while "5.3.1", which does not parse, stayed a string.
    q <- .gs_restore_types(q, .queue_read(queue_path))
    scn_env <- new.env(parent = globalenv())
    for (nm in data_cols)
      assign(nm, q[[nm]][[1L]], envir = scn_env)
    .pkgEnv$lastScn <- scn_env

    # Compute runName from runNameLabel. As in the queue-status refresh, evaluate it where `q` is the
    # claimed queue row and the data columns are visible: the usual label, quote(colnames(q)[1]),
    # gives column NAMES, and their values name the job. Evaluated in scn_env alone, `q` is base::q
    # (quit), so the run name, the "Claimed job:" line and the pane title's ELF came out empty.
    runName <- tryCatch({
      labelEnv <- new.env(parent = scn_env)
      assign("q", q, envir = labelEnv)
      raw <- if (is.symbol(runNameLabel)) as.character(runNameLabel)
             else eval(runNameLabel, envir = labelEnv)
      rn <- if (is.character(raw) && length(raw) > 0L && all(raw %in% names(q))) {
        getRunName(q, 1L, raw)
      } else {
        paste(as.character(raw), collapse = "-")
      }
      gsub("[^[:alnum:]_.:-]", "-", rn)
    }, error = function(e) "")
    if (!nzchar(runName))
      runName <- gsub("[^[:alnum:]_.:-]", "-", paste(q[[data_cols[1L]]][1L], collapse = "-"))

    message("\n[", format(Sys.time(), "%H:%M:%S"), "] Claimed job: ", runName)

    # on.exit guard: if quit() is called from inside source(global_path)  --
    # e.g. pak::pak() restarting after a package update  -- it bypasses all
    # tryCatch / on.exit. reg.finalizer(..., onexit=TRUE) IS called by R
    # before it exits, and we capture `.guard_env` via closure so the
    # finalizer doesn't need to retrieve any package state from .GlobalEnv.
    .guard_env             <- new.env(parent = emptyenv())
    .guard_env$done        <- FALSE
    .guard_env$ss_id       <- ss_id
    .guard_env$sheet_row   <- sheet_row
    .guard_env$col_pos     <- col_pos
    .guard_env$runName     <- runName
    .guard_env$queue_path  <- queue_path
    .guard_env$row_i       <- row_i
    local({
      ge2 <- .guard_env   # closed over by the finalizer below
      reg.finalizer(globalenv(), function(unused_env) {
        if (isTRUE(ge2$done)) return(invisible())
        try(message(
          "\nWARNING: R exiting before job outcome recorded for '", ge2$runName, "'.",
          "\n  Likely cause: quit() called inside source(global_path) (e.g. pak restart).",
          "\n  Marking INTERRUPTED in GS."
        ), silent = TRUE)
        .gs_record_job_end(ge2$ss_id, ge2$sheet_row, ge2$row_i, ge2$col_pos,
                           ge2$queue_path, "quit", "fail",
                           "R exited before the job outcome was recorded (quit() inside global.R?)")
      }, onexit = TRUE)
    })

    try({
      .prefix <- getOption(".spades_pane_prefix", "")
      .pane_title <- if (nzchar(.prefix)) paste0(.prefix, "-", runName) else runName
      # OSC 2 propagates through the SSH PTY to local tmux and updates
      # #{pane_title}  -- works for both local and remote panes.
      # Guard against polluting non-tmux log files with raw escape bytes.
      if (!.inSessionWorker() && (nzchar(Sys.getenv("TMUX")) || isatty(stdout()))) cat(sprintf("\033]2;%s\007", .pane_title))
      # select-pane -T is more reliable but requires a local TMUX_PANE id.
      if (nzchar(PANE)) {
        if (exists(".tmux_run", mode = "function"))
          .tmux_run("select-pane", "-t", PANE, "-T", .pane_title)
        else
          processx::run("tmux", c("select-pane", "-t", PANE, "-T", .pane_title),
                        echo_cmd = FALSE, echo = FALSE, error_on_status = FALSE)
      }
    }, silent = TRUE)
    
    # Heartbeat: write directly to GS
    if (FALSE) {
      hb_thread <- try(parallel::mcparallel({
        repeat {
          Sys.sleep(heartbeat_interval_s)
          hb_vals <- get_latest_heartbeat(current_run, folderWithIterInFilename = folderWithIterInFilename)
          .gs_write_cells(ss_id, sheet_row,
                          updates       = list(heartbeat_at = hb_vals$ts, heartbeat_iter = hb_vals$iter),
                          col_positions = col_pos)
        }
      }), silent = TRUE)
    }

    # withCallingHandlers runs the error handler WITHOUT unwinding the call
    # stack, so traceback() shows the full chain inside source(global_path).
    # After the handler returns, the error propagates naturally to R's
    # top-level handler (interactive session stays alive).
    # tryCatch(interrupt=) wraps the outside so interrupts are still caught.
    lastErr <- NA_character_
    outcome <- tryCatch(
      withCallingHandlers({
        .saveJobResult(source(global_path, local = scn_env)$value, scn_env, row_i)
        "ok"
      }, error = function(e) {
        # Capture call stack while frames are still intact, then mark ERROR.
        assign(".spades_tb", sys.calls(), envir = scn_env)
        lastErr <<- .errText(e)
        .gs_record_job_end(ss_id, sheet_row, row_i, col_pos, queue_path, "error", on_interrupt, lastErr)
        # Return NULL so the error re-signals to the outer tryCatch below.
      }),
      error = function(e) {
        lastErr <<- .errTextIfMissing(lastErr, e)
        .cl <- conditionCall(e)
        if (!is.null(.cl))
          message("Error in ", deparse(.cl, nlines = 1L), " :\n  ", conditionMessage(e))
        else
          message("Error: ", conditionMessage(e))
        message("\n(call stack stashed -- type traceback(SpaDES.project::lastTraceback()) to inspect)")
        message("\nThe row is marked ERROR; the next launch on this queue runs it again.")
        "error"
      },
      interrupt = function(e) {
        ## Recorded too: a row that requeues because someone pressed Ctrl-C should not
        ## look the same as one that requeued because the job blew up.
        lastErr <<- "interrupted (Ctrl-C)"
        "interrupt"
      }
    )

    now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    message("[", now, "] Job finished: ", runName, "  outcome=", outcome)

    .gs_record_job_end(ss_id, sheet_row, row_i, col_pos, queue_path, outcome, on_interrupt, lastErr)
    try(.setPaneTitle(PANE, paste0(.pane_title, ": ", .jobEndUpdates(outcome, on_interrupt, txtRunning)$status)), silent = TRUE)
    .guard_env$done <- TRUE   # disarm the reg.finalizer quit() guard
    return(outcome)
  }

  # ---- File-based backend (original) ----
  stopifnot(file.exists(queue_path))
  if (!requireNamespace("filelock", quietly = TRUE))
    stop("Package 'filelock' is required.")

  LOCKF <- paste0(queue_path, ".lock")

  activeRunningPath <- tmuxActiveRunningPath(activeRunningPath = activeRunningPath, queue_path)
  # Rows of dead Slurm jobs: squeue is asked before the lock, every worker waits on it
  .reclaimDeadSlurmRows(queue_path)
  lck <- filelock::lock(LOCKF, timeout = Inf)
  on.exit(try(filelock::unlock(lck), silent = TRUE), add = TRUE)
  q <- readRDS(queue_path)
  q <- revertDotNames(q)
  # RUNNING rows of this machine whose worker died go back in the queue first. Under the
  # lock this cannot race a claim, which writes the row's process_id under the same lock.
  # Rows of other machines are reclaimed by the launcher and tmuxRefreshQueueStatus().
  dead <- .deadRunningRows(q, "local")
  if (length(dead)) {
    q <- .reclaimRows(q, dead)
    .queue_write(q, queue_path)
  }

  # Convert runNameLabel to a character column-name vector.
  # If it is a bare symbol like quote(.samplingRange), deparse it to get the name.
  # If it is a call like quote(colnames(q)[1:2]), evaluate it now that q is in scope.
  runNameLabel <- if (is.symbol(runNameLabel)) as.character(runNameLabel)
                  else eval(runNameLabel, envir = environment())

  claim <- .claimableRow(q, group, afterGroupsEnded)
  if (is.na(claim$i)) {
    filelock::unlock(lck)
    return(if (claim$wait) "wait" else "empty")
  }
  i <- claim$i

  data_cols <- setdiff(names(q), meta_cols)
  scenarioFieldsSet(data_cols)   # for positional pathBuild() in runNameLabel / statusCalculate

  if (is.null(runNameLabel)) {
    if (length(data_cols) == 0L)
      stop("No data columns available to infer 'runNameLabel'.")
    runNameLabel <- data_cols[1L]
  }
  if (!all(runNameLabel %in% names(q)))
    stop(sprintf("runNameLabel '%s' is not a column in the queue.", runNameLabel))

  # Per-job scenario environment — see the GS branch above. Keeps user-side
  # state out of .GlobalEnv. lastTraceback() exposes the captured traceback.
  scn_env <- new.env(parent = globalenv())
  for (nm in data_cols)
    assign(nm, q[[nm]][[i]], envir = scn_env) # [[ ]]: a list column's cell is the list, not a list of it
  .pkgEnv$lastScn <- scn_env

  q <- .applyUpdates(q, i, .claimUpdates(if (nzchar(PANE)) PANE else .workerId()))

  # The row's RUNNING status and its Running_*.rds marker file are written under the same
  # lock, so a reader sees both or neither.
  current_run <- getRunName(q, i, runNameLabel)
  runName     <- gsub("[^[:alnum:]_.:-]", "-", as.character(current_run))
  activeRunningPath <- tmuxActiveRunningPath(activeRunningPath = NULL, queue_path)
  startedFile <- file.path(activeRunningPath, paste0("Running_", runName, "_", Sys.getpid(), "_.rds"))
  dir.create(dirname(startedFile), recursive = TRUE, showWarnings = FALSE)
  saveRDS(runName, file = startedFile)
  .queue_write(q, queue_path)
  filelock::unlock(lck)

  on.exit(try(unlink(startedFile), silent = TRUE), add = TRUE)

  try({
    .prefix <- getOption(".spades_pane_prefix", "")
    .pane_title <- if (nzchar(.prefix)) paste0(.prefix, "-", runName) else runName
    if (!.inSessionWorker() && (nzchar(Sys.getenv("TMUX")) || isatty(stdout()))) cat(sprintf("\033]2;%s\007", .pane_title))
    if (nzchar(PANE)) {
      if (exists(".tmux_run", mode = "function"))
        .tmux_run("select-pane", "-t", PANE, "-T", .pane_title)
      else
        processx::run("tmux", c("select-pane", "-t", PANE, "-T", .pane_title),
                      echo_cmd = FALSE, echo = FALSE, error_on_status = FALSE)
    }
  }, silent = TRUE)

  
  if (FALSE) {
    hb_thread <- try(parallel::mcparallel({
      repeat {
        Sys.sleep(heartbeat_interval_s)
        hb_vals <- get_latest_heartbeat(current_run, folderWithIterInFilename = folderWithIterInFilename)
        l2 <- filelock::lock(LOCKF, timeout = 10)
        on.exit(try(filelock::unlock(l2), silent = TRUE), add = TRUE)
        if (!is.null(l2)) {
          q2  <- readRDS(queue_path)
          q2 <- revertDotNames(q2)
          
          idx <- which(q2$status == txtRunning & q2$claimed_by == PANE)
          if (length(idx)) {
            q2$heartbeat_at[idx]   <- hb_vals$ts
            q2$heartbeat_iter[idx] <- hb_vals$iter
            .queue_write(q2, queue_path)
          }
          filelock::unlock(l2)
        }
      }
    }), silent = TRUE)
  }

  lastErr <- NULL
  outcome <- tryCatch(
    withCallingHandlers({
      .saveJobResult(source(global_path, local = scn_env)$value, scn_env, i)
      "ok"
    }, error = function(e) {
      # Capture call stack while frames are still intact, then mark ERROR.
      assign(".spades_tb", sys.calls(), envir = scn_env)
      lastErr <<- .errText(e)
      lck2 <- try(filelock::lock(LOCKF, timeout = 10L), silent = TRUE)
      if (!inherits(lck2, "try-error") && !is.null(lck2)) {
        try({
          q2 <- readRDS(queue_path)
          .queue_write(.applyJobEnd(q2, i, "error", on_interrupt, lastErr), queue_path)
        }, silent = TRUE)
        try(filelock::unlock(lck2), silent = TRUE)
      }
      # Return NULL so the error re-signals to the outer tryCatch below.
    }),
    error = function(e) {
      lastErr <<- .errTextIfMissing(lastErr, e)
      .cl <- conditionCall(e)
      if (!is.null(.cl))
        message("Error in ", deparse(.cl, nlines = 1L), " :\n  ", conditionMessage(e))
      else
        message("Error: ", conditionMessage(e))
      message("\n(call stack stashed -- type traceback(SpaDES.project::lastTraceback()) to inspect)")
      message("\nThe row is marked ERROR; the next launch on this queue runs it again.")
      "error"
    },
    interrupt = function(e) "interrupt"
  )

  lck <- filelock::lock(LOCKF, timeout = Inf)
  on.exit(try(filelock::unlock(lck), silent = TRUE), add = TRUE)
  q <- readRDS(queue_path)
  q <- .applyJobEnd(q, i, outcome, on_interrupt, lastErr)
  .queue_write(q, queue_path)
  filelock::unlock(lck)
  try(.setPaneTitle(PANE, paste0(.pane_title, ": ", q$status[i])), silent = TRUE)
  # if (!is.null(hb_thread)) try(tools::pskill(hb_thread$pid), silent = TRUE)
  outcome
}

#' @section `tmuxRunWorkerLoop()`:
#' Run queued jobs repeatedly (pane-local loop).
#'
#' @param stop_file optional path; if present, stop after current iteration
#' @param dots_path Path to the `.rds` holding the launcher's extra `...` args, loaded into
#'   `.GlobalEnv` before the first job (`reuse`); forwarded to
#'   replacement panes so they can reload complex objects before sourcing.
#' @param dev_library `NULL`, or `c(<dev>, <stable>)` when the launcher was given
#'   `devPackages`. Forwarded to replacement panes, which start with the same options
#'   and `.libPaths()`.
#' @param n_workers_on_host Number of workers the launcher runs on this host. This
#'   session's GDAL block cache is capped at its share of the host's RAM, and terra
#'   results go to disk, unless the user set these; see `.workerResourceDefaults()`.
#' @param exitOnError Logical. If `TRUE` and any job the loop ran ended in `ERROR`,
#'   the function returns with attribute `exitStatus = 1L`; the worker command
#'   `experimentSBATCH()` writes then exits R with that status, so that a batch
#'   scheduler (Slurm `--dependency=afterok`) sees the failure. Default `FALSE`.
#' @param group `NULL` (default: rows of any group) or the queue group (`.group`) whose rows this worker claims. A row is claimed only once the groups in its `.after` have finished; see [experimentGroups].
#' @return `tmuxRunWorkerLoop()`: Invisibly, `TRUE` or the last job's result; with attribute `exitStatus` when
#'   the worker's R session should end (see `pane_mode` and `exitOnError`).
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxRunWorkerLoop <- function(queue_path, global_path,
                          on_interrupt = c("requeue", "fail"),
                          on_error = c("stop", "continue"),
                          heartbeat_interval_s = 60,
                          stop_file = NULL,
                          activeRunningPath = getOption("spades.activeRunningPath"),
                          runNameLabel = quote(colnames(q)[1:2]),
                          ss_id = NULL,
                          pane_mode = c("reuse", "killAndNewPane"),
                          email = getOption("gargle_oauth_email"),
                          cache_path = getOption("gargle_oauth_cache"),
                          dots_path = NULL,
                          snapshot_library = TRUE,
                          dev_library = NULL,
                          n_workers_on_host = 1L,
                          exitOnError = FALSE,
                          group = NULL, afterGroupsEnded = FALSE) {
  if (length(group) && is.na(group)) group <- NULL
  on_interrupt <- match.arg(on_interrupt)
  on_error     <- match.arg(on_error)
  pane_mode    <- match.arg(pane_mode)
  # Library snapshots: drop those left by dead workers, and make sure this
  # session's own one (made by the startup script) goes when R exits.
  try(sweepLibrarySnapshots(c(activeRunningPath, .snapshotDirs())), silent = TRUE)
  if (nzchar(Sys.getenv("SPADES_PROJECT_LIB_SNAPSHOT"))) .registerSnapshotRelease()
  # A parallel worker that reached here inherited a worker profile through
  # R_PROFILE_USER. It must connect back to its parent, not claim a job: the
  # parent's cluster setup would hang and every job would fan out into more jobs.
  if (.isParallelWorkerProcess()) {
    message("tmuxRunWorkerLoop(): this R process (pid ", Sys.getpid(),
            ") is a parallel worker spawned by another R session; ",
            "not starting the queue worker loop.")
    return(invisible(FALSE))
  }
  # setupProject() starts reproducible's showCache pre-warm, a forked scan that
  # only speeds up a later interactive showCache(). A queue worker never makes
  # that call, so the fork is an idle extra process for the whole job.
  options(reproducible.showCachePreWarm = FALSE)
  # terra / GDAL / PROJ settings for one of several workers on this host; not for the user's own
  # session, where experimentSequential() runs its worker
  if (!isTRUE(getOption("SpaDES.project.inSessionWorker")))
    .workerResourceDefaults(n_workers_on_host)
  # Authenticate with Google before any sheet access.
  # Setting options alone is not sufficient in a non-interactive Rscript session;
  # gs4_auth() must be called explicitly so gargle loads the cached token.
  options(gargle_oauth_client_type = "web")
  if (!is.null(email))      options(gargle_oauth_email = email)
  if (!is.null(cache_path)) options(gargle_oauth_cache = cache_path)
  if (!is.null(ss_id) && !is.null(email) && !is.null(cache_path)) {
    tryCatch(
      googlesheets4::gs4_auth(email = email, cache = cache_path),
      error = function(e) message("gs4_auth warning: ", conditionMessage(e))
    )
  }

  if (missing(global_path)) global_path <- "global.R"

  # ------------------------------------------------------------------
  # killAndNewPane: run one job, respawn this pane in-place, die.
  # respawn-pane -k replaces the current pane's process with a fresh
  # Rscript  -- same tmux position, no split/retile needed.
  # ------------------------------------------------------------------
  if (pane_mode == "killAndNewPane") {
    if (!is.null(stop_file) && isTRUE(file.exists(stop_file))) return(invisible(TRUE))

    res <- .runNextOrWait(stop_file, queue_path, global_path, on_interrupt,
                          heartbeat_interval_s, runNameLabel = runNameLabel,
                          activeRunningPath = activeRunningPath, ss_id = ss_id, group = group,
                          afterGroupsEnded = afterGroupsEnded)

    should_continue <- .workerContinues(res, on_interrupt, on_error)

    if (should_continue && nzchar(Sys.getenv("TMUX"))) {
      # Local tmux pane: respawn-pane replaces this process with a fresh R session.
      # Use R --interactive (not Rscript) so that if a future job errors, R stays
      # at '>' instead of exiting when the startup script finishes.
      # (Remote workers are handled by the bash while-loop in the local pane.)
      PANE            <- Sys.getenv("TMUX_PANE")
      # Use activeRunningPath (not tempfile) so the script survives q() and can be
      # re-run from the pane without stalling on a deleted tempfile.
      .respawn_script <- file.path(activeRunningPath, "worker_respawn.R")
      .write_respawn_profile(.build_worker_r_expr(
                   queue_path        = queue_path,
                   global_path       = global_path,
                   on_interrupt      = on_interrupt,
                   on_error          = on_error,
                   runNameLabel      = runNameLabel,
                   activeRunningPath = activeRunningPath,
                   ss_id             = ss_id,
                   pane_mode         = "killAndNewPane",
                   email             = email,
                   cache_path        = cache_path,
                   dots_path         = dots_path,
                   lib_path          = .libPaths(),
                   snapshot_library  = snapshot_library,
                   dev_library       = dev_library,
                   n_workers_on_host = n_workers_on_host,
                   group             = group
                 ), .respawn_script, file.path(.libPaths()[1L], ".spades_github_pat"))
      # Clear inherited test-harness env vars (R_TESTS / R_BROWSER /
      # R_PDFVIEWER from `R CMD check` / `R CMD test`) for parity with the
      # local-worker startup at the top of experimentTmux(). Without this,
      # a respawned pane re-enters R with R_TESTS pointing at the harness
      # startup script and never reaches the worker's profile.
      respawn_cmd <- .localWorkerRCmd(.respawn_script)
      .pushScreenToHistory(PANE)
      .tmux_run("respawn-pane", "-k", "-t", PANE, respawn_cmd)
    }
    if (should_continue) {
      # Job ran OK (res=ok), errored with on_error = "continue" (row left ERROR) or incomplete (res=interrupt+requeue) ->
      # exit 1 so the remote bash `while !` condition fails -> loop continues.
      message("[", format(Sys.time(), "%H:%M:%S"), "] res=", res,
              "  -- restarting R session for next job")
      flush(stderr()); flush(stdout())
      Sys.sleep(0.5)   # let PTY flush before SSH connection drops
      ## The worker script quits with this status (.build_worker_r_expr()): package code must not call q()
      return(invisible(structure(res, exitStatus = 1L)))
    } else {
      # Queue has nothing claimable or interrupt+fail: stay at '>' so the user can debug.
      message("\nWorker idle: res=", res,
              if (identical(res, "empty"))
                "\n  Nothing left to claim. A new launch on this queue runs its HOLD and ERROR rows again."
              else "\n  q(status=1L) to retry  |  q() to stop the loop")
      return(invisible(res))
    }
  }

  # ------------------------------------------------------------------
  # reuse (default): loop inside the same R session
  # ------------------------------------------------------------------
  # The launcher's `...`, which global_path expects to find. killAndNewPane loads them in
  # the script of each new R session; reuse has only this one session.
  if (!is.null(dots_path) && file.exists(dots_path))
    list2env(readRDS(dots_path), envir = .GlobalEnv)
  anyError <- FALSE
  repeat {
    if (!is.null(stop_file) && isTRUE(file.exists(stop_file))) break
    res <- .runNextOrWait(stop_file, queue_path, global_path, on_interrupt,
                          heartbeat_interval_s, runNameLabel = runNameLabel,
                          activeRunningPath = activeRunningPath, ss_id = ss_id, group = group,
                          afterGroupsEnded = afterGroupsEnded)
    anyError <- anyError || identical(res, "error")
    if (!.workerContinues(res, on_interrupt, on_error)) break
    Sys.sleep(stats::runif(1, 0.05, 0.2))
  }
  ## The worker command quits with this status (R/sbatch.R): package code must not call q()
  if (isTRUE(exitOnError) && anyError) return(invisible(structure(TRUE, exitStatus = 1L)))
  invisible(TRUE)
}


## tmuxRunNextWorker(), again every .afterPollSeconds() while it returns "wait" (the rows left
## wait for their `.after` groups), until a row has run, none is left or the stop file appears.
.runNextOrWait <- function(stop_file, ...) {
  waited <- FALSE
  repeat {
    res <- tmuxRunNextWorker(...)
    if (!identical(res, "wait")) return(res)
    if (!is.null(stop_file) && isTRUE(file.exists(stop_file))) return("empty")
    if (!waited) message("[", format(Sys.time(), "%H:%M:%S"), "] Waiting: the rows left wait for their `.after` groups")
    waited <- TRUE
    Sys.sleep(.afterPollSeconds())
  }
}


#' @section `tmuxKillPanes()`:
#' Kill a set of tmux panes (e.g., those spawned by experimentTmux).
#'
#' Development utility: kills all panes identified by their tmux pane IDs.
#' Uses `kill-pane -t <pane-id>`; panes already gone are ignored. See tmux manual. [1](https://www.rdocumentation.org/packages/rstudioapi/versions/0.17.0/topics/terminalExecute)
#'
#' @return `tmuxKillPanes()`: Invisibly returns the subset of `panes` successfully targeted.
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxKillPanes <- function(panes) {
  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("Package 'processx' is required. Install it with install.packages('processx').", call. = FALSE)
  }
  if (!length(panes)) return(invisible(character()))
  killed <- character()
  for (pid in panes) {
    ok <- try(.tmux_run("kill-pane", "-t", pid), silent = TRUE)
    if (!inherits(ok, "try-error")) killed <- c(killed, pid)
  }
  invisible(killed)
}

#' Short friendly name for the local machine
#'
#' Resolves the cluster-facing short name for this host, trying in order:
#' 1. `/etc/hosts` lookup by a local IP (shortest alias wins);
#' 2. `~/.ssh/config` `Host` entry whose `Hostname` is a local IP (CRLF-safe);
#' 3. `hostname -s`.
#'
#' Useful for deriving the pane-title host prefix when the cluster knows this
#' machine by a name different from `hostname -s` (e.g. mega, whose raw
#' hostname is the node id but whose cluster alias is `mega` via `/etc/hosts`).
#'
#' @return Character(1) short name, or `NULL` if none could be determined.
#' @keywords internal
localHostLabel <- function() {
  ips <- tryCatch({
    raw <- suppressWarnings(system2("hostname", "-I",
                                    stdout = TRUE, stderr = FALSE))
    toks <- strsplit(trimws(paste(raw, collapse = " ")), "\\s+")[[1L]]
    toks[nzchar(toks)]
  }, error = function(e) character(0))

  # 1) /etc/hosts -- canonical on this cluster per CLAUDE.md
  if (length(ips)) {
    hosts <- tryCatch(readLines("/etc/hosts", warn = FALSE),
                      error = function(e) character(0))
    hosts <- hosts[!grepl("^\\s*#", hosts) & nzchar(trimws(hosts))]
    for (ip in ips) {
      ip_rx <- paste0("^\\s*", gsub(".", "\\.", ip, fixed = TRUE), "\\s+")
      hit   <- grep(ip_rx, hosts, value = TRUE)
      if (length(hit)) {
        toks <- strsplit(trimws(hit[[1L]]), "\\s+")[[1L]]
        names_after_ip <- toks[-1L]
        if (length(names_after_ip))
          return(names_after_ip[which.min(nchar(names_after_ip))])
      }
    }
  }

  # 2) ~/.ssh/config -- strip CRLF per CLAUDE.md
  ssh_cfg <- path.expand("~/.ssh/config")
  if (length(ips) && file.exists(ssh_cfg)) {
    lines <- tryCatch(readLines(ssh_cfg, warn = FALSE),
                      error = function(e) character(0))
    lines <- gsub("\r", "", lines, fixed = TRUE)
    current_host <- NULL
    host_map     <- list()
    for (ln in lines) {
      t <- trimws(ln)
      if (!nzchar(t) || startsWith(t, "#")) next
      toks <- strsplit(t, "\\s+")[[1L]]
      key  <- tolower(toks[[1L]])
      val  <- if (length(toks) >= 2L) toks[[2L]] else ""
      if (key == "host") {
        current_host <- val
      } else if (key == "hostname" && !is.null(current_host)) {
        host_map[[current_host]] <- val
      }
    }
    for (h in names(host_map)) {
      if (host_map[[h]] %in% ips) return(h)
    }
  }

  # 3) hostname -s fallback
  short <- tryCatch(
    trimws(system2("hostname", "-s", stdout = TRUE, stderr = FALSE)[[1L]]),
    error = function(e) NULL
  )
  if (length(short) && nzchar(short)) return(short)
  NULL
}

#' @section `tmuxSetPaneTitle()`:
#' Set a tmux pane's title by matching its current title.
#'
#' Scans every tmux server on this machine (sockets under
#' `$TMUX_TMPDIR/tmux-<uid>/`) for panes whose current title exactly matches
#' `oldTitle`, then rewrites each to `newTitle`.  Useful for upgrading
#' old-style worker-pane titles (without `<node>-<pid>` prefix) to the new
#' convention so that `.gs_reclaim_dead_jobs()` can recognise them.
#'
#' @param oldTitle Character(1). Exact current title to match.
#' @param newTitle Character(1). Replacement title.
#' @return `tmuxSetPaneTitle()`: Invisibly, a character vector of the pane IDs that were updated
#'   (e.g. `c("%12", "%33")`).  Prints a message per update and a warning
#'   when no match is found.
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxSetPaneTitle <- function(oldTitle, newTitle) {
  stopifnot(is.character(oldTitle), length(oldTitle) == 1L, nzchar(oldTitle),
            is.character(newTitle), length(newTitle) == 1L, nzchar(newTitle))
  if (identical(oldTitle, newTitle)) {
    message("oldTitle and newTitle are identical; nothing to do.")
    return(invisible(character()))
  }
  uid <- tryCatch(system2("id", "-u", stdout = TRUE, stderr = FALSE),
                  error = function(e) character(0))
  if (!length(uid) || !nzchar(uid[1L]))
    stop("Could not determine uid for tmux socket discovery.", call. = FALSE)
  tmpdir   <- Sys.getenv("TMUX_TMPDIR", unset = "/tmp")
  sock_dir <- file.path(tmpdir, paste0("tmux-", uid[1L]))
  if (!dir.exists(sock_dir))
    stop("No tmux socket directory at ", sock_dir, call. = FALSE)
  sockets <- list.files(sock_dir, full.names = TRUE)
  if (!length(sockets))
    stop("No tmux sockets found in ", sock_dir, call. = FALSE)

  fmt <- shQuote("#{pane_id}\t#{pane_title}")
  updated <- character()
  for (s in sockets) {
    rows <- tryCatch(
      system2("tmux", c("-S", s, "list-panes", "-a", "-F", fmt),
              stdout = TRUE, stderr = FALSE),
      error = function(e) character(0)
    )
    if (!length(rows)) next
    for (row in rows) {
      parts <- strsplit(row, "\t", fixed = TRUE)[[1L]]
      if (length(parts) != 2L) next
      pane_id <- parts[[1L]]
      title   <- parts[[2L]]
      if (!identical(title, oldTitle)) next
      ok <- tryCatch(
        system2("tmux", c("-S", s, "select-pane", "-t", pane_id,
                          "-T", shQuote(newTitle)),
                stdout = FALSE, stderr = FALSE),
        error = function(e) 1L
      )
      if (identical(as.integer(ok), 0L)) {
        updated <- c(updated, pane_id)
        message("Retitled ", pane_id, " on ", basename(s), ": ",
                oldTitle, " -> ", newTitle)
      } else {
        warning("Failed to retitle ", pane_id, " on ", basename(s),
                call. = FALSE)
      }
    }
  }
  if (!length(updated))
    message("No pane found with title: ", oldTitle)
  invisible(updated)
}

# ---- internal helpers --------------------------------------------------

# Build the R expression string that launches a worker pane.
# Returns a character(1) suitable for send-keys (interactive R) or
# wrapping in `Rscript -e shQuote(.)` (non-interactive / respawn).
# No options() preamble  -- tmuxRunWorkerLoop() sets gargle options from its params.
## cache_path defaults to getOption("gargle_oauth_cache"), whose documented
## values are a path, TRUE (use the default cache), FALSE (do not cache), or NA
## (unconfigured, the default). Only the first is a path; normalizePath() errors
## with "invalid 'path' argument" on every other one, NULL included. So the test
## has to be on TYPE, not just on NULL/NA -- guarding those alone still let
## TRUE/FALSE through. Funnel every use through here rather than repeating a
## guard that was wrong at five separate call sites.
.normalizeCachePath <- function(p) {
  if (!is.character(p) || length(p) != 1L || is.na(p) || !nzchar(p)) return(NULL)
  normalizePath(p, mustWork = FALSE)
}

.build_worker_r_expr <- function(queue_path, global_path, on_interrupt, runNameLabel,
                                  activeRunningPath, ss_id, pane_mode, email, cache_path,
                                  dots_path, lib_path = .libPaths(), snapshot_library = TRUE,
                                  dev_library = NULL, on_error = "stop", n_workers_on_host = 1L,
                                  group = NULL) {
  # Ensure project lib is first so correct package versions are loaded
  ## The worker starts a fresh R and must be able to load SpaDES.project, so it
  ## needs the whole library search path, not just its first entry. Under covr /
  ## R CMD check .libPaths()[1] is the check's own test library
  ## (SpaDES.project-test-lib) while the package is installed in a separate temp
  ## library further down the path, so passing only [1] handed the worker a
  ## library without the package and it died with
  ## "there is no package called 'SpaDES.project'". On a workstation [1] happens
  ## to be the user library that does hold it, which is why this only ever
  ## failed under coverage.
  # This script is sourced via R_PROFILE_USER. Unset it first, as the first-
  # generation startup script (.make_script) already does: a child Rscript
  # spawned by the job -- a makeClusterPSOCK worker, callr, mirai -- inherits the
  # environment, would source this profile at its own startup, and would become a
  # queue worker itself. That happened on a respawned pane: each climateData PSOCK
  # worker claimed a queue row and ran a whole simulation, whose own PSOCK workers
  # did the same.
  lib_pre <- sprintf("Sys.unsetenv('R_PROFILE_USER'); .libPaths(c(%s, .libPaths())); ",
                     deparse1(lib_path))
  # Give this job its own copy of the library before anything is
  # loaded from it, so an install into the shared library cannot corrupt the
  # running job (see ?librarySnapshot).
  snap_pre <- if (isTRUE(snapshot_library) && !is.null(activeRunningPath))
    .librarySnapshotCode(lib_path[1L], activeRunningPath) else ""
  dev_pre <- .devLibraryStartup(dev_library)
  # setwd so Rscript -e "..." launched from ~ finds relative-to-project files
  wd      <- dirname(normalizePath(queue_path, mustWork = FALSE))
  wd_pre  <- sprintf("setwd(%s); ", deparse1(wd))
  dots_pre <- if (!is.null(dots_path) && file.exists(dots_path))
    sprintf("if (file.exists(%s)) list2env(readRDS(%s), envir = .GlobalEnv); ",
            deparse1(dots_path), deparse1(dots_path))
  else ""
  sprintf(
    paste0("%s%s%s%s%s.spades_st <- attr(SpaDES.project::tmuxRunWorkerLoop(",
           "queue_path=%s, global_path=%s, on_interrupt=%s, on_error=%s,",
           " runNameLabel=quote(%s), activeRunningPath=%s, ss_id=%s,",
           " pane_mode=%s, email=%s, cache_path=%s, dots_path=%s, snapshot_library=%s,",
           " dev_library=%s, n_workers_on_host=%s%s), \"exitStatus\");",
           " if (!is.null(.spades_st)) quit(save = \"no\", status = .spades_st)"),
    lib_pre, snap_pre, dev_pre, wd_pre, dots_pre,
    deparse1(queue_path), deparse1(global_path), deparse1(on_interrupt), deparse1(on_error),
    deparse1(runNameLabel), deparse1(activeRunningPath), deparse1(ss_id),
    deparse1(pane_mode), deparse1(email), deparse1(cache_path), deparse1(dots_path),
    deparse1(isTRUE(snapshot_library)), deparse1(dev_library), deparse1(as.integer(n_workers_on_host)),
    .groupArg(group, ", group=%s")
  )
}

#' Is this R process a parallel worker spawned by another R session?
#'
#' Recognised by the command line R was started with: base `parallel` PSOCK
#' workers run `parallel:::.workRSOCK()`, and `parallelly` workers carry a
#' `worker.rank=<n>.parallelly.parent=<pid>` marker. Used to refuse to start a
#' queue worker loop in such a process.
#' @param args Character; defaults to [commandArgs()]. A parameter so it can be tested.
#' @keywords internal
#' @noRd
.isParallelWorkerProcess <- function(args = commandArgs()) {
  any(grepl("workRSOCK|worker\\.rank=[0-9]+\\.parallelly\\.parent=|parallelly:::", args))
}

# A detached tmux session (`tmux new-session -d`, never attached) keeps the
# default 80x24 window, so tiling stops after three or four panes with
# "no space for new pane". A window follows the size of its attached client;
# with no client there is nothing to follow, so an explicit `resize-window`
# (tmux >= 2.9) gives a headless window room, and the session's `default-size`
# keeps it (see .tmux_ensure_window_capacity). Returns NULL when nothing needs doing (a client is
# attached, or the window is already large enough), else the target geometry.
.tmux_window_geometry <- function(n_panes, width, height, attached,
                                  rows_per_pane = 12L, min_cols = 200L) {
  if (isTRUE(attached > 0L)) return(NULL)
  n_panes <- max(1L, as.integer(n_panes))
  # tiled layout is roughly two columns of panes
  rows_needed <- as.integer(ceiling(n_panes / 2) * rows_per_pane)
  w <- max(as.integer(width), as.integer(min_cols))
  h <- max(as.integer(height), rows_needed)
  if (identical(w, as.integer(width)) && identical(h, as.integer(height))) return(NULL)
  list(width = w, height = h)
}

# Make sure `target_win` can hold `n_panes` tiled panes. No-op when a client is
# attached (the client's terminal decides) or when tmux is too old to resize a
# window; a failure to resize is reported, not fatal, because the split that
# follows will say "no space for new pane" on its own.
.tmux_ensure_window_capacity <- function(target_win, n_panes, verbose = TRUE) {
  info <- try(.tmux_out("display-message", "-p", "-t", target_win,
                        "#{session_attached} #{window_width} #{window_height} #{session_name}"),
              silent = TRUE)
  if (inherits(info, "try-error") || !length(info)) return(invisible(NULL))
  parts    <- strsplit(trimws(info[[1L]]), "[[:space:]]+")[[1L]]
  attached <- suppressWarnings(as.integer(parts[1L]))
  width    <- suppressWarnings(as.integer(parts[2L]))
  height   <- suppressWarnings(as.integer(parts[3L]))
  sess     <- parts[4L]
  if (anyNA(c(attached, width, height))) return(invisible(NULL))
  geom <- .tmux_window_geometry(n_panes, width, height, attached)
  if (is.null(geom)) return(invisible(NULL))
  ok <- try(.tmux_run("resize-window", "-t", target_win, "-x", geom$width, "-y", geom$height),
            silent = TRUE)
  if (inherits(ok, "try-error")) {
    if (isTRUE(verbose))
      message("tmux: no client is attached and the window is ", width, "x", height,
              ", which cannot tile ", n_panes, " panes; resize-window failed (tmux < 2.9?). ",
              "Attach a client or enlarge the window by hand.")
    return(invisible(NULL))
  }
  # resize-window leaves `window-size manual` on the window and the session, and a client that
  # attaches later can then never resize the window (tmux 3.4). Keep the room as the session's
  # default size, which a detached window uses, and remove the pin so an attached terminal decides.
  try(.tmux_run("set-option", "-t", sess, "default-size", paste0(geom$width, "x", geom$height)),
      silent = TRUE)
  try(.tmux_run("set-window-option", "-u", "-t", target_win, "window-size"), silent = TRUE)
  try(.tmux_run("set-option", "-u", "-t", sess, "window-size"), silent = TRUE)
  if (isTRUE(verbose))
    message("tmux: no client attached; resized window ", target_win, " from ",
            width, "x", height, " to ", geom$width, "x", geom$height, " for ", n_panes, " panes")
  invisible(geom)
}

#' @keywords internal
#' @noRd
.setup_flag_path <- function(host, dir, state = "ready") {
  file.path(dir, paste0(".spades_", state, "_", gsub("[^a-zA-Z0-9]", "_", host)))
}

## bash: does the R session with this pid still run? And the message when it does not.
.launcher_alive_bash <- function(pid) sprintf("kill -0 %d 2>/dev/null", pid)
.launcher_gone_bash <- function(pid)
  sprintf("echo 'The R session that started these workers (pid %d) has ended; stopping.'", pid)

## bash for a remote host's pane before its worker starts. With `setup_cmd` (the host's first pane),
## run it, then leave a "ready" or "failed" flag in `dir`. Without, wait for one of those flags,
## for `wait_secs` at most, or until the R session `launcher_pid` has ended. Succeeds only when ready.
.setup_bash <- function(host, dir, launcher_pid, setup_cmd = NULL, wait_secs = 3600) {
  flag <- shQuote(.setup_flag_path(host, dir, "ready"))
  fail <- shQuote(.setup_flag_path(host, dir, "failed"))
  if (!is.null(setup_cmd))
    return(sprintf("{ %s && touch %s || { touch %s; false; }; }", setup_cmd, flag, fail))
  alive <- .launcher_alive_bash(launcher_pid)
  sprintf(paste0("{ i=0; until [ -f %s ] || [ -f %s ] || [ $i -ge %d ] || ! %s; do sleep 2; i=$((i+1)); done; ",
                 "[ -f %s ] || { if [ -f %s ]; then echo 'Setup of %s failed; see its first pane.'; ",
                 "elif ! %s; then %s; else echo 'Setup of %s took over %d minutes; stopping.'; fi; false; }; }"),
          flag, fail, ceiling(wait_secs / 2), alive,
          flag, fail, host, alive, .launcher_gone_bash(launcher_pid), host, wait_secs %/% 60)
}

.workerDefaultPackagesEnv <- "R_DEFAULT_PACKAGES=datasets,utils,grDevices,graphics,stats,methods"

## The shell command that starts an interactive R whose R_PROFILE_USER is `profile`: the local
## worker's R, both at first start and after respawn-pane. R_TESTS / R_BROWSER / R_PDFVIEWER are
## cleared because `R CMD check` / `R CMD test` set them and R would then never reach the profile.
.localWorkerRCmd <- function(profile) {
  sprintf(paste0("env ", .workerEnvArg(), " R_TESTS= R_BROWSER= R_PDFVIEWER= ", .workerDefaultPackagesEnv,
                 " R_PROFILE_USER=%s R --quiet --no-save --no-restore --interactive"),
          shQuote(profile))
}

## Start something in a pane by typing ONE short command that runs a file. `cmd` goes in the file
## `path`; the pane gets `bash '<path>'`, which the user can recall with up-arrow to start it again.
## Returns the typed command.
.tmux_send_launcher <- function(pane, cmd, path) {
  writeLines(cmd, path)
  sent <- paste("bash", shQuote(path))
  .tmux_run("send-keys", "-t", pane, sent, "C-m")
  invisible(sent)
}

## The same for an Rscript: `code` is written to `path` and the pane runs it with Rscript.
.tmux_send_rscript <- function(pane, code, path) {
  writeLines(code, path)
  sent <- paste("env", .workerDefaultPackagesEnv, "Rscript", shQuote(path))
  .tmux_run("send-keys", "-t", pane, sent, "C-m")
  invisible(sent)
}

#' @keywords internal
#' @noRd
## A worker pane's title at a job end: the run's title and how it ended (`<title>: DONE`). The
## escape reaches the pane through ssh too, so remote workers' titles change as well.
## Jobs running in the user's own session (experimentSequential()): they must not retitle its terminal.
.inSessionWorker <- function() isTRUE(getOption("SpaDES.project.inSessionWorker"))

.setPaneTitle <- function(pane, title) {
  if (!.inSessionWorker() && (nzchar(Sys.getenv("TMUX")) || isatty(stdout()))) cat(sprintf("\033]2;%s\007", title))
  if (nzchar(pane)) try(.tmux_run("select-pane", "-t", pane, "-T", title), silent = TRUE)
}

.tmux_run <- function(...) {
  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("Package 'processx' is required. Install it with install.packages('processx').", call. = FALSE)
  }
  processx::run("tmux", c(...), echo_cmd = FALSE, echo = FALSE, error_on_status = TRUE)
}

#' @keywords internal
#' @noRd
.pushScreenToHistory <- function(pane = Sys.getenv("TMUX_PANE")) {
  ## `respawn-pane -k` throws away the visible screen without adding it to the scrollback,
  ## so the job's last lines (the error, "Job finished") would be lost. Printing as many
  ## newlines as the pane has rows scrolls the whole screen into history first.
  rows <- suppressWarnings(as.integer(try(.tmux_out("display-message", "-p", "-t", pane,
                                                    "#{pane_height}"), silent = TRUE)))
  if (length(rows) == 1L && !is.na(rows)) {
    cat(strrep("\n", rows))
    flush(stdout())
    Sys.sleep(0.2)   # let the terminal process the scroll before the pane is replaced
  }
  invisible(rows)
}

#' @keywords internal
#' @noRd
.tmux_out <- function(...) {
  res <- .tmux_run(...)
  out <- strsplit(res$stdout, "\n", fixed = TRUE)[[1]]
  out[nzchar(out)]
}

#' @section `experimentMonitor()`:
#' Monitor live workers across an experiment (tmux panes or callr/cluster futures).
#'
#' Single read-only entry point for inspecting workers regardless of which
#' runner spawned them.  Discovery is driven by what you pass:
#'
#' \itemize{
#'   \item **Default (`ef = NULL`, `queue_paths = NULL`)** -- enumerates tmux
#'     panes via `tmux -S <socket> list-panes -a` across every tmux server
#'     under `$TMUX_TMPDIR/tmux-<uid>/`.  Same behaviour the historical
#'     `tmuxListPanes()` had.  Per-socket failures are swallowed so one
#'     broken socket cannot poison the rest; works outside a tmux pane
#'     and across multiple tmux servers (e.g. sessions started under
#'     different `-L` names).  `Cluster_Monitor` panes are filtered out.
#'   \item **`ef` supplied (or `queue_paths`)** -- reads each queue file's
#'     `status == "RUNNING"` rows, probes `ssh <core> hostname -s` once
#'     per non-local entry in `ef$cores` to map OS hostnames (which is
#'     what `Sys.info()[["nodename"]]` writes to the queue) back to SSH
#'     aliases (`~/.ssh/config` / `/etc/hosts` entries), and verifies
#'     each PID is alive (`/proc/<pid>` locally, batched
#'     `ssh <alias> "[ -d /proc/<pid> ]"` remotely).  This is the
#'     [experimentParallel()] / [experimentSBATCH()] equivalent of the
#'     tmux pane scan -- workers there don't necessarily live in a
#'     tmux pane, so the queue file is the authoritative record.
#' }
#'
#' Either way, `stats = TRUE` runs the same `ps -o pid=,%cpu=,rss=,state=`
#' batch (locally and via one SSH connection per remote node) to append
#' CPU / RSS / state plus per-node `nproc` / total RAM.
#'
#' @param stats Logical.  When `TRUE`, queries `ps` per worker (locally
#'   or via batched SSH) to append `state`, `cpuAvg` (percent CPU
#'   averaged over the process's lifetime -- not the instantaneous rate
#'   `htop` shows), `RAM (GB)` (resident memory), `availableCores`
#'   (total CPUs on the node, from `nproc`), and `total RAM (GB)`
#'   (total RAM on the node, from `/proc/meminfo`).  Default `FALSE`.
#'
#' @return `experimentMonitor()`: Data.frame whose columns depend on the discovery mode:
#'
#'   * **tmux mode** -- `session`, `window`, `pane`, `pane_id`,
#'     `pane_ref` (the `"session:window.pane"` string), `title`,
#'     `node` (first dash-separated token in `title` that matches a
#'     cluster alias from `/etc/hosts`; falls back to
#'     [localHostLabel()] when the title contains only the raw local
#'     hostname; `NA` if no match).
#'   * **queue mode** -- `pid`, `machine`, `started_at`, `log_file`
#'     (`NA` when the worker isn't a `callr::r_bg` writer), `queue_path`,
#'     `runName`.
#'
#'   With `stats = TRUE`, five additional columns appear in either
#'   mode: `state`, `cpuAvg`, `RAM (GB)`, `availableCores`,
#'   `total RAM (GB)`.  Returns an empty data.frame (0 rows, same
#'   columns) if no workers are found.
#' @section State codes:
#' The `state` column is the best single signal for hang-detection because
#' it is a snapshot (no time window needed).  Values:
#'
#' \tabular{ll}{
#'   **State** \tab **Meaning** \cr
#'   `R` \tab running on CPU right now \cr
#'   `S` \tab sleeping (waiting on I/O, timer, or lock) \cr
#'   `D` \tab uninterruptible sleep (usually disk I/O; persistent `D` can indicate a hang) \cr
#'   `T` \tab stopped (SIGSTOP or similar) \cr
#'   `Z` \tab zombie (dead but not yet reaped) \cr
#'   `Closed` \tab worker process has exited -- PID no longer exists \cr
#'   `NA` \tab could not determine (machine unreachable, or no parseable `<node>-<pid>` in title) \cr
#' }
#'
#' @seealso [experimentFutureList()] for the same queue-mode discovery
#'   plus cluster-wide kill / queue refresh / GS demotion.
#'   [tmuxListPanes()] is preserved as a thin alias that calls this
#'   function with no `ef`.
#' @export
#' @rdname experimentHelpers
experimentMonitor <- function(ef = NULL, queue_paths = NULL, stats = FALSE) {
  use_queue <- !is.null(ef) || !is.null(queue_paths)
  if (use_queue) .ef_monitor(ef = ef, queue_paths = queue_paths, stats = stats)
  else           .tmux_monitor(stats = stats)
}

#' @section `tmuxListPanes()`:
#' List all tmux panes on this machine across every tmux server.
#'
#' Thin alias for [experimentMonitor()] in tmux-scan mode (no `ef` /
#' `queue_paths`).  Preserved for backwards compatibility; new code
#' should call `experimentMonitor()` directly so the same call works for
#' [experimentParallel()] / [experimentSBATCH()] runs by passing `ef`.
#'
#' @inheritParams experimentMonitor
#' @return `tmuxListPanes()`: Same as `experimentMonitor(stats = stats)` in tmux mode -- see
#'   that function's docs.
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxListPanes <- function(stats = FALSE) {
  experimentMonitor(stats = stats)
}

#' @keywords internal
#' @noRd
.tmux_monitor <- function(stats = FALSE) {
  empty <- data.frame(
    session = character(0), window  = integer(0),   pane    = integer(0),
    pane_id = character(0), pane_ref = character(0),
    title   = character(0), node    = character(0),
    stringsAsFactors = FALSE
  )
  uid <- tryCatch(system2("id", "-u", stdout = TRUE, stderr = FALSE),
                  error = function(e) character(0))
  if (!length(uid) || !nzchar(uid[1L])) return(empty)
  tmpdir   <- Sys.getenv("TMUX_TMPDIR", unset = "/tmp")
  sock_dir <- file.path(tmpdir, paste0("tmux-", uid[1L]))
  if (!dir.exists(sock_dir)) return(empty)
  sockets <- list.files(sock_dir, full.names = TRUE)
  if (!length(sockets)) return(empty)

  # Shell-quote the format string: system2 routes through a shell when
  # stderr = FALSE, and '#' would otherwise start a shell comment.
  fmt <- shQuote("#{session_name}\t#{window_index}\t#{pane_index}\t#{pane_id}\t#{pane_title}")

  rows <- lapply(sockets, function(s) {
    # a socket whose server is gone (a killed test server, say) exits 1: no panes there
    lines <- tryCatch(
      suppressWarnings(system2("tmux", c("-S", s, "list-panes", "-a", "-F", fmt),
                               stdout = TRUE, stderr = FALSE)),
      error = function(e) character(0)
    )
    if (!length(lines)) return(NULL)
    parts <- strsplit(lines, "\t", fixed = TRUE)
    parts <- lapply(parts, function(p) if (length(p) == 4L) c(p, "") else p)
    parts <- parts[vapply(parts, length, integer(1L)) == 5L]
    if (!length(parts)) return(NULL)
    m <- do.call(rbind, parts)
    data.frame(
      session = m[, 1L],
      window  = suppressWarnings(as.integer(m[, 2L])),
      pane    = suppressWarnings(as.integer(m[, 3L])),
      pane_id = m[, 4L],
      title   = m[, 5L],
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1L))]
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  out$pane_ref <- sprintf("%s:%d.%d", out$session, out$window, out$pane)
  out <- out[, c("session", "window", "pane", "pane_id", "pane_ref", "title")]
  out <- out[out$title != "Cluster_Monitor", , drop = FALSE]
  row.names(out) <- NULL
  out$node <- .tmux_match_node(out$title)
  if (isTRUE(stats)) out <- .tmux_attach_ps_stats(out)
  out
}

# Return the cluster-alias set known to this machine.  Sources:
#   1. /etc/hosts -- short names per routable IPv4 line (loopback/IPv6 skipped)
#   2. ~/.ssh/config -- Host entries (CRLF-safe per CLAUDE.md), excluding
#      wildcards and FQDNs.  Some clusters only declare nodes here (e.g. a
#      node named `carbon` that resolves via DNS plus an SSH Host entry).
#' @keywords internal
#' @noRd
.tmux_cluster_aliases <- function() {
  hosts <- tryCatch(readLines("/etc/hosts", warn = FALSE),
                    error = function(e) character(0))
  hosts <- hosts[nzchar(trimws(hosts))]
  hosts <- hosts[!grepl("^\\s*#", hosts)]
  hosts <- hosts[!grepl("^\\s*(127\\.|::|fe[0-9a-fA-F]{1,}|ff[0-9a-fA-F]{1,})", hosts)]
  from_hosts <- unlist(lapply(hosts, function(ln) {
    toks <- strsplit(trimws(ln), "\\s+")[[1L]]
    if (length(toks) < 2L) return(character(0))
    names <- toks[-1L]                       # skip the IP
    names[!grepl("\\.", names)]              # drop FQDNs, keep short names
  }))

  from_ssh <- character(0)
  ssh_cfg  <- path.expand("~/.ssh/config")
  if (file.exists(ssh_cfg)) {
    lines <- tryCatch(readLines(ssh_cfg, warn = FALSE),
                      error = function(e) character(0))
    lines <- gsub("\r", "", lines, fixed = TRUE)        # strip CRLF
    # Strip inline comments -- ssh_config treats '#' at the start of a line
    # OR after whitespace as a comment.  We only need a conservative parse:
    # drop everything from the first '#' onwards.
    lines <- sub("#.*$", "", lines)
    for (ln in lines) {
      t <- trimws(ln)
      if (!nzchar(t)) next
      toks <- strsplit(t, "\\s+")[[1L]]
      if (length(toks) < 2L || tolower(toks[[1L]]) != "host") next
      for (h in toks[-1L]) {
        # skip wildcard patterns and FQDNs
        if (!grepl("[*?]", h) && !grepl("\\.", h)) from_ssh <- c(from_ssh, h)
      }
    }
  }
  unique(c(from_hosts, from_ssh))
}

# Map each title to its cluster alias by taking the first dash-separated
# token that appears in the known alias set.  As a fallback, if any token
# equals the local machine's raw hostname, return `localHostLabel()` so
# old-style local titles (`A159568-<pid>-...`) still resolve to `mega`.
# Returns NA when no match is found.
#' @keywords internal
#' @noRd
.tmux_match_node <- function(titles, aliases = .tmux_cluster_aliases()) {
  if (!length(titles)) return(character(0))
  local_node  <- Sys.info()[["nodename"]]
  local_alias <- tryCatch(localHostLabel(), error = function(e) NULL)
  vapply(titles, function(t) {
    if (!nzchar(t)) return(NA_character_)
    toks <- strsplit(t, "-", fixed = TRUE)[[1L]]
    hit  <- toks[toks %in% aliases]
    if (length(hit)) return(hit[[1L]])
    if (!is.null(local_alias) && nzchar(local_alias) &&
        !is.na(local_node) && local_node %in% toks) return(local_alias)
    NA_character_
  }, character(1L))
}

# Parse "<host?>-<node>-<pid>-" from each title, query `ps` (local sh or one
# SSH connection per remote host), attach cpu / rss_mb columns.
# Title format: "<host?>-<node>-<pid>-<runName>" where <host> is the cluster
# alias (e.g. "sbw", "mega") that /etc/hosts / ~/.ssh/config resolves, and
# <node> is the raw hostname (e.g. "A159603").  SSH needs the alias; `ps`
# on the local machine uses /proc directly.  Dispatch:
#   - parsed <node> equals our own Sys.info()[["nodename"]]  -> local sh
#   - host prefix present                                    -> ssh <host>
#   - otherwise (e.g. old-style title on a remote node)      -> NA row
#' @keywords internal
#' @noRd
.tmux_attach_ps_stats <- function(panes) {
  # Guard first: assigning a length-1 value into a zero-row data.frame is an
  # error ("replacement has 1 row, data has 0"), so this has to precede the
  # column initialisation it was written to protect.
  if (!nrow(panes)) {
    panes$state                <- character(0)
    panes$cpuAvg               <- numeric(0)
    panes[["RAM (GB)"]]        <- numeric(0)
    panes$availableCores       <- integer(0)
    panes[["total RAM (GB)"]]  <- numeric(0)
    return(panes)
  }
  panes$state                <- NA_character_
  panes$cpuAvg               <- NA_real_
  panes[["RAM (GB)"]]        <- NA_real_
  panes$availableCores       <- NA_integer_
  panes[["total RAM (GB)"]]  <- NA_real_

  # Anchor the PID with (?:-|$) so titles lacking a trailing runName still
  # parse, e.g. "A159568-2418239" or "mega-A159568-2418239".
  re <- "^(?:([^-]+)-)?([^-]+)-([0-9]{6,})(?:-|$)"
  m  <- regmatches(panes$title, regexec(re, panes$title, perl = TRUE))
  parsed_host <- vapply(m, function(x)
    if (length(x) >= 4L) x[[2L]] else NA_character_, character(1L))
  parsed_node <- vapply(m, function(x)
    if (length(x) >= 4L) x[[3L]] else NA_character_, character(1L))
  parsed_pid  <- vapply(m, function(x)
    if (length(x) >= 4L) suppressWarnings(as.integer(x[[4L]])) else NA_integer_,
    integer(1L))
  valid <- !is.na(parsed_node) & !is.na(parsed_pid)
  if (!any(valid)) return(panes)

  # 2-part title (no host prefix, no raw node): e.g. "mega-2424563".  When
  # the parsed "node" is actually a known cluster alias, promote it into
  # the host slot so the dispatch below sees it as a host target.
  aliases <- .tmux_cluster_aliases()
  alias_as_node <- valid &
    (is.na(parsed_host) | !nzchar(parsed_host)) &
    parsed_node %in% aliases
  if (any(alias_as_node)) {
    parsed_host[alias_as_node] <- parsed_node[alias_as_node]
    parsed_node[alias_as_node] <- NA_character_
  }

  local_node  <- Sys.info()[["nodename"]]
  local_alias <- tryCatch(localHostLabel(), error = function(e) NULL)
  has_local_alias <- !is.null(local_alias) && nzchar(local_alias)
  match_node  <- valid & !is.na(parsed_node) & parsed_node == local_node
  match_alias <- if (has_local_alias)
    valid & !is.na(parsed_host) & parsed_host == local_alias
  else
    rep(FALSE, nrow(panes))
  is_local <- match_node | match_alias
  has_host <- valid & !is.na(parsed_host) & nzchar(parsed_host) & !is_local
  # SSH target = host alias; local target uses a sentinel so we can key on it.
  target <- rep(NA_character_, nrow(panes))
  target[is_local] <- "__LOCAL__"
  target[has_host] <- parsed_host[has_host]

  # Group unique pids per target and query each target in turn.  This used to
  # use parallel::mclapply() to collapse N*(SSH latency) down to ~1*latency, but
  # forking here is unsafe: `parallel` chains to whatever SIGCHLD handler is
  # installed at its FIRST fork, and pak's private-library loader installs one
  # from a processx.so that pak's exit finalizer later dyn.unload()s -- the
  # exit-time SIGCHLD then jumps into unmapped memory and R segfaults at exit.
  # This is a monitoring call over a handful of machines, so serial ps / SSH is
  # fast enough; it matches .ef_attach_ps_stats() (R/future.R), already serial.
  # `split` (unlike `parsed_pid[target == tgt]`) drops rows where target is NA.
  keep <- !is.na(target)
  target_pids <- lapply(split(parsed_pid[keep], target[keep]), unique)
  targets <- names(target_pids)
  # suppressWarnings: unreachable hosts make system2() warn about ssh's exit
  # status 255; .tmux_ps_stats() already reports that as NULL.  mclapply() used
  # to swallow these in the child, so this keeps the output as it was.
  results <- lapply(targets, function(tgt)
    suppressWarnings(
      tryCatch(.tmux_ps_stats(tgt, target_pids[[tgt]]), error = function(e) NULL)))
  names(results) <- targets

  for (tgt in targets) {
    idx <- which(target == tgt)
    res <- results[[tgt]]
    # NULL means the machine was unreachable -- leave state as NA.
    if (is.null(res)) next
    # Machine-level fields are identical for every row on this target.
    if (!is.na(res$ncpu))
      panes$availableCores[idx] <- res$ncpu
    if (!is.na(res$mem_kb))
      panes[["total RAM (GB)"]][idx] <- round(res$mem_kb / 1024^2, 1L)
    # ps ran.  Match each pane's pid against the returned rows; any that
    # don't match are definitely gone (R session has quit, PID recycled, etc.)
    # so flag them as "Closed" rather than leaving as NA.
    stats_df <- res$procs
    ix      <- match(parsed_pid[idx], stats_df$pid)
    missing <- is.na(ix)
    if (any(missing)) {
      panes$state[idx[missing]] <- "Closed"
    }
    live <- !missing
    if (any(live)) {
      live_idx <- idx[live]
      live_ix  <- ix[live]
      panes$state[live_idx]          <- stats_df$state[live_ix]
      panes$cpuAvg[live_idx]         <- stats_df$cpu[live_ix]
      panes[["RAM (GB)"]][live_idx]  <- round(stats_df$rss_mb[live_ix] / 1024, 1L)
    }
  }
  panes
}

# Run `ps -o pid=,%cpu=,rss= -p <pids>` for the given target.
# target == "__LOCAL__"  -> run locally via sh -c
# otherwise              -> ssh to `target` (cluster alias)
# Returns data.frame(pid, cpu, rss_mb); rss (kB) is converted to MB.
#' @keywords internal
#' @noRd
.tmux_ps_stats <- function(target, pids) {
  empty_procs <- data.frame(pid = integer(0), cpu = numeric(0),
                            rss_mb = numeric(0), state = character(0),
                            stringsAsFactors = FALSE)
  if (!length(pids)) return(NULL)
  pid_str <- paste(pids, collapse = ",")

  if (identical(target, "__LOCAL__")) {
    # Local: three separate execs (all near-instant, no shell indirection)
    ncpu <- tryCatch(
      suppressWarnings(as.integer(trimws(
        system2("nproc", stdout = TRUE, stderr = FALSE)[[1L]]))),
      error = function(e) NA_integer_
    )
    mem_kb <- tryCatch({
      # Shell-quote the awk pattern: system2 routes through sh when
      # stderr = FALSE, and $2 would otherwise be expanded by the shell.
      out <- system2("awk",
        c(shQuote("/^MemTotal/{print $2}"), "/proc/meminfo"),
        stdout = TRUE, stderr = FALSE)
      if (length(out)) suppressWarnings(as.integer(trimws(out[[1L]])))
      else NA_integer_
    }, error = function(e) NA_integer_)
    ps_lines <- tryCatch(
      system2("ps", c("-o", "pid=,%cpu=,rss=,state=", "-p", pid_str),
              stdout = TRUE, stderr = FALSE),
      error = function(e) structure(character(0), status = 127L)
    )
    status <- attr(ps_lines, "status")
    if (!is.null(status) && identical(status, 127L)) return(NULL)
  } else {
    # Remote: one SSH connection carrying nproc + meminfo + ps, in that order.
    cmd <- sprintf(
      "nproc; awk '/^MemTotal/{print $2}' /proc/meminfo; ps -o pid=,%%cpu=,rss=,state= -p %s",
      pid_str
    )
    lines <- tryCatch(
      system2("ssh",
              c("-o", "BatchMode=yes", "-o", "ConnectTimeout=5",
                target, shQuote(cmd)),
              stdout = TRUE, stderr = FALSE),
      error = function(e) structure(character(0), status = 255L)
    )
    status <- attr(lines, "status")
    # ssh 255 = connection failure -> unreachable.  Distinguish from a
    # reachable host where the PID simply doesn't exist (ps exits 1).
    if (!is.null(status) && identical(status, 255L)) return(NULL)
    if (length(lines) < 2L) return(NULL)  # truncated / broken output
    ncpu     <- suppressWarnings(as.integer(trimws(lines[[1L]])))
    mem_kb   <- suppressWarnings(as.integer(trimws(lines[[2L]])))
    ps_lines <- if (length(lines) > 2L) lines[-(1:2)] else character(0)
  }

  # Parse ps output -- any matches, else empty data.frame.
  procs <- if (length(ps_lines)) {
    toks <- lapply(ps_lines, function(ln) strsplit(trimws(ln), "\\s+")[[1L]])
    toks <- toks[vapply(toks, length, integer(1L)) == 4L]
    if (length(toks)) {
      m <- do.call(rbind, toks)
      data.frame(
        pid    = suppressWarnings(as.integer(m[, 1L])),
        cpu    = suppressWarnings(as.numeric(m[, 2L])),
        rss_mb = suppressWarnings(as.numeric(m[, 3L])) / 1024,
        state  = m[, 4L],
        stringsAsFactors = FALSE
      )
    } else empty_procs
  } else empty_procs

  list(procs = procs, ncpu = ncpu, mem_kb = mem_kb)
}

#' @section `tmuxFindDuplicates()`:
#' Find duplicate worker panes running the same job.
#'
#' Strips the leading `"<host?>-<node>-<pid>-"` prefix from each pane title
#' and groups panes whose remainders are identical.  Intended to surface
#' cases where the same queue row has been claimed by two workers (e.g. a
#' stale RUNNING reclaim that was actually live).
#'
#' The prefix strip matches 1 or 2 non-dash chunks followed by a 6+-digit
#' PID followed by a dash -- covering both `<host>-<node>-<pid>-<runName>`
#' and `<node>-<pid>-<runName>` title formats.  Old-style titles lacking
#' this prefix are kept verbatim; a title is considered a duplicate only if
#' its stripped form appears on 2+ panes, so two differently-formatted titles
#' with the same tail still collapse correctly.
#'
#' @param panes For `tmuxKillPanes()`: character vector of tmux pane IDs (e.g. `c("%2", "%3")`), as returned by `experimentTmux()`. For `tmuxFindDuplicates()`: optional data.frame from [tmuxListPanes()]; if `NULL` (default) it is fetched.
#' @param runPattern Optional regex; only panes whose stripped title matches
#'   it are considered.  Default `"outputs-"` matches this codebase's usual
#'   runName prefix; pass `NULL` to disable the filter.
#' @return `tmuxFindDuplicates()`: data.frame with the same columns as [tmuxListPanes()] plus
#'   `run_id` (the stripped runName used for grouping) and `group` (integer
#'   identifying each duplicate set).  Rows are ordered by `group` then
#'   `pane_ref`.  Empty data.frame (with these columns) when no duplicates.
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxFindDuplicates <- function(panes = NULL, runPattern = "outputs-") {
  if (is.null(panes)) panes <- tmuxListPanes()
  # Build the empty-result skeleton from whatever columns `panes` has.
  empty <- cbind(panes[0L, , drop = FALSE],
                 run_id = character(0), group = integer(0),
                 stringsAsFactors = FALSE)
  if (!nrow(panes)) return(empty)

  run_id <- sub("^([^-]+-){1,2}([0-9]{6,})-", "", panes$title)
  keep   <- if (is.null(runPattern)) rep(TRUE, length(run_id))
            else grepl(runPattern, run_id, perl = TRUE)
  if (!any(keep)) return(empty)

  tab <- table(run_id[keep])
  dup_ids <- names(tab[tab > 1L])
  if (!length(dup_ids)) return(empty)

  idx <- which(keep & run_id %in% dup_ids)
  out <- panes[idx, , drop = FALSE]
  out$run_id <- run_id[idx]
  out$group  <- match(out$run_id, dup_ids)
  out <- out[order(out$group, out$pane_ref), , drop = FALSE]
  row.names(out) <- NULL
  out
}

# Backwards-compatible thin wrapper for existing internal callers
# (.gs_reclaim_dead_jobs).  Returns just the title column.
#' @keywords internal
#' @noRd
.tmux_all_pane_titles <- function() {
  tmuxListPanes()$title
}

#' @keywords internal
#' @noRd
.tmux_current_window <- function() {
  pane_id <- Sys.getenv("TMUX_PANE")
  if (pane_id == "") stop("Not inside tmux (TMUX_PANE is empty).", call. = FALSE)
  sw <- .tmux_out("display-message", "-p", "-t", pane_id, "#{session_name}:#{window_index}")  # formats  [2](https://callr.r-lib.org/)
  if (length(sw) != 1L || !grepl("^.+:[0-9]+$", sw)) {
    stop("Failed to resolve current tmux session:window from TMUX_PANE=", pane_id, call. = FALSE)
  }
  sw
}


#' @section `tmuxPrepareQueueFromDF()`:
#' Initialize a file-backed queue from a data.frame (extended schema).
#'
#' Adds metadata columns used by workers:
#' - status:       PENDING | RUNNING | DONE | FAILED
#' - claimed_by:   tmux pane id that claimed the row
#' - started_at:   "YYYY-MM-DD HH:MM:SS"
#' - finished_at:  "YYYY-MM-DD HH:MM:SS"
#' - DEoptimElapsedTime: numeric seconds (`sum(diff(allIterations[allIterations < 20 minutes]))`)
#' - machine_name: `Sys.info()[["nodename"]]`
#' - process_id:   Sys.getpid()
#' - pid_ns:       the worker's PID namespace (`.pidNs()`); a pid is only valid inside it
#' - heartbeat_at: latest timestamp (as character) detected by heartbeat
#' - heartbeat_iter: latest iteration number (integer) detected by heartbeat
#'
#' @return `tmuxPrepareQueueFromDF()`: Invisibly returns `queue_path`.
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxPrepareQueueFromDF <- function(df, queue_path) {
  stopifnot(is.data.frame(df), is.character(queue_path), length(queue_path) == 1)
  status <- .dfStatus(df)
  status[is.na(status)] <- txtPending
  df$status <- NULL
  q <- cbind(
    df,
    status         = status,
    claimed_by     = NA_character_,
    started_at     = as.character(NA),
    finished_at    = as.character(NA),
    DEoptimElapsedTime   = as.numeric(NA),
    machine_name   = NA_character_,
    process_id     = as.integer(NA),
    pid_ns         = NA_character_,
    heartbeat_at   = as.character(NA),
    heartbeat_iter = as.integer(NA),
    iterationsTotal= as.integer(NA),
    interrupted_at = as.character(NA),
    last_error     = as.character(NA)
  )
  .queue_write(q, queue_path)
  invisible(queue_path)
}


# internal helper: write the worker loop that consumes the queue

# internal helper: write the worker loop that consumes the queue
# .write_worker_loop <- function(queue_path,
#                                global_path,
#                                on_interrupt = c("requeue","fail"),
#                                # on_error     = c("fail","requeue"),
#                                heartbeat_interval_s = 60) {
#   stopifnot(file.exists(queue_path), file.exists(global_path))
#   on_interrupt <- match.arg(on_interrupt)
#   # on_error     <- match.arg(on_error)
# 
#   # --- Inside your .write_worker_loop generator ---
#     # --- Inside .write_worker_loop ---
#     # Use R's raw string syntax to protect the regex \d
#     template <- R"-(
#   if (!requireNamespace("filelock", quietly = TRUE)) {
#     stop("Package filelock is required in worker panes.")
#   }
# 
#   QUEUE  <- %s
#   LOCKF  <- paste0(QUEUE, ".lock")
#   GLOBAL <- %s
#   PANE   <- Sys.getenv("TMUX_PANE")
#   HB_INT <- %d
# 
# 
#   hb_thread <- NULL
# 
#   repeat {
#     # 0. Random jitter
#     Sys.sleep(runif(1, 0.1, 0.8))
# 
#     # 1. Acquire EXCLUSIVE lock on the lock file
#     lck <- filelock::lock(LOCKF, timeout = Inf)
#     on.exit(try(filelock::unlock(lck), silent = TRUE), add = TRUE)
# 
#     # 2. Read the queue inside the lock
#     q <- readRDS(QUEUE)
# 
# 
#     # 3. Find all PENDING rows
#     # pending_idx <- which(q$status == txtPending)
#     pending_idx <- which(q$status %%in%% c(txtInterrupted, txtPending))[1]
# 
#     if (length(pending_idx) == 0) {
#       filelock::unlock(lck)
#       break
#     }
# 
#     # 4. Take the VERY FIRST one and claim it IMMEDIATELY
#     i <- pending_idx[1]
# 
#     # Identify non-metadata columns to inject as global variables
#     meta_cols <- c("status", "claimed_by", "started_at", "finished_at",
#                    "DEoptimElapsedTime", "machine_name", "process_id",
#                    "heartbeat_at", "heartbeat_iter", "iterationsTotal")
#     data_cols <- setdiff(names(q), meta_cols)
# 
#     for (nm in data_cols) {
#       # USE envir = .GlobalEnv EXPLICITLY
#       # This ensures variables like .ELFind are available to source(GLOBAL)
#       assign(nm, q[[nm]][i], envir = .GlobalEnv)
#       # 2. Diagnostic (Visible in the tmux pane)
#       message("Injected ", nm, " = ", q[[nm]][i], " into .GlobalEnv")
#     }
# 
#     q$status[i]      <- txtRunning
#     q$claimed_by[i]  <- PANE
#     q$started_at[i] <- format(Sys.time(), "%%Y-%%m-%%d %%H:%%M:%%S")
#     q$machine_name[i] <- Sys.info()[["nodename"]]
#     q$process_id[i]   <- Sys.getpid()
# 
# 
#     saveRDS(q, QUEUE)
#     filelock::unlock(lck)
# 
#     current_elfind <- q[[".ELFind"]][i]
# 
#     if (!is.null(hb_thread)) {
#       try(tools::pskill(hb_thread$pid), silent = TRUE)
#       try(parallel::mccollect(hb_thread, wait = FALSE), silent = TRUE)
#     }
# 
#     hb_thread <- parallel::mcparallel({
#       repeat {
#         Sys.sleep(HB_INT)
#         hb_vals <- get_latest_heartbeat(current_elfind)
#         lck2 <- filelock::lock(LOCKF, timeout = 10)
#         on.exit(try(filelock::unlock(lck2), silent = TRUE), add = TRUE)
#         if (!is.null(lck2)) {
#           q2 <- readRDS(QUEUE)
#           idx <- which(q2$status == txtRunning & q2$claimed_by == PANE)
#           if (length(idx)) {
#             q2$heartbeat_at[idx]   <- hb_vals$ts
#             q2$heartbeat_iter[idx] <- hb_vals$iter
#             saveRDS(q2, QUEUE)
#           }
#           filelock::unlock(lck2)
#         }
#       }
#     }, silent = TRUE)
# 
#     outcome <- tryCatch({
#       source(GLOBAL, local = .GlobalEnv)
#       "ok"
#     }, interrupt = function(e) "interrupt")
# 
#     lck <- filelock::lock(LOCKF, timeout = Inf)
#     on.exit(try(filelock::unlock(lck), silent = TRUE), add = TRUE)
#     q <- readRDS(QUEUE)
# 
#     if (identical(outcome, "ok")) {
#       q$status[i]      <- txtDone
#       q$finished_at[i] <- format(Sys.time(), "%%Y-%%m-%%d %%H:%%M:%%S")
#     } else if (identical(outcome, "interrupt")) {
#       if ("%s" == "requeue") {
#         q$status[i]      <- txtPending
#         q$claimed_by[i]  <- NA_character_
#       } else {
#         q$status[i]      <- "FAILED"
#         q$finished_at[i] <- format(Sys.time(), "%%Y-%%m-%%d %%H:%%M:%%S")
#       }
#     }
# 
#     saveRDS(q, QUEUE)
#     filelock::unlock(lck)
#     if (identical(outcome, "interrupt")) break
#   }
#   if (!is.null(hb_thread)) try(tools::pskill(hb_thread$pid), silent = TRUE)
#   )-"
# 
#   # Now run sprintf with exactly 5 arguments
#   loop <- sprintf(
#     template,
#     deparse1(normalizePath(queue_path)),
#     deparse1(normalizePath(global_path)),
#     as.integer(heartbeat_interval_s),
#     on_interrupt
#     # on_error
#   )
# 
# 
#   script_path <- file.path(dirname(queue_path), "tmux_worker_loop.R")
#   writeLines(loop, script_path)
#   normalizePath(script_path)
# }


#' @section `tmuxRefreshQueueStatus()`:
#' Refresh a queue file: reclaim dead workers' rows, fill the display columns.
#'
#' Two things, both under the queue's lock. First, every `RUNNING` row whose worker process
#' is known dead (see [experimentStatus]) goes back in the queue as `INTERRUPTED`, and the
#' `Running_*` marker files of dead local processes are removed. Second, for every row not
#' finished (and every row, with `recheckDone = TRUE`), the display columns `heartbeat_at`,
#' `heartbeat_iter`, `DEoptimElapsedTime` and `iterationsTotal` are filled from the job's
#' output files: from the newest `iter<n>_<time>` file in `folderWithIterInFilename`, and
#' from whichever of those names `statusCalculate` assigns. No other status is written: a
#' row's status is the record of the worker that ran it.
#'
#' @param timeout_min Unused; kept so old calls still work.
#' @param recheckDone Logical. If `TRUE`, fill the display columns of `DONE` rows too. Default `FALSE`.
#' @param ... Objects `statusCalculate` may use.
#'
#' @return `tmuxRefreshQueueStatus()`: A data.frame (the updated queue), invisibly; `NULL` when there is no queue file.
#'   As a side effect, updates the RDS file on disk.
#' @export
#' @importFrom filelock lock unlock
#' @importFrom magick image_read
#'
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxRefreshQueueStatus <- function(queue_path, timeout_min = 20, runNameLabel = quote(colnames(q)[1:2]),
                                      statusCalculate = getOption("spades.statusCalculate"),
                                      folderWithIterInFilename = getOption("spades.folderWithIterInFilename"),
                                      recheckDone = FALSE,
                                      activeRunningPath = getOption("spades.activeRunningPath"),
                                      ...) {
  if (!file.exists(queue_path)) return(invisible(NULL))
  .reclaimDeadSlurmRows(queue_path)   # asks squeue, so before the lock
  lck <- filelock::lock(paste0(queue_path, ".lock"), timeout = 10000)
  if (is.null(lck)) stop("Could not lock queue for refresh.")
  on.exit(try(filelock::unlock(lck), silent = TRUE), add = TRUE)

  q <- try(readRDS(queue_path))
  if (is(q, "try-error")) {
    unlink(queue_path)
    return(invisible(NULL))
  }
  q <- revertDotNames(q)
  data.table::setDT(q)
  for (cn in c("interrupted_at", "last_error"))
    if (!cn %in% names(q)) data.table::set(q, j = cn, value = NA_character_)
  scenarioFieldsSet(setdiff(names(q), meta_cols))   # for positional pathBuild() in runNameLabel / statusCalculate
  activeRunningPath <- tmuxActiveRunningPath(activeRunningPath = NULL, queue_path)

  dead <- .deadRunningRows(q, "all")
  if (length(dead)) q <- .reclaimRows(q, dead)
  .sweepRunningFiles(activeRunningPath)

  rows <- if (isTRUE(recheckDone)) seq_len(NROW(q)) else which(q$status %in% .activeStatus())
  dots <- list(...)
  dataCols <- setdiff(names(q), meta_cols)
  for (i in rows) {
    # the row's data columns, by name, for runNameLabel / statusCalculate / folderWithIterInFilename
    rowEnv <- new.env(parent = environment())
    list2env(as.list(q[i, dataCols, with = FALSE]), envir = rowEnv)
    if (length(dots)) list2env(dots, envir = rowEnv)
    raw <- eval(runNameLabel, envir = rowEnv)
    runName <- if (is.character(raw) && length(raw) > 0L && all(raw %in% names(q))) {
      getRunName(q, i, raw)
    } else {
      paste(as.character(raw), collapse = "-")
    }
    runName <- gsub("[^[:alnum:]_.:-]", "-", runName)
    assign("runName", runName, envir = rowEnv)

    if (!is.null(folderWithIterInFilename)) {
      hb <- try(get_latest_heartbeat(runName, folderWithIterInFilename = folderWithIterInFilename),
                silent = TRUE)
      if (!is(hb, "try-error") && !is.na(hb$iter)) {
        q <- .applyUpdates(q, i, list(heartbeat_iter = hb$iter, heartbeat_at = hb$ts,
                                      DEoptimElapsedTime = format(round(hb$elapsed, 2), digits = 2)))
      }
    }
    if (!is.null(statusCalculate)) {
      evaled <- try(eval(statusCalculate, envir = rowEnv), silent = TRUE)
      if (!is(evaled, "try-error")) {
        set <- mget(.displayCols, envir = rowEnv, inherits = FALSE, ifnotfound = list(NULL))
        set <- Filter(function(v) length(v) == 1L, set)
        if (length(set)) q <- .applyUpdates(q, i, set)
      }
    }
  }

  .queue_write(q, queue_path)
  invisible(q)
}

## Remove the Running_<runName>_<pid>_.rds marker files of local processes that are dead.
.sweepRunningFiles <- function(activeRunningPath) {
  files <- dir(activeRunningPath, pattern = paste0("^", txtRunning, "_"), full.names = TRUE)
  for (f in files) {
    pid <- suppressWarnings(as.integer(rev(strsplit(basename(f), "_", fixed = TRUE)[[1L]])[2L]))
    if (!is.na(pid) && !.pidIsAlive(pid)) unlink(f)
  }
  invisible(files)
}

get_latest_heartbeat <- function(runName, 
                                 folderWithIterInFilename = getOption("spades.folderWithIterInFilename",
                                                                      quote(file.path("outputs", runName, "figures", "fireSense_SpreadFit", "hists")))) {
  retNames <- c("ts", "iter", "started", "elapsed")
  
  if (!is.null(folderWithIterInFilename)) {
    if (is.call(folderWithIterInFilename))
      folderWithIterInFilename <- eval(folderWithIterInFilename)
    
    retEarly <- list(ts = NA_character_, iter = NA_integer_)
    # folderWithIterInFilename <- file.path("outputs", runName, "figures", "hists")
    if (length(folderWithIterInFilename) == 0) return(retEarly)
    if (!dir.exists(folderWithIterInFilename))  {
      folderWithIterInFilename <- file.path("outputs", runName, "figures", "fireSense_SpreadFit", "hists")
      if (!dir.exists(folderWithIterInFilename))
        return(retEarly)
    }
    
    files <- list.files(folderWithIterInFilename, pattern = "iter", full.names = FALSE)
    if (length(files) == 0) return(list(ts = NA_character_, iter = NA_integer_))
    
    parse_one <- function(fn) {
      parts <- strsplit(fn, "_", fixed = TRUE)[[1]]
      ts <- if (length(parts) >= 1) parts[length(parts)] else NA_character_
      # Clean regex: no extra backslashes needed because of Raw String wrapper
      iter_idx <- which(grepl("iter\\d+", parts))
      iter <- if (length(iter_idx)) {
        as.integer(sub("iter(\\d+)", "\\1", parts[iter_idx[1]]))
      } else NA_integer_
      list(ts = ts, iter = iter)
    }
    
    parsed <- lapply(files, parse_one)
    a <- rbindlist(parsed) |> data.table::setorderv("iter")
    ts_vec <- vapply(parsed, function(x) x$ts, character(1))
    ts_vec <- fs::path_ext_remove(ts_vec)
    iter_vec <- vapply(parsed, function(x) x$iter, integer(1))
    ord <- order(ts_vec, na.last = TRUE)
    elapsed <- diff(as.POSIXct(ts_vec[ord]), units = "mins")
    elapsedTime <- sum(elapsed[elapsed < 20])
    units(elapsedTime) <- "days"
    ret <- list(ts = ts_vec[ord[length(ord)]], iter = iter_vec[ord[length(ord)]],
                started = head(ts_vec[ord], 1), elapsed = elapsedTime) |> setNames(retNames)
  } else {
    ret <- lapply(1:4, function(x) NA) |> setNames(retNames)
  }
  ret
}


#' Heartbeat for year-checkpoint SpaDES simulations
#'
#' Scans an output directory for files matching the pattern
#' `<file_prefix>_year<XXXX>.<ext>` (e.g. `cohortData_year2920.rds`) and
#' returns the furthest simulation year reached, the wall-clock elapsed time
#' since the first checkpoint, and a percentage-complete estimate.
#'
#' @param output_path Character. Directory to scan for checkpoint files.
#' @param start_year Integer or `NULL`.  Expected start year of the simulation.
#'   If `NULL` (default), inferred as the minimum year found in `output_path`.
#' @param end_year Integer or `NULL`.  Expected end year.
#'   If `NULL` (default), inferred as the maximum year found in `output_path`
#'   (i.e. 100 % is reported only once the final checkpoint exists).
#'   Supply a value (e.g. `3020L`) to get a meaningful percentage before the
#'   run completes.
#' @param file_prefix Character.  Only files whose basename begins with this
#'   prefix are used as checkpoint indicators.  Defaults to `"cohortData"`
#'   because that file is written **after** all others at each SpaDES save
#'   event, making it the most reliable completion signal.
#'
#' @return A named list with elements:
#' \describe{
#'   \item{`ts`}{Character. Modification timestamp of the latest checkpoint file.}
#'   \item{`iter`}{Integer. Simulation year of the latest checkpoint.}
#'   \item{`started`}{Character. Modification timestamp of the first checkpoint file.}
#'   \item{`elapsed`}{`difftime`. Wall-clock time between first and latest checkpoint.}
#'   \item{`pct_complete`}{Numeric 0-100. Percentage of the simulation completed,
#'     or `NA` if `start_year == end_year`.}
#' }
#' All elements are `NA` / `NA_character_` when no matching files are found.
#'
#' @examples
#' # a run's output folder with three yearly checkpoints
#' outPath <- file.path(tempdir(), "heartbeatExample")
#' dir.create(outPath)
#' for (yr in c(2000, 2010, 2020))
#'   saveRDS(yr, file.path(outPath, paste0("cohortData_year", yr, ".rds")))
#' hb <- get_sim_year_heartbeat(outPath, end_year = 2100L)
#' message("Year: ", hb$iter, " (", hb$pct_complete, "%)  -- last checkpoint: ", hb$ts)
#' unlink(outPath, recursive = TRUE)
#' @export
get_sim_year_heartbeat <- function(output_path,
                                   start_year  = NULL,
                                   end_year    = NULL,
                                   file_prefix = "cohortData") {
  ret_names <- c("ts", "iter", "started", "elapsed", "pct_complete")
  ret_early <- setNames(
    list(NA_character_, NA_integer_, NA_character_,
         as.difftime(NA_real_, units = "days"), NA_real_),
    ret_names
  )

  if (!dir.exists(output_path)) return(ret_early)

  # Prefer file_prefix files; fall back to any *_yearXXXX.* file.
  pat <- paste0("^", file_prefix, "_year\\d+\\.")
  files <- list.files(output_path, pattern = pat, full.names = TRUE)
  if (!length(files))
    files <- list.files(output_path, pattern = "_year\\d+\\.", full.names = TRUE)
  if (!length(files)) return(ret_early)

  years <- suppressWarnings(
    as.integer(regmatches(basename(files),
                          regexpr("(?<=_year)\\d+", basename(files), perl = TRUE)))
  )
  ok    <- !is.na(years)
  files <- files[ok]
  years <- years[ok]
  if (!length(years)) return(ret_early)

  ord   <- order(years)
  files <- files[ord]
  years <- years[ord]

  if (is.null(start_year)) start_year <- years[1L]
  if (is.null(end_year))   end_year   <- years[length(years)]

  fi_all    <- file.info(files)
  fi_latest <- fi_all[length(files), , drop = FALSE]
  # Use earliest mtime across all files as "started"  -- the min-year file may be
  # re-written on restart, so mtime(year_min) is not reliably the run start.
  start_idx <- which.min(fi_all$mtime)
  fi_first  <- fi_all[start_idx, , drop = FALSE]

  ts_latest <- format(fi_latest$mtime, "%Y-%m-%d %H:%M:%S")
  ts_first  <- format(fi_first$mtime,  "%Y-%m-%d %H:%M:%S")
  elapsed   <- difftime(fi_latest$mtime, fi_first$mtime, units = "days")

  pct <- if (end_year > start_year) {
    round(100 * (years[length(years)] - start_year) / (end_year - start_year), 1)
  } else NA_real_

  list(ts = ts_latest, iter = years[length(years)],
       started = ts_first, elapsed = elapsed, pct_complete = pct)
}


## A worker must never install packages. Every worker sources the user's global.R at the
## start of every job, so with N workers that is N processes resolving and writing one
## shared library: on 2026-09-09 a worker rewrote SpaDES.tools mid-run and four of its
## twelve siblings died with "lazy-load database ... is corrupt", each as it next touched a
## SpaDES.tools function. Installation belongs to whoever launches the fleet, once, before
## any worker exists.
##
## Carried as an environment variable rather than an option because SpaDES.core already
## derives spades.useRequire from it:
##   spades.useRequire = !tolower(Sys.getenv("SPADES_USE_REQUIRE")) %in% "false"
## so a global.R that says nothing about it installs normally when run by hand and does not
## install when run by a worker. Nothing about the fleet leaks into the user's script.
##
## `SPADES_USE_REQUIRE=false` is therefore set on every command that starts a worker:
## the local pane launch, its respawn, and both remote (ssh) forms. test-workerEnv.R
## asserts that none of them loses it.

## The environment every experiment* worker is started with, so it never installs packages:
## experimentTmux() puts it on each launch command (.workerEnvArg()), experimentParallel() passes it to
## callr, experimentSBATCH() exports it in the job script.
##
## It also limits each worker's R to `options(SpaDES.project.workerThreads)` OpenBLAS and OpenMP
## (data.table) threads, 1 by default: by default both start up to one thread per CPU in every R, and
## with several workers they compete for the same cores. On 2026-12-31 two workers' idle 64-thread
## OpenBLAS pools took half of an 80-CPU machine. OpenBLAS makes its threads when R starts, so this
## cannot be an option set in the worker. SPADES_WORKER_THREADS hands the setting to a respawned worker.
.workerEnv <- function(threads = .workerThreads()) {
  c(SPADES_USE_REQUIRE = "false", SPADES_WORKER_THREADS = paste0(threads), # "NA", not NA
    if (!is.na(threads)) c(OPENBLAS_NUM_THREADS = as.character(threads), OMP_NUM_THREADS = as.character(threads)))
}

## Threads per worker; NA: no limit
.workerThreads <- function() {
  threads <- getOption("SpaDES.project.workerThreads", Sys.getenv("SPADES_WORKER_THREADS", "1"))
  if (length(threads) != 1L || threads %in% c(NA, "NA")) NA_integer_ else as.integer(threads)
}

## `.workerEnv()` as `NAME=value` words for an `env` command
.workerEnvArg <- function() {
  env <- .workerEnv()
  paste0(names(env), "=", env, collapse = " ")
}

## Whether setupProject()/setupPackages() may run Require. An explicit
## `options(spades.useRequire=)` wins; otherwise the same rule SpaDES.core uses, because in a
## worker setupProject() reaches the package step before SpaDES.core (which derives the
## option from the variable) is loaded, so the option is still unset there.
.useRequire <- function() {
  getOption("spades.useRequire", !tolower(Sys.getenv("SPADES_USE_REQUIRE")) %in% "false")
}

## One line of failure text for the queue row. A requeued job otherwise leaves NO trace
## of why it failed: with on_interrupt = "requeue" every failure silently rewrites the row
## to PENDING, so a whole fleet dying (a corrupted lazy-load database, say) looks exactly
## like a fleet that is merely slow. Kept short because it lands in one spreadsheet cell.
.errText <- function(e, n = 300L) {
  msg <- tryCatch(conditionMessage(e), error = function(...) "")
  cl  <- tryCatch(conditionCall(e), error = function(...) NULL)
  txt <- paste(msg, collapse = " ")
  txt <- iconv(txt, to = "UTF-8", sub = "byte")   # invalid bytes would make gsub() fail
  if (!is.null(cl))
    txt <- paste0(txt, "  [in ", paste(deparse(cl, nlines = 1L), collapse = " "), "]")
  txt <- gsub("[[:space:]]+", " ", trimws(txt))
  if (nchar(txt) > n) txt <- paste0(substr(txt, 1L, n - 1L), "\u2026")
  if (!nzchar(txt)) NA_character_ else txt
}

## The calling handler in tmuxRunNextWorker() runs at the failing depth, so it cannot
## set `lastErr` when the error is a C stack overflow or too-deep nesting, or when
## .errText() itself fails. The outer tryCatch handler runs after the stack has unwound:
## fill `lastErr` there if the calling handler did not.
.errTextIfMissing <- function(lastErr, e) {
  if (length(lastErr) == 1L && !is.na(lastErr)) lastErr else .errText(e)
}

# Whether a worker claims another job after tmuxRunNextWorker() returned `res`. An errored
# job is ERROR, which is not claimable, so with on_error = "continue" the worker takes the next
# row and ends at "empty".
.workerContinues <- function(res, on_interrupt, on_error)
  !identical(res, "empty") &&
    !(identical(res, "interrupt") && on_interrupt == "fail") &&
    !(identical(res, "error") && on_error == "stop")

#' @section `tmuxActiveRunningPath()`:
#' Log path for default tmux status.
#'
#' Just a default path.
#'
#' @param prefix Character. Directory name placed beside the queue file. Default `"logs"`.
#' @param suffix Character. Suffix used in the path. Defaults to `queue_path`.
#' @return `tmuxActiveRunningPath()`: The default path.
#' @export
#' @rdname tmux
#' @inheritParams experimentTmux
tmuxActiveRunningPath <- function(activeRunningPath = NULL, queue_path, prefix = "logs", suffix = queue_path) {
  if (is.null(activeRunningPath)) {
    if (missing(queue_path))
      suffix <- file.path(".", "tmuxStatus")
    # Anchored to the queue's own directory, not the caller's cwd: callers
    # normalize queue_path to an absolute path, and a bare relative "logs/..."
    # put the flag files (and worker library snapshots) wherever R happened to
    # be started -- under testthat, that is the package source tree.
    activeRunningPath <- file.path(dirname(suffix), prefix, basename(suffix))
  }
  if (!dir.exists(activeRunningPath))
    dir.create(activeRunningPath, recursive = TRUE, showWarnings = FALSE)
  activeRunningPath
}


getRunName <- function(queue, i, runNameLabel) {
  # Base R subset so this works for both data.frame and data.table queues.
  # `queue[i, ..runNameLabel]` (data.table NSE) errors on a data.frame with
  # "object '..runNameLabel' not found"; revertDotNames() returns a
  # data.frame when no `dot*` columns are present, so we can't rely on
  # the queue being a data.table here.
  paste(vapply(runNameLabel,
               function(cn) as.character(queue[[cn]][i]),
               character(1L)),
        collapse = "-")
}




revertDotNames <- function(q) {
  dotCols <- grep(dotTxt, names(q), value = TRUE)
  dotColsGsub <- gsub(dotTxt, ".", dotCols)
  data.table::setnames(q, old = dotCols, new = dotColsGsub)
  q[]
}

dotTxt <- "dot"

## R code that loads GITHUB_PAT from the file written during setup (~/.Rprofile is skipped under R_PROFILE_USER).
.pat_reader_code <- function(patFile) {
  paste0(
    "local({f<-", deparse1(patFile), ";",
    "if(file.exists(f)){p<-readLines(f,warn=FALSE)[1L];",
    "if(nzchar(p))Sys.setenv(GITHUB_PAT=p,GITHUB_TOKEN=p)}})"
  )
}

## The respawned worker's profile (R_PROFILE_USER) needs the same head and PAT reader as the startup profile:
## R reads the profile before attaching the default packages, and the profile runs the whole worker loop.
.write_respawn_profile <- function(workerExpr, path, patFile) {
  writeLines(c(.tmux_profile_head(), .pat_reader_code(patFile), workerExpr), path)
}

#' First lines of a worker's R profile
#'
#' The worker's profile (`R_PROFILE_USER`) does not only set options: it runs the whole worker loop.
#' R reads the user profile BEFORE `.First.sys()` attaches the default packages, so code run from the
#' profile saw only `methods` and `base`. Setting `options(defaultPackages)` there is not enough: it
#' takes effect only after the profile returns, i.e. after the worker loop. So the packages are attached
#' here, explicitly. Without them a job failed at its first base-graphics `Plots()` call with
#' "object 'png' not found" (`grDevices`), 2026-09-23.
#'
#' @return character; lines for the top of the profile.
#' @keywords internal
.tmux_profile_head <- function() {
  c(
    # Override any Rprofile.site that sets defaultPackages=character(0), for the
    # session after the profile (~/.Rprofile is skipped when R_PROFILE_USER is set).
    "options(defaultPackages = c('datasets','utils','grDevices','graphics','stats','methods'))",
    # ...and attach them NOW, for the worker loop the profile runs.
    paste0("local(for (.p in c('datasets','utils','grDevices','graphics','stats','methods'))",
           " suppressPackageStartupMessages(library(.p, character.only = TRUE)))"),
    # Restore parallel's SIGCHLD handler before exit finalizers run. Otherwise pak's finalizer unloads its
    # private processx.so, then parallel's reinstalls processx's handler, and R segfaults at exit.
    # (clean_pids exists only where parallel can fork, i.e. not on Windows)
    paste0(".Last <- function() if ('parallel' %in% loadedNamespaces() &&",
           " exists('clean_pids', envir = asNamespace('parallel'))) parallel:::clean_pids(NULL)")
  )
}

