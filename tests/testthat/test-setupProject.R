## NOTE: first run of these tests will take a while due to package installation;
## however, subsequent runs will use the Require package cache.
## Be sure to periodically cleanup the Require package cache manually :
##   Cache directory is here: `Require::RequireCacheDir()`
##   Clear the entire cache using: `Require::clearRequirePackageCache()`
##

test_that("test setupProject - actually simplest", {
  skip_on_cran()
  setupTest() # setwd, sets .libPaths() to a temp
  libPathsOrig <- .libPaths()
  on.exit(.libPaths(libPathsOrig), add = TRUE)

  ## simplest case; just creates folders
  defaults <- spadesProjectOptions()
  optsOrig <- options()
  warns <- capture_warnings( #
    mess <- capture_messages({
      out <- setupProject(paths = list(packagePath = .libPaths()[1L]))
    })
  )
  optsAfter <- options()
  changedSpaDESoptions <- grep("^spades|^reproducible", names(optsAfter), value = TRUE)
  ## Put back the values from before setupProject(); options it added go back to
  ## reproducible's defaults (NULL for spades.*). Setting every reproducible.* option
  ## to NULL left a loaded reproducible with none, so a later prepInputs() failed.
  ## reproducible is in Suggests: without it there are no reproducible.* options to restore.
  repDefaults <- if (isNamespaceLoaded("reproducible")) reproducible::reproducibleOptions() else list()
  options(c(optsOrig[intersect(changedSpaDESoptions, names(optsOrig))],
            Map(o = setdiff(changedSpaDESoptions, names(optsOrig)),
                function(o) repDefaults[[o]])))
  if (isNamespaceLoaded("reproducible"))
    expect_false(is.null(getOption("reproducible.messageColourFunction")))
  ## the 7 simInit paths are the defaults; projectPath and packagePath (also in out$paths with
  ## SpaDES.core >= 3.3.0.9009) are not
  nams <- sort(intersect(spPaths, gsub(".+\\.", "", names(defaults))))
  nams3 <- sapply(intersect(names(out$paths), spPaths), grep, x = names(defaults), value = TRUE)
  nams3 <- unlist(unname(nams3[lengths(nams3) > 0]))
  res <- out$paths[nams]
  expect_true(identical(unname(res), unname(defaults[nams3])))


  expect_true(all(grepl("won\\'t be read upon restart", warns)))
  expect_true(all(names(out) %in% c("modules", "paths", "params", "times")))
  expect_true(fs::path_has_parent(out$paths$modulePath, getwd()))

  # uses spades.projectPath if specified
  projPth <- Require::tempdir2(.rndstr(1))
  withr::local_dir(projPth)
  options("spades.projectPath" = projPth)
  warns <- capture_warnings( #
    mess <- capture_messages({
      out <- setupProject(name = basename(projPth), paths = list(packagePath = .libPaths()[1L]))
    })
  )

  expect_identical(attr(out$paths, "extraPaths")$projectPath, projPth)
  ## projectPath and packagePath go to simInit by name, if SpaDES.core keeps any named path
  if (.spadesCoreKeepsAnyPath()) {
    expect_identical(out$paths$projectPath, projPth)
    expect_identical(out$paths$packagePath, attr(out$paths, "extraPaths")$packagePath)
    expect_false(".previousLibPaths" %in% names(out$paths))
  } else {
    expect_identical(names(out$paths), spPaths)
  }
  ## As above.
  options(c(optsOrig[intersect(changedSpaDESoptions, names(optsOrig))],
            Map(o = setdiff(changedSpaDESoptions, names(optsOrig)),
                function(o) repDefaults[[o]])))

  # Try another path not projectPath
  projPth <- Require::tempdir2(.rndstr(1))
  inputPth <- file.path(projPth, "myInputs")
  withr::local_dir(projPth)
  options("spades.projectPath" = projPth,
          "spades.inputPath" = inputPth)
  warns <- capture_warnings( #
    mess <- capture_messages({
      out <- setupProject(name = basename(projPth), paths = list(packagePath = .libPaths()[1L]))
    })
  )

  expect_identical(out$paths$inputPath, inputPth)
  options(Map(o = names(spadesProjectOptions()), function(o) NULL))

})

test_that("test setupProject - simplest", {
  skip_on_cran()
  setupTest() # setwd, sets .libPaths() to a temp

  ## simplest case; just creates folders
  warns <- capture_warnings( #
    mess <- capture_messages({
      out <- setupProject(
        name = paste0("test_SpaDES_project_", .rndstr(1)),
        paths = list(packagePath = .libPaths()[1L]),
      )
    })
  )
  expect_true(all(grepl("won\\'t be read upon restart", warns)))
  expect_true(all(names(out) %in% c("modules", "paths", "params", "times")))
  expect_true(fs::path_has_parent(out$paths$modulePath, getwd()))
})

test_that("test setupProject - relative paths and modules", {
  skip_on_cran()
  nam <- "test_SpaDES_project"
  setupTest(pkgs = "terra", first = TRUE, name = nam) # setwd, sets .libPaths() to a temp
  ## set relative paths & modules
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = nam,
        paths = list(packagePath = .libPaths()[1L], projectPath = name,
                     modulePath = "m",
                     scratchPath = tempdir()),
        modules = "PredictiveEcology/Biomass_borealDataPrep@development",
        packages = NULL
      )
    })
  )

  expect_true(all(names(out) %in% c("modules", "paths", "params", "times")))
  expect_true(fs::path_has_parent(out$paths$modulePath, getwd()))
  expect_true(dir(out$paths$modulePath) %in% Require::extractPkgName(out$modules))
  expect_true(length(out$params) <= 1) # .globals for .studyAreaName or empty; not sure which is better behaviour
})

test_that("test setupProject - options and params", {
  skip_on_cran()
  setupTest(pkgs = "terra")
  ## With options and params set
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = paste0("test_SpaDES_project_", .rndstr(1)),
        # name = "test_SpaDES_project",
        options = list(reproducible.useTerra = TRUE),
        params = list(Biomass_borealDataPrep = list(.plots = "screen")),
        paths = list(packagePath = .libPaths()[1L], modulePath = "m",
                     scratchPath = tempdir()),
        modules = "PredictiveEcology/Biomass_borealDataPrep@development",
        packages = NULL
      )
    })
  )
  expect_true(all(names(out) %in% c("modules", "paths", "params", "times")))
  expect_true(fs::path_has_parent(out$paths$modulePath, getwd()))
  expect_true(dir(out$paths$modulePath) %in% Require::extractPkgName(out$modules))
  expect_true(length(out$params) == 2)
})

test_that("test setupProject - remote options file", {
  skip_on_cran()
  setupTest(pkgs = "terra")
  ## using an options file that is remote
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = paste0("test_SpaDES_project_", .rndstr(1)),
        # options = "inst/options.R",
        options = c("PredictiveEcology/SpaDES.project@development/inst/options.R"),
        params = list(Biomass_borealDataPrep = list(.plots = "screen")),
        paths = list(packagePath = .libPaths()[1L], modulePath = "m",
                     scratchPath = tempdir()),
        modules = "PredictiveEcology/Biomass_borealDataPrep@development",
        packages = NULL
      )
    })
  )
  withr::defer(try(options(attr(out, "projectOptions"))))

  expect_true(all(names(out) %in% c("modules", "paths", "params", "times")))
  expect_true(fs::path_has_parent(out$paths$modulePath, getwd()))
  expect_true(dir(out$paths$modulePath) %in% Require::extractPkgName(out$modules))
  expect_true(length(out$params) == 2)
  expect_true(!is.null(getOption("LandR.assertions"))) # pick one from the file
  expect_true(is.list(attr(out, "projectOptions"))) # pick one from the file
  options(attr(out, "projectOptions"))
})

test_that("test setupProject - arbitrary arguments", {
  # skip("Not completed tests yet")
  skip_on_cran()
  setupTest("geodata") ## setting arbitrary arguments
  jur <- "MB"
  mod <- "development"
  # expect_false(googledrive::drive_has_token())

  module <- "PredictiveEcology/Biomass_borealDataPrep@development"
  mess <- capture_messages({
    out <- setupProject(
      modules = module,
      sideEffects = "PredictiveEcology/SpaDES.project@development/inst/sideEffects.R",
      defaultDots = list(mode = mod,
                         studyAreaName = jur),
      packages = NULL,
      paths = list(packagePath = .libPaths()[1L]),
      updateRprofile = FALSE,
      mode = mode, studyAreaName = studyAreaName,
    )
  })
  expect_identical(out$studyAreaName, jur)
  expect_identical(out$mode, mod)
  expect_true(length(dir(out$paths$modulePath, pattern = extractPkgName(module))) == 1)
  expect_true(length(
    dir(out$paths$modulePath, recursive = TRUE,
        pattern = paste0(extractPkgName(module), ".R$"))) == 1)

  # if (user("emcintir"))
  #   expect_true(sum(grepl("Authenticating as", mess)) == 1)
})


test_that("test setupProject - pass modules as a list", {
  skip_on_cran()
  setupTest(pkgs = "terra")
  ## load packages using `require` argument -- now loads SpaDES.core & reproducible
  warns <- capture_warnings( # updateRprofile is TRUE, but the projectPath is the tempdir()
    mess <- capture_messages({
      out <- setupProject(
        paths = list(packagePath = .libPaths()[1L], projectPath = paste0("testList", .rndstr(1))), # will deduce name of project from projectPath
        modules = c("PredictiveEcology/Biomass_speciesData@master",
                    "PredictiveEcology/Biomass_borealDataPrep@development"),
        packages = NULL)
    }))

  expect_true(all(dir(out$paths$modulePath) %in% Require::extractPkgName(out$modules)))

  warns <- capture_warnings( # updateRprofile is TRUE, but the projectPath is the tempdir()
    errs <- capture_error({
    out <- setupProject(
      paths = list(packagePath = .libPaths()[1L], projectPath = paste0("testList2", .rndstr(1))), # will deduce name of project from projectPath
      modules = list("PredictiveEcology/Biomass_speciesData@master",
                  "PredictiveEcology/Biomass_borealDataPrep@development"),
      packages = NULL)
  })
  )

  expect_true(length(errs) > 0)
  expect_true(grepl("'modules' must be a character vector", errs))
})

test_that("test setupProject - studyArea in lonlat", {
  skip_on_cran()
  setupTest(c("geodata", "filelock", "reproducible", "googledrive",
              "prettyunits", "mime")) # filelock is unnecessary "first time", but errors if run again
  jurs <- "Al|Brit"
  ## example with studyArea, left in long-lat, for Alberta and British Columbia, Canada
  mess <- capture_messages(
    out <- setupProject(studyArea = list(jurs), updateRprofile = FALSE, verbose = -2,
                        paths = list(packagePath = .libPaths()[1L]), packages = "googledrive")
  )

  expect_true(length(mess) == 0)   ## failing. verbose = -2 not suppressing messages completely.
  expect_true(!is.null(out$studyArea))
  expect_true(is(out$studyArea, "SpatVector"))
  expect_true(NROW(unique(out$studyArea[["NAME_1"]])) == length(strsplit(jurs, "\\|")[[1]]))
  expect_true(terra::is.lonlat(out$studyArea))
})

test_that("test setupProject -studyArea using CRS", {
  skip_on_cran()
  ## example 2 with studyArea, converted to BC Albers 3005, Alberta, BC, SK,
  ##    with level 2 administrative boundaries
  # setupTest("geodata")
  setupTest(c("geodata", "filelock", "reproducible", "googledrive",
              "prettyunits", "mime"))
  jurs <- "Al|Brit|Sas"
  epsg <- "3005"

  warns <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(studyArea = list("Al|Brit|Sas", level = 2, epsg = epsg),
                          paths = list(packagePath = .libPaths()[1L]), packages = "googledrive")
    }))
  expect_true(!is.null(out$studyArea))
  expect_true(is(out$studyArea, "SpatVector"))
  expect_true(NROW(unique(out$studyArea[["NAME_1"]])) == length(strsplit(jurs, "\\|")[[1]]))
  expect_equal(terra::crs(out$studyArea, describe = TRUE)$code, epsg)
  expect_false(terra::is.lonlat(out$studyArea))
})

## Make project-level change to .libPaths() that is persistent
test_that("projectPath is in a tempdir", {
  skip_on_cran()
  setupTest(pkgs = "terra")

  warns <- capture_warnings(
    out <- setupProject(package = "terra", updateRprofile = TRUE, verbose = -1,
                       paths = list(packagePath = .libPaths()[1L])))

  expect_true(sum(grepl("but the projectPath is the tempdir", warns)) == 1)
})

test_that("test setupProject - nested GH modules", {
  skip_on_cran()
  setupTest(pkgs = "terra") # setwd, sets .libPaths() to a temp
  ## set relative paths & modules
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = paste0("test_SpaDES_project_", .rndstr(1)),
        paths = list(packagePath = .libPaths()[1L], modulePath = "m",
                     scratchPath = tempdir()),
        modules = "bcgov/dataCastor@main",
        packages = NULL
      )
    })
  )
  expect_true(dir(out$paths$modulePath) %in% "dataCastor")

  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = paste0("test_SpaDES_project_", .rndstr(1)),
        paths = list(packagePath = .libPaths()[1L], modulePath = "m",
                     scratchPath = tempdir()),
        modules = c("bcgov/dataCastor@main",
                    "PredictiveEcology/Biomass_borealDataPrep@development"),
        packages = NULL
      )
    })
  )
  expect_true(all(dir(out$paths$modulePath) %in% c("dataCastor", "Biomass_borealDataPrep")))
})

test_that("test setupProject - nested modulePath scfm B_bDP", {
  skip_on_cran()
  nam <- "test_SpaDES_project"
  setupTest(pkgs = "terra", first = TRUE, name = nam) # setwd, sets .libPaths() to a temp
  ## set relative paths & modules
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = nam,
        paths = list(packagePath = .libPaths()[1L], projectPath = name,
                     modulePath = "m"),
        modules = c("PredictiveEcology/Biomass_borealDataPrep@development",
                    file.path(scfmNotModule, "modules",
                              c("scfmLandcoverInit", "scfmRegime", "scfmDriver",
                                "scfmIgnition", "scfmEscape", "scfmSpread"))),
        params = list(scfmRegime = list(a = 1),
                      Biomass_borealDataPrep = list(b = 2),
                      scfmEscape = list(e = 3))
        )
    })
  )

  startMess <- tail(cli::ansi_grep("modulePath", mess), 1) + 2
  endMess <- tail(cli::ansi_grep("setting up modules", mess), 1) - 1
  modulePaths <- unlist(lapply(mess[seq(startMess, endMess)], function(x) tail(strsplit(x, split = " ")[[1]], 1)))
  expect_true(length(unique(modulePaths)) == 2 || length(unique(modulePaths)) == length(out$modules))
  expect_false(any(grepl("@", out$modules)))
  expect_true(all(names(out) %in% c("modules", "paths", "params", "times")))
  expect_true(all(fs::path_has_parent(out$paths$modulePath, getwd())))

  expect_true(all(sapply(extractModName(out$modules), function(mn)
    any(dir.exists(file.path(out$paths$modulePath, extractModName(out$modules))))
  )))

  expect_true(length(out$params) == 4) # .globals for .studyAreaName
})

test_that("test setupProject - nested modulePath castorExamples", {
  skip_on_cran()
  nam <- "test_SpaDES_project4"
  setupTest(name = nam) # setwd, sets .libPaths() to a temp
  ## set relative paths & modules
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(modules =
                            file.path(
                              "bcgov",
                              paste0(c("dataCastor",
                                       "growingStockCastor",
                                       "blockingCastor",
                                       "forestryCastor",
                                       "roadCastor"),
                                     "@main"
                            )),
                          paths = list(packagePath = .libPaths()[1L]),
                          packages = NULL)


    })
  )

  expect_true(all(names(out) %in% c("modules", "paths", "params", "times")))
  expect_true(all(fs::path_has_parent(out$paths$modulePath, getwd())))

  expect_true(all(sapply(extractModName(out$modules), function(mn)
    any(dir.exists(file.path(out$paths$modulePath, extractModName(out$modules))))
  )))

  expect_true(length(out$params) == 0) # .globals for .studyAreaName
  # SpaDES.core::simInit2(out)
})

test_that("test setupProject - install pkgs from .R script", {
  skip_on_cran()
  skip_on_os(c("windows", "mac")) # Require@development has a data.table::rbindlist bug on these platforms
  nam <- "test_SpaDES_project3"
  setupTest(name = nam) # setwd, sets .libPaths() to a temp
  withr::local_options("spades.useRequire" = TRUE)
  ## set relative paths & modules
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = nam,
        packages = "PredictiveEcology/SpaDES.project@development/inst/pkgListNoInstall.R"
      )
    })
  )

  pkgList <- eval(parse(file = "inst/pkgListNoInstall.R"))
  ip <- installed.packages(lib.loc = .libPaths()[1]) |> as.data.table()
  pkgs <- extractPkgName(pkgList)
  expect_true(all(pkgs %in% ip$Package))
})

test_that("test setupProject - two types of nested GH modules + non-nested; rerun fewer modules", {
  skip_on_cran()
  setupTest(pkgs = "terra") # setwd, sets .libPaths() to a temp

  projName <- paste0("test_SpaDES_project_", .rndstr(1))

  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = projName,
        paths = list(packagePath = .libPaths()[1L], modulePath = "m",
                     scratchPath = tempdir()),
        modules = c("bcgov/dataCastor@main",
                    "bcgov/blockingCastor@main",
                    "PredictiveEcology/Biomass_borealDataPrep@development",
                    "PredictiveEcology/Biomass_core@development",
                    file.path(scfmNotModule, "modules", "scfmLandcoverInit"),
                    file.path(scfmNotModule, "modules", "scfmRegime")),
        packages = NULL
      )
    })
  )

  expect_true(all(dir(out$paths$modulePath) %in%
                    c("dataCastor", "blockingCastor", "Biomass_borealDataPrep", "Biomass_core",
                      "scfmLandcoverInit", "scfmRegime")))

  ## test if modules previously downloaded disappear
  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = projName,
        paths = list(packagePath = .libPaths()[1L], modulePath = "m",
                     scratchPath = tempdir()),
        modules = c("bcgov/dataCastor@main",
                    "PredictiveEcology/Biomass_core@development",
                    file.path(scfmNotModule, "modules", "scfmLandcoverInit")),
        packages = NULL
      )
    })
  )
  expect_true(all(dir(out$paths$modulePath) %in%
                    c("dataCastor", "blockingCastor", "Biomass_borealDataPrep", "Biomass_core",
                      "scfmLandcoverInit", "scfmRegime")))
  ## keep times of module files
  fileRmds <- sapply(dir(out$paths$modulePath, full.names = TRUE), list.files, pattern = ".Rmd",
         full.names = TRUE, USE.NAMES = FALSE) |>
    unlist()
  fileInfo <- file.info(fileRmds)

  warn <- capture_warnings(
    mess <- capture_messages({
      out <- setupProject(
        name = projName,
        paths = list(packagePath = .libPaths()[1L], modulePath = "m",
                     scratchPath = tempdir()),
        modules = c("bcgov/dataCastor@main",
                    "PredictiveEcology/Biomass_core@development",
                    file.path(scfmNotModule, "modules", "scfmLandcoverInit")),
        overwrite = TRUE,
        packages = NULL
      )
    })
  )
  ## still all there?
  expect_true(all(dir(out$paths$modulePath) %in%
                    c("dataCastor", "blockingCastor", "Biomass_borealDataPrep", "Biomass_core",
                      "scfmLandcoverInit", "scfmRegime")))

  ## have the right module files been updated?
  fileInfo2 <- file.info(fileRmds)
  rows <- grep("dataCastor|Biomass_core|scfmLandcoverInit", row.names(fileInfo))
  expect_true(all(fileInfo[rows, "mtime"] < fileInfo2[rows, "mtime"]))

  rows <- grep("dataCastor|Biomass_core|scfmLandcoverInit", row.names(fileInfo), invert = TRUE)
  expect_true(all(fileInfo[rows, "mtime"] == fileInfo2[rows, "mtime"]))

})

test_that("test sideEffects that are not in sideEffect", {
  skip_on_cran()
  fn <- function(x) NULL
  nam <- "hi"
  out <- setupProject(
    name = nam,
    paths = list(packagePath = .libPaths()[1L]),
    lala = fn(1) # This used to fail with `dotsLater[ar]`;
  )
  out2 <- setupProject(
    name = nam,
    paths = list(packagePath = .libPaths()[1L]),
    sideEffect = fn(1) # This would not fail; but check that it does not put something in out2
  )

  # `fn(1)` is NULL: a dot that evaluates to NULL is a value, kept under its name
  expect_true("lala" %in% names(out))
  expect_null(out$lala)
  expect_false("lala" %in% names(out2))
})

test_that("test check if all args are used", {
  skip_on_cran()
  # studyAreaName2() inside setupProject -> setupStudyArea hard-stops with
  # "Please install `reproducible` to continue with setupStudyArea" when
  # reproducible isn't installed. reproducible is in Suggests, so on the
  # `nosuggests = true` matrix entry it's absent — skip rather than fail.
  skip_if_not_installed("reproducible")
  setupTest() # setwd, sets .libPaths() to a temp
  # skip_on_ci()
  myProjectPath <- "hi3"
  simTimes <- list(start = 1, end = 2)
  expr <- quote(SpaDES.project::setupProject(
    #    Restart = TRUE,
    updateRprofile = TRUE,
    useGit = FALSE,
    paths = list(packagePath = .libPaths()[1L], projectPath = basename(name),
                 modulePath = "modules"),
    modules = c("PredictiveEcology/Biomass_core@main"),
    times = simTimes,
    params = list(),
    options = list(
      spades.allowSequentialCaching = FALSE, #TRUE
      spades.moduleCodeChecks = FALSE,
      spades.recoveryMode = 1
    ),
    name = "FireSenseTesting",
    packages = "reproducible",
    sideEffects = FALSE,
    functions = "hi",
    config = FALSE,
    require = "reproducible",
    studyArea = FALSE,
    Restart = FALSE,
    setLinuxBinaryRepo = FALSE, standAlone = FALSE, libPaths = .libPaths(),
    overwrite = FALSE, verbose = -2, defaultDots= list(),
    envir = .GlobalEnv, dots = list(),
    1,
    2,
    hello = 3
  ))
  out <- capture_error(do.call(SpaDES.project::setupProject, eval(expr)))
  expect_match(out$message, "must be named|zero-length variable name")
  names(expr)[!nzchar(names(expr))] <- c("", "first", "second")
  mess <- capture_messages(
    warns <- capture_warnings(out <- do.call(SpaDES.project::setupProject, eval(expr)))
  )
  expect_match(warns, "libPath.+deprecated", all = FALSE)
  expect_true(!is.null(out$hello))
  expect_true(out$hello == 3)
  expr[setdiff(names(expr)[-1], formalArgs(setupProject))] <- NULL
  err <- capture_error(
    mess <- capture_messages(
      warns <- capture_warnings(
        out <- do.call(SpaDES.project::setupProject, eval(expr))
      )
    )
  )
  expect_null(err)
  
})


test_that("test setupProject - with multiple objects being passed in with defaultDots", {
  setupTest() # setwd, sets .libPaths() to a temp
  withr::local_options("SpaDES.project.updateRprofile" = FALSE)
  libPathsOrig <- .libPaths()
  on.exit(.libPaths(libPathsOrig), add = TRUE)

  ## simplest case; just creates folders
  defaults <- spadesProjectOptions()
  optsOrig <- options()
  defaultRep <- 1
  secondRep <- 2
  defaultELF <- "3"
  secondELF <- "5"

  # rm(list = ".rep", ".ELF")
  for (i in 1:2) {
    # warns# <- capture_warnings( # this is about updateProfile is TRUE
      out <- setupProject(
        paths = list(packagePath = .libPaths()[1L]),
        .ELF = .ELF,
        .rep = .rep,
        defaultDots = list(.ELF = defaultELF, .rep = defaultRep)
      )
    # )
    if (identical(i, 1L)) {
      expect_identical(out$.rep, defaultRep)
      expect_identical(out$.ELF, defaultELF)
      .rep <- secondRep
      .ELF <- secondELF
    } else {
      expect_identical(out$.rep, secondRep)
      expect_identical(out$.ELF, secondELF)

    }
  }

})

test_that("setupProject - formal-arg promise referencing a defaultDots dot is not forced early", {
  setupTest() # setwd, sets .libPaths() to a temp
  withr::local_options("SpaDES.project.updateRprofile" = FALSE)
  libPathsOrig <- .libPaths()
  on.exit(.libPaths(libPathsOrig), add = TRUE)

  sanCount <- 0L
  # `.ELFind` / `.samplingRange` are declared BEFORE `defaultDots`, which triggers
  #   the "early-dots" evaluation path. `times` is a *formal* whose value is an
  #   unevaluated expression referencing `.times` (supplied only via defaultDots).
  #   This used to crash with "object '.times' not found" because building a dot's
  #   evaluation scope force-copied the unevaluated `times` promise (and would also
  #   prematurely run side effects for e.g. `modules = unlist(.modules)`).
  out <- setupProject(
    paths = list(packagePath = .libPaths()[1L]),
    .ELFind = .ELFind,
    .samplingRange = unlist(.samplingRange),
    defaultDots = list(.ELFind = "4.3",
                       .samplingRange = 1990:2020,
                       .times = list(start = 1, end = 2)),
    .studyAreaName = {
      sanCount <<- sanCount + 1L
      if (exists(".studyAreaName")) .studyAreaName else paste0("ELF", .ELFind)
    },
    times = as.list(unlist(.times, recursive = TRUE))
  )

  expect_identical(out$.studyAreaName, "ELF4.3")     # default .ELFind used
  expect_identical(out$.samplingRange, 1990:2020)    # self-referential dot -> default
  expect_identical(sanCount, 1L)                     # evaluated exactly once
  expect_equal(out$times, list(start = 1, end = 2))  # formal promise resolved at its position
})
