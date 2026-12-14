test_that("setupProject - studyAreaReporting makes a buffered studyArea that later arguments can use", {
  skip_on_cran()
  skip_if_not(SpaDES.project:::.hasStudyAreaFns(), "SpaDES.core has no studyAreaFromReporting()")
  skip_if_not_installed("terra")
  setupTest()
  pp <- list(packagePath = .libPaths()[1L])
  nm <- paste0("test_SpaDES_project_", .rndstr(1))
  quietly <- function(x) suppressWarnings(suppressMessages(x))

  mp <- tempfile("mods")
  mod <- function(name, buffer) {
    dir.create(file.path(mp, name), recursive = TRUE)
    writeLines(sprintf('defineModule(sim, list(name = "%s", version = list(%s = "0.0.1"),
      parameters = bindrows(defineParameter(".studyAreaExpectsBuffer", "numeric", %s, 0, NA, "")),
      inputObjects = bindrows(), outputObjects = bindrows(), reqdPkgs = list()))', name, name, buffer),
      file.path(mp, name, paste0(name, ".R")))
  }
  mod("fireMod", 20000)
  mod("vegMod", 5000)
  sar <- terra::vect("POLYGON ((1200000 600000, 1250000 600000, 1250000 650000, 1200000 650000, 1200000 600000))",
                     crs = "EPSG:3005")

  ## (1) studyAreaReporting only: studyArea is built, and an argument after it can use it
  out <- quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                              modules = c("fireMod", "vegMod"), studyAreaReporting = sar,
                              areaRatio = sum(terra::expanse(studyArea)) / sum(terra::expanse(studyAreaReporting))))
  expect_identical(attr(out$studyArea, "buffer"), 20000)
  expect_identical(attr(out$studyArea, "bufferFrom"), "fireMod")
  expect_true(!is.null(out$studyAreaReporting))
  expect_gt(out$areaRatio, 3)   # 50 km square plus 20 km all round

  ## (1b) a user's value in params, given after studyAreaReporting, sets the buffer
  out <- quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                              modules = c("fireMod", "vegMod"), studyAreaReporting = sar,
                              params = list(vegMod = list(.studyAreaExpectsBuffer = 30000))))
  expect_identical(attr(out$studyArea, "buffer"), 30000)
  expect_identical(attr(out$studyArea, "bufferFrom"), "vegMod")

  ## (1c) automatic creation turned off: only studyAreaReporting is returned
  out <- withr::with_options(list(spades.studyAreaFromReporting = FALSE),
    quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                         modules = c("fireMod", "vegMod"), studyAreaReporting = sar)))
  expect_null(out[["studyArea"]])   # `$` would partially match studyAreaReporting
  expect_true(!is.null(out$studyAreaReporting))

  ## (3) both: studyArea is used as given (simInit() checks that it covers the buffered reporting area)
  out <- quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                              modules = "vegMod", studyArea = sar, studyAreaReporting = sar))
  expect_null(attr(out$studyArea, "buffer"))

  ## (4) an argument before studyAreaReporting cannot use the studyArea made from it ...
  expect_error(quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                                    modules = "vegMod",
                                    areaRatio = sum(terra::expanse(studyArea)),
                                    studyAreaReporting = sar)),
               "areaRatio uses studyArea.*put areaRatio after studyAreaReporting")
  ## ... but a field named studyArea (x$studyArea) is not a use of it
  out <- quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                              modules = "vegMod", fld = list(studyArea = 1)$studyArea,
                              studyAreaReporting = sar))
  expect_identical(out$fld, 1)

  ## (5) params, moved before studyAreaReporting, cannot use what comes after it
  expect_error(quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                                    modules = "vegMod", studyAreaReporting = sar, myBuf = 30000,
                                    params = list(vegMod = list(.studyAreaExpectsBuffer = myBuf)))),
               "params cannot use myBuf")
  expect_error(quietly(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                                    modules = "vegMod",
                                    params = list(vegMod = list(a = terra::ext(studyArea))),
                                    studyAreaReporting = sar)),
               "params cannot use studyArea")

  ## (6) a studyAreaReporting that cannot be evaluated says studyArea was not made
  expect_message(
    out <- suppressWarnings(setupProject(name = nm, paths = c(pp, list(modulePath = mp)), packages = NULL,
                                         modules = "vegMod", studyAreaReporting = noSuchObject)),
    "studyAreaReporting could not be evaluated, so studyArea was not made")
  expect_null(out[["studyArea"]])
})
