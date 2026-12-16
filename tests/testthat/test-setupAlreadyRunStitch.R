## setupProject(alreadyRun = list(..., studyArea = )): runs of neighbouring ledger polygons, joined
## along a seam. Offline: small synthetic runs; the saved simLists are real (empty) simLists.

## Two runs on one 100 m grid, 20 rows x 40 columns: A simulated columns 1-26, B columns 15-40, so
## they overlap in columns 15-26 (footprint edges at x = 2600 and x = 1400). Every stand is old fir;
## B also burned a patch (rows 5-10, columns 18-23) that is young aspen.
stitchFixture <- function(dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  crs <- "EPSG:3978"
  grid <- terra::rast(nrows = 20, ncols = 40, xmin = 0, xmax = 4000, ymin = 0, ymax = 2000, crs = crs)
  cell <- matrix(seq_len(800), 20, 40, byrow = TRUE)
  fire <- matrix(FALSE, 20, 40)
  fire[5:10, 18:23] <- TRUE
  mk <- function(name, cols, burned) {
    pg <- matrix(NA_integer_, 20, 40)
    pg[, cols] <- cell[, cols] # one pixelGroup per pixel
    pg[1, cols[1]] <- 0L      # a pixel with no cohorts
    groups <- setdiff(stats::na.omit(as.vector(pg)), 0)
    young <- groups %in% cell[fire & burned]
    cd <- data.table::data.table(pixelGroup = groups, speciesCode = ifelse(young, "Popu_tre", "Abie_bal"),
                                 age = ifelse(young, 10L, 150L), B = ifelse(young, 500L, 9000L))
    r <- terra::rast(grid)
    terra::values(r) <- as.vector(t(pg))
    out <- file.path(dir, name)
    dir.create(out)
    files <- c(file.path(out, "pixelGroupMap_year10.tif"), file.path(out, "cohortData_year10.rds"),
               file.path(out, "standAgeMap_year10.tif"), file.path(out, "speciesTable_year10.rds"))
    terra::writeRaster(r, files[1])
    saveRDS(cd, files[2])
    age <- r
    terra::values(age) <- ifelse(is.na(terra::values(r)), NA, ifelse(terra::values(r) %in% cd$pixelGroup[young], 10, 150))
    terra::writeRaster(age, files[3])
    saveRDS(data.frame(species = c("Abie_bal", "Popu_tre")), files[4])
    sim <- SpaDES.core::simInit(times = list(start = 0, end = 20))
    SpaDES.core::envir(sim)$sppEquiv <- "same in both"
    SpaDES.core::envir(sim)$rasterToMatch <- name
    outs <- data.frame(objectName = NA_character_, file = files, fun = "saveRDS", package = "base",
                       saveTime = 10, saved = TRUE)
    methods::slot(sim, "outputs", check = FALSE) <- outs
    x0 <- (min(cols) - 1) * 100
    x1 <- max(cols) * 100
    ## the footprint reaches far past the grid north and south, so only its east and west edges count
    foot <- sf::st_sfc(sf::st_polygon(list(rbind(c(x0, -20000), c(x1, -20000), c(x1, 22000), c(x0, 22000), c(x0, -20000)))),
                       crs = crs)
    list(run = sf::st_sf(runName = name, geometry = foot), sim = sim, fetch = function(f) f)
  }
  list(A = mk("A", 1:26, burned = FALSE), B = mk("B", 15:40, burned = TRUE), grid = grid, fire = fire)
}

skipStitch <- function() {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("igraph")
  skip_if_not_installed("SpaDES.core")
  skip_if_not_installed("reproducible")
}

labelsOf <- function(fx, seam) {
  vals <- lapply(fx[c("A", "B")], function(r) terra::values(terra::rast(r$sim@outputs$file[1]), mat = FALSE))
  w <- lapply(fx[c("A", "B")], function(r) .alreadyRunWeight(r$run, fx$grid))
  cds <- lapply(fx[c("A", "B")], function(r) readRDS(r$sim@outputs$file[2]))
  .alreadyRunWithSeed(1, .alreadyRunLabels(unname(vals), unname(w), unname(cds), nr = 20, nc = 40, seam = seam))
}

test_that("the hard cut splits the overlap where the weights are equal; the seam keeps a burned patch whole", {
  skipStitch()
  fx <- stitchFixture(withr::local_tempdir())
  hard <- matrix(labelsOf(fx, .alreadyRunSeam("hard")), 20, 40, byrow = TRUE)
  expect_true(all(hard[, 1:20] == 1L))
  expect_true(all(hard[, 21:40] == 2L))
  ## the hard cut runs through B's burned patch
  expect_length(unique(hard[fx$fire]), 2L)

  seed <- .Random.seed
  cut <- matrix(labelsOf(fx, .alreadyRunSeam(NULL)), 20, 40, byrow = TRUE)
  expect_identical(.Random.seed, seed) # the caller's RNG is left as it was
  expect_true(all(cut[, 1:14] == 1L))
  expect_true(all(cut[, 27:40] == 2L))
  ## the patch is taken whole, from one run: the seam goes round it
  expect_length(unique(cut[fx$fire]), 1L)
  ## the same seed, the same seam
  expect_identical(matrix(labelsOf(fx, .alreadyRunSeam(NULL)), 20, 40, byrow = TRUE), cut)
})

test_that("the stitched run's outputs are built on request: pixelGroups unique, cohorts those mapped", {
  skipStitch()
  d <- withr::local_tempdir()
  fx <- stitchFixture(d)
  ## the study area: x from 500 to 3500 (A alone, the overlap, B alone)
  area <- sf::st_sfc(sf::st_polygon(list(rbind(c(500, 0), c(3500, 0), c(3500, 2000), c(500, 2000), c(500, 0)))),
                     crs = "EPSG:3978")
  local_mocked_bindings(.alreadyRunModules = function(sim) data.frame(module = "LandR", version = "1.0.0"))
  base <- stitchFixture(file.path(d, "base"))$A
  base$sim@outputs$file <- fx$A$sim@outputs$file
  out <- .alreadyRunStitched(list(fx$A, fx$B), base = base$sim, area = area, destDir = file.path(d, "out"),
                             seam = .alreadyRunSeam(NULL), verbose = 0)
  expect_identical(out$run$runName, c("A", "B"))
  outs <- SpaDES.core::outputs(out$sim)
  expect_identical(basename(outs$file), basename(fx$A$sim@outputs$file))
  expect_false(any(file.exists(outs$file))) # nothing is built until asked for

  files <- out$fetch(outs$file)
  pgm <- terra::rast(files[1])
  expect_equal(as.vector(terra::ext(pgm)), c(xmin = 500, xmax = 3500, ymin = 0, ymax = 2000))
  v <- terra::values(pgm, mat = FALSE)
  expect_false(anyNA(v))
  cd <- readRDS(files[2])
  expect_false(anyDuplicated(cd$pixelGroup) > 0)
  expect_setequal(cd$pixelGroup, setdiff(v, 0))
  ## B's pixelGroups are moved past A's
  expect_true(all(v[v > 800] - 800 <= 800))
  ## the burned patch is taken whole, from one run, in the map, the cohorts and the age map
  fire <- as.vector(t(fx$fire))[terra::cells(fx$grid, terra::ext(pgm))]
  age <- terra::values(terra::rast(files[3]), mat = FALSE)
  expect_length(unique(age[fire]), 1L)
  expect_equal(unique(cd$age[cd$pixelGroup %in% v[fire]]), unique(age[fire]))
  ## the same in both runs: taken; different: an error that names it
  expect_identical(readRDS(files[4]), readRDS(fx$A$sim@outputs$file[4]))
  expect_identical(SpaDES.core::envir(out$sim)$sppEquiv, "same in both")
  expect_error(get("rasterToMatch", envir = SpaDES.core::envir(out$sim)), "rasterToMatch. differs between the runs")
})

test_that("alreadyRun$studyArea chooses one run per footprint, by scenario; uncovered is an error", {
  skipStitch()
  d <- withr::local_tempdir()
  led <- reproducible::CacheGeoLedger("runs.rds", destinationPath = d, key = "runName")
  box <- function(x0, x1) sf::st_sfc(sf::st_polygon(list(rbind(c(x0, 0), c(x1, 0), c(x1, 20000), c(x0, 20000), c(x0, 0)))),
                                     crs = "EPSG:3978")
  for (r in list(list("A_1", "A", 1, 0, 26000), list("A_2", "A", 2, 0, 26000),
                 list("B_1", "B", 1, 14000, 40000), list("B_2", "B", 2, 14000, 40000)))
    reproducible::CacheGeoWrite(led, outLedgerRow(r[[1]], driveId = r[[1]], saveTimes = 0, area = box(r[[4]], r[[5]]),
                                                  outputPath = "/o", scenario = list(ELF = r[[2]], rep = r[[3]])),
                                verbose = 0)
  ## in the overlap (a 4 km study area, so its sliver is 1 km): both ELFs
  expect_identical(.alreadyRunSelect(led, box(18000, 22000), list(rep = 2), "runs.rds")$runName, c("A_2", "B_2"))
  ## in A alone: one run
  expect_identical(.alreadyRunSelect(led, box(1000, 9000), list(rep = 1), "runs.rds")$runName, "A_1")
  ## a sliver of B (3 km, under 5 km) is not used
  expect_identical(.alreadyRunSelect(led, box(1000, 17000), list(rep = 1), "runs.rds")$runName, "A_1")
  expect_error(.alreadyRunSelect(led, box(18000, 22000), list(), "runs.rds"), "matches 2")
  expect_error(.alreadyRunSelect(led, box(25000, 60000), list(rep = 1), "runs.rds"), "do not cover.*B_1")
})

test_that("alreadyRun$seam: defaults, \"hard\", a list; another method is an error", {
  expect_identical(.alreadyRunSeam(NULL)$cost, 50)
  expect_identical(.alreadyRunSeam("hard")$method, "hard")
  expect_identical(.alreadyRunSeam(list(cost = 5))[c("method", "cost")], list(method = "graphcut", cost = 5))
  expect_error(.alreadyRunSeam("average"), "must be")
})
