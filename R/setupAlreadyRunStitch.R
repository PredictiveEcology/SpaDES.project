utils::globalVariables(c("B", "age", "pixelGroup", "speciesCode"))

## setupProject(alreadyRun = list(ledger, remote, scenario, studyArea = )): a study area that the
## runs of several ledger polygons cover (e.g. one run per ELF). Each run's polygon is its footprint:
## the area it simulated, buffer included, so neighbouring runs overlap. In an overlap each pixel
## takes the whole stand of one run (its pixelGroup and cohorts), never an average of two. Which run,
## per saved year: a graph cut puts the seam where the runs' stands are alike, preferring the middle
## of the overlap, so it follows fire edges rather than a straight line. SpaDES.core's simInit() is
## given one run, "stitched", whose saved outputs are built when it asks for them.

## A run whose overlap with the study area is narrower than this is a sliver and is not used
## (ledger units: metres)
.alreadyRunSliver <- 5000
.alreadyRunSeamDefaults <- list(method = "graphcut", cost = 50, smooth = 0.02, seed = 1L,
                                ageBreaks = c(40, 100))

## `seam`: NULL (the defaults), "hard" or "graphcut", or a list of some of method, cost, smooth, seed,
## ageBreaks. `smooth` is added to every neighbour pair's dissimilarity, so that where the runs' stands
## are the same the seam is still short, not a speckle.
.alreadyRunSeam <- function(seam) {
  if (is.character(seam)) seam <- list(method = seam)
  out <- utils::modifyList(.alreadyRunSeamDefaults, as.list(seam))
  if (!out$method %in% c("graphcut", "hard"))
    stop("`alreadyRun$seam$method` must be \"graphcut\" or \"hard\"", call. = FALSE)
  out
}

## The runs of the ledger whose footprint reaches `area`: one per polygon, chosen by `scenario`.
## Stops if the polygons do not cover `area`, or `scenario` leaves other than one run in a polygon.
## A small study area has a smaller sliver: at most a quarter of its narrow side.
.alreadyRunSelect <- function(ledger, area, scenario, file, verbose = 0) {
  crs <- sf::st_crs(reproducible::CacheGeoRead(ledger, NULL, verbose = 0))
  bb <- sf::st_bbox(sf::st_transform(sf::st_as_sf(area), crs))
  tol <- min(.alreadyRunSliver, min(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]]) / 4)
  rows <- reproducible::CacheGeoRead(ledger, area, match = "covers", tolerance = tol, verbose = verbose)
  if (!NROW(rows)) {
    some <- reproducible::CacheGeoRead(ledger, area, match = "intersects", tolerance = tol, verbose = 0)
    stop("The runs of ", file, " do not cover `alreadyRun$studyArea`",
         if (NROW(some)) paste0("; only part of it, with: ", paste(unique(some$runName), collapse = ", "))
         else "; no run reaches it", call. = FALSE)
  }
  polygon <- vapply(sf::st_equals(rows), min, integer(1))
  picked <- lapply(split(seq_len(NROW(rows)), polygon), function(i)
    .alreadyRunScenario(rows[i, ], scenario, file))
  do.call(rbind, picked)
}

## The weight of the run whose footprint is `footprint` (sf/sfc) on each cell of `grid`: the distance
## in from the footprint's edge (0 outside), as fireSenseUtils::mosaicELFs() weighs ELFs. Made on a
## grid of the same cells that holds the whole footprint, so an edge outside `grid` still counts.
.alreadyRunWeight <- function(footprint, grid) {
  fp <- terra::project(terra::vect(sf::st_geometry(sf::st_as_sf(footprint))), terra::crs(grid))
  g <- terra::extend(terra::crop(terra::extend(terra::rast(grid), terra::ext(fp), snap = "out"),
                                  terra::ext(fp), snap = "out"), 2)
  inside <- terra::rasterize(fp, g)
  w <- terra::distance(terra::ifel(is.na(inside), 1, NA))
  w <- terra::values(terra::extend(terra::crop(w, grid), grid), mat = FALSE)
  w[is.na(w)] <- 0
  w
}

## Biomass by species and age class, one row per pixelGroup of `groups` (rows in that order;
## a group with no cohorts is a row of 0)
.alreadyRunFeatures <- function(cd, groups, ageBreaks, cols) {
  cd <- data.table::as.data.table(cd)
  cd <- cd[cd$pixelGroup %in% groups, .(B = sum(B)),
           by = .(pixelGroup, key = paste(speciesCode, findInterval(age, ageBreaks)))]
  m <- matrix(0, length(groups), length(cols))
  i <- match(cd$pixelGroup, unique(groups))
  j <- match(cd$key, cols)
  u <- matrix(0, length(unique(groups)), length(cols))
  u[cbind(i, j)] <- cd$B
  m[] <- u[match(groups, unique(groups)), , drop = FALSE]
  m
}

## Bray-Curtis between paired rows (two empty stands are alike)
.alreadyRunBrayCurtis <- function(a, b) {
  s <- rowSums(a) + rowSums(b)
  ifelse(s > 0, rowSums(abs(a - b)) / s, 0)
}

## Run `expr` with the RNG set by `seed`, leaving the caller's RNG as it was
.alreadyRunWithSeed <- function(seed, expr) {
  old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else
    assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  expr
}

## The neighbour pairs (4 neighbours) on a grid of `nr` x `nc` (cells by row, as terra numbers them)
## with at least one cell in `cells`: a two-column matrix
.alreadyRunPairs <- function(cells, nr, nc) {
  col <- (cells - 1L) %% nc + 1L
  row <- (cells - 1L) %/% nc + 1L
  rbind(cbind(cells, cells + 1L)[col < nc, , drop = FALSE],
        cbind(cells, cells + nc)[row < nr, , drop = FALSE],
        cbind(cells - 1L, cells)[col > 1L, , drop = FALSE],
        cbind(cells - nc, cells)[row > 1L, , drop = FALSE])
}

## The run each cell of the grid takes (an index into `vals`; NA: no run has a stand there).
## `vals`: per run, the pixelGroup of each cell (NA: outside the run). `weights`: per run, per cell.
## `cds`: per run, its cohortData, or NULL (then the hard cut). Runs are added one at a time; where a
## run overlaps the cells already taken, a min-cut chooses, per cell, the cells already taken or the
## new run: a cell costs -log(share) (its run's weight over the two weights) less Gumbel noise, and a
## seam between neighbours costs `cost` times how unlike the two stands are (Bray-Curtis on biomass
## by species and age class) plus `smooth`. The hard cut takes the run of largest weight.
.alreadyRunLabels <- function(vals, weights, cds = NULL, nr, nc, seam = .alreadyRunSeamDefaults) {
  n <- length(vals[[1]])
  lab <- rep(NA_integer_, n)
  hard <- identical(seam$method, "hard") || is.null(cds)
  for (r in seq_along(vals)) {
    has <- !is.na(vals[[r]])
    both <- which(has & !is.na(lab))
    lab[has & is.na(lab)] <- r
    if (!length(both)) next
    wCur <- vapply(both, function(i) weights[[lab[i]]][i], numeric(1))
    wNew <- weights[[r]][both]
    if (hard) {
      lab[both[wNew > wCur]] <- r
      next
    }
    ## how unlike the stand now taken is to run r's, in each cell of the overlap
    cols <- unique(unlist(lapply(cds, function(cd)
      paste(unique(cd$speciesCode), rep(0:length(seam$ageBreaks), each = length(unique(cd$speciesCode)))))))
    newF <- .alreadyRunFeatures(cds[[r]], vals[[r]][both], seam$ageBreaks, cols)
    curF <- matrix(0, length(both), length(cols))
    for (k in unique(lab[both])) {
      at <- lab[both] == k
      curF[at, ] <- .alreadyRunFeatures(cds[[k]], vals[[k]][both[at]], seam$ageBreaks, cols)
    }
    d <- numeric(n)
    d[both] <- .alreadyRunBrayCurtis(curF, newF)
    share <- pmin(pmax(wNew / (wNew + wCur), 1e-6), 1 - 1e-6)
    share[!is.finite(share)] <- 0.5
    m <- length(both)
    gumbel <- function(k) -log(-log(stats::runif(k)))
    uCur <- -log(1 - share) - gumbel(m)
    uNew <- -log(share) - gumbel(m)
    node <- integer(n)
    node[both] <- seq_len(m)
    P <- .alreadyRunPairs(both, nr, nc)
    P <- P[!duplicated(P), , drop = FALSE]
    inner <- node[P[, 1]] > 0 & node[P[, 2]] > 0
    pp <- P[inner, , drop = FALSE]
    cap <- seam$cost * ((d[pp[, 1]] + d[pp[, 2]]) / 2 + seam$smooth)
    ## a neighbour outside the overlap keeps its run: a seam to it is paid by the other choice
    for (k in 1:2) {
      edge <- node[P[, k]] > 0 & node[P[, 3 - k]] == 0 & !is.na(lab[P[, 3 - k]])
      p <- node[P[edge, k]]
      cst <- seam$cost * (d[P[edge, k]] + seam$smooth)
      toNew <- lab[P[edge, 3 - k]] == r
      uCur <- uCur + .alreadyRunBinSum(p[toNew], cst[toNew], m)
      uNew <- uNew + .alreadyRunBinSum(p[!toNew], cst[!toNew], m)
    }
    low <- pmin(uCur, uNew)
    uCur <- uCur - low
    uNew <- uNew - low
    S <- m + 1L
    Tt <- m + 2L
    g <- igraph::make_graph(rbind(c(node[pp[, 1]], node[pp[, 2]], rep(S, m), seq_len(m)),
                                  c(node[pp[, 2]], node[pp[, 1]], seq_len(m), rep(Tt, m))), n = m + 2L)
    ## the source side keeps the cells already taken; cutting S -> p (p takes run r) costs uNew
    cut <- igraph::min_cut(g, source = S, target = Tt, capacity = c(cap, cap, uNew, uCur),
                           value.only = FALSE)
    keep <- setdiff(as.integer(cut$partition1), S)
    take <- setdiff(seq_len(m), keep)
    lab[both[take]] <- r
  }
  lab
}

.alreadyRunBinSum <- function(i, w, n) {
  x <- numeric(n)
  if (length(i)) {
    s <- rowsum(w, i)
    x[as.integer(rownames(s))] <- s
  }
  x
}

.alreadyRunReadObj <- function(file) {
  switch(tolower(tools::file_ext(file)),
         qs2 = qs2::qs_read(file),
         rds = readRDS(file),
         tif = , tiff = , grd = terra::rast(file),
         stop("alreadyRun cannot read ", basename(file), " to stitch it", call. = FALSE))
}

.alreadyRunWriteObj <- function(x, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  switch(tolower(tools::file_ext(file)),
         qs2 = qs2::qs_save(x, file),
         rds = saveRDS(x, file),
         tif = , tiff = , grd = terra::writeRaster(x, file, overwrite = TRUE),
         stop("alreadyRun cannot write ", basename(file), call. = FALSE))
  file
}

## The saved outputs of a run, with the objectName of each (from the file name, as SpaDES.core's
## `outputs<-` names them, when it has none) and a key `<objectName>@<saveTime>`
.alreadyRunOutputs <- function(sim) {
  out <- SpaDES.core::outputs(sim)
  out <- out[out$saved %in% TRUE, , drop = FALSE]
  unnamed <- is.na(out$objectName)
  stamp <- paste0("_", SpaDES.core::timeunit(sim), "[-0-9.]+$")
  out$objectName[unnamed] <- sub(stamp, "", tools::file_path_sans_ext(basename(out$file[unnamed])))
  out$key <- paste0(out$objectName, "@", as.numeric(out$saveTime))
  out
}

## One run made of `runs` (each list(run = <ledger row>, sim = <simList>, fetch = <function>)), on
## `area`. `base`: another copy of the first run's simList, which becomes the stitched one: its saved
## outputs are those all the runs saved (same object, same year), at files in `destDir` built when
## fetched; each other object in it is, when touched, the runs' value if they all have the same one,
## else an error. Returns what .alreadyRunRead() returns for one run.
.alreadyRunStitched <- function(runs, base, area, destDir, seam = .alreadyRunSeamDefaults,
                                rerun = character(), verbose = 1) {
  if (!requireNamespace("terra", quietly = TRUE) || !requireNamespace("sf", quietly = TRUE))
    stop("`alreadyRun` with several runs on a study area needs the terra and sf packages", call. = FALSE)
  if (identical(seam$method, "graphcut") && !requireNamespace("igraph", quietly = TRUE))
    stop("`alreadyRun$seam = \"graphcut\"` needs the igraph package; or use `seam = \"hard\"`", call. = FALSE)
  names(runs) <- vapply(runs, function(r) r$run$runName, character(1))
  outs <- lapply(runs, function(r) .alreadyRunOutputs(r$sim))
  keys <- Reduce(intersect, lapply(outs, `[[`, "key"))
  mine <- .alreadyRunOutputs(base)
  mine <- mine[mine$key %in% keys, , drop = FALSE]
  stitchDir <- file.path(destDir, "stitched")
  target <- file.path(stitchDir, basename(mine$file))
  state <- new.env()
  areaGeom <- sf::st_geometry(sf::st_as_sf(area))

  fileOf <- function(r, key) runs[[r]]$fetch(outs[[r]]$file[outs[[r]]$key == key][1])
  ## the grid (the runs' rasters joined, cropped to the study area) and each run's weight on it
  setGrid <- function(r1) {
    if (!is.null(state$grid)) return(invisible())
    ref <- r1[[1]]
    for (x in r1[-1])
      if (!terra::same.crs(ref, x) || !isTRUE(all.equal(terra::res(ref), terra::res(x))) ||
          !isTRUE(all.equal(terra::origin(ref), terra::origin(x))))
        stop("The runs of `alreadyRun` are on different grids, so they cannot be joined", call. = FALSE)
    a <- terra::project(terra::vect(areaGeom), terra::crs(ref))
    e <- Reduce(terra::union, lapply(r1, terra::ext))
    grid <- terra::crop(terra::extend(terra::rast(ref), e), a, snap = "out")
    state$grid <- grid
    state$inArea <- !is.na(terra::values(terra::rasterize(a, grid), mat = FALSE))
    state$weights <- lapply(runs, function(r) .alreadyRunWeight(r$run, grid))
  }
  onGrid <- function(x) terra::values(terra::extend(terra::crop(x, state$grid), state$grid), mat = FALSE)
  ## the run each cell takes in year `t`: by the seam of that year's pixelGroupMap and cohortData;
  ## a year without them, by the hard cut on `rasters` (the object being built)
  labelsFor <- function(t, rasters = NULL) {
    id <- as.character(t)
    if (!is.null(state$labels[[id]])) return(state$labels[[id]])
    k <- paste0(c("pixelGroupMap", "cohortData"), "@", t)
    withSeam <- all(k %in% keys)
    if (withSeam) rasters <- lapply(seq_along(runs), function(r) terra::rast(fileOf(r, k[1])))
    setGrid(rasters)
    vals <- lapply(rasters, onGrid)
    for (r in seq_along(vals)) vals[[r]][!state$inArea] <- NA
    cds <- if (withSeam) lapply(seq_along(runs), function(r) .alreadyRunReadObj(fileOf(r, k[2])))
    s <- if (withSeam) seam else utils::modifyList(seam, list(method = "hard"))
    el <- system.time(lab <- .alreadyRunWithSeed(seam$seed + t, .alreadyRunLabels(
      vals, state$weights, cds, nr = terra::nrow(state$grid), nc = terra::ncol(state$grid), seam = s)))
    messageVerbose("alreadyRun: year ", t, ", ", length(runs), " runs joined (", s$method, ") in ",
                   round(el[["elapsed"]], 1), " s", verbose = verbose)
    out <- list(lab = lab, vals = vals, cds = cds)
    if (withSeam) {
      ## pixelGroups restart in each run: each run's are moved past those of the runs before it
      top <- vapply(seq_along(runs), function(r) max(c(0, vals[[r]], cds[[r]]$pixelGroup), na.rm = TRUE), numeric(1))
      out$offset <- c(0, cumsum(top))[seq_along(runs)]
    }
    if (is.null(state$labels)) state$labels <- list()
    state$labels[[id]] <- out
    out
  }
  build <- function(i) {
    row <- mine[i, ]
    t <- as.numeric(row$saveTime)
    obj <- row$objectName
    ext <- tolower(tools::file_ext(row$file))
    if (obj %in% c("pixelGroupMap", "cohortData") || ext %in% c("tif", "tiff", "grd")) {
      L <- labelsFor(t, if (ext %in% c("tif", "tiff", "grd"))
        lapply(seq_along(runs), function(r) terra::rast(fileOf(r, row$key))))
      if (identical(obj, "cohortData")) {
        if (is.null(L$offset)) stop("alreadyRun: no pixelGroupMap saved in year ", t, " to join cohortData by",
                                    call. = FALSE)
        parts <- lapply(seq_along(runs), function(r) {
          groups <- unique(L$vals[[r]][L$lab %in% r])
          cd <- data.table::as.data.table(L$cds[[r]])
          cd <- cd[cd$pixelGroup %in% groups[groups > 0]]
          cd$pixelGroup <- cd$pixelGroup + L$offset[r]
          cd
        })
        return(data.table::rbindlist(parts, use.names = TRUE, fill = TRUE))
      }
      x <- lapply(seq_along(runs), function(r) onGrid(terra::rast(fileOf(r, row$key))))
      v <- rep(NA, length(L$lab))
      for (r in seq_along(runs)) {
        at <- L$lab %in% r
        add <- if (identical(obj, "pixelGroupMap")) ifelse(x[[r]][at] > 0, L$offset[r], 0) else 0
        v[at] <- x[[r]][at] + add
      }
      out <- terra::rast(state$grid)
      terra::values(out) <- v
      names(out) <- obj
      return(out)
    }
    ## anything else: the same in every run, or an error
    files <- vapply(seq_along(runs), function(r) fileOf(r, row$key), character(1))
    sums <- unname(tools::md5sum(files))
    if (length(unique(sums)) > 1L)
      stop("alreadyRun: the runs saved different ", obj, " in year ", t, " (", paste(names(runs), collapse = ", "),
           "), which cannot be joined; supply ", obj, " yourself", call. = FALSE)
    .alreadyRunReadObj(files[1])
  }
  fetch <- function(files) vapply(files, function(f) {
    i <- match(f, target)
    if (is.na(i)) stop("alreadyRun: no stitched output ", basename(f), call. = FALSE)
    if (!file.exists(f)) .alreadyRunWriteObj(build(i), f)
    f
  }, character(1), USE.NAMES = FALSE)

  ## the stitched simList: its saved outputs, then its other objects, made lazily
  outTab <- SpaDES.core::outputs(base)
  outTab <- outTab[outTab$saved %in% TRUE, , drop = FALSE]
  outTab <- outTab[.alreadyRunOutputs(base)$key %in% keys, , drop = FALSE]
  outTab$file <- target
  methods::slot(base, "outputs", check = FALSE) <- outTab
  e <- SpaDES.core::envir(base)
  for (nm in ls(e)) {
    rm(list = nm, envir = e)
    local({
      obj <- nm
      delayedAssign(obj, .alreadyRunSameValue(obj, runs), assign.env = e)
    })
  }
  messageVerbose("alreadyRun: ", length(runs), " runs joined on the study area: ",
                 paste(names(runs), collapse = ", "), "; seam: ", seam$method,
                 if (identical(seam$method, "graphcut")) paste0(" (cost ", seam$cost, ")"), verbose = verbose)
  rows <- do.call(rbind, lapply(runs, `[[`, "run"))
  list(run = rows, modules = .alreadyRunModules(base), parents = base$._modulesGiven$parents,
       rerun = as.character(rerun), sim = base, fetch = fetch)
}

## The value of `obj` in the simLists of `runs` if it is the same in all, else an error
.alreadyRunSameValue <- function(obj, runs) {
  vals <- lapply(runs, function(r) get0(obj, envir = SpaDES.core::envir(r$sim), inherits = FALSE))
  digs <- vapply(vals, function(v) paste(reproducible::.robustDigest(v, quick = FALSE), collapse = ""),
                 character(1))
  if (length(unique(digs)) > 1L)
    stop("alreadyRun: `", obj, "` differs between the runs (", paste(names(runs), collapse = ", "),
         "), so it cannot be taken from them; supply it yourself", call. = FALSE)
  vals[[1]]
}
