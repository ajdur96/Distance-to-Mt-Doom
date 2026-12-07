# uncertaintyBands.R
# How sure is each ring? Reruns the Arlington cost distance many times, each time
# drawing the uncertain settings from a plausible range, and records how often
# every place falls inside each milestone's ring. The result is a band per ring:
# the 90% line (inside on almost every draw), the 50% line (the typical ring),
# and the 10% line (inside only on generous draws).
#
# What varies, and why:
#   - Land cover multipliers. Classes with measured walking speeds (grassland,
#     cropland, barren, wetland) vary a little; forest, shrub, polar, tropical,
#     and snow classes, which are the author's estimates, vary more.
#   - The altitude rate, across the individual range Wehrlin and Hallen measured
#     (4.6% to 7.5% per 1,000 m, most likely 6.3%).
#   - The Middle-earth scale (middleEarthScaleRange). This moves every ring's
#     distance together; narrow the range once the scale bar is measured.
# Slopes, rivers, bridges, and the grid itself are held fixed.
#
# Run from the end of frodoWalkingIsochrones.R (set runUncertainty <- TRUE); it
# reuses that run's elevation, land cover, river barriers, and milestones.
#
# Speed: averaging 400 fine cells into each 5 km cell is the slow step, so it is
# done once. Because the 5 km pace is a mean, it splits exactly by land cover
# class: for each class c, A_c sums the slope pace of its fine cells and B_c sums
# slope pace x altitude above the start. Any draw's pace is then
#   sum over c of multiplier_c x (A_c + rate x B_c), divided by the cell count,
# with no need to touch the 250 m grid again. Each draw then costs one cost
# distance run (a few minutes on the full study area).

nDraws <- 50                      # 50 gives the 10% and 90% lines to within a few %
bandLevels <- c(0.9, 0.5, 0.1)
frictionSdLog <- c(measured = 0.10, estimated = 0.25)  # spread of each class's extra time
measuredClasses <- c(9, 10, 14, 15, 16, 17)            # grassland, wetland, cropland, barren, urban
altitudeRateRange <- c(min = 0.046, mode = 0.063, max = 0.075)
set.seed(20261123)

if (useRoads) stop("Uncertainty bands are for the walking model; set useRoads <- FALSE.")
# With a percentile (paceAggregate "p40" and so on) the shortcut is exact only for
# the mean, so each draw scales the main run's own 5 km pace by how much that
# draw changes the cell's mean pace: draw pace = main pace x (draw mean / base
# mean). With the base settings that gives the main run's pace exactly, so the
# 50% band follows the main rings; it is a close approximation, not exact, for
# the other draws.
bandDir <- file.path(outDir, "uncertainty")
dir.create(bandDir, recursive = TRUE, showWarnings = FALSE)

# ---- Class sums on the 5 km grid (once) -----------------------------------------
# Read the 250 m rasters in strips of rows and add each strip straight into
# per-class sums held in memory. Building a full 250 m raster per class instead
# (the first version) wrote over 150 GB of temporary files on the full study area.
classSumsByStrips <- function(slopeR, lcR, demR, paceR, fact = coarseFactor, stripCoarseRows = 10) {
  nr <- nrow(slopeR); nc <- ncol(slopeR)
  ncC <- ceiling(nc / fact); nrC <- ceiling(nr / fact)
  lcCode <- function(v) { v[is.na(v) | !(v %in% landCoverFriction$class)] <- 0; v }
  classIds <- c(0, setdiff(landCoverFriction$class, 18))  # 0 = no land cover data; 18 is water
  A <- B <- matrix(0, nrC * ncC, length(classIds))
  count <- numeric(nrC * ncC)
  colC <- (seq_len(nc) - 1) %/% fact
  rasters <- list(slopeR, lcR, demR, paceR)
  for (r in rasters) readStart(r)
  on.exit(for (r in rasters) readStop(r))
  stripRows <- fact * stripCoarseRows
  for (row0 in seq(1, nr, by = stripRows)) {
    n <- min(stripRows, nr - row0 + 1)
    slope <- readValues(slopeR, row = row0, nrows = n, col = 1, ncols = nc)
    lc <- lcCode(readValues(lcR, row = row0, nrows = n, col = 1, ncols = nc))
    alt <- pmax(readValues(demR, row = row0, nrows = n, col = 1, ncols = nc) - altitudePenaltyStartM, 0) / 1000
    ok <- !is.na(readValues(paceR, row = row0, nrows = n, col = 1, ncols = nc)) & !is.na(slope) & lc != 18
    rowC <- (row0 - 1 + rep(seq_len(n) - 1, each = nc)) %/% fact
    cellC <- (rowC * ncC + rep(colC, times = n) + 1)[ok]
    if (!length(cellC)) next
    count <- count + tabulate(cellC, nbins = length(count))
    k <- match(lc[ok], classIds)
    sums <- rowsum(cbind(slope[ok], slope[ok] * alt[ok]), cellC + (k - 1) * length(count))
    key <- as.numeric(rownames(sums))
    A[key] <- A[key] + sums[, 1]
    B[key] <- B[key] + sums[, 2]
    message(sprintf("Class sums: rows %d to %d of %d", row0, row0 + n - 1, nr))
  }
  template <- rast(nrows = nrC, ncols = ncC, crs = crs(slopeR),
                   extent = ext(xmin(slopeR), xmin(slopeR) + ncC * fact * res(slopeR)[1],
                                ymax(slopeR) - nrC * fact * res(slopeR)[2], ymax(slopeR)))
  present <- which(colSums(A) > 0)
  sumsList <- lapply(present, function(j) {
    r <- rast(template, nlyrs = 2); values(r) <- cbind(A[, j], B[, j]); r
  })
  names(sumsList) <- as.character(classIds[present])
  cnt <- rast(template); values(cnt) <- count
  list(classSums = sumsList, cellCount = cnt, classes = classIds[present])
}
sumsResult <- classSumsByStrips(slopePaceFine, landCover, demFine, paceFine)
classSums <- sumsResult$classSums
cellCount <- ifel(sumsResult$cellCount > 0, sumsResult$cellCount, NA)
classes <- sumsResult$classes
rm(sumsResult); invisible(gc())
baseMultiplier <- function(k) if (k == 0) defaultFriction else landCoverFriction$multiplier[k]
meanFromDraw <- function(multipliers, rate) {  # exact 5 km mean pace for a draw
  total <- 0
  for (k in classes) {
    s <- classSums[[as.character(k)]]
    total <- total + multipliers[[as.character(k)]] * (s[[1]] + rate * s[[2]])
  }
  total / cellCount
}
baseMult <- setNames(lapply(classes, baseMultiplier), as.character(classes))
baseMean <- meanFromDraw(baseMult, altitudePenaltyPer1000m)

# Check: the class sums with the base settings must reproduce a direct mean
directMean <- aggregate(paceFine, fact = coarseFactor, fun = "mean", na.rm = TRUE)
gap <- global(abs(baseMean - directMean) / directMean, "max", na.rm = TRUE)[[1]]
message(sprintf("Shortcut check: largest relative difference from the direct average %.2g", gap))
if (gap > 1e-4) stop("The class-sum shortcut doesn't match the direct average; check the inputs.")

paceFromDraw <- function(multipliers, rate) {
  drawMean <- meanFromDraw(multipliers, rate)
  pace <- if (paceAggregate == "mean") drawMean else paceCoarseNoBarriers * drawMean / baseMean
  pace <- ifel(landFraction < minLandFraction, NA, pace)
  ifel(barrierResult$blocked, NA, pace + barrierResult$ferryAdd)
}
# And the base draw must give the main run's pace
baseGap <- global(abs(paceFromDraw(baseMult, altitudePenaltyPer1000m) - barrierResult$pace) / barrierResult$pace,
                  "max", na.rm = TRUE)[[1]]
if (baseGap > 1e-4) stop("The base draw doesn't reproduce the main run's pace; check the inputs.")

# ---- Draws ------------------------------------------------------------------------
rtriangle <- function(lo, mode, hi) {
  u <- runif(1); f <- (mode - lo) / (hi - lo)
  if (u < f) lo + sqrt(u * (hi - lo) * (mode - lo)) else hi - sqrt((1 - u) * (hi - lo) * (hi - mode))
}
drawMultipliers <- function() {
  setNames(lapply(classes, function(k) {
    m <- baseMultiplier(k)
    sdLog <- frictionSdLog[[if (k %in% measuredClasses) "measured" else "estimated"]]
    1 + (m - 1) * exp(rnorm(1, 0, sdLog))  # varies the extra time, never below open ground
  }), as.character(classes))
}
originCellBands <- cellFromXY(barrierResult$pace, st_coordinates(originAeqd))
insideCount <- NULL
draws <- data.frame()
for (d in seq_len(nDraws)) {
  mult <- drawMultipliers()
  rate <- rtriangle(altitudeRateRange[["min"]], altitudeRateRange[["mode"]], altitudeRateRange[["max"]])
  scale <- if (ringBasis == "displacement") runif(1, middleEarthScaleRange[1], middleEarthScaleRange[2]) else NA
  pace <- paceFromDraw(mult, rate)
  pace[originCellBands] <- 0
  hours <- costDist(pace, target = 0, maxiter = 100) * gridCorrection
  ringKm <- if (ringBasis == "displacement") milestones$meGisRawMi * scale * 1.609344 else milestones$cumKm
  inside <- rast(lapply(ringKm / flatSpeedKmh, function(h) hours <= h))
  insideCount <- if (is.null(insideCount)) inside else insideCount + inside
  multCols <- setNames(as.list(unlist(mult)), paste0("class", names(mult)))  # class0 = no data
  draws <- rbind(draws, data.frame(draw = d, altitudeRate = rate, middleEarthScale = scale, multCols))
  message(sprintf("Draw %d of %d done (altitude %.3f, scale %s)", d, nDraws, rate,
                  if (is.na(scale)) "n/a" else sprintf("%.2f", scale)))
}
probInside <- insideCount / nDraws
names(probInside) <- milestones$name
writeRaster(probInside, file.path(bandDir, "probabilityInside.tif"), overwrite = TRUE)
write.csv(draws, file.path(bandDir, "draws.csv"), row.names = FALSE)

# ---- Band lines and a summary -----------------------------------------------------
bandPolys <- do.call(rbind, lapply(seq_len(nlyr(probInside)), function(i) {
  do.call(rbind, lapply(bandLevels, function(lv) {
    p <- as.polygons(ifel(probInside[[i]] >= lv - 1e-9, 1, NA), dissolve = TRUE)
    if (!nrow(p)) return(NULL)
    p$milestone <- milestones$name[i]
    p$level <- lv
    p[, c("milestone", "level")]
  }))
}))
bandsWgs <- simplifyGeom(project(bandPolys, "EPSG:4326"), tolerance = 0.01)
writeVector(bandsWgs, file.path(bandDir, "ringBands.geojson"), filetype = "GeoJSON", overwrite = TRUE)

# Width of each band as the change in equal-area radius from the 90% to the 10% line
bandArea <- expanse(bandPolys, unit = "km")
eqRadius <- sqrt(bandArea / pi)
summaryTab <- reshape(data.frame(milestone = bandPolys$milestone, level = bandPolys$level, r = eqRadius),
                      idvar = "milestone", timevar = "level", direction = "wide")
summaryTab <- summaryTab[match(milestones$name, summaryTab$milestone), ]
summaryTab$bandWidthKm <- summaryTab$r.0.1 - summaryTab$r.0.9
summaryTab$bandWidthPct <- 100 * summaryTab$bandWidthKm / summaryTab$r.0.5
write.csv(summaryTab, file.path(bandDir, "bandWidths.csv"), row.names = FALSE)
print(data.frame(milestone = summaryTab$milestone, typicalRadiusKm = round(summaryTab$r.0.5),
                 bandWidthKm = round(summaryTab$bandWidthKm),
                 bandWidthPct = round(summaryTab$bandWidthPct)), row.names = FALSE)
message("Uncertainty bands written to ", normalizePath(bandDir))
