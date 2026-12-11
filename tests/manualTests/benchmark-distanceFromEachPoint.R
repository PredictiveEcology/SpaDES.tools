## Timing of distanceFromEachPoint(), C++ path (the default) against the R path
## (options(spades.distanceFromEachPointCpp = FALSE)), with the distFn of the mountain pine beetle
## module mpbRedTopSpread (Weibull kernel, wind advection, per-cell share, times source abundance).
## Run from the package root: Rscript tests/manualTests/benchmark-distanceFromEachPoint.R
devtools::load_all(quiet = TRUE)

mpbDistFn <- function(dist, landscape, fromCell, toCells, xy, windDir, windSpeed, advectionMag,
                      shape, scale, cellArea) {
  fromXY <- xy[fromCell, , drop = FALSE]
  toXYs <- xy[toCells, , drop = FALSE]
  a <- advectionMag * windSpeed[fromCell]
  rad <- windDir[fromCell] * pi / 180
  x <- toXYs[, "x"] - sin(rad) * a * dist
  y <- toXYs[, "y"] - cos(rad) * a * dist
  if (!is.null(dim(dist))) dist <- dist[, 1, drop = TRUE]
  dist <- sqrt((fromXY[, "x"] - x)^2 + (fromXY[, "y"] - y)^2)
  prob <- stats::dweibull(dist, shape = shape, scale = scale)
  R <- sqrt(cellArea / pi)
  own <- dist < R
  prob[!own] <- prob[!own] / (2 * pi * dist[!own]) * cellArea
  if (any(own)) prob[own] <- stats::pweibull(R, shape = shape, scale = scale)
  prob * landscape[fromCell]
}

ras <- terra::rast(terra::ext(0, 300000, 0, 300000), resolution = 500) # 600 x 600 cells
set.seed(1)
ras[] <- stats::rpois(terra::ncell(ras), 3)
xy <- terra::xyFromCell(ras, seq_len(terra::ncell(ras)))
windDir <- stats::runif(terra::ncell(ras), 0, 360)
windSpeed <- stats::runif(terra::ncell(ras), 0, 3)

res <- NULL
for (sz in list(c(2000, 10000), c(5000, 20000))) {
  from <- xy[sample(nrow(xy), sz[1]), ]
  to <- xy[sample(nrow(xy), sz[2]), ]
  for (md in c(NA_real_, 1e5)) {
    run <- function(cpp) {
      options(spades.distanceFromEachPointCpp = cpp)
      st <- system.time(out <- distanceFromEachPoint(
        from, to = to, landscape = ras, angles = FALSE, maxDistance = md, cumulativeFn = "+",
        distFn = mpbDistFn, xy = xy, windDir = windDir, windSpeed = windSpeed,
        advectionMag = 0.1, shape = 0.8, scale = 3000, cellArea = 500^2))
      list(sec = st[["elapsed"]], out = out)
    }
    r <- run(FALSE); cc <- run(TRUE)
    res <- rbind(res, data.frame(from = sz[1], to = sz[2], maxDistance = md,
                                 R = r$sec, Cpp = cc$sec, speedup = round(r$sec / cc$sec, 1),
                                 identical = identical(r$out, cc$out)))
  }
}
options(spades.distanceFromEachPointCpp = NULL)
print(res, row.names = FALSE)
