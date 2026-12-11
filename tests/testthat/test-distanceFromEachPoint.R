test_that("distanceFromEachPoint returns every from-to pair, not the nearest", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 1)
  set.seed(2)
  n <- 3L
  coords <- cbind(x = round(stats::runif(n, 0, 20)) + 0.5,
                  y = round(stats::runif(n, 0, 20)) + 0.5)

  out <- distanceFromEachPoint(coords, landscape = ras)

  expect_true(is.matrix(out))
  expect_identical(colnames(out), c("x", "y", "dists"))
  ## this is the documented difference from terra::distance(): every pair,
  ## rather than the minimum over the set of points
  expect_identical(nrow(out), as.integer(n * terra::ncell(ras)))
  expect_true(all(out[, "dists"] >= 0))

  ## each from-point is at distance 0 from its own cell
  expect_equal(sum(out[, "dists"] == 0), n)

  ## distances agree with plain Euclidean geometry
  first <- out[1, ]
  expect_equal(unname(first["dists"]),
               unname(sqrt((first["x"] - coords[1, "x"]) ^ 2 +
                             (first["y"] - coords[1, "y"]) ^ 2)))
})

test_that("distanceFromEachPoint returns angles when asked", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 1)
  coords <- cbind(x = 10.5, y = 10.5)

  out <- distanceFromEachPoint(coords, landscape = ras, angles = TRUE)
  expect_identical(colnames(out), c("x", "y", "dists", "angles"))
  expect_true(all(is.finite(out[, "angles"])))

  ## the direction from `from` to `to`: zero at north, increasing clockwise, as directionFromEachPoint()
  at <- function(dx, dy) {
    i <- which(abs(out[, "x"] - (10.5 + dx)) < 1e-9 &
                 abs(out[, "y"] - (10.5 + dy)) < 1e-9)
    unname(out[i, "angles"])
  }
  expect_equal(at(0, 1), 0)           # north
  expect_equal(at(1, 0), pi / 2)      # east
  expect_equal(at(0, -1), pi)         # south
  expect_equal(at(-1, 0), -pi / 2)    # west
})

test_that("distanceFromEachPoint angles match directionFromEachPoint, with and without maxDistance", {
  ## from 2.0.8 to 2.2.0 they did not: north and south were swapped without maxDistance, and every
  ## angle was turned 180 degrees with it
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 1)
  set.seed(7)
  xy <- cbind(x = round(stats::runif(4, 0, 20)) + 0.5, y = round(stats::runif(4, 0, 20)) + 0.5)
  dirs <- directionFromEachPoint(xy, landscape = ras)
  key <- function(m) paste(m[, "x"], m[, "y"])
  for (cpp in c(TRUE, FALSE)) {
    for (md in c(NA_real_, 6)) {
      out <- withr::with_options(list(spades.distanceFromEachPointCpp = cpp),
                                 distanceFromEachPoint(xy, landscape = ras, angles = TRUE, maxDistance = md))
      ## both return every pair, one `from` point after the other, in cell order
      d <- if (is.na(md)) dirs else dirs[sqrt((dirs[, "x"] - rep(xy[, "x"], each = terra::ncell(ras)))^2 +
                                                (dirs[, "y"] - rep(xy[, "y"], each = terra::ncell(ras)))^2) <= md, ]
      expect_equal(unname(out[, "angles"]), unname(d[, "angles"]), info = paste(cpp, md))
    }
  }
})

test_that("maxDistance trims the returned surface", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 1)
  set.seed(2)
  coords <- cbind(x = round(stats::runif(3, 0, 20)) + 0.5,
                  y = round(stats::runif(3, 0, 20)) + 0.5)

  full <- distanceFromEachPoint(coords, landscape = ras)
  trimmed <- distanceFromEachPoint(coords, landscape = ras, maxDistance = 5)

  expect_lt(nrow(trimmed), nrow(full))
  expect_lte(max(trimmed[, "dists"]), 5)
  ## nothing within the radius was dropped
  expect_identical(nrow(trimmed), sum(full[, "dists"] <= 5))
})

test_that("cumulativeFn accumulates across from-points into one surface", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 1)
  set.seed(2)
  coords <- cbind(x = round(stats::runif(3, 0, 20)) + 0.5,
                  y = round(stats::runif(3, 0, 20)) + 0.5)

  cum <- distanceFromEachPoint(coords, landscape = ras, cumulativeFn = `+`)

  ## one row per cell rather than one per from-to pair
  expect_identical(nrow(cum), as.integer(terra::ncell(ras)))
  expect_true(all(c("x", "y") %in% colnames(cum)))
})

test_that("directionFromEachPoint gives all pairs, or matched pairs by id", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 20, 0, 20), resolution = 1)
  set.seed(2)
  n <- 3L
  coords <- cbind(x = round(stats::runif(n, 0, 20)) + 0.5,
                  y = round(stats::runif(n, 0, 20)) + 0.5)

  ## all pairs
  allPairs <- directionFromEachPoint(coords, landscape = ras)
  expect_true(all(c("x", "y", "angles", "id") %in% colnames(allPairs)))
  expect_identical(nrow(allPairs), as.integer(n * terra::ncell(ras)))
  expect_true(all(is.finite(allPairs[, "angles"])))

  ## an "id" column on both sides matches them up one-for-one instead of
  ## taking the cross product
  from2 <- cbind(x = c(10.5, 10.5, 10.5), y = c(10.5, 10.5, 10.5), id = 1:3)
  to2 <- cbind(x = c(10.5, 11.5, 10.5), y = c(9.5, 10.5, 11.5), id = 1:3)
  matched <- directionFromEachPoint(from = from2, to = to2)

  expect_identical(nrow(matched), 3L)
  expect_true("angles" %in% colnames(matched))
  ## south, east, north -- zero at NORTH here, the opposite of
  ## distanceFromEachPoint(angles = TRUE) above. See the note there.
  expect_equal(unname(matched[, "angles"]), c(pi, pi / 2, 0), tolerance = 1e-8)

  ## and the all-pairs path uses the same convention as the matched one
  focalOnly <- directionFromEachPoint(cbind(x = 10.5, y = 10.5), landscape = ras)
  north <- focalOnly[abs(focalOnly[, "x"] - 10.5) < 1e-9 &
                       abs(focalOnly[, "y"] - 11.5) < 1e-9, "angles"]
  expect_equal(unname(north), 0, tolerance = 1e-8)
})

## The C++ path (the default) and the R path, options(spades.distanceFromEachPointCpp = FALSE),
## must give identical results.
dfepBothPaths <- function(...) {
  newOut <- withr::with_options(list(spades.distanceFromEachPointCpp = TRUE),
                                distanceFromEachPoint(...))
  oldOut <- withr::with_options(list(spades.distanceFromEachPointCpp = FALSE),
                                distanceFromEachPoint(...))
  list(new = newOut, old = oldOut)
}

test_that("distanceFromEachPoint C++ and R paths agree, without cumulativeFn", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 30, 0, 20), resolution = 1)
  set.seed(3)
  n <- 6L
  xy <- cbind(x = round(stats::runif(n, 0, 30)) + 0.5,
              y = round(stats::runif(n, 0, 20)) + 0.5)
  froms <- list(
    plain = xy,
    other = cbind(xy, a = seq_len(n) * 10),
    id = cbind(xy, id = seq_len(n)),
    twoOther = cbind(xy, a = seq_len(n), b = seq_len(n) + 100),
    one = xy[1, , drop = FALSE],
    oneOther = cbind(xy, a = seq_len(n))[1, , drop = FALSE],
    none = xy[0, , drop = FALSE]
  )
  to <- terra::xyFromCell(ras, seq_len(terra::ncell(ras)))
  for (nm in names(froms)) {
    for (ang in list(NA_real_, TRUE, FALSE)) {
      for (md in c(NA_real_, 0, 1, 4.5, 100)) {
        both <- suppressWarnings(dfepBothPaths(froms[[nm]], landscape = ras, angles = ang,
                                               maxDistance = md))
        expect_identical(both$new, both$old, info = paste(nm, ang, md))
        both <- suppressWarnings(dfepBothPaths(froms[[nm]], to = to[seq(1, 600, by = 7), ],
                                               angles = ang, maxDistance = md))
        expect_identical(both$new, both$old, info = paste("to", nm, ang, md))
        both <- suppressWarnings(dfepBothPaths(froms[[nm]], to = to[5, , drop = FALSE],
                                               angles = ang, maxDistance = md))
        expect_identical(both$new, both$old, info = paste("oneTo", nm, ang, md))
      }
    }
  }

  ## integer coordinates
  fromInt <- matrix(as.integer(xy * 2), ncol = 2, dimnames = list(NULL, c("x", "y")))
  toInt <- matrix(as.integer(to * 2), ncol = 2, dimnames = list(NULL, c("x", "y")))
  for (md in c(NA_real_, 7)) {
    both <- dfepBothPaths(fromInt, to = toInt, angles = TRUE, maxDistance = md)
    expect_identical(both$new, both$old)
  }

  ## a from point with nothing within maxDistance
  far <- rbind(xy, c(x = 1000, y = 1000))
  both <- dfepBothPaths(far, landscape = ras, angles = TRUE, maxDistance = 3)
  expect_identical(both$new, both$old)
})

test_that("distanceFromEachPoint C++ and R paths agree, with cumulativeFn and distFn", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 30, 0, 20), resolution = 1)
  ras[] <- seq_len(terra::ncell(ras)) / 10
  set.seed(4)
  n <- 8L
  xy <- cbind(x = round(stats::runif(n, 0, 30)) + 0.5,
              y = round(stats::runif(n, 0, 20)) + 0.5)
  to <- terra::xyFromCell(ras, sample(terra::ncell(ras), 300))
  windDir <- stats::runif(terra::ncell(ras), 0, 360)

  distFns <- list(
    default = function(dist) 1 / (1 + dist),
    weibull = function(dist, shape, scale) stats::dweibull(dist, shape = shape, scale = scale),
    allArgs = function(dist, angle, landscape, fromCell, toCells, windDir, shape, scale) {
      stats::dweibull(dist, shape = shape, scale = scale) * landscape[fromCell] *
        (1 + cos(angle - windDir[fromCell] * pi / 180)) + toCells / 1e4
    },
    noDist = function(fromCell, toCells) fromCell / (1 + toCells)
  )
  extra <- list(default = list(), weibull = list(shape = 1.5, scale = 4),
                allArgs = list(windDir = windDir, shape = 1.5, scale = 4),
                noDist = list())
  for (fn in names(distFns)) {
    for (ang in if (fn == "allArgs") list(TRUE) else list(NA_real_, TRUE)) {
      for (md in c(NA_real_, 1, 5.5)) {
        for (cf in list("+", `+`)) {
          args <- c(list(from = xy, to = to, landscape = ras, angles = ang, maxDistance = md,
                         cumulativeFn = cf, distFn = distFns[[fn]]), extra[[fn]])
          both <- do.call(dfepBothPaths, args)
          expect_identical(both$new, both$old, info = paste(fn, ang, md))
        }
      }
    }
  }

  ## all cells as `to`; a first from point with nothing within reach
  far <- rbind(c(x = 1000, y = 1000), xy)
  for (md in c(NA_real_, 3)) {
    both <- dfepBothPaths(far, landscape = ras, angles = TRUE, maxDistance = md,
                          cumulativeFn = "+", distFn = distFns$allArgs,
                          windDir = windDir, shape = 2, scale = 3)
    expect_identical(both$new, both$old)
  }
})

test_that("distanceFromEachPoint C++ and R paths agree on a cluster", {
  testInit("terra")
  skip_on_cran()
  skip_on_os("windows")

  ras <- terra::rast(terra::ext(0, 30, 0, 20), resolution = 1)
  set.seed(5)
  xy <- cbind(x = round(stats::runif(9, 0, 30)) + 0.5,
              y = round(stats::runif(9, 0, 20)) + 0.5)
  distFn <- function(dist, shape, scale) stats::dweibull(dist, shape = shape, scale = scale)
  for (md in c(NA_real_, 4)) {
    both <- dfepBothPaths(xy, landscape = ras, angles = TRUE, maxDistance = md,
                          cumulativeFn = "+", distFn = distFn, cl = 2,
                          shape = 1.5, scale = 4)
    expect_identical(both$new, both$old)
    single <- distanceFromEachPoint(xy, landscape = ras, angles = TRUE, maxDistance = md,
                                    cumulativeFn = "+", distFn = distFn, shape = 1.5, scale = 4)
    expect_equal(unname(both$new), unname(single), tolerance = 1e-12)
  }
})

## The distFn of the mountain pine beetle module mpbRedTopSpread: a Weibull kernel whose target is moved
## against the wind, scaled to each cell's share of the source's dispersers, times the source's abundance.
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

test_that("distanceFromEachPoint C++ and R paths agree with the mpbRedTopSpread distFn", {
  testInit("terra")

  ras <- terra::rast(terra::ext(0, 20000, 0, 15000), resolution = 500)
  set.seed(6)
  ras[] <- stats::rpois(terra::ncell(ras), 3)
  xy <- terra::xyFromCell(ras, seq_len(terra::ncell(ras)))
  from <- xy[sample(terra::ncell(ras), 60), ]
  to <- xy[sample(terra::ncell(ras), 900), ]
  windDir <- stats::runif(terra::ncell(ras), 0, 360)
  windSpeed <- stats::runif(terra::ncell(ras), 0, 3)
  for (adv in c(0, 0.1)) {
    for (md in c(NA_real_, 5000)) {
      both <- dfepBothPaths(from, to = to, landscape = ras, angles = FALSE, maxDistance = md,
                            cumulativeFn = "+", distFn = mpbDistFn, xy = xy, windDir = windDir,
                            windSpeed = windSpeed, advectionMag = adv, shape = 0.8, scale = 3000,
                            cellArea = 500^2)
      expect_identical(both$new, both$old, info = paste(adv, md))
    }
  }
})
