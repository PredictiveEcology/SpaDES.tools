test_that("spreadCpp wind: windCoef 0 is identical to no wind", {
  r <- terra::rast(terra::ext(0, 101, 0, 101), resolution = 1, vals = 0)
  set.seed(42)
  a <- spreadCpp(r, loci = 5101L, spreadProb = 0.23)
  set.seed(42)
  b <- spreadCpp(r, loci = 5101L, spreadProb = 0.23, windSpeed = 10, windDir = 270, windCoef = 0)
  expect_identical(a, b)
})

test_that("spreadCpp wind: fire runs downwind", {
  r <- terra::rast(terra::ext(0, 201, 0, 201), resolution = 1, vals = 0)
  ctr <- as.integer(terra::cellFromRowCol(r, 101, 101))
  cen <- function(dir) {
    set.seed(1)
    xs <- vapply(1:30, function(i) {
      o <- spreadCpp(r, loci = ctr, spreadProb = 0.24, maxSize = 2000,
                     windSpeed = 20, windDir = dir, windCoef = 0.1)
      xy <- terra::xyFromCell(r, o$indices)
      colMeans(xy) - terra::xyFromCell(r, ctr)[1, ]
    }, numeric(2))
    rowMeans(xs)
  }
  fromWest <- cen(270)   # blows to the east
  expect_gt(fromWest[1], 5)
  expect_lt(abs(fromWest[2]), abs(fromWest[1]) / 3)
  fromNorth <- cen(0)    # blows to the south
  expect_lt(fromNorth[2], -5)
})

test_that("spreadCpp wind: per-cell rasters accepted, bad lengths rejected", {
  r <- terra::rast(terra::ext(0, 50, 0, 50), resolution = 1, vals = 0)
  ws <- terra::setValues(r, 5); wd <- terra::setValues(r, 90)
  expect_silent(spreadCpp(r, loci = 1275L, spreadProb = 0.2, windSpeed = ws, windDir = wd, windCoef = 0.2))
  expect_error(spreadCpp(r, loci = 1275L, spreadProb = 0.2, windSpeed = 1:3, windCoef = 0.2))
  expect_error(spreadCpp(r, loci = 1275L, spreadProb = 0.2, windCoef = NA))
})

test_that("spreadCpp bias: precomputed spreadBias() matches wind arguments", {
  r <- terra::rast(terra::ext(0, 101, 0, 101), resolution = 1, vals = 0)
  b <- spreadBias(r, windSpeed = 15, windDir = 45, windCoef = 0.08)
  set.seed(3)
  a <- spreadCpp(r, loci = 5101L, spreadProb = 0.23, windSpeed = 15, windDir = 45, windCoef = 0.08)
  set.seed(3)
  d <- spreadCpp(r, loci = 5101L, spreadProb = 0.23, biasX = b$x, biasY = b$y)
  expect_identical(a, d)
})

test_that("spreadCpp slope: fire runs upslope", {
  r <- terra::rast(terra::ext(0, 201, 0, 201), resolution = 1, vals = 0)
  dem <- terra::init(r, "x") * 0.5        # rises to the east, 50% slope
  ctr <- as.integer(terra::cellFromRowCol(r, 101, 101))
  set.seed(2)
  dx <- vapply(1:30, function(i) {
    o <- spreadCpp(r, loci = ctr, spreadProb = 0.24, maxSize = 2000,
                   elevation = dem, slopeCoef = 2)
    mean(terra::xFromCell(r, o$indices)) - terra::xFromCell(r, ctr)
  }, numeric(1))
  expect_gt(mean(dx), 5)
  expect_error(spreadCpp(r, loci = ctr, spreadProb = 0.2, slopeCoef = 1), "elevation")
})

test_that("spreadCpp diagonalCorrection: off by default, makes fires rounder", {
  r <- terra::rast(terra::ext(0, 101, 0, 101), resolution = 1, vals = 0)
  set.seed(5)
  a <- spreadCpp(r, loci = 5101L, spreadProb = 0.3, maxSize = 500)
  set.seed(5)
  b <- spreadCpp(r, loci = 5101L, spreadProb = 0.3, maxSize = 500, diagonalCorrection = FALSE)
  expect_identical(a, b)
  skip_on_cran()
  set.seed(6)
  off <- spreadShapeCheck(0.6, diagonalCorrection = FALSE, nFires = 60, maxSize = 1500)
  on <- spreadShapeCheck(0.6, diagonalCorrection = TRUE, nFires = 60, maxSize = 1500)
  expect_gt(off$ratio, 1)
  expect_lt(abs(on$ratio - 1), abs(off$ratio - 1))
})

test_that("spreadCpp wind with a link: the bias shifts the link's probability", {
  r <- terra::rast(terra::ext(0, 201, 0, 201), resolution = 1, vals = 0)
  ctr <- as.integer(terra::cellFromRowCol(r, 101, 101))
  lp <- rep(1, terra::ncell(r))                        # linear predictor; the link gives p of about 0.25
  pars <- c(pc = 0.26, gamma = 1.9, floor = 0.13, shape = 0.5)
  set.seed(7)
  a <- spreadCpp(r, loci = ctr, spreadProb = lp, link = "powerLaw", linkPars = pars, maxSize = 2000)
  set.seed(7)
  b <- spreadCpp(r, loci = ctr, spreadProb = lp, link = "powerLaw", linkPars = pars, maxSize = 2000,
                 windSpeed = 20, windDir = 270, windCoef = 0)
  expect_identical(a, b)
  set.seed(8)
  dx <- vapply(1:30, function(i) {
    o <- spreadCpp(r, loci = ctr, spreadProb = lp, link = "powerLaw", linkPars = pars, maxSize = 2000,
                   windSpeed = 20, windDir = 270, windCoef = 0.1)   # blows to the east
    mean(terra::xFromCell(r, o$indices)) - terra::xFromCell(r, ctr)
  }, numeric(1))
  expect_gt(mean(dx), 5)
})

test_that("spreadCpp diagonalCorrection with minSizeTries: every fire is one connected patch", {
  ## a try was rejected while it still had a delayed cell due, and that cell then spread for the restarted try
  r <- terra::rast(terra::ext(0, 101, 0, 101), resolution = 1, vals = 0)
  locus <- as.integer(terra::cellFromRowCol(r, 51, 51))
  connected <- function(o) {      # every cell 8-connected to the locus through the fire's own cells?
    rc <- terra::rowColFromCell(r, o$indices)
    key <- rc[, 1] * 1000 + rc[, 2]
    seen <- o$indices == locus
    front <- key[seen]
    while (length(front)) {
      nb <- unique(as.vector(outer(front, c(-1001, -1000, -999, -1, 1, 999, 1000, 1001), "+")))
      new <- !seen & key %in% nb
      seen[new] <- TRUE
      front <- key[new]
    }
    all(seen)
  }
  set.seed(11)
  ok <- vapply(1:300, function(i) {
    connected(spreadCpp(r, loci = locus, spreadProb = 0.12, minSize = 15, minSizeTries = 10000L,
                        maxSize = 60, diagonalCorrection = TRUE))
  }, logical(1))
  expect_true(all(ok))
})
