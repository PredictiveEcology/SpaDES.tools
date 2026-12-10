test_that("spreadCpp wind: windCoef 0 is identical to no wind", {
  r <- terra::rast(terra::ext(0, 101, 0, 101), resolution = 1, vals = 0)
  set.seed(42)
  a <- spreadCpp(r, loci = 5101L, spreadProb = 0.23)
  set.seed(42)
  b <- spreadCpp(r, loci = 5101L, spreadProb = 0.23, windSpeed = 10, windDir = 270, windCoef = 0)
  expect_identical(a, b)
})

test_that("spreadCpp wind: event runs downwind", {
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

test_that("spreadCpp slope: event runs upslope", {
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

test_that("spreadCpp diagonalCorrection: off by default, makes events rounder", {
  r <- terra::rast(terra::ext(0, 101, 0, 101), resolution = 1, vals = 0)
  set.seed(5)
  a <- spreadCpp(r, loci = 5101L, spreadProb = 0.3, maxSize = 500)
  set.seed(5)
  b <- spreadCpp(r, loci = 5101L, spreadProb = 0.3, maxSize = 500, diagonalCorrection = FALSE)
  expect_identical(a, b)
  skip_on_cran()
  set.seed(6)
  off <- spreadShapeCheck(0.6, diagonalCorrection = FALSE, nEvents = 60, maxSize = 1500)
  on <- spreadShapeCheck(0.6, diagonalCorrection = TRUE, nEvents = 60, maxSize = 1500)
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

test_that("spreadCpp diagonalCorrection with minSizeTries: every event is one connected patch", {
  ## a try was rejected while it still had a delayed cell due, and that cell then spread for the restarted try
  r <- terra::rast(terra::ext(0, 101, 0, 101), resolution = 1, vals = 0)
  locus <- as.integer(terra::cellFromRowCol(r, 51, 51))
  connected <- function(o) {      # every cell 8-connected to the locus through the event's own cells?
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

test_that("spreadCpp bias is read at the active cell, per cell", {
  ## a bias that differs between cells: at the locus only, then everywhere but the locus. A bias read at the
  ## target cell, or one cell off, would give the second pattern for the first and the first for the second.
  r <- terra::rast(terra::ext(0, 21, 0, 21), resolution = 1, vals = 0)
  n <- terra::ncell(r)
  locus <- as.integer(terra::cellFromRowCol(r, 11, 11))
  nb <- c(N = -21L, S = 21L, E = 1L, W = -1L)
  rate <- function(bx, directions) {
    set.seed(21)
    hits <- vapply(1:1500, function(i) {
      o <- spreadCpp(r, loci = locus, spreadProb = 0.2, iterations = 1, biasX = bx, directions = directions)
      (locus + nb) %in% o$indices
    }, logical(4))
    setNames(rowMeans(hits), names(nb))
  }
  atLocus <- replace(numeric(n), locus, 1.5)
  for (directions in c(8L, 4L)) {
    a <- rate(atLocus, directions)
    expect_lt(abs(a[["E"]] - plogis(qlogis(0.2) + 1.5)), 0.05)
    expect_lt(abs(a[["W"]] - plogis(qlogis(0.2) - 1.5)), 0.03)
    expect_lt(max(abs(a[c("N", "S")] - 0.2)), 0.04)
    b <- rate(1.5 - atLocus, directions)            # bias everywhere except the active cell: none
    expect_lt(max(abs(b - 0.2)), 0.04)
  }
})

test_that("spreadCpp bias: infinite or non-numeric values are rejected", {
  r <- terra::rast(terra::ext(0, 11, 0, 11), resolution = 1, vals = 0)
  ## Inf * 0 is NaN: the neighbours at right angles to an infinite bias caught with probability 1
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, windSpeed = Inf, windCoef = 1), "finite")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, windCoef = Inf), "one finite number")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, windDir = c(-Inf, rep(0, 120)), windCoef = 1), "finite")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, biasX = Inf), "finite")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, biasY = c(rep(0, 120), -Inf)), "finite")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, windCoef = "a", windSpeed = 1), "one finite number")
  dem <- terra::rast(r, vals = c(Inf, seq_len(120)))
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, elevation = dem, slopeCoef = 1), "finite")
  ## NA still means no wind or no bias there
  expect_silent(spreadCpp(r, loci = 61L, spreadProb = 0.2, windSpeed = c(NA, rep(1, 120)), windCoef = 1))
})

test_that("spreadCpp slope: elevation must have the landscape's geometry", {
  r <- terra::rast(terra::ext(0, 11, 0, 11), resolution = 1, vals = 0)
  ## same number of cells, other resolution: the slope would be wrong
  dem2 <- terra::rast(terra::ext(0, 22, 0, 22), resolution = 2, vals = seq_len(121))
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, elevation = dem2, slopeCoef = 1), "elevation")
  dem3 <- terra::rast(terra::ext(0, 12, 0, 12), resolution = 1, vals = seq_len(144))
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, elevation = dem3, slopeCoef = 1), "elevation")
  expect_silent(spreadCpp(r, loci = 61L, spreadProb = 0.2, slopeCoef = 1,
                          elevation = terra::rast(r, vals = seq_len(121))))
})

test_that("spreadCpp diagonalCorrection with minSize persistence: a delayed cell spreads once", {
  ## locus L catches its diagonal D (p = 1) and reaches minSize 2; D's only reachable neighbour is T (p = 0.5).
  ## D must try T once. It also tried a second time when D had been delayed: P(T) was 0.5 + 0.41 * 0.25.
  r <- terra::rast(terra::ext(0, 11, 0, 11), resolution = 1, vals = 0)
  L <- as.integer(terra::cellFromRowCol(r, 6, 6))
  D <- as.integer(terra::cellFromRowCol(r, 5, 7))
  Tc <- as.integer(terra::cellFromRowCol(r, 5, 8))
  sp <- replace(numeric(terra::ncell(r)), c(D, Tc), c(1, 0.5))
  set.seed(31)
  reachedT <- vapply(1:2000, function(i) {
    Tc %in% spreadCpp(r, loci = L, spreadProb = sp, minSize = 2, minSizeTries = 0L,
                      diagonalCorrection = TRUE)$indices
  }, logical(1))
  expect_lt(abs(mean(reachedT) - 0.5), 0.035)
})

test_that("spreadCpp: an event under minSize with only upwind room to spread left stops, it does not run forever", {
  ## the bias pushes the upwind probability below anything unif_rand() returns; the event used never to
  ## catch, never count as stuck, and never stop
  r <- terra::rast(terra::ext(0, 50, 0, 50), resolution = 1, vals = 0)
  locus <- as.integer(terra::cellFromRowCol(r, 25, 50))     # the east edge, wind from the west
  set.seed(2)
  o <- spreadCpp(r, loci = locus, spreadProb = 0.23, minSize = 100, windSpeed = 50, windDir = 270,
                 windCoef = 0.8)
  expect_lt(nrow(o), 100)
  expect_true(all(terra::colFromCell(r, o$indices) == 50))  # only the edge column it could reach
})

test_that("spreadCpp bias: overflow, NA, type and square-cell checks", {
  r <- terra::rast(terra::ext(0, 11, 0, 11), resolution = 1, vals = 0)
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, windSpeed = 1e200, windCoef = 1e200), "not finite")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, biasX = "a"), "numeric")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, diagonalCorrection = 1), "TRUE or FALSE")
  expect_error(spreadCpp(r, loci = 61L, spreadProb = 0.2, diagonalCorrection = NA), "TRUE or FALSE")
  ## NA in biasX adds nothing, and keeps the wind there
  b <- SpaDES.tools:::.addBias(list(x = rep(10, 4), y = rep(0, 4)), c(NA, 0, 0, 0), 0, 4L)
  expect_equal(b$x, rep(10, 4))
  ## the neighbours' directions assume square cells
  r2 <- terra::rast(terra::ext(0, 11, 0, 22), resolution = c(1, 2), vals = 0)
  expect_error(spreadCpp(r2, loci = 61L, spreadProb = 0.2, biasX = 1), "square")
  expect_error(spreadCpp(r2, loci = 61L, spreadProb = 0.2, diagonalCorrection = TRUE), "square")
  expect_silent(spreadCpp(r2, loci = 61L, spreadProb = 0.2))
})

test_that("spreadShapeCheck: a clear error for an infinite maxSize or events that never spread", {
  expect_error(spreadShapeCheck(0.3, maxSize = Inf), "maxSize")
  expect_error(spreadShapeCheck(0, nEvents = 5, maxSize = 50), "spreadProb")
})
