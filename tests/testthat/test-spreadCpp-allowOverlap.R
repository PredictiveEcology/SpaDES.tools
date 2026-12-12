## spreadCpp(allowOverlap = TRUE): events do not interact. Each spreads as if it were the only
## one, so its rules are checked against single-event spreads and against the R algorithms.

mkRasOv <- function(side = 40L) {
  terra::rast(terra::ext(0, side, 0, side), resolution = 1, vals = 0)
}

## the cells within `n` steps of `cell`: Chebyshev distance for 8 directions, Manhattan for 4
nStepCells <- function(ras, cell, n, directions = 8L) {
  rc <- terra::rowColFromCell(ras, cell)
  all <- seq_len(terra::ncell(ras))
  rcs <- terra::rowColFromCell(ras, all)
  dr <- abs(rcs[, 1] - rc[1])
  dc <- abs(rcs[, 2] - rc[2])
  d <- if (directions == 8L) pmax(dr, dc) else dr + dc
  all[d <= n]
}

## (event's starting cell, cell) pairs, sorted, from any of the three output shapes
pairsOf <- function(x) {
  x <- data.table::as.data.table(x)
  if ("initialPixels" %in% names(x)) x <- x[, list(initialLocus = initialPixels, indices = pixels)]
  x <- unique(x[, list(initialLocus = as.integer(initialLocus), indices = as.integer(indices))])
  x[order(initialLocus, indices)]
}

test_that("allowOverlap: no event reaches a cell twice, and events share cells", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOv(40L)
  loci <- withr::with_seed(1, sample.int(terra::ncell(ras), 30L))
  shared <- 0L
  for (s in 1:10) {
    out <- withr::with_seed(s, spreadCpp(ras, loci = loci, spreadProb = 0.4, allowOverlap = TRUE))
    expect_identical(anyDuplicated(out[, list(id, indices)]), 0L)
    expect_identical(names(out), c("id", "initialLocus", "indices", "active"))
    expect_identical(data.table::key(out), "id")
    shared <- shared + sum(duplicated(out$indices))
  }
  expect_gt(shared, 0L)
  ## two events at the same cell both spread
  out <- withr::with_seed(1, spreadCpp(ras, loci = c(820L, 820L), spreadProb = 1, iterations = 2,
                                       allowOverlap = TRUE))
  expect_identical(out[, .N, by = "id"]$N, c(25L, 25L))
})

test_that("allowOverlap: one event reaches the same cells as without it, for the same seed", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOv(40L)
  args <- list(
    list(spreadProb = 0.3),
    list(spreadProb = 0.3, maxSize = 50, iterations = 4),
    list(spreadProb = 0.15, minSize = 20, maxSize = 60),
    list(spreadProb = 0.15, minSize = 20, minSizeTries = 0L, jumpTries = 5L),
    list(spreadProb = 0.25, persistence = 0.3, spreadProbLater = 0.2),
    list(spreadProb = 0.3, biasX = 0.8, biasY = -0.3, diagonalCorrection = TRUE),
    list(spreadProb = 0.3, stopCells = c(780L, 860L, 900L), stopEvent = c(1L, 1L, 1L), stopAt = 2L)
  )
  for (i in seq_along(args)) {
    a <- c(list(ras, loci = 820L), args[[i]])
    off <- withr::with_seed(i, suppressWarnings(do.call(spreadCpp, a)))
    on <- withr::with_seed(i, suppressWarnings(do.call(spreadCpp, c(a, allowOverlap = TRUE))))
    data.table::setattr(on, "spreadCppState", NULL)  # carries the events of its active cells too
    data.table::setattr(off, "spreadCppState", NULL)
    expect_identical(on, off, info = as.character(i))
  }
})

test_that("allowOverlap: each event spreads as if it were the only one", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOv(40L)
  loci <- c(820L, 830L, 825L, 1210L)
  caps <- c(80, 40, 120, 60)
  mins <- c(10, 5, 10, 20)
  sp <- withr::with_seed(9, stats::runif(terra::ncell(ras), 0, 0.5))
  args <- list(spreadProb = sp, maxSize = caps, minSize = mins, jumpTries = 3L, persistence = 0.2,
               biasX = 0.5, diagonalCorrection = TRUE,
               stopCells = c(700L, 701L, 702L, 740L), stopEvent = c(2L, 2L, 3L, 3L), stopAt = 1L)
  for (s in 1:5) {
    all <- withr::with_seed(s, suppressWarnings(do.call(spreadCpp, c(list(ras, loci = loci, allowOverlap = TRUE), args))))
    ## the same draws, one event per call, in order
    withr::local_seed(s)
    one <- lapply(seq_along(loci), function(i) {
      stops <- args$stopEvent == i
      a <- list(ras, loci = loci[i], spreadProb = sp, maxSize = caps[i], minSize = mins[i],
                jumpTries = 3L, persistence = 0.2, biasX = 0.5, diagonalCorrection = TRUE)
      if (any(stops)) a <- c(a, list(stopCells = args$stopCells[stops], stopEvent = rep(1L, sum(stops)), stopAt = 1L))
      o <- suppressWarnings(do.call(spreadCpp, a))
      o[, id := i]
    })
    one <- data.table::rbindlist(one)
    expect_identical(all$indices, one$indices, info = s)
    expect_identical(all$id, one$id, info = s)
    expect_true(all(all[, .N, by = "id"]$N <= caps))
  }
})

test_that("allowOverlap: with spreadProb 1, each event reaches exactly its n-step neighbourhood, as spread() and spread2()", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = FALSE)
  ras <- mkRasOv(30L)
  loci <- c(31L, 465L, 470L, 900L, 466L)        # a corner, close neighbours, the last row
  for (dirs in c(4L, 8L)) {
    for (n in 1:4) {
      cpp <- spreadCpp(ras, loci = loci, spreadProb = 1, iterations = n, directions = dirs,
                       allowOverlap = TRUE)
      expected <- data.table::rbindlist(lapply(loci, function(l)
        data.table::data.table(initialLocus = l, indices = nStepCells(ras, l, n, dirs))))
      expect_identical(pairsOf(cpp), pairsOf(expected), info = paste(dirs, n))
      ## the R algorithms
      sp <- spread(ras, loci = loci, spreadProb = 1, iterations = n, directions = dirs,
                   allowOverlap = TRUE, returnIndices = TRUE)
      expect_identical(pairsOf(cpp), pairsOf(sp), info = paste("spread", dirs, n))
      sp2 <- spread2(ras, start = loci, spreadProb = 1, iterations = n, directions = dirs,
                     allowOverlap = TRUE, asRaster = FALSE)
      expect_identical(pairsOf(cpp), pairsOf(sp2), info = paste("spread2", dirs, n))
      ## the cells that would spread next are the outer ring
      ring <- cpp[active == TRUE, list(initialLocus, indices)]
      inner <- data.table::rbindlist(lapply(loci, function(l)
        data.table::data.table(initialLocus = l, indices = nStepCells(ras, l, n - 1L, dirs))))
      expect_identical(pairsOf(ring), pairsOf(expected[!inner, on = c("initialLocus", "indices")]))
    }
  }
  ## with barriers: spreadProb 0 and NA cells are never reached, and only reachable paths count
  sp <- withr::with_seed(2, sample(c(0, 1, 1, 1, NA), terra::ncell(ras), replace = TRUE))
  sp[loci] <- 1
  cpp <- spreadCpp(ras, loci = loci, spreadProb = sp, iterations = 5, allowOverlap = TRUE)
  spR <- spread(ras, loci = loci, spreadProb = sp, iterations = 5, allowOverlap = TRUE,
                returnIndices = TRUE)
  sp2 <- spread2(ras, start = loci, spreadProb = sp, iterations = 5, allowOverlap = TRUE,
                 asRaster = FALSE)
  expect_identical(pairsOf(cpp), pairsOf(spR))
  expect_identical(pairsOf(cpp), pairsOf(sp2))
})

test_that("allowOverlap: event sizes agree with spread()'s for spreadProb below 1", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = FALSE)
  ras <- mkRasOv(40L)
  loci <- c(820L, 824L, 1220L)                 # close enough to overlap
  reps <- 150
  sizes <- function(f) unlist(lapply(seq_len(reps), function(s) withr::with_seed(s, f())[, .N, by = "id"]$N))
  cpp <- sizes(function() spreadCpp(ras, loci = loci, spreadProb = 0.22, allowOverlap = TRUE))
  r <- sizes(function() spread(ras, loci = loci, spreadProb = 0.22, allowOverlap = TRUE,
                               returnIndices = TRUE))
  ## seeded, so the result is fixed; the tolerance is about 3 standard errors
  expect_lt(abs(mean(cpp) - mean(r)), 3 * sqrt(stats::var(cpp) / length(cpp) + stats::var(r) / length(r)))
  expect_gt(suppressWarnings(stats::ks.test(cpp, r))$p.value, 0.01)
})

test_that("allowOverlap: a spread continues from its output", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOv(40L)
  loci <- c(820L, 824L)
  ## deterministic: two steps of 2 generations are one call of 4
  one <- spreadCpp(ras, loci = loci, spreadProb = 1, iterations = 4, allowOverlap = TRUE)
  step <- spreadCpp(ras, loci = loci, spreadProb = 1, iterations = 2, allowOverlap = TRUE)
  expect_false(is.null(attr(step, "spreadCppState")$activeEvent))
  step <- spreadCpp(ras, spreadState = step, spreadProb = 1, iterations = 2, allowOverlap = TRUE)
  expect_identical(pairsOf(step), pairsOf(one))
  expect_identical(pairsOf(step[active == TRUE]), pairsOf(one[active == TRUE]))
  ## without the state attribute too (data.table operations drop it)
  step <- spreadCpp(ras, loci = loci, spreadProb = 1, iterations = 2, allowOverlap = TRUE)
  step <- spreadCpp(ras, spreadState = step[seq_len(nrow(step))], spreadProb = 1, iterations = 2,
                    allowOverlap = TRUE)
  expect_identical(pairsOf(step), pairsOf(one))
  ## a single event, stepwise and in one call, reaches the same cells for the same seed
  one <- withr::with_seed(3, spreadCpp(ras, loci = 820L, spreadProb = 0.3, maxSize = 200,
                                       allowOverlap = TRUE))
  withr::local_seed(3)
  step <- spreadCpp(ras, loci = 820L, spreadProb = 0.3, maxSize = 200, iterations = 2,
                    allowOverlap = TRUE)
  while (any(step$active))
    step <- spreadCpp(ras, spreadState = step, spreadProb = 0.3, maxSize = 200, iterations = 2,
                      allowOverlap = TRUE)
  expect_identical(sort(step$indices), sort(one$indices))
  ## overlapping events cannot continue without overlap
  expect_error(spreadCpp(ras, spreadState = spreadCpp(ras, loci = loci, spreadProb = 1, iterations = 2,
                                                      allowOverlap = TRUE),
                         spreadProb = 1),
               "allowOverlap = TRUE")
})

test_that("allowOverlap: the link's starting cells have probability 1 for every event", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOv(30L)
  loci <- c(400L, 403L, 700L)
  pars <- c(pc = 0.6, gamma = 1, floor = 0.1, shape = 1.5)
  lp <- withr::with_seed(1, stats::rnorm(terra::ncell(ras)))
  p <- linkProbCpp(1L, lp, pars)
  p[loci] <- 1
  for (s in 1:5) {
    a <- withr::with_seed(s, spreadCpp(ras, loci = loci, spreadProb = lp, link = "powerLaw",
                                       linkPars = pars, allowOverlap = TRUE))
    b <- withr::with_seed(s, spreadCpp(ras, loci = loci, spreadProb = p, allowOverlap = TRUE))
    expect_identical(a, b)
  }
})

test_that("allowOverlap must be TRUE or FALSE", {
  testInit(c("terra", "data.table"))
  ras <- mkRasOv(10L)
  for (bad in list(NA, 1, "yes", c(TRUE, FALSE)))
    expect_error(spreadCpp(ras, loci = 45L, spreadProb = 0.2, allowOverlap = bad),
                 "`allowOverlap` must be TRUE or FALSE")
})
