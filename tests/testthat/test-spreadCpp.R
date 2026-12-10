## spreadCpp() is not bit-compatible with spread() by design, so these tests check
## the RULES it promises, plus the invariants that must hold for every run.

mkRas <- function(side = 100L) {
  terra::rast(terra::ext(0, side, 0, side), resolution = 1, vals = 0)
}

test_that("spreadCpp returns spread()'s returnIndices shape", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(60L)

  withr::local_seed(1)
  out <- spreadCpp(ras, loci = c(1000L, 2000L), spreadProb = 0.2)

  expect_s3_class(out, "data.table")
  expect_identical(names(out), c("id", "initialLocus", "indices", "active"))
  expect_identical(data.table::key(out), "id")
  expect_type(out$id, "integer")
  expect_type(out$initialLocus, "integer")
  expect_type(out$indices, "integer")
  expect_false(any(out$active))
  ## initialLocus is the starting cell of that row's event
  expect_identical(unique(out$initialLocus[out$id == 1L]), 1000L)
  expect_identical(unique(out$initialLocus[out$id == 2L]), 2000L)
})

test_that("a cell is spread to at most once, and never re-spread", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(80L)
  ## many ignitions and a high probability, so events collide constantly
  withr::local_seed(2)
  loci <- sample.int(terra::ncell(ras), 60L)
  for (s in 1:10) {
    withr::with_seed(s, {
      out <- spreadCpp(ras, loci = loci, spreadProb = 0.5)
    })
    expect_identical(anyDuplicated(out$indices), 0L)
  }
})

test_that("no event exceeds its own maxSize, and each is capped independently", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(120L)
  caps <- c(5, 25, 100, 1)
  withr::local_seed(3)
  loci <- c(2000L, 4000L, 8000L, 12000L)
  for (s in 1:10) {
    withr::with_seed(s, {
      out <- spreadCpp(ras, loci = loci, spreadProb = 0.9, maxSize = caps)
    })
    sizes <- out[, .N, by = "id"]
    expect_true(all(sizes$N <= caps[sizes$id]))
    ## spreadProb 0.9 on an open landscape: every event should reach its cap
    expect_identical(sort(sizes$N), sort(as.integer(caps)))
  }
})

test_that("spreadProb bounds the spread: 0 reaches only ignitions, 1 fills the landscape", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(40L)

  withr::local_seed(4)
  none <- spreadCpp(ras, loci = c(100L, 700L), spreadProb = 0)
  expect_identical(nrow(none), 2L)
  expect_setequal(none$indices, c(100L, 700L))

  all <- spreadCpp(ras, loci = 800L, spreadProb = 1)
  expect_identical(nrow(all), as.integer(terra::ncell(ras)))
  expect_identical(anyDuplicated(all$indices), 0L)
})

test_that("NA spreadProb cells are unreachable, so they fence an event in", {
  testInit(c("terra", "data.table", "withr"))
  side <- 21L
  ras <- mkRas(side)
  n <- terra::ncell(ras)
  P <- rep(1, n)
  ## a ring of NA around the middle 5x5 block boxes the ignition in
  inBlock <- function(r, c) r >= 9 & r <= 13 & c >= 9 & c <= 13
  rows <- rep(1:side, each = side); cols <- rep(1:side, times = side)
  P[!inBlock(rows, cols)] <- NA_real_
  centre <- (11L - 1L) * side + 11L

  withr::local_seed(5)
  out <- spreadCpp(ras, loci = centre, spreadProb = P)
  expect_identical(nrow(out), 25L)            # exactly the 5x5 block
  expect_true(all(!is.na(P[out$indices])))
})

test_that("spread is outward: growth is contiguous from the ignition", {
  testInit(c("terra", "data.table", "withr"))
  side <- 41L
  ras <- mkRas(side)
  centre <- (21L - 1L) * side + 21L

  withr::local_seed(6)
  out <- spreadCpp(ras, loci = centre, spreadProb = 1, maxSize = 200)
  expect_identical(nrow(out), 200L)

  ## With spreadProb 1 and 8 directions, generation g reaches exactly the cells
  ## at Chebyshev distance g, so after g generations the reached area is the solid
  ## (2g+1)^2 block. 6 generations give 169 cells and 7 would give 225, so a
  ## maxSize of 200 must contain the whole distance-6 block and nothing beyond
  ## distance 7. That fails if spread jumps a ring, skips a diagonal, or spreads
  ## from cells that are not the newest generation.
  rr <- (out$indices - 1L) %/% side
  cc <- (out$indices - 1L) %% side
  cheb <- pmax(abs(rr - 20L), abs(cc - 20L))
  expect_identical(sum(cheb <= 6L), 169L)     # the distance-6 block, complete
  expect_identical(max(cheb), 7L)             # and nothing further out
  expect_identical(sum(cheb == 7L), 31L)      # the 200 - 169 remainder
})

test_that("directions = 4 spreads only orthogonally", {
  testInit(c("terra", "data.table", "withr"))
  side <- 21L
  ras <- mkRas(side)
  centre <- (11L - 1L) * side + 11L

  withr::local_seed(7)
  out <- spreadCpp(ras, loci = centre, spreadProb = 1, maxSize = 5, directions = 4L)
  rr <- (out$indices - 1L) %/% side; cc <- (out$indices - 1L) %% side
  ## after one generation of 4-direction spread from the centre: the plus shape
  expect_identical(nrow(out), 5L)
  expect_true(all(abs(rr - 10L) + abs(cc - 10L) <= 1L))
})

test_that("spreadCpp does not wrap across the left/right edge", {
  testInit(c("terra", "data.table", "withr"))
  side <- 20L
  ras <- mkRas(side)
  ## ignite in column 1; with spreadProb 1 and one generation it must not reach
  ## column `side` of the row above/below
  leftEdge <- (10L - 1L) * side + 1L

  withr::local_seed(8)
  out <- spreadCpp(ras, loci = leftEdge, spreadProb = 1, maxSize = 6, directions = 8L)
  cc <- (out$indices - 1L) %% side + 1L
  expect_false(any(cc == side))
})

test_that("more ignitions of the same event and bad input are handled", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(30L)

  ## duplicate loci: the second cannot claim a cell the first already has
  withr::local_seed(9)
  out <- spreadCpp(ras, loci = c(400L, 400L), spreadProb = 0)
  expect_identical(nrow(out), 1L)

  expect_error(spreadCpp(ras, loci = 1L, spreadProb = c(0.1, 0.2)),
               "length 1 or terra::ncell", fixed = TRUE)
  expect_error(spreadCpp(ras, loci = c(1L, 2L), spreadProb = 0.1, maxSize = c(1, 2, 3)),
               "length 1 or length(loci)", fixed = TRUE)
  expect_error(spreadCpp(ras, loci = 1L, spreadProb = 0.1, directions = 6L),
               "must be 4 or 8")
  expect_error(spreadCpp(ras, loci = NA_integer_, spreadProb = 0.1),
               "must not contain NA")
  expect_error(spreadCpp(ras, loci = 0L, spreadProb = 0.1),
               "outside the landscape")
})

test_that("spread()'s unsupported arguments are rejected, not silently ignored", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(30L)
  ## The documented Limitations section promises an error for each of these. It
  ## comes from spreadCpp() having no `...`, so a typo or a carried-over argument
  ## cannot quietly change the model.
  unsupported <- list(
    allowOverlap = TRUE, returnDistances = TRUE, circle = TRUE,
    circleMaxRadius = 10, asymmetry = 2, asymmetryAngle = 90,
    neighProbs = c(0.7, 0.3), relativeSpreadProb = TRUE,
    stopRule = function(...) TRUE, stopRuleBehavior = "excludePixel",
    exactSizes = TRUE, mask = NULL, torus = TRUE,
    plot.it = TRUE, id = TRUE, returnIndices = 2L
  )
  for (nm in names(unsupported)) {
    args <- c(list(ras, loci = 400L, spreadProb = 0.2), unsupported[nm])
    expect_error(do.call(spreadCpp, args), "unused argument", info = nm)
  }
})

test_that("iterations caps the number of generations", {
  testInit(c("terra", "data.table", "withr"))
  side <- 51L
  ras <- mkRas(side)
  centre <- (26L - 1L) * side + 26L

  withr::local_seed(10)
  out <- spreadCpp(ras, loci = centre, spreadProb = 1, iterations = 3)
  ## 3 generations of 8-direction spread from one cell: a 7x7 block
  expect_identical(nrow(out), 49L)
})

test_that("catch probability is 1-(1-p)^k, checked against theory", {
  testInit(c("terra", "data.table", "withr"))
  skip_on_cran()
  ## The documented rule is one draw per (active cell, unreached neighbour) pair against the
  ## TARGET cell's probability, so a cell with k active neighbours catches with probability
  ## 1-(1-p)^k in a generation. Checked against the analytic value rather than against spread(),
  ## because two implementations of the same misunderstanding would agree with each other.
  ## Seeded, so this is deterministic rather than a flaky statistical test.
  side <- 31L
  ras <- mkRas(side)
  cellOf <- function(r, cc) (r - 1L) * side + cc
  NREP <- 1500L

  ## k = 1: the 8 neighbours of a lone ignition, one generation
  ## k = 2: the cell sandwiched between two ignitions two columns apart
  ## k = 3: the cell below three ignitions sitting side by side
  probes <- list(
    list(k = 1L, loci = cellOf(16L, 16L), target = NULL),
    list(k = 2L, loci = c(cellOf(16L, 15L), cellOf(16L, 17L)), target = cellOf(16L, 16L)),
    list(k = 3L, loci = c(cellOf(15L, 15L), cellOf(15L, 16L), cellOf(15L, 17L)),
         target = cellOf(16L, 16L))
  )

  withr::local_seed(20260921)
  for (p in c(0.1, 0.5)) {
    for (pr in probes) {
      hits <- replicate(NREP, {
        o <- spreadCpp(ras, loci = pr$loci, spreadProb = p, iterations = 1)
        if (is.null(pr$target)) nrow(o) - length(pr$loci) else as.integer(pr$target %in% o$indices)
      })
      n <- if (is.null(pr$target)) NREP * 8L else NREP
      obs <- sum(hits) / n
      expect <- 1 - (1 - p)^pr$k
      ## 4 binomial standard errors: wide enough never to fail by chance, tight enough that
      ## drawing once per cell instead of once per pair (which would give p, not 1-(1-p)^k)
      ## is caught at k = 2 and k = 3.
      tol <- 4 * sqrt(expect * (1 - expect) / n)
      expect_lt(abs(obs - expect), tol,
                label = sprintf("p=%.2f k=%d obs=%.4f expected=%.4f", p, pr$k, obs, expect))
    }
  }
})

test_that("spreadCpp agrees with spread() on how much is reached", {
  testInit(c("terra", "data.table", "withr"))
  skip_on_cran()
  ## Not bit-identical by design, so compare the distributions. A rule error
  ## (wrong neighbour count, double draws, a missed edge) moves these a long way.
  side <- 300L
  ras <- mkRas(side)
  n <- terra::ncell(ras)
  withr::local_seed(11)
  P <- rep(0.2, n)
  loci <- sample.int(n, 40L)

  reachR <- reachC <- numeric(25)
  for (s in 1:25) {
    withr::with_seed(s, {
      reachR[s] <- nrow(spread(ras, loci = loci, spreadProb = P, returnIndices = TRUE,
                              allowOverlap = FALSE, quick = TRUE))
    })
    withr::with_seed(s + 1000L, {
      reachC[s] <- nrow(spreadCpp(ras, loci = loci, spreadProb = P))
    })
  }
  ## generous, because these are heavy-tailed; a broken rule misses by much more
  expect_gt(stats::wilcox.test(reachR, reachC)$p.value, 0.01)
  expect_lt(abs(log2(median(reachC) / median(reachR))), 0.5)
})

## minSize: while an event is below minSize, all its cells stay active and draw again
## (persistence), so it reaches minSize in a patch shaped by spreadProb. Used by
## fireSense to start every escaped fire at the escape size.

test_that("minSize = 0 (the default) reproduces the draws exactly as before it existed", {
  testInit(c("terra", "data.table", "withr"))
  ras <- terra::rast(terra::ext(0, 30, 0, 30), resolution = 1, vals = 0)
  ## recorded with SpaDES.tools 2.1.3.9008 (development before minSize), set.seed(42)
  expected <- list(
    id = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L),
    indices = c(200L, 230L, 199L, 259L, 170L, 228L, 229L, 141L, 110L, 140L, 109L, 139L, 169L, 171L, 168L, 172L, 202L, 80L, 108L, 138L, 137L, 167L, 49L, 143L, 19L, 142L, 174L, 136L, 111L, 135L, 165L, 166L, 203L, 205L, 48L, 50L, 104L, 106L, 164L, 20L, 650L))
  for (ms in list(NULL, 0)) {
    withr::local_seed(42)
    out <- if (is.null(ms)) spreadCpp(ras, loci = c(200L, 650L), spreadProb = 0.25, maxSize = 40)
           else spreadCpp(ras, loci = c(200L, 650L), spreadProb = 0.25, maxSize = 40, minSize = ms)
    expect_identical(out$id, expected$id)
    expect_identical(out$indices, expected$indices)
  }
})

test_that("with low spreadProb an event still reaches minSize where spreadProb allows", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(50L)
  for (ms in c(9, 30)) {
    withr::with_seed(ms, out <- spreadCpp(ras, loci = 1275L, spreadProb = 0.05, minSizeTries = 0L, minSize = ms, maxSize = ms))
    expect_identical(nrow(out), as.integer(ms))
  }
  ## without minSize the same events mostly die small
  sizes <- vapply(1:40, function(s) withr::with_seed(s, nrow(spreadCpp(ras, loci = 1275L, spreadProb = 0.05))), 1L)
  expect_lt(median(sizes), 9)
})

test_that("the minSize patch is contiguous and follows high spreadProb", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(60L)
  cols <- terra::colFromCell(ras, seq_len(terra::ncell(ras)))
  sp <- ifelse(cols <= 30, 0.9, 0.1)             # left half 0.9, right half 0.1
  start <- terra::cellFromRowCol(ras, 30, 30)    # on the boundary, left side
  share <- vapply(1:30, function(s) {
    out <- withr::with_seed(s, spreadCpp(ras, loci = start, spreadProb = sp, minSizeTries = 0L, minSize = 30, maxSize = 30))
    r <- terra::rast(ras); r[] <- NA; r[out$indices] <- 1
    expect_identical(length(unique(stats::na.omit(terra::values(terra::patches(r, directions = 8))[, 1]))), 1L)
    mean(terra::colFromCell(ras, out$indices) <= 30)
  }, 1)
  expect_gt(mean(share), 0.8)
})

test_that("an event boxed in by NA or 0 stops below minSize", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(20L)
  patch <- c(210L, 211L, 212L, 231L)             # 4 connected reachable cells
  for (fill in c(NA_real_, 0)) {
    sp <- rep(fill, terra::ncell(ras)); sp[patch] <- 0.3
    out <- withr::with_seed(1, spreadCpp(ras, loci = 210L, spreadProb = sp, minSizeTries = 0L, minSize = 9))
    expect_setequal(out$indices, patch)          # it reaches all it can, then stops
  }
})

test_that("an event under minSize that catches nothing for 1000 generations stops, with a warning", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(20L)
  sp <- rep(1e-9, terra::ncell(ras))
  expect_warning(out <- withr::with_seed(1, spreadCpp(ras, loci = c(50L, 250L), spreadProb = sp,
                                                     minSizeTries = 0L, minSize = 9)),
                 "2 event\\(s\\) under `minSize` caught nothing for 1000 generations")
  expect_setequal(out$indices, c(50L, 250L))
  expect_false(any(out$active))
  ## the count carries over a continued spread: 500 + 499 generations go on, the 1000th stops
  args <- list(ras, spreadProb = sp, minSizeTries = 0L, minSize = 9)
  part <- withr::with_seed(1, do.call(spreadCpp, c(args, loci = 50L, iterations = 500)))
  part <- withr::with_seed(2, do.call(spreadCpp, c(args, list(spreadState = part), iterations = 499)))
  expect_true(all(part$active))
  expect_warning(done <- withr::with_seed(3, do.call(spreadCpp, c(args, list(spreadState = part), iterations = 1))),
                 "caught nothing")
  expect_false(any(done$active))
  ## jumpTries still get their chance before it stops
  isl <- rep(1e-9, terra::ncell(ras)); isl[c(205:215)] <- 1
  out <- withr::with_seed(4, suppressWarnings(spreadCpp(ras, loci = 50L, spreadProb = isl, minSizeTries = 0L,
                                                        minSize = 9, jumpTries = 50L, jumpMeanDist = 10)))
  expect_gt(nrow(out), 1L)
})

test_that("minSize is per event", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(80L)
  ms <- c(1, 9, 30)
  out <- withr::with_seed(5, spreadCpp(ras, loci = c(820L, 4020L, 5660L), spreadProb = 0.1,
                                       minSizeTries = 0L, minSize = ms, maxSize = ms))
  expect_identical(as.integer(out[, .N, by = "id"]$N), c(1L, 9L, 30L))
  ## and events keep spreading normally after reaching it
  out2 <- withr::with_seed(6, spreadCpp(ras, loci = 3240L, spreadProb = 1, minSizeTries = 0L, minSize = 9, maxSize = 200))
  expect_identical(nrow(out2), 200L)
})

test_that("minSize must not exceed maxSize, and is validated", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(40L)
  expect_error(spreadCpp(ras, loci = 820L, spreadProb = 0.2, minSizeTries = 0L, minSize = 10, maxSize = 9), "must not exceed")
  expect_error(spreadCpp(ras, loci = c(1L, 2L), spreadProb = 0.2, minSizeTries = 0L, minSize = c(1, 2, 3)), "length")
  expect_error(spreadCpp(ras, loci = 820L, spreadProb = 0.2, minSizeTries = 0L, minSize = -1), "0 or more")
})

## jumping: only for an event stuck under minSize (nothing reachable next to it)
islandLandscape <- function() {
  ras <- terra::rast(terra::ext(0, 30, 0, 30), resolution = 1, vals = 0)
  rc <- terra::rowColFromCell(ras, seq_len(terra::ncell(ras)))
  island <- rc[, 1] %in% 14:15 & rc[, 2] %in% 5:6          # 4 reachable cells
  big <- rc[, 2] >= 10                                      # 3-column gap (7:9) of unreachable
  sp <- ifelse(island | big, 0.5, NA_real_)
  list(ras = ras, sp = sp, start = terra::cellFromRowCol(ras, 14, 5), island = which(island))
}

test_that("jumpTries = 0 changes nothing", {
  testInit(c("terra", "data.table", "withr"))
  ras <- terra::rast(terra::ext(0, 30, 0, 30), resolution = 1, vals = 0)
  a <- withr::with_seed(42, spreadCpp(ras, loci = c(200L, 650L), spreadProb = 0.25, maxSize = 40))
  b <- withr::with_seed(42, spreadCpp(ras, loci = c(200L, 650L), spreadProb = 0.25, maxSize = 40,
                                      jumpTries = 0L))
  expect_identical(a, b)
  isl <- islandLandscape()
  c1 <- withr::with_seed(7, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, minSizeTries = 0L, minSize = 9))
  c2 <- withr::with_seed(7, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, minSizeTries = 0L, minSize = 9,
                                      jumpTries = 0L))
  expect_identical(c1, c2)
})

test_that("an event stuck on an island stops below minSize, and jumps off it with jumpTries", {
  testInit(c("terra", "data.table", "withr"))
  isl <- islandLandscape()
  no <- withr::with_seed(1, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, minSizeTries = 0L, minSize = 9))
  expect_setequal(no$indices, isl$island)                    # the whole island, then stuck
  reached <- vapply(1:30, function(s) {
    out <- withr::with_seed(s, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp,
                                         minSizeTries = 0L, minSize = 9, maxSize = 9, jumpTries = 20L, jumpMeanDist = 3))
    expect_false(anyNA(isl$sp[out$indices]))                # never onto unreachable cells
    nrow(out)
  }, 1L)
  ## 20 tries at a 3-cell mean distance get across the 3-column gap in most runs (23 of 30 here);
  ## a run whose tries all miss stops at the island, as documented
  expect_gte(mean(reached == 9L), 0.6)
  expect_true(all(reached %in% c(4L, 9L)))
  ## reproducible for a fixed seed
  a <- withr::with_seed(3, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, minSizeTries = 0L, minSize = 9,
                                     jumpTries = 20L))
  b <- withr::with_seed(3, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, minSizeTries = 0L, minSize = 9,
                                     jumpTries = 20L))
  expect_identical(a, b)
  expect_error(spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, jumpTries = -1L), "0 or more")
  expect_error(spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, jumpTries = 2L, jumpMeanDist = 0),
               "positive")
})

test_that("an event that reaches minSize continues from its whole perimeter, so events do not pile up at minSize", {
  ## The generation that reaches minSize usually adds only a cell or two. If only those spread next, most
  ## events die at exactly minSize; spreading from every blob cell with an unreached neighbour does not.
  r <- terra::rast(nrows = 400, ncols = 400, xmin = 0, xmax = 400, ymin = 0, ymax = 400)
  set.seed(11)
  loci <- sample(terra::ncell(r), 1500)
  set.seed(12)
  withMin <- spreadCpp(r, loci, spreadProb = 0.2, minSizeTries = 0L, minSize = 9)[, .N, by = "id"]$N
  set.seed(12)
  natural <- spreadCpp(r, loci, spreadProb = 0.2)[, .N, by = "id"]$N
  natural <- natural[natural >= 9]                      # events that reached 9 cells on their own
  expect_true(all(withMin >= 9))
  expect_lt(mean(withMin == 9), 0.03)                   # development: ~0.09
  ## a started blob should grow at least as often as an event that got to 9 cells by chance
  expect_gte(mean(withMin > 100), mean(natural > 100) - 0.03)
})

## minSizeTries (rejection, the default with minSize): an event spreads normally from its ignition cell; one that
## dies below minSize is undone and started again, so the events kept are a sample of those that reached minSize
## under their own spreadProb. After minSizeTries rejections it falls back to persistence (and jumping).

## the cells of each event form one 8-connected patch that holds its ignition cell (so no rejected try is left behind)
connectedFromLocus <- function(out, ras) {
  all(vapply(split(out, by = "id"), function(d) {
    cells <- d$indices; seen <- d$initialLocus[1]; frontier <- seen
    while (length(frontier)) {
      nb <- terra::adjacent(ras, frontier, directions = 8, pairs = FALSE)
      nb <- setdiff(intersect(as.vector(nb), cells), seen)
      seen <- c(seen, nb); frontier <- nb
    }
    setequal(seen, cells)
  }, logical(1)))
}

test_that("minSizeTries = 0 is persistence, exactly as before rejection existed", {
  testInit(c("terra", "data.table", "withr"))
  ras <- terra::rast(terra::ext(0, 30, 0, 30), resolution = 1, vals = 0)
  ## recorded with SpaDES.tools 2.1.3.9010 (persistence only), set.seed(42)
  expected <- list(
    id = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L),
    indices = c(200L, 230L, 229L, 260L, 169L, 171L, 199L, 168L, 228L, 289L, 290L, 291L, 142L, 170L, 138L, 139L, 259L, 141L, 201L, 258L, 319L, 173L, 109L, 107L, 108L, 292L, 77L, 80L, 257L, 288L, 231L, 137L, 261L, 293L, 321L, 348L, 350L, 202L, 262L, 166L, 650L, 681L, 651L, 682L, 711L, 649L, 652L, 653L, 621L, 713L, 618L, 680L, 620L, 622L, 712L, 679L, 591L, 623L, 740L, 648L, 709L, 714L, 744L, 589L, 617L, 739L, 654L, 590L, 745L, 773L, 558L, 588L, 625L, 655L, 683L, 587L, 646L, 647L, 743L, 616L))
  withr::local_seed(42)
  out <- spreadCpp(ras, loci = c(200L, 650L), spreadProb = 0.25, maxSize = 40, minSize = 9, minSizeTries = 0L)
  expect_identical(out$id, expected$id)
  expect_identical(out$indices, expected$indices)
  expect_null(attr(out, "minSizeTries"))
})

test_that("rejection keeps events distributed like events that reached minSize on their own", {
  testInit(c("terra", "data.table", "withr"))
  ## sparse ignitions, so events rarely meet: then the only difference can be the rule itself
  ras <- terra::rast(nrows = 400, ncols = 400, xmin = 0, xmax = 400, ymin = 0, ymax = 400)
  g <- expand.grid(x = seq(20, 380, by = 40), y = seq(20, 380, by = 40))
  loci <- terra::cellFromRowCol(ras, g$y, g$x)
  nat <- rej <- integer(0)
  for (s in 1:15) {
    nat <- c(nat, withr::with_seed(s, spreadCpp(ras, loci, spreadProb = 0.2))[, .N, by = "id"]$N)
    rej <- c(rej, withr::with_seed(100 + s, spreadCpp(ras, loci, spreadProb = 0.2, minSize = 9))[, .N, by = "id"]$N)
  }
  nat <- nat[nat >= 9]
  expect_true(all(rej >= 9))
  expect_gt(suppressWarnings(stats::ks.test(rej, nat))$p.value, 0.01)   # persistence (2.1.3.9010): p < 1e-6
  expect_equal(mean(rej == 9), mean(nat == 9), tolerance = 0.03)
})

test_that("an event that cannot reach minSize uses up its tries and falls back to persistence", {
  testInit(c("terra", "data.table", "withr"))
  isl <- islandLandscape()
  out <- withr::with_seed(1, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, minSize = 9, minSizeTries = 25L))
  d <- attr(out, "minSizeTries")
  expect_identical(d$tries, 25L)
  expect_true(d$fallback)
  expect_setequal(out$indices, isl$island)                    # persistence, no jumping: stops on the island
  ## with jumping, the fallback leaves the island
  outJ <- withr::with_seed(1, spreadCpp(isl$ras, loci = isl$start, spreadProb = isl$sp, minSize = 9, maxSize = 9,
                                       minSizeTries = 25L, jumpTries = 20L))
  expect_true(attr(outJ, "minSizeTries")$fallback)
  expect_true(nrow(outJ) %in% c(4L, 9L))
})

test_that("a rejected try leaves nothing behind, and events competing for cells stay separate", {
  testInit(c("terra", "data.table", "withr"))
  ras <- terra::rast(terra::ext(0, 60, 0, 60), resolution = 1, vals = 0)
  set.seed(4)
  loci <- sample(terra::ncell(ras), 80)                          # dense enough that events meet
  out <- withr::with_seed(9, spreadCpp(ras, loci, spreadProb = 0.18, minSize = 9))
  d <- attr(out, "minSizeTries")
  expect_gt(sum(d$tries), 0)                                     # some tries were rejected
  expect_identical(anyDuplicated(out$indices), 0L)               # a cell belongs to one event, once
  expect_true(connectedFromLocus(out, ras))                     # no cells of a rejected try remain
  sizes <- out[, .N, by = "id"]
  expect_true(all(sizes$N >= 9 | d$fallback[sizes$id]))
  ## two events given the same ignition cell: only the first claims it
  two <- withr::with_seed(2, spreadCpp(ras, loci = c(1830L, 1830L), spreadProb = 0.3, minSize = 9))
  expect_identical(unique(two$id), 1L)
})

test_that("rejection respects maxSize, is reproducible, and minSize 0 carries no diagnostics", {
  testInit(c("terra", "data.table", "withr"))
  ras <- terra::rast(terra::ext(0, 60, 0, 60), resolution = 1, vals = 0)
  loci <- c(610L, 1830L, 3050L)
  a <- withr::with_seed(5, spreadCpp(ras, loci, spreadProb = 0.3, minSize = 9, maxSize = 12))
  expect_true(all(a[, .N, by = "id"]$N <= 12))
  b <- withr::with_seed(5, spreadCpp(ras, loci, spreadProb = 0.3, minSize = 9, maxSize = 12))
  expect_identical(a, b)
  expect_null(attr(withr::with_seed(5, spreadCpp(ras, loci, spreadProb = 0.3)), "minSizeTries"))
  expect_error(spreadCpp(ras, loci, spreadProb = 0.3, minSize = 9, minSizeTries = -1L), "0 or more")
})

test_that("on a landscape one column wide, event reaches only the cells above and below (#160)", {
  testInit(c("terra", "data.table", "withr"))
  ras <- terra::rast(terra::ext(0, 1, 0, 20), resolution = 1, vals = 0)
  for (dirs in c(4L, 8L)) {
    out <- withr::with_seed(1, spreadCpp(ras, loci = 10L, spreadProb = 1, iterations = 1L, directions = dirs))
    expect_identical(sort(out$indices), 9:11)
  }
  ## with persistence and rejection too: every event is one unbroken run of cells
  for (s in 1:50) {
    out <- withr::with_seed(s, spreadCpp(ras, loci = c(3L, 15L), spreadProb = 0.6, directions = 8L,
                                         minSize = 4, minSizeTries = if (s %% 2) 2L else 0L))
    runs <- out[, list(ok = max(indices) - min(indices) + 1L == .N), by = "id"]
    expect_true(all(runs$ok))
  }
  ## the persistence check for room to spread does not wrap left either: cell 8 is two rows above cell 10, not its neighbour
  sp <- rep(0, 20)
  sp[8] <- 1
  out <- withr::with_seed(1, spreadCpp(ras, loci = 10L, spreadProb = sp, persistence = 1, iterations = 1L,
                                       directions = 8L))
  expect_false(any(out$active))
})

test_that("an event below minSize never stops next to a cell a rejected try gave back (#161)", {
  testInit(c("terra", "data.table", "withr"))
  ## two events side by side: event 2's tries box event 1 in, then are rejected and give the cells back
  ras <- terra::rast(terra::ext(0, 7, 0, 2), resolution = 1)
  sp <- c(0.12, 0.5, 0.32, 0.28, 0.18, 0.19, 0.33, 0.45, 0.3, 0.59, 0.36, 0.34, 0.51, 0.41)
  for (s in 1:60) {
    out <- withr::with_seed(s, spreadCpp(ras, loci = c(9L, 8L), spreadProb = sp, maxSize = 100,
                                         minSize = 10, minSizeTries = 3L))
    for (f in 1:2) {
      cells <- out$indices[out$id == f]
      if (length(cells) >= 10) next
      nb <- terra::adjacent(ras, cells, directions = 8L)
      nb <- unique(nb[!is.na(nb)])
      expect_true(all(nb %in% out$indices), label = paste("seed", s, "event", f, "has unreached neighbours"))
    }
  }
})

## spreadCpp(spreadState =) continues a spread stopped by `iterations` (rule 13): one call
## and the same spread one generation per call reach the same cells, for every rule
.spreadCppStepwise <- function(args) {
  x <- do.call(spreadCpp, c(args, iterations = 1))
  args$loci <- NULL
  while (any(x$active)) x <- do.call(spreadCpp, c(args, iterations = 1, spreadState = list(x)))
  x
}

test_that("spreadCpp: a spread continued one generation per call equals one call", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(40L)
  spv <- withr::with_seed(9, runif(terra::ncell(ras), 0, 0.5))
  loci <- c(300L, 1100L, 820L)
  cases <- list(
    plain = list(spreadProb = 0.25),
    perCell = list(spreadProb = spv),
    persistence = list(spreadProb = 0.18, persistence = 0.4),
    later = list(spreadProb = 0.05, spreadProbLater = 0.25),
    maxSize = list(spreadProb = 0.3, maxSize = c(15, 80, 40)),
    minSize = list(spreadProb = 0.12, maxSize = c(15, 80, 40), minSize = c(15, 80, 40), minSizeTries = 0L),
    jumps = list(spreadProb = spv, maxSize = 60, minSize = 60, minSizeTries = 0L, jumpTries = 5L),
    rejection = list(spreadProb = 0.2, minSize = 20, minSizeTries = 5L),
    stopCells = list(spreadProb = 0.3, stopCells = c(340L, 1140L, 860L), stopEvent = 1:3, stopAt = 1L),
    link = list(spreadProb = spv * 4 - 1, link = "powerLaw",
                linkPars = c(pc = 0.4, gamma = 1, floor = 0.15, shape = 1)),
    together = list(spreadProb = 0.15, persistence = 0.3, spreadProbLater = 0.22,
                    maxSize = c(50, 200, 90), minSize = 10, minSizeTries = 3L),
    wind = list(spreadProb = 0.25, windSpeed = 10, windDir = 225, windCoef = 0.15),
    diagonal = list(spreadProb = 0.3, diagonalCorrection = TRUE),
    diagonalRejection = list(spreadProb = 0.2, minSize = 20, minSizeTries = 5L, diagonalCorrection = TRUE),
    windPersistence = list(spreadProb = 0.18, persistence = 0.4, windSpeed = 10, windDir = 0,
                           windCoef = 0.2, diagonalCorrection = TRUE),
    windRejection = list(spreadProb = 0.15, persistence = 0.3, maxSize = c(50, 200, 90), minSize = 25,
                         minSizeTries = 3L, windSpeed = 10, windDir = 90, windCoef = 0.3,
                         diagonalCorrection = TRUE)
  )
  for (nm in names(cases)) {
    for (s in 1:4) {
      args <- c(list(ras, loci = loci), cases[[nm]])
      one <- withr::with_seed(s, do.call(spreadCpp, args))
      steps <- withr::with_seed(s, .spreadCppStepwise(args))
      expect_identical(steps[order(id, indices), list(id, indices)],
                       one[order(id, indices), list(id, indices)], info = paste(nm, s))
      expect_false(any(steps$active), info = paste(nm, s))
    }
  }
})

test_that("spreadCpp: persistence with a bias stops when the only room to spread left cannot catch", {
  testInit(c("terra", "data.table"))
  ## one row: cell 10's west neighbour has a biased probability far below 2^-32, so it is not room to spread
  ras <- terra::rast(terra::ext(0, 20, 0, 1), resolution = 1, vals = 0)
  out <- withr::with_seed(1, spreadCpp(ras, 10L, 0.5, persistence = 1, biasX = 60, biasY = 0,
                                       directions = 4L, iterations = 1000))
  expect_false(any(out$active))
  expect_setequal(out$indices, 10:20)
})

test_that("spreadCpp: an event that rule 6 stopped still resumes after a rejected try, across calls (#161)", {
  testInit(c("terra", "data.table", "withr"))
  ## the setup of the #161 test: event 2's rejected tries give back cells next to an event that already stopped
  ras <- terra::rast(terra::ext(0, 7, 0, 2), resolution = 1)
  sp <- c(0.12, 0.5, 0.32, 0.28, 0.18, 0.19, 0.33, 0.45, 0.3, 0.59, 0.36, 0.34, 0.51, 0.41)
  for (s in 1:60) {
    args <- list(ras, loci = c(9L, 8L), spreadProb = sp, maxSize = 100, minSize = 10, minSizeTries = 3L)
    one <- withr::with_seed(s, do.call(spreadCpp, args))
    steps <- withr::with_seed(s, .spreadCppStepwise(args))
    expect_identical(steps[order(id, indices), list(id, indices)],
                     one[order(id, indices), list(id, indices)], info = paste("seed", s))
  }
})

test_that("spreadCpp: a spread stopped by iterations has active cells and a state; a finished one has neither", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(40L)
  part <- withr::with_seed(1, spreadCpp(ras, c(300L, 1100L), 0.3, iterations = 2))
  expect_true(any(part$active))
  expect_false(is.null(attr(part, "spreadCppState")))
  done <- withr::with_seed(1, spreadCpp(ras, c(300L, 1100L), 0.3))
  expect_false(any(done$active))
  expect_null(attr(done, "spreadCppState"))

  ## without the attribute (most data.table operations drop it) it still continues
  bare <- data.table::copy(part)
  data.table::setattr(bare, "spreadCppState", NULL)
  more <- withr::with_seed(2, spreadCpp(ras, spreadProb = 0.3, spreadState = bare))
  expect_true(all(part$indices %in% more$indices))
  expect_identical(anyDuplicated(more$indices), 0L)
  expect_setequal(unique(more$id), unique(part$id))
  expect_false(any(more$active))

  expect_error(spreadCpp(ras, 300L, 0.3, spreadState = part), "not both")
  expect_error(spreadCpp(ras, spreadProb = 0.3, spreadState = data.frame(a = 1)), "columns")
})

test_that("spreadCpp: persistence and spreadProbLater", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRas(21L)
  mid <- 221L                                     # the centre cell
  ## spreadProbLater replaces spreadProb from generation 2: one ring, then nothing
  ring <- spreadCpp(ras, mid, 1, spreadProbLater = 0)
  expect_identical(nrow(ring), 9L)
  ## also across calls: generation 2 is the first of the resumed call
  first <- spreadCpp(ras, mid, 1, spreadProbLater = 0, iterations = 1)
  expect_identical(nrow(spreadCpp(ras, spreadProb = 1, spreadProbLater = 0, spreadState = first)), 9L)

  ## a persisting cell stays active while it has something to reach
  p <- withr::with_seed(1, spreadCpp(ras, mid, 1e-9, persistence = 1, iterations = 5))
  expect_identical(p[active == TRUE, indices], mid)
  ## and stops when it has not: spreadProb 0 means no reachable neighbour
  expect_false(any(spreadCpp(ras, mid, 0, persistence = 1, iterations = 5)$active))
  ## no persistence: no extra random draws
  expect_identical(withr::with_seed(3, spreadCpp(ras, mid, 0.3, persistence = 0)),
                   withr::with_seed(3, spreadCpp(ras, mid, 0.3)))
  expect_error(spreadCpp(ras, mid, 0.3, persistence = 2), "between 0 and 1")
})
