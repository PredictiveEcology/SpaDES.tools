## options(spades.useSpreadCpp = TRUE) hands spread() and spread2() calls to
## spreadCpp(), converting arguments and return values.

mkRasOpt <- function(side = 60L) {
  terra::rast(terra::ext(0, side, 0, side), resolution = 1, vals = 0)
}

test_that("spreadCpp accepts a raster spreadProb, same as its values", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOpt()
  withr::local_seed(2)
  sp <- terra::setValues(ras, runif(terra::ncell(ras), 0, 0.3))
  a <- withr::with_seed(1, spreadCpp(ras, c(100L, 2000L), sp, maxSize = 50))
  b <- withr::with_seed(1, spreadCpp(ras, c(100L, 2000L), terra::values(sp, mat = FALSE),
                                     maxSize = 50))
  expect_identical(a, b)
})

test_that("option off: spread2 runs its own algorithm", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = FALSE)
  out <- spread2(mkRasOpt(), start = c(100L, 2000L), spreadProb = 0.2, asRaster = FALSE)
  expect_false(is.null(attr(out, "spreadState")))
})

test_that("option on: spread2 exactSize goes to spreadCpp, in spread2's shape", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = TRUE)
  ras <- mkRasOpt()
  start <- c(100L, 2000L, 3000L)
  sz <- c(20, 100, 300)
  out <- withr::with_seed(1, spread2(ras, start = start, spreadProb = 0.2, exactSize = sz,
                                     maxRetriesPerID = 20, asRaster = FALSE,
                                     allowOverlap = FALSE))
  ref <- withr::with_seed(1, spreadCpp(ras, start, 0.2, maxSize = sz, minSize = sz,
                                       minSizeTries = 0L, jumpTries = 2L))
  expect_identical(names(out), c("initialPixels", "pixels", "state"))
  expect_identical(out$pixels, ref$indices)
  expect_identical(out$initialPixels, ref$initialLocus)
  expect_true(all(out$state == "inactive"))
  expect_identical(out[, .N, by = "initialPixels"][match(start, initialPixels), N],
                   as.integer(sz))

  r <- withr::with_seed(1, spread2(ras, start = start, spreadProb = 0.2, exactSize = sz,
                                   maxRetriesPerID = 20))
  expect_s4_class(r, "SpatRaster")
  expect_identical(attr(r, "pixel"), out)
  expect_identical(as.integer(terra::values(r, mat = FALSE)[ref$indices]), ref$id)
})

test_that("option on: spread goes to spreadCpp for each return type", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = TRUE)
  ras <- mkRasOpt()
  loci <- c(100L, 2000L)
  ref <- withr::with_seed(1, spreadCpp(ras, loci, 0.2, maxSize = c(30, 60)))

  out <- withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, maxSize = c(30, 60),
                                    returnIndices = TRUE))
  expect_identical(out, ref)
  wh <- withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, maxSize = c(30, 60),
                                   returnIndices = 2))
  expect_identical(wh, ref$indices)
  r <- withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, maxSize = c(30, 60),
                                  id = TRUE))
  v <- terra::values(r, mat = FALSE)
  expect_identical(as.integer(v[ref$indices]), ref$id)
  expect_identical(sum(v > 0), nrow(ref))

  ex <- withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, maxSize = c(30, 60),
                                   exactSizes = TRUE, returnIndices = TRUE))
  expect_identical(ex[, .N, by = "id"]$N, c(30L, 60L))
})

test_that("option on: an unsupported argument falls back, with one message", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = TRUE)
  .pkgEnv$spreadCppFallbackMessaged <- NULL
  withr::defer(.pkgEnv$spreadCppFallbackMessaged <- NULL)
  ras <- mkRasOpt()
  expect_message(
    out <- spread2(ras, start = 1830L, spreadProb = 0.2, asymmetry = 2,
                   asymmetryAngle = 90, asRaster = FALSE),
    "asymmetry"
  )
  expect_false(is.null(attr(out, "spreadState")))
  expect_silent(spread(ras, loci = 1830L, spreadProb = 0.2, asymmetry = 2,
                       asymmetryAngle = 90, returnIndices = TRUE))
})

test_that("option on: spread2 with iterations below the default goes to spreadCpp(), resumable exactly", {
  testInit(c("terra", "data.table", "withr"))
  .pkgEnv$spreadCppFallbackMessaged <- NULL
  withr::defer(.pkgEnv$spreadCppFallbackMessaged <- NULL)
  ras <- mkRasOpt()
  start <- c(1830L, 100L)                      # not in increasing pixel order
  caps <- c(40, 25)
  withr::local_options(spades.useSpreadCpp = TRUE)
  cells <- function(x) x[order(initialPixels, pixels), list(initialPixels, pixels)]

  ## one call, and the same spread one generation per call, reach the same cells
  one <- withr::with_seed(1, spread2(ras, start = start, spreadProb = 0.3, maxSize = caps,
                                     asRaster = FALSE))
  withr::local_seed(1)
  expect_no_message(
    step <- spread2(ras, start = start, spreadProb = 0.3, maxSize = caps, iterations = 1,
                    asRaster = FALSE)
  )
  expect_true(any(step$state == "activeSource"))
  expect_false(is.null(attr(step, "spreadCppState")))
  n <- 1
  while (any(step$state == "activeSource")) {
    step <- spread2(ras, start = step, spreadProb = 0.3, iterations = 1, asRaster = FALSE)
    n <- n + 1
  }
  expect_gt(n, 2)
  expect_identical(cells(step), cells(one))
  expect_identical(step[, .N, by = "initialPixels"][match(start, initialPixels), N],
                   as.integer(caps))

  ## a raster from an earlier call continues too
  r1 <- withr::with_seed(2, spread2(ras, start = start, spreadProb = 0.3, iterations = 2))
  d1 <- withr::with_seed(2, spread2(ras, start = start, spreadProb = 0.3, iterations = 2,
                                    asRaster = FALSE))
  expect_identical(withr::with_seed(3, spread2(ras, start = r1, spreadProb = 0.3,
                                               asRaster = FALSE)),
                   withr::with_seed(3, spread2(ras, start = d1, spreadProb = 0.3,
                                               asRaster = FALSE)))

  ## caps first given on a later call count the cells already reached, in the order of start
  esc <- withr::with_seed(4, spread2(ras, start = start, spreadProb = 1, iterations = 1,
                                     asRaster = FALSE))
  out <- withr::with_seed(4, spread2(ras, start = esc, spreadProb = 1, maxSize = caps,
                                     asRaster = FALSE))
  expect_identical(out[, .N, by = "initialPixels"][match(start, initialPixels), N],
                   as.integer(caps))
})

test_that("option on: spread2's own output continues in spread2()", {
  testInit(c("terra", "data.table", "withr"))
  .pkgEnv$spreadCppFallbackMessaged <- NULL
  withr::defer(.pkgEnv$spreadCppFallbackMessaged <- NULL)
  ras <- mkRasOpt()
  start <- c(100L, 1830L)
  off <- withr::with_options(
    list(spades.useSpreadCpp = FALSE),
    withr::with_seed(1, spread2(ras, start = start, spreadProb = 0.5, iterations = 1,
                                asRaster = FALSE))
  )
  withr::local_options(spades.useSpreadCpp = TRUE)
  expect_message(
    more <- withr::with_seed(2, spread2(ras, start = off, spreadProb = 0.5, asRaster = FALSE)),
    "own algorithm"
  )
  expect_false(is.null(attr(more, "spreadState")))
  expect_gt(nrow(more), nrow(off))

  ## the default number of iterations, or more, goes to spreadCpp() and finishes
  ref <- withr::with_seed(1, spreadCpp(ras, start, 0.5, minSizeTries = 0L, jumpTries = 1L))
  dflt <- withr::with_seed(1, spread2(ras, start = start, spreadProb = 0.5, asRaster = FALSE))
  expect_identical(dflt$pixels, ref$indices)
  expect_true(all(dflt$state == "inactive"))
  expect_null(attr(dflt, "spreadState"))
  big <- withr::with_seed(
    1,
    spread2(ras, start = start, spreadProb = 0.5, iterations = Inf, asRaster = FALSE)
  )
  expect_identical(big, dflt)
})

test_that("spread with iterations below the default goes to spreadCpp(), option or not, resumable", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOpt()
  loci <- c(100L, 1830L)
  ## spread()'s default maxSize, 1e8, is carried in the state
  ref <- withr::with_seed(1, spreadCpp(ras, loci, 0.5, iterations = 1, maxSize = 1e8))
  for (opt in c(FALSE, TRUE)) {
    withr::local_options(spades.useSpreadCpp = opt)
    on <- withr::with_seed(
      1,
      spread(ras, loci = loci, spreadProb = 0.5, iterations = 1, returnIndices = TRUE)
    )
    expect_true(any(on$active))
    expect_identical(on, ref)
    more <- withr::with_seed(2, spread(ras, spreadProb = 0.5, spreadState = on, returnIndices = TRUE))
    expect_gt(nrow(more), nrow(on))
    expect_false(any(more$active))
  }

  ## the default number of iterations goes to spreadCpp() only with the option
  ref <- withr::with_seed(1, spreadCpp(ras, loci, 0.5))
  dflt <- withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.5, returnIndices = TRUE))
  expect_identical(dflt, ref)
})

test_that("option on: an NA maxSize or exactSize means no size limit, as without the option", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = TRUE)
  ras <- mkRasOpt()
  start <- c(100L, 1830L)
  sp2 <- function(...) {
    withr::with_seed(1, spread2(ras, start = start, spreadProb = 0.25, asRaster = FALSE, ...))
  }
  uncapped <- sp2()
  expect_null(attr(uncapped, "spreadState"))
  expect_true(all(uncapped[, .N, by = "initialPixels"]$N > 5))
  expect_identical(sp2(maxSize = NA), uncapped)
  expect_identical(sp2(maxSize = NA_real_), uncapped)
  ## spread2() lifts the cap for every event when any maxSize is NA
  expect_identical(sp2(maxSize = c(5, NA)), uncapped)
  expect_identical(sp2(exactSize = NA_real_), uncapped)

  sp <- function(...) {
    withr::with_seed(1, spread(ras, loci = start, spreadProb = 0.25, returnIndices = TRUE, ...))
  }
  expect_identical(sp(maxSize = NA), sp())
})

test_that("option on: a fractional size is rounded down, as without the option", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = TRUE)
  ras <- mkRasOpt()
  start <- c(100L, 1830L)
  ## spreadProb = 1 fills every event to its size
  sizes2 <- function(...) {
    out <- withr::with_seed(1, spread2(ras, start = start, spreadProb = 1, asRaster = FALSE, ...))
    out[, .N, by = "initialPixels"]$N
  }
  expect_identical(sizes2(maxSize = 30.5), c(30L, 30L))
  expect_identical(sizes2(exactSize = 30.5), c(30L, 30L))
  sizes <- function(...) {
    out <- withr::with_seed(1, spread(ras, loci = start, spreadProb = 1, returnIndices = TRUE, ...))
    out[, .N, by = "id"]$N
  }
  expect_identical(sizes(maxSize = 30.5), c(30L, 30L))
  expect_identical(sizes(maxSize = 30.5, exactSizes = TRUE), c(30L, 30L))
})

test_that("option on: spreadCpp() arguments given to spread() and spread2() reach spreadCpp()", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = TRUE)
  ras <- mkRasOpt()
  loci <- c(100L, 1830L, 3050L)
  cpp <- list(minSize = 40, minSizeTries = 5L, jumpTries = 3L, jumpMeanDist = 4,
              stopCells = c(1900L, 1901L), stopEvent = c(2L, 2L), stopAt = c(1L, 1L, 1L))
  ref <- withr::with_seed(1, do.call(spreadCpp, c(list(ras, loci, 0.2, maxSize = 200), cpp)))

  out <- withr::with_seed(1, do.call(spread, c(list(ras, loci = loci, spreadProb = 0.2,
                                                    maxSize = 200, returnIndices = TRUE), cpp)))
  expect_identical(out, ref)
  out2 <- withr::with_seed(1, do.call(spread2, c(list(ras, start = loci, spreadProb = 0.2,
                                                      maxSize = 200, asRaster = FALSE), cpp)))
  expect_identical(out2$pixels, ref$indices)
  expect_identical(out2$initialPixels, ref$initialLocus)

  ## a link: spreadProb is the linear predictor
  lp <- c(pc = 0.3, lower = 0.01, nu = 1, B = 2)
  refL <- withr::with_seed(2, spreadCpp(ras, loci, 0.5, link = "richards", linkPars = lp))
  outL <- withr::with_seed(2, spread(ras, loci = loci, spreadProb = 0.5, returnIndices = TRUE,
                                     link = "richards", linkPars = lp))
  expect_identical(outL, refL)

  ## the caller's value replaces the one the conversion sets
  j <- withr::with_seed(3, spread2(ras, start = loci, spreadProb = 0.2, exactSize = 30,
                                   maxRetriesPerID = 50, jumpTries = 0L, asRaster = FALSE))
  refJ <- withr::with_seed(3, spreadCpp(ras, loci, 0.2, maxSize = 30, minSize = 30,
                                        minSizeTries = 0L, jumpTries = 0L))
  expect_identical(j$pixels, refJ$indices)

  expect_error(spread(ras, loci = loci, spreadProb = 0.2, maxSize = 50, exactSizes = TRUE,
                      minSize = 10, returnIndices = TRUE), "not both")
  expect_error(spread2(ras, start = loci, spreadProb = 0.2, exactSize = 50, minSize = 10,
                       asRaster = FALSE), "not both")
})

test_that("spreadCpp() arguments that cannot take effect are ignored with a warning, once", {
  testInit(c("terra", "data.table", "withr"))
  ras <- mkRasOpt()
  loci <- c(100L, 1830L)
  .pkgEnv$spreadCppArgsWarned <- NULL
  withr::defer(.pkgEnv$spreadCppArgsWarned <- NULL)

  ## option off
  withr::local_options(spades.useSpreadCpp = FALSE)
  plain <- withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, returnIndices = TRUE))
  expect_warning(
    out <- withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, returnIndices = TRUE,
                                      minSize = 40)),
    "`minSize`.*ignored")
  expect_identical(out, plain)
  expect_no_warning(withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, minSize = 40)))

  .pkgEnv$spreadCppArgsWarned <- NULL
  plain2 <- withr::with_seed(1, spread2(ras, start = loci, spreadProb = 0.2, asRaster = FALSE))
  expect_warning(
    out2 <- withr::with_seed(1, spread2(ras, start = loci, spreadProb = 0.2, asRaster = FALSE,
                                        stopCells = 5L, stopEvent = 1L, stopAt = c(1L, 1L))),
    "`stopCells`, `stopEvent`, `stopAt`.*ignored")
  expect_identical(out2, plain2)

  ## option on, but the call uses an argument spreadCpp() does not support
  withr::local_options(spades.useSpreadCpp = TRUE)
  .pkgEnv$spreadCppArgsWarned <- NULL
  .pkgEnv$spreadCppFallbackMessaged <- TRUE
  withr::defer(.pkgEnv$spreadCppFallbackMessaged <- NULL)
  expect_warning(withr::with_seed(1, spread(ras, loci = loci, spreadProb = 0.2, asymmetry = 2,
                                            asymmetryAngle = 90, returnIndices = TRUE,
                                            minSize = 40)), "ignored")

  ## with a stopRule, `...` holds the stopRule's variables, not spreadCpp() arguments
  .pkgEnv$spreadCppArgsWarned <- NULL
  expect_no_warning(withr::with_seed(1, spread(
    ras, loci = loci, spreadProb = 0.2, returnIndices = TRUE, minSize = c(5, 5),
    stopRule = function(landscape, minSize, id) length(landscape) > minSize[id])))
})

test_that("spread2(): `...` takes only spreadCpp() arguments", {
  testInit(c("terra", "data.table"))
  ras <- mkRasOpt()
  expect_error(spread2(ras, start = 100L, spreadProb = 0.2, minSze = 4), "minSze")
  expect_error(spread2(ras, start = 100L, spreadProb = 0.2, loci = 4L), "loci")
})

test_that("option on: spread() and spread2() check spreadProb before going to spreadCpp()", {
  testInit(c("terra", "withr"))
  withr::local_options(spades.useSpreadCpp = TRUE)
  ras <- mkRasOpt()
  sp <- rep(0.2, terra::ncell(ras)); sp[10] <- 1.5
  expect_error(spread(ras, loci = 100L, spreadProb = sp, returnIndices = TRUE),
               "spreadProb is not a probability")
  expect_error(spread(ras, loci = 100L, spreadProb = 0.2, spreadProbLater = 2,
                      returnIndices = TRUE),
               "spreadProbLater is not a probability")
  expect_error(spread(ras, loci = 100L, spreadProb = rep(0.2, 5), quick = TRUE,
                      returnIndices = TRUE),
               "spreadProb must be length 1 or length")
  expect_error(spread2(ras, start = 100L, spreadProb = sp, asRaster = FALSE),
               "spreadProb is not a probability")
  ## not with the checks off, nor with a link, where spreadProb is a linear predictor
  expect_no_error(spread(ras, loci = 100L, spreadProb = sp, returnIndices = TRUE,
                         skipChecks = TRUE))
  expect_no_error(spread2(ras, start = 100L, spreadProb = sp, asRaster = FALSE,
                          skipChecks = TRUE))
  expect_no_error(spread2(ras, start = 100L, spreadProb = rep(-1, terra::ncell(ras)),
                          asRaster = FALSE, link = "richards",
                          linkPars = c(pc = 0.2, lower = 0, nu = 1, B = 1)))
})

test_that("option on: allowOverlap = TRUE goes to spreadCpp(), in each function's shape", {
  testInit(c("terra", "data.table", "withr"))
  .pkgEnv$spreadCppFallbackMessaged <- NULL
  withr::defer(.pkgEnv$spreadCppFallbackMessaged <- NULL)
  ras <- mkRasOpt(20L)
  loci <- c(205L, 207L)
  withr::local_options(spades.useSpreadCpp = TRUE)

  ## spread2(): the shape of its own overlap output, one row per event and cell
  for (ao in list(TRUE, 1)) {
    expect_no_message(
      out <- spread2(ras, start = loci, spreadProb = 1, iterations = 2, allowOverlap = ao,
                     asRaster = FALSE)
    )
    expect_identical(names(out), c("initialPixels", "pixels", "state"))
    expect_false(is.null(attr(out, "spreadCppState")))
    expect_identical(out[, .N, by = "initialPixels"]$N, c(25L, 25L))
    expect_identical(sum(out$state == "activeSource"), 32L)
    expect_gt(sum(duplicated(out$pixels)), 0L)
  }
  ## continued from its output, as from spread2()'s own
  out <- spread2(ras, start = out, spreadProb = 1, iterations = 1, allowOverlap = TRUE,
                 asRaster = FALSE)
  expect_identical(out[, .N, by = "initialPixels"]$N, c(49L, 49L))
  r <- spread2(ras, start = loci, spreadProb = 1, iterations = 1, allowOverlap = TRUE)
  expect_identical(nrow(attr(r, "pixel")), 18L)
  expect_identical(sum(!is.na(terra::values(r, mat = FALSE))), 15L)

  ## spread(): indices, cells, and a raster with the sum of the ids of the events in a cell
  out <- spread(ras, loci = loci, spreadProb = 1, iterations = 1, allowOverlap = TRUE,
                returnIndices = TRUE)
  expect_false(is.null(attr(out, "spreadCppState")))
  expect_identical(out[, .N, by = "id"]$N, c(9L, 9L))
  wh <- spread(ras, loci = loci, spreadProb = 1, iterations = 1, allowOverlap = TRUE,
               returnIndices = 2)
  expect_identical(sort(wh), sort(out$indices))
  for (id in c(TRUE, FALSE)) {
    r <- spread(ras, loci = loci, spreadProb = 1, iterations = 1, allowOverlap = TRUE, id = id)
    v <- terra::values(r, mat = FALSE)
    expect_identical(sort(unique(v)), c(0, 1, 2, 3))
    expect_identical(sum(v == 3), 3L)        # the column between the two starting cells
  }
  ## other values of spread2()'s allowOverlap overlap within an event too: its own algorithm
  for (ao in list(2, 3, NA, 1L)) {
    .pkgEnv$spreadCppFallbackMessaged <- NULL
    expect_message(
      out <- spread2(ras, start = loci, spreadProb = 1, iterations = 2, allowOverlap = ao,
                     asRaster = FALSE),
      "allowOverlap other than 0 or 1"
    )
    expect_false(is.null(attr(out, "spreadState")))
  }
})

test_that("option off: spread() with allowOverlap and iterations runs its own algorithm", {
  testInit(c("terra", "data.table", "withr"))
  withr::local_options(spades.useSpreadCpp = FALSE)
  ras <- mkRasOpt(20L)
  out <- spread(ras, loci = c(205L, 207L), spreadProb = 1, iterations = 2, allowOverlap = TRUE,
                returnIndices = TRUE)
  expect_null(attr(out, "spreadCppState"))
  expect_type(out$indices, "double")
  ## but its output continues in spreadCpp(), which can now continue an overlapping spread
  out2 <- spread(ras, spreadProb = 1, iterations = 1, allowOverlap = TRUE, spreadState = out,
                 returnIndices = TRUE)
  expect_identical(out2[, .N, by = "id"]$N, c(49L, 49L))
})
