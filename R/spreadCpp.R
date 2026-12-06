utils::globalVariables(c("id"))

#' Stochastic outward spread, implemented in C++
#'
#' A fast, deliberately narrow alternative to [spread()] for the common case: a
#' per-cell probability of being spread to, one or more starting cells, an
#' optional per-fire maximum size, and cell indices back.
#'
#' @section The rules it follows:
#'
#' * **Growth happens in generations.** The cells that caught in one generation
#'   are the only ones that try to spread in the next, so fires grow outwards
#'   and a fire's extent is tied to how many generations it has had.
#' * **One draw per (burning cell, unburned neighbour) pair**, compared against
#'   `spreadProb` **of the neighbour**, not of the cell doing the spreading. A
#'   cell with `k` burning neighbours therefore catches with probability
#'   `1 - (1 - p)^k` in that generation, exactly as in [spread()].
#' * **A cell belongs to exactly one fire, and is never spread to twice.** Once
#'   a cell has caught it is never reconsidered. Burning cells are visited in a
#'   random order within a generation, so when two fires reach the same cell
#'   neither is systematically favoured.
#' * **A fire stops at its own `maxSize` and never exceeds it.** [spread()] adds
#'   a whole generation and then randomly drops the excess; `spreadCpp()` stops
#'   on the boundary, which lands on `maxSize` exactly.
#' * **`NA` in `spreadProb` means unburnable**, as in [spread()].
#'
#' @section Limitations:
#'
#' `spreadCpp()` is deliberately narrow. It covers one case -- a per-cell
#' probability of being spread to, one or more ignitions, an optional per-fire
#' size cap -- and takes only the arguments listed above. Every other argument
#' [spread()] accepts is **unsupported, and passing one is an error rather than
#' being silently ignored**:
#'
#' \describe{
#'   \item{`allowOverlap`}{Not supported. Fires never overlap; a cell belongs to
#'     one fire.}
#'   \item{`returnDistances`, `circle`, `circleMaxRadius`}{Not supported. No
#'     distances are computed and spread is not constrained to a disc.}
#'   \item{`asymmetry`, `asymmetryAngle`}{Not supported. Use the wind and
#'     slope arguments, or `biasX`/`biasY`, instead (see "Directional bias").}
#'   \item{`neighProbs`, `relativeSpreadProb`}{Not supported. Every eligible
#'     neighbour is drawn for independently; the number of neighbours a cell
#'     spreads to is not itself drawn from a distribution, and probabilities are
#'     absolute rather than rescaled within a cell's neighbourhood.}
#'   \item{`stopRule`, `stopRuleBehavior`}{Not supported. The only stopping
#'     conditions are `maxSize`, `iterations`, and having nowhere left to go.}
#'   \item{`exactSizes`}{Not supported, though `maxSize` is exact in the sense
#'     that a fire which reaches its cap stops there.}
#'   \item{`persistence`}{Not supported. A burned cell stays burned and does not
#'     re-burn.}
#'   \item{`mask`}{Not supported. Use `NA` (or 0) in `spreadProb` to make cells
#'     unburnable.}
#'   \item{`spreadState`}{Not supported. A spread cannot be continued from an
#'     earlier one; each call starts from `loci`.}
#'   \item{`spreadProbLater`}{Not supported. One `spreadProb` applies to every
#'     generation.}
#'   \item{`torus`}{Not supported. The landscape does not wrap; spread stops at
#'     the edges.}
#'   \item{`plot.it`, `id`, `returnIndices`}{Not supported as options. Nothing
#'     is plotted, and the return value is always the indices form.}
#' }
#'
#' Use [spread()] when any of these are needed.
#'
#' @section Reproducibility:
#'
#' `spreadCpp()` is **not** a drop-in reimplementation of [spread()]. It makes
#' its own random draws, so for a given seed it does not reproduce [spread()]'s
#' cells, and swapping one for the other changes results and invalidates cached
#' output. It is reproducible in the ordinary sense: the same seed and the same
#' inputs give the same answer.
#'
#' What the two do agree on is behaviour in aggregate. Over 300 seeds on a
#' 1.44M-cell landscape the two produce the same total burned area (Wilcoxon
#' `p = 0.34`) and the same fire-size distribution (Kolmogorov-Smirnov
#' `p = 0.56`), with quantiles within 7% of each other from the 10th percentile
#' to the 99th.
#'
#' @section Performance:
#'
#' Roughly 2x faster than [spread()] across a range of fire regimes: 1.6-2.4x
#' over nine scenarios spanning 596 to 188,762 burned cells and landscapes from
#' 0.36M to 9M cells, median 2.1x.
#'
#' **The ratio understates the benefit on the expensive calls, so judge it in
#' seconds.** Across those nine scenarios the speedup RATIO falls slightly as more
#' burns (correlation -0.37 with burned cells) while the seconds saved rise
#' steeply (correlation +0.95). The scenario with the lowest ratio, 161,701 burned
#' cells at 1.58x, saves 0.048 s per call -- 24 times more than the 2.00x scenario
#' at the other end, which saves 0.002 s. On real fire-model fits the same holds:
#' two landscapes whose ratios differ by 30% (1.44x and 1.88x) save almost
#' identical wall time per objective evaluation (9.5 s and 9.6 s).
#'
#' **The gain depends on what fraction of the landscape burns, and it can vanish.**
#' The per-cell state is allocated once per call and costs the same in both
#' implementations, so it is pure overhead that neither avoids; what `spreadCpp()`
#' makes cheaper is the spreading itself. When almost nothing burns, that
#' overhead dominates and there is nothing left to win. Measured on one landscape
#' of ~8.4M cells: with 0.13% of it burned, `spreadCpp()` was no faster at all
#' (0.95x), where scenarios burning 0.7% and 4.2% of their landscapes gave 2.1x
#' and 2.4x.
#'
#' The same allocation makes cost grow with `landscape` size even when the fires
#' do not: holding the fires fixed, going from 1.44M to 9M cells costs an extra
#' 0.035 s per call. So if the fires occupy a small part of a large landscape,
#' crop first and map the indices back -- that both speeds up the call and
#' restores the advantage. Cropping 1.44M to 300k cells is worth about 30%.
#'
#' @param landscape A `SpatRaster`; only its geometry (number of columns and
#'   cells) is used.
#' @param loci Integer vector of starting cell indices, one per fire.
#' @param spreadProb Numeric of length 1 or `terra::ncell(landscape)`, or a
#'   `SpatRaster` or `RasterLayer` congruent with `landscape`: the probability
#'   that a cell is spread to.
#' @param maxSize Numeric of length 1 or `length(loci)`: the largest number of
#'   cells each fire may reach. `Inf` (the default) means no limit.
#' @param directions 4 or 8. Default 8.
#' @param iterations Maximum number of generations. Default `Inf`.
#' @param minSize Numeric of length 1 or `length(loci)`: a size each fire reaches
#'   before the normal generation rule applies. While a fire has fewer than
#'   `minSize` cells, all of its burning cells stay active from one generation to
#'   the next (persistence) and draw again, with the same `spreadProb`, against
#'   their still-unburned neighbours, so the fire grows into a patch shaped by
#'   `spreadProb` rather than dying out early. The generation that reaches
#'   `minSize` stops there, exactly. The next generation spreads from every cell
#'   of the patch that still has an unburned, burnable neighbour (its perimeter),
#'   not only from the cells that caught last; after that only the cells that
#'   caught in the last generation spread, as usual. A fire under `minSize` with no unburned
#'   neighbour whose `spreadProb` is above 0 (and not `NA`) stops where it is;
#'   otherwise only `iterations` limits how long a very low `spreadProb` takes to
#'   get there. Must not exceed `maxSize`. The default, 0, is the behaviour
#'   without it, with the same random draws. Used to start every escaped fire at
#'   the escape size, e.g. `minSize = 9` cells for 50 ha at 5.76-ha cells.
#' @param jumpTries Integer, default 0 (off). Only for a fire that is still under
#'   `minSize` and stuck -- none of its burning cells has an unburned neighbour
#'   with `spreadProb` above 0 -- up to `jumpTries` attempts are made to jump: a
#'   random cell of the fire, a distance drawn from an exponential with mean
#'   `jumpMeanDist`, truncated to 1.5-20 cells so it clears the adjacent ring,
#'   and a uniform direction. A target off the landscape, already burned or
#'   unburnable is rejected; otherwise it catches with its `spreadProb`. The first
#'   success joins the fire and the fire keeps growing from all its cells. If
#'   every attempt fails the fire stops where it is. With 0 no extra random draws
#'   are made. This is a fixed rule for fires trapped in small patches, not a
#'   fitted spotting process; spotting tied to fire weather is future work.
#' @param jumpMeanDist Mean jump distance in cells (see `jumpTries`). Default 3.
#' @param minSizeTries Integer, default 100. With `minSize` above 1, `minSize` is
#'   reached by rejection rather than persistence: each fire spreads normally
#'   from its one ignition cell, and a fire that dies below `minSize` is undone
#'   (its cells freed, its rows dropped) and started again from its ignition cell,
#'   up to `minSizeTries` times. A fire that reaches `minSize` is kept and goes on
#'   uncut, so its size, shape and burning front are those of a fire that got
#'   there under its own `spreadProb` -- a sample from the fires that reach
#'   `minSize`. After `minSizeTries` rejections the fire falls back to the
#'   persistence rule of `minSize` (and `jumpTries`) from its ignition cell. The
#'   expected number of tries per fire is 1 / P(reaching `minSize`), so a low
#'   `spreadProb` or a small burnable patch costs more; the result carries an
#'   attribute `"minSizeTries"`, a `data.table` with each fire's `id`, its
#'   rejected `tries`, and whether it used the `fallback`. `minSizeTries = 0`
#'   gives persistence alone (the behaviour before this argument existed, with the
#'   same random draws). Without `minSize` it has no effect.
#' @param stopCells,stopEvent,stopAt Optional per-fire stop rule; all `NULL`
#'   (the default) leaves the results and the random numbers used exactly as
#'   without them. `stopCells` is a vector of cell indices (indexed like `loci`),
#'   `stopEvent` the same length: the fire (an index into `loci`, 1-based) each
#'   stop cell belongs to, and `stopAt` an integer of length 1 or `length(loci)`:
#'   the number of a fire's own stop cells at which it stops. A cell may be a
#'   stop cell of several fires, and repeated (cell, fire) pairs count once. Only
#'   a fire's own stop cells count towards its `stopAt`, and a fire with no stop
#'   cells never stops by this rule. The fire stops the moment it burns its
#'   `stopAt`-th stop cell, in the middle of a generation, in the same way as at
#'   `maxSize`: the cells already burned stay burned and the other fires carry
#'   on. It interacts with `minSize` and `jumpTries` as `maxSize` does: a fire
#'   that has stopped is never pushed on to `minSize` or made to jump, and a try
#'   rejected under `minSizeTries` is undone with its count. The ignition cell
#'   counts if it is a stop cell. Giving `stopCells` needs `stopEvent` and
#'   `stopAt`.
#' @param link `NULL` (the default) or the name of a link: `"powerLaw"`,
#'   `"powerLawSmooth"` or `"richards"`. With a link, `spreadProb` is a linear predictor (`NA` still
#'   means unburnable), and the probability of a cell is computed from it only
#'   when a fire reaches the cell, so a large landscape costs only the cells the
#'   fires probe rather than a full probability vector per call. The starting
#'   cells (`loci`) have probability 1. For the same seed the cells burned are
#'   exactly those of `spreadProb = <the link applied to every cell>` with
#'   `spreadProb[loci] <- 1`.
#'   `"powerLaw"` is `p = max(pc - (pc - floor) * exp(-sign(x) * abs(x / gamma)^shape), 0)`
#'   with `x = spreadProb + linkOffset` (the fireSense spread link). Its `floor` is `p` at `x = 0`; for `x < 0` it falls to
#'   0, so a cell with a low enough linear predictor cannot burn.
#'   `"powerLawSmooth"` is the same for `x >= 0`; for `x < 0` it is
#'   `lower + (floor - lower) * exp(-((pc - floor) / (floor - lower)) * abs(x / gamma)^shape)` (`floor` if `lower == floor`),
#'   so `p` never falls below the lower asymptote `lower`.
#'   `"richards"` is `p = lower + (pc - lower) / (1 + nu * exp(-B * x))^(1 / nu)` (Gompertz, `lower + (pc - lower) * exp(-exp(-B * x))`,
#'   for `nu = 0`).
#' @param linkPars With `link`: the link's parameters. Either a named numeric
#'   (for `"powerLaw"`: `pc`, `gamma`, `floor` and `shape`; for `"powerLawSmooth"` those and `lower`; for `"richards"`: `pc`,
#'   `lower`, `nu` and `B`), used for every cell, or a
#'   numeric matrix with one row per landscape cell (`terra::ncell(landscape)`) and
#'   those names as column names, so cells can have different parameters (e.g. several
#'   ecological land-fire regions). A cell with `pc = floor = 0` is unburnable.
#' @param linkOffset With `link`: a number added to the linear predictor of every
#'   cell, e.g. a year effect. Default 0. Either one number, or one per element of
#'   `loci`: fire `i` then uses `linkOffset[i]` for every cell it tries to spread into
#'   (a per-fire random effect).
#' @param checkLinkPars Logical, default `TRUE`: check `linkPars` before the spread (no `NA`; for
#'   `"powerLawSmooth"` `lower` between 0 and `floor`; for `"richards"` `nu` 0 or more and `lower` between 0 and `pc`),
#'   one pass over every row of a matrix. A caller that calls `spreadCpp()` many times with one matrix it has already
#'   checked can give `FALSE` to skip it: for a matrix of several million rows the pass costs about as much as the spread.
#'   Invalid parameters are then not detected.
#' @param windSpeed,windDir Optional wind, each a single number, a numeric of
#'   length `terra::ncell(landscape)`, or a congruent `SpatRaster`. `windDir` is
#'   in degrees clockwise from north, the direction the wind blows **from**
#'   (meteorological convention). Speed is in whatever units `windCoef` is
#'   estimated in. `NA` means no wind there.
#' @param windCoef Logit-scale wind coefficient. Default 0 (no wind effect).
#' @param elevation Optional DEM: a `SpatRaster` congruent with `landscape`, or a
#'   numeric of length `terra::ncell(landscape)`. Horizontal and vertical units
#'   must match (e.g., metres), since slope enters as `tan(slope)`, rise over run.
#'   The slope is taken from each cell's 8 neighbours, so there is no slope bias
#'   on the landscape's outer ring of cells, nor next to an `NA` elevation.
#' @param slopeCoef Logit-scale slope coefficient. Default 0 (no slope effect).
#' @param biasX,biasY Optional precomputed bias, e.g. from [spreadBias()]: a
#'   single number or a numeric of length `terra::ncell(landscape)` each (east and
#'   north components). Added to whatever the wind and slope arguments give. Pass
#'   these, and leave the wind and slope arguments at their defaults, to build the
#'   bias once and reuse it across many calls, e.g. in a fitting loop.
#' @param diagonalCorrection Logical, default `FALSE`. With 8 `directions`, a
#'   diagonal neighbour is `sqrt(2)` cell widths away but is reached in one
#'   generation, like an orthogonal one, so fires run ahead along the diagonals
#'   and the lattice adds its own anisotropy (which a fitted wind or slope
#'   coefficient would partly absorb). With `TRUE`, a cell caught diagonally is
#'   claimed at once but, with probability `sqrt(2) - 1`, starts spreading one
#'   generation late, so its expected arrival is `sqrt(2)` generations. Which cells
#'   can burn is unchanged; the shape is rounder. (Scaling the diagonal
#'   probability instead does not work: no constant factor is isotropic across
#'   `spreadProb`.) It draws one extra random number per diagonal catch, so
#'   results differ from `FALSE`. See [spreadShapeCheck()] to measure the
#'   remaining anisotropy, which it roughly halves at moderate to high `spreadProb`.
#'   A fire still below its `minSize` without `minSizeTries` spreads from all its
#'   cells every generation, so its catches are not delayed.
#'
#' @section Directional bias (wind and slope):
#'
#' For a spread from burning cell `i` to neighbour `j`, `qlogis(spreadProb[j])` is
#' shifted by `b_i . u_ij`, the dot product of a bias vector at `i` with the unit
#' vector from `i` to `j`:
#'
#' `b = windCoef * windSpeed * downwind + slopeCoef * tan(slope) * upslope`
#'
#' Each term is `coef * magnitude * cos(theta)`, a von Mises kernel on the logit
#' scale (cf. Alexandridis et al. 2008), so wind and slope combine as vectors, as
#' in the FBP effective-wind-speed approach, while keeping separate estimable
#' coefficients. `spreadProb` of 0 or 1 is unchanged, and jumps (`jumpTries`) are
#' not biased. With no bias the results and the random draws are exactly as
#' without these arguments. The bias and `diagonalCorrection` need square cells.
#' A fire below its `minSize` whose remaining neighbours all have a biased
#' probability below `2^-32` (which practically never catches) counts as stuck.
#'
#' @return A `data.table` keyed on `id`, with integer columns `id`,
#'   `initialLocus` and `indices`, and a logical `active` (always `FALSE`, since
#'   the spread has finished) -- the same shape [spread()] returns for
#'   `returnIndices = TRUE`. When `minSize` is above 1 and `minSizeTries` above 0,
#'   it also carries an attribute `"minSizeTries"`: a `data.table` with one row per
#'   fire (in `loci` order) and columns `id`, `tries` (its rejected attempts) and
#'   `fallback` (`TRUE` if it ran out of tries and used persistence). The
#'   attribute is transient: most `data.table` operations drop it, e.g. subsetting
#'   or `dt[, .N, by = "id"]`, so read it from the returned object straight away,
#'   e.g. `attr(out, "minSizeTries")`.
#'
#' @seealso [spread()], which is slower but far more general.
#' @export
#' @examples
#' if (requireNamespace("terra", quietly = TRUE)) {
#'   r <- terra::rast(terra::ext(0, 100, 0, 100), resolution = 1, vals = 0)
#'   set.seed(1)
#'   out <- spreadCpp(r, loci = c(2500L, 7500L), spreadProb = 0.23,
#'                    maxSize = c(50, 100))
#'   out[, .N, by = "id"]
#' }
spreadCpp <- function(landscape, loci, spreadProb, maxSize = Inf,
                      directions = 8L, iterations = Inf, minSize = 0,
                      jumpTries = 0L, jumpMeanDist = 3, minSizeTries = 100L,
                      stopCells = NULL, stopEvent = NULL, stopAt = NULL,
                      link = NULL, linkPars = NULL, linkOffset = 0,
                      checkLinkPars = TRUE,
                      windSpeed = 0, windDir = 0, windCoef = 0,
                      elevation = NULL, slopeCoef = 0,
                      biasX = 0, biasY = 0, diagonalCorrection = FALSE) {
  numCell <- as.integer(terra::ncell(landscape))
  numCol <- as.integer(terra::ncol(landscape))

  loci <- as.integer(loci)
  if (anyNA(loci)) stop("`loci` must not contain NA.")
  if (.isGridded(spreadProb)) spreadProb <- .gridValuesVec(spreadProb)
  spreadProb <- as.numeric(spreadProb)
  if (!(length(spreadProb) == 1L || length(spreadProb) == numCell)) {
    stop("`spreadProb` must be length 1 or terra::ncell(landscape).")
  }
  maxSize <- as.numeric(maxSize)
  if (!(length(maxSize) == 1L || length(maxSize) == length(loci))) {
    stop("`maxSize` must be length 1 or length(loci).")
  }

  minSize <- as.numeric(minSize)
  if (!(length(minSize) == 1L || length(minSize) == length(loci))) {
    stop("`minSize` must be length 1 or length(loci).")
  }
  if (anyNA(minSize) || any(minSize < 0)) stop("`minSize` must be 0 or more.")
  if (any(minSize > maxSize)) stop("`minSize` must not exceed `maxSize`.")
  if (length(jumpTries) != 1L || is.na(jumpTries) || jumpTries < 0) stop("`jumpTries` must be one number, 0 or more.")
  if (length(jumpMeanDist) != 1L || is.na(jumpMeanDist) || jumpMeanDist <= 0) stop("`jumpMeanDist` must be one positive number.")
  if (length(minSizeTries) != 1L || is.na(minSizeTries) || minSizeTries < 0) stop("`minSizeTries` must be one number, 0 or more.")

  if (is.null(stopCells)) {
    if (!is.null(stopEvent) || !is.null(stopAt))
      stop("`stopEvent` and `stopAt` need `stopCells`.")
    stopCells <- stopEvent <- stopAt <- integer(0)
  } else {
    if (is.null(stopEvent) || is.null(stopAt)) stop("`stopCells` needs `stopEvent` and `stopAt`.")
    stopCells <- as.integer(stopCells)
    stopEvent <- as.integer(stopEvent)
    stopAt <- as.integer(stopAt)
    if (anyNA(stopCells) || any(stopCells < 1L | stopCells > numCell))
      stop("`stopCells` must be cell indices within the landscape.")
    if (length(stopEvent) != length(stopCells)) stop("`stopEvent` must be the same length as `stopCells`.")
    if (anyNA(stopEvent) || any(stopEvent < 1L | stopEvent > length(loci)))
      stop("`stopEvent` must be between 1 and length(loci).")
    if (!(length(stopAt) == 1L || length(stopAt) == length(loci))) stop("`stopAt` must be length 1 or length(loci).")
    if (anyNA(stopAt) || any(stopAt < 1L)) stop("`stopAt` must be 1 or more.")
    stopAt <- rep_len(stopAt, length(loci))
    keep <- !duplicated(data.frame(stopCells, stopEvent))
    stopCells <- stopCells[keep]
    stopEvent <- stopEvent[keep]
  }

  linkId <- 0L
  if (is.null(link)) {
    if (!is.null(linkPars)) stop("`linkPars` needs `link`.")
  } else {
    linkId <- match(link, names(.spreadCppLinks))
    if (length(link) != 1L || is.na(linkId))
      stop("`link` must be NULL or one of ", paste0("\"", names(.spreadCppLinks), "\"", collapse = ", "), ".")
    parNames <- .spreadCppLinks[[linkId]]
    if (is.null(linkPars)) stop("`link = \"", link, "\"` needs `linkPars`: ", paste(parNames, collapse = ", "), ".")
    nms <- if (is.matrix(linkPars)) colnames(linkPars) else names(linkPars)
    miss <- setdiff(parNames, nms)
    if (length(miss)) stop("`linkPars` lacks ", paste(miss, collapse = ", "), " for `link = \"", link, "\"`.")
    if (is.matrix(linkPars)) {
      if (nrow(linkPars) != numCell) stop("A `linkPars` matrix needs one row per cell (", numCell, ").")
      ## a double matrix with exactly these columns is the engine's column-major vector already
      if (!is.double(linkPars) || !identical(colnames(linkPars), parNames))
        linkPars <- linkPars[, parNames, drop = FALSE]
    } else linkPars <- linkPars[parNames]
    if (!is.double(linkPars) || !is.matrix(linkPars)) linkPars <- as.numeric(linkPars)
  }
  if (!(length(linkOffset) %in% c(1L, length(loci))) || !all(is.finite(linkOffset)))
    stop("`linkOffset` must be finite, length 1 or length(loci).")
  bias <- spreadBias(landscape, windSpeed = windSpeed, windDir = windDir,
                     windCoef = windCoef, elevation = elevation, slopeCoef = slopeCoef)
  bias <- .addBias(bias, biasX, biasY, numCell)
  if (!(isTRUE(diagonalCorrection) || isFALSE(diagonalCorrection)))
    stop("`diagonalCorrection` must be TRUE or FALSE.")
  ## the engine takes each neighbour's direction from its row and column offsets, so a cell's sides must be equal
  if (isTRUE(diagonalCorrection) || any(bias$x != 0) || any(bias$y != 0)) {
    rs <- terra::res(landscape)
    if (abs(rs[1] - rs[2]) > 1e-6 * max(rs))
      stop("wind, slope, biasX/biasY and diagonalCorrection need square cells; `landscape` has ",
           rs[1], " x ", rs[2], ".")
  }

  out <- spreadCppEngine(numCol = numCol, numCell = numCell,
                         directions = as.integer(directions),
                         loci = loci, spreadProb = spreadProb,
                         maxSize = maxSize, minSize = minSize,
                         iterations = as.numeric(iterations),
                         jumpTries = as.integer(jumpTries),
                         jumpMeanDist = as.numeric(jumpMeanDist),
                         minSizeTries = as.integer(minSizeTries),
                         stopCells = stopCells, stopEvent = stopEvent, stopAt = stopAt,
                         link = linkId, linkPars = if (is.null(linkPars)) numeric() else linkPars,
                         linkOffset = as.numeric(linkOffset), checkPars = isTRUE(checkLinkPars),
                         biasX = bias$x, biasY = bias$y,
                         diagonalCorrection = isTRUE(diagonalCorrection))

  dt <- data.table::data.table(id = out$id, initialLocus = out$initialLocus,
                               indices = out$indices, active = FALSE)
  data.table::setkeyv(dt, "id")
  if (length(out$tries))
    data.table::setattr(dt, "minSizeTries",
                        data.table::data.table(id = seq_along(loci), tries = out$tries,
                                               fallback = as.logical(out$fallback)))
  dt[]
}

## The links of spreadCpp(link =): their parameters, in the order spreadCppEngine() takes them.
## The position is the engine's link id (rule 10 in src/spread_cpp.cpp).
.spreadCppLinks <- list(powerLaw = c("pc", "gamma", "floor", "shape"),
                        powerLawSmooth = c("pc", "gamma", "floor", "shape", "lower"),
                        richards = c("pc", "lower", "nu", "B"))

#' Directional spread bias from wind and slope
#'
#' Builds the logit-scale bias vector field that [spreadCpp()] uses, so it can be
#' computed once and passed as `biasX`/`biasY` to many calls. See the
#' "Directional bias" section of [spreadCpp()] for the formula and conventions.
#'
#' @inheritParams spreadCpp
#' @return A list with numeric `x` (east) and `y` (north) components, each length 1
#'   (when the bias is uniform) or `terra::ncell(landscape)`.
#' @export
#' @examples
#' if (requireNamespace("terra", quietly = TRUE)) {
#'   r <- terra::rast(terra::ext(0, 100, 0, 100), resolution = 1, vals = 0)
#'   b <- spreadBias(r, windSpeed = 20, windDir = 270, windCoef = 0.05)
#'   out <- spreadCpp(r, loci = 5050L, spreadProb = 0.23, maxSize = 500,
#'                    biasX = b$x, biasY = b$y)
#' }
spreadBias <- function(landscape, windSpeed = 0, windDir = 0, windCoef = 0,
                       elevation = NULL, slopeCoef = 0) {
  numCell <- as.integer(terra::ncell(landscape))
  .chkCoef <- function(x, nm)
    if (length(x) != 1L || !is.numeric(x) || !is.finite(x)) stop("`", nm, "` must be one finite number.")
  .chkCoef(windCoef, "windCoef")
  .chkCoef(slopeCoef, "slopeCoef")
  bx <- 0
  by <- 0

  if (windCoef != 0) {
    if (.isGridded(windSpeed)) windSpeed <- .gridValuesVec(windSpeed)
    if (.isGridded(windDir)) windDir <- .gridValuesVec(windDir)
    windSpeed <- as.numeric(windSpeed)
    windDir <- as.numeric(windDir)
    for (w in list(windSpeed, windDir))
      if (!(length(w) == 1L || length(w) == numCell))
        stop("`windSpeed` and `windDir` must be length 1 or terra::ncell(landscape).")
    ## Inf * 0 is NaN: an infinite bias would make spread certain at right angles to it
    if (any(is.infinite(windSpeed)) || any(is.infinite(windDir)))
      stop("`windSpeed` and `windDir` must be finite (or NA, for no wind).")
    ## wind blowing FROM windDir goes TO windDir + 180
    rad <- (windDir + 180) * pi / 180
    bx <- bx + windCoef * windSpeed * sin(rad)
    by <- by + windCoef * windSpeed * cos(rad)
  }

  if (slopeCoef != 0) {
    if (is.null(elevation)) stop("`slopeCoef` needs `elevation`.")
    if (!inherits(elevation, "SpatRaster")) {
      if (.isGridded(elevation)) elevation <- terra::rast(elevation)
      else {
        if (length(elevation) != numCell)
          stop("`elevation` must be a SpatRaster or length terra::ncell(landscape).")
        elevation <- terra::rast(landscape, nlyrs = 1, vals = as.numeric(elevation))
      }
    }
    ## same number of cells is not enough: another resolution gives another slope
    if (!isTRUE(terra::compareGeom(terra::rast(landscape), elevation, stopOnError = FALSE)))
      stop("`elevation` must have the geometry of `landscape` (extent, rows and columns).")
    if (any(is.infinite(terra::values(elevation, mat = FALSE))))
      stop("`elevation` must be finite (or NA).")
    ## terra aspect is the downslope direction, clockwise from north; upslope is + 180
    ta <- terra::terrain(elevation, v = c("slope", "aspect"), unit = "radians")
    sl <- terra::values(ta[["slope"]], mat = FALSE)
    asp <- terra::values(ta[["aspect"]], mat = FALSE) + pi
    mag <- tan(sl)
    gx <- mag * sin(asp)
    gy <- mag * cos(asp)
    gx[is.na(gx)] <- 0                   # flat cells, edges
    gy[is.na(gy)] <- 0
    bx <- bx + slopeCoef * gx
    by <- by + slopeCoef * gy
  }

  bx[is.na(bx)] <- 0
  by[is.na(by)] <- 0
  if (length(bx) != length(by)) {        # one per cell, the other uniform
    bx <- rep_len(bx, numCell)
    by <- rep_len(by, numCell)
  }
  list(x = as.numeric(bx), y = as.numeric(by))
}

## add user-supplied biasX/biasY to a spreadBias() result
.addBias <- function(bias, biasX, biasY, numCell) {
  for (b in list(biasX, biasY))
    if (!(is.numeric(b) || all(is.na(b))) || !(length(b) == 1L || length(b) == numCell))
      stop("`biasX` and `biasY` must be numeric, length 1 or terra::ncell(landscape).")
  biasX <- as.numeric(biasX)
  biasY <- as.numeric(biasY)
  ## Inf * 0 is NaN: an infinite bias would make spread certain at right angles to it
  if (any(is.infinite(biasX)) || any(is.infinite(biasY)))
    stop("`biasX` and `biasY` must be finite (or NA, for no bias).")
  ## NA adds nothing; it does not remove the wind and slope bias there
  biasX[is.na(biasX)] <- 0
  biasY[is.na(biasY)] <- 0
  x <- bias$x + biasX
  y <- bias$y + biasY
  if (length(x) != length(y)) {
    x <- rep_len(x, numCell)
    y <- rep_len(y, numCell)
  }
  ## finite parts can still overflow (e.g. windCoef * windSpeed)
  if (!all(is.finite(x)) || !all(is.finite(y)))
    stop("the bias is not finite: wind, slope and biasX/biasY together overflow.")
  list(x = x, y = y)
}

#' Measure lattice anisotropy of spreadCpp() fires
#'
#' Burns many fires with no wind or slope on a homogeneous landscape, all from
#' the centre, and compares how far they reach along the axes (N, S, E, W) with
#' how far they reach along the diagonals. An isotropic process gives a ratio
#' near 1; uncorrected 8-neighbour spread gives a ratio above 1 (diagonals run
#' ahead). Use it to judge `diagonalCorrection` before relying on fitted wind or
#' slope coefficients.
#'
#' Reach in a direction is the largest distance, in cell widths, of any burned
#' cell within `halfAngle` degrees of that direction, averaged over fires.
#'
#' @param spreadProb Probability of spread; near the percolation threshold the
#'   shapes are rough, well above it they are compact. Try a few values.
#' @param diagonalCorrection Passed to [spreadCpp()].
#' @param nFires Number of fires.
#' @param maxSize Cells per fire; the landscape is sized so fires stay inside it.
#' @param halfAngle Half-width of each direction's wedge, in degrees.
#' @param directions 4 or 8.
#' @return A one-row `data.frame`: `axisReach`, `diagReach` (mean over fires),
#'   `ratio` (`diagReach / axisReach`) and its bootstrap 95% interval `lo`, `hi`.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("terra", quietly = TRUE)) {
#'   set.seed(1)
#'   rbind(off = spreadShapeCheck(0.6, diagonalCorrection = FALSE),
#'         on  = spreadShapeCheck(0.6, diagonalCorrection = TRUE))
#' }
#' }
spreadShapeCheck <- function(spreadProb = 0.3, diagonalCorrection = FALSE,
                             nFires = 100, maxSize = 3000, halfAngle = 10,
                             directions = 8L) {
  if (length(maxSize) != 1L || !is.finite(maxSize) || maxSize < 1)
    stop("`maxSize` must be one finite number, 1 or more: it sets the size of the landscape.")
  side <- 2L * as.integer(ceiling(sqrt(maxSize) * 2)) + 1L
  r <- terra::rast(nrows = side, ncols = side, xmin = 0, xmax = side,
                   ymin = 0, ymax = side, vals = 0)
  ctr <- as.integer(terra::cellFromRowCol(r, (side + 1L) / 2L, (side + 1L) / 2L))
  c0 <- terra::xyFromCell(r, ctr)
  one <- function() {
    o <- spreadCpp(r, loci = ctr, spreadProb = spreadProb, maxSize = maxSize,
                   directions = directions, diagonalCorrection = diagonalCorrection)
    xy <- terra::xyFromCell(r, o$indices)
    dx <- xy[, 1] - c0[1]
    dy <- xy[, 2] - c0[2]
    d <- sqrt(dx^2 + dy^2)
    ang <- atan2(dy, dx) * 180 / pi
    reach <- function(centres) {
      dev <- abs(((outer(ang, centres, "-") + 180) %% 360) - 180)
      m <- d * (apply(dev, 1, min) <= halfAngle)
      max(c(0, m))
    }
    c(axis = reach(c(0, 90, 180, 270)), diag = reach(c(45, 135, 225, 315)))
  }
  res <- vapply(seq_len(nFires), function(i) one(), numeric(2))
  res <- res[, res["axis", ] > 0, drop = FALSE]
  if (!ncol(res))
    stop("no fire spread along an axis: raise `spreadProb`.")
  ratio <- function(idx) mean(res["diag", idx]) / mean(res["axis", idx])
  boots <- vapply(1:500, function(i) ratio(sample.int(ncol(res), replace = TRUE)), numeric(1))
  data.frame(axisReach = mean(res["axis", ]), diagReach = mean(res["diag", ]),
             ratio = ratio(seq_len(ncol(res))),
             lo = unname(stats::quantile(boots, 0.025)),
             hi = unname(stats::quantile(boots, 0.975)))
}

## Hand-off from spread() and spread2() to spreadCpp(), used when
## `options(spades.useSpreadCpp = TRUE)`. `unsupported` names the arguments
## of the call that spreadCpp() cannot honour; with any, the caller carries on
## with its own algorithm, and says so once per session.
.useSpreadCpp <- function(fn, unsupported) {
  if (!isTRUE(getOption("spades.useSpreadCpp"))) return(FALSE)
  if (length(unsupported)) {
    if (!isTRUE(.pkgEnv$spreadCppFallbackMessaged)) {
      message("options(spades.useSpreadCpp = TRUE), but ", fn, "() was called with ",
              paste0("`", unsupported, "`", collapse = ", "), ", which spreadCpp() does not ",
              "support; using ", fn, "(). This message is shown once per session.")
      .pkgEnv$spreadCppFallbackMessaged <- TRUE
    }
    return(FALSE)
  }
  TRUE
}

## TRUE unless `x` is a single NA, the "not used" default of many spread arguments
.notNA <- function(x) !(is.atomic(x) && length(x) == 1L && is.na(x))

.spreadViaCpp <- function(landscape, loci, spreadProb, maxSize, exactSizes,
                          directions, iterations, returnIndices) {
  if (anyNA(loci)) loci <- middlePixel(landscape)
  ## as spread(): an all-NA maxSize is no cap, and a fractional one is rounded down
  maxSize <- if (all(is.na(maxSize))) Inf else floor(maxSize)
  out <- spreadCpp(landscape, loci = loci, spreadProb = spreadProb, maxSize = maxSize,
                   minSize = if (isTRUE(exactSizes)) maxSize else 0, minSizeTries = 0L,
                   directions = directions, iterations = iterations)
  if (returnIndices == 1) return(out)
  if (returnIndices == 2) return(out$indices)
  landscape[] <- 0
  landscape[out$indices] <- out$id
  landscape
}

.spread2ViaCpp <- function(landscape, start, spreadProb, asRaster, maxSize, exactSize,
                           directions, iterations, maxRetriesPerID) {
  if (!is.null(exactSize)) maxSize <- exactSize
  ## as spread2(): any NA in maxSize (or exactSize) means no cap and no exact size for
  ## every event, and sizes are rounded down to whole cells
  maxSize <- if (anyNA(maxSize)) Inf else floor(maxSize)
  minSize <- if (is.null(exactSize) || anyNA(exactSize)) 0 else maxSize
  ## spread2() jumps on every 10th of its `maxRetriesPerID` retries
  out <- spreadCpp(landscape, loci = start, spreadProb = spreadProb, maxSize = maxSize,
                   minSize = minSize, minSizeTries = 0L, jumpTries = maxRetriesPerID %/% 10,
                   directions = directions, iterations = iterations)
  dt <- data.table::data.table(initialPixels = out$initialLocus, pixels = out$indices,
                               state = "inactive")
  if (!isTRUE(asRaster)) return(dt)
  ras <- if (inherits(landscape, "Raster")) raster::raster(landscape) else terra::rast(landscape)
  ras[dt$pixels] <- out$id
  data.table::setattr(ras, "pixel", dt)
  ras
}
