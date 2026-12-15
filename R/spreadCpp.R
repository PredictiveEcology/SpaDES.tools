utils::globalVariables(c("id"))

#' Stochastic outward spread, implemented in C++
#'
#' A fast, deliberately narrow alternative to [spread()] for the common case: a
#' per-cell probability of being spread to, one or more starting cells, an
#' optional per-event maximum size, and cell indices back.
#'
#' @section The rules it follows:
#'
#' * **Growth happens in generations.** The cells that caught in one generation
#'   are the only ones that try to spread in the next, so events grow outwards
#'   and an event's extent is tied to how many generations it has had (with
#'   `persistence`, a cell may also stay active).
#' * **One draw per (active cell, unreached neighbour) pair**, compared against
#'   `spreadProb` **of the neighbour**, not of the cell doing the spreading. A
#'   cell with `k` active neighbours therefore catches with probability
#'   `1 - (1 - p)^k` in that generation, exactly as in [spread()].
#' * **A cell belongs to exactly one event, and is never spread to twice.** Once
#'   a cell has caught it is never reconsidered. Active cells are visited in a
#'   random order within a generation, so when two events reach the same cell
#'   neither is systematically favoured. With `allowOverlap = TRUE` this holds
#'   per event instead: events do not block each other (see `allowOverlap`).
#' * **An event stops at its own `maxSize` and never exceeds it.** [spread()] adds
#'   a whole generation and then randomly drops the excess; `spreadCpp()` stops
#'   on the boundary, which lands on `maxSize` exactly.
#' * **`NA` in `spreadProb` means unreachable**, as in [spread()].
#' * **A spread stopped by `iterations` can be continued** by giving its output
#'   back as `spreadState`, as with [spread()]; see `spreadState`.
#'
#' @section Limitations:
#'
#' `spreadCpp()` is deliberately narrow. It covers one case -- a per-cell
#' probability of being spread to, one or more ignitions, an optional per-event
#' size cap -- and takes only the arguments listed above. Every other argument
#' [spread()] accepts is **unsupported, and passing one is an error rather than
#' being silently ignored**:
#'
#' \describe{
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
#'     that an event which reaches its cap stops there.}
#'   \item{`mask`}{Not supported. Use `NA` (or 0) in `spreadProb` to make cells
#'     unreachable.}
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
#' 1.44M-cell landscape the two produce the same total reached area (Wilcoxon
#' `p = 0.34`) and the same event-size distribution (Kolmogorov-Smirnov
#' `p = 0.56`), with quantiles within 7% of each other from the 10th percentile
#' to the 99th.
#'
#' @section Performance:
#'
#' Roughly 2x faster than [spread()] across a range of event regimes: 1.6-2.4x
#' over nine scenarios spanning 596 to 188,762 reached cells and landscapes from
#' 0.36M to 9M cells, median 2.1x.
#'
#' **The ratio understates the benefit on the expensive calls, so judge it in
#' seconds.** Across those nine scenarios the speedup RATIO falls slightly as more
#' is reached (correlation -0.37 with reached cells) while the seconds saved rise
#' steeply (correlation +0.95). The scenario with the lowest ratio, 161,701 reached
#' cells at 1.58x, saves 0.048 s per call -- 24 times more than the 2.00x scenario
#' at the other end, which saves 0.002 s. On real fire-model fits the same holds:
#' two landscapes whose ratios differ by 30% (1.44x and 1.88x) save almost
#' identical wall time per objective evaluation (9.5 s and 9.6 s).
#'
#' **The gain depends on what fraction of the landscape is reached, and it can vanish.**
#' The per-cell state is allocated once per call and costs the same in both
#' implementations, so it is pure overhead that neither avoids; what `spreadCpp()`
#' makes cheaper is the spreading itself. When almost nothing is reached, that
#' overhead dominates and there is nothing left to win. Measured on one landscape
#' of ~8.4M cells: with 0.13% of it reached, `spreadCpp()` was no faster at all
#' (0.95x), where scenarios reaching 0.7% and 4.2% of their landscapes gave 2.1x
#' and 2.4x.
#'
#' The same allocation makes cost grow with `landscape` size even when the events
#' do not: holding the events fixed, going from 1.44M to 9M cells costs an extra
#' 0.035 s per call. So if the events occupy a small part of a large landscape,
#' crop first and map the indices back -- that both speeds up the call and
#' restores the advantage. Cropping 1.44M to 300k cells is worth about 30%.
#'
#' @param landscape A `SpatRaster`; only its geometry (number of columns and
#'   cells) is used.
#' @param loci Integer vector of starting cell indices, one per event.
#' @param spreadProb Numeric of length 1 or `terra::ncell(landscape)`, or a
#'   `SpatRaster` or `RasterLayer` congruent with `landscape`: the probability
#'   that a cell is spread to.
#' @param maxSize Numeric of length 1 or `length(loci)`: the largest number of
#'   cells each event may reach. `Inf` (the default) means no limit.
#' @param directions 4 or 8. Default 8.
#' @param iterations Maximum number of generations. Default `Inf`.
#' @param minSize Numeric of length 1 or `length(loci)`: a size each event reaches
#'   before the normal generation rule applies. While an event has fewer than
#'   `minSize` cells, all of its active cells stay active from one generation to
#'   the next (persistence) and draw again, with the same `spreadProb`, against
#'   their still-unreached neighbours, so the event grows into a patch shaped by
#'   `spreadProb` rather than dying out early. The generation that reaches
#'   `minSize` stops there, exactly. The next generation spreads from every cell
#'   of the patch that still has an unreached, reachable neighbour (its perimeter),
#'   not only from the cells that caught last; after that only the cells that
#'   caught in the last generation spread, as usual. An event under `minSize` with no unreached
#'   neighbour whose `spreadProb` is above 0 (and not `NA`) stops where it is, and
#'   so does one that catches nothing for 1000 generations in a row, with a warning:
#'   a very low `spreadProb` makes `minSize` unlikely. Must not exceed `maxSize`.
#'   The default, 0, is the behaviour without it, with the same random draws. Used to start every escaped fire at
#'   the escape size, e.g. `minSize = 9` cells for 50 ha at 5.76-ha cells.
#' @param jumpTries Integer, default 0 (off). Only for an event that is still under
#'   `minSize` and stuck -- none of its active cells has an unreached neighbour
#'   with `spreadProb` above 0, or it has caught nothing for 1000 generations --
#'   up to `jumpTries` attempts are made to jump: a random cell of the event, a
#'   distance drawn from an exponential with mean `jumpMeanDist`, truncated to
#'   1.5-20 cells so it clears the adjacent ring, and a uniform direction. A
#'   target off the landscape, already reached or unreachable is rejected;
#'   otherwise it catches with its `spreadProb`. The first success joins the
#'   event and the event keeps growing from all its cells. If every attempt fails
#'   the event stops where it is. With 0 no extra random draws
#'   are made. This is a fixed rule for events trapped in small patches, not a
#'   fitted spotting process; spotting tied to fire weather is future work.
#' @param jumpMeanDist Mean jump distance in cells (see `jumpTries`). Default 3.
#' @param minSizeTries Integer, default 100. With `minSize` above 1, `minSize` is
#'   reached by rejection rather than persistence: each event spreads normally
#'   from its one ignition cell, and an event that dies below `minSize` is undone
#'   (its cells freed, its rows dropped) and started again from its ignition cell,
#'   up to `minSizeTries` times. An event that reaches `minSize` is kept and goes on
#'   uncut, so its size, shape and active front are those of an event that got
#'   there under its own `spreadProb` -- a sample from the events that reach
#'   `minSize`. After `minSizeTries` rejections the event falls back to the
#'   persistence rule of `minSize` (and `jumpTries`) from its ignition cell. The
#'   expected number of tries per event is 1 / P(reaching `minSize`), so a low
#'   `spreadProb` or a small reachable patch costs more; the result carries an
#'   attribute `"minSizeTries"`, a `data.table` with each event's `id`, its
#'   rejected `tries`, and whether it used the `fallback`. `minSizeTries = 0`
#'   gives persistence alone (the behaviour before this argument existed, with the
#'   same random draws). Without `minSize` it has no effect.
#' @param stopCells,stopEvent,stopAt Optional per-event stop rule; all `NULL`
#'   (the default) leaves the results and the random numbers used exactly as
#'   without them. `stopCells` is a vector of cell indices (indexed like `loci`),
#'   `stopEvent` the same length: the event (an index into `loci`, 1-based) each
#'   stop cell belongs to, and `stopAt` an integer of length 1 or `length(loci)`:
#'   the number of an event's own stop cells at which it stops. A cell may be a
#'   stop cell of several events, and repeated (cell, event) pairs count once. Only
#'   an event's own stop cells count towards its `stopAt`, and an event with no stop
#'   cells never stops by this rule. The event stops the moment it reaches its
#'   `stopAt`-th stop cell, in the middle of a generation, in the same way as at
#'   `maxSize`: the cells already reached stay reached and the other events carry
#'   on. It interacts with `minSize` and `jumpTries` as `maxSize` does: an event
#'   that has stopped is never pushed on to `minSize` or made to jump, and a try
#'   rejected under `minSizeTries` is undone with its count. The ignition cell
#'   counts if it is a stop cell. Giving `stopCells` needs `stopEvent` and
#'   `stopAt`.
#' @param link `NULL` (the default) or the name of a link: `"powerLaw"`,
#'   `"powerLawSmooth"` or `"richards"`. With a link, `spreadProb` is a linear predictor (`NA` still
#'   means unreachable), and the probability of a cell is computed from it only
#'   when an event reaches the cell, so a large landscape costs only the cells the
#'   events probe rather than a full probability vector per call. The starting
#'   cells (`loci`) have probability 1. For the same seed the cells reached are
#'   exactly those of `spreadProb = <the link applied to every cell>` with
#'   `spreadProb[loci] <- 1`.
#'   `"powerLaw"` is `p = max(pc - (pc - floor) * exp(-sign(x) * abs(x / gamma)^shape), 0)`
#'   with `x = spreadProb + linkOffset` (the fireSense spread link). Its `floor` is `p` at `x = 0`; for `x < 0` it falls to
#'   0, so a cell with a low enough linear predictor cannot be reached.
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
#'   ecological land-fire regions). A cell with `pc = floor = 0` is unreachable.
#' @param linkOffset With `link`: a number added to the linear predictor of every
#'   cell, e.g. a year effect. Default 0. Either one number, or one per element of
#'   `loci`: event `i` then uses `linkOffset[i]` for every cell it tries to spread into
#'   (a per-event random effect).
#' @param checkLinkPars Logical, default `TRUE`: check `linkPars` before the spread (no `NA`; for
#'   `"powerLawSmooth"` `lower` between 0 and `floor`; for `"richards"` `nu` 0 or more and `lower` between 0 and `pc`),
#'   one pass over every row of a matrix. A caller that calls `spreadCpp()` many times with one matrix it has already
#'   checked can give `FALSE` to skip it: for a matrix of several million rows the pass costs about as much as the spread.
#'   Invalid parameters are then not detected.
#' @param persistence The probability that a cell that was active in a generation
#'   stays active for the next, so it tries again to spread into its unreached
#'   neighbours (as [spread()]'s `persistence`). One number, one per landscape cell,
#'   or a raster congruent with `landscape`. A cell stops persisting when its event is
#'   full or it has no unreached, reachable neighbour left. An event under `minSize`
#'   already keeps all its cells active, so it is not applied there. Default 0
#'   (none), with no extra random draws.
#' @param spreadProbLater Like `spreadProb`, used from the second generation on
#'   (counted across resumed calls); `spreadProb` is then used only for the first.
#'   Default `NULL`: `spreadProb` throughout. With `link`, it is a linear predictor
#'   too.
#' @param spreadState The output of an earlier `spreadCpp()` call that stopped
#'   because of `iterations`, to continue that spread instead of starting one from
#'   `loci` (give one or the other). The cells already reached keep their events, the
#'   active cells spread next, and `iterations` counts the generations of this call.
#'   The output's attribute `"spreadCppState"` holds the rest of the state (the
#'   generation count, each event's cap and `minSize` progress, the order of the
#'   active cells and of those `diagonalCorrection` holds back): with it, one call and the same spread in several calls reach the
#'   same cells for the same seed. Without it (most `data.table` operations drop it)
#'   the spread still continues, from the active cells in row order, counting the
#'   earlier calls as one generation, and an event under `minSize` continues by
#'   persistence. The events keep their `id`s; arguments given per event (`maxSize`,
#'   `minSize`, `stopAt`, `linkOffset`, and `stopEvent`'s event numbers) follow the
#'   events in `id` order. A smaller `maxSize` or `minSize` than before applies; a
#'   larger one does not.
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
#' @param allowOverlap Logical, default `FALSE`. With `TRUE`, events do not
#'   interact: an event never reaches a cell twice, but it may reach a cell that
#'   another event has reached, as in [spread()] and [spread2()] with
#'   `allowOverlap = TRUE`. Each event then spreads as if it were the only one,
#'   with all the other arguments applied to it as usual, and the output has one
#'   row per event and cell, so a cell can appear under several `id`s. Two events
#'   given the same starting cell both spread. The events are run one after
#'   another, so for the same seed the cells reached differ from those of
#'   `FALSE`, except with a single event, which reaches the same cells either
#'   way. With `link`, the starting cells of every event have probability 1, as
#'   without overlap. With `stopCells`, each event that has stop cells costs one
#'   pass over the landscape. A spread with overlapping events continues (with
#'   `spreadState`) only with `allowOverlap = TRUE`; because the events run one
#'   after another, a spread of several events continued this way reaches other
#'   cells than one call for the same seed (with the same probabilities).
#' @param diagonalCorrection Logical, default `FALSE`. With 8 `directions`, a
#'   diagonal neighbour is `sqrt(2)` cell widths away but is reached in one
#'   generation, like an orthogonal one, so events run ahead along the diagonals
#'   and the lattice adds its own anisotropy (which a fitted wind or slope
#'   coefficient would partly absorb). With `TRUE`, a cell caught diagonally is
#'   claimed at once but, with probability `sqrt(2) - 1`, starts spreading one
#'   generation late, so its expected arrival is `sqrt(2)` generations. Which cells
#'   can be reached is unchanged; the shape is rounder. (Scaling the diagonal
#'   probability instead does not work: no constant factor is isotropic across
#'   `spreadProb`.) It draws one extra random number per diagonal catch, so
#'   results differ from `FALSE`. See [spreadShapeCheck()] to measure the
#'   remaining anisotropy, which it roughly halves at moderate to high `spreadProb`.
#'   An event still below its `minSize` without `minSizeTries` spreads from all its
#'   cells every generation, so its catches are not delayed.
#'
#' @section Directional bias (wind and slope):
#'
#' For a spread from active cell `i` to neighbour `j`, `qlogis(spreadProb[j])` is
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
#' An event below its `minSize` whose remaining neighbours all have a biased
#' probability below `2^-32` (which practically never catches) counts as stuck.
#'
#' @return A `data.table` keyed on `id`, with integer columns `id`,
#'   `initialLocus` and `indices`, and a logical `active`: `TRUE` for the cells
#'   that would spread in the next generation, when `iterations` stopped the spread
#'   early, otherwise always `FALSE` -- the same shape [spread()] returns for
#'   `returnIndices = TRUE`. A spread stopped early also carries the attribute
#'   `"spreadCppState"` (see `spreadState`). When `minSize` is above 1 and `minSizeTries` above 0,
#'   it also carries an attribute `"minSizeTries"`: a `data.table` with one row per
#'   event (in `loci` order) and columns `id`, `tries` (its rejected attempts) and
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
                      checkLinkPars = TRUE, persistence = 0, spreadProbLater = NULL,
                      spreadState = NULL,
                      windSpeed = 0, windDir = 0, windCoef = 0,
                      elevation = NULL, slopeCoef = 0,
                      biasX = 0, biasY = 0, diagonalCorrection = FALSE,
                      allowOverlap = FALSE) {
  numCell <- as.integer(terra::ncell(landscape))
  if (!(isTRUE(allowOverlap) || isFALSE(allowOverlap)))
    stop("`allowOverlap` must be TRUE or FALSE.")
  numCol <- as.integer(terra::ncol(landscape))

  resume <- list()
  if (!is.null(spreadState)) {
    if (!missing(loci) && !is.null(loci))
      stop("Give `loci` or `spreadState`, not both: a resumed spread continues the events in `spreadState`.")
    resume <- .spreadCppResume(spreadState)
    if (!allowOverlap && anyDuplicated(resume$cell))
      stop("`spreadState` has cells reached by more than one event: continue it with `allowOverlap = TRUE`.")
    loci <- resume$loci
    eventIds <- resume$ids
    resume$loci <- resume$ids <- NULL
  }
  loci <- as.integer(loci)
  if (anyNA(loci)) stop("`loci` must not contain NA.")
  if (.isGridded(spreadProb)) spreadProb <- .gridValuesVec(spreadProb)
  spreadProb <- as.numeric(spreadProb)
  if (!(length(spreadProb) == 1L || length(spreadProb) == numCell)) {
    stop("`spreadProb` must be length 1 or terra::ncell(landscape).")
  }
  if (!is.null(spreadProbLater)) {
    if (.isGridded(spreadProbLater)) spreadProbLater <- .gridValuesVec(spreadProbLater)
    spreadProbLater <- as.numeric(spreadProbLater)
    if (!(length(spreadProbLater) == 1L || length(spreadProbLater) == numCell))
      stop("`spreadProbLater` must be length 1 or terra::ncell(landscape).")
  }
  if (identical(persistence, 0)) {
    persistence <- numeric()                         # the default: none, no extra draws
  } else {
    if (.isGridded(persistence)) persistence <- .gridValuesVec(persistence)
    persistence <- as.numeric(persistence)
    if (!(length(persistence) == 1L || length(persistence) == numCell))
      stop("`persistence` must be length 1 or terra::ncell(landscape).")
    if (any(persistence < 0 | persistence > 1, na.rm = TRUE))
      stop("`persistence` must be between 0 and 1.")
    if (!any(persistence > 0, na.rm = TRUE)) persistence <- numeric()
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

  engine <- function(spreadProb, iterations, resume)
    spreadCppEngine(numCol = numCol, numCell = numCell,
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
                    persistence = persistence, resume = if (length(resume)) resume,
                    biasX = bias$x, biasY = bias$y,
                    diagonalCorrection = isTRUE(diagonalCorrection),
                    allowOverlap = allowOverlap)
  if (is.null(spreadProbLater)) {
    out <- engine(spreadProb, iterations, resume)
  } else if (length(resume) && resume$iterations >= 1) {
    out <- engine(spreadProbLater, iterations, resume)       # past generation 1 already
  } else {
    ## generation 1 with spreadProb, then the same spread continued (rule 13 in
    ## src/spread_cpp.cpp) with spreadProbLater; the engine has no switch of its own
    out <- engine(spreadProb, min(iterations, 1), resume)
    if ((length(out$actCells) || length(out$late)) && iterations > 1) {
      capped <- out$capped
      out <- engine(spreadProbLater, iterations - 1,
                    list(event = out$id, cell = out$indices, active = out$actCells,
                         iterations = out$iterations, cap = out$cap, floor = out$floor,
                         tries = out$tries, rejecting = out$rejecting, fallback = out$fallback,
                         late = out$late, stuck = out$stuck, idle = out$idle,
                         activeEvent = out$actEvents, lateEvent = out$lateEvents))
      out$capped <- out$capped + capped
    }
  }
  if (isTRUE(out$capped > 0))
    warning(out$capped, " event(s) under `minSize` caught nothing for 1000 generations and stopped there; ",
            "`spreadProb` is probably too low for `minSize` to be likely.", call. = FALSE)

  ids <- if (length(resume)) eventIds[out$id] else out$id
  dt <- data.table::data.table(id = ids, initialLocus = out$initialLocus,
                               indices = out$indices,
                               active = if (length(out$active)) out$active else FALSE)
  data.table::setkeyv(dt, "id")
  if (length(out$tries))
    data.table::setattr(dt, "minSizeTries",
                        data.table::data.table(id = if (length(resume)) eventIds else seq_along(loci),
                                               tries = out$tries,
                                               fallback = as.logical(out$fallback)))
  if (length(out$actCells) || length(out$late)) {  # stopped by `iterations`: what a resume needs (rule 13)
    st <- list(id = if (length(resume)) eventIds else seq_along(loci),
               initialLocus = loci, iterations = out$iterations,
               active = out$actCells, cap = out$cap, floor = out$floor,
               tries = out$tries, rejecting = out$rejecting, fallback = out$fallback,
               late = out$late, stuck = out$stuck, idle = out$idle)
    if (allowOverlap) {             # rule 16: a cell can be active in several events
      st$activeEvent <- out$actEvents
      st$lateEvent <- out$lateEvents
    }
    data.table::setattr(dt, "spreadCppState", st)
  }
  dt[]
}

## spreadCpp(spreadState =): the engine's `resume` list (rule 13 in src/spread_cpp.cpp), plus
## `loci` (each event's ignition cell) and `ids` (the events' ids, sorted; the engine numbers
## them 1, 2, ... in this order).
.spreadCppResume <- function(spreadState) {
  need <- c("id", "initialLocus", "indices", "active")
  if (!is.data.frame(spreadState) || !all(need %in% names(spreadState)))
    stop("`spreadState` must be a data.table with columns ", paste(need, collapse = ", "),
         ", e.g. the output of an earlier spreadCpp() or spread() call.")
  ids <- sort(unique(spreadState$id))
  event <- match(spreadState$id, ids)
  loci <- spreadState$initialLocus[match(ids, spreadState$id)]
  st <- attr(spreadState, "spreadCppState")
  ## the state is for these events and these cells only if nothing was dropped or added
  ok <- is.list(st) && identical(as.integer(st$id), as.integer(ids)) &&
    identical(as.integer(st$initialLocus), as.integer(loci)) &&
    setequal(c(st$active, st$late), spreadState$indices[spreadState$active])
  none <- numeric()
  cell <- as.integer(spreadState$indices)
  ## the event of each active and late cell, which only `allowOverlap` needs (a cell can be in
  ## several events); a state without them is from a spread without overlap, where a cell's
  ## row gives its event
  if (ok) {
    activeEvent <- st$activeEvent %||% event[match(st$active, cell)]
    lateEvent <- st$lateEvent %||% event[match(st$late, cell)]
  } else {
    activeEvent <- event[spreadState$active]
    lateEvent <- integer()
  }
  list(loci = loci, ids = ids, event = event, cell = cell,
       active = if (ok) as.integer(st$active) else as.integer(spreadState$indices[spreadState$active]),
       iterations = if (ok) as.numeric(st$iterations) else 1,
       cap = if (ok) as.numeric(st$cap) else none, floor = if (ok) as.numeric(st$floor) else none,
       tries = if (ok) as.integer(st$tries) else integer(),
       rejecting = if (ok) as.integer(st$rejecting) else integer(),
       fallback = if (ok) as.integer(st$fallback) else integer(),
       late = if (ok) as.integer(st$late) else integer(),
       stuck = if (ok) as.numeric(st$stuck) else none,
       idle = if (ok) as.integer(st$idle) else integer(),
       activeEvent = as.integer(activeEvent), lateEvent = as.integer(lateEvent))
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

#' Measure lattice anisotropy of spreadCpp() events
#'
#' Runs many events with no wind or slope on a homogeneous landscape, all from
#' the centre, and compares how far they reach along the axes (N, S, E, W) with
#' how far they reach along the diagonals. An isotropic process gives a ratio
#' near 1; uncorrected 8-neighbour spread gives a ratio above 1 (diagonals run
#' ahead). Use it to judge `diagonalCorrection` before relying on fitted wind or
#' slope coefficients.
#'
#' Reach in a direction is the largest distance, in cell widths, of any reached
#' cell within `halfAngle` degrees of that direction, averaged over events.
#'
#' @param spreadProb Probability of spread; near the percolation threshold the
#'   shapes are rough, well above it they are compact. Try a few values.
#' @param diagonalCorrection Passed to [spreadCpp()].
#' @param nEvents Number of events.
#' @param maxSize Cells per event; the landscape is sized so events stay inside it.
#' @param halfAngle Half-width of each direction's wedge, in degrees.
#' @param directions 4 or 8.
#' @return A one-row `data.frame`: `axisReach`, `diagReach` (mean over events),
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
                             nEvents = 100, maxSize = 3000, halfAngle = 10,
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
  res <- vapply(seq_len(nEvents), function(i) one(), numeric(2))
  res <- res[, res["axis", ] > 0, drop = FALSE]
  if (!ncol(res))
    stop("no event spread along an axis: raise `spreadProb`.")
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

## The spreadCpp() arguments that spread() and spread2() pass on as given, through `...`, when
## the call goes to spreadCpp(); the others they set from their own arguments. Read from
## spreadCpp()'s formals, so a new spreadCpp() argument passes through without a change here;
## kept after the first call (computing it costs about 20 microseconds).
.spreadCppPassArgs <- function()
  .pkgEnv$spreadCppPassArgs %||% (.pkgEnv$spreadCppPassArgs <- setdiff(
    names(formals(spreadCpp)),
    c("landscape", "loci", "spreadProb", "maxSize", "directions", "iterations", "spreadState",
      "allowOverlap")))

## The spreadCpp() arguments in `dots`, a caller's list(...). When the call is not going to
## spreadCpp() (`toCpp` FALSE), they cannot take effect: warn once per session.
.spreadCppDots <- function(fn, dots, toCpp) {
  cppArgs <- dots[names(dots) %in% .spreadCppPassArgs()]
  if (!toCpp && length(cppArgs) && !isTRUE(.pkgEnv$spreadCppArgsWarned)) {
    warning(fn, "() was called with ", paste0("`", names(cppArgs), "`", collapse = ", "),
            ", which only spreadCpp() uses, but the call is not going to spreadCpp() ",
            "(see ?", fn, ", section 'Using spreadCpp() instead'); ignored. ",
            "This warning is shown once per session.", call. = FALSE)
    .pkgEnv$spreadCppArgsWarned <- TRUE
  }
  cppArgs
}

## TRUE unless `x` is a single NA, the "not used" default of many spread arguments
.notNA <- function(x) !(is.atomic(x) && length(x) == 1L && is.na(x))

## spread()'s and spread2()'s checks of `probs` (spreadProb, spreadProbLater), which a call
## handed to spreadCpp() would otherwise skip: the length always, as it costs nothing, and the
## range unless `range` is FALSE (skipChecks or quick; or `link`, where spreadProb is a
## linear predictor, not a probability).
.checkSpreadProbs <- function(probs, ncells, range = TRUE) {
  for (nm in names(probs)) {
    x <- probs[[nm]]
    if (is.null(x) || !.notNA(x)) next
    if (is.numeric(x) && !(length(x) == 1L || length(x) == ncells))
      stop(nm, " must be length 1 or length terra::ncell(landscape), or a raster", call. = FALSE)
    if (range && !allInRange01(if (.isGridded(x)) .gridValuesVec(x) else as.numeric(x)))
      stop(nm, " is not a probability", call. = FALSE)
  }
}

.spreadViaCpp <- function(landscape, loci, spreadProb, maxSize, exactSizes,
                          directions, iterations, returnIndices, cppArgs = list(),
                          persistence = 0, mask = NA, spreadProbLater = NA_real_,
                          spreadState = NA, allowOverlap = FALSE) {
  resume <- .notNA(spreadState)
  if (!resume && anyNA(loci)) loci <- middlePixel(landscape)
  ## as spread(): an all-NA maxSize is no cap, and a fractional one is rounded down
  maxSize <- if (all(is.na(maxSize))) Inf else floor(maxSize)
  if (isTRUE(exactSizes) && "minSize" %in% names(cppArgs))
    stop("spread(): give `exactSizes = TRUE` or `minSize`, not both.")
  if (!.notNA(spreadProbLater)) spreadProbLater <- NULL
  if (.isGridded(mask)) {
    ## as spread(): a mask cell of 1 cannot be spread to; NA is unreachable in spreadCpp(),
    ## also when spreadProb is a linear predictor (`link`)
    masked <- which(.gridValuesVec(mask) == 1)
    ncells <- terra::ncell(landscape)
    spreadProb <- if (.isGridded(spreadProb)) .gridValuesVec(spreadProb) else rep_len(spreadProb, ncells)
    spreadProb[masked] <- NA
    if (!is.null(spreadProbLater)) {
      spreadProbLater <- if (.isGridded(spreadProbLater)) .gridValuesVec(spreadProbLater) else
        rep_len(spreadProbLater, ncells)
      spreadProbLater[masked] <- NA
    }
  }
  args <- list(landscape, spreadProb = spreadProb, maxSize = maxSize,
               minSize = if (isTRUE(exactSizes)) maxSize else 0, minSizeTries = 0L,
               directions = directions, iterations = iterations,
               persistence = persistence, spreadProbLater = spreadProbLater,
               allowOverlap = allowOverlap)
  if (resume) args$spreadState <- spreadState else args$loci <- loci
  args[names(cppArgs)] <- cppArgs              # the caller's spreadCpp() arguments win
  out <- do.call(spreadCpp, args)
  if (returnIndices == 1) return(out)
  if (returnIndices == 2) return(out$indices)
  landscape[] <- 0
  if (allowOverlap) {
    ## as spread(): a cell holds the sum of the ids of the events that reached it
    out <- out[, list(id = sum(id)), by = "indices"]
  }
  landscape[out$indices] <- out$id
  landscape
}

.spread2ViaCpp <- function(landscape, start, spreadProb, asRaster, maxSize, exactSize,
                           directions, iterations, maxRetriesPerID, cppArgs = list(),
                           allowOverlap = FALSE) {
  if (!is.null(exactSize) && "minSize" %in% names(cppArgs))
    stop("spread2(): give `exactSize` or `minSize`, not both.")
  if (!is.null(exactSize)) maxSize <- exactSize
  ## as spread2(): any NA in maxSize (or exactSize) means no cap and no exact size for
  ## every event, and sizes are rounded down to whole cells
  maxSize <- if (anyNA(maxSize)) Inf else floor(maxSize)
  minSize <- if (is.null(exactSize) || anyNA(exactSize)) 0 else maxSize
  ## spread2() jumps on every 10th of its `maxRetriesPerID` retries
  args <- list(landscape, spreadProb = spreadProb, maxSize = maxSize,
               minSize = minSize, minSizeTries = 0L, jumpTries = maxRetriesPerID %/% 10,
               directions = directions, iterations = iterations, allowOverlap = allowOverlap)
  if (data.table::is.data.table(start)) {
    ## an earlier call's output, to continue: spreadCpp()'s `spreadState`, with its events'
    ## ids (the order of the first call's `start`) from the state it carries
    st <- attr(start, "spreadCppState")
    id <- if (is.list(st)) st$id[match(start$initialPixels, st$initialLocus)]
    if (is.null(id) || anyNA(id)) id <- match(start$initialPixels, unique(start$initialPixels))
    args$spreadState <- data.table::data.table(id = id, initialLocus = start$initialPixels,
                                               indices = start$pixels,
                                               active = start$state == "activeSource")
    data.table::setattr(args$spreadState, "spreadCppState", st)
  } else {
    args$loci <- start
  }
  args[names(cppArgs)] <- cppArgs              # the caller's spreadCpp() arguments win
  out <- do.call(spreadCpp, args)
  ## a spread stopped by `iterations` continues from its "activeSource" cells
  dt <- data.table::data.table(initialPixels = out$initialLocus, pixels = out$indices,
                               state = ifelse(out$active, "activeSource", "inactive"))
  data.table::setattr(dt, "spreadCppState", attr(out, "spreadCppState"))
  if (!isTRUE(asRaster)) return(dt)
  ras <- if (inherits(landscape, "Raster")) raster::raster(landscape) else terra::rast(landscape)
  ras[dt$pixels] <- out$id
  data.table::setattr(ras, "pixel", dt)
  ras
}
