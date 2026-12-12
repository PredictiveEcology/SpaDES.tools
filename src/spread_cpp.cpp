#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>
using namespace Rcpp;

// spreadCpp(): a stochastic outward spread, done entirely in C++.
//
// This is NOT a bit-for-bit reimplementation of spread(). It reproduces the
// RULES -- each active cell offers its unreached neighbours a chance to catch,
// with the probability of the cell being spread TO, generation by generation, so
// events grow outwards -- but it makes its own random draws and its own
// tie-breaks, so results differ from spread() for the same seed.
//
// The rules, stated so they can be checked:
//
//  1. Generations. Every cell that caught in generation g tries to spread in
//     generation g+1, and only then. That is what makes growth outward and keeps
//     an event's shape tied to how many steps it has had.
//  2. One draw per (active cell, unreached neighbour) pair. A cell with k
//     active neighbours therefore gets k chances in a generation, so
//     P(catch) = 1 - (1 - p)^k, exactly as in spread(). The draw is compared
//     against the probability of the TARGET cell.
//  3. No overlap. A cell belongs to one event. Within a generation the active
//     cells are visited in a random order and the first success claims the cell,
//     so when two events reach the same cell neither is systematically favoured.
//     A failed draw does not claim or block anything, so the remaining
//     neighbours still get their chances -- which is why rule 2 holds exactly.
//  4. maxSize. An event stops claiming once it reaches its own maxSize, so an event
//     never exceeds it. (spread() adds the whole generation and then randomly
//     removes the excess; this simply stops, which lands on maxSize exactly.)
//  5. An event with no new cells in a generation is finished. When no event claims
//     anything, the spread is over.
//  6. minSize (persistence until an event is big enough). While an event has fewer
//     than minSize cells, ALL its active cells stay active from one generation
//     to the next, and each generation they draw again (rules 2-3, same
//     spreadProb) against their still-unreached neighbours, so the event keeps
//     growing where spreadProb lets it. The generation that reaches minSize stops
//     there, exactly, as maxSize does. The next generation spreads from every
//     cell of the patch with an unreached, reachable neighbour (its perimeter);
//     from then on rule 1 applies again: only the cells that caught last spread.
//     An event under minSize with no unreached neighbour whose spreadProb is > 0
//     (and not NA) is stuck; with a bias (rule 14), one whose biased probability
//     is below 2^-32 does not count. So is one that has caught nothing for kIdleMax
//     (1000) generations in a row: a very low spreadProb makes minSize unlikely, and
//     without this it would wait about 1/spreadProb generations; spreadCpp() warns
//     when this stops an event. minSize 0 never enters this branch, so the random
//     stream is exactly as without it.
//  7. Jumping (only when stuck under minSize, and only if jumpTries > 0). Up to
//     jumpTries attempts: a random cell of the event, a distance from an
//     exponential with mean jumpMeanDist truncated to [1.5, 20] cells (clearing
//     the adjacent ring), a uniform angle. The target is rejected if off the
//     landscape, already reached or unreachable; otherwise it catches with its
//     spreadProb. The first success joins the event and persistence continues
//     from all its cells. If every attempt fails, the event stops where it is.
//     jumpTries 0 makes no extra draws.
//  8. minSizeTries (rejection; only with minSize > 1 and minSizeTries > 0). Each
//     event first spreads NORMALLY from its one ignition cell (rule 1, no
//     persistence). An event that dies below minSize is rejected: its cells are
//     freed, its output rows dropped, and it restarts from its ignition cell in
//     the next generation (a taken ignition cell counts as a failed try). An event
//     that reaches minSize is accepted and simply goes on, uncut, as rule 1 --
//     so its size and shape are those of an event that got there under its own
//     spreadProb. After minSizeTries rejections the event falls back to rules 6-7
//     (persistence, jumping) from its ignition cell. Expected tries per event are
//     1 / P(reaching minSize). minSizeTries 0 makes no extra draws.
//  9. Stop cells (optional; stopCells, stopEvent, stopAt). Each stop cell belongs to
//     one event, and a cell may be a stop cell of several events. When an event reaches
//     one of its own stop cells its count goes up; when the count reaches the
//     event's stopAt the event stops on the spot, exactly as at maxSize: its cap
//     (and its minSize target) is set to its current size, so every maxSize
//     check then applies to it. Cells it already reached stay reached. The lookup
//     is a per-cell list of events (CSR arrays), so reaching a cell costs O(the
//     events that list it). A rejected minSizeTries try resets the count. Without
//     stop cells nothing is allocated and no extra draws are made.
// 10. Link (optional; link > 0). spreadProb is then a linear predictor, and a
//     cell's probability is computed from it only when an event reaches the cell:
//     p = link(spreadProb + linkOffset), with the starting cells at p = 1. The
//     draws are those of the same spread given the full probability vector, so
//     the results are identical; only the cells probed are ever computed.
//     Links (id: linkPars, in this order):
//       1 power law: pc, gamma, floor, shape;
//         p = max(pc - (pc - floor) * exp(-sign(x) * |x / gamma|^shape), 0).
//       2 power law with a lower asymptote: pc, gamma, floor, shape, lower;
//         x >= 0: as the power law (so p = floor at x = 0);
//         x < 0: p = lower + (floor - lower) * exp(-((pc - floor) / (floor - lower)) * |x / gamma|^shape),
//         or floor when lower == floor. Continuous at 0 and never below `lower`.
//       3 Richards (generalized logistic): pc, lower, nu, B;
//         p = lower + (pc - lower) / (1 + nu * exp(-B * x))^(1 / nu), written
//         lower + (pc - lower) * exp(-log1p(nu * exp(-B * x)) / nu); nu = 0 is Gompertz,
//         lower + (pc - lower) * exp(-exp(-B * x)).
//     The arithmetic is that of the fireSenseUtils R links, to within 1e-12. Callers who need a finite minSize phase
//     (rule 6) must give lower > 0: with lower = 0 the probability can be so small that an event under minSize retries
//     for about 1 / p generations.
//     With one set of linkPars they apply to every cell; with one set per cell
//     the parameters are given column-major (all cells' first parameter, then
//     all cells' second, ...).
// 11. Persistence (optional; spread()'s `persistence`). After a generation, each
//     cell that was active in it stays active for the next with probability
//     persistence (of that cell), on top of the cells that caught. A cell stops
//     persisting when its event is full or it has no unreached, reachable neighbour
//     left. Not applied to an event under its minSize (rule 6 already keeps all of
//     its cells active). Rule 8 counts a persisting cell as the try still
//     growing. Without it no extra draws are made.
// 12. spreadProbLater (optional). Generation 1 uses spreadProb; every later
//     generation, counted across resumed calls (rule 13), uses spreadProbLater.
//     Done in R by rule 13: spreadCpp() runs generation 1, then continues the
//     spread with spreadProbLater as its spreadProb, so the engine has no switch.
// 13. Resuming. A spread stopped by `iterations` returns its active cells, the
//     generation count and each event's state (cap, minSize target, rule 8 tries,
//     the target of an event rule 6 stopped that a rejected try can restart, and
//     how many generations in a row an event under minSize has caught nothing),
//     and the cells rule 15 holds back a generation, and continues from them when
//     given back: the cells already reached keep their events, and the active and
//     held-back cells spread when they would have. With the
//     same random numbers, one call and the same spread in several calls reach
//     the same cells.
//
// 14. Directional bias (optional; biasX, biasY). For a draw from active cell c to
//     neighbour t, the target's probability p (after the link of rule 10, if any) is shifted on the logit scale:
//       logit(p') = logit(p) + b . u
//     where b = (biasX, biasY) is a vector AT c (east, north), already scaled by its
//     coefficients, and u is the unit vector from c to t. b . u = |b| cos(theta), a
//     von Mises kernel in logit space (cf. Alexandridis et al. 2008). spreadCpp()
//     builds b from wind and slope (coef * speed * downwind + coef * tan(slope) *
//     upslope), so drivers add as vectors. p = 0 stays 0 and p = 1 stays 1. A bias
//     of 0 is exactly rule 2, with the same random draws. Jumps (rule 7) are not biased.
//     Rules 6 and 11 count a neighbour as something to reach only if its biased
//     probability is 2^-32 or more (it can catch).
//
// 15. Diagonal correction (optional; diagonalCorrection). On an 8-neighbour lattice a
//     diagonal neighbour is sqrt(2) cell widths away but is reached in one
//     generation, like an orthogonal one, so events run ahead along the diagonals.
//     Lowering the diagonal probability does not fix this (it slows axis growth
//     too; no constant weight works across spreadProb). Instead the correction fixes
//     the TIMING: a cell caught diagonally is claimed at once, but with probability
//     sqrt(2) - 1 it starts spreading one generation late, so its expected arrival
//     is sqrt(2) generations. Which cells can be reached is unchanged; only shape is. It
//     draws one extra uniform per diagonal catch; off, no draws change.
//
// 16. Overlap (optional; allowOverlap). Rule 3 is then per event: an event never reaches a
//     cell twice, but it may reach a cell another event has reached, so events do not
//     interact. Each event spreads on its own, one after another, as if it were the only
//     one (rules 1-15 apply to it unchanged), on one per-cell state that is reset after
//     each event, so the cost is that of the cells the events reach, not one landscape
//     per event. A single event, and a spread without it, makes the same draws as before.
//     The link's starting cells (rule 10) are those of every event.
//
// NA spreadProb is treated as 0, i.e. unreachable, as spread() does.

// The engine is one large function, and past a size the compiler stops inlining its small helper
// lambdas (probOf, noteReached) into the generation loop, which made the loop about 12% slower.
// For the same reason the blocks only some calls need (rules 11 and 13) are lambdas kept out of line.
#if defined(__GNUC__) || defined(__clang__)
#define SPREAD_INLINE __attribute__((always_inline))
#define SPREAD_OUTLINE __attribute__((noinline))
#else
#define SPREAD_INLINE
#define SPREAD_OUTLINE
#endif

static inline void checkGridCpp(int numCol, int numCell, int directions) {
  if (directions != 4 && directions != 8)
    stop("`directions` must be 4 or 8, not %d.", directions);
  if (numCol < 1)
    stop("`numCol` must be a positive integer, not %d.", numCol);
  if (numCell < 1)
    stop("`numCell` must be a positive integer, not %d.", numCell);
  if (numCol > numCell)
    stop("`numCol` (%d) cannot exceed `numCell` (%d).", numCol, numCell);
  if (numCell > std::numeric_limits<int>::max() - numCol - 1)
    stop("`numCell` (%d) is too large; neighbour arithmetic would overflow.", numCell);
}

// rule 10: the number of parameters of link 0-3
static const int linkNPar[] = {0, 4, 5, 4};

// rule 10: the probability of linear predictor x under link 1-3, with parameters q[0], q[st], q[2 * st], ...
static inline double linkProbability(int link, double x, const double *q, R_xlen_t st) {
  if (link == 3) {
    const double pc = q[0], lo = q[st], nu = q[2 * st], B = q[3 * st];
    const double e = std::exp(-B * x);
    return lo + (pc - lo) * ((nu == 0.0) ? std::exp(-e) : std::exp(-std::log1p(nu * e) / nu));
  }
  const double lk1 = q[0], lk2 = q[st], lk3 = q[2 * st], lk4 = q[3 * st];
  if (link == 2 && x < 0.0) {
    const double lo = q[4 * st];
    return (lo == lk3) ? lk3 : lo + (lk3 - lo) * std::exp(-((lk1 - lk3) / (lk3 - lo)) * R_pow(std::fabs(x / lk2), lk4));
  }
  const double s = (x > 0.0) ? 1.0 : ((x < 0.0) ? -1.0 : 0.0);
  const double p = lk1 - (lk1 - lk3) * std::exp(-s * R_pow(std::fabs(x / lk2), lk4));
  return (p < 0.0) ? 0.0 : p;
}

// rule 10: the checks of the link's parameters, one pass over them, whether one set or one per cell
// (column-major, `st` apart). No NA; and for link 2 `lower` between 0 and `floor`, for link 3
// `nu` >= 0 and `lower` between 0 and `pc`.
static inline void checkLinkPars(int link, const double *q, R_xlen_t n, R_xlen_t st) {
  // `x != x` is NaN (R's NA too); written out so the loops vectorise. `|` not `||` for the same reason.
  int na = 0, bad = 0;
  for (R_xlen_t i = 0; i < n * linkNPar[link]; ++i) na |= (q[i] != q[i]);
  if (na) stop("`linkPars` must not be NA.");
  if (link == 2) {
    const double *lo = q + 4 * st, *fl = q + 2 * st;
    for (R_xlen_t i = 0; i < n; ++i) bad |= !((lo[i] >= 0.0) & (lo[i] <= fl[i]));
    if (bad) stop("`linkPars` `lower` must be between 0 and `floor` for `link = \"powerLawSmooth\"`.");
  } else if (link == 3) {
    const double *lo = q + st, *nu = q + 2 * st;
    for (R_xlen_t i = 0; i < n; ++i) bad |= !((nu[i] >= 0.0) & (lo[i] >= 0.0) & (lo[i] <= q[i]));
    if (bad) stop("`linkPars` `nu` must be 0 or more, and `lower` between 0 and `pc`, for `link = \"richards\"`.");
  }
}

//' The link of rule 10 on its own, for tests
//'
//' @param link Integer; 1, 2 or 3 (rule 10).
//' @param x Numeric; linear predictors.
//' @param linkPars Numeric; one set of the link's parameters.
//' @return Numeric, the probability of each `x`.
//' @keywords internal
//' @rdname spreadCppEngine
// [[Rcpp::export]]
NumericVector linkProbCpp(int link, NumericVector x, NumericVector linkPars) {
  if (link < 1 || link > 3) stop("`link` must be 1, 2 or 3.");
  if (linkPars.size() != linkNPar[link]) stop("Link %d needs %d `linkPars`.", link, linkNPar[link]);
  NumericVector out(x.size());
  for (R_xlen_t i = 0; i < x.size(); ++i) out[i] = linkProbability(link, x[i], linkPars.begin(), 1);
  return out;
}

// What spreadCore() returns, as plain vectors so that rule 16 can call it once per event without
// building R objects; coreList() turns it into spreadCppEngine()'s list. `active` is empty for a
// finished spread; `tries`, `fallback` and `rejecting` are empty without rule 8, `stuck` and `idle`
// without rule 6.
struct CoreOut {
  std::vector<int> id, initialLocus, indices, active, tries, fallback, rejecting, actCells, late, idle;
  std::vector<double> cap, floor, stuck;
  double iterations = 0.0;
  int capped = 0;
};

static List coreList(const CoreOut &o) {
  return List::create(Named("id") = IntegerVector(o.id.begin(), o.id.end()),
                      Named("initialLocus") = IntegerVector(o.initialLocus.begin(), o.initialLocus.end()),
                      Named("indices") = IntegerVector(o.indices.begin(), o.indices.end()),
                      Named("active") = LogicalVector(o.active.begin(), o.active.end()),
                      Named("tries") = IntegerVector(o.tries.begin(), o.tries.end()),
                      Named("fallback") = IntegerVector(o.fallback.begin(), o.fallback.end()),
                      Named("rejecting") = IntegerVector(o.rejecting.begin(), o.rejecting.end()),
                      Named("actCells") = IntegerVector(o.actCells.begin(), o.actCells.end()),
                      Named("iterations") = o.iterations,
                      Named("cap") = NumericVector(o.cap.begin(), o.cap.end()),
                      Named("floor") = NumericVector(o.floor.begin(), o.floor.end()),
                      Named("late") = IntegerVector(o.late.begin(), o.late.end()),
                      Named("stuck") = NumericVector(o.stuck.begin(), o.stuck.end()),
                      Named("idle") = IntegerVector(o.idle.begin(), o.idle.end()),
                      Named("capped") = o.capped);
}

// The spread itself (rules 1-15), into `res`. `stateBuf` is the per-cell state (rule 3), all 0, of length numCell; it is
// handed back the same way, except for the cells in the returned `indices`, which the caller resets (rule 16).
// `sortedLoci` is every event's starting cell, sorted, for the link (rule 10); empty without one.
static void spreadCore(int numCol, int numCell, int directions,
                       const IntegerVector &loci, const NumericVector &spreadProb,
                       const NumericVector &maxSize, const NumericVector &minSize, double iterations,
                       int jumpTries, double jumpMeanDist, int minSizeTries,
                       const IntegerVector &stopCells, const IntegerVector &stopEvent, const IntegerVector &stopAt,
                       int link, const NumericVector &linkPars, const NumericVector &linkOffset, bool checkPars,
                       const NumericVector &persistence, SEXP resume,
                       const NumericVector &biasX, const NumericVector &biasY, bool diagonalCorrection,
                       std::vector<int> &stateBuf, const std::vector<int> &sortedLoci, CoreOut &res) {
  checkGridCpp(numCol, numCell, directions);

  const int nEvent = (int) loci.size();

  const R_xlen_t np = spreadProb.size();
  if (np != 1 && np != numCell)
    stop("`spreadProb` must be length 1 or one element per cell.");
  // rule 11
  const R_xlen_t npers = persistence.size();
  if (npers != 0 && npers != 1 && npers != numCell)
    stop("`persistence` must be length 1 or one element per cell.");
  const bool usePersist = npers > 0;
  const double *persp = usePersist ? REAL(persistence) : nullptr;
  const R_xlen_t nm = maxSize.size();
  if (nm != 1 && nm != nEvent)
    stop("`maxSize` must be length 1 or one element per starting cell.");
  const R_xlen_t nmin = minSize.size();
  if (nmin != 1 && nmin != nEvent)
    stop("`minSize` must be length 1 or one element per starting cell.");

  const double *pp = REAL(spreadProb);
  const bool oneProb = (np == 1);
  const double p0 = oneProb ? pp[0] : 0.0;

  // rule 10: the probability of cell t (1-based). Without a link it is spreadProb itself.
  if (link < 0 || link > 3)
    stop("`link` must be 0 (none), 1 (power law), 2 (power law with a lower asymptote) or 3 (Richards), not %d.", link);
  const R_xlen_t nlp = linkPars.size();
  const R_xlen_t npar = linkNPar[link];
  if (link > 0 && nlp != npar && nlp != npar * (R_xlen_t) numCell)
    stop("Link %d needs %d `linkPars` (rule 10), or %d per cell.", link, (int) npar, (int) npar);
  const bool perCellPars = (link > 0) && nlp != npar;
  if (checkPars && link > 0) {
    const R_xlen_t n = perCellPars ? (R_xlen_t) numCell : 1;
    checkLinkPars(link, linkPars.begin(), n, n);
  }
  const R_xlen_t no = linkOffset.size();
  if (no != 1 && no != nEvent)
    stop("`linkOffset` must be length 1 or one per starting cell.");
  const double *lkp = linkPars.begin();
  auto probOf = [&](int t, int f) SPREAD_INLINE -> double {
    const double v = oneProb ? p0 : pp[t - 1];
    if (link == 0) return v;
    if (std::binary_search(sortedLoci.begin(), sortedLoci.end(), t)) return 1.0;
    if (ISNAN(v)) return NA_REAL;
    // the arithmetic of fireSenseUtils::powerLawLink(), powerLawSmoothLink() and richardsLink(), so the values agree to within 1e-12 (not bit for bit: compilers differ in the last bit)
    const double x = v + ((no == 1) ? linkOffset[0] : linkOffset[f]);
    return linkProbability(link, x, perCellPars ? lkp + (t - 1) : lkp,     // column-major: stride numCell
                           perCellPars ? (R_xlen_t) numCell : 1);
  };

  // rule 13: the spread to continue, if any; its per-event vectors are length nEvent or 0
  const bool resuming = !Rf_isNull(resume);
  IntegerVector rEvent, rCell, rAct, rLate;
  NumericVector rCap, rFloor, rStuck;
  IntegerVector rTries, rRejecting, rFallback, rIdle;
  double it0 = 0.0;
  if (resuming) {
    List r(resume);
    rEvent = r["event"]; rCell = r["cell"]; rAct = r["active"];
    rCap = r["cap"]; rFloor = r["floor"];
    rTries = r["tries"]; rRejecting = r["rejecting"]; rFallback = r["fallback"];
    if (r.containsElementNamed("late")) rLate = r["late"];
    if (r.containsElementNamed("stuck")) rStuck = r["stuck"];
    if (r.containsElementNamed("idle")) rIdle = r["idle"];
    it0 = as<double>(r["iterations"]);
    if (rEvent.size() != rCell.size()) stop("`resume`: `event` and `cell` must be the same length.");
    if ((rCap.size() != 0 && rCap.size() != nEvent) || rFloor.size() != rCap.size() ||
        (rTries.size() != 0 && rTries.size() != nEvent) || rRejecting.size() != rTries.size() ||
        rFallback.size() != rTries.size() || (rStuck.size() != 0 && rStuck.size() != nEvent) ||
        (rIdle.size() != 0 && rIdle.size() != nEvent))
      stop("`resume`: the per-event vectors must be one element per event, or empty.");
  }

  // per-event cap, as a cell count; a non-finite or missing maxSize means no cap
  std::vector<double> cap((size_t) nEvent);
  for (int f = 0; f < nEvent; ++f) {
    const double v = (nm == 1) ? maxSize[0] : maxSize[f];
    cap[(size_t) f] = (ISNAN(v) || !R_FINITE(v)) ? R_PosInf : v;
    if (rCap.size() && rCap[f] < cap[(size_t) f]) cap[(size_t) f] = rCap[f];   // rule 13: e.g. an event rule 9 stopped
  }
  // rule 6: per-event persistence target, capped at maxSize; NA means none.
  // pool[f] holds every cell of event f while it is below its target.
  std::vector<double> floorSz((size_t) nEvent);
  bool anyFloor = false;
  for (int f = 0; f < nEvent; ++f) {
    const double v = (nmin == 1) ? minSize[0] : minSize[f];
    const double m = ISNAN(v) ? 0.0 : v;
    floorSz[(size_t) f] = (m < cap[(size_t) f]) ? m : cap[(size_t) f];
    if (rFloor.size() && rFloor[f] < floorSz[(size_t) f]) floorSz[(size_t) f] = rFloor[f];   // rule 13: e.g. a stuck event
    if (floorSz[(size_t) f] > 1.0) anyFloor = true;
    if (rStuck.size() && rStuck[f] > 1.0) anyFloor = true;   // rule 13: a stuck event's target can return (#161)
  }
  std::vector< std::vector<int> > pool(anyFloor ? (size_t) nEvent : 0);
  std::vector<char> blob(anyFloor ? (size_t) nEvent : 0, 0), canGrow(anyFloor ? (size_t) nEvent : 0, 0);
  // rule 6: generations in a row an event under its target has caught nothing; at kIdleMax it stops
  const int kIdleMax = 1000;
  std::vector<int> idle(anyFloor ? (size_t) nEvent : 0, 0);
  std::vector<double> startSize(anyFloor ? (size_t) nEvent : 0, 0.0);
  for (int f = 0; anyFloor && f < (int) rIdle.size(); ++f) idle[(size_t) f] = rIdle[f];   // rule 13
  int capped = 0;
  // rule 7: jump distances, truncated exponential on [jumpLo, jumpHi] cells
  if (jumpTries < 0) stop("`jumpTries` must be 0 or more.");
  if (jumpTries > 0 && !(jumpMeanDist > 0.0)) stop("`jumpMeanDist` must be positive.");
  const double jumpLo = 1.5, jumpHi = 20.0;
  const double jumpSpan = (jumpTries > 0) ? 1.0 - std::exp(-(jumpHi - jumpLo) / jumpMeanDist) : 0.0;
  const int numRow = numCell / numCol;
  // c % numCol of a cell in the first column: 1, or 0 when there is only one column (where every cell is
  // in the first and the last column). Testing `colMod == 1` let event wrap left on a one-column landscape.
  const int leftCol = 1 % numCol;
  // rule 8: rejection. rejecting[f] while event f is on a try that has not yet reached its minSize;
  // its cells and output positions are kept so a rejected try can be undone in O(size).
  if (minSizeTries < 0) stop("`minSizeTries` must be 0 or more.");
  const bool rej = anyFloor && minSizeTries > 0;
  std::vector<char> rejecting(rej ? (size_t) nEvent : 0, 0), fellBack(rej ? (size_t) nEvent : 0, 0);
  std::vector<int> tries(rej ? (size_t) nEvent : 0, 0), newCount(rej ? (size_t) nEvent : 0, 0);
  std::vector<char> pending(rej && diagonalCorrection ? (size_t) nEvent : 0, 0);  // rule 15: events with cells still to spread
  std::vector< std::vector<int> > tryCells(rej ? (size_t) nEvent : 0);
  std::vector< std::vector<size_t> > tryRows(rej ? (size_t) nEvent : 0);
  if (rej) for (int f = 0; f < nEvent; ++f) {
    if (!resuming) rejecting[(size_t) f] = floorSz[(size_t) f] > 1.0 ? 1 : 0;
    else if (rTries.size()) {      // rule 13; without the state, a resumed event under its target persists (rule 6)
      rejecting[(size_t) f] = rRejecting[f] ? 1 : 0;
      tries[(size_t) f] = rTries[f];
      fellBack[(size_t) f] = rFallback[f] ? 1 : 0;
    }
  }

  // rule 9: stopStart[c-1] .. stopStart[c]-1 index stopEv, the events (0-based) that list cell c as a stop cell
  const bool useStop = stopCells.size() > 0;
  if (stopEvent.size() != stopCells.size()) stop("`stopEvent` must be the same length as `stopCells`.");
  if (useStop && stopAt.size() != nEvent) stop("`stopAt` must be one element per starting cell.");
  std::vector<int> stopStart(useStop ? (size_t) numCell + 1 : 0, 0), stopEv, stopCnt(useStop ? (size_t) nEvent : 0, 0);
  if (useStop) {
    const R_xlen_t ns = stopCells.size();
    for (R_xlen_t i = 0; i < ns; ++i) {
      if (stopCells[i] < 1 || stopCells[i] > numCell) stop("`stopCells` has a cell outside the landscape.");
      if (stopEvent[i] < 1 || stopEvent[i] > nEvent) stop("`stopEvent` must be between 1 and length(loci).");
      ++stopStart[(size_t) stopCells[i]];
    }
    for (int c = 0; c < numCell; ++c) stopStart[(size_t) c + 1] += stopStart[(size_t) c];
    stopEv.resize((size_t) ns);
    std::vector<int> fill(stopStart.begin(), stopStart.end() - 1);
    for (R_xlen_t i = 0; i < ns; ++i) stopEv[(size_t) fill[(size_t) stopCells[i] - 1]++] = stopEvent[i] - 1;
  }

  // rule 14: directional bias
  const R_xlen_t nbx = biasX.size(), nby = biasY.size();
  if (nbx != nby) stop("`biasX` and `biasY` must be the same length.");
  if (nbx != 1 && nbx != numCell) stop("`biasX`/`biasY` must be length 1 or one element per cell.");
  const bool oneBias = (nbx == 1);
  const double *bxp = REAL(biasX), *byp = REAL(biasY);
  const bool useBias = !(oneBias && bxp[0] == 0.0 && byp[0] == 0.0);

  // state[c] is 0 when cell c+1 is unreached, otherwise the 1-based event id. Swapped in from the
  // caller's buffer (and back at the end), so the loops below index a local vector.
  std::vector<int> state;
  state.swap(stateBuf);
  std::vector<double> size((size_t) nEvent, 0.0);

  // rule 9: called after event f reaches cell c (size already updated); at stopAt, freeze the event like maxSize
  auto noteReached = [&](int f, int c) SPREAD_INLINE {
    if (!useStop) return;
    for (int i = stopStart[(size_t) c - 1]; i < stopStart[(size_t) c]; ++i) {
      if (stopEv[(size_t) i] != f) continue;
      if (++stopCnt[(size_t) f] >= stopAt[f]) {
        cap[(size_t) f] = size[(size_t) f];
        if (floorSz[(size_t) f] > size[(size_t) f]) floorSz[(size_t) f] = size[(size_t) f];
      }
    }
  };

  std::vector<int> outId, outCell;
  outId.reserve((size_t) nEvent * 16);
  outCell.reserve((size_t) nEvent * 16);

  // current generation: the cells that caught last time, and whose event they are
  std::vector<int> actCell, actEvent, nextCell, nextEvent;
  std::vector<int> lateCell, lateEvent, lateNew, lateNewEvent;   // rule 15
  actCell.reserve((size_t) nEvent);
  actEvent.reserve((size_t) nEvent);

  // the starting cells themselves are reached, subject to maxSize and to not being
  // claimed twice when two events are given the same locus
  auto loadResume = [&]() SPREAD_OUTLINE {      // rule 13: the cells already reached, in their order
    const R_xlen_t nr = rCell.size();
    outId.reserve((size_t) nr * 2); outCell.reserve((size_t) nr * 2);
    for (R_xlen_t i = 0; i < nr; ++i) {
      const int f = rEvent[i] - 1, c = rCell[i];
      if (f < 0 || f >= nEvent) stop("`resume`: `event` must be between 1 and length(loci).");
      if (c < 1 || c > numCell) stop("`resume`: `cell` has a cell outside the landscape.");
      if (state[(size_t) c - 1] != 0) stop("`resume`: cell %d is reached twice.", c);
      state[(size_t) c - 1] = f + 1;
      size[(size_t) f] += 1.0;
      outId.push_back(f + 1);
      outCell.push_back(c);
      noteReached(f, c);
      if (rej && rejecting[(size_t) f]) {
        tryCells[(size_t) f].push_back(c); tryRows[(size_t) f].push_back(outId.size() - 1);
      } else if (anyFloor) pool[(size_t) f].push_back(c);
    }
    for (int f = 0; anyFloor && f < nEvent; ++f)   // rule 6: only an event under its target, or stuck, keeps its pool
      if (!(size[(size_t) f] < floorSz[(size_t) f]) && !(rStuck.size() && rStuck[f] > 0.0))
        std::vector<int>().swap(pool[(size_t) f]);
    for (R_xlen_t i = 0; i < rAct.size(); ++i) {
      const int c = rAct[i];
      if (c < 1 || c > numCell || state[(size_t) c - 1] == 0)
        stop("`resume`: active cell %d is not a reached cell.", c);
      actCell.push_back(c);
      actEvent.push_back(state[(size_t) c - 1] - 1);
    }
    for (R_xlen_t i = 0; i < rLate.size(); ++i) {   // rule 15: still held back a generation
      const int c = rLate[i];
      if (c < 1 || c > numCell || state[(size_t) c - 1] == 0)
        stop("`resume`: late cell %d is not a reached cell.", c);
      lateCell.push_back(c);
      lateEvent.push_back(state[(size_t) c - 1] - 1);
    }
  };
  if (resuming) loadResume();
  for (int f = 0; !resuming && f < nEvent; ++f) {
    const int c = loci[f];
    if (c < 1 || c > numCell) stop("`loci` has a cell outside the landscape.");
    if (cap[(size_t) f] < 1.0) continue;        // maxSize 0: this event never spreads
    if (state[(size_t) c - 1] != 0) {           // another event already starts here
      if (rej && rejecting[(size_t) f]) { rejecting[(size_t) f] = 0; floorSz[(size_t) f] = 0.0; }
      continue;
    }
    state[(size_t) c - 1] = f + 1;
    size[(size_t) f] = 1.0;
    outId.push_back(f + 1);
    outCell.push_back(c);
    actCell.push_back(c);
    actEvent.push_back(f);
    noteReached(f, c);
    if (rej && rejecting[(size_t) f]) {
      tryCells[(size_t) f].push_back(c); tryRows[(size_t) f].push_back(outId.size() - 1);
    } else if (anyFloor) pool[(size_t) f].push_back(c);
  }

  // neighbour offsets, as (column shift, row shift)
  const int nDir = directions;
  const int dCol[8] = {-1,  0,  1, -1,  1, -1,  0,  1};
  const int dRow[8] = {-1, -1, -1,  0,  0,  1,  1,  1};
  const int dCol4[4] = { 0, -1,  1,  0};
  const int dRow4[4] = {-1,  0,  0,  1};
  const int *dc = (nDir == 8) ? dCol : dCol4;
  const int *dr = (nDir == 8) ? dRow : dRow4;
  // rule 14: unit vector (east, north) of each neighbour offset; rows run north to south
  double ux[8], uy[8];
  for (int d = 0; d < nDir; ++d) {
    const double len = std::sqrt((double) (dc[d] * dc[d] + dr[d] * dr[d]));
    ux[d] = dc[d] / len;
    uy[d] = -dr[d] / len;
  }
  // rule 15: which offsets are diagonal
  bool isDiag[8];
  for (int d = 0; d < nDir; ++d) isDiag[d] = diagonalCorrection && dc[d] != 0 && dr[d] != 0;

  // rule 8: a cell freed by a rejected try can be the room to spread that a persisting event next to it lacked
  // (#161). An event still below its target this generation has room to spread after all; one that rule 6 already
  // stopped for want of room to spread resumes. stuckAt[f] is the target of an event rule 6 stopped, 0 if none.
  std::vector<double> stuckAt(rej ? (size_t) nEvent : 0, 0.0);
  std::vector<int> freed;
  // reopen() can only matter to an event persisting this generation or one rule 6 stopped; with neither,
  // rejected tries skip it (most rejections happen before any event has fallen back)
  int nStuck = 0; bool anyBlobGen = false;
  for (int f = 0; rej && f < (int) rStuck.size(); ++f)   // rule 13
    if (rStuck[f] > 0.0) { stuckAt[(size_t) f] = rStuck[f]; ++nStuck; }
  // rule 6 with a bias: a probability below 2^-32, the step of R's default generator, practically never catches
  const double kCanCatch = 2.3283064365386963e-10;
  auto reopen = [&](int t) {
    if (state[(size_t) t - 1] != 0) return;              // retaken by a restart
    const int colMod = t % numCol;
    for (int d = 0; d < nDir; ++d) {
      if (dc[d] == -1 && colMod == leftCol) continue;
      if (dc[d] ==  1 && colMod == 0) continue;
      const int u = t + dr[d] * numCol + dc[d];
      if (u < 1 || u > numCell) continue;
      const int g = state[(size_t) u - 1] - 1;
      if (g < 0) continue;
      double p = probOf(t, g);
      if (ISNAN(p) || !(p > 0.0)) continue;
      if (useBias && p < 1.0) {                            // rule 14: as rule 6, from u towards t
        double bx = oneBias ? bxp[0] : bxp[u - 1], by = oneBias ? byp[0] : byp[u - 1];
        if (ISNAN(bx) || ISNAN(by)) { bx = 0.0; by = 0.0; }
        const double eta = std::log(p / (1.0 - p)) - bx * ux[d] - by * uy[d];
        p = 1.0 / (1.0 + std::exp(-eta));
        if (!(p >= kCanCatch)) continue;
      }
      if (blob[(size_t) g]) canGrow[(size_t) g] = 1;
      else if (stuckAt[(size_t) g] > 0.0) {
        floorSz[(size_t) g] = stuckAt[(size_t) g]; stuckAt[(size_t) g] = 0.0; --nStuck;
        actCell.push_back(u); actEvent.push_back(g);
      }
    }
  };

  std::vector<int> order;
  std::vector<int> reached;                               // events that reached their minSize this generation
  std::vector<char> isReached(anyFloor ? (size_t) nEvent : 0, 0);
  // rule 11: an active cell stays active with its persistence, while it has something to reach
  // (an unreached neighbour with spreadProb above 0; with a bias, rule 14, one it can catch, as in
  // rule 6). Checked here, after the generation, not while drawing, so a spread without
  // persistence pays nothing for it.
  auto persistStep = [&](size_t na) SPREAD_OUTLINE {
    for (size_t i = 0; i < na; ++i) {
      const int c = actCell[i], f = actEvent[i];
      if (size[(size_t) f] >= cap[(size_t) f]) continue;
      if (anyFloor && blob[(size_t) f]) continue;      // rule 6 keeps all its cells active anyway
      const double q = (npers == 1) ? persp[0] : persp[c - 1];
      if (!(q > 0.0)) continue;                         // 0 or NA
      const int colMod = c % numCol;
      double bx = 0.0, by = 0.0;                        // rule 14: the bias at this cell
      if (useBias) {
        bx = oneBias ? bxp[0] : bxp[c - 1];
        by = oneBias ? byp[0] : byp[c - 1];
        if (ISNAN(bx) || ISNAN(by)) { bx = 0.0; by = 0.0; }
      }
      const bool cellBias = useBias && (bx != 0.0 || by != 0.0);
      bool room = false;
      for (int d = 0; d < nDir && !room; ++d) {
        if (dc[d] == -1 && colMod == leftCol) continue;
        if (dc[d] ==  1 && colMod == 0) continue;
        const int t = c + dr[d] * numCol + dc[d];
        if (t < 1 || t > numCell || state[(size_t) t - 1] != 0) continue;
        double pt = probOf(t, f);
        if (ISNAN(pt) || !(pt > 0.0)) continue;
        if (cellBias && pt < 1.0) {
          const double eta = std::log(pt / (1.0 - pt)) + bx * ux[d] + by * uy[d];
          pt = 1.0 / (1.0 + std::exp(-eta));
          room = pt >= kCanCatch;
        } else room = true;
      }
      if (!room) continue;
      if (q < 1.0 && unif_rand() > q) continue;
      nextCell.push_back(c);
      nextEvent.push_back(f);
      if (rej && rejecting[(size_t) f]) newCount[(size_t) f] += 1;   // the try is still growing
    }
  };
  double it = it0;
  const double itEnd = it0 + iterations;
  unsigned int sinceCheck = 0;
  while ((!actCell.empty() || !lateCell.empty()) && it < itEnd) {
    ++it;
    if ((++sinceCheck & 1023u) == 0u) Rcpp::checkUserInterrupt();   // a slow event under minSize can be stopped
    nextCell.clear();
    nextEvent.clear();
    if (rej) std::fill(newCount.begin(), newCount.end(), 0);

    // rule 6: an event below its target spreads from ALL its cells this generation
    if (anyFloor) {
      bool anyBlob = false;
      for (int f = 0; f < nEvent; ++f) {
        blob[(size_t) f] = (size[(size_t) f] < floorSz[(size_t) f] && !(rej && rejecting[(size_t) f])) ? 1 : 0;
        canGrow[(size_t) f] = 0;
        startSize[(size_t) f] = size[(size_t) f];
        if (blob[(size_t) f]) anyBlob = true;
      }
      anyBlobGen = anyBlob;
      if (anyBlob) {
        size_t w = 0;                                   // keep the others' last catches
        for (size_t i = 0; i < actCell.size(); ++i) {
          if (!blob[(size_t) actEvent[i]]) {
            actCell[w] = actCell[i]; actEvent[w] = actEvent[i]; ++w;
          }
        }
        actCell.resize(w); actEvent.resize(w);
        for (int f = 0; f < nEvent; ++f) {
          if (!blob[(size_t) f]) continue;
          const std::vector<int> &pc = pool[(size_t) f];
          for (size_t i = 0; i < pc.size(); ++i) { actCell.push_back(pc[i]); actEvent.push_back(f); }
        }
      }
    }

    // random visiting order, so that when two events reach the same cell in the
    // same generation neither is systematically favoured (rule 3)
    const size_t na = actCell.size();
    order.resize(na);
    for (size_t i = 0; i < na; ++i) order[i] = (int) i;
    for (size_t i = na; i > 1; --i) {
      size_t j = (size_t) (unif_rand() * (double) i);   // 0 .. i-1
      if (j >= i) j = i - 1;                            // guard the u == 1 corner
      const int tmp = order[i - 1];
      order[i - 1] = order[j];
      order[j] = tmp;
    }

    for (size_t k = 0; k < na; ++k) {
      const size_t idx = (size_t) order[k];
      const int c = actCell[idx];
      const int f = actEvent[idx];
      if (size[(size_t) f] >= cap[(size_t) f]) continue;   // this event is full
      const bool isBlob = anyFloor && blob[(size_t) f] != 0;
      if (isBlob && size[(size_t) f] >= floorSz[(size_t) f]) continue;  // target reached this generation

      const int colMod = c % numCol;
      // rule 14: bias at the active cell
      double bx = 0.0, by = 0.0;
      if (useBias) {
        bx = oneBias ? bxp[0] : bxp[c - 1];
        by = oneBias ? byp[0] : byp[c - 1];
        if (ISNAN(bx) || ISNAN(by)) { bx = 0.0; by = 0.0; }
      }
      const bool cellBias = useBias && (bx != 0.0 || by != 0.0);
      for (int d = 0; d < nDir; ++d) {
        if (dc[d] == -1 && colMod == leftCol) continue;          // would wrap left
        if (dc[d] ==  1 && colMod == 0) continue;          // would wrap right
        const int t = c + dr[d] * numCol + dc[d];
        if (t < 1 || t > numCell) continue;                // off top/bottom
        if (state[(size_t) t - 1] != 0) continue;          // already reached

        double p = probOf(t, f);
        if (ISNAN(p)) p = 0.0;
        if (cellBias && p > 0.0 && p < 1.0) {              // rule 14: logit shift
          const double eta = std::log(p / (1.0 - p)) + bx * ux[d] + by * uy[d];
          p = 1.0 / (1.0 + std::exp(-eta));
          // rule 6: something left to reach only if it can catch. A strong bias can push p below anything
          // unif_rand() returns, and an event under minSize with only such neighbours never caught and never stopped
          if (isBlob && p >= kCanCatch) canGrow[(size_t) f] = 1;
        } else if (isBlob && p > 0.0) canGrow[(size_t) f] = 1;   // something left to reach
        if (unif_rand() > p) continue;                     // did not catch

        state[(size_t) t - 1] = f + 1;
        size[(size_t) f] += 1.0;
        outId.push_back(f + 1);
        outCell.push_back(t);
        // rule 15: spreads a generation late. Not for an event below its minSize (rule 6): it spreads from all its
        // cells every generation, so a delayed copy would make the cell spread twice
        if (isDiag[d] && !isBlob && unif_rand() < M_SQRT2 - 1.0) {
          lateNew.push_back(t); lateNewEvent.push_back(f);
        } else {
          nextCell.push_back(t);
          nextEvent.push_back(f);
        }
        noteReached(f, t);
        if (isBlob) pool[(size_t) f].push_back(t);
        if (rej && rejecting[(size_t) f]) {
          newCount[(size_t) f] += 1;
          tryCells[(size_t) f].push_back(t); tryRows[(size_t) f].push_back(outId.size() - 1);
        }
        if (size[(size_t) f] >= cap[(size_t) f]) break;    // full: stop this cell
        if (isBlob && size[(size_t) f] >= floorSz[(size_t) f]) break;  // target reached
      }
    }
    if (usePersist) persistStep(na);
    actCell.swap(nextCell);
    actEvent.swap(nextEvent);
    // rule 15: cells delayed last generation are now due; this generation's wait one more
    actCell.insert(actCell.end(), lateCell.begin(), lateCell.end());
    actEvent.insert(actEvent.end(), lateEvent.begin(), lateEvent.end());
    lateCell.swap(lateNew); lateEvent.swap(lateNewEvent);
    lateNew.clear(); lateNewEvent.clear();

    // rule 8: accept a try that reached minSize; reject one that died below it and restart it
    if (rej) {
      // rule 15: an event with cells to spread next generation, or delayed to the one after, is still alive,
      // even with no catch this generation (its cells delayed last generation have just come due)
      if (diagonalCorrection) {
        std::fill(pending.begin(), pending.end(), 0);
        for (size_t i = 0; i < actEvent.size(); ++i) pending[(size_t) actEvent[i]] = 1;
        for (size_t i = 0; i < lateEvent.size(); ++i) pending[(size_t) lateEvent[i]] = 1;
      }
      for (int f = 0; f < nEvent; ++f) {
        if (!rejecting[(size_t) f]) continue;
        if (size[(size_t) f] >= floorSz[(size_t) f]) {            // accepted: carries on under rule 1
          rejecting[(size_t) f] = 0;
          std::vector<int>().swap(tryCells[(size_t) f]); std::vector<size_t>().swap(tryRows[(size_t) f]);
          continue;
        }
        if (newCount[(size_t) f] > 0) continue;                    // still growing
        if (diagonalCorrection && pending[(size_t) f]) continue;   // rule 15: still has cells to spread
        // rejected: undo this try; it has no cells left in actCell or lateCell
        const std::vector<int> &tc = tryCells[(size_t) f];
        for (size_t i = 0; i < tc.size(); ++i) state[(size_t) tc[i] - 1] = 0;
        if (nStuck > 0 || anyBlobGen) freed.insert(freed.end(), tc.begin(), tc.end());
        const std::vector<size_t> &tr = tryRows[(size_t) f];
        for (size_t i = 0; i < tr.size(); ++i) outId[tr[i]] = 0;
        tryCells[(size_t) f].clear(); tryRows[(size_t) f].clear();
        size[(size_t) f] = 0.0;
        if (useStop) stopCnt[(size_t) f] = 0;
        const int c = loci[f];
        bool restarted = false;
        while (!restarted) {
          tries[(size_t) f] += 1;
          if (tries[(size_t) f] > minSizeTries) break;              // out of tries
          if (state[(size_t) c - 1] != 0) continue;                 // ignition cell taken: a failed try
          state[(size_t) c - 1] = f + 1; size[(size_t) f] = 1.0;
          outId.push_back(f + 1); outCell.push_back(c);
          actCell.push_back(c); actEvent.push_back(f);
          noteReached(f, c);
          tryCells[(size_t) f].push_back(c); tryRows[(size_t) f].push_back(outId.size() - 1);
          restarted = true;
        }
        if (restarted) continue;
        // rule 8 fallback: rules 6-7 from the ignition cell
        tries[(size_t) f] = minSizeTries;
        rejecting[(size_t) f] = 0; fellBack[(size_t) f] = 1;
        std::vector<int>().swap(tryCells[(size_t) f]); std::vector<size_t>().swap(tryRows[(size_t) f]);
        if (state[(size_t) c - 1] != 0) { floorSz[(size_t) f] = 0.0; continue; }   // nowhere to start
        state[(size_t) c - 1] = f + 1; size[(size_t) f] = 1.0;
        outId.push_back(f + 1); outCell.push_back(c);
        actCell.push_back(c); actEvent.push_back(f);
        noteReached(f, c);
        pool[(size_t) f].push_back(c);
      }
      for (size_t i = 0; i < freed.size(); ++i) reopen(freed[i]);
      freed.clear();
    }

    // rule 6: an event below its target with nothing reachable left stops; one that
    // is still below its target but has room to spread stays in play even if it caught nothing
    if (anyFloor) {
      bool keep = false;
      reached.clear();
      for (int f = 0; f < nEvent; ++f) {
        if (!blob[(size_t) f]) continue;
        if (size[(size_t) f] >= floorSz[(size_t) f]) { reached.push_back(f); continue; }
        idle[(size_t) f] = (size[(size_t) f] > startSize[(size_t) f]) ? 0 : idle[(size_t) f] + 1;
        if (!canGrow[(size_t) f] || idle[(size_t) f] >= kIdleMax) {   // stuck (rule 6)
          bool jumped = false;
          std::vector<int> &pc = pool[(size_t) f];
          for (int a = 0; a < jumpTries && !pc.empty(); ++a) {   // rule 7
            size_t j = (size_t) (unif_rand() * (double) pc.size());
            if (j >= pc.size()) j = pc.size() - 1;
            const int from = pc[j];
            // truncated exponential on [jumpLo, jumpHi], by inversion
            const double u = unif_rand();
            const double dist = jumpLo - jumpMeanDist * std::log(1.0 - u * jumpSpan);
            const double ang = 2.0 * M_PI * unif_rand();
            const int dx = (int) std::lround(dist * std::cos(ang));
            const int dy = (int) std::lround(dist * std::sin(ang));
            const int r0 = (from - 1) / numCol, c0 = (from - 1) % numCol;
            const int r1 = r0 + dy, c1 = c0 + dx;
            if (r1 < 0 || r1 >= numRow || c1 < 0 || c1 >= numCol) continue;  // off the landscape
            const int t = r1 * numCol + c1 + 1;
            if (state[(size_t) t - 1] != 0) continue;                      // already reached
            double p = probOf(t, f);
            if (ISNAN(p) || !(p > 0.0)) continue;                          // unreachable
            if (unif_rand() > p) continue;                                 // did not catch
            state[(size_t) t - 1] = f + 1;
            size[(size_t) f] += 1.0;
            outId.push_back(f + 1);
            outCell.push_back(t);
            actCell.push_back(t);
            actEvent.push_back(f);
            noteReached(f, t);
            pc.push_back(t);
            jumped = true;
            break;
          }
          if (!jumped) {                                 // stop where it is
            if (canGrow[(size_t) f]) ++capped;          // stopped by kIdleMax, not for want of room to spread
            idle[(size_t) f] = 0;
            if (rej) { stuckAt[(size_t) f] = floorSz[(size_t) f]; ++nStuck; }   // its cells stay in pool for reopen()
            else std::vector<int>().swap(pool[(size_t) f]);
            floorSz[(size_t) f] = size[(size_t) f];
            continue;
          }
          idle[(size_t) f] = 0;                          // the jump caught
          if (size[(size_t) f] >= floorSz[(size_t) f]) { reached.push_back(f); continue; }
        }
        keep = true;
      }
      // rule 6: an event that reached its target this generation continues from ALL its cells that can still
      // spread (an unreached, reachable neighbour), not only from the cell or two that caught last: the
      // generation that reaches minSize is cut at minSize, so most of it did not catch anything new.
      if (!reached.empty()) {
        std::fill(isReached.begin(), isReached.end(), 0);
        for (size_t i = 0; i < reached.size(); ++i) isReached[(size_t) reached[i]] = 1;
        size_t w = 0;
        for (size_t i = 0; i < actCell.size(); ++i) {
          if (!isReached[(size_t) actEvent[i]]) { actCell[w] = actCell[i]; actEvent[w] = actEvent[i]; ++w; }
        }
        actCell.resize(w); actEvent.resize(w);
        for (size_t k = 0; k < reached.size(); ++k) {
          const int f = reached[k];
          const std::vector<int> &pc = pool[(size_t) f];
          for (size_t i = 0; i < pc.size(); ++i) {
            const int c = pc[i];
            const int colMod = c % numCol;
            bool edge = false;
            for (int d = 0; d < nDir && !edge; ++d) {
              if (dc[d] == -1 && colMod == leftCol) continue;
              if (dc[d] ==  1 && colMod == 0) continue;
              const int t = c + dr[d] * numCol + dc[d];
              if (t < 1 || t > numCell) continue;
              if (state[(size_t) t - 1] != 0) continue;
              const double p = probOf(t, f);
              if (!ISNAN(p) && p > 0.0) edge = true;
            }
            if (edge) { actCell.push_back(c); actEvent.push_back(f); }
          }
          std::vector<int>().swap(pool[(size_t) f]);
        }
      }
      if (keep && actCell.empty()) {                     // only persisting events remain
        for (int f = 0; f < nEvent; ++f)
          if (size[(size_t) f] < floorSz[(size_t) f] && !pool[(size_t) f].empty()) {
            actCell.push_back(pool[(size_t) f][0]); actEvent.push_back(f);
          }
      }
    }
  }

  // rule 13: a spread stopped by `iterations` still has active cells (and, rule 15, held-back ones);
  // flag them by negating their state
  const bool anyAct = !actCell.empty() || !lateCell.empty();
  for (size_t i = 0; i < actCell.size(); ++i)
    if (state[(size_t) actCell[i] - 1] > 0) state[(size_t) actCell[i] - 1] = -state[(size_t) actCell[i] - 1];
  for (size_t i = 0; i < lateCell.size(); ++i)
    if (state[(size_t) lateCell[i] - 1] > 0) state[(size_t) lateCell[i] - 1] = -state[(size_t) lateCell[i] - 1];

  res.id.clear(); res.initialLocus.clear(); res.indices.clear(); res.active.clear();
  for (size_t i = 0; i < outId.size(); ++i) {
    if (outId[i] == 0) continue;                    // rule 8: rejected tries are dropped
    res.id.push_back(outId[i]);
    res.initialLocus.push_back(loci[outId[i] - 1]);
    res.indices.push_back(outCell[i]);
    if (anyAct) res.active.push_back(state[(size_t) outCell[i] - 1] < 0);   // empty for a finished spread
  }
  res.tries.assign(tries.begin(), tries.end());   // all three empty without rule 8
  res.fallback.assign(fellBack.begin(), fellBack.end());
  res.rejecting.assign(rejecting.begin(), rejecting.end());
  res.actCells.assign(actCell.begin(), actCell.end());
  res.iterations = it;
  res.cap.assign(cap.begin(), cap.end());
  res.floor.assign(floorSz.begin(), floorSz.end());
  res.late.assign(lateCell.begin(), lateCell.end());
  res.stuck.assign(stuckAt.begin(), stuckAt.end());
  res.idle.assign(idle.begin(), idle.end());
  res.capped = capped;
  state.swap(stateBuf);
}

// rule 16: a per-event vector's element f, or an empty vector if it is empty
static NumericVector pickNum(NumericVector x, int f) {
  return x.size() ? NumericVector::create(x[f]) : NumericVector(0);
}
static IntegerVector pickInt(IntegerVector x, int f) {
  return x.size() ? IntegerVector::create(x[f]) : IntegerVector(0);
}

// rule 16: the positions of `ev` (1-based events) grouped by event, as CSR arrays: event f's are
// pos[start[f]] .. pos[start[f + 1] - 1], in their order
static void groupByEvent(const IntegerVector &ev, int nEvent, const char *what,
                         std::vector<int> &start, std::vector<int> &pos) {
  start.assign((size_t) nEvent + 1, 0);
  const R_xlen_t n = ev.size();
  for (R_xlen_t i = 0; i < n; ++i) {
    if (ev[i] < 1 || ev[i] > nEvent) stop("`%s` must be between 1 and length(loci).", what);
    ++start[(size_t) ev[i]];
  }
  for (int f = 0; f < nEvent; ++f) start[(size_t) f + 1] += start[(size_t) f];
  pos.resize((size_t) n);
  std::vector<int> fill(start.begin(), start.end() - 1);
  for (R_xlen_t i = 0; i < n; ++i) pos[(size_t) fill[(size_t) ev[i] - 1]++] = (int) i;
}

// rule 16: each event spread on its own by spreadCore(), one after another, on one per-cell state
static List spreadOverlap(int numCol, int numCell, int directions,
                          IntegerVector loci, NumericVector spreadProb,
                          NumericVector maxSize, NumericVector minSize, double iterations,
                          int jumpTries, double jumpMeanDist, int minSizeTries,
                          IntegerVector stopCells, IntegerVector stopEvent, IntegerVector stopAt,
                          int link, NumericVector linkPars, NumericVector linkOffset, bool checkPars,
                          NumericVector persistence, SEXP resume,
                          NumericVector biasX, NumericVector biasY, bool diagonalCorrection,
                          const std::vector<int> &sortedLoci) {
  const int nEvent = (int) loci.size();
  const R_xlen_t nm = maxSize.size(), nmin = minSize.size(), no = linkOffset.size();
  if (nm != 1 && nm != nEvent) stop("`maxSize` must be length 1 or one element per starting cell.");
  if (nmin != 1 && nmin != nEvent) stop("`minSize` must be length 1 or one element per starting cell.");
  if (no != 1 && no != nEvent) stop("`linkOffset` must be length 1 or one per starting cell.");
  if (stopEvent.size() != stopCells.size()) stop("`stopEvent` must be the same length as `stopCells`.");
  const bool useStop = stopCells.size() > 0;
  if (useStop && stopAt.size() != nEvent) stop("`stopAt` must be one element per starting cell.");
  std::vector<int> stopStart, stopPos;
  if (useStop) groupByEvent(stopEvent, nEvent, "stopEvent", stopStart, stopPos);

  const bool resuming = !Rf_isNull(resume);
  IntegerVector rEvent, rCell, rAct, rActEv, rLate, rLateEv, rTries, rRejecting, rFallback, rIdle;
  NumericVector rCap, rFloor, rStuck;
  double it0 = 0.0;
  std::vector<int> rowStart, rowPos, actStart, actPos, lateStart, latePos;
  if (resuming) {
    List r(resume);
    rEvent = r["event"]; rCell = r["cell"]; rAct = r["active"];
    rCap = r["cap"]; rFloor = r["floor"];
    rTries = r["tries"]; rRejecting = r["rejecting"]; rFallback = r["fallback"];
    if (r.containsElementNamed("late")) rLate = r["late"];
    if (r.containsElementNamed("stuck")) rStuck = r["stuck"];
    if (r.containsElementNamed("idle")) rIdle = r["idle"];
    if (r.containsElementNamed("activeEvent")) rActEv = r["activeEvent"];
    if (r.containsElementNamed("lateEvent")) rLateEv = r["lateEvent"];
    it0 = as<double>(r["iterations"]);
    if (rEvent.size() != rCell.size()) stop("`resume`: `event` and `cell` must be the same length.");
    if (rActEv.size() != rAct.size() || rLateEv.size() != rLate.size())
      stop("`resume` with `allowOverlap`: `activeEvent` and `lateEvent` must give the event of each cell of `active` and `late`.");
    if ((rCap.size() != 0 && rCap.size() != nEvent) || rFloor.size() != rCap.size() ||
        (rTries.size() != 0 && rTries.size() != nEvent) || rRejecting.size() != rTries.size() ||
        rFallback.size() != rTries.size() || (rStuck.size() != 0 && rStuck.size() != nEvent) ||
        (rIdle.size() != 0 && rIdle.size() != nEvent))
      stop("`resume`: the per-event vectors must be one element per event, or empty.");
    groupByEvent(rEvent, nEvent, "resume: event", rowStart, rowPos);
    groupByEvent(rActEv, nEvent, "resume: activeEvent", actStart, actPos);
    groupByEvent(rLateEv, nEvent, "resume: lateEvent", lateStart, latePos);
  }

  std::vector<int> state((size_t) numCell, 0);
  std::vector<int> outId, outLocus, outCell, outActive, actCells, actEvents, late, lateEvents;
  std::vector<int> tries((size_t) nEvent, 0), fallback((size_t) nEvent, 0), rejecting((size_t) nEvent, 0),
    idle((size_t) nEvent, 0);
  std::vector<double> cap((size_t) nEvent), floorSz((size_t) nEvent), stuck((size_t) nEvent, 0.0);
  bool anyAct = false, anyTries = false, anyStuck = false, anyIdle = false;
  double it = it0;
  int capped = 0;
  // the positions in `v` of event f's elements, from CSR arrays
  auto subset = [](const IntegerVector &v, const std::vector<int> &start, const std::vector<int> &pos, int f) {
    IntegerVector out(start[(size_t) f + 1] - start[(size_t) f]);
    for (int k = start[(size_t) f], j = 0; k < start[(size_t) f + 1]; ++k, ++j) out[j] = v[pos[(size_t) k]];
    return out;
  };
  // rule 13: event f's part of the spread to continue
  auto resumeOf = [&](int f) {
    const IntegerVector cell1 = subset(rCell, rowStart, rowPos, f);
    return List::create(Named("event") = IntegerVector(cell1.size(), 1), Named("cell") = cell1,
                        Named("active") = subset(rAct, actStart, actPos, f),
                        Named("late") = subset(rLate, lateStart, latePos, f),
                        Named("iterations") = it0,
                        Named("cap") = pickNum(rCap, f), Named("floor") = pickNum(rFloor, f),
                        Named("tries") = pickInt(rTries, f), Named("rejecting") = pickInt(rRejecting, f),
                        Named("fallback") = pickInt(rFallback, f), Named("stuck") = pickNum(rStuck, f),
                        Named("idle") = pickInt(rIdle, f));
  };
  // one event's arguments, allocated once and refilled for each event
  IntegerVector loci1(1), none(0);
  NumericVector max1(1), min1(1), off1(1);
  CoreOut o;
  for (int f = 0; f < nEvent; ++f) {
    if ((f & 255) == 255) Rcpp::checkUserInterrupt();
    loci1[0] = loci[f];
    max1[0] = maxSize[nm == 1 ? 0 : f];
    min1[0] = minSize[nmin == 1 ? 0 : f];
    off1[0] = linkOffset[no == 1 ? 0 : f];
    const bool stops1 = useStop && stopStart[(size_t) f + 1] > stopStart[(size_t) f];
    const IntegerVector sc1 = stops1 ? subset(stopCells, stopStart, stopPos, f) : none;
    const IntegerVector se1 = stops1 ? IntegerVector(sc1.size(), 1) : none;
    const IntegerVector sa1 = stops1 ? IntegerVector::create(stopAt[f]) : none;
    const RObject res1 = resuming ? RObject(resumeOf(f)) : RObject(R_NilValue);
    spreadCore(numCol, numCell, directions, loci1, spreadProb, max1, min1, iterations,
               jumpTries, jumpMeanDist, minSizeTries, sc1, se1, sa1,
               link, linkPars, off1,
               checkPars && f == 0,             // the parameters are the same for every event
               persistence, res1, biasX, biasY, diagonalCorrection, state, sortedLoci, o);
    for (size_t i = 0; i < o.indices.size(); ++i) {
      state[(size_t) o.indices[i] - 1] = 0;             // ready for the next event
      outId.push_back(f + 1);
      outLocus.push_back(loci[f]);
      outCell.push_back(o.indices[i]);
      outActive.push_back(o.active.empty() ? 0 : o.active[i]);
    }
    if (!o.active.empty()) anyAct = true;
    actCells.insert(actCells.end(), o.actCells.begin(), o.actCells.end());
    actEvents.insert(actEvents.end(), o.actCells.size(), f + 1);
    late.insert(late.end(), o.late.begin(), o.late.end());
    lateEvents.insert(lateEvents.end(), o.late.size(), f + 1);
    if (!o.tries.empty()) {
      anyTries = true;
      tries[(size_t) f] = o.tries[0]; fallback[(size_t) f] = o.fallback[0]; rejecting[(size_t) f] = o.rejecting[0];
    }
    if (!o.stuck.empty()) { anyStuck = true; stuck[(size_t) f] = o.stuck[0]; }
    if (!o.idle.empty()) { anyIdle = true; idle[(size_t) f] = o.idle[0]; }
    cap[(size_t) f] = o.cap[0];
    floorSz[(size_t) f] = o.floor[0];
    if (o.iterations > it) it = o.iterations;
    capped += o.capped;
  }

  const IntegerVector noneOut(0);
  return List::create(Named("id") = IntegerVector(outId.begin(), outId.end()),
                      Named("initialLocus") = IntegerVector(outLocus.begin(), outLocus.end()),
                      Named("indices") = IntegerVector(outCell.begin(), outCell.end()),
                      Named("active") = anyAct ? LogicalVector(outActive.begin(), outActive.end()) : LogicalVector(0),
                      Named("tries") = anyTries ? IntegerVector(tries.begin(), tries.end()) : noneOut,
                      Named("fallback") = anyTries ? IntegerVector(fallback.begin(), fallback.end()) : noneOut,
                      Named("rejecting") = anyTries ? IntegerVector(rejecting.begin(), rejecting.end()) : noneOut,
                      Named("actCells") = IntegerVector(actCells.begin(), actCells.end()),
                      Named("actEvents") = IntegerVector(actEvents.begin(), actEvents.end()),
                      Named("iterations") = it,
                      Named("cap") = NumericVector(cap.begin(), cap.end()),
                      Named("floor") = NumericVector(floorSz.begin(), floorSz.end()),
                      Named("late") = IntegerVector(late.begin(), late.end()),
                      Named("lateEvents") = IntegerVector(lateEvents.begin(), lateEvents.end()),
                      Named("stuck") = anyStuck ? NumericVector(stuck.begin(), stuck.end()) : NumericVector(0),
                      Named("idle") = anyIdle ? IntegerVector(idle.begin(), idle.end()) : noneOut,
                      Named("capped") = capped);
}

//' Stochastic outward spread, in C++
//'
//' Internal engine for [spreadCpp()]. See the comments in `src/spread_cpp.cpp`
//' for the rules it implements and how they differ from [spread()].
//'
//' @param numCol Integer; number of raster columns.
//' @param numCell Integer; total number of raster cells.
//' @param directions Integer; 4 or 8.
//' @param loci Integer vector of starting cells, one per event.
//' @param spreadProb Numeric, length 1 or `numCell`; probability of being spread to.
//' @param maxSize Numeric, length 1 or `length(loci)`; maximum cells per event.
//' @param minSize Numeric, length 1 or `length(loci)`; cells each event reaches
//'   with persistence before the normal rule applies (see rule 6). 0 = none.
//' @param jumpTries Integer; jump attempts for an event stuck under minSize (rule 7). 0 = none.
//' @param jumpMeanDist Numeric; mean jump distance in cells (rule 7).
//' @param minSizeTries Integer; rejections per event before falling back to persistence (rule 8). 0 = none.
//' @param iterations Integer; maximum number of generations.
//' @param stopCells Integer vector of stop cells (rule 9); `integer(0)` = none.
//' @param stopEvent Integer, same length as `stopCells`; the event (1-based index into `loci`) each stop cell belongs to.
//' @param stopAt Integer, length `length(loci)`; each event stops when it has reached this many of its own stop cells.
//' @param link Integer; 0 (default) means `spreadProb` is the probability. Above 0, `spreadProb` is a
//'   linear predictor and `link` the link that turns it into a probability, per cell reached (rule 10):
//'   1 = power law, 2 = power law with a lower asymptote, 3 = Richards.
//' @param linkPars Numeric; the link's parameters, in the order of rule 10: either one set
//'   (length 4, 5 and 4 for links 1, 2 and 3), or one set per cell, column-major (that length times `numCell`).
//' @param linkOffset Numeric, length 1 or one per starting cell; added to the linear predictor
//'   of every cell an event probes (event `i` uses element `i`).
//' @param checkPars Logical; `TRUE` (default) checks `linkPars` (no `NA`; `lower`, `nu` and `pc` or `floor` in range) before the spread.
//' @param persistence Numeric, length 0 (none), 1 or `numCell`; the probability that an
//'   active cell stays active (rule 11).
//' @param resume `NULL` for a new spread; otherwise the spread to continue (rule 13):
//'   `event` and `cell` (integer, one per reached cell: its event, 1-based into `loci`, and
//'   cell), `active` (integer; the active cells, in order), `iterations` (generations
//'   already run), and, per event or of length 0, `cap`, `floor`, `tries`, `rejecting`,
//'   `fallback`, and optionally `stuck`, `idle` and `late` (integer; cells caught diagonally
//'   that start spreading a generation late, rule 15, in order). `loci` then holds each event's ignition cell.
//'   With `allowOverlap`, also `activeEvent` and `lateEvent`: the event (1-based) of each cell of
//'   `active` and `late`, since a cell can belong to several events.
//' @param biasX,biasY Numeric, length 1 or `numCell`: logit-scale directional bias vector (east, north) at each cell (rule 14). 0 = isotropic.
//' @param diagonalCorrection Logical; distance-correct diagonal draws (rule 15).
//' @param allowOverlap Logical; events may reach the same cells, but not a cell twice each (rule 16).
//'
//' @return A list of three integer vectors: `id`, `initialLocus`, `indices`; and, per
//'   event, `tries` (rejected attempts, rule 8) and `fallback` (1 if it fell back to rules 6-7).
//'   Also `active` (logical, per cell returned; empty when the spread finished), and the state rule 13 resumes from:
//'   `actCells`, `iterations`, per event `cap`, `floor`, `rejecting` and `stuck` (the
//'   target of an event rule 6 stopped, which a rejected try can restart; 0 if none) and
//'   `idle` (generations in a row an event under minSize has caught nothing), and `late`
//'   (rule 15). Also `capped`: how many events rule 6 stopped because they caught nothing
//'   for 1000 generations. With `allowOverlap`, also `actEvents` and `lateEvents`, the
//'   event of each cell of `actCells` and `late`.
//' @keywords internal
//' @rdname spreadCppEngine
// [[Rcpp::export]]
List spreadCppEngine(int numCol, int numCell, int directions,
                     IntegerVector loci, NumericVector spreadProb,
                     NumericVector maxSize, NumericVector minSize, double iterations,
                     int jumpTries, double jumpMeanDist, int minSizeTries,
                     IntegerVector stopCells, IntegerVector stopEvent, IntegerVector stopAt,
                     int link = 0, NumericVector linkPars = NumericVector::create(),
                     NumericVector linkOffset = NumericVector::create(0.0),
                     bool checkPars = true,
                     NumericVector persistence = NumericVector::create(),
                     SEXP resume = R_NilValue,
                     NumericVector biasX = NumericVector::create(0.0),
                     NumericVector biasY = NumericVector::create(0.0),
                     bool diagonalCorrection = false, bool allowOverlap = false) {
  checkGridCpp(numCol, numCell, directions);
  std::vector<int> sortedLoci;                     // rule 10: every event's starting cell has p = 1
  if (link > 0) {
    sortedLoci.assign(loci.begin(), loci.end());
    std::sort(sortedLoci.begin(), sortedLoci.end());
  }
  if (loci.size() == 0) {
    IntegerVector e(0);
    return List::create(Named("id") = e, Named("initialLocus") = e, Named("indices") = e,
                        Named("tries") = e, Named("fallback") = e);
  }
  if (allowOverlap)
    return spreadOverlap(numCol, numCell, directions, loci, spreadProb, maxSize, minSize, iterations,
                         jumpTries, jumpMeanDist, minSizeTries, stopCells, stopEvent, stopAt,
                         link, linkPars, linkOffset, checkPars, persistence, resume,
                         biasX, biasY, diagonalCorrection, sortedLoci);
  std::vector<int> state((size_t) numCell, 0);
  CoreOut res;
  spreadCore(numCol, numCell, directions, loci, spreadProb, maxSize, minSize, iterations,
             jumpTries, jumpMeanDist, minSizeTries, stopCells, stopEvent, stopAt,
             link, linkPars, linkOffset, checkPars, persistence, resume,
             biasX, biasY, diagonalCorrection, state, sortedLoci, res);
  return coreList(res);
}
