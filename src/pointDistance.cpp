#include <Rcpp.h>
#include <cmath>
using namespace Rcpp;

// Pairwise distances (and optionally angles) from `from` points to `to` points,
// for distanceFromEachPoint(). The arithmetic is the same as .pointDistance(),
// operation for operation, so results are identical, not just close:
//   * with a maxDistance, a pair is kept if |dx| <= maxDistance, |dy| <= maxDistance
//     and its distance <= maxDistance, in `to` order;
//   * dists = sqrt(run * run + rise * rise);
//   * angles = pi / 2 - atan2(rise, run), with rise = fromY - toY and
//     run = toX - fromX without a maxDistance, but fromX - toX with one. This
//     sign difference is in .pointDistance() and is kept so results do not change.
// No cbind and no matrices: the kept pairs are counted, then written once into
// vectors of the right length.

namespace {

// Calls keep(j, dist, run, rise) for each kept `to` point j (0-based).
template <typename Keep>
inline void scanTo(double fx, double fy, const double *tx, const double *ty, R_xlen_t nTo,
                   double maxDistance, bool hasMax, Keep keep) {
  for (R_xlen_t j = 0; j < nTo; ++j) {
    const double dxTo = tx[j] - fx; // .pointDistance's first `run`: to - from
    const double rise = fy - ty[j];
    double run = dxTo;
    if (hasMax) {
      if (!(std::fabs(dxTo) <= maxDistance)) continue;
      if (!(std::fabs(ty[j] - fy) <= maxDistance)) continue;
      run = fx - tx[j];
    }
    const double d = std::sqrt(run * run + rise * rise);
    if (hasMax && !(d <= maxDistance)) continue;
    keep(j, d, run, rise);
  }
}

inline double angleOf(double rise, double run) {
  return M_PI / 2 - std::atan2(rise, run);
}

} // namespace

//' Pairwise distances between points, without intermediate matrices
//'
//' Internal kernels of [distanceFromEachPoint()]. `pointDistancesCpp` takes each
//' `from` point in turn and returns the `to` points within `maxDistance` (all of
//' them if `maxDistance` is `NA`), in `to` order. `pointDistanceOneCpp` does the
//' same for one `from` point.
//'
//' @param fromX,fromY Numeric vectors, the `from` coordinates.
//' @param toX,toY Numeric vectors, the `to` coordinates.
//' @param maxDistance Numeric scalar, or `NA` for no limit.
//' @param angles Logical: also return the angles.
//'
//' @return A list with `fromIndex` (`pointDistancesCpp` only) and `toIndex`
//'   (1-based integers), `dists` and, if `angles`, `angles`.
//' @noRd
// [[Rcpp::export]]
List pointDistancesCpp(NumericVector fromX, NumericVector fromY,
                       NumericVector toX, NumericVector toY,
                       double maxDistance, bool angles) {
  const R_xlen_t nFrom = fromX.size(), nTo = toX.size();
  const bool hasMax = !ISNAN(maxDistance);
  const double *fx = REAL(fromX), *fy = REAL(fromY), *tx = REAL(toX), *ty = REAL(toY);

  R_xlen_t n = 0;
  if (hasMax) {
    for (R_xlen_t i = 0; i < nFrom; ++i)
      scanTo(fx[i], fy[i], tx, ty, nTo, maxDistance, true,
             [&](R_xlen_t, double, double, double) { ++n; });
  } else {
    n = nFrom * nTo;
  }

  IntegerVector fromIndex = no_init(n), toIndex = no_init(n);
  NumericVector dists = no_init(n), angs = no_init(angles ? n : 0);
  int *fi = INTEGER(fromIndex), *ti = INTEGER(toIndex);
  double *di = REAL(dists), *ai = REAL(angs);
  R_xlen_t pos = 0;
  for (R_xlen_t i = 0; i < nFrom; ++i) {
    const int from1 = static_cast<int>(i + 1);
    scanTo(fx[i], fy[i], tx, ty, nTo, maxDistance, hasMax,
           [&](R_xlen_t j, double d, double run, double rise) {
             fi[pos] = from1;
             ti[pos] = static_cast<int>(j + 1);
             di[pos] = d;
             if (angles) ai[pos] = angleOf(rise, run);
             ++pos;
           });
  }
  List res = List::create(_["fromIndex"] = fromIndex, _["toIndex"] = toIndex,
                          _["dists"] = dists);
  if (angles) res["angles"] = angs;
  return res;
}

//' @noRd
//' @param fx,fy Numeric scalars, one `from` point.
// [[Rcpp::export]]
List pointDistanceOneCpp(double fx, double fy, NumericVector toX, NumericVector toY,
                         double maxDistance, bool angles) {
  const R_xlen_t nTo = toX.size();
  const bool hasMax = !ISNAN(maxDistance);
  const double *tx = REAL(toX), *ty = REAL(toY);

  R_xlen_t n = 0;
  if (hasMax) {
    scanTo(fx, fy, tx, ty, nTo, maxDistance, true,
           [&](R_xlen_t, double, double, double) { ++n; });
  } else {
    n = nTo;
  }

  IntegerVector toIndex = no_init(n);
  NumericVector dists = no_init(n), angs = no_init(angles ? n : 0);
  int *ti = INTEGER(toIndex);
  double *di = REAL(dists), *ai = REAL(angs);
  R_xlen_t pos = 0;
  scanTo(fx, fy, tx, ty, nTo, maxDistance, hasMax,
         [&](R_xlen_t j, double d, double run, double rise) {
           ti[pos] = static_cast<int>(j + 1);
           di[pos] = d;
           if (angles) ai[pos] = angleOf(rise, run);
           ++pos;
         });
  List res = List::create(_["toIndex"] = toIndex, _["dists"] = dists);
  if (angles) res["angles"] = angs;
  return res;
}
