#include <Rcpp.h>
#include <Rmath.h>
#include <cmath>
using namespace Rcpp;

// No fused multiply-add: kernelSpreadCpp() must round exactly as R's kernel does (identical()). A compiler that
// fuses a*b + c rounds once where R rounds twice (CI on Ubuntu 26.04 and macOS: differences of 1e-14). Set
// here, not in Makevars, where R CMD check calls -ffp-contract non-portable.
#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#endif

namespace {

// The share of a source's dispersers that lands in a cell at distance d: the Weibull density, then with
// perCellShare its 2-D density f(d) / (2 pi d) times the cell's area, or within the cell's own radius R the
// chance of landing there (pweibull(R)). Exactly mpbRedTopSpread's kernelShare()/kernelFn().
inline double weibullShare(double d, double shape, double scale, bool perCellShare, double cellArea,
                           double R, double cdfR, double dZero) {
  if (perCellShare && d < R) return cdfR;
  if (d > dZero) return 0; // dweibull() is exactly 0 here: see zeroDistance()
  double prob = R::dweibull(d, shape, scale, 0);
  if (!std::isfinite(prob)) prob = 0;
  if (perCellShare) prob = prob / (2 * M_PI * d) * cellArea;
  return prob;
}

// The distance beyond which R's dweibull() is exactly 0 in double precision: it multiplies by exp(-(d/scale)^shape),
// which is 0 once (d/scale)^shape exceeds about 745.13. 760 leaves a margin for rounding, so skipping these pairs
// changes nothing. Inf when it would be beyond any distance.
inline double zeroDistance(double shape, double scale) {
  const double z = scale * std::pow(760.0, 1.0 / shape);
  return std::isfinite(z) ? z : R_PosInf;
}

// A source's raw shares summed over every cell within maxDistance of it: the cells of an unbounded grid of
// cell side res, centred on the source, whatever the target cells are. ax, ay: the source's advection (0, 0 for
// no wind). The same pair rule (|dx|, |dy|, distance <= maxDistance) and share as kernelSpreadCpp().
inline double latticeSum(double ax, double ay, bool advect, double maxDistance, double res, double shape,
                         double scale, bool perCellShare, double cellArea, double R, double cdfR, double dZero) {
  const long n = static_cast<long>(std::floor(maxDistance / res));
  double total = 0;
  for (long k = -n; k <= n; ++k) {
    for (long l = -n; l <= n; ++l) {
      const double dx = k * res, dy = l * res;
      const double d0 = std::sqrt(dx * dx + dy * dy);
      if (!(d0 <= maxDistance)) continue;
      double d = d0;
      if (advect) {
        const double nx = dx - ax * d0, ny = dy - ay * d0;
        d = std::sqrt(nx * nx + ny * ny);
      }
      total += weibullShare(d, shape, scale, perCellShare, cellArea, R, cdfR, dZero);
    }
  }
  return total;
}

} // namespace

//' Dispersers from each source cell summed over the target cells (C++)
//'
//' The C++ version of `SpaDES.tools::distanceFromEachPoint(cumulativeFn = "+")` with mpbRedTopSpread's
//' `distanceFunction()`, for the Weibull kernels: a single Weibull with wind advection, or a mixture of a short
//' Weibull (no wind) and a long one (with wind). It gives the same values: the same pairs, the same arithmetic
//' in the same order.
//'
//' @param fromX,fromY,toX,toY Coordinates used to find the pairs and their distance before wind (the integer
//'   cell centres `distanceFromEachPoint()` is given).
//' @param fromXc,fromYc,toXc,toYc Cell-centre coordinates used for the wind-advected distance.
//' @param fromCell,toCell Cell numbers (stay-home: the target is the source cell).
//' @param fromWeight Dispersers in each source cell.
//' @param advX,advY Per source: sin and cos of the wind direction times advection magnitude times wind speed.
//' @param maxDistance Pairs farther apart (before wind) are skipped; `NA` for none.
//' @param shape,scale The Weibull (the mixture's long part, moved by wind).
//' @param mixShort Share of the short part; `NA` for a single Weibull.
//' @param shapeShort,scaleShort The mixture's short part.
//' @param perCellShare,cellArea,stayHome As `distanceFunction()`.
//' @param advect Whether wind moves the dispersers (`p_advectionMag > 0`).
//' @param normalize If `TRUE` (the default), each part of the kernel (the single Weibull, or the mixture's short and long
//'   parts) is divided by its shares summed over every cell within `maxDistance` of the source (on an unbounded
//'   grid of square cells of area `cellArea`, not only the target cells), so a source's shares sum to 1 over
//'   that reach. Without it they do not: each cell gets the kernel's density at its centre times its area, and
//'   the wind moves each target by an amount that grows with its distance, so a source's shares can sum to
//'   far more or far less than 1. Dispersers landing on cells that are not targets (no host, outside the study
//'   area) are still lost. Needs a finite `maxDistance`. `FALSE` gives the earlier, uncorrected values.
//' @return The summed dispersers per target, in `to` order.
//' @export
// [[Rcpp::export]]
NumericVector kernelSpreadCpp(NumericVector fromX, NumericVector fromY, NumericVector toX, NumericVector toY,
                              NumericVector fromXc, NumericVector fromYc, NumericVector toXc, NumericVector toYc,
                              IntegerVector fromCell, IntegerVector toCell, NumericVector fromWeight,
                              NumericVector advX, NumericVector advY, bool advect, double maxDistance,
                              double shape, double scale, double mixShort, double shapeShort, double scaleShort,
                              bool perCellShare, double cellArea, double stayHome, bool normalize = true) {
  const R_xlen_t nFrom = fromX.size(), nTo = toX.size();
  const bool hasMax = !ISNAN(maxDistance), mix = !ISNAN(mixShort);
  const double R = std::sqrt(cellArea / M_PI);
  const double cdfR = perCellShare ? R::pweibull(R, shape, scale, 1, 0) : 0;
  const double cdfRShort = (perCellShare && mix) ? R::pweibull(R, shapeShort, scaleShort, 1, 0) : 0;
  const double dZero = zeroDistance(shape, scale), dZeroShort = mix ? zeroDistance(shapeShort, scaleShort) : 0;
  if (normalize && !hasMax) Rcpp::stop("normalize = TRUE needs a finite maxDistance");
  const double res = std::sqrt(cellArea);
  // the mixture's short part has no wind: one sum for every source
  const double sumShort = (normalize && mix) ?
    latticeSum(0, 0, false, maxDistance, res, shapeShort, scaleShort, perCellShare, cellArea, R, cdfRShort, dZeroShort) : 1;
  const double sumLongNoWind = (normalize && !advect) ?
    latticeSum(0, 0, false, maxDistance, res, shape, scale, perCellShare, cellArea, R, cdfR, dZero) : 1;
  NumericVector cum(nTo); // zeros
  double *cv = REAL(cum);
  const double *tx = REAL(toX), *ty = REAL(toY), *txc = REAL(toXc), *tyc = REAL(toYc);
  for (R_xlen_t i = 0; i < nFrom; ++i) {
    if (i % 256 == 0) Rcpp::checkUserInterrupt();
    const double fx = fromX[i], fy = fromY[i], fxc = fromXc[i], fyc = fromYc[i];
    const double ax = advX[i], ay = advY[i], w = fromWeight[i];
    const int fc = fromCell[i];
    // normalize: divide each part by its sum over the source's reach (0 when nothing lands: all lost)
    const double sumLong = !normalize ? 1 : (advect ?
      latticeSum(ax, ay, true, maxDistance, res, shape, scale, perCellShare, cellArea, R, cdfR, dZero) : sumLongNoWind);
    const double wLong = sumLong > 0 ? 1 / sumLong : 0, wShort = sumShort > 0 ? 1 / sumShort : 0;
    for (R_xlen_t j = 0; j < nTo; ++j) {
      // the pair and its distance as SpaDES.tools' pointDistanceOneCpp() finds them
      const double dxTo = tx[j] - fx;
      const double rise = fy - ty[j];
      double run = dxTo;
      if (hasMax) {
        if (!(std::fabs(dxTo) <= maxDistance)) continue;
        if (!(std::fabs(ty[j] - fy) <= maxDistance)) continue;
        run = fx - tx[j];
      }
      const double d0 = std::sqrt(run * run + rise * rise);
      if (hasMax && !(d0 <= maxDistance)) continue;
      // wind: the target point moves back by the advection times the distance (distanceFunction())
      double d = d0;
      if (advect) {
        const double nx = txc[j] - ax * d0;
        const double ny = tyc[j] - ay * d0;
        d = std::sqrt((fxc - nx) * (fxc - nx) + (fyc - ny) * (fyc - ny));
      }
      double prob;
      if (mix) {
        // wShort, wLong are 1 without normalize: x * 1 is exact, so the values are unchanged
        prob = mixShort * weibullShare(d0, shapeShort, scaleShort, perCellShare, cellArea, R, cdfRShort, dZeroShort) * wShort +
          (1 - mixShort) * weibullShare(d, shape, scale, perCellShare, cellArea, R, cdfR, dZero) * wLong;
      } else {
        prob = weibullShare(d, shape, scale, perCellShare, cellArea, R, cdfR, dZero) * wLong;
      }
      if (stayHome > 0) prob = (1 - stayHome) * prob + stayHome * (toCell[j] == fc);
      cv[j] = cv[j] + prob * w;
    }
  }
  return cum;
}
