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
//' @return The summed dispersers per target, in `to` order.
//' @export
// [[Rcpp::export]]
NumericVector kernelSpreadCpp(NumericVector fromX, NumericVector fromY, NumericVector toX, NumericVector toY,
                              NumericVector fromXc, NumericVector fromYc, NumericVector toXc, NumericVector toYc,
                              IntegerVector fromCell, IntegerVector toCell, NumericVector fromWeight,
                              NumericVector advX, NumericVector advY, bool advect, double maxDistance,
                              double shape, double scale, double mixShort, double shapeShort, double scaleShort,
                              bool perCellShare, double cellArea, double stayHome) {
  const R_xlen_t nFrom = fromX.size(), nTo = toX.size();
  const bool hasMax = !ISNAN(maxDistance), mix = !ISNAN(mixShort);
  const double R = std::sqrt(cellArea / M_PI);
  const double cdfR = perCellShare ? R::pweibull(R, shape, scale, 1, 0) : 0;
  const double cdfRShort = (perCellShare && mix) ? R::pweibull(R, shapeShort, scaleShort, 1, 0) : 0;
  const double dZero = zeroDistance(shape, scale), dZeroShort = mix ? zeroDistance(shapeShort, scaleShort) : 0;
  NumericVector cum(nTo); // zeros
  double *cv = REAL(cum);
  const double *tx = REAL(toX), *ty = REAL(toY), *txc = REAL(toXc), *tyc = REAL(toYc);
  for (R_xlen_t i = 0; i < nFrom; ++i) {
    if (i % 256 == 0) Rcpp::checkUserInterrupt();
    const double fx = fromX[i], fy = fromY[i], fxc = fromXc[i], fyc = fromYc[i];
    const double ax = advX[i], ay = advY[i], w = fromWeight[i];
    const int fc = fromCell[i];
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
        prob = mixShort * weibullShare(d0, shapeShort, scaleShort, perCellShare, cellArea, R, cdfRShort, dZeroShort) +
          (1 - mixShort) * weibullShare(d, shape, scale, perCellShare, cellArea, R, cdfR, dZero);
      } else {
        prob = weibullShare(d, shape, scale, perCellShare, cellArea, R, cdfR, dZero);
      }
      if (stayHome > 0) prob = (1 - stayHome) * prob + stayHome * (toCell[j] == fc);
      cv[j] = cv[j] + prob * w;
    }
  }
  return cum;
}
