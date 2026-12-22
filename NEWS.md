Known issues: <https://github.com/PredictiveEcology/SpaDES.core/issues>

version 0.1.3.9008
==================

## new features
* `growthFunction(crowding = 0.03)`: the coefficient of Boone's crowding term, so a caller can fit it. The default gives the same values as before; `0` removes crowding.

version 0.1.3.9007
==================

## bug fixes
* `kernelSpreadCpp(normalize = TRUE)` is now the default: the corrected kernel, in which each source's shares sum to 1, is what callers get unless they ask for the old values.

version 0.1.3.9006
==================

## bug fixes
* `kernelSpreadCpp()`: each source's shares can sum to 1 over the kernel's reach (`maxDistance`; new argument `normalize`). Before, a cell's share was the kernel's density at its centre times its area, and the wind moved each target by an amount that grows with distance, so a source could send out 0.2 to 3 times its dispersers. `normalize = FALSE` gives the earlier values.

version 0.1.3.9005
==================

## new features
* `kernelSpreadCpp()`: mpbRedTopSpread's dispersal (a Weibull, or a short and a long Weibull, with wind advection) summed over target cells in C++. It gives exactly the values of `SpaDES.tools::distanceFromEachPoint()` with the module's R kernel, which took 83% of a 343 s objective evaluation on the ecoregions study area.

version 0.1.3.9004
==================

## bug fixes
* `xt()` used `log10` for the `"Boone2011"` curve, which is on natural-log axes. Growth now rises to a peak (about 1.7 at 20 trees/ha with `cs = 0`) and falls back below 1 above about 73 trees/ha; before, it kept rising to 1000 trees/ha and was far too low at low densities.

version 0.1.3.9003
==================

## bug fixes
* `xt()` now accepts hectares per pixel as a number, which is what `mpbRedTopSpread` passes; it previously errored in `terra::res()`.
* `xt()` converts per-pixel attack counts to per-ha before applying the per-ha growth curve.

## new features
* `growthFunction()` gains `year` and `xt()` gains `booneYr` (both default 2004) to choose, or average over, the Boone baseline year(s).

version 0.1.3
=============

## new features
* First full releaste of spatial population spread model for Mountain Pine Beetle

## dependencies

## bug fixes

