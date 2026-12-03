Known issues: <https://github.com/PredictiveEcology/SpaDES.core/issues>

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

