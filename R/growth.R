utils::globalVariables(c("Year"))

#' MPB red top growth function
#'
#' From Cooke and Carroll (2017).
#'
#' @param x log beetle density (trees/ha/yr): natural log for `"Boone2011"`
#'   (Cooke 2013, Box 1), `log10` for the Berryman (1979) datasets.
#' @param s climate suitability factor
#' @param dataset dataset name used for fitting:
#'                one of `"Berryman1979_fit"`, `"Berryman1979_forced"`, `"Boone2011"`.
#' @param growthData MPB red top growth data with which to fit.
#' @param year For `dataset = "Boone2011"`, the `Year` in `growthData` used as
#'   the baseline for unweakened hosts. Default `2004`.
#' @param crowding For `dataset = "Boone2011"`, the coefficient of the crowding term,
#'   `crowding * N^a`, that lowers recruitment at high density. Default `0.03`, Boone's curve.
#'   `0` removes crowding.
#'
#' @return Log recruitment, `log(x[t] / x[t-1])`, in the same base as `x`.
#'
#' @export
#' @importFrom amc hill logit
#' @importFrom stats lm predict poly
growthFunction <- function(x, s, dataset, growthData, year = 2004, crowding = 0.03) {
  switch(dataset,
         "Berryman1979_fit" = {
           # function(x, s, dataset) {
           # TODO: check this works
           m <- lm(log10Rt ~ poly(log10Xtm1, 3, raw = TRUE), data = growthData)
           s * unname(predict(m, newdata = data.frame(log10Xtm1 = x)))
           # }
         },
         "Berryman1979_forced" = {
           #function(x, s) {
           # TODO: check this works
           poly3.params <- c(1.1, -0.2, -0.9, -0.24)
           s * (poly3.params[4] * x^3 + poly3.params[3] * x^2 + poly3.params[2] * x + poly3.params[1])
           #}
         },
         "Boone2011" = {
           #function(x, s) {
           ## x is number of attacked trees (ATKTREES)
           ## s is scaling parameter (0,1), based on climate (CLIMATE)

           ## mortality from emigration/dispersal
           # r: relative stocking value (0,1)
           # d: slope parameter [1,Inf)
           # s: scaling parameter (0,1)
           m_e <- function(r, d, s) {
             s * exp(1 - d * r)
           }

           # use `year` (default 2004) as baseline for unweakened hosts (i.e., a good year for trees)
           m <- lm(amc::logit(PropKilled) ~ log(Attacked), data = growthData[growthData$Year == year, ])
           a <- 0.85            ## a: slope parameter, how quickly the curve drops off
           d <- 3               ## d: slope parameter [1,Inf)
           r <- 0.2             ## r: relative stocking value (0,1) ## TODO: link this to stand depletion
           ## s: scaling parameter (0,1) -- provided by climate suitability map
           yint2 <- 0.9         ## from MacQuarrie 2011 (Fig 3d); TODO: extract from raw data
           yint <- yint2 + 0.3  ## somewhat arbitrary; chosen so that the resulting curve passes 1 when flexed

           # resulting function
           log(amc::hill(m$coefficients[[1]], m$coefficients[[2]], exp(a * x))) +
             (yint - m_e(r, d, s) - crowding * exp(a * x))
           #}
         }
  )
}

#' MPB recruitment function
#'
#' From Cooke & Carroll (2017).
#'
#' @param xtminus1 previous year's attack density
#' @param cs climate suitability factor
#' @param dataset dataset name used for fitting:
#'                one of `"Berryman1979_fit"`, `"Berryman1979_forced"`, `"Boone2011"`.
#' @param massAttacksMap `SpatRaster` of red attack densities, or a number
#'   giving the hectares per pixel.
#' @param growthData MPB red top growth data with which to fit.
#' @param booneYr For `dataset = "Boone2011"`, the baseline year(s) passed to
#'   `growthFunction()`. With several years, growth is the mean of the curves.
#'   Default `2004`.
#'
#' @export
#' @importFrom terra res
xt <- function(xtminus1, cs, dataset, massAttacksMap, growthData, booneYr = 2004) {
  if (inherits(massAttacksMap, "SpatRaster")) {
    map.NumHaPerPixel <- prod(res(massAttacksMap)) / 1e4
  } else {
    map.NumHaPerPixel <- massAttacksMap
  }
  ## growth curves are per ha; xtminus1 is per pixel
  xtminus1.ha <- xtminus1 / map.NumHaPerPixel
  ## the curves are on log axes: natural log for Boone2011, log10 for Berryman (1979)
  base <- if (identical(dataset, "Boone2011")) exp(1) else 10
  per.ha <- lapply(booneYr, function(yr) {
    base^growthFunction(log(xtminus1.ha, base = base), cs, dataset, growthData, year = yr) * xtminus1.ha
  })
  per.ha <- Reduce(`+`, per.ha) / length(booneYr)
  return(map.NumHaPerPixel * per.ha)
}
