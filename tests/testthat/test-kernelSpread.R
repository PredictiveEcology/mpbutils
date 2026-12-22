## kernelSpreadCpp() must give what mpbRedTopSpread computed with SpaDES.tools::distanceFromEachPoint()
## and its distanceFunction() (2026-12-14: that R path was 83% of a 343 s ecoregions objective evaluation).
## On Linux (where MPB runs) the results are bit-identical (identical(), also on the real MPB objective); the
## tolerance allows last-bit rounding differences of other compilers (Windows with R 4.5: equal, not identical).
## refDistFn is that distanceFunction(), Weibull kernels only (kernelFn/kernelShare/kernelCdf inlined).
refDistFn <- function(dist, landscape, fromCell, toCells, propPineRas, p_advectionMag, windDir, windSpeed,
                      shape, scale, perCellShare, cellArea, p_stayHome = 0,
                      shapeShort = NULL, scaleShort = NULL, p_mixShort = NULL) {
  dist0 <- if (is.null(dim(dist))) dist else dist[, 1, drop = TRUE]
  share <- function(d, shape, scale) {
    prob <- dweibull(d, scale = scale, shape = shape)
    prob[!is.finite(prob)] <- 0
    if (isTRUE(perCellShare)) {
      R <- sqrt(cellArea / pi)
      own <- d < R
      prob[!own] <- prob[!own] / (2 * pi * d[!own]) * cellArea
      if (any(own)) prob[own] <- stats::pweibull(R, shape = shape, scale = scale)
    }
    prob
  }
  if (p_advectionMag > 0) {
    fromXY <- terra::xyFromCell(propPineRas, fromCell)
    toXYs <- terra::xyFromCell(propPineRas, toCells)
    if (length(windDir) > 1) {
      windDir <- windDir[fromCell]
      windSpeed <- windSpeed[fromCell]
    }
    pAdvecMagTimesWindSpeed <- p_advectionMag * windSpeed
    radWindDir <- (windDir * pi) / 180
    advectionXY <- c(x = sin(radWindDir) * pAdvecMagTimesWindSpeed, y = cos(radWindDir) * pAdvecMagTimesWindSpeed)
    x <- toXYs[, "x"] - advectionXY[1] * dist
    y <- toXYs[, "y"] - advectionXY[2] * dist
    if (!is.null(dim(dist))) dist <- dist[, 1, drop = TRUE]
    dist <- sqrt((fromXY[, "x"] - x)^2 + (fromXY[, "y"] - y)^2)
  }
  prob <- if (!is.null(p_mixShort)) {
    p_mixShort * share(dist0, shapeShort, scaleShort) + (1 - p_mixShort) * share(dist, shape, scale)
  } else share(dist, shape, scale)
  if (p_stayHome > 0) prob <- (1 - p_stayHome) * prob + p_stayHome * (toCells == fromCell)
  prob * landscape[fromCell]
}

## A 30 x 30 grid of 500 m cells; integer cell-centre coordinates (as mpbRedTopSpread passes them)
setupGrid <- function(seed) {
  set.seed(seed)
  r <- terra::rast(nrows = 30, ncols = 30, xmin = 190715.4, xmax = 190715.4 + 15000, ymin = 6002702,
                   ymax = 6002702 + 15000, crs = "EPSG:3400")
  land <- terra::setValues(r, rpois(terra::ncell(r), 2) * (runif(terra::ncell(r)) < 0.2))
  starts <- which(terra::values(land, mat = FALSE) > 0)
  toCells <- sort(sample(terra::ncell(r), 400))
  asInt <- function(cells) { m <- terra::xyFromCell(r, cells); matrix(as.integer(floor(m + 0.5)), ncol = 2, dimnames = list(NULL, c("x", "y"))) }
  list(r = r, land = land, starts = starts, from = asInt(starts), to = asInt(toCells),
       windDir = runif(terra::ncell(r), 0, 360), windSpeed = runif(terra::ncell(r), 0, 3))
}

cppVsRef <- function(g, maxDistance, adv, long, short = NULL, mixShort = NULL, perCellShare = TRUE, stayHome = 0) {
  ref <- SpaDES.tools::distanceFromEachPoint(
    from = g$from, to = g$to, landscape = g$land, angles = TRUE, cumulativeFn = "+", distFn = refDistFn,
    maxDistance = maxDistance, propPineRas = g$r, p_advectionMag = adv, windDir = g$windDir,
    windSpeed = g$windSpeed, shape = long[1], scale = long[2], perCellShare = perCellShare,
    cellArea = prod(terra::res(g$r)), p_stayHome = stayHome,
    shapeShort = short[1], scaleShort = short[2], p_mixShort = mixShort)
  fromCell <- terra::cellFromXY(g$land, g$from); toCells <- terra::cellFromXY(g$land, g$to)
  fc <- terra::xyFromCell(g$r, fromCell); tc <- terra::xyFromCell(g$r, toCells)
  rad <- (g$windDir[fromCell] * pi) / 180; a <- adv * g$windSpeed[fromCell]
  val <- kernelSpreadCpp(
    fromX = as.numeric(g$from[, "x"]), fromY = as.numeric(g$from[, "y"]),
    toX = as.numeric(g$to[, "x"]), toY = as.numeric(g$to[, "y"]),
    fromXc = fc[, "x"], fromYc = fc[, "y"], toXc = tc[, "x"], toYc = tc[, "y"],
    fromCell = as.integer(fromCell), toCell = as.integer(toCells),
    fromWeight = terra::values(g$land, mat = FALSE)[fromCell], advX = sin(rad) * a, advY = cos(rad) * a,
    advect = adv > 0, maxDistance = maxDistance, shape = long[1], scale = long[2],
    mixShort = if (is.null(mixShort)) NA_real_ else mixShort,
    shapeShort = if (is.null(short)) NA_real_ else short[1], scaleShort = if (is.null(short)) NA_real_ else short[2],
    perCellShare = perCellShare, cellArea = prod(terra::res(g$r)), stayHome = stayHome,
    normalize = FALSE) # the R reference is the uncorrected kernel
  ## column 3: with no maxDistance, distanceFromEachPoint() names it "dists", not "val"
  list(ref = unname(as.numeric(ref[, 3])), cpp = val)
}

test_that("kernelSpreadCpp() equals distanceFromEachPoint() with the R kernel: single Weibull", {
  skip_if_not_installed("SpaDES.tools")
  g <- setupGrid(1)
  for (args in list(list(maxDistance = 8000, adv = 0.4), list(maxDistance = NA_real_, adv = 0),
                    list(maxDistance = 5000, adv = 1.3), list(maxDistance = 8000, adv = 0.4, stayHome = 0.2),
                    list(maxDistance = 8000, adv = 0.4, perCellShare = FALSE))) {
    out <- do.call(cppVsRef, c(list(g = g, long = c(0.9, 1200)), args))
    expect_equal(out$cpp, out$ref, tolerance = 1e-12)
    expect_gt(sum(out$cpp), 0)
  }
})

test_that("kernelSpreadCpp() equals distanceFromEachPoint() with the R kernel: Weibull mixture", {
  skip_if_not_installed("SpaDES.tools")
  g <- setupGrid(2)
  for (args in list(list(maxDistance = 10000, adv = 0.6), list(maxDistance = NA_real_, adv = 0),
                    list(maxDistance = 10000, adv = 0.6, perCellShare = FALSE))) {
    out <- do.call(cppVsRef, c(list(g = g, long = c(0.35, 4000), short = c(1.4, 300), mixShort = 0.7), args))
    expect_equal(out$cpp, out$ref, tolerance = 1e-12)
    expect_gt(sum(out$cpp), 0)
  }
})

test_that("kernelSpreadCpp() skips pairs where the density is exactly 0, and still equals the R kernel", {
  skip_if_not_installed("SpaDES.tools")
  ## short kernels whose density underflows to 0 within the 15 km grid (250 x 760^(1/2.5) = 3.5 km;
  ## 400 x 760^(1/3) = 3.7 km), with and without per-cell share and wind
  g <- setupGrid(3)
  for (args in list(list(maxDistance = 15000, adv = 0.6, long = c(0.5, 3000), short = c(2.5, 250), mixShort = 0.6),
                    list(maxDistance = 15000, adv = 0, long = c(3, 400)),
                    list(maxDistance = 15000, adv = 0.8, long = c(3, 400), perCellShare = FALSE),
                    list(maxDistance = NA_real_, adv = 0.3, long = c(1.2, 2000), short = c(3, 200), mixShort = 0.9))) {
    out <- do.call(cppVsRef, c(list(g = g), args))
    expect_equal(out$cpp, out$ref, tolerance = 1e-12)
    expect_gt(sum(out$cpp), 0)
  }
})

## normalize = TRUE: one source's shares, summed over every cell within maxDistance, are 1
oneSourceSum <- function(normalize, long, short = NULL, mixShort = NULL, adv = c(0, 0), stayHome = 0,
                         maxDistance = 5000, res = 500, n = 41) {
  cc <- (seq_len(n) - (n + 1) / 2) * res # cell centres; the source is the middle cell
  to <- as.matrix(expand.grid(x = cc, y = cc))
  mid <- which(to[, "x"] == 0 & to[, "y"] == 0)
  sum(kernelSpreadCpp(
    fromX = 0, fromY = 0, toX = to[, "x"], toY = to[, "y"], fromXc = 0, fromYc = 0, toXc = to[, "x"], toYc = to[, "y"],
    fromCell = mid, toCell = seq_len(nrow(to)), fromWeight = 1, advX = adv[1], advY = adv[2],
    advect = any(adv != 0), maxDistance = maxDistance, shape = long[1], scale = long[2],
    mixShort = if (is.null(mixShort)) NA_real_ else mixShort,
    shapeShort = if (is.null(short)) NA_real_ else short[1], scaleShort = if (is.null(short)) NA_real_ else short[2],
    perCellShare = TRUE, cellArea = res^2, stayHome = stayHome, normalize = normalize))
}

test_that("normalize = TRUE: a source's shares sum to 1 over its reach", {
  ## a long kernel (mean ~ 9 km) cut at 5 km, and wind: without normalize, far from 1
  expect_lt(oneSourceSum(FALSE, long = c(1.2, 9000)), 0.6)
  expect_gt(oneSourceSum(FALSE, long = c(0.9, 400), adv = c(0.8, 0.3)), 1.2)
  expect_equal(oneSourceSum(TRUE, long = c(1.2, 9000)), 1, tolerance = 1e-12)
  expect_equal(oneSourceSum(TRUE, long = c(0.9, 400), adv = c(0.8, 0.3)), 1, tolerance = 1e-12)
  expect_equal(oneSourceSum(TRUE, long = c(1.2, 9000), short = c(2, 300), mixShort = 0.4, adv = c(-0.5, 1.5)),
               1, tolerance = 1e-12)
  expect_equal(oneSourceSum(TRUE, long = c(0.9, 400), adv = c(0.8, 0.3), stayHome = 0.3), 1, tolerance = 1e-12)
})

## (the tests above, without normalize, still give exactly the R kernel's values)
test_that("normalize = TRUE needs a finite maxDistance", {
  expect_error(oneSourceSum(TRUE, long = c(1.2, 900), maxDistance = NA_real_), "finite maxDistance")
})

test_that("normalize is TRUE by default", {
  expect_identical(formals(kernelSpreadCpp)$normalize, TRUE)
})
