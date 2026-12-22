growthData <- data.frame(
  Year = rep(c(2004, 2005), each = 5),
  Attacked = rep(c(10, 50, 100, 500, 1000), 2),
  PropKilled = c(0.10, 0.30, 0.50, 0.70, 0.80, 0.20, 0.40, 0.60, 0.80, 0.90)
)
x <- c(5, 50, 500)
cs <- c(0.3, 0.6, 0.9)

test_that("xt accepts hectares per pixel as a number, as mpbRedTopSpread::grow() passes it", {
  out <- xt(x, cs, "Boone2011", 6.25, growthData) # positional, as in grow()
  expect_length(out, length(x))
  expect_true(all(is.finite(out)))
})

test_that("xt gives the same result for a SpatRaster and its hectares per pixel", {
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 500, ymin = 0, ymax = 500,
                   crs = "EPSG:3005") # 250 m pixels = 6.25 ha
  expect_equal(xt(x, cs, "Boone2011", r, growthData),
               xt(x, cs, "Boone2011", 6.25, growthData))
})

test_that("xt applies the per-ha growth curve to per-ha densities", {
  h <- 6.25
  expect_equal(xt(x * h, cs, "Boone2011", h, growthData),
               h * xt(x, cs, "Boone2011", 1, growthData))
})

test_that("booneYr defaults to 2004 and averages over several years", {
  y04 <- xt(x, cs, "Boone2011", 1, growthData, booneYr = 2004)
  y05 <- xt(x, cs, "Boone2011", 1, growthData, booneYr = 2005)
  expect_equal(xt(x, cs, "Boone2011", 1, growthData), y04)
  expect_false(isTRUE(all.equal(y04, y05)))
  expect_equal(xt(x, cs, "Boone2011", 1, growthData, booneYr = c(2004, 2005)),
               (y04 + y05) / 2)
})

test_that("Boone2011 growth is on natural-log axes, as in Cooke (2013) Box 1", {
  boone <- data.frame(
    Attacked = c(0.5309, 1.5302, 2.2797, 6.9015, 10.7738, 23.39, 2.2797, 2.4046, 4.653, 10.7738, 30.8848,
                 125.09, 0.6558, 1.0305, 2.6543, 2.9042, 0.9056, 1.0305, 3.0291, 23.0153, 41.0028, 0.6558,
                 3.5288, 3.279, 17.644, 0.9056, 8.0257, 0.7807),
    PropKilled = c(0.0553, 0.1988, 0.154, 0.5367, 0.5339, 0.7529, 4.6323e-3, 0.0674, 0.4439, 0.6444,
                   0.9714, 0.8553, 0.0105, 0.4317, 0.402, 0.3004, 0.5243, 0.2555, 0.6141, 0.8035, 0.9452,
                   0.3242, 0.5066, 0.2497, 0.8182, 0.378, 0.6442, 0.5721),
    Year = c(2000:2005, 2000:2005, 2001:2005, 2002:2005, 2002:2005, 2003:2005)
  ) # mpbRedTopSpread data/BooneCurveData2.csv
  dens <- c(1, 20, 300)
  R <- xt(dens, 0, "Boone2011", 1, boone) / dens
  ## an Allee effect at low density, a peak, then decline: the hump of Box 1(a)
  expect_equal(R, c(0.162, 1.722, 0.072), tolerance = 0.01)
  expect_lt(R[1], 1)
  expect_gt(R[2], 1)
  expect_lt(R[3], 1)
})

test_that("growthFunction's crowding defaults to Boone's 0.03 and only acts through the crowding term", {
  x <- log(c(1, 20, 300))
  g <- growthFunction(x, 0, "Boone2011", growthData)
  expect_equal(growthFunction(x, 0, "Boone2011", growthData, crowding = 0.03), g)
  g0 <- growthFunction(x, 0, "Boone2011", growthData, crowding = 0)
  expect_equal(g0 - g, 0.03 * exp(0.85 * x))
  expect_true(all(diff(g0) > 0)) # no crowding: recruitment never falls with density
})
