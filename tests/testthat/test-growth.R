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
