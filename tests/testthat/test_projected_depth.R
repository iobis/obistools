test_that("check_depth looks up observations in the raster CRS", {
  # At 12 degrees east the easting is about 1,336 km, in the last column.
  grid <- terra::rast(nrows = 2, ncols = 4, xmin = -2e6, xmax = 2e6,
                      ymin = -2e6, ymax = 2e6, crs = "EPSG:3857")
  terra::values(grid) <- c(50, 50, 50, 10, 50, 50, 50, 50)
  observations <- data.frame(
    decimalLongitude = c(12, 1, 12, 30),
    decimalLatitude = 10,
    minimumDepthInMeters = c(25, 25, 5, 5),
    maximumDepthInMeters = 25
  )
  report <- check_depth(observations, report = TRUE, bathymetry = grid)
  expect_equal(report$row[report$field == "minimumDepthInMeters"], 1L)
  expect_equal(report$row[report$field == "maximumDepthInMeters"], c(1L, 3L))
  expect_equal(report$row[grepl("outside", report$message)], 4L)
  expect_equal(check_depth(observations, bathymetry = grid), observations[c(1, 3, 4), ])
})
