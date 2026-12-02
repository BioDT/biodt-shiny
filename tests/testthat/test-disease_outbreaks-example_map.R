box::use(
  testthat[expect_equal, expect_null, test_that],
)

box::use(
  .. / .. / app / logic / disease_outbreaks / disease_example_map[example_map_path],
)

test_that("example_map_path returns the example GeoTIFF when present", {
  data_path <- file.path(tempdir(), "disease-example-present")
  dir.create(file.path(data_path, "disease_outbreak"), recursive = TRUE, showWarnings = FALSE)
  map_file <- file.path(data_path, "disease_outbreak", "Mosaic_final.tif")
  file.create(map_file)

  expect_equal(example_map_path(data_path), map_file)
})

test_that("example_map_path returns NULL when the example GeoTIFF is missing", {
  data_path <- file.path(tempdir(), "disease-example-missing")
  dir.create(data_path, showWarnings = FALSE)

  expect_null(example_map_path(data_path))
})
