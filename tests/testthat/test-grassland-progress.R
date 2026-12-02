box::use(testthat[test_that, expect_match, expect_equal])
box::use(.. / .. / app / logic / grassland / pipeline_job[pipeline_progress])

test_that("weather progress includes the requested period and remote state", {
  log_file <- tempfile()
  writeLines(c(
    "== Preparing grassland input data... ==",
    "INFO Requesting weather data for area ...",
    "INFO Trying to download 'weatherDataRaw/lat51.3_51.4_lon11.8_11.9__2025_09-12__hourly.grib' ...",
    "INFO status has been updated to running"
  ), log_file)
  progress <- pipeline_progress(log_file)
  expect_equal(progress$title, "Preparing input data 2/4: weather")
  expect_match(progress$detail, "2025_09-12")
  expect_match(progress$detail, "running")
  unlink(log_file)
})

test_that("execution stages supersede data download progress", {
  log_file <- tempfile()
  writeLines(c("== Preparing grassland input data... ==", "INFO weather", "== Running grassland simulation... =="), log_file)
  expect_equal(pipeline_progress(log_file)$title, "Running grassland simulation...")
  unlink(log_file)
})

test_that("prepared input copies are not reported as weather downloads", {
  log_file <- tempfile()
  writeLines(c(
    "== Loading prepared grassland inputs... ==",
    "Command: cp /lifewatch/grassland/scenarios/site/weather/input.txt /scratch/weather/input.txt"
  ), log_file)
  expect_equal(pipeline_progress(log_file)$title, "Loading prepared grassland inputs...")
  unlink(log_file)
})
