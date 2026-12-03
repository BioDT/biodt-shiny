box::use(
  testthat[test_that, expect_equal, expect_true, expect_null, expect_error],
  utils[read.delim],
  tools[md5sum],
  withr[local_locale],
)
box::use(
  . / grassland_prepared_fixture[create_prepared_fixture, write_tab_file],
  .. / .. / app / logic / grassland / prepared_inputs[
    covering_period_file, find_prepared_inputs, prepared_inputs_command,
  ],
  .. / .. / app / logic / grassland / native_pipeline[run_native_step],
  .. / .. / app / logic / grassland / pipeline_job[ignore_waiter_update, identity_translation],
)

test_that("prepared inputs are copied to writable scratch without changing the reference files", {
  fixture <- create_prepared_fixture(tempfile("LifeWatch data "))
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  inputs <- find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025)
  expect_equal(inputs$location, "lat51.391900_lon11.878700")
  before <- md5sum(unlist(fixture[c("weather", "soil", "management")]))
  scratch <- tempfile("grassland scratch ")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  destination <- file.path(scratch, inputs$location)
  run_native_step(
    "Using prepared inputs", "Read-only source", prepared_inputs_command(inputs, destination),
    native_env = c(paste0("OUTPUT_DIR=", scratch), "HDA_PASSWORD=fake password with spaces"),
    log_file = file.path(scratch, "pipeline.log"),
    waiter = list(update = ignore_waiter_update), i18n = list(translate = identity_translation)
  )
  expect_true(all(file.exists(file.path(destination, inputs$relative_files))))
  expect_equal(md5sum(unlist(fixture[c("weather", "soil", "management")])), before)
})

test_that("a different location or a period outside the bundle cannot reuse it", {
  fixture <- create_prepared_fixture(tempfile())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  expect_null(find_prepared_inputs(fixture$root, 52.3919, 11.8787, 2024, 2025))
  expect_null(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2023, 2025))
  expect_null(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2026))
  unlink(fixture$management)
  expect_null(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025))
})

test_that("a wider bundle is sliced to the requested years without touching the source", {
  fixture <- create_prepared_fixture(tempfile("LifeWatch data "))
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  before <- md5sum(unlist(fixture[c("weather", "soil", "management")]))
  staging <- tempfile("staging ")
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  inputs <- find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2025, 2025, staging_dir = staging)

  location <- "lat51.391900_lon11.878700"
  expect_equal(inputs$relative_files[1:3], c(
    file.path("weather", paste0(location, "__2025-01-01_2025-12-31__weather.txt")),
    file.path("soil", paste0(location, "__2020__soil.txt")),
    file.path(
      "management",
      paste0(location, "__2025-01-01_2025-12-31__management__GER_Schwieder.txt")
    )
  ))
  expect_true(all(startsWith(inputs$sources[c(1, 3)], staging)))
  expect_equal(inputs$sources[[2]], fixture$soil)

  weather <- read.delim(inputs$sources[[1]], check.names = FALSE, encoding = "UTF-8")
  expect_equal(weather$Date[c(1, nrow(weather))], c("2025-01-01", "2025-12-31"))
  expect_equal(nrow(weather), 365L)
  # Header bytes (including the UTF-8 "µ") are copied unchanged.
  expect_equal(readLines(inputs$sources[[1]], n = 1), readLines(fixture$weather, n = 1))
  # The 2024 mowing event lies outside the request, leaving a header-only management file.
  expect_equal(nrow(read.delim(inputs$sources[[3]], check.names = FALSE)), 0L)
  expect_equal(md5sum(unlist(fixture[c("weather", "soil", "management")])), before)

  destination <- file.path(staging, "model", inputs$location)
  run_native_step(
    "Using prepared inputs", "Read-only source", prepared_inputs_command(inputs, destination),
    native_env = paste0("OUTPUT_DIR=", staging),
    log_file = file.path(staging, "pipeline.log"),
    waiter = list(update = ignore_waiter_update), i18n = list(translate = identity_translation)
  )
  expect_true(all(file.exists(file.path(destination, inputs$relative_files))))
})

test_that("an exact period match is preferred, then the narrowest covering period", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  location <- "lat51.391900_lon11.878700"
  for (period in c("2010-01-01_2030-12-31", "2018-01-01_2024-12-31", "2023-01-01_2023-12-31")) {
    file.create(file.path(dir, paste0(location, "__", period, "__weather.txt")))
  }
  expect_equal(
    covering_period_file(dir, location, "weather.txt", 2023, 2023),
    paste0(location, "__2023-01-01_2023-12-31__weather.txt")
  )
  expect_equal(
    covering_period_file(dir, location, "weather.txt", 2020, 2024),
    paste0(location, "__2018-01-01_2024-12-31__weather.txt")
  )
  expect_equal(
    covering_period_file(dir, location, "weather.txt", 2015, 2024),
    paste0(location, "__2010-01-01_2030-12-31__weather.txt")
  )
  expect_null(covering_period_file(dir, location, "weather.txt", 2005, 2024))
  expect_null(covering_period_file(dir, "lat0.000000_lon0.000000", "weather.txt", 2023, 2023))
})

test_that("a matching filename cannot hide missing or duplicate weather days", {
  fixture <- create_prepared_fixture(tempfile())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  weather <- read.delim(fixture$weather, check.names = FALSE)
  weather$Date[2] <- weather$Date[1]
  write_tab_file(weather, fixture$weather)
  expect_error(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025), "every requested day")
})

test_that("invalid soil and management data fail before downloading anything", {
  fixture <- create_prepared_fixture(tempfile())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  management <- read.delim(fixture$management, check.names = FALSE)
  management$Date <- "2023-05-01"
  write_tab_file(management, fixture$management)
  expect_error(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025), "management events")
  writeLines("invalid soil", fixture$soil)
  expect_error(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025))
})

test_that("prepared inputs with non-ASCII headers validate in the C locale", {
  local_locale(c(LC_CTYPE = "C"))
  fixture <- create_prepared_fixture(tempfile())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  expect_equal(
    find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025)$location,
    "lat51.391900_lon11.878700"
  )
})

test_that("data_path is a mounted filesystem path rather than a direct S3 connection", {
  expect_null(find_prepared_inputs(NULL, 51.3919, 11.8787, 2024, 2025))
  expect_error(find_prepared_inputs("s3://example/", 51.3919, 11.8787, 2024, 2025), "mounted read-only storage")
})

test_that("prepared inputs outside Germany use the European mowing management data", {
  fixture <- create_prepared_fixture(tempfile())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  european <- sub("GER_Schwieder", "EUR_hda_mowing", fixture$management, fixed = TRUE)
  file.rename(fixture$management, european)

  inputs <- find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025)

  expect_equal(
    inputs$relative_files[[3]],
    file.path(
      "management",
      "lat51.391900_lon11.878700__2024-01-01_2025-12-31__management__EUR_hda_mowing.txt"
    )
  )
  expect_equal(inputs$sources[[3]], european)
})
