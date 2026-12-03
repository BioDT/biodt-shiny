box::use(
  testthat[test_that, expect_equal, expect_true, expect_null, expect_error],
  utils[read.delim],
  tools[md5sum],
  withr[local_locale],
)
box::use(
  . / grassland_prepared_fixture[create_prepared_fixture, write_tab_file],
  .. / .. / app / logic / grassland / prepared_inputs[find_prepared_inputs, prepared_inputs_command],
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

test_that("a different location or requested period cannot reuse the bundle", {
  fixture <- create_prepared_fixture(tempfile())
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  expect_null(find_prepared_inputs(fixture$root, 52.3919, 11.8787, 2024, 2025))
  expect_null(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2024))
  unlink(fixture$management)
  expect_null(find_prepared_inputs(fixture$root, 51.3919, 11.8787, 2024, 2025))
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
