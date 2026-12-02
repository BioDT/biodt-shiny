box::use(
  testthat[
    expect_equal,
    expect_false,
    expect_length,
    expect_error,
    expect_match,
    expect_true,
    test_that
  ],
)

box::use(
  .. / .. / app / logic / grassland / native_pipeline[
    run_native_grassland_pipeline,
    run_native_step,
  ],
)

test_that("native grassland pipeline builds the expected step sequence", {
  output_dir <- tempfile("grassland-output.")
  model_template_dir <- tempfile("grassland-model-template.")
  work_root <- tempfile("grassland-work.")

  dir.create(output_dir, recursive = TRUE)
  dir.create(model_template_dir, recursive = TRUE)
  dir.create(work_root, recursive = TRUE)

  captured <- new.env(parent = emptyenv())
  captured$steps <- list()
  captured$updates <- list()

  fake_waiter <- list(
    update = function(html) {
      captured$updates[[length(captured$updates) + 1]] <- html
    }
  )
  fake_i18n <- list(
    translate = function(value) value
  )
  fake_step_runner <- function(
      title,
      detail,
      command,
      native_env,
      log_file,
      waiter,
      i18n,
      workdir = NULL,
      failure_hint = NULL) {
    captured$steps[[length(captured$steps) + 1]] <- list(
      title = title,
      detail = detail,
      command = command,
      native_env = native_env,
      log_file = log_file,
      workdir = workdir,
      failure_hint = failure_hint
    )
  }

  context <- run_native_grassland_pipeline(
    lat = 51.3919,
    lon = 11.8787,
    start_year = 2020,
    end_year = 2021,
    deimsid = "fake-deims",
    cdsapi_url = "https://example.invalid/cds",
    cdsapi_key = "fake-cds-key",
    hda_user = "fake-hda-user",
    hda_password = "fake-hda-password",
    output_dir = output_dir,
    model_template_dir = model_template_dir,
    waiter = fake_waiter,
    i18n = fake_i18n,
    step_runner = fake_step_runner,
    work_root = work_root
  )

  step_titles <- vapply(captured$steps, function(step) step$title, character(1))

  expect_equal(
    step_titles,
    c(
      "Preparing grassland runtime...",
      "Preparing grassland input data...",
      "Staging model scenarios...",
      "Creating simulation project...",
      "Configuring simulation files...",
      "Preparing model executable call...",
      "Running grassland simulation...",
      "Collecting simulation outputs..."
    )
  )
  expect_length(captured$updates, 1)
  expect_equal(context$lat_formatted, "51.391900")
  expect_equal(context$lon_formatted, "11.878700")
  expect_equal(context$first_year, "2020")
  expect_equal(context$last_year, "2021")
  expect_equal(captured$steps[[1]]$log_file, file.path(output_dir, "grassland_pipeline.log"))
  expect_true("DEIMS=fake-deims" %in% captured$steps[[1]]$native_env)
  expect_true("CDSAPI_KEY=fake-cds-key" %in% captured$steps[[1]]$native_env)
  expect_match(captured$steps[[2]]$command, "prep_grassland_model_input_data")
  expect_match(captured$steps[[2]]$command, "install_weather_source()", fixed = TRUE)
  expect_match(captured$steps[[5]]$command, "modifyConfig.py")
  expect_match(captured$steps[[6]]$command, "runSimulation.sh")
  expect_match(captured$steps[[7]]$command, "runReplicatedSimulations.py")
  expect_equal(captured$steps[[8]]$workdir, context$project_dir)
  expect_false(dir.exists(work_root))
})

test_that("step logs keep at most three copies of a repeated line and summarise the rest", {
  log_file <- tempfile("grassland-log.")
  on.exit(unlink(log_file), add = TRUE)
  quiet_waiter <- list(update = function(...) invisible(NULL))
  identity_i18n <- list(translate = function(value) value)
  noisy <- paste(
    "for i in $(seq 1 500); do echo 'Error (mortality): repeated check' >&2; echo; done;",
    "echo done"
  )

  run_native_step(
    "Noisy model", "detail", noisy, character(), log_file, quiet_waiter, identity_i18n
  )

  lines <- readLines(log_file)
  expect_equal(sum(lines == "Error (mortality): repeated check"), 3L)
  expect_true("[repeated 497 more times] Error (mortality): repeated check" %in% lines)
  expect_true("done" %in% lines)
  expect_true(length(lines) < 20L)
})

test_that("a failing step still fails when its output is filtered", {
  log_file <- tempfile("grassland-log.")
  on.exit(unlink(log_file), add = TRUE)
  quiet_waiter <- list(update = function(...) invisible(NULL))
  identity_i18n <- list(translate = function(value) value)

  expect_error(
    run_native_step(
      "Broken step", "detail", "echo boom; exit 3", character(), log_file, quiet_waiter,
      identity_i18n
    ),
    "Broken step failed"
  )
  expect_true("boom" %in% readLines(log_file))
})
