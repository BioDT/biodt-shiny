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
    build_native_context,
    management_selection_command,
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
      "Selecting management data...",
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
  expect_match(captured$steps[[3]]$command, "LayerWidth[cm]", fixed = TRUE)
  expect_match(captured$steps[[5]]$command, "modifyConfig.py")
  expect_match(captured$steps[[5]]$command, "key=pftOutputFile -v value=true", fixed = TRUE)
  expect_match(captured$steps[[5]]$command, "key=stochasticSimulation -v value=true", fixed = TRUE)
  expect_match(captured$steps[[6]]$command, "managementFile", fixed = TRUE)
  expect_equal(captured$steps[[6]]$workdir, context$project_dir)
  expect_match(captured$steps[[7]]$command, "runSimulation.sh")
  expect_match(captured$steps[[8]]$command, "runReplicatedSimulations.py")
  expect_match(captured$steps[[8]]$command, "^2021-12-31", fixed = TRUE)
  expect_equal(captured$steps[[9]]$workdir, context$project_dir)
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

test_that("root depth warnings that differ only in their numbers are logged as one line", {
  log_file <- tempfile("grassland-log.")
  on.exit(unlink(log_file), add = TRUE)
  quiet_waiter <- list(update = function(...) invisible(NULL))
  identity_i18n <- list(translate = function(value) value)
  noisy <- paste(
    "for i in $(seq 1 50); do",
    "echo \"Plant: rootDepth (2$i.5) exceeds parameter.soilDepth (200.0). Capping to maximum.\";",
    "echo \"day $i\"; done"
  )

  run_native_step(
    "Noisy model", "detail", noisy, character(), log_file, quiet_waiter, identity_i18n
  )

  lines <- readLines(log_file)
  expect_equal(sum(grepl("^Plant: rootDepth", lines)), 3L)
  expect_true(
    paste(
      "[repeated 47 more times] Plant: rootDepth (N) exceeds parameter.soilDepth (N).",
      "Capping to maximum."
    ) %in% lines
  )
  expect_equal(sum(grepl("^day ", lines)), 50L)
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

management_fixture <- function(sources) {
  context <- build_native_context(
    51.3919, 11.8787, 2023, 2024,
    output_dir = tempfile("grassland-output."),
    model_template_dir = tempfile("grassland-template."),
    work_root = tempfile("grassland-work.")
  )
  location <- "lat51.391900_lon11.878700"
  management_dir <- file.path(context$model_work_dir, "scenarios", location, "management")
  dir.create(management_dir, recursive = TRUE)
  dir.create(context$project_dir, recursive = TRUE)
  for (source in sources) {
    file.create(file.path(
      management_dir, paste0(location, "__2023-01-01_2024-12-31__management__", source, ".txt")
    ))
  }
  writeLines(
    c(
      "weatherFile\tweather.txt",
      paste0(
        "managementFile\t", location, "__2023-01-01_2024-12-31__management__GER_Schwieder.txt"
      ),
      "plantTraitsFile\tBioDT-generic/plant_traits__generic_v1.txt"
    ),
    file.path(context$project_dir, context$config_file)
  )
  context
}

run_management_selection <- function(context) {
  quiet_waiter <- list(update = function(...) invisible(NULL))
  identity_i18n <- list(translate = function(value) value)
  run_native_step(
    "Selecting management data...", "detail", management_selection_command(context),
    character(), context$log_file, quiet_waiter, identity_i18n,
    workdir = context$project_dir
  )
  readLines(file.path(context$project_dir, context$config_file))
}

test_that("management selection falls back to European mowing data outside Germany", {
  context <- management_fixture("EUR_hda_mowing")
  on.exit(unlink(c(context$work_root, context$output_dir), recursive = TRUE), add = TRUE)
  dir.create(context$output_dir)

  config <- run_management_selection(context)

  # The model looks the file up in scenarios/<location>/management itself: no path here
  expect_true(any(grepl("^managementFile\t[^/]*__management__EUR_hda_mowing[.]txt$", config)))
  expect_true("weatherFile\tweather.txt" %in% config)
  expect_true("plantTraitsFile\tBioDT-generic/plant_traits__generic_v1.txt" %in% config)
  expect_true(any(grepl("Management data source: EUR_hda_mowing", readLines(context$log_file))))
})

test_that("management selection prefers the German sources when available", {
  context <- management_fixture(c("EUR_hda_mowing", "GER_Lange", "GER_Schwieder"))
  on.exit(unlink(c(context$work_root, context$output_dir), recursive = TRUE), add = TRUE)
  dir.create(context$output_dir)

  config <- run_management_selection(context)

  expect_true(any(grepl("^managementFile\t.*__management__GER_Schwieder[.]txt$", config)))
})

test_that("management selection fails clearly without a management file", {
  context <- management_fixture(character())
  on.exit(unlink(c(context$work_root, context$output_dir), recursive = TRUE), add = TRUE)
  dir.create(context$output_dir)

  expect_error(run_management_selection(context), "No management data file found")
})
