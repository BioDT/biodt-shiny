box::use(
  testthat[test_that, expect_equal, expect_false, expect_true],
)
box::use(
  . / grassland_prepared_fixture[create_prepared_fixture],
  .. / .. / app / logic / grassland / grassland_soil_management_data_load[read_soil_data_table],
  .. / .. / app / logic / grassland / model_setup[
    check_replicates_command, model_options_command, set_model_option_command,
    soil_layer_width_command, stage_scenario_command,
  ],
)

location <- "lat51.391900_lon11.878700"

run_in <- function(dir, command) {
  output <- suppressWarnings(system2(
    "bash", c("-c", shQuote(paste("cd", shQuote(dir), "&& {", command, "; }"))),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(output, "status")
  if (is.null(status)) 0L else status
}

model_dir_with_inputs <- function() {
  model_dir <- tempfile("grassland model ")
  fixture <- create_prepared_fixture(tempfile("fixture"))
  inputs <- file.path(model_dir, "scenarios", "grasslandModelInputFiles")
  dir.create(inputs, recursive = TRUE)
  file.copy(file.path(fixture$root, "grassland", "scenarios", location), inputs, recursive = TRUE)
  unlink(fixture$root, recursive = TRUE)
  model_dir
}

test_that("staging replaces the example scenario shipped with the model", {
  model_dir <- model_dir_with_inputs()
  on.exit(unlink(model_dir, recursive = TRUE), add = TRUE)
  shipped <- file.path(model_dir, "scenarios", location, "soil")
  dir.create(shipped, recursive = TRUE)
  file.create(file.path(shipped, "shipped.txt"))

  expect_equal(run_in(model_dir, stage_scenario_command(location)), 0L)

  expect_equal(
    list.files(file.path(model_dir, "scenarios"), recursive = TRUE, pattern = "soil|shipped"),
    file.path(location, "soil", paste0(location, "__2020__soil.txt"))
  )
  expect_false(dir.exists(file.path(model_dir, "scenarios", "grasslandModelInputFiles")))
})

test_that("soil files get the layer width once and the app's table stays the same", {
  model_dir <- model_dir_with_inputs()
  on.exit(unlink(model_dir, recursive = TRUE), add = TRUE)
  run_in(model_dir, stage_scenario_command(location))
  soil_file <- file.path(
    model_dir, "scenarios", location, "soil", paste0(location, "__2020__soil.txt")
  )
  table_before <- as.data.frame(read_soil_data_table(soil_file))

  expect_equal(run_in(model_dir, soil_layer_width_command(location)), 0L)
  lines <- readLines(soil_file)
  expect_equal(lines[1:3], c("Silt\tClay\tSand", "0.5\t0.3\t0.2", ""))
  expect_equal(lines[4], "Layer\tLayerWidth[cm]\tFC[V%]\tPWP[V%]\tPOR[V%]\tKS[mm/d]")
  expect_equal(lines[5:24], paste(1:20, "10\t40\t20\t50\t100", sep = "\t"))
  expect_equal(as.data.frame(read_soil_data_table(soil_file)), table_before)

  expect_equal(run_in(model_dir, soil_layer_width_command(location)), 0L)
  expect_equal(readLines(soil_file), lines)
})

test_that("model options needed by the app are switched on and unknown options fail", {
  model_dir <- tempfile("grassland model ")
  on.exit(unlink(model_dir, recursive = TRUE), add = TRUE)
  project <- file.path(model_dir, "simulations", "project")
  parameters <- file.path(model_dir, "parameters", "BioDT-generic")
  dir.create(project, recursive = TRUE)
  dir.create(parameters, recursive = TRUE)
  config <- file.path(project, "config.txt")
  setup <- file.path(parameters, "process_setup__generic_v1.txt")
  writeLines(c("communityOutputFile\ttrue", "pftOutputFile\tfalse"), config)
  writeLines(c("# setup", "stochasticSimulation\tfalse", "\\datatype:boolean"), setup)

  expect_equal(run_in(project, model_options_command("config.txt")), 0L)
  expect_equal(readLines(config), c("communityOutputFile\ttrue", "pftOutputFile\ttrue"))
  expect_equal(
    readLines(setup), c("# setup", "stochasticSimulation\ttrue", "\\datatype:boolean")
  )

  expect_true(run_in(project, set_model_option_command("config.txt", "gone", "true")) != 0L)
  expect_equal(readLines(config), c("communityOutputFile\ttrue", "pftOutputFile\ttrue"))
})

test_that("an aborted or missing replicate is reported as a failure", {
  project <- tempfile("grassland project ")
  on.exit(unlink(project, recursive = TRUE), add = TRUE)
  dir.create(file.path(project, "output"), recursive = TRUE)
  write_replicate <- function(seed, last_date) {
    writeLines(
      c("Date\tDayCount\tPFT", paste0(last_date, "\t1\t0")),
      file.path(project, "output", sprintf("site__run%03d__outputPFT__generic_v1.txt", seed))
    )
  }
  command <- check_replicates_command("2022", replicates = 3L)

  expect_true(run_in(project, command) != 0L)
  for (seed in 0:1) write_replicate(seed, "2022-12-31")
  expect_true(run_in(project, command) != 0L)
  write_replicate(2, "2021-07-01")
  expect_true(run_in(project, command) != 0L)
  write_replicate(2, "2022-12-31")
  expect_equal(run_in(project, command), 0L)
})
