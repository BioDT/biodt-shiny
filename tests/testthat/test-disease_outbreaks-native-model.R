box::use(
  testthat[
    expect_equal,
    expect_false,
    expect_length,
    expect_true,
    test_that
  ],
  zip[zip_list],
)

box::use(
  .. / .. / app / logic / disease_outbreaks / native_model[
    disease_model_call,
    disease_model_log_tail,
    disease_model_start,
    disease_model_succeeded,
    disease_run_zip,
  ],
)

test_that("model call passes the run parameters as unquoted environment values", {
  call <- disease_model_call(
    run_dir = "/runs/1",
    area = "[4500000, 3000000, 4600000, 3100000]",
    release_coords = "[4550000, 3050000]",
    fence_coords = "",
    python = "/venv/bin/python",
    driver = "/app/docker/disease_outbreaks/shiny.py"
  )

  expect_equal(call$command, "/venv/bin/python")
  expect_equal(call$args, "/app/docker/disease_outbreaks/shiny.py")
  expect_equal(
    call$env,
    c(
      INPUT_MAP = "map.tif",
      COMPUTED_AREA = "[4500000, 3000000, 4600000, 3100000]",
      RELEASE_COORDS = "[4550000, 3050000]",
      FENCE_COORDS = "",
      OUTPUT_DIR = "/runs/1"
    )
  )
})

test_that("model start runs in the run directory, logs there and keeps the parent environment", {
  run_dir <- tempfile("disease-run.")
  started <- NULL
  fake_start <- function(...) {
    started <<- list(...)
    "process"
  }

  result <- disease_model_start(
    run_dir = run_dir,
    area = "[1, 2, 3, 4]",
    release_coords = "[2, 3]",
    fence_coords = "{}",
    start_process = fake_start,
    python = "py",
    driver = "drv.py"
  )

  expect_equal(result, "process")
  expect_equal(started$command, "py")
  expect_equal(started$args, "drv.py")
  expect_equal(started$wd, run_dir)
  expect_equal(started$stdout, file.path(run_dir, "model.log"))
  expect_equal(started$stderr, "2>&1")
  expect_equal(started$env[[1]], "current")
  expect_equal(unname(started$env["OUTPUT_DIR"]), run_dir)
})

test_that("a run succeeds only with exit status 0 and epi_stat grids written", {
  run_dir <- tempfile("disease-run.")
  dir.create(file.path(run_dir, "epi_stat_outputs"), recursive = TRUE)

  expect_false(disease_model_succeeded(run_dir, 0))

  writeLines("0,1", file.path(run_dir, "epi_stat_outputs", "epi_stat_infected_tick_1.csv"))
  expect_true(disease_model_succeeded(run_dir, 0))
  expect_false(disease_model_succeeded(run_dir, 1))
  expect_false(disease_model_succeeded(run_dir, NULL))
})

test_that("log tail returns the last lines, or nothing without a log", {
  run_dir <- tempfile("disease-run.")
  dir.create(run_dir)

  expect_length(disease_model_log_tail(run_dir), 0)

  writeLines(paste("line", 1:8), file.path(run_dir, "model.log"))
  expect_equal(disease_model_log_tail(run_dir, n = 2), c("line 7", "line 8"))
})

test_that("run zip holds the run folder with its outputs", {
  run_dir <- file.path(tempfile("disease-runs."), "2026-12-04-12-00-00")
  dir.create(file.path(run_dir, "epi_stat_outputs"), recursive = TRUE)
  writeLines("0,1", file.path(run_dir, "epi_stat_outputs", "epi_stat_infected_tick_0.csv"))
  writeLines("log", file.path(run_dir, "model.log"))
  zipfile <- tempfile(fileext = ".zip")

  disease_run_zip(run_dir, zipfile)

  entries <- zip_list(zipfile)$filename
  expect_true("2026-12-04-12-00-00/model.log" %in% entries)
  expect_true("2026-12-04-12-00-00/epi_stat_outputs/epi_stat_infected_tick_0.csv" %in% entries)
})
