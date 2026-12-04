box::use(
  processx[process],
  utils[tail],
  zip[zip],
)

# Runs the Disease Outbreaks model (swifco-rs) bundled in the app image: the driver script
# docker/disease_outbreaks/shiny.py with the virtualenv /opt/swifco-venv (see Dockerfile).
# SWIFCO_PYTHON and SWIFCO_DRIVER override those paths for runs outside the image.

#' Command, arguments and environment for one model run.
#'
#' `area` and `release_coords` are Python list literals in EPSG:3035 ("[x1, y1, x2, y2]",
#' "[x, y]"); `fence_coords` is the fence polygon JSON, or "" for no fence. The driver reads
#' the landscape from `map.tif` in `run_dir` and writes its outputs there.
#' @export
disease_model_call <- function(
  run_dir,
  area,
  release_coords,
  fence_coords,
  python = Sys.getenv("SWIFCO_PYTHON", "/opt/swifco-venv/bin/python"),
  driver = Sys.getenv(
    "SWIFCO_DRIVER",
    file.path(getwd(), "docker", "disease_outbreaks", "shiny.py")
  )
) {
  list(
    command = python,
    args = driver,
    env = c(
      INPUT_MAP = "map.tif",
      COMPUTED_AREA = area,
      RELEASE_COORDS = release_coords,
      FENCE_COORDS = fence_coords,
      OUTPUT_DIR = run_dir
    )
  )
}

#' Start a model run in a background process; its output goes to `model.log` in `run_dir`.
#'
#' Returns the process (a processx object, or whatever `start_process` returns).
#' @export
disease_model_start <- function(
  run_dir,
  area,
  release_coords,
  fence_coords,
  start_process = process$new,
  ...
) {
  call <- disease_model_call(run_dir, area, release_coords, fence_coords, ...)
  start_process(
    command = call$command,
    args = call$args,
    env = c("current", call$env),
    wd = run_dir,
    stdout = file.path(run_dir, "model.log"),
    stderr = "2>&1",
    cleanup_tree = TRUE
  )
}

#' TRUE when a finished run exited cleanly and wrote the grids the app displays.
#' @export
disease_model_succeeded <- function(run_dir, exit_status) {
  identical(as.integer(exit_status), 0L) &&
    length(list.files(file.path(run_dir, "epi_stat_outputs"), pattern = "\\.csv$")) > 0
}

#' Last lines of a run's `model.log`, to show why a run failed.
#' @export
disease_model_log_tail <- function(run_dir, n = 5) {
  log_file <- file.path(run_dir, "model.log")
  if (!file.exists(log_file)) {
    return(character(0))
  }
  tail(readLines(log_file, warn = FALSE), n)
}

#' Zip a run's outputs into `zipfile`, with the run folder as the archive's top level.
#' @export
disease_run_zip <- function(run_dir, zipfile) {
  zip(zipfile, files = basename(run_dir), root = dirname(run_dir))
  invisible(zipfile)
}
