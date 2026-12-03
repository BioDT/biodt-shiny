box::use(
  callr[r_bg],
  utils[tail],
)

#' @export
ignore_waiter_update <- function(...) invisible(NULL)

#' @export
identity_translation <- function(text) text

#' @export
background_pipeline <- function(project_dir, pipeline_args) {
  options(box.path = project_dir)
  box::use(
    app / logic / grassland / native_pipeline[run_native_grassland_pipeline],
    app / logic / grassland / pipeline_job[ignore_waiter_update, identity_translation],
  )
  pipeline_args$waiter <- list(update = ignore_waiter_update)
  pipeline_args$i18n <- list(translate = identity_translation)
  do.call(run_native_grassland_pipeline, pipeline_args)
  TRUE
}

#' @export
start_pipeline_job <- function(pipeline_args) {
  r_bg(
    background_pipeline,
    args = list(project_dir = getwd(), pipeline_args = pipeline_args),
    wd = getwd(),
    supervise = TRUE
  )
}

#' @export
pipeline_progress <- function(log_file) {
  if (!file.exists(log_file)) {
    return(list(title = "Preparing grassland runtime...", detail = "Starting the workflow."))
  }
  lines <- readLines(log_file, warn = FALSE)
  stage <- tail(grep("^== ", lines, value = TRUE), 1)
  title <- if (length(stage)) sub("^== (.*) ==$", "\\1", stage) else "Starting workflow..."
  detail <- "The workflow is running."
  if (identical(title, "Preparing grassland input data...")) {
    markers <- grep("grassland check|weather|soil|management|land.use|mowing", lines, ignore.case = TRUE, value = TRUE)
    latest <- if (length(markers)) tail(markers, 1) else ""
    part <- if (grepl("weather|hourly.grib", latest, ignore.case = TRUE)) 2L else if (grepl("soil", latest, ignore.case = TRUE)) 3L else if (grepl("management|land.use|mowing", latest, ignore.case = TRUE)) 4L else 1L
    title <- paste0("Preparing input data ", part, "/4: ", c("land cover", "weather", "soil", "management")[[part]])
    events <- tail(grep("INFO|WARNING|ERROR", lines, value = TRUE), 1)
    if (length(events)) detail <- sub("^.*? (?:INFO|WARNING|ERROR) -? ?", "", events, perl = TRUE)
    if (part == 2L) {
      periods <- tail(grep("Trying to download.*hourly.grib", lines, value = TRUE), 1)
      period <- if (length(periods)) sub(".*__(.*)__hourly.grib.*", "\\1", periods) else ""
      states <- tail(grep("status has been updated to", lines, value = TRUE), 1)
      state <- if (length(states)) sub(".*status has been updated to ", "", states) else "downloading"
      detail <- paste("Weather period:", period, "-", state, ". CDS requests can take several minutes.")
    }
  }
  list(title = title, detail = detail)
}
