box::use(
  utils[read.delim],
)

#' @export
validate_prepared_inputs <- function(files, start_year, end_year) {
  first_date <- as.Date(paste0(start_year, "-01-01"))
  last_date <- as.Date(paste0(end_year, "-12-31"))
  weather <- read.delim(files$weather, check.names = FALSE, encoding = "UTF-8")
  weather_columns <- c(
    "Date", "Precipitation[mm]", "Temperature[degC]", "Temperature_Daylight[degC]",
    "PAR[\u00b5molm-2s-1]", "Daylength[h]", "PET[mm]"
  )
  if (!all(weather_columns %in% names(weather))) {
    stop("Prepared grassland weather data has an invalid column layout.", call. = FALSE)
  }
  dates <- as.Date(weather$Date, format = "%Y-%m-%d")
  expected_dates <- seq(first_date, last_date, by = "day")
  if (!identical(as.character(dates), as.character(expected_dates))) {
    stop("Prepared grassland weather data does not cover every requested day exactly once.", call. = FALSE)
  }
  values <- weather[weather_columns[-1]]
  if (!all(vapply(values, is.numeric, logical(1))) || !all(is.finite(as.matrix(values)))) {
    stop("Prepared grassland weather data contains missing or invalid values.", call. = FALSE)
  }

  shares <- read.delim(files$soil, nrows = 1, check.names = FALSE, encoding = "UTF-8")
  layers <- read.delim(files$soil, skip = 3, check.names = FALSE, encoding = "UTF-8")
  if (!all(c("Silt", "Clay", "Sand") %in% names(shares)) ||
    !all(c("Layer", "FC[V%]", "PWP[V%]", "POR[V%]", "KS[mm/d]") %in% names(layers)) ||
    nrow(layers) != 20L || !identical(as.integer(layers$Layer), 1:20)) {
    stop("Prepared grassland soil data must contain composition and twenty model layers.", call. = FALSE)
  }
  composition <- as.matrix(shares[c("Silt", "Clay", "Sand")])
  if (!is.numeric(composition) || !all(is.finite(composition)) ||
    any(composition < 0 | composition > 1) || abs(sum(composition) - 1) > 0.01 ||
    !all(vapply(layers, is.numeric, logical(1))) || !all(is.finite(as.matrix(layers)))) {
    stop("Prepared grassland soil data contains missing or invalid values.", call. = FALSE)
  }

  management <- read.delim(files$management, check.names = FALSE, encoding = "UTF-8")
  if (!all(c("Date", "MowHeight[m]", "Fertilizer[gm-2]", "Irrigation[mm]", "Seeds_PFT1", "Seeds_PFT2", "Seeds_PFT3", "Data source") %in% names(management))) {
    stop("Prepared grassland management data has an invalid column layout.", call. = FALSE)
  }
  dates <- as.Date(management$Date, format = "%Y-%m-%d")
  if (anyNA(dates) || any(dates < first_date | dates > last_date)) {
    stop("Prepared grassland management events do not match the requested year range.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Pick the prepared file for `suffix` whose period covers the requested years
#'
#' Prepared files are named `<location>__<YYYY>-01-01_<YYYY>-12-31__<suffix>`. An exact period
#' match wins; otherwise the narrowest period that covers the request is used.
#' @return The file name (in `dir`), or `NULL` when no file covers the request.
#' @export
covering_period_file <- function(dir, location, suffix, start_year, end_year) {
  pattern <- paste0(
    "^", gsub(".", "\\.", location, fixed = TRUE),
    "__([0-9]{4})-01-01_([0-9]{4})-12-31__", gsub(".", "\\.", suffix, fixed = TRUE), "$"
  )
  candidates <- list.files(dir, pattern = pattern)
  if (!length(candidates)) {
    return(NULL)
  }
  first <- as.integer(sub(pattern, "\\1", candidates))
  last <- as.integer(sub(pattern, "\\2", candidates))
  covers <- first <= as.integer(start_year) & last >= as.integer(end_year)
  if (!any(covers)) {
    return(NULL)
  }
  candidates <- candidates[covers]
  span <- (last - first)[covers]
  candidates[order(span, candidates)][[1]]
}

#' Copy the header and the rows dated within `first_date`..`last_date`
#'
#' Works on raw lines so the file keeps its exact bytes (UTF-8 headers, number formatting)
#' in any locale. The date is the first tab-separated field of each row.
#' @export
slice_dated_file <- function(source, target, first_date, last_date) {
  input <- file(source, open = "rb")
  lines <- readLines(input, warn = FALSE)
  close(input)
  rows <- lines[-1]
  dates <- as.Date(sub("\t.*$", "", rows), format = "%Y-%m-%d")
  keep <- !is.na(dates) & dates >= as.Date(first_date) & dates <= as.Date(last_date)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  output <- file(target, open = "wb")
  on.exit(close(output))
  writeLines(c(lines[1], rows[keep]), output, useBytes = TRUE)
  invisible(target)
}

#' Management data sources, in order of preference
#'
#' ucgrassland writes GER_Schwieder and GER_Lange files for German locations only and
#' EUR_hda_mowing for all locations. uc-grassland-model's modifyConfig.py always configures
#' GER_Schwieder; the native pipeline and the prepared-input lookup use the first source that
#' exists instead, so locations outside Germany can run.
#' @export
management_sources <- c("GER_Schwieder", "GER_Lange", "EUR_hda_mowing")

#' Find prepared model inputs for a site and period on the read-only data storage
#'
#' Weather and management files may cover a wider period than requested: the requested
#' years are then cut out into `staging_dir` under the period-specific names the model
#' expects. The read-only source files are never modified.
#' @return `NULL` when no complete set covers the request; otherwise a list with `location`,
#'   `sources` (absolute paths to copy) and `relative_files` (their destination names).
#' @export
find_prepared_inputs <- function(
    data_path,
    lat,
    lon,
    start_year,
    end_year,
    staging_dir = tempfile("grassland-prepared.")) {
  if (is.null(data_path) || !length(data_path)) {
    return(NULL)
  }
  if (length(data_path) != 1L || is.na(data_path)) stop("data_path must be one mounted filesystem path.", call. = FALSE)
  if (!nzchar(data_path)) {
    return(NULL)
  }
  if (grepl("^[[:alpha:]][[:alnum:]+.-]*://", data_path)) {
    stop("data_path must be the mounted read-only storage path, not an S3 or HTTP URL.", call. = FALSE)
  }
  location <- sprintf("lat%.6f_lon%.6f", as.numeric(lat), as.numeric(lon))
  period <- paste0(start_year, "-01-01_", end_year, "-12-31")
  root <- file.path(data_path, "grassland", "scenarios", location)

  # First management source (in management_sources order) with a file covering the request
  management_source <- NULL
  management_name <- NULL
  for (source in management_sources) {
    management_name <- covering_period_file(
      file.path(root, "management"), location, paste0("management__", source, ".txt"),
      start_year, end_year
    )
    if (!is.null(management_name)) {
      management_source <- source
      break
    }
  }
  if (is.null(management_source)) {
    return(NULL)
  }

  relative_files <- c(
    weather = file.path("weather", paste0(location, "__", period, "__weather.txt")),
    soil = file.path("soil", paste0(location, "__2020__soil.txt")),
    management = file.path(
      "management", paste0(location, "__", period, "__management__", management_source, ".txt")
    )
  )
  source_names <- list(
    weather = covering_period_file(
      file.path(root, "weather"), location, "weather.txt", start_year, end_year
    ),
    soil = if (file.exists(file.path(root, relative_files[["soil"]]))) {
      basename(relative_files[["soil"]])
    },
    management = management_name
  )
  if (any(vapply(source_names, is.null, logical(1)))) {
    return(NULL)
  }
  sources <- file.path(root, dirname(relative_files), unlist(source_names))
  names(sources) <- names(relative_files)

  first_date <- paste0(start_year, "-01-01")
  last_date <- paste0(end_year, "-12-31")
  for (part in c("weather", "management")) {
    if (basename(sources[[part]]) != basename(relative_files[[part]])) {
      sources[[part]] <- slice_dated_file(
        sources[[part]], file.path(staging_dir, relative_files[[part]]), first_date, last_date
      )
    }
  }
  validate_prepared_inputs(as.list(sources), start_year, end_year)

  # Provenance and land-cover files are copied as they are, under their original names.
  optional <- c(
    file.path("landCover", paste0(location, "__grasslandCheck__allMaps.txt")),
    file.path(
      c("weather", "management"),
      sub("\\.txt$", "__data_query_protocol.txt", c(source_names$weather, source_names$management))
    ),
    sub("\\.txt$", "__data_query_protocol.txt", relative_files[["soil"]]),
    file.path("weather", "attribution.txt")
  )
  optional <- optional[file.exists(file.path(root, optional))]
  list(
    root = root,
    location = location,
    sources = c(unname(sources), file.path(root, optional)),
    relative_files = c(unname(relative_files), optional)
  )
}

#' @export
prepared_inputs_command <- function(inputs, destination) {
  directories <- unique(dirname(inputs$relative_files))
  commands <- paste("mkdir -p", paste(shQuote(file.path(destination, directories)), collapse = " "))
  for (i in seq_along(inputs$relative_files)) {
    target <- file.path(destination, inputs$relative_files[[i]])
    commands <- c(commands, paste("cp", shQuote(inputs$sources[[i]]), shQuote(target)))
  }
  paste(commands, collapse = " && ")
}
