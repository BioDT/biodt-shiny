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

#' @export
find_prepared_inputs <- function(data_path, lat, lon, start_year, end_year) {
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
  relative_files <- c(
    weather = file.path("weather", paste0(location, "__", period, "__weather.txt")),
    soil = file.path("soil", paste0(location, "__2020__soil.txt")),
    management = file.path("management", paste0(location, "__", period, "__management__GER_Schwieder.txt"))
  )
  files <- as.list(file.path(root, relative_files))
  names(files) <- names(relative_files)
  if (!all(file.exists(unlist(files)))) {
    return(NULL)
  }
  validate_prepared_inputs(files, start_year, end_year)

  optional <- c(
    file.path("landCover", paste0(location, "__grasslandCheck__allMaps.txt")),
    sub("\\.txt$", "__data_query_protocol.txt", unname(relative_files)),
    file.path("weather", "attribution.txt")
  )
  relative_files <- c(unname(relative_files), optional[file.exists(file.path(root, optional))])
  list(root = root, location = location, relative_files = relative_files)
}

#' @export
prepared_inputs_command <- function(inputs, destination) {
  directories <- unique(dirname(inputs$relative_files))
  commands <- paste("mkdir -p", paste(shQuote(file.path(destination, directories)), collapse = " "))
  for (relative in inputs$relative_files) {
    commands <- c(commands, paste("cp", shQuote(file.path(inputs$root, relative)), shQuote(file.path(destination, relative))))
  }
  paste(commands, collapse = " && ")
}
