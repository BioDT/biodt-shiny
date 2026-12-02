#' Path to the example input map shipped in the data folder
#'
#' The Disease Outbreaks pDT preloads this GeoTIFF so users can try the model
#' without a map of their own.
#'
#' @param data_path Root of the read-only input data (`config$get("data_path")`).
#' @return The file path, or `NULL` when the example map is not available.
#' @export
example_map_path <- function(data_path) {
  path <- file.path(data_path, "disease_outbreak", "Mosaic_final.tif")
  if (file.exists(path)) path else NULL
}
