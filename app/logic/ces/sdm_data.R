# Species distribution model (SDM) rasters for the CES pDT.
#
# <ces_path>/sdms holds one folder per species with prediction_<speciesKey>_*.tif: Scotland-wide
# rasters of about 11 million cells with the layers "constrained" (probability of occurrence)
# and "suitable_unrecorded" (suitability scaled down to zero within 5 km of known records).
# The folder also holds the fitted models (prediction_<speciesKey>_*.RDS) and a report
# (scotland_ODMAP_report.docx). Averaging hundreds of rasters and reading the models takes too
# long while a user waits, so app/scripts/ces/prepare_sdm_summary.R does it once and stores the
# results in <ces_path>/sdms_summary.

box::use(
  parallel[mclapply],
  terra,
  utils[read.csv, write.csv],
)

#' Species groups shown in the CES pDT: label and column in the species list
#' @export
species_groups <- c(
  "All biodiversity" = "all",
  "Mammals" = "mammals",
  "Birds" = "birds",
  "Plants" = "plants",
  "Insects" = "insects"
)

# GBIF keys of species modelled under a former name, and the key of the name in the species list.
# Dactylorhiza purpurella (2810246) is left out on purpose: GBIF treats it as part of
# D. majalis, but it may not be the plant meant in the list. See issue #210.
renamed_species <- c(
  "6364299" = 5927687L, # Cerastium cerastoides, now Dichodon cerastoides
  "8397404" = 7598487L, # Dichodontium palustre, now Diobelonella palustris
  "2674289" = 8340142L, # Racomitrium aciculare, now Codriophorus acicularis
  "2674329" = 9619541L, # Racomitrium fasciculare, now Dilutineuron fasciculare
  "2676867" = 7459211L, # Bryum pseudotriquetrum, now Ptychostomum pseudotriquetrum
  "4280844" = 2669035L # Sphagnum auriculatum, now Sphagnum denticulatum
)

summary_dir <- function(ces_path) file.path(ces_path, "sdms_summary")
species_index_file <- function(ces_path) file.path(summary_dir(ces_path), "species.csv")
hotspots_file <- function(ces_path) file.path(summary_dir(ces_path), "hotspots.tif")

#' Find the SDM rasters and the GBIF species key of each
#'
#' Finds rasters both directly in `sdms/` and in species folders. Other files (reports, RDS
#' models, the "._*" files macOS adds when copying) are ignored. Species modelled under a
#' former name get the key of the current name, unless that has a raster of its own.
#' @return A data frame with `speciesKey` (integer) and `file` (relative to `ces_path`).
#' @export
list_sdm_files <- function(ces_path) {
  files <- list.files(
    file.path(ces_path, "sdms"),
    pattern = "^prediction_[0-9]+_.*[.]tif$", recursive = TRUE
  )
  keys <- as.integer(sub("^prediction_([0-9]+)_.*", "\\1", basename(files)))
  current <- unname(renamed_species[as.character(keys)])
  renamed <- !is.na(current) & !current %in% keys
  keys[renamed] <- current[renamed]
  data.frame(speciesKey = keys, file = file.path("sdms", files))
}

#' Index of species with an SDM
#'
#' Reads the prepared index, which saves listing hundreds of folders on network storage, and
#' lists the files itself when there is none.
#' @return A data frame with `speciesKey`, `file` (absolute path), `mean_prob` (mean probability
#'   of occurrence over Scotland), `auc` (accuracy of the model, see [model_reliability()]) and
#'   `gbif_doi` (DOI of the species records). Values that have not been prepared are `NA`.
#' @export
load_sdm_index <- function(ces_path) {
  index <- if (file.exists(species_index_file(ces_path))) {
    read.csv(species_index_file(ces_path))
  } else {
    list_sdm_files(ces_path)
  }
  # Also covers an index prepared by an earlier version
  unknown <- list(mean_prob = NA_real_, auc = NA_real_, gbif_doi = NA_character_)
  for (column in setdiff(names(unknown), names(index))) {
    index[[column]] <- rep(unknown[[column]], nrow(index))
  }
  index$file <- file.path(ces_path, index$file)
  index
}

#' Mean probability of occurrence over the species of a group, ready for a leaflet map
#' @return A one-layer raster in web Mercator, or `NULL` if it has not been prepared.
#' @export
load_hotspots <- function(ces_path, group) {
  if (!file.exists(hotspots_file(ces_path))) {
    return(NULL)
  }
  hotspots <- terra$rast(hotspots_file(ces_path))
  if (group %in% names(hotspots)) hotspots[[group]] else NULL
}

#' Reliability class of a species model
#'
#' @param auc Area under the ROC curve from cross-validation: how well the model tells places
#'   with the species from places without it. 0.5 is no better than chance, 1 is perfect.
#' @return "Low" below 0.7, "Fair" below 0.8, otherwise "Good"; `NA` for an unknown AUC. Graded
#'   on two decimals, as shown to users, so that 0.697 is not shown as "0.70 (Low)".
#' @export
model_reliability <- function(auc) {
  auc <- round(auc, 2)
  as.character(cut(auc, c(-Inf, 0.7, 0.8, Inf), c("Low", "Fair", "Good"), right = FALSE))
}

#' Map of one species
#'
#' @param within Optional raster; the result is cropped to the area it covers.
#' @param aggregate_by Number of cells to average in each direction, to keep maps of the whole
#'   of Scotland small enough for the browser.
#' @param layer "constrained" for the probability of occurrence, or "suitable_unrecorded" for
#'   suitable places away from known records.
#' @export
read_species_raster <- function(file, within = NULL, aggregate_by = 1L, layer = "constrained") {
  species <- terra$rast(file)[[layer]]
  if (!is.null(within)) {
    area <- terra$as.polygons(terra$ext(within), crs = terra$crs(within))
    species <- terra$crop(species, terra$project(area, terra$crs(species)), snap = "out")
  }
  if (aggregate_by > 1L) {
    species <- terra$aggregate(species, aggregate_by, fun = "mean", na.rm = TRUE)
  }
  species
}

#' Mean probability of occurrence of several species where they reach a threshold
#'
#' Cells where a species stays below `threshold` do not count towards its part of the mean.
#' @param files SDM rasters of the species. Missing files are skipped with a warning.
#' @param within Raster or polygon; the result is cropped to the area it covers.
#' @param layer See [read_species_raster()].
#' @return A one-layer raster, or `NULL` when no species reaches the threshold in the area.
#' @export
mean_species_raster <- function(files, within = NULL, threshold = 0, layer = "constrained") {
  available <- file.exists(files)
  if (!all(available)) {
    warning("SDM files not found: ", paste(files[!available], collapse = ", "))
  }
  if (!any(available)) {
    return(NULL)
  }
  species <- terra$rast(
    lapply(files[available], read_species_raster, within = within, layer = layer)
  )
  # Zero means the species does not occur, so it is never shown
  species <- terra$ifel(species >= threshold & species > 0, species, NA)
  mean_probability <- terra$app(species, fun = "mean", na.rm = TRUE)
  has_values <- terra$global(mean_probability, "notNA")[[1]] > 0
  if (has_values) mean_probability else NULL
}

#' Common name of each species, or its scientific name if it has none
#' @export
species_name <- function(species) {
  ifelse(
    is.na(species$common_name) | !nzchar(species$common_name),
    species$sci_name, species$common_name
  )
}

#' Label of each species: "common name (scientific name)", or only the scientific name
#' @export
species_label <- function(species) {
  name <- species_name(species)
  ifelse(name == species$sci_name, name, paste0(name, " (", species$sci_name, ")"))
}

#' Species of a group that have an SDM, as choices for a select input
#' @return A character vector of species keys, named by [species_label()].
#' @export
species_choices <- function(species_list, index, group) {
  listed <- species_list[
    species_list[[group]] %in% TRUE & species_list$speciesKey %in% index$speciesKey,
  ]
  choices <- as.character(listed$speciesKey)
  names(choices) <- species_label(listed)
  choices
}

# Adds up a batch of species: cell sums per group and each species' mean over Scotland
sum_species <- function(files, in_group) {
  sums <- NULL
  means <- numeric(length(files))
  for (i in seq_along(files)) {
    probability <- terra$values(terra$rast(files[[i]])[["constrained"]], mat = FALSE)
    if (is.null(sums)) {
      sums <- matrix(0, length(probability), ncol(in_group))
    } else if (length(probability) != nrow(sums)) {
      stop("SDM raster has a different size than the others: ", files[[i]], call. = FALSE)
    }
    means[[i]] <- mean(probability, na.rm = TRUE)
    for (group in which(in_group[i, ])) sums[, group] <- sums[, group] + probability
  }
  list(sums = sums, means = means)
}

# AUC of the ensemble model, which the maps are made from, in the species' RDS file
read_auc <- function(file) {
  key <- sub("^(prediction_[0-9]+_).*", "\\1", basename(file))
  models <- list.files(dirname(file), paste0("^", key, ".*[.]RDS$"), full.names = TRUE)
  if (!length(models)) {
    return(NA_real_)
  }
  # An incomplete file leaves the accuracy unknown; prepare_sdm_summary.R lists those species
  for (model in tryCatch(readRDS(models[[1]]), error = function(e) NULL)) {
    performance <- model$performance
    if ("meanw" %in% performance$model) {
      return(performance$AUC_mean[performance$model == "meanw"][[1]])
    }
  }
  NA_real_
}

# DOI of the GBIF download with the species records, named in the species' report
read_gbif_doi <- function(file) {
  report <- file.path(dirname(file), "scotland_ODMAP_report.docx")
  if (!file.exists(report)) {
    return(NA_character_)
  }
  text <- tryCatch(
    {
      document <- unz(report, "word/document.xml", encoding = "UTF-8")
      on.exit(close(document))
      paste(readLines(document, warn = FALSE), collapse = "")
    },
    # A report that cannot be read only costs the link
    error = function(e) "", warning = function(w) ""
  )
  text <- gsub("<[^>]+>", "", text)
  doi <- regmatches(text, regexpr("10[.][0-9]+/dl[.][a-z0-9]+", text))
  if (length(doi)) doi else NA_character_
}

#' Prepare the group maps and the species index the app reads
#'
#' Writes `sdms_summary/hotspots.tif` (one layer per group: mean probability of its species,
#' in web Mercator, cells below 0.1 left out) and `sdms_summary/species.csv`. Run it again
#' whenever files in `sdms/` or the species list change.
#' @param species_list Data frame with `speciesKey` and one logical column per group.
#' @param aggregate_by Number of cells to average in each direction for the maps.
#' @param cores Number of parallel processes; each needs about 1 GB of memory.
#' @return The species index, invisibly.
#' @export
prepare_sdm_summary <- function(ces_path, species_list, aggregate_by = 2L, cores = 1L) {
  index <- list_sdm_files(ces_path)
  if (!nrow(index)) stop("No SDM rasters found in ", file.path(ces_path, "sdms"), call. = FALSE)
  files <- file.path(ces_path, index$file)

  listed <- match(index$speciesKey, species_list$speciesKey)
  in_group <- vapply(
    unname(species_groups), function(group) species_list[[group]][listed] %in% TRUE,
    logical(nrow(index))
  )
  in_group <- matrix(in_group, nrow(index), dimnames = list(NULL, unname(species_groups)))

  batches <- split(seq_along(files), seq_along(files) %% cores)
  parts <- mclapply(
    batches, function(rows) sum_species(files[rows], in_group[rows, , drop = FALSE]),
    mc.cores = cores
  )
  failed <- vapply(parts, function(part) !is.list(part), logical(1))
  if (any(failed)) stop(as.character(parts[failed][[1]]), call. = FALSE)

  index$auc <- unlist(mclapply(files, read_auc, mc.cores = cores, mc.preschedule = FALSE))
  index$gbif_doi <- vapply(files, read_gbif_doi, "", USE.NAMES = FALSE)
  index$mean_prob <- NA_real_
  for (i in seq_along(batches)) index$mean_prob[batches[[i]]] <- parts[[i]]$means
  sums <- Reduce(`+`, lapply(parts, `[[`, "sums"))
  counts <- colSums(in_group)
  has_species <- counts > 0

  grid <- terra$rast(files[[1]])[["constrained"]]
  layers <- lapply(which(has_species), function(group) {
    layer <- terra$setValues(grid, sums[, group] / counts[[group]])
    if (aggregate_by > 1L) layer <- terra$aggregate(layer, aggregate_by, "mean", na.rm = TRUE)
    layer <- terra$project(layer, "EPSG:3857")
    terra$ifel(layer < 0.1, NA, layer)
  })
  hotspots <- terra$rast(layers)
  names(hotspots) <- colnames(in_group)[has_species]

  dir.create(summary_dir(ces_path), showWarnings = FALSE)
  terra$writeRaster(
    hotspots, hotspots_file(ces_path), overwrite = TRUE, gdal = "COMPRESS=DEFLATE"
  )
  write.csv(index, species_index_file(ces_path), row.names = FALSE)
  invisible(index)
}
