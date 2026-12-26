#!/usr/bin/env Rscript

# Prepares the small files the CES tabs read instead of all species distribution maps:
# <ces folder>/sdms_summary/hotspots.tif and species.csv. See README.md in this folder.
#
# Usage, from the project root:
#   Rscript app/scripts/ces/prepare_sdm_summary.R [ces folder] [parallel processes]

options(box.path = getwd())
box::use(
  app / logic / ces / sdm_data[prepare_sdm_summary, species_groups],
)

args <- commandArgs(trailingOnly = TRUE)
ces_path <- if (length(args) >= 1) args[[1]] else file.path("app", "data", "ces")
cores <- if (length(args) >= 2) as.integer(args[[2]]) else 4L

species_list <- utils::read.csv(file.path(ces_path, "cairngorms_sp_list.csv"))
index <- prepare_sdm_summary(ces_path, species_list, cores = cores)

cat("Prepared", nrow(index), "species in", file.path(ces_path, "sdms_summary"), "\n")
listed <- species_list[species_list$speciesKey %in% index$speciesKey, ]
for (group in species_groups) cat(" ", group, sum(listed[[group]]), "species\n")

unrated <- index$file[is.na(index$auc)]
if (length(unrated)) {
  cat("Without a readable RDS file, so their model accuracy is unknown:\n")
  cat(paste0("  ", unrated, "\n"))
}

unlisted <- index$file[!index$speciesKey %in% species_list$speciesKey]
if (length(unlisted)) {
  cat("Not in the species list, so not shown in the app:\n", paste0("  ", unlisted, "\n"))
}
folders <- list.dirs(file.path(ces_path, "sdms"), recursive = FALSE, full.names = FALSE)
incomplete <- setdiff(folders, basename(dirname(index$file)))
if (length(incomplete)) {
  cat("Folders without a prediction raster:\n", paste0("  ", incomplete, "\n"))
}
