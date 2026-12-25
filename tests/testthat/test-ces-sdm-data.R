box::use(
  terra,
  testthat[
    test_that, expect_equal, expect_error, expect_null, expect_true, expect_warning,
  ],
)
box::use(
  .. / .. / app / logic / ces / sdm_data[
    list_sdm_files, load_hotspots, load_sdm_index, mean_species_raster, prepare_sdm_summary,
    read_species_raster, species_choices,
  ],
)

# Three species folders with constant probabilities, plus the files that come along with them
create_sdms <- function() {
  ces_path <- tempfile("ces ")
  probabilities <- c("101" = 0.2, "102" = 0.6, "103" = 0.05)
  for (key in names(probabilities)) {
    folder <- file.path(ces_path, "sdms", paste0("species_", key))
    dir.create(folder, recursive = TRUE)
    layer <- terra$rast(
      xmin = -5, xmax = -3, ymin = 56, ymax = 58, nrows = 20, ncols = 20,
      crs = "EPSG:4326", vals = probabilities[[key]]
    )
    layer[1:10, ] <- NA
    layers <- c(layer, layer * 0)
    names(layers) <- c("constrained", "suitable_unrecorded")
    name <- paste0("prediction_", key, "_scotland_2025-07-14.tif")
    terra$writeRaster(layers, file.path(folder, name))
    file.create(file.path(folder, paste0("._", name)))
    file.create(file.path(folder, "scotland_ODMAP_report.docx"))
  }
  dir.create(file.path(ces_path, "sdms", "species_without_raster"))
  ces_path
}

species_list <- data.frame(
  speciesKey = c(101L, 102L, 999L),
  all = TRUE,
  mammals = c(TRUE, FALSE, TRUE),
  birds = FALSE,
  plants = c(FALSE, TRUE, FALSE),
  insects = FALSE
)

test_that("SDM rasters are found in species folders and directly in sdms", {
  ces_path <- create_sdms()
  on.exit(unlink(ces_path, recursive = TRUE), add = TRUE)
  file.create(file.path(ces_path, "sdms", "prediction_104_2024-02-20.tif"))

  files <- list_sdm_files(ces_path)

  expect_equal(sort(files$speciesKey), 101:104)
  expect_true(all(file.exists(file.path(ces_path, files$file))))
  expect_equal(nrow(list_sdm_files(tempfile("missing"))), 0L)
})

test_that("the index works without a prepared summary", {
  ces_path <- create_sdms()
  on.exit(unlink(ces_path, recursive = TRUE), add = TRUE)

  index <- load_sdm_index(ces_path)

  expect_equal(sort(index$speciesKey), 101:103)
  expect_true(all(file.exists(index$file)))
  expect_true(all(is.na(index$mean_prob)))
  expect_null(load_hotspots(ces_path, "all"))
  expect_equal(nrow(load_sdm_index(tempfile("missing"))), 0L)
})

test_that("the summary holds group means of listed species and each species' mean", {
  ces_path <- create_sdms()
  on.exit(unlink(ces_path, recursive = TRUE), add = TRUE)

  prepare_sdm_summary(ces_path, species_list, cores = 2L)

  index <- load_sdm_index(ces_path)
  index <- index[order(index$speciesKey), ]
  expect_equal(index$mean_prob, c(0.2, 0.6, 0.05), tolerance = 1e-6)
  expect_true(all(file.exists(index$file)))

  group_mean <- function(group) {
    terra$global(load_hotspots(ces_path, group), "mean", na.rm = TRUE)[[1]]
  }
  # Species 103 is not in the species list, so it does not lower the mean
  expect_equal(group_mean("all"), 0.4, tolerance = 1e-6)
  expect_equal(group_mean("mammals"), 0.2, tolerance = 1e-6)
  expect_equal(group_mean("plants"), 0.6, tolerance = 1e-6)
  expect_null(load_hotspots(ces_path, "birds"))
  expect_error(prepare_sdm_summary(tempfile("missing"), species_list), "No SDM rasters")
})

test_that("a species raster can be cropped to another map and reduced", {
  ces_path <- create_sdms()
  on.exit(unlink(ces_path, recursive = TRUE), add = TRUE)
  file <- load_sdm_index(ces_path)$file[[1]]

  full <- read_species_raster(file)
  expect_equal(names(full), "constrained")
  expect_equal(dim(read_species_raster(file, aggregate_by = 2L))[1:2], c(10, 10))

  within <- terra$project(
    terra$rast(
      xmin = -4.5, xmax = -4, ymin = 56.2, ymax = 56.6, nrows = 4, ncols = 5,
      crs = "EPSG:4326", vals = 1
    ),
    "EPSG:3857"
  )
  cropped <- read_species_raster(file, within = within)
  expect_true(terra$ncell(cropped) < terra$ncell(full) / 4)
  expect_true(terra$xmin(cropped) <= -4.5 + 0.1 && terra$xmax(cropped) >= -4 - 0.1)
})

test_that("several species are averaged where they reach the threshold", {
  ces_path <- create_sdms()
  on.exit(unlink(ces_path, recursive = TRUE), add = TRUE)
  index <- load_sdm_index(ces_path)
  index <- index[order(index$speciesKey), ]
  highest <- function(...) terra$global(mean_species_raster(...), "max", na.rm = TRUE)[[1]]

  expect_equal(highest(index$file[1:2]), 0.4, tolerance = 1e-6)
  # Species 101 stays below the threshold and is left out of the mean
  expect_equal(highest(index$file[1:2], threshold = 0.5), 0.6, tolerance = 1e-6)
  expect_null(mean_species_raster(index$file, threshold = 0.9))
  # The northern half has no data
  area <- terra$as.polygons(terra$ext(-4.5, -4, 57.5, 57.8), crs = "EPSG:4326")
  expect_null(mean_species_raster(index$file, within = area))
  expect_warning(
    expect_null(mean_species_raster(file.path(ces_path, "gone.tif"))), "not found"
  )
})

test_that("species choices hold the listed species of a group that have an SDM", {
  species <- cbind(
    species_list,
    common_name = c("red deer", NA, "elk"),
    sci_name = c("Cervus elaphus", "Linnaea borealis", "Alces alces")
  )
  index <- data.frame(speciesKey = 101:103)

  expect_equal(species_choices(species, index, "mammals"), c("red deer (Cervus elaphus)" = "101"))
  expect_equal(species_choices(species, index, "plants"), c("Linnaea borealis" = "102"))
  expect_equal(length(species_choices(species, index, "birds")), 0L)
})
