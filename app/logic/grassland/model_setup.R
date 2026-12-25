# Shell commands that fit the app's prepared inputs and settings to the grassland model
# (BioDT/uc-grassland-model, pinned by UC_GRASSLAND_MODEL_REF in the Dockerfile).

#' Move the generated inputs to `scenarios/<location>/`, where the model looks for them
#'
#' Run in the model directory. The model repository ships example scenarios for some sites;
#' they are replaced, so a run only ever contains its own inputs.
#' @export
stage_scenario_command <- function(location) {
  target <- shQuote(file.path("scenarios", location))
  paste(
    "rm -rf", target,
    "&& mv", shQuote(file.path("scenarios", "grasslandModelInputFiles", location)), target,
    "&& rm -rf scenarios/grasslandModelInputFiles"
  )
}

#' Add the `LayerWidth[cm]` column to soil files that do not have it yet
#'
#' The model reads the width of each soil layer from the soil file. Prepared inputs and
#' ucgrassland still write the earlier format without it, for which the model used a fixed
#' width of 10 cm. Files that already have the column are left unchanged. Run in the model
#' directory after staging.
#' @export
soil_layer_width_command <- function(location, width_cm = 10L) {
  program <- paste(
    "BEGIN { FS = OFS = \"\\t\" }",
    "$1 == \"Layer\" { layers = 1; add = ($2 !~ /^LayerWidth/);",
    "if (add) $1 = $1 OFS \"LayerWidth[cm]\"; print; next }",
    "layers && add && NF > 1 { $1 = $1 OFS width }",
    "{ print }",
    "END { exit !layers }"
  )
  soil_file <- shQuote(file.path(
    "scenarios", location, "soil", paste0(location, "__2020__soil.txt")
  ))
  paste0(
    "awk -v width=", width_cm, " ", shQuote(program), " ", soil_file, " > soil.tmp",
    " && mv soil.tmp ", soil_file
  )
}

#' Set `key` to `value` in a model settings file; fails if the file has no such key
#' @export
set_model_option_command <- function(file, key, value) {
  program <- paste(
    "$1 == key { print key \"\\t\" value; found = 1; next }",
    "{ print }",
    "END { if (!found) { print \"No \" key \" entry in \" FILENAME > \"/dev/stderr\"; exit 1 } }"
  )
  file <- shQuote(file)
  paste0(
    "awk -v key=", key, " -v value=", value, " ", shQuote(program), " ", file,
    " > option.tmp && mv option.tmp ", file
  )
}

#' Model options the app relies on, which the model's templates switch off
#'
#' The charts read the per-PFT output. The replicates differ only by random seed, so without
#' stochastic simulation all of them would be identical. Run in the project directory.
#' @export
model_options_command <- function(config_file) {
  process_setup <- file.path(
    "..", "..", "parameters", "BioDT-generic", "process_setup__generic_v1.txt"
  )
  paste(
    set_model_option_command(config_file, "pftOutputFile", "true"),
    set_model_option_command(process_setup, "stochasticSimulation", "true"),
    sep = " && "
  )
}

#' Fail unless all replicates wrote PFT output up to the last simulated day
#'
#' runReplicatedSimulations.py ignores the exit status of the model, so an aborted replicate
#' would otherwise pass as a finished run. Run in the project directory.
#' @export
check_replicates_command <- function(last_year, replicates = 11L) {
  paste0(
    "complete=0; for f in output/*__outputPFT__*.txt; do ",
    "if tail -n 1 \"$f\" 2>/dev/null | grep -q '^", last_year, "-12-31'; then ",
    "complete=$((complete + 1)); fi; done; ",
    "echo \"Completed replicates: $complete of ", replicates, "\"; ",
    "[ \"$complete\" -eq ", replicates, " ]"
  )
}
