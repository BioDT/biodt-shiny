box::use(
  utils[tail],
)

box::use(
  .. / waiter[update_waiter_status],
  . / prepared_inputs[find_prepared_inputs, prepared_inputs_command, management_sources],
)

#' Shell command that points the model configuration at the available management data
#'
#' uc-grassland-model's modifyConfig.py always writes the German-only GER_Schwieder file into
#' `managementFile`. Run in the project directory after it, this command uses the first file of
#' management_sources that exists in the staged scenario, so that locations outside Germany
#' (EUR_hda_mowing only) can run. It fails if no management file or no `managementFile`
#' entry exists.
#' @export
management_selection_command <- function(native_context) {
  location <- paste0("lat", native_context$lat_formatted, "_lon", native_context$lon_formatted)
  period <- paste0(native_context$first_year, "-01-01_", native_context$last_year, "-12-31")
  management_dir <- file.path("..", "..", "scenarios", location, location, "management")
  config <- shQuote(native_context$config_file)
  config_tmp <- shQuote(paste0(native_context$config_file, ".tmp"))
  awk_program <- paste(
    "BEGIN { FS = OFS = \"\\t\" }",
    "$1 == \"managementFile\" { $2 = value; found = 1 }",
    "{ print }",
    "END { exit !found }"
  )
  file_stem <- shQuote(paste0(location, "__", period, "__management__"))
  missing_entry <- shQuote(paste("No managementFile entry in", native_context$config_file))
  missing_file <- shQuote(paste0(
    "No management data file found in ", management_dir,
    " (looked for ", paste(management_sources, collapse = ", "), ")"
  ))
  paste(
    c(
      paste0("dir=", shQuote(management_dir)),
      paste0("for source in ", paste(management_sources, collapse = " "), "; do"),
      paste0("file=", file_stem, "\"${source}.txt\""),
      "if [ -f \"$dir/$file\" ]; then",
      paste0(
        "if awk -v value=\"$dir/$file\" ", shQuote(awk_program), " ", config,
        " > ", config_tmp, "; then"
      ),
      paste0("mv ", config_tmp, " ", config),
      "echo \"Management data source: $source ($file)\"",
      "exit 0",
      "fi",
      paste0("rm -f ", config_tmp),
      paste0("echo ", missing_entry, " >&2"),
      "exit 1",
      "fi",
      "done",
      paste0("echo ", missing_file, " >&2"),
      "exit 1"
    ),
    collapse = "\n"
  )
}

#' @export
native_env_value <- function(value) {
  if (is.null(value)) {
    ""
  } else {
    as.character(value)
  }
}

#' @export
build_native_env <- function(
    lat,
    lon,
    start_year,
    end_year,
    deimsid,
    cdsapi_url,
    cdsapi_key,
    hda_user,
    hda_password,
    output_dir,
    model_template_dir) {
  c(
    paste0("LAT=", lat),
    paste0("LON=", lon),
    paste0("startYear=", start_year),
    paste0("endYear=", end_year),
    paste0("DEIMS=", native_env_value(deimsid)),
    paste0("CDSAPI_URL=", native_env_value(cdsapi_url)),
    paste0("CDSAPI_KEY=", native_env_value(cdsapi_key)),
    paste0("HDA_USER=", native_env_value(hda_user)),
    paste0("HDA_PASSWORD=", native_env_value(hda_password)),
    paste0("OUTPUT_DIR=", output_dir),
    paste0("UC_GRASSLAND_MODEL_TEMPLATE_DIR=", model_template_dir)
  )
}

#' @export
build_native_context <- function(
    lat,
    lon,
    start_year,
    end_year,
    output_dir,
    model_template_dir,
    work_root = tempfile("uc-grassland-run.")) {
  lat_formatted <- sprintf("%.6f", as.numeric(lat))
  lon_formatted <- sprintf("%.6f", as.numeric(lon))
  first_year <- as.character(start_year)
  last_year <- as.character(end_year)
  model_work_dir <- file.path(work_root, "uc-grassland-model")
  project_name <- paste0("project_", lat_formatted, "_", lon_formatted)
  config_file_template <- "latLAT_lonLON__startYear-01-01_endYear-12-31__configuration__generic_v1.txt"
  output_dates_template <- "latLAT_lonLON__startYear-01-01_endYear-12-31__outputWritingDates.txt"
  config_file <- paste0(
    "lat",
    lat_formatted,
    "_lon",
    lon_formatted,
    "__",
    first_year,
    "-01-01_",
    last_year,
    "-12-31__configuration__generic_v1.txt"
  )
  output_dates_file <- paste0(
    "lat",
    lat_formatted,
    "_lon",
    lon_formatted,
    "__",
    first_year,
    "-01-01_",
    last_year,
    "-12-31__outputWritingDates.txt"
  )

  list(
    lat_formatted = lat_formatted,
    lon_formatted = lon_formatted,
    first_year = first_year,
    last_year = last_year,
    output_dir = output_dir,
    work_root = work_root,
    model_template_dir = model_template_dir,
    model_work_dir = model_work_dir,
    simulation_dir = file.path(model_work_dir, "simulations"),
    project_name = project_name,
    project_dir = file.path(model_work_dir, "simulations", project_name),
    log_file = file.path(output_dir, "grassland_pipeline.log"),
    config_file_template = config_file_template,
    output_dates_template = output_dates_template,
    config_file = config_file,
    output_dates_file = output_dates_file,
    run_simulation_line = paste0(
      "../../build/GRASSMIND3 \"${PWD}/",
      config_file,
      "\" \"${PWD}/stout.txt\" \"${PWD}/sterr.txt\""
    )
  )
}

#' @export
command_output_tail <- function(log_file, n = 12) {
  if (!file.exists(log_file)) {
    return("")
  }

  lines <- readLines(log_file, warn = FALSE)
  lines <- lines[nzchar(lines)]
  paste(tail(lines, n), collapse = "\n")
}

#' Shell filter that keeps step logs readable
#'
#' GRASSMIND3 reports some numeric checks (e.g. "Error (mortality): relocated nitrogen ...")
#' on every affected day and plant, which can add tens of thousands of identical lines per run.
#' Each distinct line is written at most `max_repeats` times, runs of blank lines are squeezed,
#' and a summary of suppressed repeats is appended when the step ends. Lines are flushed as they
#' arrive so the log stays live.
#' @export
log_dedupe_filter <- function(max_repeats = 3L) {
  program <- paste0(
    "$0 == \"\" { if (!blank) print; blank = 1; fflush(); next } ",
    "{ n = ++seen[$0]; ",
    "if (n <= ", max_repeats, ") { print; blank = 0; fflush() } ",
    "else if (n == ", max_repeats + 1L, ") order[++k] = $0 } ",
    "END { for (i = 1; i <= k; i++) ",
    "printf \"[repeated %d more times] %s\\n\", seen[order[i]] - ", max_repeats, ", order[i] }"
  )
  paste("awk", shQuote(program))
}

#' @export
run_native_step <- function(
    title,
    detail,
    command,
    native_env,
    log_file,
    waiter,
    i18n,
    workdir = NULL,
    failure_hint = NULL) {
  update_waiter_status(waiter, i18n, title, detail)
  cat(
    paste0("\n\n== ", title, " ==\n"),
    file = log_file,
    append = TRUE
  )

  if (!is.null(workdir)) {
    command <- paste("cd", shQuote(workdir), "&&", command)
  }
  cat(
    paste0("Command: ", command, "\n"),
    file = log_file,
    append = TRUE
  )
  command <- paste0(
    "set -o pipefail; { ", command, "\n} 2>&1 | ", log_dedupe_filter(), " >> ", shQuote(log_file)
  )
  status <- system2("env", c(shQuote(native_env), "bash", "-c", shQuote(command)))

  if (!identical(status, 0L)) {
    log_tail <- command_output_tail(log_file)
    error_msg <- paste0(
      title,
      " failed.",
      if (!is.null(failure_hint)) paste0(" ", failure_hint) else "",
      if (nzchar(log_tail)) paste0("\n\nLast command output:\n", log_tail) else ""
    )
    print(error_msg)
    stop(error_msg, call. = FALSE)
  }
}

#' @export
run_native_grassland_pipeline <- function(
    lat,
    lon,
    start_year,
    end_year,
    deimsid,
    cdsapi_url,
    cdsapi_key,
    hda_user,
    hda_password,
    output_dir,
    model_template_dir,
    waiter,
    i18n,
    step_runner = run_native_step,
    work_root = tempfile("uc-grassland-run."),
    keep_workdir = Sys.getenv("UC_GRASSLAND_KEEP_WORKDIR") == "1",
    data_path = NULL) {
  native_env <- build_native_env(
    lat = lat,
    lon = lon,
    start_year = start_year,
    end_year = end_year,
    deimsid = deimsid,
    cdsapi_url = cdsapi_url,
    cdsapi_key = cdsapi_key,
    hda_user = hda_user,
    hda_password = hda_password,
    output_dir = output_dir,
    model_template_dir = model_template_dir
  )

  native_context <- build_native_context(
    lat = lat,
    lon = lon,
    start_year = start_year,
    end_year = end_year,
    output_dir = output_dir,
    model_template_dir = model_template_dir,
    work_root = work_root
  )

  if (!keep_workdir) {
    on.exit(
      unlink(native_context$work_root, recursive = TRUE, force = TRUE),
      add = TRUE
    )
  }

  python_input_code <- paste0(
    "import sys; sys.path.insert(0, ",
    shQuote(Sys.getenv("UC_GRASSLAND_HELPER_DIR", file.path(getwd(), "docker", "grassland"))),
    "); from grassland_cache import install_cache; install_cache(); ",
    "from grassland_weather import install_weather_source; install_weather_source(); ",
    "from ucgrassland import prep_grassland_model_input_data; ",
    "prep_grassland_model_input_data([{'lat': ",
    native_context$lat_formatted,
    ", 'lon': ",
    native_context$lon_formatted,
    "}], ",
    native_context$first_year,
    ", ",
    native_context$last_year,
    ")"
  )

  prepared <- find_prepared_inputs(
    data_path, lat, lon, start_year, end_year,
    staging_dir = file.path(native_context$work_root, "prepared-inputs")
  )
  input_title <- "Preparing grassland input data..."
  input_command <- paste("python -c", shQuote(python_input_code))
  input_detail <- "Downloading and preparing land cover, weather, soil, and management data."
  if (!is.null(prepared)) {
    input_title <- "Loading prepared grassland inputs..."
    input_command <- prepared_inputs_command(prepared, file.path(
      native_context$model_work_dir, "scenarios", "grasslandModelInputFiles", prepared$location
    ))
    input_detail <- "Using prepared inputs from read-only LifeWatch storage. No data downloads are needed."
  }

  step_runner(
    "Preparing grassland runtime...",
    "Creating an isolated local workspace for this simulation.",
    paste(
      "mkdir -p",
      shQuote(native_context$work_root),
      shQuote(native_context$output_dir),
      "&& cp -a",
      shQuote(native_context$model_template_dir),
      shQuote(native_context$model_work_dir)
    ),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    failure_hint = "The compiled grassland model could not be copied into a local workspace."
  )

  step_runner(
    input_title,
    input_detail,
    input_command,
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = file.path(native_context$model_work_dir, "scenarios"),
    failure_hint = "Input data could not be prepared. The output below identifies the failing data source; public land-cover downloads do not use CDS/HDA credentials."
  )

  step_runner(
    "Staging model scenarios...",
    "Moving generated input data into the grassland model scenario layout.",
    paste0(
      "mkdir -p ",
      shQuote(file.path("scenarios", paste0("lat", native_context$lat_formatted, "_lon", native_context$lon_formatted))),
      " && cp -r ",
      shQuote(paste0(
        "scenarios/grasslandModelInputFiles/lat",
        native_context$lat_formatted,
        "_lon",
        native_context$lon_formatted
      )),
      " ",
      shQuote(paste0(
        "scenarios/lat",
        native_context$lat_formatted,
        "_lon",
        native_context$lon_formatted,
        "/"
      )),
      " && rm -rf scenarios/grasslandModelInputFiles"
    ),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = native_context$model_work_dir,
    failure_hint = "The model input files were not produced in the expected location."
  )

  step_runner(
    "Creating simulation project...",
    "Copying the model configuration templates for this location.",
    paste(
      "mkdir -p",
      shQuote(native_context$project_name),
      "&& cp",
      shQuote(file.path("project_template", native_context$config_file_template)),
      shQuote(paste0(native_context$project_name, "/")),
      "&& cp",
      shQuote(file.path("project_template", native_context$output_dates_template)),
      shQuote(paste0(native_context$project_name, "/")),
      "&& (cp",
      shQuote(file.path("project_template", "runSimulation.cmd")),
      shQuote(paste0(native_context$project_name, "/")),
      "2>/dev/null || true)"
    ),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = native_context$simulation_dir,
    failure_hint = "The simulation template files could not be copied."
  )

  step_runner(
    "Configuring simulation files...",
    "Writing coordinates, years, DEIMS.id, and model input paths into the configuration.",
    paste(
      "mv",
      shQuote(native_context$config_file_template),
      shQuote(native_context$config_file),
      "&& mv",
      shQuote(native_context$output_dates_template),
      shQuote(native_context$output_dates_file),
      "&& python ../modifyConfig.py",
      shQuote(native_context$lat_formatted),
      shQuote(native_context$lon_formatted),
      shQuote(native_context$first_year),
      shQuote(native_context$last_year),
      shQuote(native_env_value(deimsid))
    ),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = native_context$project_dir,
    failure_hint = "The model configuration could not be generated."
  )

  step_runner(
    "Selecting management data...",
    "Using the available management data source (German maps or European mowing data).",
    management_selection_command(native_context),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = native_context$project_dir,
    failure_hint = "No management data file was prepared for this location."
  )

  step_runner(
    "Preparing model executable call...",
    "Creating the Linux runner used by the replicated simulation step.",
    paste0(
      "printf '%s\\n' ",
      paste(shQuote(c("#!/usr/bin/env bash", native_context$run_simulation_line)), collapse = " "),
      " > runSimulation.sh && chmod +x runSimulation.sh"
    ),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = native_context$project_dir,
    failure_hint = "The local runSimulation.sh script could not be created."
  )

  step_runner(
    "Running grassland simulation...",
    "Executing the replicated GRASSMIND3 model runs.",
    paste(
      "python ../runReplicatedSimulations.py",
      shQuote(native_context$lat_formatted),
      shQuote(native_context$lon_formatted),
      shQuote(native_context$first_year),
      shQuote(native_context$last_year)
    ),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = native_context$project_dir,
    failure_hint = "The compiled grassland model returned an error."
  )

  step_runner(
    "Collecting simulation outputs...",
    "Copying scenario, parameter, and simulation result files into the app data folder.",
    paste0(
      "mkdir -p ",
      shQuote(file.path(
        native_context$output_dir,
        "simulations",
        paste0(
          "project_lat",
          native_context$lat_formatted,
          "_lon",
          native_context$lon_formatted
        )
      )),
      " ",
      shQuote(file.path(native_context$output_dir, "scenarios")),
      " ",
      shQuote(file.path(native_context$output_dir, "parameters")),
      " && (cp -r ./* ",
      shQuote(file.path(
        native_context$output_dir,
        "simulations",
        paste0(
          "project_lat",
          native_context$lat_formatted,
          "_lon",
          native_context$lon_formatted
        ),
        "/"
      )),
      " 2>/dev/null || true); cp -r ",
      shQuote(paste0(
        file.path(
          native_context$model_work_dir,
          "scenarios",
          paste0(
            "lat",
            native_context$lat_formatted,
            "_lon",
            native_context$lon_formatted
          )
        ),
        "/"
      )),
      "* ",
      shQuote(file.path(native_context$output_dir, "scenarios", "/")),
      "; (cp -r ",
      shQuote(paste0(file.path(native_context$model_work_dir, "parameters"), "/")),
      "* ",
      shQuote(file.path(native_context$output_dir, "parameters", "/")),
      " 2>/dev/null || true)"
    ),
    native_env = native_env,
    log_file = native_context$log_file,
    waiter = waiter,
    i18n = i18n,
    workdir = native_context$project_dir,
    failure_hint = "The simulation completed, but outputs could not be copied into the run directory."
  )

  update_waiter_status(
    waiter,
    i18n,
    "Grassland simulation completed.",
    "Loading the new results into the application."
  )

  invisible(native_context)
}
