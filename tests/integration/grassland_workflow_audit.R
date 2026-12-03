# Run inside the deployment image, with this repository mounted at /audit/repo.
box::use(
  utils[write.table, read.delim],
  jsonlite[write_json, read_json],
)
options(box.path = getwd())
box::use(app / logic / grassland / pipeline_job[start_pipeline_job, pipeline_progress])

# The replay mode substitutes only acquisition, using previously acquired real
# inputs. All configuration, eleven model runs, and collection remain unchanged.
audit_step_runner <- function(title, detail, command, native_env, log_file,
                              waiter, i18n, workdir = NULL, failure_hint = NULL) {
  box::use(
    app / logic / grassland / native_pipeline[run_native_step],
    utils[write.table],
  )
  if (title == "Preparing grassland input data..." && Sys.getenv("GRASSLAND_AUDIT_MODE") == "replay") {
    fixture <- Sys.getenv("GRASSLAND_AUDIT_PREPARED_DIR")
    destination <- file.path(workdir, "grasslandModelInputFiles", basename(fixture))
    command <- paste("mkdir -p", shQuote(destination), "&& cp -a", shQuote(paste0(fixture, "/.")), shQuote(destination))
    detail <- "Reusing real prepared inputs from a read-only location bundle."
  }
  started <- Sys.time()
  run_native_step(title, detail, command, native_env, log_file, waiter, i18n, workdir, failure_hint)
  write.table(
    data.frame(stage = title, seconds = as.numeric(difftime(Sys.time(), started, units = "secs"))),
    file = file.path(dirname(log_file), "stage_timings.tsv"),
    sep = "\t", row.names = FALSE, col.names = !file.exists(file.path(dirname(log_file), "stage_timings.tsv")),
    append = file.exists(file.path(dirname(log_file), "stage_timings.tsv"))
  )
}

mode <- Sys.getenv("GRASSLAND_AUDIT_MODE", "live")
stopifnot(mode %in% c("live", "replay", "prepared"))
output_dir <- Sys.getenv("GRASSLAND_AUDIT_OUTPUT")
stopifnot(nzchar(output_dir))
validate_only <- Sys.getenv("GRASSLAND_AUDIT_VALIDATE_ONLY") == "1"
if (!validate_only) {
  stopifnot(!dir.exists(output_dir))
  dir.create(output_dir, recursive = TRUE)
  Sys.setenv(GRASSLAND_AUDIT_MODE = mode)
  started <- Sys.time()
  job <- start_pipeline_job(list(
    lat = 51.3919, lon = 11.8787, start_year = 2024, end_year = 2025,
    deimsid = "", cdsapi_url = Sys.getenv("CDSAPI_URL"), cdsapi_key = Sys.getenv("CDSAPI_KEY"),
    hda_user = Sys.getenv("HDA_USER"), hda_password = Sys.getenv("HDA_PASSWORD"),
    output_dir = output_dir, model_template_dir = Sys.getenv("UC_GRASSLAND_MODEL_DIR"),
    data_path = Sys.getenv("GRASSLAND_AUDIT_DATA_PATH", ""),
    step_runner = audit_step_runner, keep_workdir = TRUE,
    work_root = file.path(output_dir, "workspace")
  ))
  timeout <- as.numeric(Sys.getenv("GRASSLAND_AUDIT_TIMEOUT_SECONDS", "300"))
  last_progress <- NULL
  timed_out <- FALSE
  while (job$is_alive()) {
    progress <- pipeline_progress(file.path(output_dir, "grassland_pipeline.log"))
    if (!identical(progress, last_progress)) {
      cat(format(Sys.time(), "%H:%M:%S"), progress$title, "\n", progress$detail, "\n")
      last_progress <- progress
    }
    if (as.numeric(difftime(Sys.time(), started, units = "secs")) > timeout) {
      job$kill_tree()
      timed_out <- TRUE
      break
    }
    Sys.sleep(2)
  }
  result <- if (timed_out) "Live acquisition exceeded the audit time limit; no simulation success claimed." else try(job$get_result(), silent = TRUE)
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
} else {
  previous <- read_json(file.path(output_dir, "audit_summary.json"), simplifyVector = TRUE)
  mode <- previous$mode
  timed_out <- previous$timed_out
  result <- if (isTRUE(previous$process_success)) TRUE else previous$error
  elapsed <- previous$elapsed_seconds
}
files <- list.files(file.path(output_dir, "simulations"), pattern = "__outputPFT__", recursive = TRUE, full.names = TRUE)
valid <- length(files) == 11L
date_ranges <- list()
for (file in files) {
  data <- read.delim(file, check.names = FALSE)
  valid <- valid && all(c("Date", "PFT", "Fraction") %in% names(data)) && nrow(data) > 0
  # GRASSMIND community.cpp writes Fraction as a percentage, not a 0-1 ratio.
  valid <- valid && all(is.finite(data$Fraction)) && all(data$Fraction >= 0 & data$Fraction <= 100)
  valid <- valid && nrow(data) == 2193L && identical(range(as.character(data$Date)), c("2024-01-01", "2025-12-31"))
  totals <- aggregate(Fraction ~ Date, data, sum)$Fraction
  valid <- valid && all(abs(totals) < 0.01 | abs(totals - 100) < 0.01)
  date_ranges[[basename(file)]] <- range(as.character(data$Date))
}
summary <- list(
  mode = mode, elapsed_seconds = elapsed,
  timed_out = timed_out, process_success = identical(result, TRUE),
  pft_files = length(files), pft_basic_validation = valid,
  date_ranges = date_ranges,
  model_diagnostic_lines = if (file.exists(file.path(output_dir, "grassland_pipeline.log"))) sum(grepl("^Error \\(", readLines(file.path(output_dir, "grassland_pipeline.log"), warn = FALSE))) else 0L,
  error = if (inherits(result, "try-error") || timed_out) as.character(result) else NULL
)
write_json(summary, file.path(output_dir, "audit_summary.json"), pretty = TRUE, auto_unbox = TRUE, null = "null")
print(summary[c("mode", "elapsed_seconds", "timed_out", "process_success", "pft_files", "pft_basic_validation")])
if (!summary$process_success || !valid) quit(status = 1)
