box::use(
  utils[write.table],
)

# Writes a tab-separated file whose header bytes are UTF-8 in any locale.
# write.table() would re-encode the header to the native encoding, turning
# "\u00b5" into "<U+00B5>" when R runs in the C locale.
#' @export
write_tab_file <- function(data, path, na = "NA") {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(paste(names(data), collapse = "\t"), con, useBytes = TRUE)
  write.table(data, con, sep = "\t", row.names = FALSE, col.names = FALSE, quote = FALSE, na = na)
}

#' @export
create_prepared_fixture <- function(root) {
  location <- "lat51.391900_lon11.878700"
  site <- file.path(root, "grassland", "scenarios", location)
  for (part in c("weather", "soil", "management")) dir.create(file.path(site, part), recursive = TRUE)
  period <- "2024-01-01_2025-12-31"
  weather_file <- file.path(site, "weather", paste0(location, "__", period, "__weather.txt"))
  weather <- data.frame(Date = seq(as.Date("2024-01-01"), as.Date("2025-12-31"), by = "day"))
  for (column in c("Precipitation[mm]", "Temperature[degC]", "Temperature_Daylight[degC]", "PAR[\u00b5molm-2s-1]", "Daylength[h]", "PET[mm]")) weather[[column]] <- 1
  write_tab_file(weather, weather_file)
  soil_file <- file.path(site, "soil", paste0(location, "__2020__soil.txt"))
  writeLines(c("Silt\tClay\tSand", "0.5\t0.3\t0.2", "", "Layer\tFC[V%]\tPWP[V%]\tPOR[V%]\tKS[mm/d]", paste(1:20, "40\t20\t50\t100", sep = "\t")), soil_file)
  management_file <- file.path(site, "management", paste0(location, "__", period, "__management__GER_Schwieder.txt"))
  management <- data.frame(Date = "2024-05-01", check.names = FALSE)
  for (column in c("MowHeight[m]", "Fertilizer[gm-2]", "Irrigation[mm]", "Seeds_PFT1", "Seeds_PFT2", "Seeds_PFT3")) management[[column]] <- NA_real_
  management[["MowHeight[m]"]] <- 0.07
  management[["Data source"]] <- "fixture"
  write_tab_file(management, management_file, na = "NaN")
  list(root = root, weather = weather_file, soil = soil_file, management = management_file)
}
