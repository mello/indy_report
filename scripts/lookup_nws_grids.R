# lookup_nws_grids.R
#
# One-time helper: finds the National Weather Service forecast grid cell for
# each resort and stores it in data/resorts.csv as `nws_grid` (e.g. "BTV/108,81":
# forecast office BTV, grid column 108, row 81).
#
# The page uses this to fetch each resort's snowfall forecast live from
# https://api.weather.gov/gridpoints/<nws_grid>. Storing it saves the browser a
# second lookup per resort. Grid cells are 2.5 km squares, so this is the cell
# containing the resort's base-area coordinates (latitude/longitude columns).
#
# Re-run only when resorts are added or coordinates change:
#   Rscript scripts/lookup_nws_grids.R
#
# The NWS API is free and public domain; it asks callers to identify
# themselves with a User-Agent string.

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(readr)
  library(jsonlite)
})

user_agent_string <- "indy-snow-report/1.0 (personal, non-commercial; R)"

if (!file.exists("data/resorts.csv")) {
  stop("Run this from the project root: Rscript scripts/lookup_nws_grids.R")
}
resorts <- read_csv("data/resorts.csv", col_types = cols(.default = col_character()))

lookup_grid <- function(latitude, longitude, resort) {
  if (is.na(latitude) || is.na(longitude)) {
    message("  ", resort, ": no coordinates, skipped")
    return(NA_character_)
  }
  url <- sprintf("https://api.weather.gov/points/%s,%s", latitude, longitude)
  handle <- curl::new_handle(useragent = user_agent_string)
  response <- curl::curl_fetch_memory(url, handle = handle)
  if (response$status_code != 200) {
    message("  ", resort, ": HTTP ", response$status_code, ", left blank")
    return(NA_character_)
  }
  p <- fromJSON(rawToChar(response$content))$properties
  Sys.sleep(0.5)
  sprintf("%s/%d,%d", p$gridId, p$gridX, p$gridY)
}

resorts <- resorts |>
  mutate(nws_grid = pmap_chr(list(latitude, longitude, resort), lookup_grid))

# Never drop a resort silently: list any left without a grid cell.
missing <- filter(resorts, is.na(nws_grid))
if (nrow(missing) > 0) {
  warning("No NWS grid cell for: ", paste(missing$resort, collapse = ", "), call. = FALSE)
}

write_csv(resorts, "data/resorts.csv", na = "")
message("Wrote nws_grid for ", sum(!is.na(resorts$nws_grid)), " of ", nrow(resorts), " resorts.")
