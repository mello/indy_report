# update_snow_report.R
#
# Compiles the current snow report for every New England alpine resort on the
# Indy Pass and writes:
#   data/snow_report_latest.csv            one row per resort (all 31, always)
#   data/history/snow_report_<date>.csv    dated copy of the same table
#   site/index.html                        the shareable page (data embedded)
#
# Usage (from the project root, not from scripts/):
#   Rscript scripts/update_snow_report.R
#   Rscript scripts/update_snow_report.R --from-dir <folder>   # parse saved pages, no web requests
#
# Data sources:
#   - 26 resorts: their OnTheSnow "skireport" page. OnTheSnow has no public API,
#     so the script reads the page text and pulls fields out with regular
#     expressions.
#   - 5 resorts aren't on OnTheSnow (Middlebury Snowbowl, Granite Gorge,
#     McIntyre, Veterans Memorial, Big Rock). They stay in the table with status
#     "No report" and a link to the resort's own page. (OpenSnow carries
#     Middlebury, but its terms explicitly forbid scraping.)
# The `source` column of resorts.csv picks the parser for each resort.
# If a site changes its page wording, fields come back NA. The script prints a
# per-field count of missing values and names any resort it couldn't read, so
# breakage is loud rather than silent.
#
# Resort list: resorts.csv, built from indyskipass.com/our-resorts (Dec 2026).

suppressPackageStartupMessages({
  library(xml2)
  library(dplyr)
  library(purrr)
  library(stringr)
  library(readr)
  library(jsonlite)
})

user_agent_string <- "indy-snow-report/1.0 (personal, non-commercial; R)"
seconds_between_requests <- 1.5   # be polite: ~31 requests take under a minute

args <- commandArgs(trailingOnly = TRUE)
from_dir <- if ("--from-dir" %in% args) args[which(args == "--from-dir") + 1] else NA_character_

# Record times in Eastern time explicitly. The machine running this may be on
# UTC (GitHub Actions is, and r-lib/setup-r forces TZ=UTC), and every resort is Eastern.
local_tz <- "America/New_York"
compile_time <- Sys.time()
compile_date <- as.Date(format(compile_time, "%Y-%m-%d", tz = local_tz))

# ---- Fetching ---------------------------------------------------------------

# Download a URL as text. With --from-dir, read <saved_name> from that folder instead.
download_text <- function(url, saved_name) {
  if (!is.na(from_dir)) return(read_file(file.path(from_dir, saved_name)))
  handle <- curl::new_handle(useragent = user_agent_string)
  response <- curl::curl_fetch_memory(url, handle = handle)
  Sys.sleep(seconds_between_requests)
  if (response$status_code != 200) stop("HTTP ", response$status_code, " from ", url)
  rawToChar(response$content) |> iconv(from = "UTF-8", to = "UTF-8", sub = "")
}

# Fetch an HTML page and return its visible text plus its <title>.
fetch_page_text <- function(url, saved_name) {
  page <- read_html(download_text(url, saved_name))
  # Join every visible text node with a space. (html_text() on the whole page
  # would glue adjacent elements together, e.g. "2" + "of 6" -> "2of 6".)
  xml_remove(xml_find_all(page, "//script|//style|//noscript"))
  page_text <- str_squish(paste(xml_text(xml_find_all(page, "//body//text()")), collapse = " "))
  page_title <- xml_text(xml_find_first(page, "//title"))
  list(text = page_text, title = page_title)
}

source_url <- function(source, source_path) {
  case_when(
    source == "onthesnow" ~ paste0("https://www.onthesnow.com/", source_path, "/skireport"),
    TRUE                  ~ NA_character_
  )
}

# File name a page is saved under for --from-dir runs, e.g. vermont_jay-peak.html
saved_file_name <- function(source, source_path) {
  prefix <- if (source == "onthesnow") "" else paste0(source, "_")
  paste0(prefix, str_replace_all(source_path, "/", "_"), ".html")
}

# ---- Parsing ----------------------------------------------------------------

first_number <- function(text, pattern) {
  as.integer(str_match(text, pattern)[, 2])
}

# Turn "Dec 18" or "December 6th" (no year) into a Date. A "Dec 30" report
# read on Jan 2 belongs to last year, so roll back any date in the future.
date_from_month_day <- function(month_day) {
  if (is.na(month_day)) return(as.Date(NA))
  month_day <- str_remove(month_day, "(?<=\\d)(st|nd|rd|th)$")
  this_year <- as.integer(format(compile_date, "%Y"))
  report_date <- as.Date(paste(month_day, this_year), format = "%b %d %Y")  # %b also reads full month names
  if (!is.na(report_date) && report_date > compile_date) {
    report_date <- as.Date(paste(month_day, this_year - 1), format = "%b %d %Y")
  }
  report_date
}

# Report dates appear as "Last Updated: Dec 18" or as "Updated today",
# "Updated yesterday", "Updated 3 days ago". Convert all of these to a Date.
parse_report_date <- function(summary_text) {
  month_day <- str_match(summary_text, "Last Updated: ([A-Z][a-z]{2} \\d{1,2})")[, 2]
  if (!is.na(month_day)) return(date_from_month_day(month_day))
  relative <- str_match(summary_text, "Updated ((?i)today|yesterday|(\\d+) days? ago)")
  if (is.na(relative[, 1])) return(as.Date(NA))
  relative[, 2] <- str_to_lower(relative[, 2])
  if (relative[, 2] == "today") return(compile_date)
  if (relative[, 2] == "yesterday") return(compile_date - 1)
  compile_date - as.integer(relative[, 3])
}

parse_snow_report <- function(page) {
  full_text <- page$text
  onthesnow_name <- str_remove(page$title, " Snow Report \\|.*$")

  # The resort's summary block runs from its status line to "<name> snowfall
  # Snow history". Look only after the page header so menu text can't match.
  header_end <- str_locate(full_text, fixed("Add to your mountains"))[, "end"]
  after_header <- if (is.na(header_end)) full_text else str_sub(full_text, header_end)
  # An open resort's status line usually continues with its hours ("Open · 8:30 AM to 4:00 PM"),
  # but a resort that posts no hours goes straight to "Open Surface: ..." or "Open Updated ...".
  status_start <- str_locate(after_header,
    "(Open ·|Open Surface:|Open Updated|Open Snow Report Last Updated|Temporarily Closed|Closed ·|Closed )")[, "start"]
  summary_text <- if (is.na(status_start)) "" else str_sub(after_header, status_start)
  summary_text <- str_remove(summary_text, " snowfall Snow history.*$")

  status <- str_match(summary_text, "^(Open|Temporarily Closed|Closed)")[, 2]

  reporter_comment <- str_match(summary_text, "Snow Reporter Comments (.+)$")[, 2]
  if (!is.na(reporter_comment)) {
    # The comment runs up to the resort's name, which starts the next block.
    if (nzchar(onthesnow_name) && str_ends(reporter_comment, fixed(onthesnow_name))) {
      reporter_comment <- str_sub(reporter_comment, 1, -(nchar(onthesnow_name) + 1))
    }
    reporter_comment <- str_squish(reporter_comment)
  }

  tibble(
    status          = status,
    hours           = str_match(summary_text, "^Open · (.+?) (?:Surface:|Snow Report Last Updated|Updated )")[, 2],
    projected_open  = str_match(summary_text, "Projected reopening: ([A-Z][a-z]{2} \\d{1,2})")[, 2],
    surface         = str_match(summary_text, "Surface: (.+?) (?:Snow Report Last Updated|Updated )")[, 2],
    report_date     = parse_report_date(summary_text),
    new_snow_24h_in = first_number(summary_text, "(\\d+)\" new snow in 24 hr"),
    # "Last 7 days" sits in the snowfall history block, below the summary.
    snow_7d_in      = first_number(full_text, "Last 7 days (\\d+)\""),
    base_in         = first_number(summary_text, "Base (\\d+)\""),
    # Mid-mountain depth appears either as "Mid 36"" or "15" mid-mountain".
    mid_in          = coalesce(first_number(summary_text, "Mid (\\d+)\""),
                               first_number(summary_text, "(\\d+)\" mid-mountain")),
    summit_in       = first_number(summary_text, "Summit (\\d+)\""),
    lifts_open      = first_number(summary_text, "(\\d+) of \\d+ lifts open"),
    lifts_total     = first_number(summary_text, "\\d+ of (\\d+) lifts open"),
    trails_open     = first_number(summary_text, "(\\d+) of \\d+ runs open"),
    trails_total    = first_number(summary_text, "\\d+ of (\\d+) runs open"),
    reporter_comment = reporter_comment
  )
}

parsers <- list(onthesnow = parse_snow_report)

# ---- Run --------------------------------------------------------------------

# All paths below are relative to the project root.
if (!file.exists("data/resorts.csv")) {
  stop("Run this from the project root: Rscript scripts/update_snow_report.R")
}
resorts <- read_csv("data/resorts.csv", col_types = cols(.default = col_character()))

unknown_sources <- setdiff(na.omit(resorts$source), names(parsers))
if (length(unknown_sources) > 0) stop("resorts.csv has an unknown source: ", paste(unknown_sources, collapse = ", "))

empty_report <- parse_snow_report(list(text = "", title = ""))

snow_report <- resorts |>
  mutate(report = pmap(list(source, source_path, resort), function(source, path, name) {
    if (is.na(source)) return(empty_report)
    message("Fetching ", name)
    tryCatch(
      parsers[[source]](fetch_page_text(source_url(source, path), saved_file_name(source, path))),
      error = function(e) {
        message("  FAILED: ", conditionMessage(e))
        empty_report |> mutate(status = "Fetch error")
      })
  })) |>
  tidyr::unnest(report) |>
  mutate(
    # Never drop a resort: label why a row has no data instead.
    status = case_when(
      is.na(source) ~ "No report",
      is.na(status) ~ "Parse error",
      TRUE          ~ status
    ),
    source_url = source_url(source, source_path)
  ) |>
  select(-source_path)

# ---- Checks: make missing data visible --------------------------------------

message("\nStatus counts:")
print(count(snow_report, status))

with_reports <- filter(snow_report, status %in% c("Open", "Temporarily Closed"))
missing_by_field <- with_reports |>
  summarise(across(c(report_date, new_snow_24h_in, base_in, summit_in,
                     lifts_open, trails_open, surface), ~ sum(is.na(.x)))) |>
  tidyr::pivot_longer(everything(), names_to = "field", values_to = "n_missing")
message("\nMissing values among the ", nrow(with_reports), " open or temporarily closed resorts",
        " (some are genuinely unreported, e.g. no summit depth):")
print(missing_by_field)

# If most fetches failed (site down, or requests blocked), stop before writing
# anything, so the last good page stays up instead of a table of errors.
n_fetch_errors <- sum(snow_report$status == "Fetch error")
if (n_fetch_errors > sum(!is.na(resorts$source)) / 2) {
  stop(n_fetch_errors, " of ", sum(!is.na(resorts$source)), " fetches failed; not writing outputs.")
}

problems <- filter(snow_report, status %in% c("Parse error", "Fetch error"))
if (nrow(problems) > 0) {
  warning("Could not read a report for: ", paste(problems$resort, collapse = ", "),
          ". The source site may have changed its page layout.", call. = FALSE)
}

# ---- Write outputs ----------------------------------------------------------

dir.create("data/history", recursive = TRUE, showWarnings = FALSE)
write_csv(snow_report, "data/snow_report_latest.csv", na = "")
write_csv(snow_report, file.path("data/history", paste0("snow_report_", compile_date, ".csv")), na = "")

page_data <- list(
  compiled = format(compile_time, "%Y-%m-%dT%H:%M", tz = local_tz),
  resorts  = snow_report |> mutate(report_date = format(report_date, "%Y-%m-%d"))
)
page_json <- toJSON(page_data, dataframe = "rows", na = "null", auto_unbox = TRUE, null = "null")
page_json <- str_replace_all(page_json, fixed("</"), "<\\/")   # keep "</script>" out of the JSON

template <- read_file("site/template.html")
if (!str_detect(template, fixed("__SNOW_DATA__"))) stop("site/template.html is missing the __SNOW_DATA__ placeholder")
# Split-and-paste rather than str_replace(): the JSON contains backslashes,
# which str_replace() would treat as regex back-references.
template_parts <- str_split_fixed(template, fixed("__SNOW_DATA__"), 2)
write_file(paste0(template_parts[1], page_json, template_parts[2]), "site/index.html")

message("\nWrote data/snow_report_latest.csv and site/index.html (", nrow(snow_report), " resorts).")
