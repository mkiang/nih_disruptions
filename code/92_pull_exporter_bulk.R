## 92_pull_exporter_bulk.R ----
##
## The RePORTER annual bulk project files, one zipped CSV per fiscal year,
## published through a separate channel from the paginated API.
##
## Input:
## Output: data_raw/exporter_verify_20260827/RePORTER_PRJ_C_FYYYYY.zip

## Imports ----
library(fs)
library(here)
library(httr2)
source(here::here("code", "utils.R"))

## Constants ----
OUT <- here::here("data_raw", "exporter_verify_20260827")
## Archive file for 2026 is not yet available
FISCAL_YEARS <- 2012:2025
DOWNLOAD_URL <- "https://reporter.nih.gov/exporter/projects/download/%d"
REQUEST_TIMEOUT <- 600
REQUEST_PAUSE <- 1.1

## Helper functions ----

## Fetch one fiscal year's archive.
fetch_year <- function(fiscal_year, target) {
    temp_file <- sprintf("%s.tmp", target)

    httr2::request(sprintf(DOWNLOAD_URL, fiscal_year)) |>
        httr2::req_user_agent(REPORTER_UA) |>
        httr2::req_timeout(REQUEST_TIMEOUT) |>
        httr2::req_retry(max_tries = 4, backoff = ~3) |>
        httr2::req_perform(path = temp_file)

    listing <- utils::unzip(temp_file, list = TRUE)

    if (nrow(listing) != 1L || !grepl("\\.csv$", listing$Name[1])) {
        fs::file_delete(temp_file)
        stop(sprintf("FY%d archive does not hold a single CSV", fiscal_year))
    }

    fs::file_move(temp_file, target)
}

## Pull each fiscal year ----
fs::dir_create(OUT)

for (fiscal_year in FISCAL_YEARS) {
    year_file <- fs::path(
        OUT,
        sprintf("RePORTER_PRJ_C_FY%d.zip", fiscal_year)
    )

    if (fs::file_exists(year_file)) {
        next
    }

    fetch_year(fiscal_year, year_file)
    Sys.sleep(REQUEST_PAUSE)
}
