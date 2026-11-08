## 04_clean_awards.R ----
##
## Assemble the cached RePORTER slices into one award-segment dataframe.
##
## Input:  data_raw/reporter_text/*.rds
## Output: data/segments.parquet

## Imports ----
library(carrier)
library(dplyr)
library(mirai)
library(purrr)
library(tibble)
library(lubridate)
library(fs)
library(here)
library(arrow)

## Constants ----
RAW <- here::here("data_raw", "reporter_text")
SEGMENTS_PQ <- here::here("data", "segments.parquet")
N_WORKERS <- parallel::detectCores() - 2

## Helper functions ----
## Parse one cached slice into a tibble (one row per award segment).
parse_file <- function(slice_file) {
    records <- readRDS(slice_file)

    if (!length(records)) {
        return(NULL)
    }

    get_chr <- function(field) {
        purrr::map_chr(
            records,
            \(x) as.character(x[[field]] %||% NA_character_)
        )
    }

    get_int <- function(field) {
        purrr::map_int(records, \(x) as.integer(x[[field]] %||% NA))
    }

    get_dbl <- function(field) {
        purrr::map_dbl(records, \(x) as.numeric(x[[field]] %||% NA))
    }

    tibble::tibble(
        appl_id = get_chr("appl_id"),
        core = get_chr("core_project_num"),
        fy = get_int("fiscal_year"),
        award_type = get_chr("award_type"),
        activity = get_chr("activity_code"),
        ic = purrr::map_chr(
            records,
            \(x) x$agency_ic_admin$abbreviation %||% NA_character_
        ),
        noa = get_chr("award_notice_date"),
        bstart = get_chr("budget_start"),
        bend = get_chr("budget_end"),
        pend = get_chr("project_end_date"),
        amount = get_dbl("award_amount"),
        supp_year = purrr::map_int(
            records,
            \(x) as.integer(x$project_num_split$support_year %||% NA)
        )
    )
}

parse_slice <- purrr::in_parallel(
    \(slice_file) parse_file(slice_file),
    parse_file = parse_file
)

parse_date <- function(x) {
    as.Date(substr(x, 1, 10))
}

## Assemble slices, parse dates, add flags ----
mirai::daemons(N_WORKERS)

slice_files <- fs::dir_ls(RAW, glob = "*.rds")
segments <- purrr::map(slice_files, parse_slice) |>
    purrr::list_rbind() |>
    dplyr::mutate(dplyr::across(c(noa, bstart, bend, pend), parse_date)) |>
    dplyr::mutate(
        intramural = !is.na(activity) & grepl("^Z", activity),
        noa_month = lubridate::floor_date(noa, "month")
    )

mirai::daemons(0)

## Save ----
arrow::write_parquet(segments, SEGMENTS_PQ)
