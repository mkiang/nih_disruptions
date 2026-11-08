## 06_parse_alltype_segments.R ----
##
## Input:  data_raw/reporter_alltype_full_20260827/
## Output: data/alltype_segments.parquet

## Imports ----
library(arrow)
library(dplyr)
library(fs)
library(here)
library(purrr)
library(tibble)
source(here::here("code", "utils.R"))

## Constants ----
CACHE <- here::here("data_raw", "reporter_alltype_full_20260827")
MAIN_TYPES <- c("1", "2", "5")

## Helper functions ----
parse_batch <- function(batch_file) {
    records <- readRDS(batch_file)

    if (length(records) == 0L) {
        return(NULL)
    }

    field <- function(name) {
        purrr::map_chr(
            records,
            \(x) as.character(x[[name]] %||% NA_character_)
        )
    }

    date_field <- function(name) {
        purrr::map_chr(
            records,
            \(x) substr(x[[name]] %||% NA_character_, 1, 10)
        )
    }

    tibble::tibble(
        appl_id = field("appl_id"),
        core = field("core_project_num"),
        project_num = field("project_num"),
        award_type = field("award_type"),
        activity = field("activity_code"),
        subproj = field("subproject_id"),
        fy = suppressWarnings(as.integer(field("fiscal_year"))),
        bstart = date_field("budget_start"),
        bend = date_field("budget_end"),
        pend = date_field("project_end_date"),
        noa = date_field("award_notice_date")
    )
}

## Parse the cache ----
alltype_df <- fs::dir_ls(CACHE, glob = "*.rds") |>
    purrr::map(parse_batch) |>
    purrr::list_rbind() |>
    dplyr::filter(
        is.na(subproj) | subproj == "",
        !award_type %in% MAIN_TYPES,
        !is.na(noa),
        !is.na(bstart)
    ) |>
    dplyr::mutate(
        bstart = as.Date(bstart),
        bend = as.Date(bend),
        pend = as.Date(pend),
        noa = as.Date(noa)
    ) |>
    dplyr::distinct(appl_id, .keep_all = TRUE)

## Save ----
arrow::write_parquet(
    alltype_df,
    here::here("data", "alltype_segments.parquet")
)
