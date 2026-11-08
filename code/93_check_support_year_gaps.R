## 93_check_support_year_gaps.R ----
## 
## Input:  data/segments.parquet
##         data_raw/exporter_verify_20260827/
## Output: data/verify_exporter_coverage.parquet
##         data/verify_gap_year_sources.parquet

## Imports ----
library(arrow)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(fs)
library(here)
source(here::here("code", "utils.R"))

## Constants ----
BULK <- here::here("data_raw", "exporter_verify_20260827")

## Matches the window the award-notice-month cache can reach.
COMPARE_YEARS <- 2012:2025
COMPARE_TYPES <- c("1", "2", "5")
NOA_FLOOR <- as.Date("2011-10-01")
NOA_CEILING <- as.Date("2026-06-30")

BULK_COLUMNS <- c(
    "APPLICATION_ID",
    "CORE_PROJECT_NUM",
    "SUPPORT_YEAR",
    "FY",
    "APPLICATION_TYPE",
    "AWARD_NOTICE_DATE",
    "BUDGET_START",
    "SUBPROJECT_ID",
    "FULL_PROJECT_NUM"
)

## Helper functions ----
read_bulk_year <- function(zip_file) {
    csv_name <- utils::unzip(zip_file, list = TRUE)$Name[1]
    utils::unzip(zip_file, files = csv_name, exdir = tempdir(), overwrite = TRUE)
    csv_path <- fs::path(tempdir(), csv_name)

    out <- arrow::read_csv_arrow(
        csv_path,
        col_select = dplyr::all_of(BULK_COLUMNS),
        as_data_frame = TRUE,
        parse_options = arrow::csv_parse_options(newlines_in_values = TRUE)
    )
    fs::file_delete(csv_path)

    out |>
        dplyr::transmute(
            appl_id = as.character(APPLICATION_ID),
            core = CORE_PROJECT_NUM,
            supp_year = suppressWarnings(as.integer(SUPPORT_YEAR)),
            fy = suppressWarnings(as.integer(FY)),
            award_type = as.character(APPLICATION_TYPE),
            noa = as.character(AWARD_NOTICE_DATE),
            bstart = as.character(BUDGET_START),
            subproj = as.character(SUBPROJECT_ID),
            full_num = as.character(FULL_PROJECT_NUM)
        )
}

interior_gaps <- function(years) {
    setdiff(min(years):max(years), years)
}

## Data ----
segments_df <- arrow::read_parquet(here::here("data", "segments.parquet")) |>
    dplyr::filter(
        is_primary_mech(activity),
        !is.na(supp_year),
        fy %in% COMPARE_YEARS,
        award_type %in% COMPARE_TYPES,
        !is.na(noa),
        noa >= NOA_FLOOR,
        noa <= NOA_CEILING
    ) |>
    dplyr::mutate(appl_id = as.character(appl_id))

bulk_df <- fs::dir_ls(BULK, glob = "*.zip") |>
    purrr::map(read_bulk_year) |>
    purrr::list_rbind() |>
    dplyr::filter(is.na(subproj) | subproj == "")

## Processing ----
gaps_df <- segments_df |>
    dplyr::distinct(core, supp_year) |>
    dplyr::group_by(core) |>
    dplyr::summarize(years = list(sort(supp_year)), .groups = "drop") |>
    dplyr::mutate(supp_year = purrr::map(years, interior_gaps)) |>
    dplyr::select(core, supp_year) |>
    tidyr::unnest(supp_year)

bulk_keys <- bulk_df |>
    dplyr::filter(!is.na(supp_year)) |>
    dplyr::distinct(core, supp_year) |>
    dplyr::mutate(in_bulk = TRUE)

gap_sources <- gaps_df |>
    dplyr::left_join(bulk_keys, by = c("core", "supp_year")) |>
    dplyr::mutate(in_bulk = !is.na(in_bulk)) |>
    dplyr::left_join(
        dplyr::select(
            bulk_df,
            core,
            supp_year,
            bulk_appl_id = appl_id,
            bulk_fy = fy,
            bulk_award_type = award_type,
            bulk_noa = noa,
            bulk_bstart = bstart,
            bulk_full_num = full_num
        ),
        by = c("core", "supp_year"),
        relationship = "many-to-many"
    )

coverage <- tibble::tibble(
    n_segments = nrow(segments_df),
    n_segments_in_bulk = sum(segments_df$appl_id %in% bulk_df$appl_id),
    n_bulk_records = nrow(bulk_df),
    n_gaps = nrow(gaps_df),
    n_gap_cores = dplyr::n_distinct(gaps_df$core),
    n_gaps_in_bulk = sum(!is.na(bulk_keys$in_bulk[
        match(
            paste(gaps_df$core, gaps_df$supp_year),
            paste(bulk_keys$core, bulk_keys$supp_year)
        )
    ]))
)

## Save ----
arrow::write_parquet(
    coverage,
    here::here("data", "verify_exporter_coverage.parquet")
)
arrow::write_parquet(
    gap_sources,
    here::here("data", "verify_gap_year_sources.parquet")
)
