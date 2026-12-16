## 50_parse_org_geography.R ----
##
## Awardee institution location for each analytic continuation segment.
##
## Inputs:
##    - data_raw/reporter_text/*.rds
##    - data/analytic_sample.parquet
## Outputs:
##    - data/org_geography.parquet

## Imports ----
library(carrier)
library(dplyr)
library(mirai)
library(purrr)
library(tibble)
library(fs)
library(here)
library(arrow)

## Constants ----
RAW <- here::here("data_raw", "reporter_text")
OUT_PQ <- here::here("data", "org_geography.parquet")
N_WORKERS <- parallel::detectCores() - 2

## Helper functions ----
## Parse one cached slice into a tibble (one row per award segment).
parse_file <- function(slice_file) {
    records <- readRDS(slice_file)

    if (!length(records)) {
        return(NULL)
    }

    get_org <- function(field) {
        purrr::map_chr(
            records,
            \(x) as.character(x$organization[[field]] %||% NA_character_)
        )
    }

    tibble::tibble(
        appl_id = purrr::map_chr(
            records,
            \(x) as.character(x$appl_id %||% NA_character_)
        ),
        org_name = get_org("org_name"),
        org_ipf_code = get_org("org_ipf_code"),
        org_state = get_org("org_state"),
        org_zip5 = substr(get_org("org_zipcode"), 1, 5),
        org_country = get_org("org_country")
    )
}

parse_slice <- purrr::in_parallel(
    \(slice_file) parse_file(slice_file),
    parse_file = parse_file
)

## Data ----
analytic_ids <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet"),
    col_select = "appl_id"
) |>
    dplyr::mutate(appl_id = as.character(appl_id))

## Processing ----
mirai::daemons(N_WORKERS)

slice_files <- fs::dir_ls(RAW, glob = "*.rds")
org_geography <- purrr::map(slice_files, parse_slice) |>
    purrr::list_rbind() |>
    dplyr::semi_join(analytic_ids, by = "appl_id") |>
    dplyr::distinct(appl_id, .keep_all = TRUE)

mirai::daemons(0)

## Save ----
arrow::write_parquet(org_geography, OUT_PQ)