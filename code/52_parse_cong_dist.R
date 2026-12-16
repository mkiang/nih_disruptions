## 52_parse_cong_dist.R ----
##
## Congressional district for each analytic continuation segment.
##
## Inputs:
##    - data_raw/reporter_congdist_20261216/*.rds
##    - data/org_geography.parquet
## Outputs:
##    - data/cong_dist.parquet

## Imports ----
library(dplyr)
library(purrr)
library(tibble)
library(fs)
library(here)
library(arrow)

## Constants ----
RAW <- here::here("data_raw", "reporter_congdist_20261216")
PULL_DATE <- as.Date("2026-12-16")
OUT_PQ <- here::here("data", "cong_dist.parquet")

## Helper functions ----
parse_file <- function(batch_file) {
    records <- readRDS(batch_file)

    tibble::tibble(
        appl_id = purrr::map_chr(
            records,
            \(x) as.character(x$appl_id %||% NA_character_)
        ),
        cong_dist = purrr::map_chr(
            records,
            \(x) as.character(x$cong_dist %||% NA_character_)
        )
    )
}

## Data ----
requested_ids <- arrow::read_parquet(
    here::here("data", "org_geography.parquet"),
    col_select = "appl_id"
)

returned_df <- fs::dir_ls(RAW, glob = "*.rds") |>
    purrr::map(parse_file) |>
    purrr::list_rbind() |>
    dplyr::distinct(appl_id, .keep_all = TRUE)

## Processing ----
## IDs the API did not return are kept and labeled, not left as NA.
cong_dist_df <- requested_ids |>
    dplyr::left_join(returned_df, by = "appl_id") |>
    dplyr::mutate(
        cong_dist = dplyr::if_else(
            appl_id %in% returned_df$appl_id,
            cong_dist,
            "not_returned"
        ),
        pull_date = PULL_DATE
    )

## Save ----
arrow::write_parquet(cong_dist_df, OUT_PQ)