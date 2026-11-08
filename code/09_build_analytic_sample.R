## 09_build_analytic_sample.R ----
##
## Build the analytic sample. 
##
## Input:  data/cohort_flagged.parquet
##         data/grant_text_segments.parquet
## Output: data/analytic_base.parquet
##         data/analytic_sample.parquet

## Imports ----
library(dplyr)
library(lubridate)
library(arrow)
library(here)
source(here::here("code", "utils.R"))

## Data ----
program_officials <- arrow::read_parquet(
    here::here("data", "grant_text_segments.parquet"),
    col_select = c("appl_id", "prog_off")
) |>
    dplyr::mutate(appl_id = as.character(appl_id))

analytic_base <- arrow::read_parquet(
    here::here("data", "cohort_flagged.parquet")
) |>
    dplyr::filter(
        issued_cont,
        has_text,
        !is.na(gap),
        is_primary_mech(activity)
    ) |>
    dplyr::mutate(
        appl_id = as.character(appl_id),
        next_budget_start = as.Date(next_bstart),
        next_notice_date = as.Date(next_noa),
        is_late = as.integer(gap > 30),
        is_flagged = as.integer(fl_noidx_any),
        budget_quarter = lubridate::floor_date(next_budget_start, "quarter"),
        quarter_end = lubridate::ceiling_date(budget_quarter, "quarter") -
            lubridate::days(1),
        budget_year = lubridate::year(budget_quarter)
    ) |>
    dplyr::left_join(program_officials, by = "appl_id") |>
    dplyr::filter(!is.na(prog_off))

## Follow-up horizon = latest continuation notice date in the base.
pull_date <- max(analytic_base$next_notice_date, na.rm = TRUE)

analytic_sample <- analytic_base |>
    dplyr::filter(
        next_budget_start >= as.Date("2013-01-01"),
        quarter_end + 30 <= pull_date
    )

## Save ----
arrow::write_parquet(
    analytic_base,
    here::here("data", "analytic_base.parquet")
)
arrow::write_parquet(
    analytic_sample,
    here::here("data", "analytic_sample.parquet")
)
