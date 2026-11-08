## 34_estimate_ic_variation.R ----
##
## Late-issuance rates and flagged-vocabulary share by administering institute.
##
## Input:  data/analytic_sample.parquet
## Output: data/ic_flagged_share.parquet
##         data/ic_late_rates.parquet

## Imports ----
library(dplyr)
library(purrr)
library(tibble)
library(arrow)
library(here)
source(here::here("code", "utils.R"))

## Constants ----
ERAS <- c("2013-2024", "2025-2026")

## Helper functions ----
count_late <- function(dat, group_label) {
    dat |>
        dplyr::group_by(ic, era) |>
        dplyr::summarize(
            group = group_label,
            n = dplyr::n(),
            n_late = sum(is_late),
            .groups = "drop"
        )
}

## Data ----
analytic_df <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
) |>
    dplyr::mutate(
        era = factor(
            dplyr::if_else(budget_year >= 2025, ERAS[2], ERAS[1]),
            levels = ERAS
        )
    )

## Processing ----
## Grant level to match Table 1. `core` maps 1:1 to `ic`.
ic_flagged_share_df <- analytic_df |>
    dplyr::distinct(core, ic, is_flagged) |>
    dplyr::group_by(ic) |>
    dplyr::summarize(
        n_grants = dplyr::n(),
        n_flagged = sum(is_flagged),
        flagged_share = 100 * mean(is_flagged),
        .groups = "drop"
    )

late_counts_df <- dplyr::bind_rows(
    count_late(analytic_df, "all"),
    count_late(dplyr::filter(analytic_df, is_flagged == 1L), "flagged"),
    count_late(dplyr::filter(analytic_df, is_flagged == 0L), "not_flagged")
)

wilson_df <- purrr::map2(
    late_counts_df$n_late,
    late_counts_df$n,
    \(k, n) tibble::as_tibble_row(calculate_wilson(k, n))
) |>
    purrr::list_rbind() |>
    dplyr::rename(
        late_share = p,
        late_lower = lower,
        late_upper = upper
    )

ic_late_rates_df <- dplyr::bind_cols(late_counts_df, wilson_df)

## Save ----
arrow::write_parquet(
    ic_flagged_share_df,
    here::here("data", "ic_flagged_share.parquet")
)
arrow::write_parquet(
    ic_late_rates_df,
    here::here("data", "ic_late_rates.parquet")
)
