## 11_check_pretrends.R ----
##
## Test the parallel-trends assumption behind the flagged-vocabulary
## difference-in-differences with an event study and a 2023-onset placebo,
## for the primary specification.
##
## See return_model_specs() in utils.R; only the primary spec (s09) is used
## downstream (the event-study figure and the placebo estimate).
##
## Input:  data/analytic_sample.parquet
## Output: data/model_objects/sens_pretrends.rds

## Imports ----
library(dplyr)
library(lubridate)
library(fixest)
library(arrow)
library(purrr)
library(here)
source(here::here("code", "utils.R"))

## Options ----
fixest::setFixest_notes(FALSE)

## Data ----
quarterly_df <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
) |>
    dplyr::mutate(
        late30 = as.integer(gap > 30),
        flag01 = as.integer(fl_noidx_any),
        yr = budget_year,
        qoy = factor(lubridate::quarter(budget_quarter)),
        yq = paste0(budget_year, "Q", lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025),
        ic = factor(ic),
        activity = factor(activity)
    )

## Pre-2025 panel with a fake 2023 cutoff, for the placebo
placebo_df <- quarterly_df |>
    dplyr::filter(yr < 2025) |>
    dplyr::mutate(fpost = as.integer(yr >= 2023))

## Model spec (primary only) ----
specs <- return_model_specs()
s09_fe <- specs$fe[["s09"]]
s09_covar <- specs$covar[["s09"]]

## Processing ----
fit_event_study <- function(fe, covar) {
    rhs <- if (nzchar(covar)) {
        paste("i(yq, fl_noidx_any, ref = '2024Q4') +", covar)
    } else {
        "i(yq, fl_noidx_any, ref = '2024Q4')"
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = quarterly_df,
        cluster = ~core
    )
}

fit_placebo <- function(fe, covar) {
    rhs <- if (nzchar(covar)) {
        paste("flag01 + flag01:fpost +", covar)
    } else {
        "flag01 + flag01:fpost"
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = placebo_df,
        cluster = ~core
    )
}

## Fits ----
pretrend_models <- list(
    s09 = list(
        es = slim_fixest(fit_event_study(s09_fe, s09_covar)),
        placebo = slim_fixest(fit_placebo(s09_fe, s09_covar))
    )
)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    pretrend_models,
    here::here("data", "model_objects", "sens_pretrends.rds"),
    compress = "xz"
)
