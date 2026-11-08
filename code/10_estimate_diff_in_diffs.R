## 10_estimate_diff_in_diffs.R ----
##
## Estimate the flagged-vocabulary difference-in-differences (flagged vs
## unflagged grants, delayed continuations in 2025). Fits all model
## specifications at quarterly (primary) and annual (sensitivity) resolution.
##
## See return_model_specs() in utils.R for all specifications.
##
## Input:  data/analytic_sample.parquet
##         data/analytic_base.parquet
## Output: data/model_objects/did_forest_q.rds
##         data/model_objects/did_forest_a.rds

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
annual_df <- arrow::read_parquet(here::here("data", "analytic_base.parquet")) |>
    dplyr::filter(cohort_year %in% 2013:2025) |>
    dplyr::mutate(
        late30 = as.integer(gap > 30),
        flag01 = as.integer(fl_noidx_any),
        yr = as.integer(cohort_year),
        qoy = factor(lubridate::quarter(next_budget_start)),
        yq = paste0(
            lubridate::year(next_budget_start),
            "Q",
            lubridate::quarter(next_budget_start)
        ),
        post = as.integer(yr >= 2025),
        ic = factor(ic),
        activity = factor(activity)
    )

## Model specs ----
specs <- return_model_specs()
FE <- specs$fe
COVAR <- specs$covar

## Processing ----
fit_spec <- function(fe, covar, dat) {
    rhs <- if (nzchar(covar)) {
        paste("flag01 + flag01:post +", covar)
    } else {
        "flag01 + flag01:post"
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = dat,
        cluster = ~core
    )
}

fit_specs <- function(dat) {
    purrr::map2(FE, COVAR, function(fe, covar) fit_spec(fe, covar, dat))
}

## Fits ----
quarterly_fits <- purrr::map(fit_specs(quarterly_df), slim_fixest)
annual_fits <- purrr::map(fit_specs(annual_df), slim_fixest)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    quarterly_fits,
    here::here("data", "model_objects", "did_forest_q.rds"),
    compress = "xz"
)
saveRDS(
    annual_fits,
    here::here("data", "model_objects", "did_forest_a.rds"),
    compress = "xz"
)
