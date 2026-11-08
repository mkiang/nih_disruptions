## 26_estimate_topic_did.R ----
##
## Topic difference-in-differences, parallel to the flagged-vocabulary DiD.
## The exposure is the classified topic (LLM-labeled, pre-2025 text), not
## just keyword presence. Two headline models:
##   gradient (primary): unflagged reference, separate off- and on-topic 
##          DiD terms
##   within-flagged: off-topic reference, the on-topic effect above that.
##   
## Fits all 16 specifications at quarterly (primary) and annual (sensitivity)
## resolution.
##
## See return_model_specs() in utils.R for all specifications. Grant fixed
## effects (s16) are identified only from grants observed both pre- and
## during/after 2025 (a smaller stayer subsample), but do estimate.
##
## Input:  data/analytic_sample.parquet
##         data/analytic_base.parquet
##         data/topic_labels.parquet
## Output: data/model_objects/topic_did_forest_q.rds
##         data/model_objects/topic_withinflag_forest_q.rds
##         data/model_objects/topic_withinflag_forest_a.rds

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
lab <- arrow::read_parquet(here::here("data", "topic_labels.parquet")) |>
    dplyr::transmute(core = row_id, label)

quarterly_df <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
) |>
    dplyr::left_join(lab, by = "core") |>
    dplyr::mutate(
        late30 = as.integer(gap > 30),
        flag01 = as.integer(fl_noidx_any),
        yr = budget_year,
        qoy = factor(lubridate::quarter(budget_quarter)),
        yq = paste0(budget_year, "Q", lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025),
        ic = factor(ic),
        activity = factor(activity),
        grp = categorize_topic(fl_noidx_any, label),
        off01 = as.integer(grp == "off"),
        on01 = as.integer(grp == "on")
    ) |>
    dplyr::filter(!is.na(grp))
annual_df <- arrow::read_parquet(here::here("data", "analytic_base.parquet")) |>
    dplyr::filter(cohort_year %in% 2013:2025) |>
    dplyr::left_join(lab, by = "core") |>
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
        activity = factor(activity),
        grp = categorize_topic(fl_noidx_any, label),
        off01 = as.integer(grp == "off"),
        on01 = as.integer(grp == "on")
    ) |>
    dplyr::filter(!is.na(grp))

## Model specs ----
specs <- return_model_specs()
FE <- specs$fe
COVAR <- specs$covar

## Processing ----
fit_gradient <- function(fe, covar, dat) {
    treat <- "off01 + on01 + off01:post + on01:post"
    rhs <- if (nzchar(covar)) {
        paste(treat, "+", covar)
    } else {
        treat
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = dat,
        cluster = ~core
    )
}

fit_withinflag <- function(fe, covar, dat) {
    treat <- "on01 + on01:post"
    rhs <- if (nzchar(covar)) {
        paste(treat, "+", covar)
    } else {
        treat
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = dat,
        cluster = ~core
    )
}

fit_specs <- function(fitfn, dat) {
    purrr::map2(FE, COVAR, function(fe, covar) fitfn(fe, covar, dat))
}

## Fits ----
flagged_df <- dplyr::filter(quarterly_df, grp %in% c("off", "on"))
annual_flagged_df <- dplyr::filter(annual_df, grp %in% c("off", "on"))

gradient_q <- purrr::map(fit_specs(fit_gradient, quarterly_df), slim_fixest)
gradient_a <- purrr::map(fit_specs(fit_gradient, annual_df), slim_fixest)
withinflag_q <- purrr::map(fit_specs(fit_withinflag, flagged_df), slim_fixest)
withinflag_a <- purrr::map(
    fit_specs(fit_withinflag, annual_flagged_df),
    slim_fixest
)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    gradient_q,
    here::here("data", "model_objects", "topic_did_forest_q.rds"),
    compress = "xz"
)
saveRDS(
    withinflag_q,
    here::here("data", "model_objects", "topic_withinflag_forest_q.rds"),
    compress = "xz"
)
saveRDS(
    withinflag_a,
    here::here("data", "model_objects", "topic_withinflag_forest_a.rds"),
    compress = "xz"
)
