## 27_check_topic_pretrends.R ----
##
## Parallel-trends checks behind the topic DiDs, for the primary specification.
##
## See return_model_specs() in utils.R; only the primary spec (s09) is used
## downstream (the event-study figure and the placebo estimate).
##
## Input:  data/analytic_sample.parquet
##         data/topic_labels.parquet
## Output: data/model_objects/sens_topic_pretrends.rds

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

## Pre-2025 panel with a fake 2023 cutoff, for the placebo
dpl <- quarterly_df |>
    dplyr::filter(yr < 2025) |>
    dplyr::mutate(fpost = as.integer(yr >= 2023))

## Flagged-only panels for the within-flagged models (off-topic reference)
flagged_df <- dplyr::filter(quarterly_df, grp %in% c("off", "on"))
dplf <- dplyr::filter(dpl, grp %in% c("off", "on"))

## Model spec (primary only) ----
specs <- return_model_specs()
s09_fe <- specs$fe[["s09"]]
s09_covar <- specs$covar[["s09"]]

## Processing ----
fit_es_gradient <- function(fe, covar) {
    es <- "i(yq, off01, ref = '2024Q4') + i(yq, on01, ref = '2024Q4')"
    rhs <- if (nzchar(covar)) {
        paste(es, "+", covar)
    } else {
        es
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = quarterly_df,
        cluster = ~core
    )
}

fit_placebo_gradient <- function(fe, covar) {
    treat <- "off01 + on01 + off01:fpost + on01:fpost"
    rhs <- if (nzchar(covar)) {
        paste(treat, "+", covar)
    } else {
        treat
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = dpl,
        cluster = ~core
    )
}

fit_es_withinflag <- function(fe, covar) {
    es <- "i(yq, on01, ref = '2024Q4')"
    rhs <- if (nzchar(covar)) {
        paste(es, "+", covar)
    } else {
        es
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = flagged_df,
        cluster = ~core
    )
}

fit_placebo_withinflag <- function(fe, covar) {
    treat <- "on01 + on01:fpost"
    rhs <- if (nzchar(covar)) {
        paste(treat, "+", covar)
    } else {
        treat
    }

    fixest::feols(
        stats::as.formula(sprintf("late30 ~ %s | %s", rhs, fe)),
        data = dplf,
        cluster = ~core
    )
}

## Fits ----
pretrend_models <- list(
    s09 = list(
        gradient = list(
            es = slim_fixest(fit_es_gradient(s09_fe, s09_covar)),
            placebo = slim_fixest(fit_placebo_gradient(s09_fe, s09_covar))
        ),
        withinflag = list(
            es = slim_fixest(fit_es_withinflag(s09_fe, s09_covar)),
            placebo = slim_fixest(fit_placebo_withinflag(s09_fe, s09_covar))
        )
    )
)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    pretrend_models,
    here::here("data", "model_objects", "sens_topic_pretrends.rds"),
    compress = "xz"
)
