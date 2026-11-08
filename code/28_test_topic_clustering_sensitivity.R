## 28_test_topic_clustering_sensitivity.R ----
##
## Variance-estimator sensitivity for the primary topic DiDs
##
## Input:  data/analytic_sample.parquet
##         data/topic_labels.parquet
## Output: data/model_objects/sens_topic_clustering.rds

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
labels_df <- arrow::read_parquet(here::here("data", "topic_labels.parquet")) |>
    dplyr::transmute(core = row_id, label)

quarterly_df <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
) |>
    dplyr::left_join(labels_df, by = "core") |>
    dplyr::mutate(
        late30 = as.integer(gap > 30),
        yr = budget_year,
        qoy = factor(lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025),
        ic = factor(ic),
        activity = factor(activity),
        grp = categorize_topic(fl_noidx_any, label),
        off01 = as.integer(grp == "off"),
        on01 = as.integer(grp == "on")
    ) |>
    dplyr::filter(!is.na(grp))
flagged_df <- dplyr::filter(quarterly_df, grp %in% c("off", "on"))

## Clustering schemes ----
SCHEMES <- list(
    "core (primary)" = ~core,
    "IC" = ~ic,
    "program officer" = ~prog_off,
    "heteroskedastic (HC1)" = "hetero"
)

## Processing ----
fit_gradient <- function(vc) {
    fixest::feols(
        late30 ~ off01 + on01 + off01:post + on01:post |
            ic^yr + qoy + activity,
        data = quarterly_df,
        vcov = vc
    )
}

fit_withinflag <- function(vc) {
    fixest::feols(
        late30 ~ on01 + on01:post | ic^yr + qoy + activity,
        data = flagged_df,
        vcov = vc
    )
}

## Fits ----
clustering_fits <- purrr::map(SCHEMES, function(vc) {
    list(
        gradient = slim_fixest(fit_gradient(vc)),
        withinflag = slim_fixest(fit_withinflag(vc))
    )
})

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    clustering_fits,
    here::here("data", "model_objects", "sens_topic_clustering.rds"),
    compress = "xz"
)
