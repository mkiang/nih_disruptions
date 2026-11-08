## 12_test_clustering_sensitivity.R ----
##
## Refit the primary DiD spec under alternative variance estimators (grant,
## IC, program officer, and heteroskedastic HC1). The point estimate is
## invariant, so only the SE and CI change.
##
## Input:  data/analytic_sample.parquet
## Output: data/model_objects/sens_clustering.rds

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
        post = as.integer(budget_year >= 2025),
        ic = factor(ic),
        activity = factor(activity)
    )

## Clustering schemes ----
SCHEMES <- list(
    "core (primary)" = ~core,
    "IC" = ~ic,
    "program officer" = ~prog_off,
    "heteroskedastic (HC1)" = "hetero"
)

## Processing ----
fit_vcov <- function(vc) {
    fixest::feols(
        late30 ~ flag01 + flag01:post | ic^yr + qoy + activity,
        data = quarterly_df,
        vcov = vc
    )
}

## Fits ----
clustering_fits <- purrr::map(SCHEMES, function(vc) slim_fixest(fit_vcov(vc)))

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    clustering_fits,
    here::here("data", "model_objects", "sens_clustering.rds"),
    compress = "xz"
)
