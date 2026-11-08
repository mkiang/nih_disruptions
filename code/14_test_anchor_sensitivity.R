## 14_test_anchor_sensitivity.R ----
##
## Refit the primary spec under the two exposure anchors: recent (most-recent
## pre-2025 segment, primary) and first (initial segment, robustness). Both are
## time-invariant per-core flags from a single pre-2025 segment.
##
## Input:  data/analytic_sample.parquet
## Output: data/model_objects/sens_anchor.rds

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
        yr = budget_year,
        qoy = factor(lubridate::quarter(budget_quarter)),
        yq = paste0(budget_year, "Q", lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025),
        ic = factor(ic),
        activity = factor(activity)
    )

## Anchor definitions ----
PRIM_FE <- "ic^yr + qoy + activity"
ANCHORS <- c(recent = "fl_noidx_any", first = "fl_noidx_any_first")

## Processing ----
fit_anchor <- function(flagcol) {
    anchor_df <- quarterly_df |>
        dplyr::mutate(fA = as.integer(.data[[flagcol]]))
    pooled <- fixest::feols(
        stats::as.formula(sprintf("late30 ~ fA + fA:post | %s", PRIM_FE)),
        data = anchor_df,
        cluster = ~core
    )
    es <- fixest::feols(
        stats::as.formula(
            sprintf(
                "late30 ~ i(yq, %s, ref = '2024Q4') | %s",
                flagcol,
                PRIM_FE
            )
        ),
        data = quarterly_df,
        cluster = ~core
    )
    list(pooled = slim_fixest(pooled), es = slim_fixest(es))
}

## Fits ----
anchor_models <- purrr::map(ANCHORS, fit_anchor)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    anchor_models,
    here::here("data", "model_objects", "sens_anchor.rds"),
    compress = "xz"
)
