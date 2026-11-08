## 13_test_exposure_sensitivity.R ----
##
## Refit the primary spec under alternative exposure definitions, holding the
## primary FE fixed: title only, author text (primary), NIH index terms only,
## full text, the high-precision subset, and the DEI category alone.
##
## Input:  data/analytic_sample.parquet
## Output: data/model_objects/sens_exposure.rds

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
        post = as.integer(budget_year >= 2025),
        ic = factor(ic),
        activity = factor(activity)
    )

## Exposure definitions ----
PRIM_FE <- "ic^yr + qoy + activity"
KEYS <- c("title", "primary", "idxonly", "full", "hiprec", "dei")

## Processing ----
fit_exposure <- function(key) {
    dat <- if (key == "idxonly") {
        quarterly_df |>
            dplyr::mutate(fl_idxonly = fl_prim_any & !fl_noidx_any) |>
            dplyr::filter(fl_idxonly | !fl_full_any) |>
            dplyr::mutate(fX = as.integer(fl_idxonly))
    } else {
        col <- switch(key,
            title = "fl_title_any",
            primary = "fl_noidx_any",
            full = "fl_full_any",
            hiprec = "fl_hiprec_any",
            dei = "fl_prim_DEI"
        )
        quarterly_df |> dplyr::mutate(fX = as.integer(.data[[col]]))
    }
    fixest::feols(
        stats::as.formula(sprintf("late30 ~ fX + fX:post | %s", PRIM_FE)),
        data = dat,
        cluster = ~core
    )
}

## Fits ----
exposure_fits <- KEYS |>
    purrr::set_names() |>
    purrr::map(function(key) slim_fixest(fit_exposure(key)))

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    exposure_fits,
    here::here("data", "model_objects", "sens_exposure.rds"),
    compress = "xz"
)
