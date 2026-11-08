## 29_test_topic_exposure_sensitivity.R ----
##
## Flag-definition sensitivity for the primary topic DiD.
##
## Input:  data/analytic_sample.parquet
##         data/topic_labels.parquet
## Output: data/model_objects/sens_topic_exposure.rds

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
        activity = factor(activity)
    )

## Exposure definitions ----
KEYS <- c("title", "primary", "idxonly", "full", "hiprec", "dei")

## Processing ----
fit_bucket <- function(key) {
    dat <- if (key == "idxonly") {
        quarterly_df |>
            dplyr::mutate(bflag = fl_prim_any & !fl_noidx_any) |>
            dplyr::filter(bflag | !fl_full_any)
    } else {
        col <- switch(key,
            title = "fl_title_any",
            primary = "fl_noidx_any",
            full = "fl_full_any",
            hiprec = "fl_hiprec_any",
            dei = "fl_prim_DEI"
        )
        quarterly_df |> dplyr::mutate(bflag = .data[[col]])
    }
    dat <- dat |>
        dplyr::mutate(
            grp = categorize_topic(bflag, label),
            off01 = as.integer(grp == "off"),
            on01 = as.integer(grp == "on")
        ) |>
        dplyr::filter(!is.na(grp))
    flagged_df <- dplyr::filter(dat, grp %in% c("off", "on"))
    list(
        gradient = slim_fixest(fixest::feols(
            late30 ~ off01 + on01 + off01:post + on01:post |
                ic^yr + qoy + activity,
            data = dat,
            cluster = ~core
        )),
        withinflag = slim_fixest(fixest::feols(
            late30 ~ on01 + on01:post | ic^yr + qoy + activity,
            data = flagged_df,
            cluster = ~core
        ))
    )
}

## Fits ----
exposure_fits <- KEYS |>
    purrr::set_names() |>
    purrr::map(fit_bucket)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    exposure_fits,
    here::here("data", "model_objects", "sens_topic_exposure.rds"),
    compress = "xz"
)
