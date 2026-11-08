## 30_test_topic_anchor_sensitivity.R ----
##
## Exposure-anchor sensitivity for the primary topic DiD
##
## Input:  data/analytic_sample.parquet
##         data/topic_labels.parquet
## Output: data/model_objects/sens_topic_anchor.rds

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
        yq = paste0(budget_year, "Q", lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025),
        ic = factor(ic),
        activity = factor(activity)
    )

## Anchor definitions ----
ANCHORS <- c(recent = "fl_noidx_any", first = "fl_noidx_any_first")

## Processing ----
fit_anchor <- function(flagcol) {
    anchor_df <- quarterly_df |>
        dplyr::mutate(
            grp = categorize_topic(.data[[flagcol]], label),
            off01 = as.integer(grp == "off"),
            on01 = as.integer(grp == "on")
        ) |>
        dplyr::filter(!is.na(grp))
    flagged_df <- dplyr::filter(anchor_df, grp %in% c("off", "on"))
    list(
        gradient = list(
            pooled = slim_fixest(fixest::feols(
                late30 ~ off01 + on01 + off01:post + on01:post |
                    ic^yr + qoy + activity,
                data = anchor_df,
                cluster = ~core
            )),
            es = slim_fixest(fixest::feols(
                late30 ~ i(yq, off01, ref = "2024Q4") +
                    i(yq, on01, ref = "2024Q4") | ic^yr + qoy + activity,
                data = anchor_df,
                cluster = ~core
            ))
        ),
        withinflag = list(
            pooled = slim_fixest(fixest::feols(
                late30 ~ on01 + on01:post | ic^yr + qoy + activity,
                data = flagged_df,
                cluster = ~core
            )),
            es = slim_fixest(fixest::feols(
                late30 ~ i(yq, on01, ref = "2024Q4") | ic^yr + qoy + activity,
                data = flagged_df,
                cluster = ~core
            ))
        )
    )
}

## Fits ----
anchor_models <- purrr::map(ANCHORS, fit_anchor)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    anchor_models,
    here::here("data", "model_objects", "sens_topic_anchor.rds"),
    compress = "xz"
)
