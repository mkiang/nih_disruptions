## 31_test_topic_contrast_sensitivity.R ----
##
## Alternative topic contrasts (primary specificaiton only):
##   dropbl: gradient, borderline dropped (off = not_on_topic only)
##   bl2on: gradient, borderline folded into on
##   ord: 4-group dose-response (unflagged / not / borderline / on)
##   onvunfl: on-topic vs unflagged, off dropped
##   cleanref: gradient with a never-screened reference (!fl_full_any)
##
## Input:  data/analytic_sample.parquet
##         data/topic_labels.parquet
## Output: data/model_objects/sens_topic_contrasts.rds

## Imports ----
library(dplyr)
library(lubridate)
library(fixest)
library(arrow)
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

## Fits ----
fit_gradient_routed <- function(routing) {
    dat <- quarterly_df |>
        dplyr::mutate(
            grp = categorize_topic(fl_noidx_any, label, routing),
            off01 = as.integer(grp == "off"),
            on01 = as.integer(grp == "on")
        ) |>
        dplyr::filter(!is.na(grp))
    fixest::feols(
        late30 ~ off01 + on01 + off01:post + on01:post |
            ic^yr + qoy + activity,
        data = dat,
        cluster = ~core
    )
}
dropbl_fit <- fit_gradient_routed("drop")
bl2on_fit <- fit_gradient_routed("on")

onvunfl_df <- quarterly_df |>
    dplyr::mutate(
        grp = categorize_topic(fl_noidx_any, label),
        on01 = as.integer(grp == "on")
    ) |>
    dplyr::filter(!is.na(grp), grp != "off")
onvunfl_fit <- fixest::feols(
    late30 ~ on01 + on01:post | ic^yr + qoy + activity,
    data = onvunfl_df,
    cluster = ~core
)

ord_df <- quarterly_df |>
    dplyr::mutate(
        grp4 = dplyr::case_when(
            !fl_noidx_any ~ "unflagged",
            fl_noidx_any & label == "not_on_topic" ~ "noff",
            fl_noidx_any & label == "borderline" ~ "bl",
            fl_noidx_any & label == "on_topic" ~ "on",
            TRUE ~ NA_character_
        ),
        noff01 = as.integer(grp4 == "noff"),
        bl01 = as.integer(grp4 == "bl"),
        on01 = as.integer(grp4 == "on")
    ) |>
    dplyr::filter(!is.na(grp4))
ord_fit <- fixest::feols(
    late30 ~ noff01 + bl01 + on01 + noff01:post + bl01:post + on01:post |
        ic^yr + qoy + activity,
    data = ord_df,
    cluster = ~core
)

cleanref_df <- quarterly_df |>
    dplyr::mutate(
        grp = dplyr::case_when(
            !fl_full_any ~ "unflagged",
            fl_noidx_any & label == "on_topic" ~ "on",
            fl_noidx_any & label %in% c("not_on_topic", "borderline") ~ "off",
            TRUE ~ NA_character_
        ),
        off01 = as.integer(grp == "off"),
        on01 = as.integer(grp == "on")
    ) |>
    dplyr::filter(!is.na(grp))
cleanref_fit <- fixest::feols(
    late30 ~ off01 + on01 + off01:post + on01:post | ic^yr + qoy + activity,
    data = cleanref_df,
    cluster = ~core
)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    list(
        dropbl = slim_fixest(dropbl_fit),
        bl2on = slim_fixest(bl2on_fit),
        ord = slim_fixest(ord_fit),
        onvunfl = slim_fixest(onvunfl_fit),
        cleanref = slim_fixest(cleanref_fit)
    ),
    here::here("data", "model_objects", "sens_topic_contrasts.rds"),
    compress = "xz"
)
